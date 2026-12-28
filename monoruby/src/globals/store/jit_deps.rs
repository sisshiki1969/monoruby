//!
//! The JIT dependency index on `Store`: which compiled units exist, what
//! each one assumed (method names, singleton classes), and the eviction
//! and poisoning those assumptions drive.
//!

use super::*;

/// The key of a compilation unit's salvage record, and of its entry in the
/// method-name index: `(iseq, self_class, None)` for a whole-method unit,
/// `(iseq, self_class, Some(LoopStart))` for an OSR loop body.
pub(super) type JitUnitId = (ISeqId, ClassId, Option<crate::bytecodegen::BcIndex>);

/// The part of `Store` that indexes compiled units by what they assumed.
#[derive(Default)]
pub(super) struct JitDeps {
    ///
    /// The ISeqs that have at least one compiled unit, i.e. the only ones
    /// whose `mark` can reach anything (a unit's `const_map` snapshots the
    /// constants it folded). Membership is recorded by `note_jit_iseq`,
    /// and `ISeqJitState::on_jit_list` keeps it duplicate-free.
    ///
    pub(super) jit_iseqs: Vec<ISeqId>,
    /// Which compilation units resolved which method names — the index
    /// that lets a method-table change invalidate only the code it can
    /// affect. A unit's salvage record already lists every
    /// `(recv_class, name)` it resolved; this is that list turned around,
    /// name-first, with the unit named by its salvage-record key (a
    /// whole-method unit is `(iseq, self_class, None)`, an OSR loop body
    /// `(iseq, self_class, Some(LoopStart))`). Re-registering a key drops
    /// its old names first, and a dropped iseq (`jit_forget_iseq`) leaves
    /// nothing behind, so the index describes only live records.
    jit_method_deps: HashMap<IdentId, HashSet<JitUnitId>>,
    /// The reverse map of `jit_method_deps`: the names each unit is filed
    /// under, so a unit can be withdrawn without scanning every name.
    jit_unit_names: HashMap<JitUnitId, Vec<IdentId>>,
    /// Units filed under every name: a `super` site in a body whose
    /// enclosing method has no name to resolve it under. Poisoned on
    /// every change, which is what the global word used to do for all.
    jit_wildcard_units: HashSet<JitUnitId>,
    /// Which compilation units carried a class proof across a call on the
    /// assumption that no instance of the class gets a singleton class
    /// (`ClassInfo::instance_singleton`), class-first. The first singleton
    /// class given to an instance poisons exactly these units
    /// (`note_instance_singleton`), and their salvage refuses from then on.
    jit_singleton_deps: HashMap<ClassId, HashSet<JitUnitId>>,
    /// The reverse map of `jit_singleton_deps`.
    jit_unit_singleton_classes: HashMap<JitUnitId, Vec<ClassId>>,
}

impl Store {
    ///
    /// Note that `iseq_id` now has a compiled unit, so the GC visits it.
    /// Idempotent; call before installing the unit or after, either works.
    ///
    pub(crate) fn note_jit_iseq(&mut self, iseq_id: ISeqId) {
        let idx: usize = iseq_id.into();
        if !self.iseqs[idx].jit.on_jit_list {
            self.iseqs[idx].jit.on_jit_list = true;
            self.jit_deps.jit_iseqs.push(iseq_id);
        }
    }

    /// Install a whole-method unit's salvage record and file the unit in
    /// the method-name index (see `jit_method_deps`).
    pub(crate) fn set_salvage_record(
        &mut self,
        iseq_id: ISeqId,
        self_class: ClassId,
        class_version_label: DestLabel,
        cache: Vec<InlineCacheEntry>,
        singleton_deps: Vec<ClassId>,
        const_map: ConstSalvageMap,
    ) {
        self.jit_register_unit((iseq_id, self_class, None), &cache, &singleton_deps);
        self[iseq_id].set_salvage_record(
            self_class,
            class_version_label,
            cache,
            singleton_deps,
            const_map,
        );
    }

    /// The loop-body twin of [`Self::set_salvage_record`].
    pub(crate) fn set_loop_jit_info(
        &mut self,
        iseq_id: ISeqId,
        self_class: ClassId,
        index: crate::bytecodegen::BcIndex,
        class_version_label: DestLabel,
        cache: Vec<InlineCacheEntry>,
        singleton_deps: Vec<ClassId>,
        const_map: ConstSalvageMap,
    ) {
        self.jit_register_unit((iseq_id, self_class, Some(index)), &cache, &singleton_deps);
        self[iseq_id].set_loop_jit_info(
            self_class,
            index,
            class_version_label,
            cache,
            singleton_deps,
            const_map,
        );
    }

    /// Permanently give up on JIT-compiling *iseq_id*, withdrawing its
    /// units from the index along with their records.
    pub(crate) fn invalidate_jit_code(&mut self, iseq_id: ISeqId) {
        self.jit_forget_iseq(iseq_id);
        self[iseq_id].invalidate_jit_code();
    }

    /// A method table changed under *name*: definition, removal or a
    /// visibility change. The VM's caches all key on the global word, so
    /// that moves as before; the JIT's units are invalidated by name.
    pub(crate) fn method_table_changed(&mut self, name: IdentId) {
        Globals::vm_class_version_inc();
        self.jit_method_changed(name);
    }

    fn jit_register_unit(
        &mut self,
        unit: JitUnitId,
        cache: &[InlineCacheEntry],
        singleton_deps: &[ClassId],
    ) {
        self.jit_forget_unit(unit);
        for class in singleton_deps {
            self.jit_deps
                .jit_singleton_deps
                .entry(*class)
                .or_default()
                .insert(unit);
        }
        if !singleton_deps.is_empty() {
            self.jit_deps
                .jit_unit_singleton_classes
                .insert(unit, singleton_deps.to_vec());
        }
        let mut names: Vec<IdentId> = Vec::with_capacity(cache.len());
        let mut wildcard = false;
        for entry in cache {
            // A `super` site (no name of its own) re-resolves under the
            // name the running method was *called* by. For a method body
            // that is its own name; for a block it need not be — a
            // `define_method` body runs under whatever name installed it —
            // so a block's `super` is filed under every name.
            let name = match entry.name {
                Some(name) => Some(name),
                // The body the site's `super` was resolved for: the root's
                // name is a specialized callee's only by accident.
                None => entry
                    .super_of
                    .and_then(|fid| self[fid].name())
                    .or_else(|| self.jit_unit_method_name(unit.0)),
            };
            match name {
                Some(name) => {
                    if !names.contains(&name) {
                        names.push(name);
                    }
                }
                None => wildcard = true,
            }
        }
        if wildcard {
            self.jit_deps.jit_wildcard_units.insert(unit);
        }
        for name in &names {
            self.jit_deps
                .jit_method_deps
                .entry(*name)
                .or_default()
                .insert(unit);
        }
        self.jit_deps.jit_unit_names.insert(unit, names);
    }

    /// The name a `super` in *iseq_id* resolves under, when that is fixed:
    /// the method's own name for a method body, and nothing for a block
    /// (see `jit_register_unit`) or a body without a name.
    fn jit_unit_method_name(&self, iseq_id: ISeqId) -> Option<IdentId> {
        let (mother, _) = self[iseq_id].mother();
        if mother != iseq_id {
            return None;
        }
        self[self[mother].func_id()].name()
    }

    fn jit_forget_unit(&mut self, unit: JitUnitId) {
        if let Some(names) = self.jit_deps.jit_unit_names.remove(&unit) {
            for name in names {
                if let Some(set) = self.jit_deps.jit_method_deps.get_mut(&name) {
                    set.remove(&unit);
                    if set.is_empty() {
                        self.jit_deps.jit_method_deps.remove(&name);
                    }
                }
            }
        }
        self.jit_deps.jit_wildcard_units.remove(&unit);
        if let Some(classes) = self.jit_deps.jit_unit_singleton_classes.remove(&unit) {
            for class in classes {
                if let Some(set) = self.jit_deps.jit_singleton_deps.get_mut(&class) {
                    set.remove(&unit);
                    if set.is_empty() {
                        self.jit_deps.jit_singleton_deps.remove(&class);
                    }
                }
            }
        }
    }

    /// The iseqs *pred* holds for.
    pub(crate) fn iseqs_where(&self, pred: impl Fn(&ISeqInfo) -> bool) -> Vec<ISeqId> {
        self.iseqs
            .iter()
            .enumerate()
            .filter(|(_, info)| pred(info))
            .map(|(i, _)| ISeqId::new(i))
            .collect()
    }

    ///
    /// Throw away all compiled code: the interpreter is entering trace
    /// mode, where every Ruby frame has to be an interpreter frame.
    /// Recoverable, as an eviction for a redefined basic op is: each body
    /// warms up and compiles again once trace mode is left. Returns the
    /// evicted ids for `revert_evicted_entries`.
    ///
    pub(crate) fn evict_all_jit_code(&mut self) -> HashSet<ISeqId> {
        let mut stale = HashSet::default();
        for (i, info) in self.iseqs.iter_mut().enumerate() {
            if info.has_jit_code() {
                info.evict_jit_code();
                stale.insert(ISeqId::new(i));
            }
        }
        // No unit is left to be invalidated by name.
        self.jit_deps.jit_method_deps.clear();
        self.jit_deps.jit_unit_names.clear();
        self.jit_deps.jit_wildcard_units.clear();
        self.jit_deps.jit_singleton_deps.clear();
        self.jit_deps.jit_unit_singleton_classes.clear();
        stale
    }

    ///
    /// Entering trace mode: take the trivial-body hints off (the Rust
    /// invokers and `Class#new` answer a hinted method without calling
    /// it) and send the frameless wrappers of the hinted methods to
    /// *vm_entry*, which runs the body.
    ///
    pub(crate) fn trace_unhint(&mut self, vm_entry: monoasm::CodePtr) {
        let mut hinted = HashSet::default();
        for (i, info) in self.iseqs.iter_mut().enumerate() {
            if info.hint != ISeqHint::Normal {
                let id = ISeqId::new(i);
                hinted.insert(id);
                self.trace_saved_hints.push((id, info.hint));
                info.hint = ISeqHint::Normal;
            }
        }
        if hinted.is_empty() {
            return;
        }
        let mut entries = vec![];
        for (i, func) in self.functions.functions().iter().enumerate() {
            // The wrapper consumes the hint only for a method
            // (`Codegen::gen_wrapper`).
            if i != 0
                && let Some(iseq) = func.is_iseq()
                && func.is_not_block()
                && hinted.contains(&iseq)
                && let Some(codeptr) = func.codeptr()
            {
                entries.push((FuncId::new(i as u32), codeptr));
            }
        }
        for (func_id, _) in &entries {
            self[*func_id].set_codeptr(vm_entry);
        }
        self.trace_saved_entries = entries;
    }

    /// Leaving trace mode: undo [`Self::trace_unhint`].
    pub(crate) fn trace_rehint(&mut self) {
        for (id, hint) in std::mem::take(&mut self.trace_saved_hints) {
            self[id].hint = hint;
        }
        for (func_id, codeptr) in std::mem::take(&mut self.trace_saved_entries) {
            self[func_id].set_codeptr(codeptr);
        }
    }

    ///
    /// Enter every method written in Rust (an attribute or `Struct`
    /// accessor included) through *stub*, the traced stub of
    /// `:c_call` / `:c_return`, keeping its own entry for the stub
    /// ([`Self::native_trace_entry`]).
    ///
    pub(crate) fn trace_natives(&mut self, stub: monoasm::CodePtr) {
        self.native_trace_stub = Some(stub);
        self.native_trace_entries = vec![None; self.functions.function_len()];
        for i in 1..self.functions.function_len() {
            self.trace_native(FuncId::new(i as u32));
        }
    }

    /// [`Self::trace_natives`] for one method, defined while the stub is
    /// in place (`Globals::gen_wrapper`).
    pub(crate) fn trace_native(&mut self, func_id: FuncId) {
        let Some(stub) = self.native_trace_stub else {
            return;
        };
        let func = &self[func_id];
        if func.is_iseq().is_some() || matches!(func.kind, FuncKind::Proc(_)) {
            return;
        }
        if let Some(entry) = func.codeptr()
            && entry != stub
        {
            let i = func_id.get() as usize;
            if self.native_trace_entries.len() <= i {
                self.native_trace_entries.resize(i + 1, None);
            }
            self.native_trace_entries[i] = Some(entry);
            self[func_id].set_codeptr(stub);
        }
    }

    /// Undo [`Self::trace_natives`].
    pub(crate) fn untrace_natives(&mut self) {
        // Called only when C calls are traced (`Globals::set_native_trace`),
        // and every entry kept is the one the stub stands for: a method's
        // entry is set again only by its definition, which keeps the new
        // one here (`trace_native`).
        let stub = self.native_trace_stub.take();
        debug_assert!(stub.is_some());
        for (i, entry) in std::mem::take(&mut self.native_trace_entries)
            .into_iter()
            .enumerate()
        {
            if let Some(entry) = entry {
                let func_id = FuncId::new(i as u32);
                debug_assert_eq!(self[func_id].codeptr(), stub);
                self[func_id].set_codeptr(entry);
            }
        }
    }

    /// Whether the native methods are entered through the traced stub.
    pub(crate) fn native_traced(&self) -> bool {
        self.native_trace_stub.is_some()
    }

    /// The own entry of the native method *func_id*, which the traced
    /// stub stands in front of.
    pub(crate) fn native_trace_entry(&self, func_id: FuncId) -> monoasm::CodePtr {
        self.native_trace_entries[func_id.get() as usize]
            .expect("a native method entered through the traced stub")
    }

    /// Withdraw every unit of *iseq_id* from the index (its records are
    /// being dropped). A scan of the unit table: eviction is rare.
    pub(crate) fn jit_forget_iseq(&mut self, iseq_id: ISeqId) {
        let units: Vec<JitUnitId> = self
            .jit_deps
            .jit_unit_names
            .keys()
            .chain(self.jit_deps.jit_unit_singleton_classes.keys())
            .filter(|unit| unit.0 == iseq_id)
            .copied()
            .collect();
        for unit in units {
            self.jit_forget_unit(unit);
        }
    }

    /// Invalidate every compiled unit that resolved *name*: its version
    /// word and guard immediates are set to a value the JIT word can never
    /// hold, so its next class-version guard fails and the unit goes
    /// through salvage (re-validated and re-stamped if the resolution it
    /// recorded still holds, recompiled otherwise) — exactly what a bump
    /// of the global word did to it, without touching any other unit.
    pub(super) fn jit_method_changed(&mut self, name: IdentId) {
        let mut units: Vec<JitUnitId> = self.jit_deps.jit_wildcard_units.iter().copied().collect();
        if let Some(set) = self.jit_deps.jit_method_deps.get(&name) {
            units.extend(set.iter().copied());
        }
        self.jit_poison_units(units);
    }

    /// Give *units* a class-version miss on their next guard: their version
    /// word and guard immediates are set to a value the JIT word can never
    /// hold. What the miss then does is up to the unit's salvage record.
    /// CRuby's `rb_class_modify_check`: the class *class_id* is about to
    /// gain, lose or re-scope a method (or an ancestor). A frozen one
    /// raises FrozenError — and for a singleton class the error is about
    /// the object the class is attached to, which is what the program
    /// froze: `o.freeze; class << o; def x; end; end` is "can't modify
    /// frozen Object: #<Object:0x…>", not "... frozen Class:
    /// #<Class:#<Object:0x…>>".
    pub(crate) fn class_modify_check(&self, class_id: ClassId) -> Result<()> {
        let module = self[class_id].get_module();
        if !module.as_val().is_frozen() {
            return Ok(());
        }
        let named = module.is_singleton().unwrap_or(module.as_val());
        Err(MonorubyErr::cant_modify_frozen(self, named))
    }

    ///
    /// Get the singleton class of *obj*, creating it if needed — and when
    /// that is the first singleton class any instance of the object's class
    /// has had, invalidate the compiled units that relied on there being
    /// none (see `ClassInfo::instance_singleton`). Shadows the
    /// `ClassInfoTable` method so every `store.get_singleton` goes through
    /// here.
    ///
    pub(crate) fn get_singleton(&mut self, obj: Value) -> Result<Module> {
        if self.is_fstring(obj) {
            return Err(MonorubyErr::typeerr("can't define singleton"));
        }
        let res = self.classes.get_singleton(obj);
        self.note_instance_singletons();
        res
    }

    ///
    /// `extend` *obj* with *module* by moving it to the shared extension
    /// class for its class and the module (`ClassInfoTable::shared_extension`).
    /// Returns false, having done nothing, when *obj* needs a singleton
    /// class of its own instead.
    ///
    /// No version moves: the class the object leaves keeps its ancestry,
    /// and the one it joins is either new or unchanged. That this object
    /// left its class is `note_instance_singletons`' business, as for a
    /// singleton class.
    ///
    pub(crate) fn extend_into_shared(&mut self, mut obj: Value, module: Module) -> Result<bool> {
        let Some(class) = self.classes.shared_extension(obj, module)? else {
            return Ok(false);
        };
        let from = obj.class();
        obj.change_class(class);
        // The shared class's ivar table was copied from whichever class
        // the object that made it was in; slots set since then on either
        // side may have taken different ids.
        self.relayout_ivars(obj, from);
        if !self.classes[from].instance_singleton() {
            self.classes.new_instance_singletons.push(from);
        }
        self.note_instance_singletons();
        Ok(true)
    }

    /// `ClassInfoTable::clone_singleton_class`, followed by the same
    /// bookkeeping as [`Self::get_singleton`].
    pub(crate) fn clone_singleton_class(&mut self, original: Value, copy: Value) -> Result<()> {
        let from = original.class();
        let res = self.classes.clone_singleton_class(original, copy);
        self.note_instance_singletons();
        if copy.class() != from && self.classes[from].get_module().is_singleton().is_some() {
            self.copy_method_crefs(from, copy.class());
        }
        res
    }

    /// `ClassInfoTable::duplicate_module`, for the methods too: see
    /// [`Self::copy_method_bodies`], whose functions this answers with the
    /// copy, and [`Self::copy_method_crefs`]. The methods of the singleton
    /// class need no bodies of their own: what is written in a
    /// `class << self` finds its innermost scope by the receiver
    /// (`Executor::runtime_innermost_cref`).
    pub(crate) fn duplicate_module(&mut self, original: ClassId) -> (Module, Vec<FuncId>) {
        let copy = self.classes.duplicate_module(original);
        let funcs = self.copy_method_bodies(original, copy.id());
        self.copy_method_crefs(original, copy.id());
        let from = self.classes.get_metaclass(original).id();
        let to = self.classes.get_metaclass(copy.id()).id();
        self.copy_method_crefs(from, to);
        (copy, funcs)
    }

    /// The class *to* is getting the method *func_id* of *from*, as it is
    /// (`define_method` with a Method).
    pub(crate) fn share_cref(&mut self, func_id: FuncId, from: ClassId, to: ClassId) {
        if let Some(iseq) = self.iseq_mut(func_id)
            && !iseq.cref_is_unique()
            && let Some(cref) = iseq.cref_of(from)
        {
            iseq.set_cref(to, cref);
        }
    }

    /// The class *to* has got the methods of *from*: a `def` in a method
    /// that defined in *from* defines in *to* there (CRuby's
    /// `rewrite_cref`).
    fn copy_method_crefs(&mut self, from: ClassId, to: ClassId) {
        let funcs: Vec<FuncId> = self.classes[to].own_func_ids().collect();
        for func_id in funcs {
            self.note_method_entry(to, func_id);
            if let Some(iseq) = self.iseq_mut(func_id)
                && let Some(mut cref) = iseq.cref_of(from).or(iseq.cref())
            {
                if cref.definee == from {
                    cref.definee = to;
                }
                iseq.set_cref(to, cref);
            }
        }
    }

    /// Poison every unit that carried a proof of a class across a call on
    /// the assumption that no instance of it acquires a singleton class,
    /// for the classes one of whose instances just did. The running frames of
    /// those units deopt at the class-version guard that follows each such
    /// call; their salvage refuses (`singleton_deps_hold`), so they are
    /// recompiled without the assumption.
    fn note_instance_singletons(&mut self) {
        if self.classes.new_instance_singletons.is_empty() {
            return;
        }
        let classes = std::mem::take(&mut self.classes.new_instance_singletons);
        let mut units = vec![];
        for class in classes {
            // Latch the class only when some unit relied on it: from then on
            // its proofs are not carried across calls, so a class whose
            // instances keep acquiring singleton classes costs each unit one
            // recompile, not one per acquisition.
            if let Some(set) = self.jit_deps.jit_singleton_deps.remove(&class) {
                self.classes[class].set_instance_singleton();
                units.extend(set);
            }
        }
        self.jit_poison_units(units);
    }

    /// Can an object proved to be of *class* stop being of it — by being
    /// given a singleton class? Not an immediate, a `Range` or a `Complex`
    /// (they cannot have one), not a class or module object (whose class is
    /// its metaclass, reasoned about elsewhere), and not an object whose
    /// class already is a singleton class.
    pub(crate) fn class_proof_may_break(&self, class: ClassId) -> bool {
        !matches!(
            class,
            NIL_CLASS
                | TRUE_CLASS
                | FALSE_CLASS
                | BOOL_CLASS
                | INTEGER_CLASS
                | BIGNUM_CLASS
                | FLOAT_CLASS
                | SYMBOL_CLASS
                | RANGE_CLASS
                | COMPLEX_CLASS
                | CLASS_CLASS
                | MODULE_CLASS
        ) && self[class]
            .try_get_module()
            .is_some_and(|m| m.is_singleton().is_none())
    }

    /// Does every class a unit carried a proof of across calls still have
    /// no instance with a singleton class? A salvage must not re-stamp a
    /// unit for which this fails.
    pub(crate) fn singleton_deps_hold(&self, deps: &[ClassId]) -> bool {
        deps.iter().all(|class| !self[*class].instance_singleton())
    }

    fn jit_poison_units(&mut self, units: Vec<JitUnitId>) {
        if units.is_empty() {
            return;
        }
        let mut labels = Vec::with_capacity(units.len());
        for (iseq_id, self_class, index) in units {
            let label = match index {
                None => self[iseq_id].get_jit_class_version(self_class),
                Some(index) => self[iseq_id]
                    .get_loop_jit_info(self_class, index)
                    .map(|info| info.class_version_label.clone()),
            };
            if let Some(label) = label {
                labels.push(label);
            }
        }
        CODEGEN.with(|codegen| {
            let mut codegen = codegen.borrow_mut();
            for label in &labels {
                // A unit poisoned since its last entry is poisoned already:
                // its word still reads the sentinel, and re-stamping it
                // (word, immediates, a protection flip on macOS) buys
                // nothing. Cold units would otherwise pay for every
                // definition of a name they resolved.
                let word = codegen.jit.get_label_address(label).as_ptr() as *const u32;
                // SAFETY: the label names the unit's 4-byte snapshot word,
                // emitted by `jit_compile` and alive for the process.
                if unsafe { *word } == crate::codegen::VERSION_IMM_SENTINEL as u32 {
                    continue;
                }
                #[cfg(feature = "jit-log")]
                crate::codegen::jit_stats::bump(&crate::codegen::jit_stats::JIT_UNITS_POISONED);
                codegen.set_class_version(crate::codegen::VERSION_IMM_SENTINEL as u32, label);
            }
        });
    }
}
