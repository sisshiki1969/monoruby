//! The JIT half of an [`ISeqInfo`]: the compiled bodies of an iseq, the
//! salvage records that let a version-guard failure keep them, and the
//! bookkeeping that installs, evicts and invalidates them.

use super::*;
use alloc::GC;

///
/// One method call the JIT resolved at compile time, recorded so that a
/// later class-version bump can be *repaired* instead of forcing a
/// recompile: if every entry still resolves to the same `FuncId`, the
/// compiled code is still correct and only needs the new version stamped
/// into it (`Store::update_inline_cache`).
///
/// The refinement set is part of the record because it is part of the
/// question the compiler asked. Without it the repair would re-ask the
/// *unrefined* question after a `using` moved the version, confirm the
/// unrefined answer, and re-validate machine code that must now dispatch
/// into the refinement — see `doc/refinements.md` §3.4.
///
#[derive(Debug, Clone, Copy, PartialEq)]
pub struct InlineCacheEntry {
    pub recv_class: CachedClass,
    /// `None` for a `super` call site.
    pub name: Option<IdentId>,
    /// For a `super` site, the method body whose `super` the compiler
    /// resolved (`JitContext::jit_check_super`'s `mother`) — the site's
    /// own iseq's, which for a specialized callee is not the unit's root.
    /// The JIT compiles only frame-independent `super` sites (one
    /// occurrence of the body in the ancestry, not a `define_method`
    /// body), so the salvage can re-ask the question from this alone.
    pub super_of: Option<FuncId>,
    pub refinements: RefinementSetId,
    /// The resolution the code was compiled against — `None` for a site
    /// compiled as the `method_missing` dispatch because the class had
    /// no such method. That is as much an assumption as a hit: a later
    /// definition of the name changes what the site must do, so the
    /// record has to name it, and a salvage re-validates that it is
    /// *still* missing.
    pub func_id: Option<FuncId>,
    /// The visibility the method had when the site was compiled as a call
    /// of it: `private :name` on a public method leaves the resolution
    /// what it was and turns the call into a NoMethodError, so a salvage
    /// re-validates this too. `None` for a record whose code does not
    /// depend on it (a `super`, a missing method, a resolution folded
    /// without a call).
    pub visibility: Option<Visibility>,
    /// The class of `self` of the frame the site is in, for a record with
    /// a *visibility*: a protected method is the caller's to call or not
    /// (`Store::visibility_from`), so the salvage asks for the visibility
    /// as that frame sees it. A unit holds frames of several classes once
    /// a callee is inlined, which is why the unit's own class cannot
    /// stand in.
    pub caller: Option<ClassId>,
}

#[derive(Debug, Clone)]
pub struct JitInfo {
    pub entry: DestLabel,
    pub class_version_label: DestLabel,
    pub inline_cache_map: Vec<InlineCacheEntry>,
    /// Classes whose proofs the unit carried across a call on the
    /// assumption that none of their instances gets a singleton class
    /// (`ClassInfo::instance_singleton`). Salvage refuses once one has.
    pub singleton_deps: Vec<ClassId>,
    pub const_map: ConstSalvageMap,
}

/// The salvage-relevant half of a loop (OSR) compilation unit — see
/// [`ISeqJitState::loop_info`]. Loops need no `entry` label here: the entry
/// address lives in the `LoopStart` operand itself.
#[derive(Debug, Clone)]
pub struct LoopJitInfo {
    pub class_version_label: DestLabel,
    pub inline_cache_map: Vec<InlineCacheEntry>,
    /// See [`JitInfo::singleton_deps`].
    pub singleton_deps: Vec<ClassId>,
    pub const_map: ConstSalvageMap,
}

/// One constant the JIT folded at compile time: the site it came from, the
/// full cache tuple the fold relied on, and the names whose redefinition
/// could change the site's resolution (the final name plus every path
/// qualifier). See [`ConstSalvageMap`].
#[derive(Debug, Clone)]
pub struct ConstFoldSite {
    pub id: ConstSiteId,
    pub cache: ConstCache,
    pub names: Vec<IdentId>,
}

/// The constant-fold half of a compilation unit's salvage record.
///
/// A `GuardConstVersion` failure only says "some constant event happened
/// somewhere"; this record lets the recompile entry prove the unit's folds
/// are still exact and *sync* the unit instead:
///
/// 1. **Per-name fast path** — every event that bumps the global const
///    version also bumps a per-name epoch ([`crate::globals::const_epoch`]).
///    If none of the folded names' epochs moved (and the wildcard didn't),
///    no fold can have changed: patch `version_word` to the current global
///    version and keep the code.
/// 2. **Value re-check** — for a site whose name *was* touched, compare the
///    fold against the site's VM inline cache: the deopted executions that
///    precede a salvage retry re-run the site in the VM, refreshing its
///    cache at the current version. If the refreshed tuple matches the
///    fold, the assignment wrote the same value — sync as above. Otherwise
///    recompile.
///
/// `version_word` is the unit's single patchable snapshot word: every
/// `GuardConstVersion` / `GuardConstVersionSpecialized` in the unit
/// (children included — one compilation is atomic at one const version)
/// compares the global counter against it.
#[derive(Debug, Clone, Default)]
pub struct ConstSalvageMap {
    /// Deduped folded names with their per-name epochs at compile time.
    pub name_epochs: Vec<(IdentId, u64)>,
    /// Wildcard epoch at compile time (bumped by nameless events:
    /// `include`/`prepend`).
    pub wildcard: u64,
    pub sites: Vec<ConstFoldSite>,
    /// The unit's const-version snapshot word, `None` when the unit folded
    /// no constants (no guard emitted, nothing to salvage).
    pub version_word: Option<DestLabel>,
    /// Consecutive tier-2 *stale* deferrals (the suspect site's VM cache had
    /// not yet been refreshed at the current version, so the salvage asked
    /// for a plain deopt to let the VM re-run the site). Bounded so a fold
    /// whose site never re-executes in the interpreter can't defer forever;
    /// reset on every successful salvage.
    pub stale_defers: u8,
}

/// Outcome of a const-version salvage attempt (see
/// [`crate::globals::store::Store::salvage_const_unit`]).
pub enum ConstSalvage {
    /// Every fold validated — patch this word to the current version.
    Healed(DestLabel),
    /// A suspect site's VM cache is not yet refreshed: deopt this invocation
    /// to the VM (which re-runs the site) and retry on the next miss.
    Defer,
    /// A fold's value changed (or deferral ran out) — recompile.
    Recompile,
}

impl alloc::GC<RValue> for ConstSalvageMap {
    fn mark(&self, alloc: &mut alloc::Allocator<RValue>) {
        for site in &self.sites {
            site.cache.mark(alloc);
        }
    }
}

///
/// What the JIT keeps per iseq (`ISeqInfo::jit`).
///
#[derive(Clone, Default)]
pub(crate) struct ISeqJitState {
    ///
    /// JIT code info for each class of *self*.
    ///
    pub(in crate::globals::store) entry: HashMap<ClassId, JitInfo>,
    ///
    /// The first guard of the class-guard chain at this method's entry
    /// (x86-64: its address; aarch64: the address of the wrapper's
    /// dispatch slot, which holds it). 0 while nothing is compiled.
    ///
    pub(in crate::globals::store) chain_head: u64,
    ///
    /// The class → entry table the entry dispatches through once the
    /// chain is long (see `class_dispatch.rs`).
    ///
    pub(in crate::globals::store) class_dispatch: Option<ClassDispatch>,
    ///
    /// Whether this ISeq is already on `Store::jit_iseqs` — the list the GC
    /// walks instead of every ISeq. Set once, when the first compiled unit is
    /// recorded; an eviction (BOP redefinition clears both maps) leaves the
    /// entry in place, which only costs an empty visit.
    ///
    pub(in crate::globals::store) on_jit_list: bool,
    /// Per-loop (OSR) compilation units, keyed by `(self_class, LoopStart
    /// index)`: the inline-cache map and shared class-version word of the
    /// last installed loop body, so a class-version guard failure can be
    /// *salvaged* (re-resolve, patch the word) exactly like a whole-method
    /// unit. Dropped together with the code it describes
    /// (`drop_jit_code`).
    pub(in crate::globals::store) loop_info: HashMap<(ClassId, BcIndex), LoopJitInfo>,
    /// aarch64 only: per-self-class address of the indirect-dispatch slot
    /// (the wrapper's / a class-guard chain link's heap word). Recorded at
    /// `compile_patch` so the recompiler can overwrite the slot in place
    /// (aarch64 installs JIT code via this slot, not x86 branch patching).
    #[cfg(target_arch = "aarch64")]
    pub(in crate::globals::store) slot: HashMap<ClassId, u64>,
    /// aarch64 only: per-self-class address of the *guard-free* dispatch slot
    /// — a heap-leaked `u64` holding the current specialized `jit_entry`
    /// address (past the wrapper's counter logic and the class-guard chain).
    /// JIT call sites whose receiver class is statically known (and already
    /// guarded at the call site) dispatch through this slot, skipping the
    /// wrapper's redundant `self.class` re-guard — the aarch64 analogue of
    /// x86's direct `call` into the guard-free entry via its `patch_point`.
    /// `compile_patch` publishes it, `recompile_method` re-points it at the
    /// recompiled body (the analogue of x86 repatching `patch_point`), and
    /// `invalidate_jit_code` zeroes it (callers then fall back to the wrapper
    /// codeptr).
    #[cfg(target_arch = "aarch64")]
    pub(in crate::globals::store) guard_free_slot: HashMap<ClassId, u64>,
    /// x86-64 only: per self class, the `call`s through this iseq's wrapper
    /// made by callers that proved the receiver class before this iseq had
    /// a body for it (`Codegen::late_direct_calls`). `compile_patch` points
    /// them at the class's `patch_point` — the entry earlier-compiled
    /// callers reach with a direct `call` — once the body exists.
    #[cfg(target_arch = "x86_64")]
    pub(in crate::globals::store) late_direct_calls: HashMap<ClassId, Vec<u64>>,
    /// x86-64 only: the `patch_point`s (`JitInfo::entry`) of the bodies
    /// [`Self::drop_jit_code`] has just dropped, until the code generator
    /// points them at the function's own entry
    /// (`Codegen::retire_patch_points`). Callers that proved the receiver
    /// class `call` a `patch_point` directly, and nothing else would stop
    /// them entering a body that is gone (aarch64's twin: the guard-free
    /// slots are zeroed).
    #[cfg(target_arch = "x86_64")]
    pub(in crate::globals::store) retired_patch_points: Vec<DestLabel>,
    /// Bounded per-self-class warm-up profile used to decide *which* receiver
    /// class is hot enough to specialize for. Without it, the first call that
    /// trips the global warm-up counter compiles for whatever class happens to
    /// be current — so a hot loop that calls a method on a fresh `Class.new`
    /// object every iteration compiles the method once per (singleton-class of
    /// each) class. Capped so transient classes evict each other and never
    /// accumulate. See `profile_self_class`.
    pub(in crate::globals::store) class_profile: Vec<(ClassId, u32)>,
    /// Permanently un-JIT-able: the front-end bailed on this body. Distinct
    /// from having its compiled code thrown away (see `evict_jit_code`),
    /// which is recoverable — the body recompiles on its next warm-up.
    pub(in crate::globals::store) invalidated: bool,
    /// The `(class, operator)` basic-op invariants the compiled bodies of
    /// this iseq inlined without a runtime guard, unioned across self
    /// classes. Recorded by `JitContext::assume_basic_op`; read by
    /// `set_bop_redefine` to decide whether a redefinition invalidates this
    /// body at all. Empty means no compiled body ever leaned on a basic op,
    /// so no redefinition can make one stale.
    pub(in crate::globals::store) bop_deps: Vec<(ClassId, IdentId)>,
    /// How many times a basic-op redefinition has thrown this iseq's
    /// compiled code away (`evict_jit_code`). A compiled poll site
    /// compares it across the poll (`executor::execute_gc`): a frame
    /// whose body was evicted while it was suspended at the poll is the
    /// one frame the eviction walk cannot convert — it is the innermost,
    /// and a frame is rewritten through the return address its callee
    /// holds — so it leaves for the interpreter from the poll itself.
    pub(in crate::globals::store) bop_evictions: u32,
}

impl ISeqJitState {
    /// The const folds of the salvage records hold Values (see
    /// `ISeqInfo`'s `mark`).
    pub(super) fn mark(&self, alloc: &mut alloc::Allocator<RValue>) {
        self.entry
            .values()
            .for_each(|info| info.const_map.mark(alloc));
        self.loop_info
            .values()
            .for_each(|info| info.const_map.mark(alloc));
    }
}

impl ISeqInfo {
    pub(crate) fn add_jit_code(
        &mut self,
        self_class: ClassId,
        entry: DestLabel,
        class_version_label: DestLabel,
    ) -> Option<JitInfo> {
        self.jit.entry.insert(
            self_class,
            JitInfo {
                entry,
                class_version_label,
                inline_cache_map: Vec::new(),
                singleton_deps: Vec::new(),
                const_map: ConstSalvageMap::default(),
            },
        )
    }

    /// The number of self classes this method is compiled for.
    pub(crate) fn jit_entry_len(&self) -> usize {
        self.jit.entry.len()
    }

    /// The entry labels of every compiled self class.
    #[cfg(target_arch = "x86_64")]
    pub(crate) fn jit_entries(&self) -> impl Iterator<Item = (ClassId, &DestLabel)> {
        self.jit
            .entry
            .iter()
            .map(|(class, info)| (*class, &info.entry))
    }

    /// aarch64 only: the guard-free dispatch slot of every compiled self
    /// class.
    #[cfg(target_arch = "aarch64")]
    pub(crate) fn jit_guard_free_slots(&self) -> impl Iterator<Item = (ClassId, u64)> + '_ {
        self.jit
            .guard_free_slot
            .iter()
            .map(|(class, slot)| (*class, *slot))
    }

    pub(crate) fn jit_chain_head(&self) -> u64 {
        self.jit.chain_head
    }

    pub(crate) fn set_jit_chain_head(&mut self, head: u64) {
        self.jit.chain_head = head;
    }

    pub(crate) fn class_dispatch_mut(&mut self) -> Option<&mut ClassDispatch> {
        self.jit.get_mut()?.class_dispatch.as_mut()
    }

    pub(crate) fn set_class_dispatch(&mut self, dispatch: ClassDispatch) {
        self.jit.class_dispatch = Some(dispatch);
    }

    #[cfg(target_arch = "x86_64")]
    pub(crate) fn dump_jit_enntry(&self) {
        eprintln!("{:?}", self.jit.entry);
    }

    /// aarch64 only: record the indirect-dispatch slot address for a self
    /// class (see `ISeqJitState::slot`). Called from `compile_patch` after publishing
    /// the compiled guard stub into the slot.
    #[cfg(target_arch = "aarch64")]
    pub(crate) fn set_jit_slot(&mut self, self_class: ClassId, slot: u64) {
        self.jit.slot.insert(self_class, slot);
    }

    /// aarch64 only: the dispatch-slot address for a self class, if compiled.
    #[cfg(target_arch = "aarch64")]
    pub(crate) fn get_jit_slot(&self, self_class: ClassId) -> Option<u64> {
        self.jit.slot.get(&self_class).copied()
    }

    /// aarch64 only: record the *guard-free* dispatch-slot address for a self
    /// class (see `ISeqJitState::guard_free_slot`). Called from `compile_patch` after
    /// the specialized body is finalized — and only on the FIRST publish for
    /// this class: callers bake the slot address into their code, so a
    /// republish must update the existing word in place (`compile_patch` does
    /// that), never insert a fresh one — an orphaned old cell would be
    /// invisible to `invalidate_jit_code`'s zeroing and the recompiler's
    /// re-pointing.
    #[cfg(target_arch = "aarch64")]
    pub(crate) fn set_jit_guard_free_slot(&mut self, self_class: ClassId, slot: u64) {
        let old = self.jit.guard_free_slot.insert(self_class, slot);
        debug_assert!(
            old.is_none(),
            "guard-free slot republished for {self_class:?}: the old cell is now orphaned"
        );
    }

    /// Remember a call site that proved its receiver to be `class` before
    /// this iseq had a body for it (`Codegen::late_direct_calls`).
    ///
    /// x86-64: `addr` is the site's `call rel32` through the wrapper, which
    /// [`Self::take_late_direct_calls`] hands to `compile_patch`.
    ///
    /// aarch64: `addr` is the guard-free slot the site reads, made zero (so
    /// the site takes the wrapper) for the pair. It becomes the pair's slot,
    /// which `compile_patch` fills — unless the pair got one meanwhile; the
    /// site's slot then stays zero and the site keeps taking the wrapper.
    pub(crate) fn add_late_direct_call(&mut self, class: ClassId, addr: u64) {
        if self.jit.invalidated {
            return;
        }
        #[cfg(target_arch = "x86_64")]
        if !self.jit.entry.contains_key(&class) {
            self.jit
                .late_direct_calls
                .entry(class)
                .or_default()
                .push(addr);
        }
        #[cfg(target_arch = "aarch64")]
        self.jit.guard_free_slot.entry(class).or_insert(addr);
    }

    /// x86-64 only: the waiting calls of [`Self::add_late_direct_call`] for
    /// `class`, now that it has a body.
    #[cfg(target_arch = "x86_64")]
    pub(crate) fn take_late_direct_calls(&mut self, class: ClassId) -> Vec<u64> {
        self.jit
            .get_mut()
            .and_then(|jit| jit.late_direct_calls.remove(&class))
            .unwrap_or_default()
    }

    /// x86-64 only: the `patch_point`s of the bodies dropped since the last
    /// call (see the field).
    #[cfg(target_arch = "x86_64")]
    pub(crate) fn take_retired_patch_points(&mut self) -> Vec<DestLabel> {
        self.jit
            .get_mut()
            .map(|jit| std::mem::take(&mut jit.retired_patch_points))
            .unwrap_or_default()
    }

    /// aarch64 only: the guard-free dispatch-slot address for a self class,
    /// if compiled or awaited by a caller (a zero slot until compiled, see
    /// [`Self::add_late_direct_call`]). `None` once invalidated (the slots are also zeroed then,
    /// but new call-site lowering must stop resolving them entirely).
    #[cfg(target_arch = "aarch64")]
    pub(crate) fn get_jit_guard_free_slot(&self, self_class: ClassId) -> Option<u64> {
        if self.jit.invalidated {
            return None;
        }
        self.jit.guard_free_slot.get(&self_class).copied()
    }

    pub(crate) fn get_cache_map(&self, self_class: ClassId) -> Option<&Vec<InlineCacheEntry>> {
        self.jit
            .entry
            .get(&self_class)
            .map(|info| &info.inline_cache_map)
    }

    /// The whole-method unit's [`JitInfo::singleton_deps`].
    pub(crate) fn get_singleton_deps(&self, self_class: ClassId) -> Option<&[ClassId]> {
        self.jit
            .entry
            .get(&self_class)
            .map(|info| info.singleton_deps.as_slice())
    }

    /// Replace the whole-method unit's salvage record for `self_class` with
    /// the freshly compiled body's: its inline caches, its const folds, and
    /// — critically — the class-version word *this* body reads.
    ///
    /// The version label must be refreshed on every republish. A salvage
    /// stamps the label found here (`get_jit_class_version`), so a record
    /// still naming a superseded compile's cell would "heal" a word no live
    /// body reads: the guard fails again on the very next call, forever.
    /// (The loop twin, `set_loop_jit_info`, has always replaced all three.)
    pub(crate) fn set_salvage_record(
        &mut self,
        self_class: ClassId,
        class_version_label: DestLabel,
        cache: Vec<InlineCacheEntry>,
        singleton_deps: Vec<ClassId>,
        const_map: ConstSalvageMap,
    ) {
        self.jit.entry.get_mut(&self_class).map(|info| {
            info.class_version_label = class_version_label;
            info.inline_cache_map = cache;
            info.singleton_deps = singleton_deps;
            info.const_map = const_map;
        });
    }

    /// The const-fold salvage record of the whole-method unit for
    /// `self_class`, mutable so a successful salvage can refresh its
    /// epoch snapshots in place. `None` once invalidated.
    pub(crate) fn get_const_map_mut(
        &mut self,
        self_class: ClassId,
    ) -> Option<&mut ConstSalvageMap> {
        if self.jit.invalidated {
            return None;
        }
        self.jit
            .entry
            .get_mut(&self_class)
            .map(|info| &mut info.const_map)
    }

    /// The loop twin of [`Self::get_const_map_mut`].
    pub(crate) fn get_loop_const_map_mut(
        &mut self,
        self_class: ClassId,
        index: BcIndex,
    ) -> Option<&mut ConstSalvageMap> {
        if self.jit.invalidated {
            return None;
        }
        self.jit
            .loop_info
            .get_mut(&(self_class, index))
            .map(|info| &mut info.const_map)
    }

    pub(crate) fn jit_invalidated(&self) -> bool {
        self.jit.invalidated
    }

    /// Union in the invariants a freshly compiled body leaned on.
    pub(crate) fn add_bop_deps(&mut self, deps: Vec<(ClassId, IdentId)>) {
        for dep in deps {
            if !self.jit.bop_deps.contains(&dep) {
                self.jit.bop_deps.push(dep);
            }
        }
    }

    /// Did any compiled body of this iseq inline `class#name`?
    pub(crate) fn depends_on_bop(&self, class: ClassId, name: IdentId) -> bool {
        self.jit.bop_deps.contains(&(class, name))
    }

    /// Throw away this iseq's compiled code because a basic op it inlined was
    /// redefined. Unlike [`Self::invalidate_jit_code`] this is *recoverable*:
    /// the body is compilable again, and the recompile will route the
    /// redefined operator through a real call while keeping every other
    /// inline path. The recorded dependencies go with the code they described.
    pub(crate) fn evict_jit_code(&mut self) {
        self.jit.bop_deps.clear();
        self.drop_jit_code();
        self.clear_loop_jit_entries();
        self.jit.bop_evictions = self.jit.bop_evictions.wrapping_add(1);
    }

    /// See the field: the count a compiled poll site snapshots.
    pub(crate) fn bop_evictions(&self) -> u32 {
        self.jit.bop_evictions
    }

    ///
    /// Forget every compiled OSR loop body of this iseq.
    ///
    /// A loop body's entry address lives in the bytecode itself, in the
    /// `LoopStart` operand at `[pc+8]`, where nothing else can reach it —
    /// which is why a basic-op redefinition used to disable `loop_start`
    /// process-wide rather than per iseq. Zeroing the operand puts the site
    /// back in its "not compiled yet" state, so the next iteration
    /// recompiles instead of branching into a body that inlined an operator
    /// which has since been replaced.
    ///
    /// The operand is tri-state: `0` not compiled, `1` a sentinel meaning
    /// the compile bailed and must never be retried, anything else the real
    /// entry. Only the third case is cleared — resetting the sentinel would
    /// make a bailing loop re-attempt its (failed, expensive) compile on
    /// every threshold crossing.
    ///
    /// The hit counter at `[pc+0]` is deliberately left at its threshold, so
    /// the recompile happens on the next iteration rather than after another
    /// warm-up.
    ///
    fn clear_loop_jit_entries(&self) {
        for bc in self.bytecode() {
            if bc.op() != Some(Opcode::LoopStart) {
                continue;
            }
            match bc.op2() {
                0 | 1 => {}
                _ => BytecodePtr::from_bc(bc).write2(0),
            }
        }
    }

    /// Does this method have a compiled whole-method body for some self
    /// class (so its entry runs a class-guard chain)?
    pub(crate) fn has_jit_entry(&self) -> bool {
        !self.jit.entry.is_empty()
    }

    #[cfg(feature = "jit-log")]
    pub(crate) fn jit_entry_classes(&self) -> Vec<ClassId> {
        self.jit.entry.keys().copied().collect()
    }

    pub(crate) fn get_jit_entry(&self, self_class: ClassId) -> Option<DestLabel> {
        if self.jit.invalidated {
            return None;
        }
        self.jit
            .entry
            .get(&self_class)
            .map(|info| info.entry.clone())
    }

    pub(crate) fn get_jit_class_version(&self, self_class: ClassId) -> Option<DestLabel> {
        self.jit
            .entry
            .get(&self_class)
            .map(|info| info.class_version_label.clone())
    }

    /// Record the salvage info of a freshly installed loop body (replacing
    /// any previous body's for the same `(self_class, LoopStart)` site).
    pub(crate) fn set_loop_jit_info(
        &mut self,
        self_class: ClassId,
        index: BcIndex,
        class_version_label: DestLabel,
        inline_cache_map: Vec<InlineCacheEntry>,
        singleton_deps: Vec<ClassId>,
        const_map: ConstSalvageMap,
    ) {
        self.jit.loop_info.insert(
            (self_class, index),
            LoopJitInfo {
                class_version_label,
                inline_cache_map,
                singleton_deps,
                const_map,
            },
        );
    }

    pub(crate) fn get_loop_jit_info(
        &self,
        self_class: ClassId,
        index: BcIndex,
    ) -> Option<&LoopJitInfo> {
        if self.jit.invalidated {
            return None;
        }
        self.jit.loop_info.get(&(self_class, index))
    }

    /// Permanently give up on JIT-compiling this iseq (the front-end bailed).
    pub(crate) fn invalidate_jit_code(&mut self) {
        self.jit.invalidated = true;
        self.drop_jit_code();
        // No body will come for the waiting calls to be pointed at.
        #[cfg(target_arch = "x86_64")]
        self.jit.late_direct_calls.clear();
    }

    /// Detach every compiled body of this iseq so nothing can branch into it
    /// again. Shared by the permanent [`Self::invalidate_jit_code`] and the
    /// recoverable [`Self::evict_jit_code`]; on its own it says nothing about
    /// whether the iseq may be compiled again.
    fn drop_jit_code(&mut self) {
        if !self.jit.is_allocated() {
            // Never compiled, never profiled: nothing to detach.
            return;
        }
        // The direct callers' way in to each body goes with it: leave the
        // `patch_point`s for the code generator to point at the function's
        // entry (`Codegen::retire_patch_points`).
        #[cfg(target_arch = "x86_64")]
        {
            let jit = &mut *self.jit;
            jit.retired_patch_points
                .extend(jit.entry.drain().map(|(_, info)| info.entry));
        }
        self.jit.entry.clear();
        // The entry stops going to the chain (x86-64: the callers of this
        // function put the wrapper's jump back; aarch64: the slots are
        // zeroed below), and with it to the table's stub. The table itself
        // is leaked, like the code that reads it.
        self.jit.chain_head = 0;
        self.jit.class_dispatch = None;
        self.jit.loop_info.clear();
        self.jit.class_profile.clear();
        #[cfg(target_arch = "aarch64")]
        {
            // aarch64 has no entry-reversion pass (x86 reverts every compiled
            // method entry to `vm_entry` via `apply_jmp_patch_address` in
            // `set_bop_redefine`). Its compiled methods are instead reached
            // through a heap-leaked dispatch slot (see `arch/aarch64/wrapper.rs`
            // + `compile_patch`). Zero each tracked slot so an already-compiled
            // method stops branching into its now-stale JIT body — which may
            // have folded a basic-op result or inlined integer arithmetic that a
            // BOP redefinition has invalidated — and falls back to the VM on its
            // next call. The slots are plain data words read with `ldr`, so a
            // bare store suffices; no I-cache maintenance is needed (that is only
            // required when patching instructions).
            for &slot_addr in self.jit.slot.values() {
                // SAFETY: each value is a heap-leaked `u64` (a wrapper or
                // class-guard-chain dispatch word) recorded by `set_jit_slot`;
                // it is leaked for the process lifetime, so the pointer is always
                // valid to write, and the write races nothing (method-table
                // mutation happens under the GVL).
                unsafe { *(slot_addr as *mut u64) = 0 };
            }
            self.jit.slot.clear();
            // Guard-free dispatch slots too: a zeroed slot makes the caller's
            // `cbz` fallback take the wrapper codeptr (whose own dispatch word
            // was just zeroed above → VM). Callers are themselves invalidated
            // on the paths that matter, so this is defense in depth.
            for &slot_addr in self.jit.guard_free_slot.values() {
                // SAFETY: heap-leaked `u64` recorded by `set_jit_guard_free_slot`;
                // same lifetime/race argument as `slot` above.
                unsafe { *(slot_addr as *mut u64) = 0 };
            }
            self.jit.guard_free_slot.clear();
        }
    }

    /// Record one warm-up sample of *self_class* for this iseq and report
    /// whether that class has now been seen enough times to justify compiling
    /// a specialization for it.
    ///
    /// The profile is a small bounded set: a class must be sampled
    /// `PROFILE_THRESHOLD` times before it is considered hot. Because the
    /// sampler runs only when the stub's warm-up counter expires (every
    /// `count_start_compile()` calls), a receiver class that is used for just a
    /// single call — e.g. every `Class.new` object in a hot loop — is sampled
    /// at most once and is evicted by later classes, so it never reaches the
    /// threshold and is never compiled for. A genuinely hot (mono- or modestly
    /// polymorphic) receiver is sampled repeatedly and crosses the threshold.
    pub(crate) fn profile_self_class(&mut self, class: ClassId) -> bool {
        const PROFILE_CAP: usize = 8;
        const PROFILE_THRESHOLD: u32 = 2;
        let prof = &mut self.jit.class_profile;
        if let Some(idx) = prof.iter().position(|(c, _)| *c == class) {
            prof[idx].1 += 1;
            if prof[idx].1 >= PROFILE_THRESHOLD {
                // hot: drop the profile entry (the class is about to be
                // compiled and will fast-path the guard from now on).
                prof.remove(idx);
                return true;
            }
            return false;
        }
        if prof.len() >= PROFILE_CAP {
            prof.remove(0);
        }
        prof.push((class, 1));
        false
    }
}
