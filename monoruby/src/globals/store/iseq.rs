use indexmap::IndexMap;

use super::*;
use crate::{
    basic_block::{BasicBlockId, BasicBlockInfo},
    bytecodegen::BcIndex,
};

#[derive(Clone, Debug)]
struct ExceptionMapEntry {
    range: std::ops::Range<BcIndex>, // range of capturing exception
    /// Identifies the `begin` region this entry belongs to, unique within
    /// the iseq. Read only by [`ISeqInfo::active_entries`], to tell the
    /// regions a replayed `ensure` body runs *outside* of from the ones it
    /// is still inside.
    region_id: u32,
    rescue_pc: Option<BcIndex>, // rescue destination pc
    ensure_pc: Option<BcIndex>, // ensure destination pc
    error_slot: Option<SlotId>, // a slot where an error object is assigned
    // The region's rescue-clause span (matching code + clause bodies).
    // A frame suspended in it has `$!` set to the caught exception; a
    // non-local exit (block `return` / `break`) unwinding this frame
    // restores `$!` from `errinfo_slot` (the region-entry save).
    rescue_range: Option<std::ops::Range<BcIndex>>,
    errinfo_slot: Option<SlotId>,
}

impl ExceptionMapEntry {
    fn new(
        range: std::ops::Range<BcIndex>,
        region_id: u32,
        rescue_pc: Option<BcIndex>,
        ensure_pc: Option<BcIndex>,
        error_slot: Option<SlotId>,
        rescue_range: Option<std::ops::Range<BcIndex>>,
        errinfo_slot: Option<SlotId>,
    ) -> Self {
        ExceptionMapEntry {
            range,
            region_id,
            rescue_pc,
            ensure_pc,
            error_slot,
            rescue_range,
            errinfo_slot,
        }
    }
}

///
/// ID of ISEQ.
///
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[repr(transparent)]
pub struct ISeqId(usize);

impl From<ISeqId> for usize {
    fn from(id: ISeqId) -> usize {
        id.0
    }
}

impl ISeqId {
    pub const fn new(id: usize) -> Self {
        Self(id)
    }

    pub fn get(&self) -> usize {
        self.0
    }
}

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
/// [`ISeqInfo::loop_jit_info`]. Loops need no `entry` label here: the entry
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
/// Hint for ISeq optimization.
/// When an ISeq is detected as a trivial method during bytecode compilation,
/// the interpreter and JIT can skip method frame creation.
///
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum ISeqHint {
    /// Normal method, no optimization hint.
    Normal,
    /// Always returns the same constant value (e.g. `def nil?; false; end`).
    ConstReturn(Immediate),
    /// Always returns self (e.g. `def to_s; self; end`).
    SelfReturn,
    /// Always returns its n-th positional argument, unchanged (e.g.
    /// `def itself(x) = x`, `define_method(:id) { |v| v }`). `n` indexes
    /// the leading required parameters only, so the argument is in slot
    /// `n` of every call that binds; `ARG_RETURN_MAX` bounds it so the
    /// wrappers' frame loads stay within a short immediate offset.
    ArgReturn(usize),
}

/// The largest `ISeqHint::ArgReturn` index the detector produces.
pub const ARG_RETURN_MAX: usize = 16;

///
/// One iseq's heap footprint, broken down by table.
///
#[derive(Default, Clone, Copy)]
pub(crate) struct ISeqHeapSize {
    pub insts: usize,
    pub bytecode: usize,
    pub sourcemap: usize,
    pub sp: usize,
    pub bb: crate::basic_block::BbHeapSize,
    pub callsite_map: usize,
    pub locals: usize,
    pub jit_entry: usize,
    pub other: usize,
}

impl std::ops::AddAssign for ISeqHeapSize {
    fn add_assign(&mut self, o: Self) {
        self.insts += o.insts;
        self.bytecode += o.bytecode;
        self.sourcemap += o.sourcemap;
        self.sp += o.sp;
        self.bb += o.bb;
        self.callsite_map += o.callsite_map;
        self.locals += o.locals;
        self.jit_entry += o.jit_entry;
        self.other += o.other;
    }
}

///
/// An event trace mode raises in front of the instruction *idx*, with
/// the line it is reported at (`builtins::tracepoint::TraceSites`).
///
#[derive(Debug, Clone, Copy, PartialEq)]
pub(crate) struct TraceSite {
    pub idx: u32,
    pub line: u32,
    pub kind: TraceSiteKind,
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub(crate) enum TraceSiteKind {
    /// `:line`: a statement starts here on a line other than the last
    /// one announced in this body (prism's `PM_NODE_FLAG_NEWLINE`).
    Line,
    /// `:rescue`: where a `rescue` clause goes on once it has matched.
    /// Not raised from here but by the match itself
    /// (`runtime::rescue_matched`), in trace mode or out of it: the
    /// site says which line the clause reports.
    Rescue,
    /// Not an event: the `Ret` of a `return` statement, whose line
    /// `:return` reports.
    Return,
}

///
/// Information of instruction sequences.
///
#[derive(Clone)]
pub struct ISeqInfo {
    ///
    /// *FuncId* of this function.
    ///
    func_id: FuncId,
    ///
    /// Mother method.
    ///
    mother: (ISeqId, usize),
    ///
    /// outer ISeqId.
    ///
    pub outer: Option<ISeqId>,
    ///
    /// Whether this ISeq is a `def`-transparent eval frame: a `def`
    /// in `eval`'d (or `binding.eval`'d) source behaves as if written
    /// at the eval site, so the definee search walks out of this
    /// frame. `class_eval` / `instance_eval` string bodies are *not*
    /// transparent — they anchor `def` to their receiver (via the
    /// runtime cref the builtin pushes), and reset this flag in
    /// `compile_script_eval`.
    ///
    pub(crate) is_eval: bool,
    ///
    /// Whether this ISeq is the body of any `eval`-family string
    /// (`Kernel#eval`, `Binding#eval`, `class_eval` / `instance_eval`
    /// with a string). Such a body is a transparent frame in a
    /// backtrace: it is labelled like the frame the eval was written in,
    /// and does not count as a block level. Unlike [`Self::is_eval`],
    /// receiver-anchored evals keep it (#2360).
    ///
    pub(crate) eval_body: bool,
    ///
    /// Name of this function.
    ///
    name: Option<IdentId>,
    ///
    /// Bytecode.
    ///
    bytecode: Option<Pin<Box<[Bytecode]>>>,
    ///
    /// Location of the function in a source code.
    ///
    pub loc: Loc,
    ///
    /// Source map.
    ///
    pub sourcemap: Vec<Loc>,
    ///
    /// Valid temp register information.
    ///
    pub(crate) sp: Vec<SlotId>,
    ///
    /// Exception handling map.
    ///
    exception_map: Vec<ExceptionMapEntry>,
    ///
    /// Spans holding an inline copy of an `ensure` body, replayed ahead of
    /// an exit that leaves the region, each with the ids of the regions
    /// that copy runs outside of.
    ///
    /// The copy sits lexically inside the regions it replays, so without
    /// this the table would hand a raise there back to the region whose
    /// body is running — and that body would run a second time. A region
    /// written *inside* the body is a region of its own and stays active,
    /// which is why this names regions rather than counting levels.
    ///
    replay_spans: Vec<(std::ops::Range<BcIndex>, Vec<u32>)>,
    ///
    /// Information of parameters.
    ///
    pub(crate) args: ParamsInfo,
    ///
    /// Name of local variables
    ///
    pub(crate) locals: indexmap::IndexMap<IdentId, bytecodegen::BcLocal>,
    ///
    /// The number of non-temporary registers.
    ///
    pub non_temp_num: u16,
    ///
    /// The number of temporary registers.
    ///
    pub temp_num: u16,
    ///
    /// Lexical module stack of this method.
    ///
    pub lexical_context: Vec<ClassId>,
    ///
    /// Source code information.
    ///
    pub sourceinfo: SourceInfoRef,
    ///
    /// JIT code info for each class of *self*.
    ///
    pub(super) jit_entry: HashMap<ClassId, JitInfo>,
    ///
    /// The first guard of the class-guard chain at this method's entry
    /// (x86-64: its address; aarch64: the address of the wrapper's
    /// dispatch slot, which holds it). 0 while nothing is compiled.
    ///
    pub(super) jit_chain_head: u64,
    ///
    /// The class → entry table the entry dispatches through once the
    /// chain is long (see `class_dispatch.rs`).
    ///
    pub(super) class_dispatch: Option<ClassDispatch>,
    ///
    /// Whether this ISeq is already on `Store::jit_iseqs` — the list the GC
    /// walks instead of every ISeq. Set once, when the first compiled unit is
    /// recorded; an eviction (BOP redefinition clears both maps) leaves the
    /// entry in place, which only costs an empty visit.
    ///
    pub(super) on_jit_list: bool,
    /// Per-loop (OSR) compilation units, keyed by `(self_class, LoopStart
    /// index)`: the inline-cache map and shared class-version word of the
    /// last installed loop body, so a class-version guard failure can be
    /// *salvaged* (re-resolve, patch the word) exactly like a whole-method
    /// unit. Dropped together with the code it describes
    /// (`drop_jit_code`).
    pub(super) loop_jit_info: HashMap<(ClassId, BcIndex), LoopJitInfo>,
    /// aarch64 only: per-self-class address of the indirect-dispatch slot
    /// (the wrapper's / a class-guard chain link's heap word). Recorded at
    /// `compile_patch` so the recompiler can overwrite the slot in place
    /// (aarch64 installs JIT code via this slot, not x86 branch patching).
    #[cfg(target_arch = "aarch64")]
    pub(super) jit_slot: HashMap<ClassId, u64>,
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
    pub(super) jit_guard_free_slot: HashMap<ClassId, u64>,
    /// x86-64 only: per self class, the `call`s through this iseq's wrapper
    /// made by callers that proved the receiver class before this iseq had
    /// a body for it (`Codegen::late_direct_calls`). `compile_patch` points
    /// them at the class's `patch_point` — the entry earlier-compiled
    /// callers reach with a direct `call` — once the body exists.
    #[cfg(target_arch = "x86_64")]
    pub(super) late_direct_calls: HashMap<ClassId, Vec<u64>>,
    /// x86-64 only: the `patch_point`s (`JitInfo::entry`) of the bodies
    /// [`Self::drop_jit_code`] has just dropped, until the code generator
    /// points them at the function's own entry
    /// (`Codegen::retire_patch_points`). Callers that proved the receiver
    /// class `call` a `patch_point` directly, and nothing else would stop
    /// them entering a body that is gone (aarch64's twin: the guard-free
    /// slots are zeroed).
    #[cfg(target_arch = "x86_64")]
    pub(super) retired_patch_points: Vec<DestLabel>,
    /// Bounded per-self-class warm-up profile used to decide *which* receiver
    /// class is hot enough to specialize for. Without it, the first call that
    /// trips the global warm-up counter compiles for whatever class happens to
    /// be current — so a hot loop that calls a method on a fresh `Class.new`
    /// object every iteration compiles the method once per (singleton-class of
    /// each) class. Capped so transient classes evict each other and never
    /// accumulate. See `profile_self_class`.
    pub(super) jit_class_profile: Vec<(ClassId, u32)>,
    /// Permanently un-JIT-able: the front-end bailed on this body. Distinct
    /// from having its compiled code thrown away (see `evict_jit_code`),
    /// which is recoverable — the body recompiles on its next warm-up.
    pub(super) jit_invalidated: bool,
    /// The `(class, operator)` basic-op invariants the compiled bodies of
    /// this iseq inlined without a runtime guard, unioned across self
    /// classes. Recorded by `JitContext::assume_basic_op`; read by
    /// `set_bop_redefine` to decide whether a redefinition invalidates this
    /// body at all. Empty means no compiled body ever leaned on a basic op,
    /// so no redefinition can make one stale.
    pub(super) bop_deps: Vec<(ClassId, IdentId)>,
    /// How many times a basic-op redefinition has thrown this iseq's
    /// compiled code away (`evict_jit_code`). A compiled poll site
    /// compares it across the poll (`executor::execute_gc`): a frame
    /// whose body was evicted while it was suspended at the poll is the
    /// one frame the eviction walk cannot convert — it is the innermost,
    /// and a frame is rewritten through the return address its callee
    /// holds — so it leaves for the interpreter from the poll itself.
    pub(super) bop_evictions: u32,
    ///
    /// Basic block information.
    ///
    pub(crate) bb_info: BasicBlockInfo,
    ///
    /// Def-use and liveness facts of this iseq that its bytecode alone
    /// decides (`jitgen::slot_analysis`, Layer A). Built by the JIT on
    /// first use; never invalidated, since the bytecode is never rewritten
    /// once installed (the inline caches patch operand words only).
    ///
    pub(crate) slot_analysis:
        std::cell::OnceCell<Box<crate::codegen::jitgen::slot_analysis::SlotAnalysis>>,
    ///
    /// Map for BcIndex to CallsiteId.
    ///
    pub(super) callsite_map: HashMap<BcIndex, CallSiteId>,
    ///
    /// Optimization hint detected during bytecode compilation.
    ///
    pub(crate) hint: ISeqHint,
    ///
    /// The cref class captured when this iseq was installed as a
    /// method: the definee a plain nested `def` in its body targets
    /// (CRuby's cref). `def T.m` captures the surrounding lexical
    /// scope; a `def` inside `instance_eval` captures the receiver's
    /// singleton class. `None` until the iseq is installed.
    ///
    pub(crate) nested_definee: Option<ClassId>,
    ///
    /// Where a `rescue` clause of this body has matched, for
    /// TracePoint's `:rescue`: the instruction the clause goes on with
    /// (its matches are the ones in front of it, back to the clause
    /// before), and where the event is reported. All that compiling a
    /// body records for TracePoint (`doc/tracepoint.md` §4.8); `:line`
    /// sites are worked out from the sourcemap when lines are first
    /// traced.
    ///
    pub(crate) rescue_sites: Vec<(u32, Loc)>,
    ///
    /// The refinement set code written in this body resolves under, or
    /// `None` to inherit the enclosing body's (see
    /// `Store::iseq_refinements`, the only reader).
    ///
    /// Set for the two kinds of body that own one:
    ///
    /// - a **method** body: the snapshot `def` took of the defining
    ///   scope's set. Fixed for every invocation, because `using` is
    ///   illegal inside a method.
    /// - a **scope** that ran `using` — the top level, a class / module
    ///   body, an eval body, or a block whose `self` is a module
    ///   (`Module.new { using R }`). Updated by each `using`.
    ///
    /// `None` everywhere else, so an ordinary block resolves through its
    /// lexical parent and therefore sees a `using` that runs in that
    /// parent *after* the block was created — which is what CRuby does.
    ///
    /// One cell per iseq, which is the known limitation of storing this
    /// here rather than per frame (`doc/refinements.md` §7.2 option C): a
    /// block that runs `using` and is *executed more than once* keeps the
    /// previous execution's set as its base. Re-activating the same
    /// module is idempotent, so this only shows when each execution
    /// activates a *different* refinement — `Module.new { using
    /// make_refinement }` in a loop. A class body does not have the
    /// problem: `enter_classdef` re-seeds its cell on every entry.
    ///
    pub(crate) refinements: Option<RefinementSetId>,

    ///
    /// `true` when this method's body (including nested blocks) uses
    /// its implicit block: a `yield`, or any form of `super` (which
    /// forwards the block). Set during bytecode compilation on the
    /// *mother* method's ISeq. Together with a declared block
    /// parameter / `...`, this suppresses the "block passed to ... may
    /// be ignored" warning (`block_given?` alone does NOT count as a
    /// use — CRuby still warns).
    ///
    pub(crate) uses_block: bool,
    ///
    /// `true` when this iseq is a singleton-class body (`class << obj`).
    /// A `return` written in such a body exits the *enclosing method*
    /// (CRuby), so bytecodegen emits a method-return there — unlike a
    /// plain class/module body, where `return` is invalid.
    ///
    pub(crate) singleton_classdef: bool,
    /// `true` when this iseq is a `module` body (vs a `class` body) —
    /// only meaningful when the owning `FuncInfo` is a ClassDef.
    /// Backtrace labels render `<module:M>` vs `<class:C>` on it.
    pub(crate) module_classdef: bool,
    ///
    /// `true` when this iseq's *lexical* chain passes through a
    /// singleton-class body (`class << obj`) — the iseq itself, or a
    /// def/classdef/block nested (at any depth) inside one. Only such
    /// code can observe a stale statically-stamped `lexical_context`
    /// (each execution of `class << obj` yields a distinct class while
    /// the shared iseq's stamp is last-write-wins), so the runtime
    /// cref recovery in constant lookup is gated on this flag.
    ///
    pub(crate) in_singleton_lexical: bool,
    ///
    /// `true` when this iseq's instruction stream contains nothing that
    /// can observe its own parameter slots beyond ordinary forwarding
    /// consumes: no `super` (zsuper reads every param slot, including
    /// from `eval`'d nested code), no `yield`, and no block literal
    /// (whose body could contain a zsuper reading this frame's params
    /// through the outer chain). Set during bytecode encoding; one of
    /// the gates for the lazy `(...)`-forwarding calling convention
    /// (see `Store::lazy_forwarding_rest`).
    ///
    pub(crate) forwarding_no_escape: bool,
    ///
    /// Precomputed result of the lazy `(...)`-forwarding gate for this
    /// iseq (`Store::lazy_forwarding_rest`): the rest-parameter slot
    /// when this is a pure forwarding trampoline with no param-slot
    /// escape. Computed once when the bytecode is installed
    /// (`set_func_data`) — the gate is consulted on every generic-path
    /// call, so it must be a single load.
    ///
    pub(crate) lazy_forwarding_rest: Option<SlotId>,
    ///
    /// `Some(receiver.class)` for an `instance_eval("...")` body.
    /// CRuby resolves unqualified constants there in a blended order:
    /// receiver singleton class → **receiver class** → caller lexical
    /// scopes → receiver ancestors. The middle step exists only for
    /// string instance_eval (a plain `class << obj` body skips it), so
    /// it is carried here rather than in `lexical_context`, which
    /// keeps it invisible to class-variable resolution as well.
    ///
    pub(crate) instance_eval_class: Option<ClassId>,
}

impl std::fmt::Debug for ISeqInfo {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "RubyFuncInfo {{ id:{} name:{} method:{:?} args: {} non_temp: {} temp: {}}}",
            self.func_id().get(),
            self.name(),
            self.mother,
            self.args.args_names.len(),
            self.non_temp_num,
            self.temp_num
        )
    }
}

impl alloc::GC<RValue> for ISeqInfo {
    fn mark(&self, alloc: &mut alloc::Allocator<RValue>) {
        // The salvage records snapshot folded constant Values; they must stay
        // alive as long as the compiled code that baked them in. Only reached
        // for an ISeq on `Store::jit_iseqs` — an ISeq that has never been
        // compiled holds no Value at all, and the overwhelming majority never
        // are (23k ISeqs, 1.6k compiled units on activerecord).
        self.jit_entry
            .values()
            .for_each(|info| info.const_map.mark(alloc));
        self.loop_jit_info
            .values()
            .for_each(|info| info.const_map.mark(alloc));
    }
}

impl ISeqInfo {
    ///
    /// Replace the lexical module stack. A class-variable access reads its
    /// starting class off this stack, and its site cache trusts the class
    /// it resolved to (`Executor::find_class_variable_cached`), so a stack
    /// that really changes moves the class-variable state.
    ///
    pub(crate) fn set_lexical_context(&mut self, ctx: Vec<ClassId>) {
        if self.lexical_context != ctx {
            self.lexical_context = ctx;
            crate::globals::cvar_state_inc();
        }
    }

    ///
    /// Bytes this iseq owns outside its own struct, split into the
    /// tables that scale with the bytecode and everything else.
    /// Consumed by `Store::memory_report`.
    ///
    pub(crate) fn heap_size(&self) -> ISeqHeapSize {
        let insts = self.bytecode.as_ref().map_or(0, |b| b.len());
        ISeqHeapSize {
            insts,
            bytecode: insts * size_of::<Bytecode>(),
            sourcemap: self.sourcemap.capacity() * size_of::<Loc>(),
            sp: self.sp.capacity() * size_of::<SlotId>(),
            bb: self.bb_info.heap_size(),
            callsite_map: self.callsite_map.capacity()
                * (size_of::<BcIndex>() + size_of::<CallSiteId>() + 1),
            locals: self.locals.capacity()
                * (size_of::<IdentId>() + size_of::<bytecodegen::BcLocal>() + 1),
            jit_entry: self.jit_entry.capacity()
                * (size_of::<ClassId>() + size_of::<JitInfo>() + 1),
            other: self.exception_map.capacity() * size_of::<ExceptionMapEntry>()
                + self.replay_spans.capacity() * size_of::<(std::ops::Range<BcIndex>, Vec<u32>)>()
                + self.lexical_context.capacity() * size_of::<ClassId>()
                + self.jit_class_profile.capacity() * size_of::<(ClassId, u32)>()
                + self.bop_deps.capacity() * size_of::<(ClassId, IdentId)>()
                + self.args.args_names.capacity() * size_of::<Option<IdentId>>()
                + self.args.kw_names.capacity() * size_of::<IdentId>()
                + self.args.kw_required.capacity(),
        }
    }

    fn new(
        id: FuncId,
        mother: (ISeqId, usize),
        outer: Option<ISeqId>,
        name: Option<IdentId>,
        args: ParamsInfo,
        loc: Loc,
        sourceinfo: SourceInfoRef,
    ) -> Self {
        ISeqInfo {
            func_id: id,
            mother,
            outer,
            is_eval: false,
            eval_body: false,
            name,
            bytecode: None,
            loc,
            sourcemap: vec![],
            sp: vec![],
            exception_map: vec![],
            replay_spans: vec![],
            args,
            locals: Default::default(),
            non_temp_num: 0,
            temp_num: 0,
            lexical_context: vec![],
            sourceinfo,
            jit_entry: HashMap::default(),
            jit_chain_head: 0,
            class_dispatch: None,
            on_jit_list: false,
            loop_jit_info: HashMap::default(),
            #[cfg(target_arch = "aarch64")]
            jit_slot: HashMap::default(),
            #[cfg(target_arch = "aarch64")]
            jit_guard_free_slot: HashMap::default(),
            #[cfg(target_arch = "x86_64")]
            late_direct_calls: HashMap::default(),
            #[cfg(target_arch = "x86_64")]
            retired_patch_points: Vec::new(),
            jit_class_profile: Vec::new(),
            jit_invalidated: false,
            bop_deps: Vec::new(),
            bop_evictions: 0,
            bb_info: BasicBlockInfo::default(),
            slot_analysis: Default::default(),
            callsite_map: HashMap::default(),
            hint: ISeqHint::Normal,
            uses_block: false,
            nested_definee: None,
            rescue_sites: Vec::new(),
            refinements: None,
            singleton_classdef: false,
            module_classdef: false,
            in_singleton_lexical: false,
            forwarding_no_escape: false,
            lazy_forwarding_rest: None,
            instance_eval_class: None,
        }
    }

    pub(super) fn new_block(
        id: FuncId,
        mother: (ISeqId, usize),
        outer: ISeqId,
        args: ParamsInfo,
        loc: Loc,
        sourceinfo: SourceInfoRef,
    ) -> Self {
        Self::new(id, mother, Some(outer), None, args, loc, sourceinfo)
    }

    pub(super) fn new_method(
        id: FuncId,
        iseq_id: ISeqId,
        name: Option<IdentId>,
        args: ParamsInfo,
        loc: Loc,
        sourceinfo: SourceInfoRef,
    ) -> Self {
        Self::new(id, (iseq_id, 0), None, name, args, loc, sourceinfo)
    }

    pub(crate) fn func_id(&self) -> FuncId {
        self.func_id
    }

    /// Whether this iseq has compiled code that a call or a loop can
    /// still enter.
    pub(crate) fn has_jit_code(&self) -> bool {
        !self.jit_entry.is_empty() || !self.loop_jit_info.is_empty() || self.jit_chain_head != 0
    }

    pub(crate) fn mother(&self) -> (ISeqId, usize) {
        self.mother
    }

    ///
    /// Set bytecode to the *ISeqInfo*.
    ///
    pub(crate) fn set_bytecode(&mut self, bc: Vec<Bytecode>) {
        self.bytecode = Some(Box::into_pin(bc.into_boxed_slice()));
    }

    /// True if this ISeq contains a `BlockArg` bytecode (opcode 23) —
    /// the `&block` forwarding / materialisation operation. Methods
    /// with BlockArg must not be JIT-specialised (inlined) into their
    /// callers because BlockArg triggers `move_frame_to_heap` on an
    /// outer frame; an inlined context has no `pop_frame` to refresh
    /// r14 to the heap copy, so locals/outer access in the caller
    /// after the capture point would silently diverge between stack
    /// tombstone and heap.
    ///
    /// A `BlockArgProxy` (opcode 21) with `outer > 0` counts too: it
    /// forwards a proxy, but falls back to materializing the Proc when
    /// the frame depth does not fit one (`Executor::forward_block_param`).
    pub(crate) fn has_block_arg(&self) -> bool {
        let Some(bc) = self.bytecode.as_ref() else {
            return false;
        };
        bc.iter().any(|b| {
            let op1 = b.op1();
            match (op1 >> 48) as u8 {
                23 => true,
                21 => (op1 >> 16) as u16 != 0,
                _ => false,
            }
        })
    }

    ///
    /// Whether this iseq contains a `Redo` op (opcode 87), i.e. a `redo`
    /// targeting a `while`/`until` loop body.
    ///
    /// The loop (partial) JIT declines to compile such an iseq: a `redo`
    /// resumes the interpreter in the current native frame (the error
    /// path's `goto` does not tear the frame down), and re-entering a
    /// loop-JIT'd loop from there corrupts the native stack. The method
    /// JIT and the interpreter both run `redo` correctly, so only the
    /// loop JIT opts out.
    ///
    pub(crate) fn contains_redo(&self) -> bool {
        self.bytecode
            .as_ref()
            .is_some_and(|bc| bc.iter().any(|b| (b.op1() >> 48) as u8 == 87))
    }

    ///
    /// Get a number of registers.
    ///
    pub(crate) fn total_reg_num(&self) -> usize {
        1 + (self.non_temp_num + self.temp_num) as usize
    }

    ///
    /// Get a number of non-temp registers. (not includes `self`)
    ///
    pub(crate) fn local_num(&self) -> usize {
        self.non_temp_num as usize
    }

    pub(crate) fn stack_offset(&self) -> usize {
        let reg_num = self.total_reg_num() - 1;
        (reg_num * 8 + (RSP_LOCAL_FRAME + LFP_ARG0) as usize + 31) / 16 * 16 + 16
    }

    ///
    /// Get a block argument name.
    ///
    pub(crate) fn block_param(&self) -> Option<IdentId> {
        self.args.block_param
    }

    /// The local slot of the named `&block` parameter, if this iseq has
    /// one (an anonymous `&` / `...` has none). The prologue clears it
    /// to 0 (`None`: not assigned); `BlockArg` / `BlockArgProxy` read it
    /// and an assignment to the parameter is a plain store. See
    /// `doc/block_param.md`.
    pub(crate) fn block_param_slot(&self) -> Option<SlotId> {
        let name = self.args.block_param?;
        let local = self.locals.get(&name)?;
        Some(SlotId(1 + local.0))
    }

    ///
    /// Get the name of iseq.
    ///
    pub(crate) fn name(&self) -> String {
        match &self.name {
            Some(name) => name.to_string(),
            None => "<unnamed>".to_string(),
        }
    }

    ///
    /// Get a reference of bytecode.
    ///
    pub(crate) fn bytecode(&self) -> &[Bytecode] {
        self.bytecode.as_ref().unwrap()
    }

    ///
    /// True iff the body contains exactly one method-call instruction
    /// (opcodes 30..=33 in the short instruction class — the only
    /// `TraceIr::MethodCall` encoding). Used by the D1 forwarding-rest
    /// gate: a `...`-forwarding method's rest can only appear in a
    /// forwarding-call argument position, so a single call means the
    /// synthetic rest is consumed exactly once.
    ///

    ///
    /// Get length of bytecode.
    ///
    #[cfg(feature = "emit-bc")]
    pub(crate) fn bytecode_len(&self) -> usize {
        self.bytecode.as_ref().unwrap().len()
    }

    ///
    /// Get pc(*BytecodePtr*) for instruction index(*idx*).
    ///
    pub(crate) fn get_pc(&self, idx: BcIndex) -> BytecodePtr {
        BytecodePtr::from_bc(&self.bytecode()[idx.to_usize()])
    }

    ///
    /// Get pc(*BytecodePtr*) for the beginning of the basic block(*idx*).
    ///
    pub(crate) fn get_bb_pc(&self, idx: BasicBlockId) -> BytecodePtr {
        self.get_pc(self.bb_info[idx].begin)
    }

    ///
    /// Get pc(*BytecodePtr*) for instruction index(*idx*).
    ///
    pub(crate) fn get_top_pc(&self) -> BytecodePtrBase {
        BytecodePtrBase::from_bc(&self.bytecode()[0])
    }

    ///
    /// Returns `true` if *pc* points to an instruction within this ISeq's bytecode.
    ///
    pub(crate) fn contains_pc(&self, pc: BytecodePtr) -> bool {
        let Some(bc) = self.bytecode.as_ref() else {
            return false;
        };
        let top = bc.as_ptr() as usize;
        let end = top + bc.len() * std::mem::size_of::<Bytecode>();
        let addr = pc.as_ptr() as usize;
        addr >= top && addr < end
    }

    ///
    /// Get an instruction index(*usize*) corresponding to pc(*BytecodePtr*).
    ///
    pub(crate) fn get_pc_index(&self, pc: Option<BytecodePtr>) -> BcIndex {
        if let Some(pos) = pc {
            pos - self.get_top_pc()
        } else {
            BcIndex::default()
        }
    }

    pub(crate) fn get_sp(&self, i: BcIndex) -> SlotId {
        self.sp[i.to_usize()]
    }

    /// Number of instructions, via the per-instruction sp table (available
    /// in every build, unlike `bytecode_len`).
    pub(crate) fn sp_table_len(&self) -> usize {
        self.sp.len()
    }

    pub(crate) fn get_bb(&self, bc_pos: BcIndex) -> BasicBlockId {
        self.bb_info.is_bb_head(bc_pos).unwrap()
    }

    pub(crate) fn get_location(&self) -> String {
        let loc = self.loc;
        format!(
            "{}:{}",
            self.sourceinfo.short_file_name(),
            self.sourceinfo.get_line(&loc)
        )
    }

    ///
    /// Explore exception table for pc(*BcPc*) and return error handler's pc(*BcPc*) and the slot where an error object is to be stored.
    ///
    pub(crate) fn set_replay_spans(&mut self, v: Vec<(std::ops::Range<BcIndex>, Vec<u32>)>) {
        self.replay_spans = v;
    }

    ///
    /// The exception-table entries covering *pc*, innermost first, minus
    /// the ones a replayed `ensure` body at *pc* runs outside of.
    ///
    /// An exit that leaves a region replays the body inline ahead of
    /// itself, and that copy sits lexically inside the very regions it is
    /// replaying. Handing a raise there back to the region whose body is
    /// running would run the body a second time — which is exactly what
    /// `begin; begin; return; ensure; raise; end; ensure; end` used to do,
    /// logging the inner body twice where CRuby logs it once.
    ///
    /// Every lookup that asks "which regions are in force at *pc*" goes
    /// through here, so the raise path and the non-local-exit path agree.
    ///
    fn active_entries(&self, pc: BcIndex) -> impl Iterator<Item = &ExceptionMapEntry> {
        self.exception_map.iter().filter(move |entry| {
            entry.range.contains(&pc)
                // An `ensure` body may itself hold an exit that replays
                // further bodies, so spans nest; every span covering *pc*
                // switches its own regions off.
                && !self.is_replayed_at(pc, entry.region_id)
        })
    }

    pub(crate) fn get_exception_dest(
        &self,
        pc: BcIndex,
    ) -> Option<(Option<BcIndex>, Option<BcIndex>, Option<SlotId>)> {
        self.active_entries(pc)
            .map(|entry| (entry.rescue_pc, entry.ensure_pc, entry.error_slot))
            .nth(0)
    }

    ///
    /// The exception destination for a `break` / non-local `return` at
    /// *pc* that turned out to be invalid — a LocalJumpError raised by
    /// the exit instruction itself (a proc whose home frame is gone or on
    /// another thread).
    ///
    /// Bytecodegen replays the frame's regions ahead of an exit and the
    /// replay spans switch them all off at the exit instruction, so
    /// [`Self::get_exception_dest`] finds nothing there. CRuby raises at
    /// the exit, *inside* those regions, so a `rescue LocalJumpError`
    /// around it catches the error. Answer as if the replay had not
    /// happened, for the innermost region with a `rescue` clause — but
    /// only while neither it nor any region around it had an `ensure`
    /// body replayed: resuming inside such a region would run that body
    /// a second time when control leaves it, so then `None`. Ensure
    /// bodies *inside* the rescuing region have run already, which is
    /// what CRuby's unwind to the rescue does too.
    ///
    /// An exit that replays an `ensure` body is preceded by a `CheckExit`
    /// (issue #1801), which raises the same LocalJumpError before the
    /// replay, where [`Self::get_exception_dest`] handles it; so the exit
    /// itself only raises here when it replays no `ensure`.
    ///
    pub(crate) fn invalid_exit_dest(
        &self,
        pc: BcIndex,
    ) -> Option<(Option<BcIndex>, Option<BcIndex>, Option<SlotId>)> {
        // Innermost first, as `active_entries` sees them.
        let covering: Vec<_> = self
            .exception_map
            .iter()
            .filter(|entry| entry.range.contains(&pc))
            .collect();
        // A region with `rescue` clauses (an ensure-only region's
        // `rescue_pc` is just the trampoline that runs its body).
        let idx = covering
            .iter()
            .position(|entry| entry.rescue_range.is_some())?;
        if covering[idx..]
            .iter()
            .any(|entry| entry.ensure_pc.is_some() && self.is_replayed_at(pc, entry.region_id))
        {
            return None;
        }
        let entry = covering[idx];
        Some((entry.rescue_pc, entry.ensure_pc, entry.error_slot))
    }

    ///
    /// The `ensure` a non-local exit (`break` / non-local `return`, and the
    /// `Throw` family) must run when it leaves a frame stopped at *pc*:
    /// the **innermost** covering entry that *has* one.
    ///
    /// Not `get_exception_dest`'s entry. That returns the innermost covering
    /// entry whatever it is, so a nested rescue-only region hid an outer
    /// `ensure` from the unwind and the body was silently skipped:
    ///
    /// ```ruby
    /// [1].each do
    ///   begin
    ///     begin
    ///       return 1          # or `break`
    ///     rescue TypeError    # never matches — but it is the innermost entry
    ///     end
    ///   ensure
    ///     puts "skipped"      # CRuby runs this
    ///   end
    /// end
    /// ```
    ///
    /// Running the innermost *ensure-bearing* region is enough to chain the
    /// rest: its `EnsureEnd` re-delivers the exit from a pc outside that
    /// region, where this lookup finds the next one out. The rescue-only
    /// entries in between need nothing — a `rescue` does not intercept a
    /// non-local exit — beyond the `$!` restore
    /// ([`Self::errinfo_restore_slots`]), which is keyed on the rescue
    /// *clause* spans and so covers them all independently.
    ///
    pub(crate) fn covering_ensure(&self, pc: BcIndex) -> Option<BcIndex> {
        self.active_entries(pc).find_map(|entry| entry.ensure_pc)
    }

    ///
    /// The `ensure` destination for a JIT-spliced non-local exit at *pc*
    /// (issue #1185): `Some(ensure_pc)` iff exactly **one** covering
    /// exception-table entry has an `ensure`. Rescue-only entries may
    /// nest around it freely — they contribute no unwind work — but two
    /// ensure-bearing regions would need the exit chained through both
    /// bodies, which the splice does not do (the generic unwind handles
    /// it).
    ///
    pub(crate) fn single_covering_ensure(&self, pc: BcIndex) -> Option<BcIndex> {
        let mut covering = self.active_entries(pc).filter_map(|entry| entry.ensure_pc);
        let first = covering.next()?;
        if covering.next().is_some() {
            return None;
        }
        Some(first)
    }

    ///
    /// Whether any exception-table entry's protected range or handler
    /// destination falls strictly inside `range`. Used by the splice to
    /// require a nested-region-free `ensure` body: a nested `begin` inside
    /// the shared `ensure` copy would put its own `EnsureEnd` between the
    /// body entry and the region's `EnsureEnd`, breaking the forward scan
    /// that pairs the two.
    ///
    pub(crate) fn any_handler_intersects(&self, range: std::ops::Range<BcIndex>) -> bool {
        self.exception_map.iter().any(|entry| {
            range.contains(&entry.range.start)
                || entry.rescue_pc.is_some_and(|p| range.contains(&p))
                || entry
                    .ensure_pc
                    .is_some_and(|p| range.contains(&p) && p != range.start)
        })
    }

    pub(crate) fn exception_push(
        &mut self,
        range: std::ops::Range<BcIndex>,
        region_id: u32,
        rescue: Option<BcIndex>,
        ensure: Option<BcIndex>,
        err_reg: Option<SlotId>,
        rescue_range: Option<std::ops::Range<BcIndex>>,
        errinfo_slot: Option<SlotId>,
    ) {
        self.exception_map.push(ExceptionMapEntry::new(
            range,
            region_id,
            rescue,
            ensure,
            err_reg,
            rescue_range,
            errinfo_slot,
        ));
    }

    ///
    /// Whether a non-local exit leaving a frame stopped at *pc* needs the
    /// generic (`handle_error`) unwind rather than the JIT's specialized
    /// teardown, which is a pure machine-level frame pop.
    ///
    /// Two things only the generic unwind does: run an `ensure` the exit
    /// crosses, and restore `$!` when the frame stopped inside a `rescue`
    /// clause. A covering region that is neither — a plain
    /// `begin`..`rescue` the exit merely passes through — asks for
    /// nothing, because a `rescue` does not intercept a non-local exit
    /// (#1185).
    ///
    /// A non-local exit whose frame's regions bytecodegen already replayed
    /// inline answers `false` on its own: the replay spans cover the exit
    /// instruction, so both halves see the regions as already run.
    pub(crate) fn nonlocal_exit_needs_vm_unwind(&self, pc: BcIndex) -> bool {
        self.covering_ensure(pc).is_some() || !self.errinfo_restore_slots(pc).is_empty()
    }

    /// `$!` save slots of every rescue-clause span covering *pc*,
    /// innermost first (entries are pushed inner regions first).
    /// A non-local exit unwinding a frame suspended at *pc* restores
    /// them in order — the last (outermost) save wins.
    ///
    /// Keyed on the rescue *clause* spans rather than the region spans, so
    /// it cannot go through [`Self::active_entries`] — but it takes the
    /// same replay-span cut, and for the same reason: a replayed body is
    /// preceded by its region's `$!` restore, so restoring again on the
    /// way out would undo whatever the body did to `$!`.
    pub(crate) fn errinfo_restore_slots(&self, pc: BcIndex) -> Vec<SlotId> {
        self.exception_map
            .iter()
            .filter_map(|e| {
                if e.rescue_range.as_ref().is_some_and(|r| r.contains(&pc))
                    && !self.is_replayed_at(pc, e.region_id)
                {
                    e.errinfo_slot
                } else {
                    None
                }
            })
            .collect()
    }

    /// Whether *pc* sits in a replayed copy of an `ensure` body that runs
    /// outside the region *region_id* — i.e. that region's body has
    /// already run for the exit in progress.
    fn is_replayed_at(&self, pc: BcIndex, region_id: u32) -> bool {
        self.replay_spans
            .iter()
            .any(|(range, off)| range.contains(&pc) && off.contains(&region_id))
    }

    pub(crate) fn has_exception_handler(&self) -> bool {
        !self.exception_map.is_empty()
    }

    #[cfg(feature = "emit-bc")]
    pub(crate) fn get_exception_map(
        &self,
    ) -> Vec<(
        std::ops::Range<BcIndex>,
        Option<BcIndex>,
        Option<BcIndex>,
        Option<SlotId>,
    )> {
        self.exception_map
            .iter()
            .map(|entry| {
                let start = entry.range.start;
                let end = entry.range.end;
                let rescue = entry.rescue_pc;
                let ensure = entry.ensure_pc;
                (start..end, rescue, ensure, entry.error_slot)
            })
            .collect::<Vec<_>>()
    }

    pub(crate) fn add_jit_code(
        &mut self,
        self_class: ClassId,
        entry: DestLabel,
        class_version_label: DestLabel,
    ) -> Option<JitInfo> {
        self.jit_entry.insert(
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
        self.jit_entry.len()
    }

    /// The entry labels of every compiled self class.
    #[cfg(target_arch = "x86_64")]
    pub(crate) fn jit_entries(&self) -> impl Iterator<Item = (ClassId, &DestLabel)> {
        self.jit_entry
            .iter()
            .map(|(class, info)| (*class, &info.entry))
    }

    /// aarch64 only: the guard-free dispatch slot of every compiled self
    /// class.
    #[cfg(target_arch = "aarch64")]
    pub(crate) fn jit_guard_free_slots(&self) -> impl Iterator<Item = (ClassId, u64)> + '_ {
        self.jit_guard_free_slot
            .iter()
            .map(|(class, slot)| (*class, *slot))
    }

    pub(crate) fn jit_chain_head(&self) -> u64 {
        self.jit_chain_head
    }

    pub(crate) fn set_jit_chain_head(&mut self, head: u64) {
        self.jit_chain_head = head;
    }

    pub(crate) fn class_dispatch_mut(&mut self) -> Option<&mut ClassDispatch> {
        self.class_dispatch.as_mut()
    }

    pub(crate) fn set_class_dispatch(&mut self, dispatch: ClassDispatch) {
        self.class_dispatch = Some(dispatch);
    }

    #[cfg(target_arch = "x86_64")]
    pub(crate) fn dump_jit_enntry(&self) {
        eprintln!("{:?}", self.jit_entry);
    }

    /// aarch64 only: record the indirect-dispatch slot address for a self
    /// class (see `jit_slot`). Called from `compile_patch` after publishing
    /// the compiled guard stub into the slot.
    #[cfg(target_arch = "aarch64")]
    pub(crate) fn set_jit_slot(&mut self, self_class: ClassId, slot: u64) {
        self.jit_slot.insert(self_class, slot);
    }

    /// aarch64 only: the dispatch-slot address for a self class, if compiled.
    #[cfg(target_arch = "aarch64")]
    pub(crate) fn get_jit_slot(&self, self_class: ClassId) -> Option<u64> {
        self.jit_slot.get(&self_class).copied()
    }

    /// aarch64 only: record the *guard-free* dispatch-slot address for a self
    /// class (see `jit_guard_free_slot`). Called from `compile_patch` after
    /// the specialized body is finalized — and only on the FIRST publish for
    /// this class: callers bake the slot address into their code, so a
    /// republish must update the existing word in place (`compile_patch` does
    /// that), never insert a fresh one — an orphaned old cell would be
    /// invisible to `invalidate_jit_code`'s zeroing and the recompiler's
    /// re-pointing.
    #[cfg(target_arch = "aarch64")]
    pub(crate) fn set_jit_guard_free_slot(&mut self, self_class: ClassId, slot: u64) {
        let old = self.jit_guard_free_slot.insert(self_class, slot);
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
        if self.jit_invalidated {
            return;
        }
        #[cfg(target_arch = "x86_64")]
        if !self.jit_entry.contains_key(&class) {
            self.late_direct_calls.entry(class).or_default().push(addr);
        }
        #[cfg(target_arch = "aarch64")]
        self.jit_guard_free_slot.entry(class).or_insert(addr);
    }

    /// x86-64 only: the waiting calls of [`Self::add_late_direct_call`] for
    /// `class`, now that it has a body.
    #[cfg(target_arch = "x86_64")]
    pub(crate) fn take_late_direct_calls(&mut self, class: ClassId) -> Vec<u64> {
        self.late_direct_calls.remove(&class).unwrap_or_default()
    }

    /// x86-64 only: the `patch_point`s of the bodies dropped since the last
    /// call (see the field).
    #[cfg(target_arch = "x86_64")]
    pub(crate) fn take_retired_patch_points(&mut self) -> Vec<DestLabel> {
        std::mem::take(&mut self.retired_patch_points)
    }

    /// aarch64 only: the guard-free dispatch-slot address for a self class,
    /// if compiled or awaited by a caller (a zero slot until compiled, see
    /// [`Self::add_late_direct_call`]). `None` once invalidated (the slots are also zeroed then,
    /// but new call-site lowering must stop resolving them entirely).
    #[cfg(target_arch = "aarch64")]
    pub(crate) fn get_jit_guard_free_slot(&self, self_class: ClassId) -> Option<u64> {
        if self.jit_invalidated {
            return None;
        }
        self.jit_guard_free_slot.get(&self_class).copied()
    }

    pub(crate) fn get_cache_map(&self, self_class: ClassId) -> Option<&Vec<InlineCacheEntry>> {
        self.jit_entry
            .get(&self_class)
            .map(|info| &info.inline_cache_map)
    }

    /// The whole-method unit's [`JitInfo::singleton_deps`].
    pub(crate) fn get_singleton_deps(&self, self_class: ClassId) -> Option<&[ClassId]> {
        self.jit_entry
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
        self.jit_entry.get_mut(&self_class).map(|info| {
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
        if self.jit_invalidated {
            return None;
        }
        self.jit_entry
            .get_mut(&self_class)
            .map(|info| &mut info.const_map)
    }

    /// The loop twin of [`Self::get_const_map_mut`].
    pub(crate) fn get_loop_const_map_mut(
        &mut self,
        self_class: ClassId,
        index: BcIndex,
    ) -> Option<&mut ConstSalvageMap> {
        if self.jit_invalidated {
            return None;
        }
        self.loop_jit_info
            .get_mut(&(self_class, index))
            .map(|info| &mut info.const_map)
    }

    pub(crate) fn jit_invalidated(&self) -> bool {
        self.jit_invalidated
    }

    /// Union in the invariants a freshly compiled body leaned on.
    pub(crate) fn add_bop_deps(&mut self, deps: Vec<(ClassId, IdentId)>) {
        for dep in deps {
            if !self.bop_deps.contains(&dep) {
                self.bop_deps.push(dep);
            }
        }
    }

    /// Did any compiled body of this iseq inline `class#name`?
    pub(crate) fn depends_on_bop(&self, class: ClassId, name: IdentId) -> bool {
        self.bop_deps.contains(&(class, name))
    }

    /// Throw away this iseq's compiled code because a basic op it inlined was
    /// redefined. Unlike [`Self::invalidate_jit_code`] this is *recoverable*:
    /// the body is compilable again, and the recompile will route the
    /// redefined operator through a real call while keeping every other
    /// inline path. The recorded dependencies go with the code they described.
    pub(crate) fn evict_jit_code(&mut self) {
        self.bop_deps.clear();
        self.drop_jit_code();
        self.clear_loop_jit_entries();
        self.bop_evictions = self.bop_evictions.wrapping_add(1);
    }

    /// See the field: the count a compiled poll site snapshots.
    pub(crate) fn bop_evictions(&self) -> u32 {
        self.bop_evictions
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
        // `LoopStart`. The opcode is spelled out the same way `TraceIr::from`
        // reads it back.
        const LOOP_START: u8 = 14;
        for bc in self.bytecode() {
            if (bc.op1() >> 48) as u8 != LOOP_START {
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
        !self.jit_entry.is_empty()
    }

    #[cfg(feature = "jit-log")]
    pub(crate) fn jit_entry_classes(&self) -> Vec<ClassId> {
        self.jit_entry.keys().copied().collect()
    }

    pub(crate) fn get_jit_entry(&self, self_class: ClassId) -> Option<DestLabel> {
        if self.jit_invalidated {
            return None;
        }
        self.jit_entry
            .get(&self_class)
            .map(|info| info.entry.clone())
    }

    pub(crate) fn get_jit_class_version(&self, self_class: ClassId) -> Option<DestLabel> {
        self.jit_entry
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
        self.loop_jit_info.insert(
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
        if self.jit_invalidated {
            return None;
        }
        self.loop_jit_info.get(&(self_class, index))
    }

    /// Permanently give up on JIT-compiling this iseq (the front-end bailed).
    pub(crate) fn invalidate_jit_code(&mut self) {
        self.jit_invalidated = true;
        self.drop_jit_code();
        // No body will come for the waiting calls to be pointed at.
        #[cfg(target_arch = "x86_64")]
        self.late_direct_calls.clear();
    }

    /// Detach every compiled body of this iseq so nothing can branch into it
    /// again. Shared by the permanent [`Self::invalidate_jit_code`] and the
    /// recoverable [`Self::evict_jit_code`]; on its own it says nothing about
    /// whether the iseq may be compiled again.
    fn drop_jit_code(&mut self) {
        // The direct callers' way in to each body goes with it: leave the
        // `patch_point`s for the code generator to point at the function's
        // entry (`Codegen::retire_patch_points`).
        #[cfg(target_arch = "x86_64")]
        self.retired_patch_points
            .extend(self.jit_entry.drain().map(|(_, info)| info.entry));
        self.jit_entry.clear();
        // The entry stops going to the chain (x86-64: the callers of this
        // function put the wrapper's jump back; aarch64: the slots are
        // zeroed below), and with it to the table's stub. The table itself
        // is leaked, like the code that reads it.
        self.jit_chain_head = 0;
        self.class_dispatch = None;
        self.loop_jit_info.clear();
        self.jit_class_profile.clear();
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
            for &slot_addr in self.jit_slot.values() {
                // SAFETY: each value is a heap-leaked `u64` (a wrapper or
                // class-guard-chain dispatch word) recorded by `set_jit_slot`;
                // it is leaked for the process lifetime, so the pointer is always
                // valid to write, and the write races nothing (method-table
                // mutation happens under the GVL).
                unsafe { *(slot_addr as *mut u64) = 0 };
            }
            self.jit_slot.clear();
            // Guard-free dispatch slots too: a zeroed slot makes the caller's
            // `cbz` fallback take the wrapper codeptr (whose own dispatch word
            // was just zeroed above → VM). Callers are themselves invalidated
            // on the paths that matter, so this is defense in depth.
            for &slot_addr in self.jit_guard_free_slot.values() {
                // SAFETY: heap-leaked `u64` recorded by `set_jit_guard_free_slot`;
                // same lifetime/race argument as `jit_slot` above.
                unsafe { *(slot_addr as *mut u64) = 0 };
            }
            self.jit_guard_free_slot.clear();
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
        let prof = &mut self.jit_class_profile;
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

impl Store {
    ///
    /// Whether running the block *fid* (a block literal) can hand the
    /// enclosing method's block to code the compiler does not see: the
    /// body, or a block literal nested anywhere inside it, contains a
    /// `yield`, a `super` (which passes the method's block on
    /// implicitly), or a `BlockArg` / `BlockArgProxy` (an `&b` forward
    /// of it).
    ///
    /// The JIT asks this about a block literal it hands to a call it
    /// could not inline: the callee runs out of the unit, and if it (or
    /// anything it calls) reaches the enclosing method's block through
    /// this literal, that block — possibly compiled *into* the unit at
    /// the method's own `yield` sites, with the compiler keeping claims
    /// about the locals it writes — runs behind the compiler's back and
    /// stores where no claim can see. A `yield` inside a block literal
    /// addresses the enclosing method's block, which is why the walk
    /// descends through nested literals, and why opcodes it meets at
    /// any depth count the same.
    ///
    /// A block whose bytecode is not available answers `true`.
    ///
    pub(crate) fn block_reaches_given_block(&self, fid: FuncId) -> bool {
        let Some(iseq) = self[fid].is_iseq() else {
            return true;
        };
        let Some(bc) = self[iseq].bytecode.as_ref() else {
            return true;
        };
        bc.iter().any(|b| {
            let op1 = b.op1();
            match (op1 >> 48) as u8 {
                // BlockArgProxy / BlockArg, Super, Yield.
                21 | 23 | 32..=35 => true,
                // MethodCall: look into the literal it passes, if any.
                30 | 31 => {
                    let callid = CallSiteId::from(op1 as u32);
                    self[callid]
                        .block_fid
                        .is_some_and(|fid| self.block_reaches_given_block(fid))
                }
                _ => false,
            }
        })
    }

    pub(crate) fn outer_locals(&self, iseq: ISeqId) -> ExternalContext {
        if let Some(iseq) = self[iseq].outer {
            self.scoped_locals(iseq)
        } else {
            ExternalContext::new()
        }
    }

    pub(crate) fn outer_locals_in(
        &self,
        mut iseq: ISeqId,
        mut outer: usize,
    ) -> Option<(IndexMap<IdentId, bytecodegen::BcLocal>, Option<IdentId>)> {
        loop {
            let info = &self[iseq];
            if outer == 0 {
                return Some((info.locals.clone(), info.block_param()));
            }
            if let Some(outer_iseq) = info.outer {
                iseq = outer_iseq;
                outer -= 1;
            } else {
                return None;
            }
        }
    }

    pub(crate) fn scoped_locals(&self, iseq: ISeqId) -> ExternalContext {
        let mut context = ExternalContext::new();
        let mut current_iseq = iseq;
        loop {
            let info = &self[current_iseq];
            context.push_scope(
                info.locals.clone(),
                info.block_param(),
                self[info.func_id()].params().forwarding(),
            );
            if let Some(outer) = info.outer {
                current_iseq = outer;
            } else {
                break;
            }
        }
        context
    }

    ///
    /// Get names of local variables.
    ///
    pub(crate) fn local_variables(&self, mut iseq: ISeqId) -> Vec<Value> {
        let mut map = indexmap::IndexSet::<IdentId>::default();
        loop {
            // The implicit `it` block parameter (Ruby 3.4) is not a reportable
            // local variable, while an explicit `it = ...` local is — so only
            // skip `it` in the iseq that actually takes the implicit parameter.
            let it_param = self[iseq].args.it_param();
            self[iseq].locals.keys().for_each(|id| {
                if it_param && id.get_name() == "it" {
                    return;
                }
                map.insert(*id);
            });
            if let Some(id) = self[iseq].block_param() {
                map.insert(id);
            }
            match self[iseq].outer {
                Some(outer) => iseq = outer,
                None => break,
            }
        }
        // Drop reserved, unspellable slots (anonymous `*` / `**` / `&`, the
        // hidden `for`-loop index, the numbered block parameters `_1`..`_9`, …)
        // that are not real local variables.
        map.into_iter()
            .filter(|id| is_local_variable_name(id.get_ident_name_clone().as_bytes()))
            .map(Value::symbol)
            .collect()
    }
}

/// Whether `name` is spellable as a Ruby local variable — i.e. begins with a
/// lowercase letter or `_` and consists only of word characters, and is not a
/// numbered block parameter (`_1`..`_9`, which Ruby reserves and never reports
/// as a local variable). Filters out the compiler's reserved slots (`*`, `**`,
/// `&`'s empty name, `(for)`, …).
///
/// The reserved slots are all ASCII, and a name with a non-ASCII
/// character is a local the source spelled — in whatever encoding: a
/// Windows-31J `x\x87]` has an ASCII `]` as the second byte of its
/// character, so it is not read byte by byte.
fn is_local_variable_name(name: &[u8]) -> bool {
    if !name.is_ascii() {
        return true;
    }
    // `**nil` (a keyword-forbidding definition) is modeled internally as a
    // kwrest slot literally named `nil` so `#parameters` can report it as
    // `[:nokey]`. `nil` is a reserved word and can never be a real local
    // variable, so it must not surface in `local_variables`.
    if name == b"nil" {
        return false;
    }
    // Numbered block parameters `_1`..`_9`.
    if let [b'_', b'1'..=b'9'] = name {
        return false;
    }
    match name.first() {
        Some(&c) if c == b'_' || c.is_ascii_lowercase() => {}
        _ => return false,
    }
    name[1..]
        .iter()
        .all(|&c| c == b'_' || c.is_ascii_alphanumeric())
}

///
/// Parameters information in *ISeqInfo*.
///
#[derive(Debug, Clone, Default, PartialEq)]
pub(crate) struct ParamsInfo {
    /// required
    required_num: usize,
    /// optional
    optional_num: usize,
    /// rest
    rest: Option<usize>,
    /// True when `rest` was introduced by a trailing comma (Prism's
    /// `ImplicitRestNode`, e.g. `|a,|`) rather than an explicit
    /// `*name` / `*`. An implicit rest behaves like a normal rest at
    /// block dispatch (extras absorbed, total positional bumped so
    /// `single_arg_expand` still triggers single-Array auto-splat),
    /// but does *not* count toward `arity` / strict-arity checks —
    /// `define_method(:m) { |a,| }; m.arity` is `1`, `m(1, 2)` raises
    /// `ArgumentError`, matching CRuby.
    rest_is_implicit: bool,
    /// post
    post_num: usize,
    // for param, req(incl. destruct slot), opt, rest, keyword, kw_rest, destructed local, block
    pub args_names: Vec<Option<IdentId>>,
    pub kw_names: Vec<IdentId>,
    /// Parallel to `kw_names`: `true` for a required keyword (`a:` with
    /// no default), `false` for an optional one (`a: default`). May be
    /// shorter than `kw_names` (e.g. native methods) — treat a missing
    /// entry as optional via `kw_is_required`.
    pub kw_required: Vec<bool>,
    pub kw_rest: Option<SlotId>,
    pub block_param: Option<IdentId>,
    forwarding: bool,
    /// `true` when the sole parameter is the implicit `it` (Ruby 3.4).
    /// `#parameters` then reports it without a name.
    it_param: bool,
    /// `true` for `**nil` — the definition explicitly accepts no keywords,
    /// so passing any keyword raises `ArgumentError("no keywords accepted")`.
    forbid_keyword: bool,
    /// A variadic native (`define_builtin_func_variadic`): its rest slot
    /// is left `None` when nothing overflows the `VARIADIC_CAP` fixed
    /// slots, instead of an empty Array — see `Lfp::variadic_args`.
    native_rest_optional: bool,
    /// The positional ranges of a method whose accepted argument count
    /// depends on whether a block is given (`Array#fill`, `String#sub`,
    /// `Array#inject`). See `BlockArity`.
    block_arity: Option<BlockArity>,
}

///
/// The positional arity of a method that, like CRuby's
/// `rb_check_arity(argc, rb_block_given_p() ? m : n, …)`, accepts a
/// different number of arguments with and without a block.
///
/// The method is registered with the union of the two ranges, so the
/// argument binder lets every count either form accepts reach the body,
/// which checks the block-dependent bounds itself. A count outside the
/// union never gets there: the binder raises, and it takes the range it
/// reports from here, by whether the call passed a block, so that the
/// message reads as CRuby's (`[1].fill(1, 2, 3, 4)` "expected 1..3",
/// with a block "expected 0..2"). Only that error path reads it.
///
#[derive(Debug, Clone, Copy, PartialEq)]
pub(crate) struct BlockArity {
    with_block: (u16, u16),
    without_block: (u16, u16),
}

impl BlockArity {
    pub(crate) fn new(
        with_block: std::ops::RangeInclusive<usize>,
        without_block: std::ops::RangeInclusive<usize>,
    ) -> Self {
        Self {
            with_block: (*with_block.start() as u16, *with_block.end() as u16),
            without_block: (*without_block.start() as u16, *without_block.end() as u16),
        }
    }

    /// The smallest and largest counts either form accepts.
    pub(crate) fn union(&self) -> (usize, usize) {
        (
            self.with_block.0.min(self.without_block.0) as usize,
            self.with_block.1.max(self.without_block.1) as usize,
        )
    }

    /// The range a call with (`block_given`) or without a block accepts.
    pub(crate) fn range(&self, block_given: bool) -> std::ops::RangeInclusive<usize> {
        let (min, max) = if block_given {
            self.with_block
        } else {
            self.without_block
        };
        min as usize..=max as usize
    }
}

impl ParamsInfo {
    pub fn new(
        required_num: usize,
        optional_num: usize,
        rest: Option<usize>,
        rest_is_implicit: bool,
        post_num: usize,
        args_names: Vec<Option<IdentId>>,
        keyword_names: Vec<IdentId>,
        kw_required: Vec<bool>,
        kw_rest: Option<SlotId>,
        block_param: Option<IdentId>,
        forwarding: bool,
        it_param: bool,
        forbid_keyword: bool,
    ) -> Self {
        ParamsInfo {
            native_rest_optional: false,
            block_arity: None,
            required_num,
            optional_num,
            rest,
            rest_is_implicit,
            post_num,
            args_names,
            kw_names: keyword_names,
            kw_required,
            kw_rest,
            block_param,
            forwarding,
            it_param,
            forbid_keyword,
        }
    }

    /// `**nil` — the definition explicitly forbids keyword arguments.
    pub(crate) fn forbid_keyword(&self) -> bool {
        self.forbid_keyword
    }

    /// Whether the sole parameter is the implicit `it` (reported
    /// anonymously by `#parameters`).
    pub(crate) fn it_param(&self) -> bool {
        self.it_param
    }

    pub fn new_attr_reader() -> Self {
        ParamsInfo::default()
    }

    pub fn new_attr_writer() -> Self {
        ParamsInfo {
            native_rest_optional: false,
            block_arity: None,
            required_num: 1,
            optional_num: 0,
            rest: None,
            rest_is_implicit: false,
            post_num: 0,
            args_names: vec![],
            kw_names: vec![],
            kw_required: vec![],
            kw_rest: None,
            block_param: None,
            forwarding: false,
            it_param: false,
            forbid_keyword: false,
        }
    }

    pub fn new_native(
        min: usize,
        max: usize,
        rest: bool,
        kw_names: Vec<IdentId>,
        kw_rest: bool,
    ) -> Self {
        let mut p = max;
        let kw_num = kw_names.len();
        ParamsInfo {
            native_rest_optional: false,
            block_arity: None,
            required_num: min,
            optional_num: max - min,
            rest: if rest {
                p += 1;
                Some(max)
            } else {
                None
            },
            rest_is_implicit: false,
            post_num: 0,
            args_names: vec![],
            kw_required: vec![false; kw_num],
            kw_names,
            kw_rest: if kw_rest {
                Some(SlotId::new((1 + p + kw_num) as u16))
            } else {
                None
            },
            block_param: None,
            forwarding: false,
            it_param: false,
            forbid_keyword: false,
        }
    }

    ///
    /// The number of required arguments.
    ///
    pub(crate) fn req_num(&self) -> usize {
        self.required_num
    }

    ///
    /// The number of required arguments.
    ///
    pub(crate) fn opt_num(&self) -> usize {
        self.optional_num
    }

    ///
    /// The number of required + optional arguments.
    ///
    pub(crate) fn reqopt_num(&self) -> usize {
        self.required_num + self.optional_num
    }

    ///
    /// The number of post arguments.
    ///
    pub(crate) fn post_num(&self) -> usize {
        self.post_num
    }

    ///
    /// The number of required (no-default) keyword arguments.
    ///
    pub(crate) fn required_kw_num(&self) -> usize {
        self.kw_required.iter().filter(|b| **b).count()
    }

    ///
    /// Whether the keyword at `idx` in `kw_names` is required.
    ///
    pub(crate) fn kw_is_required(&self, idx: usize) -> bool {
        self.kw_required.get(idx).copied().unwrap_or(false)
    }

    ///
    /// Whether this function accepts any keyword argument or `**kwrest`.
    ///
    pub(crate) fn has_keyword(&self) -> bool {
        !self.kw_names.is_empty() || self.kw_rest.is_some()
    }

    ///
    /// The name of the `**kwrest` parameter, if it has one. Anonymous
    /// `**` (and the synthetic kwrest of `...`) return `None`.
    ///
    pub(crate) fn kw_rest_name(&self) -> Option<IdentId> {
        let slot = self.kw_rest?;
        self.args_names.get(slot.0 as usize - 1).copied().flatten()
    }

    ///
    pub fn is_rest(&self) -> Option<u16> {
        self.rest.map(|i| i as u16)
    }

    /// See the `native_rest_optional` field.
    pub(crate) fn native_rest_optional(&self) -> bool {
        self.native_rest_optional
    }

    pub(crate) fn set_native_rest_optional(&mut self) {
        self.native_rest_optional = true;
    }

    /// See the `block_arity` field.
    pub(crate) fn block_arity(&self) -> Option<BlockArity> {
        self.block_arity
    }

    pub(crate) fn set_block_arity(&mut self, arity: BlockArity) {
        self.block_arity = Some(arity);
    }

    /// Like `is_rest`, but only returns the position when `rest` is
    /// an explicit `*name` / `*`. The trailing-comma `|a,|` form is
    /// not counted — used by arity reporting and the method-style
    /// strict-arity check so `|a,|` reports `arity = 1` and rejects
    /// extras at `define_method` call time, while still letting block
    /// dispatch absorb extras (via the regular `is_rest` path).
    pub fn is_explicit_rest(&self) -> Option<u16> {
        if self.rest_is_implicit {
            None
        } else {
            self.is_rest()
        }
    }

    pub fn rest_is_implicit(&self) -> bool {
        self.rest_is_implicit
    }

    pub fn forwarding(&self) -> bool {
        self.forwarding
    }

    ///
    /// The number of required + post arguments.
    ///
    pub fn min_positional_args(&self) -> usize {
        self.required_num + self.post_num
    }

    ///
    /// The number of required + optional + post arguments.
    ///
    pub fn max_positional_args(&self) -> usize {
        self.required_num + self.optional_num + self.post_num
    }

    ///
    /// The number of required + optional + rest + post arguments.
    ///
    pub fn total_positional_args(&self) -> usize {
        self.max_positional_args() + self.is_rest().is_some() as usize
    }

    /// The posiiton of keyword arguments.
    pub(crate) fn kw_reg_pos(&self) -> SlotId {
        // 1 is for self.
        SlotId(self.total_positional_args() as u16 + 1)
    }

    pub fn total_args(&self) -> usize {
        self.required_num
            + self.optional_num
            + self.post_num
            + self.rest.is_some() as usize
            + self.kw_names.len()
            + self.kw_rest.is_some() as usize
            + self.block_param.is_some() as usize
    }

    ///
    /// If `self` is "simple", return true.
    ///
    /// "simple" means that the function has no optional, post, rest, keyword, keywoed rest, and block parameters.
    ///
    pub fn is_simple(&self) -> bool {
        self.optional_num == 0
            && self.post_num == 0
            && self.is_rest().is_none()
            && self.kw_names.is_empty()
            && self.kw_rest.is_none()
            && self.block_param.is_none()
    }
}
