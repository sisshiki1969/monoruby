use super::*;

///
/// What a compilation unit assumed, collected while it is compiled and
/// handed to the store with its code (`Codegen::compile`): the class
/// and constant facts its salvage re-validates, and the invariants whose
/// change evicts it. An analysis walk ([`JitContext::analysis_clone`])
/// starts with an empty set and drops it: only the code generation pass
/// records.
///
#[derive(Default)]
pub(in crate::codegen) struct UnitDeps {
    ///
    /// Inline cache for method calls.
    ///
    pub(in crate::codegen) inline_method_cache: Vec<InlineCacheEntry>,
    ///
    /// Classes whose proofs this compilation carries across a call on the
    /// assumption that no instance of them gets a singleton class — see
    /// [`JitContext::carry_class_proofs_across_call`].
    ///
    pub(in crate::codegen) singleton_deps: Vec<ClassId>,
    ///
    /// The ivar type states this compilation relied on (`crate::ivar_ty`):
    /// typed ivar loads and store-side checks. Filed under the unit's
    /// class-version word, so a change poisons the unit and salvage
    /// refuses.
    ///
    pub(in crate::codegen) ivar_ty_deps: Vec<crate::ivar_ty::IvarTyDep>,
    /// The `is_a?` answers this unit folded (`crate::ancestry`), and the
    /// method resolutions its inline generators folded on top of the call
    /// sites' own (`respond_to?`'s question about *another* name). Both
    /// are written by generators that hold a shared `JitContext`, hence
    /// the cells; the latter joins `inline_method_cache` when the unit is
    /// finished. A generator that pushed and then declined leaves its
    /// entry behind: a conservative extra question for the salvage, never
    /// a wrong answer.
    pub(in crate::codegen) ancestry_deps: std::cell::RefCell<Vec<crate::ancestry::AncestryDep>>,
    pub(in crate::codegen) inline_cache_extra: std::cell::RefCell<Vec<InlineCacheEntry>>,
    ///
    /// Every constant this compilation folded (root body and inlined
    /// specialized children alike), recorded for const-version salvage —
    /// see [`crate::globals::ConstSalvageMap`].
    ///
    pub(in crate::codegen) const_fold_cache: Vec<ConstFoldSite>,
    ///
    /// The `(class, operator)` basic-op invariants this body inlined *without*
    /// a runtime guard — integer/float arithmetic, comparisons, and constant
    /// folds. The emitted code is correct only while each of them is still the
    /// builtin, so `set_bop_redefine` uses the recorded set to decide which
    /// compiled bodies a redefinition actually invalidates (rather than
    /// throwing away every compiled body in the process).
    ///
    pub(in crate::codegen) bop_deps: Vec<(ClassId, IdentId)>,
}
