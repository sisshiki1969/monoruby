use super::*;

///
/// An interned set of activated refinements.
///
/// A scope's activated refinements would naturally be a
/// `Hash[refined_class => refinement_module]`, which every method lookup
/// under that scope would have to walk. Interning turns it into a `u32`
/// instead: sets are hash-consed, so equal sets get equal ids, and the id
/// can be compared, stored in a cache entry and treated as a compile-time
/// constant by the JIT.
///
/// `RefinementSetId::EMPTY` (`0`) is "no refinements activated" — the state
/// of every scope in every program that never calls `Module#refine`. It is
/// the value the whole no-refinements fast path keys off. See
/// `doc/refinements.md` §6.
///
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug, PartialOrd, Ord)]
#[repr(transparent)]
pub struct RefinementSetId(u32);

impl RefinementSetId {
    pub const EMPTY: Self = Self(0);

    pub fn is_empty(self) -> bool {
        self == Self::EMPTY
    }

    /// The raw id, for machine code that hands a set to a runtime helper.
    pub(crate) fn get(self) -> u32 {
        self.0
    }
}

impl Default for RefinementSetId {
    fn default() -> Self {
        Self::EMPTY
    }
}

///
/// The interning pool for [`RefinementSetId`].
///
/// A set is stored as a `(refined class, refinement module)` list, sorted
/// by refined class so that two activations reaching the same set intern
/// to the same id. The sort is *stable*, because a class may be refined
/// by several modules at once and their relative order is meaningful:
/// the most recently activated refinement of a class is searched first,
/// and the ones before it remain reachable behind it.
///
#[derive(Debug, Default)]
pub(crate) struct RefinementTable {
    /// `sets[0]` is always the empty set, so `RefinementSetId::EMPTY == 0`.
    sets: Vec<Vec<(ClassId, ClassId)>>,
    index: HashMap<Vec<(ClassId, ClassId)>, RefinementSetId>,
    /// Union of every method name any refinement anywhere defines.
    ///
    /// This is what keeps the cost proportional to *how much is refined*
    /// rather than to *whether refinements are used*: the global method
    /// cache and the per-class memoized predicates keep their existing key
    /// and simply decline the names in here, so a program refining
    /// `String#blank?` pays nothing on `Array#each`.
    refined_names: HashSet<IdentId>,
    /// The bodies `Refinement#import_methods` took from a module without
    /// making a copy of them, which it could not
    /// (`bytecodegen::copy_method`). The refinement and the module share
    /// them, so that they see the refinements in both.
    imported: HashSet<FuncId>,
    /// The bodies of the `refine` blocks run for each refinement.
    blocks: HashMap<ClassId, Vec<ISeqId>>,
    /// False until the first `Module#refine` call. While false, every
    /// resolution path takes exactly the code it takes today.
    active: bool,
}

impl RefinementTable {
    pub(super) fn new() -> Self {
        Self {
            sets: vec![vec![]],
            index: HashMap::default(),
            refined_names: HashSet::default(),
            imported: HashSet::default(),
            blocks: HashMap::default(),
            active: false,
        }
    }

    /// Whether any refinement exists in this process. `false` for
    /// essentially every program; the no-refinements fast paths test it.
    pub(crate) fn is_active(&self) -> bool {
        self.active
    }

    /// Whether *name* is defined by any refinement. Only meaningful when
    /// [`Self::is_active`]; callers test that first so the `HashSet` probe
    /// never happens in a refinement-free program.
    pub(crate) fn is_refined_name(&self, name: IdentId) -> bool {
        self.refined_names.contains(&name)
    }

    /// Record that a refinement defines *name*, and mark the process as
    /// hosting refinements.
    pub(crate) fn add_refined_name(&mut self, name: IdentId) {
        self.active = true;
        self.refined_names.insert(name);
    }

    /// Record that `Refinement#import_methods` took the body *func_id*
    /// itself.
    pub(crate) fn add_imported(&mut self, func_id: FuncId) {
        self.imported.insert(func_id);
    }

    /// Whether `Refinement#import_methods` took the body *func_id*
    /// itself.
    pub(crate) fn is_imported(&self, func_id: FuncId) -> bool {
        self.imported.contains(&func_id)
    }

    /// Record that *block* is the body of a `refine` block of *refinement*.
    pub(crate) fn add_block(&mut self, refinement: ClassId, block: ISeqId) {
        let blocks = self.blocks.entry(refinement).or_default();
        if !blocks.contains(&block) {
            blocks.push(block);
        }
    }

    /// The bodies of the `refine` blocks of *refinement*.
    pub(crate) fn blocks(&self, refinement: ClassId) -> &[ISeqId] {
        self.blocks.get(&refinement).map_or(&[], |blocks| blocks)
    }

    /// Mark the process as hosting refinements even before any method has
    /// been defined in one (an empty `refine Foo do end` still has to flip
    /// the gate, so that a later `def` inside the refinement module is not
    /// missed).
    pub(crate) fn activate(&mut self) {
        self.active = true;
    }

    /// The `(refined class, refinement module)` pairs of *set*.
    pub(crate) fn entries(&self, set: RefinementSetId) -> &[(ClassId, ClassId)] {
        &self.sets[set.0 as usize]
    }

    /// Intern *entries* and return its id. The order of same-class
    /// entries is preserved (see the type doc), so the sort is stable.
    fn intern(&mut self, mut entries: Vec<(ClassId, ClassId)>) -> RefinementSetId {
        entries.sort_by_key(|(refined, _)| refined.u32());
        if entries.is_empty() {
            return RefinementSetId::EMPTY;
        }
        if let Some(id) = self.index.get(&entries) {
            return *id;
        }
        let id = RefinementSetId(self.sets.len() as u32);
        self.index.insert(entries.clone(), id);
        self.sets.push(entries);
        id
    }

    ///
    /// `using`: the set *base* extended with every refinement *added*
    /// carries. Returns the interned id of the result.
    ///
    pub(crate) fn activated(
        &mut self,
        base: RefinementSetId,
        added: &[(ClassId, ClassId)],
    ) -> RefinementSetId {
        if added.is_empty() {
            return base;
        }
        let mut entries = self.entries(base).to_vec();
        for (refined, module) in added {
            // Activating a refinement that is already active moves it to
            // the front rather than duplicating it; a *different*
            // refinement of an already-refined class goes in front of the
            // earlier one, which stays reachable behind it (CRuby).
            entries.retain(|(c, m)| !(c == refined && m == module));
            entries.insert(0, (*refined, *module));
        }
        self.intern(entries)
    }
}

impl Store {
    pub(crate) fn refinements(&self) -> &RefinementTable {
        &self.refinements
    }

    pub(crate) fn refinements_mut(&mut self) -> &mut RefinementTable {
        &mut self.refinements
    }

    ///
    /// The refinement set that code written in *iseq* resolves under:
    /// its own cell if it has one, else the enclosing body's.
    ///
    /// A method reads the snapshot `def` wrote. A scope that ran `using`
    /// reads what it wrote. Anything else — an ordinary block — walks out
    /// through `outer`, so it sees its home scope's set *as of the call*,
    /// including a `using` that ran after the block was created.
    ///
    pub(crate) fn iseq_refinements(&self, iseq: ISeqId) -> RefinementSetId {
        let mut cur = Some(iseq);
        while let Some(id) = cur {
            if let Some(set) = self[id].refinements {
                return set;
            }
            cur = self[id].outer;
        }
        RefinementSetId::EMPTY
    }

    ///
    /// [`Self::lookup_method`] at the current class version.
    ///
    #[inline]
    pub(crate) fn check_method_with_refinements(
        &self,
        class_id: ClassId,
        name: IdentId,
        set: RefinementSetId,
    ) -> Option<MethodTableEntry> {
        self.lookup_method(class_id, name, set, Globals::class_version())
    }

    ///
    /// What *class_id* answers for the instance method *name* when asked
    /// by reflection, as seen from a scope whose activated refinements are
    /// *set*.
    ///
    /// A class is [`Self::check_method_with_refinements`]. A module is
    /// searched no further than its own ancestors, which hold no class:
    /// `Comparable.instance_method(:to_s)` finds nothing although a call
    /// of `to_s` inside one of `Comparable`'s methods would (#1966). A
    /// refinement comes before the class or module it refines, so its
    /// search goes on there, unless it undefined the method; a visibility
    /// it gave to a method of that class holds for what is found (#3121).
    ///
    pub(crate) fn check_instance_method(
        &self,
        class_id: ClassId,
        name: IdentId,
        set: RefinementSetId,
    ) -> Option<MethodTableEntry> {
        if let Some(refined) = self[class_id].refined_class() {
            return self.method_of_refinement(class_id, name, |set| {
                self.check_instance_method(refined, name, set)
            });
        }
        let Some(module) = self[class_id].try_get_module().filter(|m| m.is_module()) else {
            return self.check_method_with_refinements(class_id, name, set);
        };
        self.classes
            .search_method_from(module, None, name, self.refinements.entries(set), true)
    }

    ///
    /// The method *name* that `private :name` or `alias` in the body of
    /// *class_id* is about. In a `refine` block that is the refinement's own,
    /// else the one of the refined class (#3121).
    ///
    pub(crate) fn method_for_body(
        &self,
        class_id: ClassId,
        name: IdentId,
    ) -> Option<MethodTableEntry> {
        match self[class_id].refined_class() {
            Some(refined) => self.method_of_refinement(class_id, name, |set| {
                self.check_method_with_refinements(refined, name, set)
            }),
            None => self.check_method_with_refinements(class_id, name, RefinementSetId::EMPTY),
        }
        .filter(|entry| entry.func_id().is_some())
    }

    ///
    /// *name* in *refinement*'s own table, else what *in_refined* finds in
    /// the class refined, where no refinement is active: with the visibility
    /// the refinement gave it, if it did.
    ///
    fn method_of_refinement(
        &self,
        refinement: ClassId,
        name: IdentId,
        in_refined: impl FnOnce(RefinementSetId) -> Option<MethodTableEntry>,
    ) -> Option<MethodTableEntry> {
        match self.classes.own_method_entry(refinement, name) {
            Some(own) if own.is_visibility_shadow() => {
                Some(in_refined(RefinementSetId::EMPTY)?.redeclared_by(own))
            }
            // `undef` leaves an entry without a function.
            Some(own) => own.func_id().map(|_| own.clone()),
            None => in_refined(RefinementSetId::EMPTY),
        }
    }

    ///
    /// Every `(refined class, refinement)` pair *module* contributes to a
    /// `using`: its own, plus those of everything it includes or
    /// prepends. CRuby activates a module's ancestors' refinements too.
    ///
    /// Ordered outermost-ancestor-first so that the module's own
    /// refinements, applied last, end up searched first.
    ///
    pub(crate) fn refinements_of_module(&self, module: ClassId) -> Vec<(ClassId, ClassId)> {
        let mut out = vec![];
        for m in self.ancestors(module).into_iter().rev() {
            out.extend(self.own_refinement_entries(m.id()));
        }
        out
    }

    /// The `(refined class, refinement)` pairs *module* defines itself.
    pub(crate) fn own_refinement_entries(&self, module: ClassId) -> Vec<(ClassId, ClassId)> {
        self[module]
            .own_refinements()
            .iter()
            .filter_map(|r| self[*r].refined_class().map(|c| (c, *r)))
            .collect()
    }

    //
    // The set *iseq* would resolve under if it had no cell of its own —
    // its lexical parent's. The base a fresh execution of a scope
    // restarts its `using` chain from.
    //
    //pub(crate) fn enclosing_refinements(&self, iseq: ISeqId) -> RefinementSetId {
    //    match self[iseq].outer {
    //        Some(outer) => self.iseq_refinements(outer),
    //        None => RefinementSetId::EMPTY,
    //    }
    //}

    ///
    /// The iseq that owns the refinement cell *iseq* resolves through —
    /// where a `using` executed in that body must write.
    ///
    /// A body that already owns a cell keeps it. Otherwise the `using`
    /// creates one *on this body*, not on the enclosing scope: the block
    /// forms where `using` is legal (`Module.new { using R }`,
    /// `class_eval { using R }`) are scopes in their own right, and the
    /// activation must not leak out of them.
    ///
    pub(crate) fn refinement_cell_owner(&self, iseq: ISeqId) -> ISeqId {
        iseq
    }
}
