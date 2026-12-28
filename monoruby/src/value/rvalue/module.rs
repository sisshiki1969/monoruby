use super::*;

#[monoruby_object]
pub struct Module(Value);

impl Module {
    pub(crate) fn get(self) -> Value {
        self.0
    }

    pub(crate) fn is_module(&self) -> bool {
        match self.0.try_rvalue() {
            Some(rvalue) => rvalue.ty() == ObjTy::MODULE,
            None => false,
        }
    }

    ///
    /// Check whether `self` is an ancestor of `module`.
    ///
    pub(crate) fn is_ancestor_of(self, mut module: Module) -> bool {
        while let Some(superclass) = module.superclass() {
            if superclass.id() == self.id() {
                return true;
            }
            module = superclass;
        }
        false
    }

    pub(crate) fn change_class(&mut self, new_class_id: ClassId) {
        self.0.change_class(new_class_id);
    }

    ///
    /// Include `module` to `self`.
    ///
    /// We must ensure `module` does not include `self` cyclically.
    ///
    /// class_version is incremented.
    ///
    pub(crate) fn include_module(&mut self, module: Module) -> Result<()> {
        self.include_or_prepend_module(module, false, true)
    }

    ///
    /// Include `module` to `self`, a singleton class that was created for
    /// this very `extend` and that nothing has seen yet.
    ///
    /// No version moves. Both counters guard answers that were resolved
    /// through some class's ancestry — a method through the receiver's, a
    /// constant through the lexical scope's — and no answer can have been
    /// resolved through a class that did not exist when the call began.
    /// The object's *old* class keeps the ancestry it had, so what was
    /// cached for it stays true for its other instances; that this one
    /// object left it is `Store::note_instance_singletons`' business, as
    /// it is for `obj.singleton_class` and `def obj.m`, which move no
    /// version either.
    ///
    pub(crate) fn include_module_into_new_singleton(&mut self, module: Module) -> Result<()> {
        debug_assert!(self.is_singleton_like());
        self.include_or_prepend_module(module, false, false)
    }

    fn include_or_prepend_module(
        &mut self,
        mut module: Module,
        for_prepend: bool,
        invalidate: bool,
    ) -> Result<()> {
        if self.check_cyclic(module) {
            return Err(MonorubyErr::argumenterr("cyclic include detected"));
        }
        // Every iclass of `module` anywhere descends from one of these
        // direct mix-ins, so the flag tells `Store::propagate_include`
        // whether a later `module.include(other)` has anyone to reach.
        module.mixed_in = true;
        if invalidate {
            Globals::class_version_inc();
            // Class variables resolve through the ancestry. (A fresh
            // singleton, `invalidate == false`, is no class-variable scope:
            // the lookup starts at the lexical class, never a singleton.)
            crate::globals::cvar_state_inc();
            // The newly-inserted iclass exposes `module`'s constants to
            // anything that previously resolved unqualified constants
            // against `self`'s ancestor chain. Invalidate the constant
            // cache so cached lookups re-walk the new chain.
            Globals::const_version_inc();
        }
        // If the module being included/prepended has its own origin
        // (i.e. one or more modules were prepended into it), the head
        // node represents the prepend-most position — its method table
        // is intentionally empty in CRuby; the module's actual content
        // lives at the origin iclass. Skip the head and start the walk
        // at the first iclass of its prepend chain so the resulting
        // chain order matches CRuby's: prepended modules first, the
        // module itself last.
        if module.has_origin() {
            if let Some(superclass) = module.superclass()
                && superclass.is_iclass()
            {
                module = superclass;
            } else {
                return Ok(());
            }
        }
        // `include` splices *below* the class's own methods. Once
        // something has been prepended, the class's own table lives at
        // its origin iclass and the head is only the prepend-most
        // position, so the walk starts at the origin — otherwise
        // `Integer.prepend M` followed by `Integer.include N` puts N
        // ahead of both M and Integer (CRuby: `[M, Integer, N, …]`).
        // `prepend` is the case that does insert at the head.
        let base = if for_prepend {
            *self
        } else {
            self.origin().unwrap_or(*self)
        };
        self.splice_module_chain(base, module, for_prepend);
        Ok(())
    }

    ///
    /// Splice iclasses for `module` and the modules it includes into
    /// `self`'s chain right below `base` (`self` itself, its origin, or
    /// one of its iclasses), skipping each one `self` already has.
    ///
    fn splice_module_chain(&mut self, mut base: Module, mut module: Module, for_prepend: bool) {
        loop {
            // For prepend: only treat the module as already-an-ancestor
            // if it's in the prepend region (between head and origin).
            // CRuby intentionally lets you prepend a module that's also
            // included down the chain — both iclass entries appear in
            // ancestors, and method dispatch sees the prepend first.
            let already_present = if for_prepend {
                module.is_ancestor_of_before_origin(*self)
            } else {
                module.is_ancestor_of(*self)
            };
            if !already_present {
                base.include(module);
            }
            base = base.superclass().unwrap();
            if let Some(superclass) = module.superclass()
                && superclass.is_iclass()
            {
                module = superclass;
            } else {
                break;
            }
        }
    }

    ///
    /// After `include_module` (a module) was included into the module
    /// `base`, splice it into every class or module that had already
    /// mixed `base` in: below each iclass of `base` in `self`'s chain,
    /// as CRuby (3.0+) does for the includers of a module.
    ///
    /// Returns whether anything was inserted.
    ///
    pub(crate) fn propagate_include(&mut self, base: Module, mut include_module: Module) -> bool {
        if include_module.has_origin() {
            match include_module.superclass() {
                Some(superclass) if superclass.is_iclass() => include_module = superclass,
                _ => return false,
            }
        }
        let mut changed = false;
        let mut cur = *self;
        while let Some(next) = cur.superclass() {
            if next.is_iclass() && next.id() == base.id() && !include_module.is_ancestor_of(next) {
                let at = next;
                self.splice_module_chain(at, include_module, false);
                crate::globals::cvar_state_inc();
                changed = true;
                cur = at;
            } else {
                cur = next;
            }
        }
        changed
    }

    /// Like `is_ancestor_of`, but only checks the prepend region of
    /// `class` (the chain segment between `class`'s head and its
    /// origin iclass). Used by `prepend_module` to avoid duplicate
    /// inserts in the prepend region while still allowing the same
    /// module to surface again via an existing include further down
    /// the chain.
    ///
    /// Returns true iff `self` (a module) is reachable from `class`
    /// via super-walk, stopping at `class`'s origin iclass (exclusive).
    fn is_ancestor_of_before_origin(self, class: Module) -> bool {
        let origin = class.origin();
        let mut cur = class;
        while let Some(superclass) = cur.superclass() {
            if let Some(o) = origin
                && superclass.as_val() == o.as_val()
            {
                // Reached the origin iclass — stop. Anything past this
                // point is either `class`'s own methods (origin) or
                // included modules below origin.
                return false;
            }
            if superclass.id() == self.id() {
                return true;
            }
            cur = superclass;
        }
        false
    }

    fn include(&mut self, module: Module) {
        let include_module = module.make_iclass(self.superclass());
        self.superclass = Some(include_module);
        self.0.write_barrier(include_module.as_val());
    }

    ///
    /// Check whether `self` is an ancestor of `module`.
    ///
    fn check_cyclic(self, mut module: Module) -> bool {
        if module.id() == self.id() {
            return true;
        }
        while let Some(superclass) = module.superclass()
            && superclass.is_module()
        {
            if superclass.id() == self.id() {
                return true;
            }
            module = superclass;
        }
        false
    }

    ///
    /// Prepend `module` to `self`
    ///
    /// ```text
    ///
    ///  +-------+      +-------+
    ///  | super |      | super |
    ///  +-------+      +-------+
    ///      |              |
    ///  +-------+      +-------+
    ///  | _self |-->m  | origin|-->m
    ///  +-------+      +-------+ <-+
    ///                     |       |
    ///                 +-------+   |
    ///                 |prepend|   |
    ///                 +-------+   |
    ///                     |     origin
    ///                 +-------+   |
    ///                 | _self |---+
    ///                 +-------+
    ///
    /// ```
    pub(crate) fn prepend_module(&mut self, module: Module) -> Result<()> {
        if self.origin.is_none() {
            let origin = self.make_iclass(self.superclass());
            self.superclass = Some(origin);
            self.origin = Some(origin);
            crate::globals::cvar_state_inc();
            self.0.write_barrier(origin.as_val());
        }
        self.include_or_prepend_module(module, true, true)
    }

    /// Give `self`, a class made as a copy of `original` that has no chain
    /// yet, iclasses of its own for the modules `original` was given by
    /// `include` and `prepend`, in the same order. They end at `above`, or
    /// where `original`'s do when that is `None`.
    pub(crate) fn copy_mixins(&mut self, original: Module, above: Option<Module>) {
        let mut iclasses = vec![];
        let mut end = original.superclass();
        while let Some(module) = end
            && module.is_iclass()
        {
            iclasses.push(module);
            end = module.superclass();
        }
        let mut superclass = above.or(end);
        for iclass in iclasses.into_iter().rev() {
            // The origin stands for the class itself, here for the copy.
            let is_origin = original.origin().is_some_and(|o| o.0 == iclass.0);
            let of = if is_origin { *self } else { iclass };
            let iclass = of.make_iclass(superclass);
            if is_origin {
                self.origin = Some(iclass);
                self.0.write_barrier(iclass.as_val());
            }
            superclass = Some(iclass);
        }
        self.set_superclass(superclass);
    }

    pub fn get_real_class(&self) -> Module {
        let mut class = *self;
        while class.is_singleton_like() || class.is_iclass() {
            class = class.superclass().unwrap();
        }
        class
    }

    pub fn get_real_superclass(&self) -> Option<Module> {
        let mut class = self.superclass()?;
        while class.is_iclass() {
            class = class.superclass()?;
        }
        Some(class)
    }

    pub fn is_exception(&self) -> bool {
        let mut module = *self;
        if module.id() == EXCEPTION_CLASS {
            return true;
        }
        while let Some(superclass) = module.superclass() {
            if superclass.id() == EXCEPTION_CLASS {
                return true;
            } else {
                module = superclass;
            }
        }
        false
    }

    fn make_iclass(&self, superclass: Option<Module>) -> Module {
        Value::iclass(self.id(), superclass).as_class()
    }

    ///
    /// Set this module's superclass, with the generational write barrier.
    ///
    /// The only way to write the field: `ModuleInner`'s own setter is
    /// private, so a `Module` receiver cannot bypass this. Class objects are
    /// promotable (`RValue::is_promotable`), which holds exactly as long as
    /// every store into one is barriered.
    ///
    pub fn set_superclass(&mut self, super_class: Option<Module>) {
        self.set_superclass_unbarriered(super_class);
        if let Some(m) = super_class {
            self.0.write_barrier(m.as_val());
        }
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum ModuleType {
    RealClass,
    //Singleton(Value),
    IClass,
    /// A hidden class shared by every object that was given the same
    /// modules by `extend`, in the same order, starting from the same
    /// class — what those objects' singleton classes would hold, minus
    /// the attachment (`Store::extend_into_shared`). It stands where
    /// their singleton classes would stand on the method-lookup chain,
    /// and is skipped everywhere a singleton class is skipped; asking for
    /// an object's singleton class gives it a real one
    /// (`ClassInfoTable::get_singleton`).
    Extension,
}

/// Byte offsets of `ModuleInner::class_id` / `superclass` inside a class
/// object's `RValue`, for the JIT's inline superclass walk
/// (`AsmInst::KindOfConst`). `Option<Module>` is a nullable pointer
/// (`Module` wraps a `Value`, which is `NonZeroU64`), so `None` reads as 0.
pub const MODULE_OFFSET_CLASS_ID: usize =
    RVALUE_OFFSET_KIND + std::mem::offset_of!(ModuleInner, class_id);
pub const MODULE_OFFSET_SUPERCLASS: usize =
    RVALUE_OFFSET_KIND + std::mem::offset_of!(ModuleInner, superclass);
const _: () = assert!(std::mem::size_of::<Option<Module>>() == 8);

#[derive(Debug, Clone)]
pub struct ModuleInner {
    /// ClassId of thiis module/class.
    class_id: ClassId,
    /// super class object of this module.
    superclass: Option<Module>,
    /// is singleton class?
    singleton: Option<Value>,
    /// origin of this module/class (for prepend)
    origin: Option<Module>,
    /// the type of this module/class
    class_type: ModuleType,
    /// Whether this module has ever been included, prepended or
    /// extended into anything (so iclasses of it may exist).
    mixed_in: bool,
}

impl GC<RValue> for ModuleInner {
    fn mark(&self, alloc: &mut Allocator<RValue>) {
        if let Some(class) = self.superclass {
            class.mark(alloc)
        }
        if let Some(val) = self.singleton {
            val.mark(alloc)
        }
        if let Some(val) = self.origin {
            val.mark(alloc)
        }
    }
}

impl ModuleInner {
    ///
    /// The remember-on-promote half of [`GC::mark`] above: whether any of
    /// the three `Value`s a module holds is still young. It must cover
    /// **exactly** what `mark` covers — a field marked but not reported here
    /// would be dropped from the remembered set and then freed under a live
    /// reference.
    ///
    pub(crate) fn young_child_exists(&self, alloc: &Allocator<RValue>) -> bool {
        let is_young = |v: Value| v.try_rvalue().is_some_and(|rv| !alloc.is_old(rv));
        self.superclass.is_some_and(|m| is_young(m.get()))
            || self.singleton.is_some_and(is_young)
            || self.origin.is_some_and(|m| is_young(m.get()))
    }
}

impl ModuleInner {
    pub fn new(
        class_id: ClassId,
        superclass: Option<Module>,
        singleton: Option<Value>,
        class_type: ModuleType,
    ) -> Self {
        Self {
            class_id,
            superclass,
            singleton,
            origin: None,
            class_type,
            mixed_in: false,
        }
    }

    pub fn id(&self) -> ClassId {
        self.class_id
    }

    pub fn superclass(&self) -> Option<Module> {
        self.superclass
    }

    ///
    /// Private: every store must go through `Module::set_superclass`, which
    /// runs the generational write barrier. See `RValue::is_promotable`.
    ///
    fn set_superclass_unbarriered(&mut self, super_class: Option<Module>) {
        self.superclass = super_class;
    }

    pub fn superclass_value(&self) -> Option<Value> {
        self.superclass.map(|m| m.0)
    }

    pub fn class_type(&self) -> &ModuleType {
        &self.class_type
    }

    pub fn is_iclass(&self) -> bool {
        self.class_type == ModuleType::IClass
    }

    /// A class shared by objects `extend`ed alike (`ModuleType::Extension`).
    pub fn is_extension(&self) -> bool {
        self.class_type == ModuleType::Extension
    }

    /// Is this the class an object would have in CRuby once it has a
    /// singleton class — a singleton class, or the shared class that
    /// stands in for the singleton class of an object that was only
    /// `extend`ed?
    pub fn is_singleton_like(&self) -> bool {
        self.singleton.is_some() || self.is_extension()
    }

    pub fn is_singleton(&self) -> Option<Value> {
        self.singleton
    }

    pub fn has_origin(&self) -> bool {
        self.origin.is_some()
    }

    pub fn is_mixed_in(&self) -> bool {
        self.mixed_in
    }

    pub fn origin(&self) -> Option<Module> {
        self.origin
    }
}
