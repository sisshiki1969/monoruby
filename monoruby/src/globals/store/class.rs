use std::num::NonZeroU32;

use super::*;

///
/// Where a method body is in a receiver's ancestor chain, as far as `super`
/// in it goes.
///
#[derive(Clone, Copy)]
pub(crate) struct SuperPosition {
    /// The module of the chain it belongs to.
    module: Module,
    /// The refinement of that module that defines it. The methods of a
    /// refinement are ahead of the module's own.
    refinement: Option<ClassId>,
}

impl SuperPosition {
    /// A method of *module* itself.
    fn own(module: Module) -> Self {
        Self {
            module,
            refinement: None,
        }
    }

    /// The class or module of the chain.
    pub(crate) fn module_id(self) -> ClassId {
        self.module.id()
    }

    /// The two halves as Ruby values, for a frame to keep
    /// (`Lfp::set_super_entry`).
    pub(crate) fn to_values(self) -> (Value, Value) {
        let refinement = self
            .refinement
            .map_or(Value::nil(), |id| Value::integer(id.u32() as i64));
        (self.module.as_val(), refinement)
    }

    /// The inverse of [`Self::to_values`].
    pub(crate) fn from_values(module: Value, refinement: Value) -> Option<Self> {
        Some(Self {
            module: module.is_class_or_module()?,
            refinement: refinement.try_fixnum().map(|id| ClassId::new(id as u32)),
        })
    }

    ///
    /// Where the search of `super` starts: the module, and the refinement of
    /// it to start past (`ClassInfoTable::search_method_from`). From a
    /// refined method that is the module refined, whose own method the
    /// refinement hid; from any other, the next module of the chain.
    ///
    pub(crate) fn search_start(self) -> Option<(Module, Option<ClassId>)> {
        match self.refinement {
            Some(_) => Some((self.module, self.refinement)),
            None => Some((self.module.superclass()?, None)),
        }
    }
}

mod constants;
mod instance_var;
pub(crate) use constants::*;
pub(crate) use instance_var::*;

pub const BASIC_OBJECT_CLASS: ClassId = ClassId::new(1);
pub const OBJECT_CLASS: ClassId = ClassId::new(2);
pub const CLASS_CLASS: ClassId = ClassId::new(3);
pub const NIL_CLASS: ClassId = ClassId::new(4);
pub const TRUE_CLASS: ClassId = ClassId::new(5);
pub const FALSE_CLASS: ClassId = ClassId::new(6);
pub const INTEGER_CLASS: ClassId = ClassId::new(7);
pub const FLOAT_CLASS: ClassId = ClassId::new(8);
pub const STRING_CLASS: ClassId = ClassId::new(9);
pub const SYMBOL_CLASS: ClassId = ClassId::new(10);
pub const TIME_CLASS: ClassId = ClassId::new(11);
pub const ARRAY_CLASS: ClassId = ClassId::new(12);
pub const RANGE_CLASS: ClassId = ClassId::new(13);
pub const PROC_CLASS: ClassId = ClassId::new(14);
pub const HASH_CLASS: ClassId = ClassId::new(15);
pub const REGEXP_CLASS: ClassId = ClassId::new(16);
pub const MODULE_CLASS: ClassId = ClassId::new(17);
pub const IO_CLASS: ClassId = ClassId::new(18);
pub const FILE_CLASS: ClassId = ClassId::new(19);
pub const STRUCT_CLASS: ClassId = ClassId::new(20);
pub const METHOD_CLASS: ClassId = ClassId::new(21);
pub const FIBER_CLASS: ClassId = ClassId::new(22);
pub const ENUMERATOR_CLASS: ClassId = ClassId::new(23);
pub const GENERATOR_CLASS: ClassId = ClassId::new(24);
pub const COMPLEX_CLASS: ClassId = ClassId::new(25);
pub const NUMERIC_CLASS: ClassId = ClassId::new(26);
pub const BINDING_CLASS: ClassId = ClassId::new(27);
pub const UMETHOD_CLASS: ClassId = ClassId::new(28);

pub const EXCEPTION_CLASS: ClassId = ClassId::new(29);
pub const NO_METHOD_ERROR_CLASS: ClassId = ClassId::new(30);
pub const ARGUMENTS_ERROR_CLASS: ClassId = ClassId::new(31);
pub const SYNTAX_ERROR_CLASS: ClassId = ClassId::new(32);
pub const UNIMPLEMENTED_ERROR_CLASS: ClassId = ClassId::new(33);
pub const NAME_ERROR_CLASS: ClassId = ClassId::new(34);
pub const ZERO_DIVISION_ERROR_CLASS: ClassId = ClassId::new(35);
pub const LOCAL_JUMP_ERROR_CLASS: ClassId = ClassId::new(36);
pub const RANGE_ERROR_CLASS: ClassId = ClassId::new(37);
pub const TYPE_ERROR_CLASS: ClassId = ClassId::new(38);
pub const INDEX_ERROR_CLASS: ClassId = ClassId::new(39);
pub const FROZEN_ERROR_CLASS: ClassId = ClassId::new(40);
pub const LOAD_ERROR_CLASS: ClassId = ClassId::new(41);
/// CRuby's `fatal` (`rb_eFatal`), a direct subclass of `Exception`
/// whose lowercase name is no constant: it can only be reached as the
/// class of an instance (`ObjectSpace`, `e.class`). Raised for the
/// deadlock "No live threads left. Deadlock?". Distinct from
/// [`FATAL_ERROR_CLASS`], monoruby's own internal-error class.
pub const FATAL_CLASS: ClassId = ClassId::new(42);
pub const REGEX_ERROR_CLASS: ClassId = ClassId::new(43);
pub const RUNTIME_ERROR_CLASS: ClassId = ClassId::new(44);
pub const KEY_ERROR_CLASS: ClassId = ClassId::new(45);
pub const FIBER_ERROR_CLASS: ClassId = ClassId::new(46);
pub const STOP_ITERATION_CLASS: ClassId = ClassId::new(47);
pub const SYSTEM_EXIT_ERROR_CLASS: ClassId = ClassId::new(48);
pub const IO_ERROR_CLASS: ClassId = ClassId::new(49);

pub const MATCHDATA_CLASS: ClassId = ClassId::new(50);
pub const SET_CLASS: ClassId = ClassId::new(51);
pub const RATIONAL_CLASS: ClassId = ClassId::new(52);
pub const FATAL_ERROR_CLASS: ClassId = ClassId::new(53);

/// Internal "Boolean" class — a hidden parent of `TrueClass` and
/// `FalseClass`. Methods that should resolve to the same `FuncId`
/// regardless of whether the receiver is `true` or `false` (`!`, `&`, `|`,
/// `^`, `to_s`, `inspect`, …) live on this class. Inline caches treat any
/// boolean receiver as `BOOL_CLASS` so that a slot toggling between `true`
/// and `false` does not deopt on every flip.
pub const BOOL_CLASS: ClassId = ClassId::new(54);

pub const ARITHMETIC_SEQUENCE_CLASS: ClassId = ClassId::new(55);

pub const SIGNAL_EXCEPTION_CLASS: ClassId = ClassId::new(56);
pub const INTERRUPT_CLASS: ClassId = ClassId::new(57);
pub const IO_BUFFER_CLASS: ClassId = ClassId::new(58);
pub const THREAD_CLASS: ClassId = ClassId::new(59);
/// `Enumerator::Yielder`. A plain OBJECT-typed class (nested under
/// `Enumerator`, inheriting `Object`) with a fixed id so `Value::yielder_object`
/// can materialize a yielder instance without a `Globals` handle. Rooted like
/// every other builtin class via the class table (`Store::mark`).
pub const YIELDER_CLASS: ClassId = ClassId::new(60);

/// `Refinement` — the class of the anonymous module `Module#refine`
/// returns. A subclass of `Module` carrying two extra facts: which class
/// it refines (`Refinement#target`) and which module `refine` was called
/// on (for `Module.used_modules` and for `#to_s`).
pub const REFINEMENT_CLASS: ClassId = ClassId::new(61);

/// Internal "Bignum" tag — like [`BOOL_CLASS`], not a Ruby-visible class:
/// every Integer keeps its `Integer` identity at the user level. The
/// binop/cmp inline caches (and the PMC they feed) record a heap Integer
/// under this tag instead of `INTEGER_CLASS`, so the profile machinery
/// sees the two *representations* as two classes: a site that has only
/// ever seen fixnums stays monomorphic, and the first Bignum operand is a
/// class change — it stamps the site's POLY byte and lands in the PMC,
/// exactly like `nil` arriving at an Integer compare. The existing
/// polymorphic treatments then apply unchanged: the two-arm dispatch's
/// `Integer` arm is the fixnum tag test, so the Bignum share falls to the
/// guard-free generic arm instead of deopting forever, and the
/// `BecamePolymorphic` heal's POLY-byte gate passes for genuinely
/// Bignum-visited sites (it exists to block exactly the sites the old
/// vocabulary could not describe). Method resolution for the tag
/// delegates to `INTEGER_CLASS` (see
/// `Store::lookup_method`); the JIT never emits an inline
/// arm or a class guard for it — a Bignum-profiled receiver takes the
/// generic call, which is where a heap Integer wants to be anyway.
pub const BIGNUM_CLASS: ClassId = ClassId::new(62);

/// The class whose method table answers for *class*: [`BIGNUM_CLASS`] is a
/// representation tag with no module of its own, and every heap Integer
/// resolves methods (and `super`) exactly as a fixnum does.
#[inline]
pub(crate) fn method_class(class: ClassId) -> ClassId {
    if class == BIGNUM_CLASS {
        INTEGER_CLASS
    } else {
        class
    }
}

/// `Regexp::TimeoutError < RegexpError` — raised when a match runs past
/// the deadline `Regexp.timeout` / `Regexp.new(timeout:)` set. It has a
/// fixed id, like the other error classes an error kind names, so that
/// building one needs no `Store` lookup from inside the matcher.
pub const REGEX_TIMEOUT_ERROR_CLASS: ClassId = ClassId::new(63);

/// `NoMemoryError`. A fixed id for the same reason: the Array code that
/// refuses to grow has no `Store` at hand.
pub const NO_MEMORY_ERROR_CLASS: ClassId = ClassId::new(64);

/// `SystemStackError`. A fixed id so that the stack-overflow handler the
/// generated code calls builds one without a `Store` lookup.
pub const SYSTEM_STACK_ERROR_CLASS: ClassId = ClassId::new(65);

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
#[repr(transparent)]
pub struct ClassId(NonZeroU32);

impl std::fmt::Debug for ClassId {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self.u32() {
            1 => write!(f, "BASICOBJECT"),
            2 => write!(f, "OBJECT"),
            3 => write!(f, "CLASS"),
            4 => write!(f, "NIL"),
            5 => write!(f, "TRUE"),
            6 => write!(f, "FALSE"),
            7 => write!(f, "INTEGER"),
            8 => write!(f, "FLOAT"),
            9 => write!(f, "STRING"),
            10 => write!(f, "SYMBOL"),
            11 => write!(f, "TIME"),
            12 => write!(f, "ARRAY"),
            13 => write!(f, "RANGE"),
            14 => write!(f, "PROC"),
            15 => write!(f, "HASH"),
            16 => write!(f, "REGEXP"),
            17 => write!(f, "MODULE"),
            18 => write!(f, "IO"),
            19 => write!(f, "FILE"),
            20 => write!(f, "STRUCT"),
            21 => write!(f, "METHOD"),
            22 => write!(f, "FIBER"),
            23 => write!(f, "ENUMERATOR"),
            24 => write!(f, "GENERATOR"),
            25 => write!(f, "COMPLEX"),
            26 => write!(f, "NUMERIC"),
            27 => write!(f, "BINDING"),
            28 => write!(f, "UMETHOD"),

            29 => write!(f, "EXCEPTION"),
            30 => write!(f, "NO_METHOD_ERROR"),
            31 => write!(f, "ARGUMENTS_ERROR"),
            32 => write!(f, "SYNTAX_ERROR"),
            33 => write!(f, "UNIMPLEMENTED_ERROR"),
            34 => write!(f, "NAME_ERROR"),
            35 => write!(f, "ZERO_DIVISION_ERROR"),
            36 => write!(f, "LOCAL_JUMP_ERROR"),
            37 => write!(f, "RANGE_ERROR"),
            38 => write!(f, "TYPE_ERROR"),
            39 => write!(f, "INDEX_ERROR"),
            40 => write!(f, "FROZEN_ERROR"),
            41 => write!(f, "LOAD_ERROR"),
            42 => write!(f, "FATAL"),
            43 => write!(f, "REGEX_ERROR"),
            44 => write!(f, "RUNTIME_ERROR"),
            45 => write!(f, "KEY_ERROR"),
            46 => write!(f, "FIBER_ERROR"),
            47 => write!(f, "STOP_ITERATION"),
            48 => write!(f, "SYSTEM_EXIT_ERROR"),
            49 => write!(f, "IO_ERROR"),

            50 => write!(f, "MATCHDATA"),
            51 => write!(f, "SET"),
            52 => write!(f, "RATIONAL"),
            53 => write!(f, "FATAL_ERROR"),
            54 => write!(f, "BOOL"),
            55 => write!(f, "ARITHMETIC_SEQUENCE"),
            56 => write!(f, "SIGNAL_EXCEPTION"),
            57 => write!(f, "INTERRUPT"),
            62 => write!(f, "BIGNUM"),
            n => write!(f, "ClassId({n})"),
        }
    }
}

impl From<ClassId> for u32 {
    fn from(val: ClassId) -> Self {
        val.0.get()
    }
}

///
/// A class as the dispatch caches and class guards see it — the *cache
/// domain*, kept apart by type from the real Ruby class
/// ([`crate::Value::class`]) and from the JIT's abstract type lattice
/// (`Guarded`):
///
/// - `true` / `false` are usually unified to [`BOOL_CLASS`] (one cache
///   way, one guard); a bool receiver whose method is *not* unified
///   across `TrueClass` / `FalseClass` is cached under its real class
///   instead (see `codegen::runtime::find_method`).
/// - [`INTEGER_CLASS`] / [`FLOAT_CLASS`] name a **representation** at the
///   JIT tier: `GuardClass(INTEGER)` tests the Fixnum tag — a Bignum
///   fails it — and `GuardClass(FLOAT)` passes a flonum or a heap
///   `Float`, while the VM-tier dispatch guard for `INTEGER` admits heap
///   Integers too. The same u32 with two meanings is exactly what this
///   newtype keeps from leaking into real-class code.
///
/// Produced by [`crate::Value::class_for_ic`] (and the bool fallback
/// above); stored in inline-cache words and the polymorphic method cache
/// (`#[repr(transparent)]`, so the raw-u32 cache layout is unchanged);
/// consumed by dispatch comparison, the `GuardClass` emitters, and —
/// through [`Guarded::from_cached`](crate::codegen::jitgen) — the type
/// lattice. Leave the domain explicitly with [`Self::id`].
///
#[repr(transparent)]
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub struct CachedClass(ClassId);

impl std::fmt::Debug for CachedClass {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "Cached({:?})", self.0)
    }
}

impl CachedClass {
    /// The Fixnum-**representation** guard key (a Bignum fails the JIT
    /// guard carrying this).
    pub(crate) const INTEGER: Self = Self(INTEGER_CLASS);
    /// The float-representation guard key (flonum or heap `Float`).
    pub(crate) const FLOAT: Self = Self(FLOAT_CLASS);
    pub(crate) const NIL: Self = Self(NIL_CLASS);
    pub(crate) const BOOL: Self = Self(BOOL_CLASS);
    pub(crate) const STRING: Self = Self(STRING_CLASS);

    ///
    /// Enter the cache domain from a bare [`ClassId`] the caller knows is
    /// a cache/guard key (a lattice class read back off `Guarded`, a
    /// special-class constant, a decoded cache word). Prefer
    /// [`crate::Value::class_for_ic`] where a value is at hand.
    ///
    pub(crate) const fn from_class(class: ClassId) -> Self {
        Self(class)
    }

    /// Leave the domain explicitly — for display, `Store` indexing, and
    /// every place that genuinely wants the `ClassId` the cache key was
    /// derived from.
    pub(crate) const fn id(self) -> ClassId {
        self.0
    }

    pub fn u32(self) -> u32 {
        self.0.u32()
    }

    /// Does this cache key name *class*? Explicit (and greppable) where a
    /// bare `==` would let the two domains mix silently.
    pub(crate) fn is(self, class: ClassId) -> bool {
        self.0 == class
    }
}

impl ClassId {
    pub const fn new(id: u32) -> Self {
        Self(NonZeroU32::new(id).unwrap())
    }

    pub const fn from(id: u32) -> Option<Self> {
        if id == 0 { None } else { Some(Self::new(id)) }
    }

    pub fn u32(&self) -> u32 {
        self.0.get()
    }

    pub(crate) fn is_always_frozen(&self) -> bool {
        matches!(
            *self,
            NIL_CLASS
                | TRUE_CLASS
                | FALSE_CLASS
                | INTEGER_CLASS
                | FLOAT_CLASS
                | SYMBOL_CLASS
                | RANGE_CLASS
                | COMPLEX_CLASS
                | REGEXP_CLASS
        )
    }

    pub(crate) fn is_nil(&self) -> bool {
        *self == NIL_CLASS
    }

    pub(crate) fn is_falsy(&self) -> bool {
        *self == NIL_CLASS || *self == FALSE_CLASS
    }

    /// Get class name(IdentId) of *ClassId*.
    pub(crate) fn get_name(self, store: &Store) -> String {
        let class = store.classes.get_module(self);
        match &store.classes[self].name {
            Some(id) => id.clone(),
            None => match class.is_singleton() {
                None => {
                    let kind = if class.as_val().ty() == Some(ObjTy::MODULE) {
                        "Module"
                    } else {
                        "Class"
                    };
                    format!("#<{kind}:0x{:016x}>", class.as_val().id())
                }
                Some(base) => format!("#<Class:{}>", store.attached_object_name(base)),
            },
        }
    }
}

/// Whether any class has ever been named by a constant whose name is
/// not UTF-8 text, or temporarily (see `ClassInfo::name_raw`). Never
/// cleared, and shared by every interpreter in the process: it only lets
/// the usual `Module#name` / `#to_s` skip looking for such a name.
static ANY_RAW_CLASS_NAME: std::sync::atomic::AtomicBool =
    std::sync::atomic::AtomicBool::new(false);

/// The bytes and encoding of a constant's name that is not UTF-8 text.
fn raw_class_name(name: IdentId) -> Option<Box<(Vec<u8>, crate::value::Encoding)>> {
    name.with_ident_name(|ident, enc| match ident {
        crate::IdentName::Utf8(_) => None,
        crate::IdentName::Bytes(b) => {
            ANY_RAW_CLASS_NAME.store(true, std::sync::atomic::Ordering::Relaxed);
            Some(Box::new((
                b.clone(),
                enc.unwrap_or(crate::value::Encoding::Ascii8),
            )))
        }
    })
}

/// Whether some class may have a name that is not UTF-8 text.
pub(crate) fn any_raw_class_name() -> bool {
    ANY_RAW_CLASS_NAME.load(std::sync::atomic::Ordering::Relaxed)
}

#[derive(Debug, Clone)]
pub struct ClassInfo {
    ///
    /// the constant name which this class object is bound.
    /// if this class object is not bound to any constant, this is None.
    ///
    name: Option<String>,
    ///
    /// The bytes and encoding of `name` when it is not UTF-8 text — a
    /// constant named in EUC-JP or ISO-8859-1 — where `name` holds the
    /// lossy rendering. `Module#name` is built from these bytes. A name
    /// given by `Module#set_temporary_name` is recorded here unless it is
    /// US-ASCII: its encoding is part of the name even when its bytes are
    /// ASCII.
    ///
    name_raw: Option<Box<(Vec<u8>, crate::value::Encoding)>>,
    ///
    /// Cached frozen `String` Value of `name`. Lazily populated by
    /// `Module#name` so that repeated calls return the same identical
    /// (frozen) string object, matching CRuby's behavior. For a name given
    /// by `Module#set_temporary_name` it is no cache but the name itself,
    /// the String that was handed in or a frozen copy of it.
    ///
    name_value: Option<Value>,
    ///
    /// True when `name` was assigned via constant binding (a "permanent
    /// name"). False for anonymous modules and for modules whose name
    /// was set via `Module#set_temporary_name`. Used to enforce
    /// `set_temporary_name`'s restriction that permanent names cannot
    /// be replaced.
    ///
    name_permanent: bool,
    ///
    /// True when `name` was assigned via `Module#set_temporary_name`.
    /// In that case `Module#name` returns the leaf string verbatim
    /// instead of prefixing it with the (possibly anonymous) parent
    /// chain — matching CRuby's behavior.
    ///
    name_explicit_temporary: bool,
    ///
    /// True when the name was explicitly erased by
    /// `Module#set_temporary_name(nil)`. Such a module is not merely
    /// anonymous: it stops acting as a name prefix, so anything nested
    /// under it reports `Module#name == nil` rather than falling back to
    /// the `#<Module:0x..>::Inner` rendering a never-named module gets.
    ///
    name_erased: bool,
    ///
    /// the parent class of this class.
    ///
    parent: Option<ClassId>,
    ///
    /// Refinements defined directly on this module by `Module#refine`,
    /// in definition order. Empty for everything that is not a module
    /// hosting refinements. Backs `Module#refinements`.
    ///
    refinements: Vec<ClassId>,
    ///
    /// Set on a *refinement module* (an object of class `Refinement`):
    /// the class it refines and the module `refine` was called on.
    /// `None` on everything else.
    ///
    refined_class: Option<ClassId>,
    refinement_owner: Option<ClassId>,
    ///
    /// corresponding class object.
    ///
    pub(in crate::globals) object: Option<Module>,
    ///
    /// method table.
    ///
    methods: HashMap<IdentId, MethodTableEntry>,
    ///
    /// constants table. Each entry stores the constant's value (or autoload
    /// path) plus its visibility (public/private).
    ///
    constants: HashMap<IdentId, ConstState>,
    ///
    /// Per-constant source location, recorded when a constant is first
    /// stored. Used by `Module#const_source_location`. Constants defined in
    /// the runtime (e.g. via `define_class_inner` from Rust builtins) have
    /// no entry and `const_source_location` returns `nil` for them.
    ///
    constant_locations: HashMap<IdentId, ConstLoc>,
    ///
    /// class variable table (insertion-ordered).
    ///
    /// Ordered because `Module#class_variables` reports definition order
    /// in CRuby. A plain `HashMap` made the order depend on how the
    /// names happened to hash, i.e. on unrelated interning done earlier
    /// in the process.
    ///
    class_variables: Option<indexmap::IndexMap<IdentId, Value, fxhash::FxBuildHasher>>,
    ///
    /// Whether this entry may hold a `Value` that is not yet in the old
    /// generation, i.e. whether a *minor* GC has to scan it.
    ///
    /// The other metadata tables shrank their scan with a side index of the
    /// entries that hold a `Value` at all (see `Store::mark`), but constants
    /// and class variables mutate, so the interesting question here is not
    /// "does it hold one" — nearly every class does — but "could a minor
    /// collection free one". It could only if the value is young, and a
    /// minor seeds its mark bits from the old generation, so an entry whose
    /// values are all old survives untouched.
    ///
    /// Set by every write of a `Value` into this struct; cleared by the
    /// mark itself, once it observes that every value it visited is old.
    /// Conservative in the safe direction — a stale `true` costs a scan, and
    /// a class is born dirty.
    ///
    dirty: std::cell::Cell<bool>,
    ///
    /// instance variable table (insertion-ordered).
    ///
    /// `IdentId` is a `u32`, so the default SipHash costs more to compute
    /// than the collision it guards against — and this map is consulted on
    /// every ivar read. Hashing it showed up as ~15% of `IO#gets`;
    /// `fxhash` is already the crate-wide `HashMap` hasher.
    ivar_names: indexmap::IndexMap<IdentId, IvarId, fxhash::FxBuildHasher>,
    ///
    /// Object type of instances of this class.
    ///
    /// None for modules.
    ///
    instance_ty: Option<ObjTy>,
    ///
    /// For a shared extension class (`ModuleType::Extension`): the modules
    /// its objects were `extend`ed with, first one first. A real
    /// singleton class made for one of them later is built from its real
    /// class with these mixed in again (`ClassInfoTable::get_singleton`).
    ///
    extension: Option<Box<Vec<Module>>>,
    ///
    /// C-level allocator (CRuby's `rb_alloc_func_t` equivalent). Invoked by
    /// `Class#new` and the default `Class#allocate` to produce an
    /// uninitialized instance. Inherited from the superclass at class
    /// definition time; `None` means "allocator undefined" (raise TypeError).
    ///
    alloc_func: Option<AllocFunc>,
    ///
    /// The class keeps the allocator it has when its superclass is given
    /// another one. CRuby finds an allocator along the superclass chain
    /// when it allocates, but a class made by the `class` keyword takes a
    /// copy when it is defined (`vm_declare_class`), and so has one of its
    /// own, as a class given one by `rb_define_alloc_func` /
    /// `rb_undef_alloc_func` has; a class made by `Class.new` or
    /// `rb_define_class` has none, and follows its superclass
    /// (`ext::inherit_native_alloc`).
    ///
    alloc_own: bool,
    ///
    /// Version-stamped memo: as of class_version `v`, this class (its whole
    /// ancestor chain) defines no `to_str`. Consulted by hot coercion checks
    /// (`String#==` reverse-dispatch) instead of probing the method table on
    /// every comparison; any method (re)definition bumps class_version and
    /// implicitly invalidates the memo.
    ///
    no_to_str_at: std::cell::Cell<Option<u32>>,
    ///
    /// Version-stamped memo: as of class_version `v`, `!=` on this class
    /// resolves to the default `BasicObject#!=`, so `a != b` can be
    /// computed as `!(a == b)` without dispatching `!=`.
    ///
    neq_basic_at: std::cell::Cell<Option<u32>>,
    ///
    /// Version-stamped memo: as of class_version `.0`, `==` on this class
    /// resolves — with no refinement — to `.1`. Consulted by the
    /// default `!=`, so the `==` it negates costs a load instead of a
    /// method-cache probe per call.
    ///
    eq_method_at: std::cell::Cell<Option<(u32, FuncallEq)>>,
    ///
    /// Version-stamped memo: as of class_version `.0`, `=~` on this class
    /// resolves to FuncId `.1`. Consulted by `Kernel#!~` so the inner
    /// dispatch costs a load instead of a method-table probe per call.
    ///
    match_method_at: std::cell::Cell<Option<(u32, FuncId)>>,
    ///
    /// Version-stamped memo: as of class_version `v`, this class (its whole
    /// ancestor chain) uses the *default* `initialize_copy` /
    /// `initialize_dup` / `initialize_clone` builtins (i.e. none is
    /// user-overridden), so `Kernel#dup` / `#clone` may skip the no-op
    /// copy-hook dispatch and return the raw shallow copy.
    ///
    default_copy_at: std::cell::Cell<Option<u32>>,
    ///
    /// Set with `default_copy_at`, and read only where it holds: the
    /// `initialize_copy` those hooks resolve to is `Data#initialize_copy`,
    /// so a copy made without them is to be frozen.
    ///
    default_copy_freezes: std::cell::Cell<bool>,
    ///
    /// Version-stamped memo: as of class_version `.0`, `hash` on this class
    /// resolves to `.1` (`None` = the chain defines no `hash`). Every Hash
    /// and Set operation with a non-immediate key asks whether the key still
    /// carries the builtin `hash` (`has_builtin_identity_hash` /
    /// `has_builtin_container_hash`); without the memo each of those was a
    /// probe of the global method cache — about 150 a request in
    /// ruby-bench's `railsbench`.
    ///
    hash_method_at: std::cell::Cell<Option<(u32, Option<FuncId>)>>,
    ///
    /// Version-stamped memo of `Store::array_each_is_basic`: as of
    /// class_version `.0`, whether `each` resolves to the builtin
    /// `Array#each`.
    ///
    each_basic_at: std::cell::Cell<Option<(u32, bool)>>,
    ///
    /// Version-stamped memo of `Store::is_identity_key_class`: as of
    /// class_version `.0`, whether an instance inherits both
    /// `Kernel#hash` and `Kernel#eql?`.
    ///
    identity_key_at: std::cell::Cell<Option<(u32, bool)>>,
    ///
    /// Some instance of this class has been given a singleton class
    /// (`def obj.m`, `extend`, `singleton_class`, …) — one-way. Until then
    /// an object the JIT has proved to be of this class is still of this
    /// class after any call it makes, so the proof may be carried across
    /// the call (the unit records the assumption and is invalidated when
    /// this flips — `Store::note_instance_singletons`). Set only when a
    /// singleton class given to an instance actually invalidates a unit:
    /// until some unit relies on the class, an instance leaving it breaks
    /// nothing (the singleton classes `main`, `$LOAD_PATH` and `ENV` get at
    /// boot would otherwise latch `Object`, `Array` and `Hash` for good). See
    /// `doc/singleton_class_facts.md`.
    ///
    instance_singleton: bool,
    ///
    /// On the singleton class of a *module*: something has asked for it
    /// (`singleton_class`, `def mod.m`, `class << mod`, `extend`).
    /// monoruby gives every module its singleton class up front, where
    /// CRuby makes one on demand, and `Method#inspect` shows the
    /// difference (`Comparable.method(:to_s)` is `Module#to_s`, not
    /// `#<Class:Comparable>(Module)#to_s`) — see
    /// [`Self::singleton_materialized`].
    ///
    singleton_requested: bool,
}

/// C-level allocator function pointer. Given a class id (and a globals
/// handle, used by a few allocators that need e.g. the class name), returns
/// a freshly allocated (uninitialized) instance of that class.
///
/// The second parameter is always passed (matching a fixed calling
/// convention so the JIT can install a single call sequence), but many
/// allocators ignore it.
pub type AllocFunc = extern "C" fn(ClassId, &mut crate::Globals) -> Value;

/// Default allocator used by `BasicObject` and inherited by any class that
/// does not override it. Produces a plain `RValue::Object` tagged with the
/// given class id.
///
/// The spilled ivar table is pre-sized to the class's known ivar count
/// so constructors that initialize many ivars (more than
/// `OBJECT_INLINE_IVAR`) allocate it once instead of regrowing it on
/// every store past the inline slots.
pub extern "C" fn default_alloc_func(class_id: ClassId, globals: &mut crate::Globals) -> Value {
    let spill = globals.store[class_id]
        .ivar_len()
        .saturating_sub(crate::value::rvalue::OBJECT_INLINE_IVAR);
    Value::object_with_ivar_capacity(class_id, spill)
}

/// Allocator for `Struct.new(:a, :b, ...)`-derived classes. Reads
/// the class-level `/members` ivar (set during `Struct#initialize` of
/// the subclass) to size the per-instance slot vector. All slots start
/// as `nil`; `Struct#initialize` overwrites them positionally.
///
/// If the class has no `/members` set yet (e.g. someone called
/// `allocate` before `Struct.new` finished initialising the subclass)
/// we fall back to a zero-length slot vector.
pub extern "C" fn struct_alloc_func(class_id: ClassId, globals: &mut crate::Globals) -> Value {
    use crate::value::Value;
    let len = struct_members_len(&globals.store, class_id);
    Value::struct_object(class_id, len)
}

/// Number of members of the `Struct` subclass `class_id`, i.e. the length of
/// the `/members` array found by walking the class chain (it is set on the
/// immediate subclass produced by `Struct.new(...)` and not propagated to
/// deeper descendants like `Class.new(MyStruct)`). Zero when there is none.
///
/// Shared by `struct_alloc_func` and by the JIT, which bakes the count into
/// an inline allocation instead of repeating this walk on every
/// construction. Baking is sound for the same reason the struct
/// reader/writer wrappers may bake a slot index and an inline/heap choice:
/// a `Struct` subclass's shape is fixed when `Struct.new(...)` creates it.
pub fn struct_members_len(store: &super::Store, class_id: ClassId) -> usize {
    use crate::IdentId;
    let mut cls = store[class_id].get_module();
    loop {
        if let Some(m) = store.get_ivar(cls.as_val(), IdentId::_MEMBERS)
            && let Some(arr) = m.try_array_ty()
        {
            break arr.len();
        }
        match cls.superclass() {
            Some(s) => cls = s,
            None => break 0,
        }
    }
}

impl alloc::GC<RValue> for ClassInfo {
    ///
    /// Mark this class's `Value`s and re-classify it: an entry all of whose
    /// values are already old needs no minor scan at all (see the `dirty`
    /// field), so the mark that establishes that also records it.
    ///
    /// Anything reachable *through* those values is not this scan's problem
    /// — an old object with young children is remembered by the object-level
    /// write barrier.
    ///
    fn mark(&self, alloc: &mut alloc::Allocator<RValue>) {
        if !alloc.is_full_mark() && !self.dirty.get() {
            return;
        }
        let mut all_old = true;
        if let Some(v) = self.object {
            mark_and_test_old(alloc, v.as_val(), &mut all_old);
        }
        if let Some(v) = self.name_value {
            mark_and_test_old(alloc, v, &mut all_old);
        }
        self.constants.values().for_each(|state| {
            if let Some(v) = state.marked_value() {
                mark_and_test_old(alloc, v, &mut all_old);
            }
        });
        if let Some(cv) = &self.class_variables {
            cv.values()
                .for_each(|&v| mark_and_test_old(alloc, v, &mut all_old));
        }
        self.dirty.set(!all_old);
    }
}

///
/// Mark `v`, and clear `all_old` unless it is safe from a minor collection.
///
/// An immediate carries no cell, so nothing can free it — it counts as old.
/// The generation is read before aging runs for this cycle, so a value
/// promoted *by* this collection still reads young here and keeps its class
/// dirty for one more cycle. Conservative in the safe direction.
///
fn mark_and_test_old(alloc: &mut alloc::Allocator<RValue>, v: Value, all_old: &mut bool) {
    use alloc::GC;
    if let Some(r) = v.try_rvalue()
        && !alloc.is_old(r)
    {
        *all_old = false;
    }
    v.mark(alloc);
}

impl ClassInfo {
    /// The functions of the methods defined in the class itself.
    pub(crate) fn own_func_ids(&self) -> impl Iterator<Item = FuncId> + '_ {
        self.methods.values().filter_map(|entry| entry.func_id)
    }

    /// The bytes of the class's entry in the class table, and of the tables
    /// it owns: names, methods, constants, class and instance variables.
    pub(crate) fn memsize(&self) -> usize {
        use std::mem::size_of;
        /// A hash table keeps at most 7/8 of its slots filled, and a control
        /// byte for each.
        fn table(capacity: usize, slot: usize) -> usize {
            if capacity == 0 {
                0
            } else {
                (capacity * 8 / 7).next_power_of_two() * (slot + 1)
            }
        }
        size_of::<Self>()
            + self.refinements.capacity() * size_of::<ClassId>()
            + table(
                self.methods.capacity(),
                size_of::<(IdentId, MethodTableEntry)>(),
            )
            + table(self.constants.capacity(), size_of::<(IdentId, ConstState)>())
            + table(
                self.constant_locations.capacity(),
                size_of::<(IdentId, ConstLoc)>(),
            )
            + self.class_variables.as_ref().map_or(0, |vars| {
                table(vars.capacity(), size_of::<usize>())
                    + vars.capacity() * size_of::<(usize, IdentId, Value)>()
            })
            + table(self.ivar_names.capacity(), size_of::<usize>())
            + self.ivar_names.capacity() * size_of::<(usize, IdentId, IvarId)>()
    }
}

impl ClassInfo {
    pub(super) fn new() -> Self {
        Self {
            name: None,
            name_raw: None,
            name_value: None,
            name_permanent: false,
            name_explicit_temporary: false,
            name_erased: false,
            parent: None,
            refinements: Vec::new(),
            refined_class: None,
            refinement_owner: None,
            object: None,
            methods: HashMap::default(),
            constants: HashMap::default(),
            constant_locations: HashMap::default(),
            class_variables: None,
            dirty: std::cell::Cell::new(true),
            ivar_names: indexmap::IndexMap::default(),
            instance_ty: None,
            extension: None,
            alloc_func: None,
            alloc_own: false,
            no_to_str_at: std::cell::Cell::new(None),
            neq_basic_at: std::cell::Cell::new(None),
            eq_method_at: std::cell::Cell::new(None),
            match_method_at: std::cell::Cell::new(None),
            hash_method_at: std::cell::Cell::new(None),
            each_basic_at: std::cell::Cell::new(None),
            identity_key_at: std::cell::Cell::new(None),
            default_copy_at: std::cell::Cell::new(None),
            default_copy_freezes: std::cell::Cell::new(false),
            instance_singleton: false,
            singleton_requested: false,
        }
    }

    pub(super) fn copy(&self) -> Self {
        Self {
            name: None,
            name_raw: None,
            name_value: None,
            name_permanent: false,
            name_explicit_temporary: false,
            name_erased: false,
            parent: None,
            refinements: Vec::new(),
            refined_class: None,
            refinement_owner: None,
            object: None,
            methods: HashMap::default(),
            constants: HashMap::default(),
            constant_locations: HashMap::default(),
            class_variables: None,
            dirty: std::cell::Cell::new(true),
            ivar_names: self.ivar_names.clone(),
            instance_ty: self.instance_ty,
            extension: None,
            alloc_func: self.alloc_func,
            alloc_own: false,
            no_to_str_at: std::cell::Cell::new(None),
            neq_basic_at: std::cell::Cell::new(None),
            eq_method_at: std::cell::Cell::new(None),
            match_method_at: std::cell::Cell::new(None),
            hash_method_at: std::cell::Cell::new(None),
            each_basic_at: std::cell::Cell::new(None),
            identity_key_at: std::cell::Cell::new(None),
            default_copy_at: std::cell::Cell::new(None),
            default_copy_freezes: std::cell::Cell::new(false),
            instance_singleton: false,
            singleton_requested: false,
        }
    }

    /// Has some instance of this class been given a singleton class?
    /// See the field.
    pub(crate) fn instance_singleton(&self) -> bool {
        self.instance_singleton
    }

    pub(in crate::globals) fn set_instance_singleton(&mut self) {
        self.instance_singleton = true;
    }

    /// Whether this singleton class of a module is one CRuby would have
    /// made by now: it was asked for, or it carries a method (a module
    /// function, however it was defined).
    pub(crate) fn singleton_materialized(&self) -> bool {
        self.singleton_requested || !self.methods.is_empty()
    }

    ///
    /// Record that a `Value` was written into this entry, so the next minor
    /// GC scans it. Every such write must call this — see the `dirty` field.
    ///
    pub(super) fn mark_dirty(&self) {
        self.dirty.set(true);
    }

    #[cfg(feature = "gc-debug")]
    pub(super) fn is_dirty(&self) -> bool {
        self.dirty.get()
    }

    ///
    /// `gc-debug`: check the invariant a clean entry stands on — that a minor
    /// collection cannot free anything it holds. `object` is exempt: it is
    /// marked unconditionally (see `mark`).
    ///
    #[cfg(feature = "gc-debug")]
    pub(super) fn assert_all_values_old(&self, alloc: &alloc::Allocator<RValue>) {
        let check = |v: Value, what: &str| {
            if let Some(r) = v.try_rvalue() {
                assert!(
                    alloc.is_old(r),
                    "clean ClassInfo holds a young {what}: a writer is missing `mark_dirty()`"
                );
            }
        };
        if let Some(v) = self.object {
            check(v.as_val(), "class object");
        }
        if let Some(v) = self.name_value {
            check(v, "name value");
        }
        for state in self.constants.values() {
            if let Some(v) = state.marked_value() {
                check(v, "constant");
            }
        }
        if let Some(cv) = &self.class_variables {
            for &v in cv.values() {
                check(v, "class variable");
            }
        }
    }

    pub(crate) fn alloc_func(&self) -> Option<AllocFunc> {
        self.alloc_func
    }

    pub(super) fn no_to_str_at(&self) -> Option<u32> {
        self.no_to_str_at.get()
    }

    pub(super) fn set_no_to_str_at(&self, version: u32) {
        self.no_to_str_at.set(Some(version));
    }

    pub(super) fn neq_basic_at(&self) -> Option<u32> {
        self.neq_basic_at.get()
    }

    pub(super) fn set_neq_basic_at(&self, version: u32) {
        self.neq_basic_at.set(Some(version));
    }

    pub(super) fn match_method_at(&self) -> Option<(u32, FuncId)> {
        self.match_method_at.get()
    }

    pub(super) fn eq_method_at(&self) -> Option<(u32, FuncallEq)> {
        self.eq_method_at.get()
    }

    pub(super) fn set_eq_method_at(&self, version: u32, eq: FuncallEq) {
        self.eq_method_at.set(Some((version, eq)));
    }

    pub(super) fn hash_method_at(&self) -> Option<(u32, Option<FuncId>)> {
        self.hash_method_at.get()
    }

    pub(super) fn set_hash_method_at(&self, version: u32, fid: Option<FuncId>) {
        self.hash_method_at.set(Some((version, fid)));
    }

    pub(super) fn each_basic_at(&self) -> Option<(u32, bool)> {
        self.each_basic_at.get()
    }

    pub(super) fn set_each_basic_at(&self, version: u32, answer: bool) {
        self.each_basic_at.set(Some((version, answer)));
    }

    pub(super) fn identity_key_at(&self) -> Option<(u32, bool)> {
        self.identity_key_at.get()
    }

    pub(super) fn set_identity_key_at(&self, version: u32, answer: bool) {
        self.identity_key_at.set(Some((version, answer)));
    }

    pub(super) fn set_match_method_at(&self, version: u32, fid: FuncId) {
        self.match_method_at.set(Some((version, fid)));
    }

    pub(super) fn default_copy_at(&self) -> Option<u32> {
        self.default_copy_at.get()
    }

    pub(super) fn set_default_copy_at(&self, version: u32, freezes: bool) {
        self.default_copy_at.set(Some(version));
        self.default_copy_freezes.set(freezes);
    }

    pub(super) fn default_copy_freezes(&self) -> bool {
        self.default_copy_freezes.get()
    }

    pub(crate) fn set_alloc_func(&mut self, f: AllocFunc) {
        self.alloc_func = Some(f);
    }

    /// See the `alloc_own` field.
    pub(crate) fn alloc_own(&self) -> bool {
        self.alloc_own
    }

    pub(crate) fn set_alloc_own(&mut self) {
        self.alloc_own = true;
    }

    /// Change what instances of this class are (an extension giving an
    /// already defined class a native allocator). Only sound before any
    /// instance exists: the JIT lays out instance variables by this.
    pub(crate) fn set_instance_ty(&mut self, ty: ObjTy) {
        self.instance_ty = Some(ty);
    }

    pub(crate) fn clear_alloc_func(&mut self) {
        self.alloc_func = None;
    }

    pub(crate) fn get_module(&self) -> Module {
        self.object.unwrap()
    }

    pub(crate) fn try_get_module(&self) -> Option<Module> {
        self.object
    }

    #[inline]
    pub(crate) fn get_ivarid(&self, name: IdentId) -> Option<IvarId> {
        // Most classes have a handful of instance variables: a scan of the
        // entries is cheaper than hashing the name, and it does not depend
        // on whether the compiler happens to inline the map's probe into
        // the caller (`instance_variable_get` runs this per call).
        if self.ivar_names.len() <= 8 {
            return self
                .ivar_names
                .iter()
                .find_map(|(k, v)| (*k == name).then_some(*v));
        }
        self.ivar_names.get(&name).cloned()
    }

    pub(crate) fn ivar_len(&self) -> usize {
        self.ivar_names.len()
    }

    pub(crate) fn ivar_names(&self) -> impl Iterator<Item = (&IdentId, &IvarId)> {
        self.ivar_names.iter()
    }

    pub(crate) fn set_parent(&mut self, parent: ClassId) {
        self.parent = Some(parent);
    }

    /// Lexical parent (`Outer` in `Outer::Inner`), if any. Used by
    /// the descendant-walk in `propagate_permanent_name` and by
    /// `get_parents` to assemble a fully-qualified name.
    pub(crate) fn parent_id(&self) -> Option<ClassId> {
        self.parent
    }

    pub(crate) fn set_name(&mut self, name: String) {
        self.name = Some(name);
        self.name_raw = None;
        // Invalidate any cached frozen name Value so the next call to
        // `Module#name` rebuilds it from the current `name`.
        self.name_value = None;
        self.name_permanent = true;
        self.name_explicit_temporary = false;
        self.name_erased = false;
    }

    /// Set a non-permanent (temporary) name. Distinguished from
    /// `set_name` so `set_temporary_name` round-trips correctly and a
    /// later constant assignment can still promote the module to a
    /// permanent name.
    /// [`set_name`](Self::set_name) to a constant's name, its bytes
    /// kept when they are not UTF-8.
    pub(crate) fn set_name_ident(&mut self, name: IdentId) {
        self.set_name(name.to_string());
        self.name_raw = raw_class_name(name);
    }

    /// The bytes and encoding of the leaf name, when they are not
    /// UTF-8 (see `name_raw`).
    pub(crate) fn name_raw(&self) -> Option<&(Vec<u8>, crate::value::Encoding)> {
        self.name_raw.as_deref()
    }

    /// Name the module by `Module#set_temporary_name`: `name` is the
    /// frozen String that `Module#name` answers from now on.
    pub(crate) fn set_temporary_name(&mut self, name: Value) {
        let inner = name.as_rstring_inner();
        self.name = Some(match inner.to_str() {
            Ok(s) => s.to_string(),
            Err(_) => String::from_utf8_lossy(inner.as_bytes()).into_owned(),
        });
        self.name_raw = match inner.encoding() {
            crate::value::Encoding::UsAscii => None,
            enc => {
                ANY_RAW_CLASS_NAME.store(true, std::sync::atomic::Ordering::Relaxed);
                Some(Box::new((inner.as_bytes().to_vec(), enc)))
            }
        };
        self.name_value = Some(name);
        self.mark_dirty();
        self.name_permanent = false;
        self.name_explicit_temporary = true;
        self.name_erased = false;
    }

    pub(crate) fn clear_name(&mut self) {
        self.name = None;
        self.name_raw = None;
        self.name_value = None;
        self.name_permanent = false;
        self.name_explicit_temporary = false;
        self.name_erased = true;
    }

    pub(crate) fn is_name_erased(&self) -> bool {
        self.name_erased
    }

    /// Refinements defined directly on this module, in definition order.
    pub(crate) fn own_refinements(&self) -> &[ClassId] {
        &self.refinements
    }

    /// Register a refinement module created by `refine` on this module.
    /// A second `refine` of the same class reuses the existing module
    /// (CRuby: `Module#refine` is idempotent per refined class).
    pub(crate) fn add_refinement(&mut self, refinement: ClassId) {
        if !self.refinements.contains(&refinement) {
            self.refinements.push(refinement);
        }
    }

    /// The class this refinement module refines, if it is one.
    pub(crate) fn refined_class(&self) -> Option<ClassId> {
        self.refined_class
    }

    /// The module `refine` was called on, if this is a refinement module.
    pub(crate) fn refinement_owner(&self) -> Option<ClassId> {
        self.refinement_owner
    }

    pub(crate) fn set_refinement_of(&mut self, refined: ClassId, owner: ClassId) {
        self.refined_class = Some(refined);
        self.refinement_owner = Some(owner);
    }

    pub(crate) fn is_name_explicit_temporary(&self) -> bool {
        self.name_explicit_temporary
    }

    pub(crate) fn is_name_permanent(&self) -> bool {
        self.name_permanent
    }

    pub(crate) fn set_name_permanent(&mut self, permanent: bool) {
        self.name_permanent = permanent;
    }

    /// Drop the "set via `Module#set_temporary_name`" marker. Used
    /// when an enclosing anonymous ancestor gets a permanent name and
    /// thereby promotes this descendant: the previously-explicit
    /// temporary leaf must yield to the qualified parent-chain
    /// rendering.
    pub(crate) fn clear_explicit_temporary(&mut self) {
        self.name_explicit_temporary = false;
    }

    /// Force `Module#name` to recompute its frozen-string return next
    /// time it's called, instead of returning the cached value. Needed
    /// when something external to `set_name` mutates the rendered
    /// path — e.g. when a parent's permanence flips.
    ///
    /// A name given by `set_temporary_name` depends on nothing else, and
    /// stays.
    pub(crate) fn invalidate_cached_name_value(&mut self) {
        if !self.name_explicit_temporary {
            self.name_value = None;
        }
    }

    pub(crate) fn get_name(&self) -> Option<&str> {
        self.name.as_ref().map(|x| x.as_str())
    }

    pub(crate) fn cached_name_value(&self) -> Option<Value> {
        self.name_value
    }

    pub(crate) fn set_cached_name_value(&mut self, val: Value) {
        self.name_value = Some(val);
        self.mark_dirty();
    }

    pub(crate) fn record_constant_location(&mut self, name: IdentId, location: ConstLoc) {
        // An assignment made by the thread running this constant's
        // autoload is deferred along with the value it belongs to, so
        // that `const_source_location` in every other thread keeps
        // answering the `autoload` call site until the load finishes.
        if let Some(state) = self.constants.get_mut(&name)
            && let ConstStateKind::Autoload(entry) = &mut state.kind
            && entry.loading_here()
        {
            entry.location = Some(location);
            return;
        }
        self.constant_locations.insert(name, location);
    }

    pub(crate) fn get_constant_location(&self, name: IdentId) -> Option<&ConstLoc> {
        // The loading thread sees where the file actually assigned the
        // constant; everyone else still sees the `autoload` line.
        if let Some(entry) = self
            .constants
            .get(&name)
            .and_then(|state| state.autoload_entry())
            && entry.loading_here()
            && let Some(location) = &entry.location
        {
            return Some(location);
        }
        self.constant_locations.get(&name)
    }

    /// Returns true if a constant `name` is defined directly on this
    /// class/module (not inherited).
    pub(crate) fn has_own_constant(&self, name: IdentId) -> bool {
        self.constants.contains_key(&name)
    }

    /// Returns true if a method entry for `name` exists directly on
    /// this class/module's method table (not inherited). Used by
    /// visibility-modifier code to decide whether `private :foo` /
    /// `public :foo` constitutes adding the method to the table
    /// (which fires `method_added`) or merely flipping the visibility
    /// of an already-local entry (which doesn't).
    pub(crate) fn has_own_method(&self, name: IdentId) -> bool {
        self.methods.contains_key(&name)
    }

    /// The methods defined directly on this module, in no particular
    /// order.
    pub(crate) fn own_method_table(&self) -> impl Iterator<Item = (&IdentId, &MethodTableEntry)> {
        self.methods.iter()
    }

    /// Returns true if the constant `name` defined on this class/module is
    /// marked as private. Constants are public by default. Returns false if
    /// the constant is not defined on this class.
    pub(crate) fn is_constant_private(&self, name: IdentId) -> bool {
        self.constants
            .get(&name)
            .is_some_and(|state| state.is_private())
    }

    /// Marks the constant `name` as private. The caller is responsible for
    /// verifying that the constant is defined on this class.
    pub(crate) fn set_constant_private(&mut self, name: IdentId) {
        if let Some(state) = self.constants.get_mut(&name) {
            state.set_private();
        }
    }

    /// Marks the constant `name` as public. No-op if not currently private
    /// or not defined on this class.
    pub(crate) fn set_constant_public(&mut self, name: IdentId) {
        if let Some(state) = self.constants.get_mut(&name) {
            state.set_public();
        }
    }

    /// Marks the constant `name` as deprecated so that subsequent reads
    /// trigger a "constant ... is deprecated" warning. Caller must
    /// verify that `name` exists.
    pub(crate) fn set_constant_deprecated(&mut self, name: IdentId) {
        if let Some(state) = self.constants.get_mut(&name) {
            state.set_deprecated();
        }
    }

    pub(crate) fn instance_ty(&self) -> Option<ObjTy> {
        self.instance_ty
    }

    pub(crate) fn is_object_ty_instance(&self) -> bool {
        self.instance_ty == Some(ObjTy::OBJECT)
    }

    pub(crate) fn is_array_ty_instance(&self) -> bool {
        self.instance_ty == Some(ObjTy::ARRAY)
    }

    fn set_cvar(&mut self, name: IdentId, val: Value) {
        if let Some(cv) = &mut self.class_variables {
            if cv.insert(name, val).is_none() {
                crate::globals::cvar_state_inc();
            }
        } else {
            crate::globals::cvar_state_inc();
            let mut cv = indexmap::IndexMap::default();
            cv.insert(name, val);
            self.class_variables = Some(cv);
        }
        self.mark_dirty();
    }

    fn get_cvar(&self, name: IdentId) -> Option<Value> {
        self.class_variables.as_ref()?.get(&name).cloned()
    }

    pub(crate) fn remove_cvar(&mut self, name: IdentId) -> Option<Value> {
        // `shift_remove`, not `swap_remove`: removing one class variable
        // must not reorder the rest.
        let removed = self.class_variables.as_mut()?.shift_remove(&name);
        if removed.is_some() {
            crate::globals::cvar_state_inc();
        }
        removed
    }

    fn cvar_names(&self) -> Vec<IdentId> {
        match &self.class_variables {
            Some(cv) => cv.keys().cloned().collect(),
            None => vec![],
        }
    }

    ///
    /// Remove a constant with *name* in the class of *class_id*.
    ///
    /// If not found, return None. Visibility metadata is cleared
    /// automatically since it lives inside `ConstState`. Also clears any
    /// associated source-location entry.
    ///
    pub(in crate::globals) fn remove_constant(&mut self, name: IdentId) -> Option<Value> {
        let removed = self.constants.remove(&name).map(|state| match state.kind {
            ConstStateKind::Loaded(v) => v,
            ConstStateKind::Autoload(_) | ConstStateKind::LazyToplevelBinding => Value::nil(),
        });
        if removed.is_some() {
            self.constant_locations.remove(&name);
        }
        removed
    }
}

impl ClassInfoTable {
    /// The class variable `name` of `class_id`'s own table.
    #[inline]
    pub(crate) fn get_cvar(&self, class_id: ClassId, name: IdentId) -> Option<Value> {
        self[class_id].get_cvar(name)
    }

    pub(crate) fn get_module(&self, class_id: ClassId) -> Module {
        self[class_id].object.unwrap()
    }


    pub fn object_class(&self) -> Module {
        self.get_module(OBJECT_CLASS)
    }

    fn new_singleton_class(
        &mut self,
        super_class: impl Into<Option<Module>>,
        base: Value,
        original_class: ClassId,
    ) -> Module {
        let id = self.copy_class(original_class);
        let class_obj = Value::singleton_class_empty(id, super_class.into(), base).as_class();
        self.set_object(id, class_obj);
        self[id].mark_dirty();
        class_obj
    }

    /// Build the fully qualified `A::B::Leaf` name for *class_id*.
    /// Returns an empty string for anonymous classes whose `name` slot
    /// is `None` (the caller must decide how to render those — for the
    /// "already initialized constant" warning we fall back to the bare
    /// constant name). This is `ClassInfoTable`-local so call sites
    /// inside `set_constant` can use it without going through `Store`.
    pub(crate) fn qualified_name(&self, class_id: ClassId) -> String {
        if class_id == OBJECT_CLASS {
            return String::new();
        }
        if self[class_id].name.is_none() {
            // Anonymous owner: render its inspect form.
            let class_obj = self[class_id].get_module().as_val();
            let kind = if class_obj.ty() == Some(ObjTy::MODULE) {
                "Module"
            } else {
                "Class"
            };
            return format!("#<{kind}:0x{:016x}>", class_obj.id());
        }
        let mut parts = self.get_parents(class_id);
        parts.reverse();
        parts.join("::")
    }

    /// Whether *class_id* has no name at all, because some module on its
    /// lexical parent chain had its name erased by
    /// `Module#set_temporary_name(nil)`. Nesting under a never-named
    /// module still yields `#<Module:0x..>::Inner`; nesting under an
    /// *erased* one yields nothing, and re-naming that ancestor brings
    /// the whole subtree's names back.
    pub(crate) fn is_name_erased(&self, class: ClassId) -> bool {
        let mut cur = class;
        // (The bound keeps the walk finite where modules nest in a cycle
        // that `class` is not on.)
        for _ in 0..1024 {
            let info = &self[cur];
            if info.is_name_erased() {
                return true;
            }
            if info.is_name_permanent() || info.is_name_explicit_temporary() {
                // Everything below renders through this name.
                return false;
            }
            match info.parent {
                Some(parent) if parent != OBJECT_CLASS && parent != class => cur = parent,
                _ => return false,
            }
        }
        false
    }

    /// The path [`get_parents`](Self::get_parents) renders, as bytes,
    /// when a name on it has bytes or an encoding of its own (see
    /// `ClassInfo::name_raw`): each such segment as its own bytes. The
    /// path starts in the encoding of its outermost segment and takes
    /// that of a segment that is not ASCII, as `rb_str_append` does.
    /// `None` when no segment has one.
    pub(crate) fn get_class_path_raw(
        &self,
        class: ClassId,
    ) -> Option<(Vec<u8>, crate::value::Encoding)> {
        // The usual answer, without rendering anything: no class on the
        // chain has such a name.
        let mut c = class;
        for depth in 0.. {
            if self[c].name_raw.is_some() {
                break;
            }
            if self[c].is_name_explicit_temporary() {
                return None;
            }
            match self[c].parent {
                // (A chain that comes round is cut where `get_parents`
                // cuts it; the bound only keeps any other loop finite.)
                Some(p) if p != OBJECT_CLASS && p != class && depth < 1024 => c = p,
                _ => return None,
            }
        }
        // `get_parents` walks the parent chain from the leaf, a segment
        // per class, until it renders an anonymous one (always last).
        let segments = self.get_parents(class);
        // The encoding of the innermost raw segment that is not ASCII, and
        // that of the outermost segment.
        let mut raw_enc = None;
        let mut outer_enc = Encoding::UsAscii;
        let mut out: Vec<Vec<u8>> = Vec::with_capacity(segments.len());
        let mut cur = Some(class);
        for seg in &segments {
            let raw = cur.and_then(|c| {
                self[c]
                    .name_raw()
                    .filter(|_| self[c].name.as_deref() == Some(seg.as_str()))
            });
            match raw {
                Some((bytes, e)) => {
                    outer_enc = *e;
                    if !e.is_ascii_compatible() || !bytes.is_ascii() {
                        raw_enc.get_or_insert(*e);
                    }
                    out.push(bytes.clone());
                }
                None => {
                    outer_enc = Encoding::UsAscii;
                    out.push(seg.as_bytes().to_vec());
                }
            }
            cur = cur.and_then(|c| self[c].parent);
        }
        let enc = match raw_enc {
            Some(enc) => enc,
            None if segments.iter().all(|seg| seg.is_ascii()) => outer_enc,
            None => Encoding::UTF8,
        };
        out.reverse();
        Some((out.join(&b"::"[..]), enc))
    }

    pub(crate) fn get_parents(&self, mut class: ClassId) -> Vec<String> {
        let start = class;
        let mut parents = vec![self[class].name.clone().unwrap()];
        // A temporary name set by `set_temporary_name` is the whole path.
        if self[class].is_name_explicit_temporary() {
            return parents;
        }
        // The ancestors passed so far.
        let mut passed: smallvec::SmallVec<[ClassId; 8]> = smallvec::SmallVec::new();
        while let Some(parent) = self[class].parent {
            if parent == OBJECT_CLASS {
                break;
            }
            // A module nested under one of its own descendants
            // (`m::N::Back = m`) closes the chain: where it would come
            // round, the module whose name this is renders as the
            // anonymous module it was when the path was made, as CRuby
            // does. So does an ancestor on a cycle that `start` is not on.
            if parent == start || passed.contains(&parent) {
                let obj = self[parent].get_module().as_val();
                let kind = if obj.ty() == Some(ObjTy::MODULE) { "Module" } else { "Class" };
                parents.push(format!("#<{kind}:0x{:016x}>", obj.id()));
                break;
            }
            match self[parent].name.as_ref() {
                Some(name) => {
                    parents.push(name.to_string());
                    // A temporary name set by `set_temporary_name` is
                    // the whole prefix: nothing above it is rendered.
                    if self[parent].is_name_explicit_temporary() {
                        break;
                    }
                }
                None => {
                    // Anonymous ancestor: render its inspect form so the
                    // child still has a non-nil, qualifying name (e.g.
                    // `#<Module:0x..>::Inner`).
                    let parent_obj = self[parent].get_module().as_val();
                    let kind = if parent_obj.ty() == Some(ObjTy::MODULE) {
                        "Module"
                    } else {
                        "Class"
                    };
                    parents.push(format!("#<{kind}:0x{:016x}>", parent_obj.id()));
                    break;
                }
            }
            passed.push(parent);
            class = parent;
        }
        parents
    }

    ///
    /// Get a metaclass of *original*: ClassId.
    ///
    /// If not exists, create a new metaclass.
    ///
    pub(crate) fn get_metaclass(&mut self, original: ClassId) -> Module {
        let original_obj = self.get_module(original);
        if original_obj.as_val().ty() == Some(ObjTy::CLASS) {
            let class = self[original_obj.as_val().class()].get_module();
            // The metaclass exists iff the class field already points
            // at a singleton attached to us. (Checking attachment —
            // not just singleton-ness — matters for metaclasses of
            // metaclasses, whose class field starts out pointing at a
            // singleton attached to something else.)
            if class
                .is_singleton()
                .is_some_and(|attached| attached.id() == original_obj.as_val().id())
            {
                return class;
            }
            // Walk to the *real* superclass, skipping include-generated
            // iclasses: a lazily created metaclass (first demanded after
            // `include` ran, e.g. a builtin class with no class-level
            // methods) would otherwise chain to the *module's* metaclass
            // (`S(Range) → S(Enumerable) → … Module`), cutting `Class`'s
            // methods — `inherited`, `allocate`, … — out of the lookup.
            let super_singleton = match original_obj.get_real_superclass().map(|m| m.id()) {
                Some(id) => self.get_metaclass(id),
                None => self.get_module(CLASS_CLASS),
            };
            let mut original_obj = original_obj.as_val();
            let mut singleton = self.new_singleton_class(super_singleton, original_obj, class.id());
            original_obj.change_class(singleton.id());
            // MRI's eigenclass model: the class of a metaclass is the
            // metaclass of the class's class — so S(A).class is
            // S(Class), which is what makes
            // `A.singleton_class.is_a?(Class.singleton_class)` hold.
            // Class's own metaclass is its own class (the
            // self-referential root that terminates the recursion).
            let class_class = if class.id() == original {
                singleton.id()
            } else {
                // MRI's full eigenclass tower: the class of a
                // metaclass is the metaclass of the previous class —
                // also when that previous class is itself a metaclass
                // (S(S(A)).class == S(S(Class))). The recursion
                // terminates at Class, whose metaclass is
                // self-referential (the branch above).
                self.get_metaclass(class.id()).id()
            };
            singleton.change_class(class_class);
            #[cfg(debug_assertions)]
            {
                assert_eq!(singleton.id(), original_obj.class());
                assert_eq!(Some(original_obj), singleton.is_singleton());
            }
            singleton
        } else {
            // only happen when original_obj is Module, so we can unwrap() safely.
            self.get_singleton(original_obj.as_val()).unwrap()
        }
    }

    ///
    /// Get a singleton class of *obj*: Value.
    ///
    /// If not exists, create a new singleton class.
    ///
    pub(crate) fn get_singleton(&mut self, mut obj: Value) -> Result<Module> {
        // A class object's singleton is its metaclass, which lives in
        // MRI's eigenclass tower (`get_metaclass`). Its class field may
        // already point at a singleton attached to some *other* class —
        // S(Class) for a metaclass, by that tower — so the "already a
        // singleton" shortcut below would hand back a stranger's:
        // `Foo.singleton_class.extend(M)` then landed M on S(Class),
        // i.e. on the singleton of every class (found on lobsters'
        // Rails boot: a `class << self; extend Forwardable` made
        // ActiveSupport's `Module#delegate` resolve to Forwardable's).
        if obj.ty() == Some(ObjTy::CLASS) {
            return Ok(self.get_metaclass(obj.as_class_id()));
        }
        // `nil`, `true` and `false` are the only instances of their
        // classes, and those classes are their singleton classes (CRuby's
        // `special_singleton_class_of`): `nil.extend(M)` includes `M`
        // into NilClass, `def nil.foo` defines NilClass#foo.
        if obj.is_special_singleton() {
            return Ok(self[obj.class()].get_module());
        }
        let org_class = self[obj.class()].get_module();
        if org_class.is_singleton().is_some() {
            if obj.ty() == Some(ObjTy::MODULE) && !self[org_class.id()].singleton_requested {
                self[org_class.id()].singleton_requested = true;
            }
            return Ok(org_class);
        }
        // A Range or a Complex is frozen but an ordinary object: it gets
        // a (frozen) singleton class like any other frozen object.
        if let INTEGER_CLASS | FLOAT_CLASS | SYMBOL_CLASS = org_class.id() {
            return Err(MonorubyErr::typeerr("can't define singleton"));
        }
        // An object that was only `extend`ed sits in a class it shares
        // with every object extended alike. Its own singleton class is
        // what that object would have had all along: the real class with
        // the same modules mixed in, in the same order. The ivar table is
        // the shared class's, which is the layout the object's slots have.
        let (super_class, extended) = if org_class.is_extension() {
            let modules = self[org_class.id()]
                .extension
                .as_deref()
                .cloned()
                .unwrap_or_default();
            (org_class.get_real_class(), modules)
        } else {
            (org_class, vec![])
        };
        let mut singleton = self.new_singleton_class(super_class, obj, org_class.id());
        for module in extended {
            singleton.include_module_into_new_singleton(module)?;
        }
        obj.change_class(singleton.id());
        // The object's class just changed under any proof the JIT holds of
        // it: `Store::note_instance_singletons` settles that. A frozen
        // object cannot gain a method (`def` and `extend` both raise), so
        // it still behaves as an instance of its old class and does not
        // count; nor does a module, whose class is not what the JIT reasons
        // about (it gets a singleton class up front anyway).
        if !obj.is_frozen()
            && obj.ty() != Some(ObjTy::MODULE)
            && !self[org_class.id()].instance_singleton
        {
            self.new_instance_singletons.push(org_class.id());
        }
        // MRI's eigenclass model: a module's metaclass is classed by
        // Module's metaclass (classes route through `get_metaclass`,
        // which does the same with Class). A plain object's singleton
        // class keeps pointing at the receiver's real class's class.
        let singleton_meta = if obj.is_class_or_module().is_some() {
            self.get_metaclass(org_class.id()).id()
        } else {
            org_class.get_real_class().as_val().class()
        };
        singleton.change_class(singleton_meta);
        #[cfg(debug_assertions)]
        {
            assert_eq!(singleton.id(), obj.class());
        }
        // The singleton class of a frozen object is itself frozen.
        if obj.is_frozen() {
            singleton.as_val().set_frozen();
        }
        Ok(singleton)
    }

    ///
    /// The shared extension class `extend` moves *obj* to when it is
    /// given *module*, or `None` when *obj* has to get a singleton class
    /// of its own instead.
    ///
    /// Programs that decorate many short-lived objects (Loofah extends
    /// every node it scrubs, ~300 per request in shipit, with one of a
    /// couple dozen module lists) would otherwise create a singleton
    /// class per object — and the class table keeps every one, and its
    /// object, forever (#1942). Objects extended alike share one class
    /// here instead, keyed by the class they had and the module: the
    /// class does not refer to the object, so the object dies as any
    /// other does, and the call sites they flow through see a handful
    /// of classes rather than one per object.
    ///
    /// Only an ordinary object whose class is a real class or a shared
    /// extension class qualifies, and only for a module not already on
    /// that class's ancestry (where `include` would add nothing, and a
    /// transition recorded before the module got there would add it).
    ///
    pub(crate) fn shared_extension(
        &mut self,
        obj: Value,
        module: Module,
    ) -> Result<Option<ClassId>> {
        if obj.try_rvalue().is_none()
            || obj.is_class_or_module().is_some()
            || obj.is_special_singleton()
        {
            return Ok(None);
        }
        let from = self[obj.class()].get_module();
        if from.is_singleton().is_some() || from.is_iclass() {
            return Ok(None);
        }
        if let INTEGER_CLASS | FLOAT_CLASS | SYMBOL_CLASS = from.id() {
            return Ok(None);
        }
        if module.id() == from.id() || module.is_ancestor_of(from) {
            return Ok(None);
        }
        if let Some(&class) = self.extension_transitions.get(&(from.id(), module.id())) {
            return Ok(Some(class));
        }
        let mut modules = self[from.id()]
            .extension
            .as_deref()
            .cloned()
            .unwrap_or_default();
        modules.push(module);
        let real = from.get_real_class();
        // The ivar table is copied from the class the creating object is
        // in, which is the layout its slots have; objects joining later
        // are re-laid out against it (`Store::extend_into_shared`).
        let id = self.copy_class(from.id());
        let mut class_obj = Value::extension_class_empty(id, Some(real)).as_class();
        self.set_object(id, class_obj);
        self[id].mark_dirty();
        // Classed like a plain object's singleton class: by the real
        // class's class.
        class_obj.change_class(real.as_val().class());
        // A class nothing has resolved through yet: mixing in moves no
        // version (see `include_module_into_new_singleton`).
        for m in &modules {
            class_obj.include_module_into_new_singleton(*m)?;
        }
        self[id].extension = Some(Box::new(modules));
        self.extension_transitions.insert((from.id(), module.id()), id);
        Ok(Some(id))
    }

    ///
    /// Get a singleton class of *obj*: Value.
    ///
    /// If not exists, create a new singleton class.
    ///

    /// Whether *class_id*'s own method table contains an entry bound to
    /// *fid* (under any name). Used to recover the runtime cref of a
    /// method whose static lexical stamp went stale.
    pub(crate) fn class_owns_func(&self, class_id: ClassId, fid: FuncId) -> bool {
        self[class_id]
            .methods
            .values()
            .any(|e| e.func_id() == Some(fid))
    }

    /// Is `target` on the superclass chain of `start` (including
    /// `start` itself)?
    pub(crate) fn class_in_ancestors(&self, start: ClassId, target: ClassId) -> bool {
        let mut module = Some(self[start].get_module());
        while let Some(m) = module {
            if m.id() == target {
                return true;
            }
            module = m.superclass();
        }
        false
    }

    /// The JIT-side counterpart of `Executor::const_lexical_self_key`'s
    /// key computation: the VM keys a class/module receiver by the
    /// module's own id, and such a receiver reaches the JIT as its
    /// singleton class — map it back through the attachment. Any
    /// other class keys as itself.
    pub(crate) fn const_self_key_for_class(&self, self_class: ClassId) -> ClassId {
        match self[self_class]
            .get_module()
            .is_singleton()
            .and_then(|v| v.is_class_or_module())
        {
            Some(attached) => attached.id(),
            None => self_class,
        }
    }

    /// Class-keyed variant of the runtime-cref plausibility check:
    /// the statically stamped innermost cref is plausible for a
    /// receiver of class `self_class` when it lies on that class's
    /// ancestry, or — when `self_class` is the singleton class of a
    /// class/module — on the attached module's own ancestry (a
    /// singleton method runs with self == the module while its cref
    /// is the module or an enclosing scope). Receivers that find the
    /// stamp plausible all resolve constants identically, so the JIT
    /// may fold a cache entry filled through the static cref exactly
    /// when this holds for the compiled self class.
    pub(crate) fn static_cref_plausible_for_class(
        &self,
        self_class: ClassId,
        statically: ClassId,
    ) -> bool {
        if self.class_in_ancestors(self_class, statically) {
            return true;
        }
        if let Some(attached) = self[self_class]
            .get_module()
            .is_singleton()
            .and_then(|v| v.is_class_or_module())
        {
            if self.class_in_ancestors(attached.id(), statically) {
                return true;
            }
        }
        false
    }

    /// [`Self::has_singleton`], or the shared class of an object that
    /// was only `extend`ed — the class whose chain holds what CRuby's
    /// singleton class of the object would (`ModuleType::Extension`).
    pub(crate) fn has_singleton_like(&self, obj: Value) -> Option<Module> {
        let org_class = self[obj.class()].get_module();
        if org_class.is_singleton_like() {
            Some(org_class)
        } else {
            None
        }
    }

    pub(crate) fn has_singleton(&self, obj: Value) -> Option<Module> {
        let org_class = self[obj.class()].get_module();
        if org_class.is_singleton().is_some() {
            Some(org_class)
        } else {
            None
        }
    }

    ///
    /// Get a method with *name* in the class of *class_id*.
    ///   
    /// If not found, simply return None with no error.
    ///
    fn get_method(
        &self,
        class_id: ClassId,
        name: IdentId,
    ) -> Option<(FuncId, Visibility, ClassId)> {
        let entry = self[class_id].methods.get(&name)?;
        Some((entry.func_id()?, entry.visibility, entry.owner))
    }

    ///
    /// Get the method-table entry for *name* defined *directly* on
    /// *class_id* (no ancestor walk). Used by `Method#super_method` to
    /// locate the exact node a method (or its visibility shadow / alias)
    /// is installed on.
    ///
    pub(crate) fn own_method_entry(
        &self,
        class_id: ClassId,
        name: IdentId,
    ) -> Option<&MethodTableEntry> {
        self[class_id].methods.get(&name)
    }

    ///
    /// Check whether a method *name* of class *class_id* exists.
    ///
    /// This fn checks whole superclass chain everytime called.
    ///
    pub(super) fn search_method(&self, module: Module, name: IdentId) -> Option<MethodTableEntry> {
        self.search_method_from(module, None, name, &[], false)
    }

    ///
    /// Whether the first entry for *name* in *module*'s own ancestry (the
    /// module and what it includes or prepends) is a visibility shadow.
    /// `rb_undef` finds such an entry (CRuby's ZSUPER method entry) and
    /// undefines it, though no ancestor of the module supplies its body,
    /// so `Kernel.dup` after `module Kernel; private :m; end` can
    /// undefine `m` (delegate.rb does, #2391).
    ///
    pub(crate) fn module_has_visibility_shadow(&self, mut module: Module, name: IdentId) -> bool {
        loop {
            if !module.has_origin()
                && let Some(entry) = self[module.id()].methods.get(&name)
            {
                return entry.is_visibility_shadow();
            }
            module = match module.superclass() {
                Some(next) if next.is_iclass() => next,
                _ => return false,
            };
        }
    }

    ///
    /// The one uncached walk of *module*'s ancestor chain for *name*;
    /// [`Self::search_method`] and [`Self::search_method_by_class_id`] are
    /// it with no refinements, and the method cache
    /// (`Store::lookup_method`) fills from it.
    ///
    /// *refinements* are a scope's activated refinements. A refinement
    /// sits immediately ahead of the position it refines, so the walk
    /// probes it just before each module's own table. That keeps a
    /// subclass's real method ahead of a refinement of its *superclass*,
    /// which a two-phase "refinements first, then the chain" search would
    /// get wrong. `refinements` is empty for every scope that activated
    /// nothing, and the loop then costs one `is_empty` test per position.
    /// *after* is for `super` in a method of the refinement *after*: of the
    /// refinements of *module*, the search starts past that one.
    ///
    /// *within_module* is the search reflection does on a *module*
    /// (`Module#instance_method`, `undef_method`): the module itself and
    /// the modules it includes or prepends, and nothing further. A
    /// module's ancestors hold no class, so CRuby's
    /// `Comparable.instance_method(:to_s)` is a NameError. monoruby links
    /// every module's internal superclass to `Object` — that link is what
    /// lets a `module_function` body or a module's own singleton method
    /// reach `Kernel` — so the ordinary walk would answer `Kernel#to_s`
    /// here (#1966). This one stops where the chain leaves the include
    /// classes. A `public :to_s` in the module body is no definition
    /// either: with no ancestor of the module to supply the body, CRuby
    /// reports the name as undefined.
    ///
    pub(super) fn search_method_from(
        &self,
        mut module: Module,
        mut after: Option<ClassId>,
        name: IdentId,
        refinements: &[(ClassId, ClassId)],
        within_module: bool,
    ) -> Option<MethodTableEntry> {
        let mut visi = None;
        // A `public :inherited_method` declaration is a visibility modifier,
        // not a definition: CRuby records a ZSUPER entry that re-resolves the
        // real definition at call time, so redefining the ancestor's method
        // afterwards is picked up through the subclass too. Remember the
        // shadow and keep walking; its own `func_id` (a copy taken when the
        // declaration ran) is only the fallback for when no ancestor defines
        // the name any more.
        let mut shadow: Option<&MethodTableEntry> = None;
        loop {
            if !refinements.is_empty() {
                for refinement in self.refinements_at(module, after.take(), refinements) {
                    let Some(entry) = self[refinement].methods.get(&name) else {
                        continue;
                    };
                    // `private :m` in the `refine` block: the body is still
                    // the refined class's (#3121).
                    if entry.is_visibility_shadow() {
                        visi.get_or_insert(entry.visibility);
                        shadow.get_or_insert(entry);
                    } else if entry.func_id.is_some() {
                        let visibility = visi.unwrap_or(entry.visibility);
                        return Some(MethodTableEntry {
                            visibility,
                            ..entry.clone()
                        });
                    } else if entry.visibility == Visibility::Undefined {
                        return None;
                    }
                }
            }
            if !module.has_origin()
                && let Some(entry) = self[module.id()].methods.get(&name)
            {
                if entry.is_visibility_shadow() {
                    if visi.is_none() {
                        visi = Some(entry.visibility);
                    }
                    if shadow.is_none() {
                        shadow = Some(entry);
                    }
                } else if entry.func_id.is_some() {
                    let visibility = if let Some(visi) = visi {
                        visi
                    } else {
                        entry.visibility
                    };
                    return Some(match shadow {
                        // The shadow owns the entry as far as reflection is
                        // concerned (`C.instance_method(:m).owner == C`), but
                        // the body is whatever the ancestor defines *now*.
                        Some(shadow) => entry.clone().redeclared_by(shadow),
                        None => MethodTableEntry {
                            visibility,
                            ..entry.clone()
                        },
                    });
                } else if entry.visibility == Visibility::Undefined {
                    return None;
                } else if visi.is_none() {
                    visi = Some(entry.visibility);
                }
            }
            module = match module.superclass() {
                Some(next) if within_module && !next.is_iclass() => return None,
                Some(module) => module,
                None => {
                    // The class a refinement refines is on the chain, so
                    // without a definition there is no method.
                    let shadow =
                        shadow.filter(|shadow| self[shadow.owner].refined_class().is_none())?;
                    return Some(MethodTableEntry {
                        visibility: visi.unwrap_or(shadow.visibility),
                        ..shadow.clone()
                    });
                }
            };
        }
    }

    ///
    /// The refinements of *refinements* that are ahead of the position
    /// *module* of an ancestor chain, past *after* if that is one of them. A
    /// class may carry several activated refinements; they are ordered
    /// most-recently-activated first.
    ///
    fn refinements_at<'a>(
        &'a self,
        module: Module,
        after: Option<ClassId>,
        refinements: &'a [(ClassId, ClassId)],
    ) -> impl Iterator<Item = ClassId> + 'a {
        let class_id = module.id();
        let after = after.filter(|after| refinements.contains(&(class_id, *after)));
        refinements
            .iter()
            .filter(move |(refined, _)| *refined == class_id)
            .map(|(_, refinement)| *refinement)
            .skip_while(move |refinement| after.is_some_and(|after| after != *refinement))
            .skip(after.is_some() as usize)
            .filter(move |_| self.takes_refinements(module))
    }

    ///
    /// Whether the refinements of the class of *module* are ahead of this
    /// position of its chain. A class something was prepended to is in its
    /// own chain twice, at the head and, below the prepended modules, at its
    /// origin; its refinements are ahead of the head only, so that `super`
    /// in a prepended module does not come back to them.
    ///
    fn takes_refinements(&self, module: Module) -> bool {
        self.get_module(module.id())
            .origin()
            .is_none_or(|origin| origin.get().id() != module.get().id())
    }

    /// A method monoruby defines for its own use — `__assert`,
    /// `__warn_deprecated`, `___dlopen` — which CRuby has no counterpart
    /// of, so the reflection lists (`instance_methods`, `methods`, …)
    /// leave it out: a `__name` that is not a `__name__` (`__send__`,
    /// `__id__`, `__method__`, `__getobj__` are real), implemented
    /// natively or in the `builtins/*.rb` bootstrap tree.
    fn is_internal_helper(&self, name: IdentId, entry: &MethodTableEntry) -> bool {
        let Some(func_id) = entry.func_id() else {
            return false;
        };
        let name = name.get_name();
        name.starts_with("__") && !name.ends_with("__") && self.builtin_funcs.contains(&func_id)
    }

    ///
    /// Get public and protected method names in the class of *class_id*.
    ///
    pub(crate) fn get_method_names(&self, class_id: ClassId) -> Vec<Value> {
        self[class_id]
            .methods
            .iter()
            .filter_map(|(name, entry)| {
                if entry.is_public_protected() && !self.is_internal_helper(*name, entry) {
                    Some(Value::symbol(*name))
                } else {
                    None
                }
            })
            .collect()
    }

    /// Public-only method names on the class itself (no inheritance).
    /// Used by `Module#public_instance_methods(false)`. CRuby
    /// distinguishes public from protected for this query — protected
    /// methods belong to `protected_instance_methods`, not
    /// `public_instance_methods`.
    pub(crate) fn get_public_method_names(&self, class_id: ClassId) -> Vec<Value> {
        self[class_id]
            .methods
            .iter()
            .filter_map(|(name, entry)| {
                if entry.is_public() && !self.is_internal_helper(*name, entry) {
                    Some(Value::symbol(*name))
                } else {
                    None
                }
            })
            .collect()
    }

    /// Walk the class chain starting at *class_id*, gathering method names
    /// that match `visibility_filter`. The walk stops after the current
    /// module when `stop_after(module)` returns true, or when there is no
    /// further superclass.
    ///
    /// Closer-ancestor wins: once a name is resolved at one level (matched
    /// into `names`, or rejected as `Visibility::Undefined` / different
    /// visibility), deeper ancestors cannot shadow it. This is what makes
    /// `private :foo` on `Kernel` not surface `:foo` as private through
    /// `Object` — `Object`'s own public entry has already classified it.
    fn walk_method_names<F, G>(
        &self,
        class_id: ClassId,
        visibility_filter: F,
        stop_after: G,
    ) -> Vec<Value>
    where
        F: Fn(&MethodTableEntry) -> bool,
        G: Fn(Module) -> bool,
    {
        let mut names = HashSet::default();
        let mut exclude = HashSet::default();
        let mut module = self.get_module(class_id);
        loop {
            for (name, entry) in &self[module.id()].methods {
                if exclude.contains(name) || names.contains(name) {
                    continue;
                }
                if matches!(entry.visibility, Visibility::Undefined)
                    || self.is_internal_helper(*name, entry)
                {
                    exclude.insert(*name);
                } else if visibility_filter(entry) {
                    names.insert(*name);
                } else {
                    exclude.insert(*name);
                }
            }
            if stop_after(module) {
                break;
            }
            match module.superclass() {
                Some(superclass) => module = superclass,
                None => break,
            }
        }
        names.into_iter().map(|sym| Value::symbol(sym)).collect()
    }

    /// Where an inherited walk from `start` ends (CRuby's
    /// `class_instance_method_list` with `recur`): a class's list takes
    /// its whole ancestry, `Object`, `Kernel` and `BasicObject`
    /// included; a module's takes the module and the modules it
    /// includes, and stops before any class — monoruby links `Kernel`'s
    /// internal superclass to `Object` for lookup, which must not bleed
    /// `Object`'s methods into `Kernel.instance_methods`.
    fn chain_end(start: Module) -> impl Fn(Module) -> bool {
        let start_is_module = start.is_module();
        move |module: Module| match module.superclass() {
            None => true,
            Some(next) => start_is_module && !next.is_iclass(),
        }
    }

    /// Stop predicate for `(false)` / direct variants — process the
    /// singleton-class chain (singleton + iclasses inserted by `extend`)
    /// plus the first non-singleton, non-iclass class, then stop.
    fn stop_after_first_real_class(module: Module) -> bool {
        !module.is_singleton_like() && !module.is_iclass()
    }

    ///
    /// The class a protected call of *entry* is checked against: the
    /// caller's `self` must be a kind of it. CRuby's `defined_class` of
    /// the method entry the call resolved to (`vm_call_method`:
    /// `rb_obj_is_kind_of(cfp->self, me->defined_class)`), which is a fact
    /// of the *entry*, not of the method body:
    ///
    /// - a method the class defines: that class (or module);
    /// - `protected :name` in a subclass, for a method it inherits: the
    ///   subclass. The lookup hands such an entry out with the owner of
    ///   the visibility declaration (`search_method_from`), so a caller
    ///   that is a kind of the class the body was written in, but not of
    ///   the subclass, is refused (#2745);
    /// - a body another class installed again (`define_method(:m,
    ///   Base.instance_method(:m))`): the class that installed it;
    /// - an alias of a class's method: the class of the method it was made
    ///   of (CRuby copies the original's `defined_class`), but an alias of
    ///   a *module's* method is checked against the class the alias is
    ///   in (a module's entry has no `defined_class` to copy);
    /// - a method of a refinement: the class it refines
    ///   (`vm_defined_class_for_protected_call`), which no `self` is a
    ///   kind of the refinement module instead of.
    ///
    pub(crate) fn protected_scope(&self, entry: &MethodTableEntry) -> ClassId {
        let class = match entry.alias_of() {
            Some(from) if !self[from].get_module().is_module() => from,
            _ => entry.owner(),
        };
        self[class].refined_class().unwrap_or(class)
    }

    ///
    /// The visibility of *entry* as a frame whose `self` is of class
    /// *caller* meets it at a call with an explicit receiver: a protected
    /// method that frame may not call is `Private` to it, one it may call
    /// stays `Protected`. This is the one answer the compiler
    /// (`JitContext::jit_check_method`) and the class-version salvage
    /// (`check_method_for_name`) both go by, so a unit stands exactly as
    /// long as its calls are still the program's to make.
    ///
    pub(crate) fn visibility_from(&self, entry: &MethodTableEntry, caller: ClassId) -> Visibility {
        match entry.visibility() {
            Visibility::Protected
                if !crate::ancestry::is_a(
                    self[caller].get_module(),
                    self.protected_scope(entry),
                ) =>
            {
                Visibility::Private
            }
            visibility => visibility,
        }
    }

    fn is_protected(entry: &MethodTableEntry) -> bool {
        entry.func_id().is_some() && entry.visibility() == Visibility::Protected
    }

    /// Public-only walk of the ancestor chain. Closer-ancestor wins
    /// the visibility race so a `private`/`protected` modifier on a
    /// nearer module doesn't surface as public via a deeper public
    /// definition.
    pub(crate) fn get_public_method_names_inherit(&self, class_id: ClassId) -> Vec<Value> {
        self.walk_method_names(
            class_id,
            MethodTableEntry::is_public,
            Self::chain_end(self.get_module(class_id)),
        )
    }

    /// Public-only "non-inherited" view used by `Kernel#public_methods(false)`.
    pub(crate) fn get_public_method_names_direct(&self, class_id: ClassId) -> Vec<Value> {
        self.walk_method_names(
            class_id,
            MethodTableEntry::is_public,
            Self::stop_after_first_real_class,
        )
    }

    /// Private-only "non-inherited" view used by `Kernel#private_methods(false)`.
    pub(crate) fn get_private_method_names_direct(&self, class_id: ClassId) -> Vec<Value> {
        self.walk_method_names(
            class_id,
            MethodTableEntry::is_private,
            Self::stop_after_first_real_class,
        )
    }

    /// Protected-only "non-inherited" view used by `Kernel#protected_methods(false)`.
    pub(crate) fn get_protected_method_names_direct(&self, class_id: ClassId) -> Vec<Value> {
        self.walk_method_names(
            class_id,
            Self::is_protected,
            Self::stop_after_first_real_class,
        )
    }

    ///
    /// Get private method names in the class of *class_id*.
    ///  
    /// Get the immediate (direct) subclasses of *class_id*.
    /// Returns only real classes (not iclass entries, not singleton classes,
    /// not modules) whose direct superclass is *class_id*. The walk skips over
    /// any intermediate iclass nodes inserted by `include`/`prepend`.
    pub(crate) fn get_direct_subclasses(&self, class_id: ClassId) -> Vec<Value> {
        let mut index = self.subclass_index.borrow_mut();
        // File the entries added since the last query, and retry the ones
        // that were not ready then.
        let pending = std::mem::take(&mut index.pending);
        // `ClassId(0)` does not exist; its table slot is a placeholder.
        let upto = index.upto.max(1);
        for idx in pending
            .into_iter()
            .map(|id| id.u32() as usize)
            .chain(upto..self.table.len())
        {
            let cid = ClassId::new(idx as u32);
            let Some(module) = self.table[idx].object else {
                index.pending.push(cid);
                continue;
            };
            // Only real classes: not iclasses, singleton classes or
            // modules — none of them is a subclass of anything here.
            if module.is_singleton_like()
                || module.is_iclass()
                || module.as_val().ty() != Some(ObjTy::CLASS)
            {
                continue;
            }
            match module.get_real_superclass() {
                Some(superclass) => index.children.entry(superclass.id()).or_default().push(cid),
                None => index.pending.push(cid),
            }
        }
        index.upto = self.table.len();
        // Newest first, as CRuby lists them.
        index
            .children
            .get(&class_id)
            .into_iter()
            .flatten()
            .rev()
            .filter_map(|cid| self[*cid].object)
            .map(|module| module.as_val())
            .collect()
    }

    /// After `base.include_module(include_module)` runs on a module
    /// `base`, splice `include_module` into every class or module that
    /// had already mixed `base` in (CRuby 3.0+ `rb_include_module`'s
    /// walk over the module's subclasses): `c.include(m1); m1.include(m2)`
    /// makes `m2`'s methods visible on `c`'s instances, and a module that
    /// did `extend self` sees the new module's methods on itself.
    ///
    /// Only a module that has been mixed in somewhere can have iclasses,
    /// so the scan over the class table is skipped for the common case of
    /// a module including others in its own body before it is used.
    pub(crate) fn propagate_include_to_includers(&mut self, base: Module, include_module: Module) {
        if !base.is_module() || !base.is_mixed_in() {
            return;
        }
        let candidates: Vec<Module> = self
            .table
            .iter()
            .filter_map(|info| info.object)
            .filter(|m| !m.is_iclass() && m.id() != base.id())
            .collect();
        let mut changed = false;
        for mut module in candidates {
            changed |= module.propagate_include(base, include_module);
        }
        if changed {
            Globals::class_version_inc();
            Globals::const_version_inc();
        }
    }

    /// After `base.prepend_module(prepend_module)` runs (modifying
    /// `base`'s own chain), splice an iclass for `prepend_module` into
    /// every other class/module whose chain already contains an iclass
    /// that wraps `base`. This mirrors CRuby's
    /// `rb_prepend_module` → subclass-iteration propagation step (class.c
    /// ~L2070 in 4.0.2). Without it, a pattern like
    ///
    /// ```text
    /// b.include(a)   # b -> IA -> ...
    /// a.prepend(m)   # only a's own chain changes
    /// ```
    ///
    /// silently shadows `m` from `b`'s view because `b`'s chain still
    /// points at the un-modified `IA`.
    ///
    /// Implementation: brute-force scan the class table. For each
    /// class/module C ≠ `base_id`, walk C's superclass chain. If we
    /// encounter an iclass whose `class_id == base_id` and
    /// `prepend_module` is not already in the prepend region above it,
    /// insert a new iclass for `prepend_module` immediately above that
    /// iclass.
    pub(crate) fn propagate_prepend_to_subclasses(
        &mut self,
        base_id: ClassId,
        prepend_module: Module,
    ) {
        let prepend_id = prepend_module.id();
        // Snapshot which class objects exist now — `prepend_module`
        // might create new iclasses below as a side effect, but we only
        // want to update *pre-existing* subclasses, not iclasses we add.
        let candidates: Vec<Module> = self
            .table
            .iter()
            .filter_map(|info| info.object)
            .filter(|m| {
                // Skip iclasses (we walk via super through them) and
                // singleton classes (they carry their own metaclass
                // semantics; CRuby's propagation skips them too).
                !m.is_iclass() && !m.is_singleton_like() && m.id() != base_id
            })
            .collect();

        for module in candidates {
            // Find the iclass node `IA` (wrapping base_id) in module's
            // chain, walking head→super. We need a `&mut` reference to
            // the predecessor of IA so we can re-link it through a new
            // prepend iclass. Track predecessor in `prev`.
            let mut prev = module;
            let mut cur = match module.superclass() {
                Some(s) => s,
                None => continue,
            };
            // Track whether we've seen `prepend_id` in the prepend
            // region of `module` above `IA` — if so, skip insertion to
            // avoid duplicate iclasses. (The prepend region of a class
            // with origin sits between head and origin; for a class
            // without origin, the whole chain.)
            let module_origin = module.origin();
            let mut already_present = false;
            let target_iclass = loop {
                if cur.is_iclass() && cur.id() == prepend_id {
                    already_present = true;
                }
                if cur.is_iclass() && cur.id() == base_id {
                    break Some(cur);
                }
                if let Some(o) = module_origin
                    && cur.as_val() == o.as_val()
                {
                    // Reached `module`'s origin without finding IA;
                    // base isn't in `module`'s prepend-side chain, so
                    // there is nothing to propagate to here.
                    break None;
                }
                match cur.superclass() {
                    Some(next) => {
                        prev = cur;
                        cur = next;
                    }
                    None => break None,
                }
            };
            let Some(target) = target_iclass else {
                continue;
            };
            if already_present {
                continue;
            }
            // Insert a fresh iclass for `prepend_module` between `prev`
            // and `target`. `prev.superclass = new_iclass`,
            // `new_iclass.superclass = target`.
            let new_iclass = Value::iclass(prepend_id, Some(target)).as_class();
            let mut prev_mut = prev;
            prev_mut.set_superclass(Some(new_iclass));
            // An existing chain changed under its class variables.
            crate::globals::cvar_state_inc();
        }
    }

    pub(crate) fn get_private_method_names(&self, class_id: ClassId) -> Vec<Value> {
        self[class_id]
            .methods
            .iter()
            .filter_map(|(name, entry)| {
                if entry.is_private() && !self.is_internal_helper(*name, entry) {
                    Some(Value::symbol(*name))
                } else {
                    None
                }
            })
            .collect()
    }

    /// Names of methods explicitly undefined on *class_id* itself (via
    /// `undef_method`), regardless of whether the name was originally
    /// defined here or only inherited.
    pub(crate) fn get_undefined_instance_methods(&self, class_id: ClassId) -> Vec<Value> {
        self[class_id]
            .methods
            .iter()
            .filter_map(|(name, entry)| {
                if matches!(entry.visibility, Visibility::Undefined) {
                    Some(Value::symbol(*name))
                } else {
                    None
                }
            })
            .collect()
    }

    ///
    /// Get public and protected method names in the class of *class_id* and its ancesters.
    ///
    pub(crate) fn get_method_names_inherit(
        &self,
        class_id: ClassId,
        only_singleton: bool,
    ) -> Vec<Value> {
        let mut names = HashSet::default();
        let mut module = self.get_module(class_id);
        let chain_end = Self::chain_end(module);
        let mut exclude = HashSet::default();
        loop {
            // Collecting singleton methods stops at the first ordinary
            // class on the chain (`Object` for plain objects, `Class` /
            // `Module` for class/module receivers): everything past it is
            // instance-method territory — including modules prepended to
            // `Module` itself, which must not surface here.
            if only_singleton && !module.is_singleton_like() && !module.is_iclass() {
                break;
            }
            if !only_singleton || module.is_singleton_like() || module.is_iclass() {
                for (name, entry) in &self[module.id()].methods {
                    // Closer ancestor wins: skip names already resolved
                    // here. This is what makes `private :foo` on Kernel
                    // not surface `:foo` as private through Object —
                    // Object's own public entry has already classified
                    // it.
                    if exclude.contains(name) || names.contains(name) {
                        continue;
                    }
                    if matches!(
                        entry.visibility,
                        Visibility::Undefined | Visibility::Private
                    ) || self.is_internal_helper(*name, entry)
                    {
                        exclude.insert(*name);
                    } else if entry.is_public_protected() {
                        names.insert(*name);
                    }
                }
            }
            if chain_end(module) {
                break;
            }
            module = module.superclass().unwrap();
        }
        names.into_iter().map(|sym| Value::symbol(sym)).collect()
    }

    ///
    /// Get private method names in the class of *class_id* and its ancestors.
    ///
    pub(crate) fn get_private_method_names_inherit(&self, class_id: ClassId) -> Vec<Value> {
        self.walk_method_names(
            class_id,
            MethodTableEntry::is_private,
            Self::chain_end(self.get_module(class_id)),
        )
    }

    ///
    /// Get protected method names in the class of *class_id*.
    ///
    pub(crate) fn get_protected_method_names(&self, class_id: ClassId) -> Vec<Value> {
        self[class_id]
            .methods
            .iter()
            .filter_map(|(name, entry)| {
                if entry.func_id().is_some()
                    && entry.visibility() == Visibility::Protected
                    && !self.is_internal_helper(*name, entry)
                {
                    Some(Value::symbol(*name))
                } else {
                    None
                }
            })
            .collect()
    }

    ///
    /// Get protected method names in the class of *class_id* and its ancestors.
    ///
    pub(crate) fn get_protected_method_names_inherit(&self, class_id: ClassId) -> Vec<Value> {
        self.walk_method_names(
            class_id,
            Self::is_protected,
            Self::chain_end(self.get_module(class_id)),
        )
    }

    fn generate_class_obj(
        &mut self,
        name: Option<IdentId>,
        class_id: ClassId,
        superclass: Option<Module>,
        parent: Option<ClassId>,
        is_module: bool,
        instance_ty: Option<ObjTy>,
    ) -> Module {
        let instance_ty = if is_module {
            None
        } else if let Some(ty) = instance_ty {
            Some(ty)
        } else if let Some(superclass) = superclass {
            self[superclass.id()].instance_ty
        } else {
            Some(ObjTy::OBJECT)
        };
        let class_obj = if is_module {
            Value::module_empty(class_id, superclass)
        } else {
            Value::class_empty(class_id, superclass)
        };
        // Inherit `alloc_func` from the superclass. Modules have no alloc_func.
        // Builtin classes that need a custom allocator will overwrite this
        // later via `ClassInfo::set_alloc_func`.
        let inherited_alloc = if is_module {
            None
        } else if let Some(sc) = superclass {
            self[sc.id()].alloc_func
        } else {
            None
        };
        // A class/module is "permanently" named only if its leaf name was
        // assigned and the surrounding lexical parent is itself
        // permanent (so the full qualified name is reachable from a
        // top-level constant). `Object` itself counts as permanent.
        let parent_permanent = match parent {
            Some(p) => p == OBJECT_CLASS || self[p].is_name_permanent(),
            None => false,
        };
        self.set_object(class_id, class_obj.as_class());
        self[class_id].mark_dirty();
        self[class_id].name = name.map(|id| id.to_string());
        self[class_id].name_raw = name.and_then(raw_class_name);
        self[class_id].name_permanent = name.is_some() && parent_permanent;
        self[class_id].parent = parent;
        self[class_id].instance_ty = instance_ty;
        self[class_id].alloc_func = inherited_alloc;
        if let Some(name) = name {
            self.set_constant(parent.unwrap(), name, class_obj);
        }
        class_obj.as_class()
    }
}

impl ClassInfoTable {
    pub(crate) fn define_module_with_identid(
        &mut self,
        name_id: IdentId,
        parent: ClassId,
    ) -> Module {
        let object_class = self.object_class();
        self.define_class_inner(Some(name_id), Some(object_class), Some(parent), true, None)
    }

    pub(crate) fn define_toplevel_module(&mut self, name: &str) -> Module {
        let name_id = IdentId::get_id(name);
        self.define_module_with_identid(name_id, OBJECT_CLASS)
    }

    pub(crate) fn define_class_with_identid(
        &mut self,
        name_id: IdentId,
        superclass: impl Into<Option<Module>>,
        parent: ClassId,
    ) -> Module {
        self.define_class_inner(Some(name_id), superclass, Some(parent), false, None)
    }

    pub(crate) fn define_class(
        &mut self,
        name: &str,
        superclass: impl Into<Option<Module>>,
        parent: ClassId,
    ) -> Module {
        let name_id = IdentId::get_id(name);
        self.define_class_with_identid(name_id, superclass, parent)
    }

    /// `define_class` with the instance object type spelled out (a class
    /// whose instances are native objects, not `ObjTy::OBJECT`): the JIT
    /// and the interpreter then keep its ivars in the heap table instead
    /// of the inline slots. Subclasses inherit the type.
    pub(crate) fn define_class_with_instance_ty(
        &mut self,
        name: &str,
        superclass: impl Into<Option<Module>>,
        parent: ClassId,
        instance_ty: ObjTy,
    ) -> Module {
        let name_id = IdentId::get_id(name);
        self.define_class_inner(Some(name_id), superclass, Some(parent), false, Some(instance_ty))
    }

    /// A class with a display name but no constant binding and a custom
    /// instance type — CRuby's `rb_class_new` + `rb_set_class_path`
    /// pattern, used for `ARGF.class` (its name cannot be a constant).
    pub(crate) fn define_dotted_class(
        &mut self,
        name: &str,
        superclass: Option<Module>,
        instance_ty: ObjTy,
    ) -> Module {
        let superclass = match superclass {
            Some(class) => class,
            None => self.object_class(),
        };
        let module = self.define_class_inner(None, superclass, None, false, Some(instance_ty));
        self[module.id()].set_name(name.to_string());
        module
    }

    // TODO: we must name the unnamed class when the class object is assigned to constant later.
    pub(crate) fn define_unnamed_class(&mut self, superclass: Option<Module>) -> Module {
        let superclass = match superclass {
            Some(class) => class,
            None => self.object_class(),
        };
        // The instance layout is the superclass's, as for `class X < S`:
        // `Class.new(String)` makes Strings.
        self.define_class_inner(None, superclass, None, false, None)
    }

    /// Allocate an uninitialized class object (no superclass).
    /// This corresponds to `Class.allocate` in Ruby.
    pub(crate) fn allocate_uninit_class(&mut self) -> Module {
        self.define_class_inner(None, None::<Module>, None, false, Some(ObjTy::OBJECT))
    }

    pub(crate) fn define_unnamed_module(&mut self) -> Module {
        let object_class = self.object_class();
        self.define_class_inner(None, Some(object_class), None, true, None)
    }

    /// Create an anonymous duplicate of `original_class` that owns its own
    /// method table. Used by `Module#dup` / `Module#clone` so that subsequent
    /// `undef_method`, `define_method`, constant assignment, etc. on the copy
    /// do not bleed into the original module/class.
    ///
    /// The new module inherits the same superclass as the original, has no
    /// name, and is registered under no parent. Its methods, constants,
    /// constant source locations, and class variables are deep-cloned. The
    /// new module is a plain module (ObjTy::MODULE) regardless of whether
    /// the original was a class or module — matching CRuby's behaviour of
    /// producing an anonymous duplicate usable for `include`.
    pub(crate) fn duplicate_module(&mut self, original_class: ClassId) -> Module {
        let orig = &self[original_class];
        let orig_module = self.get_module(original_class);
        let is_module = orig.instance_ty.is_none();
        let instance_ty = orig.instance_ty;
        // Snapshot data we need to copy before borrowing mut.
        let methods = orig.methods.clone();
        let constants = orig.constants.clone();
        let constant_locations = orig.constant_locations.clone();
        let class_variables = orig.class_variables.clone();
        let alloc_func = orig.alloc_func;

        // The original may have prepended modules. In that case its
        // `superclass` chain looks like: head -> IM_p1 -> IM_p2 -> ...
        // -> origin -> real_super. Cloning `superclass` directly would
        // make the dup share the original's prepend iclasses (bad: the
        // dup's content would still surface via the original's origin).
        // Instead, take the dup's *real* super (the part below the
        // origin) and re-prepend each module on the dup so it gets its
        // own iclass set.
        let (real_super, prepended_module_ids): (Option<Module>, Vec<ClassId>) = {
            if let Some(origin) = orig_module.origin() {
                // Collect prepended module ids in chain order: walk
                // head.super through origin, gathering iclasses.
                let mut ids = Vec::new();
                let mut cur = orig_module.superclass();
                while let Some(node) = cur {
                    if node.id() == origin.id() && node.is_iclass() {
                        // reached origin iclass — stop
                        break;
                    }
                    if node.is_iclass() {
                        ids.push(node.id());
                    }
                    cur = node.superclass();
                }
                (origin.superclass(), ids)
            } else {
                (orig_module.superclass(), Vec::new())
            }
        };

        let new_id = self.add_class();
        let class_obj = if is_module {
            Value::module_empty(new_id, real_super)
        } else {
            Value::class_empty(new_id, real_super)
        };
        self.set_object(new_id, class_obj.as_class());
        let info = &mut self[new_id];
        info.name = None;
        info.name_raw = None;
        info.parent = None;
        info.instance_ty = instance_ty;
        info.methods = methods;
        info.constants = constants;
        info.constant_locations = constant_locations;
        info.class_variables = class_variables;
        info.alloc_func = alloc_func;
        info.mark_dirty();

        // Duplicate the singleton class too: CRuby's Module#initialize_copy
        // clones the singleton class so `def self.foo` and `extend`-ed modules
        // on the original are reachable through the dup.
        //
        // NOTE: must happen *before* re-prepending modules below — the
        // metaclass's super is built from the dup's superclass at the
        // moment `get_metaclass` runs. If we prepended first, the
        // dup's super would already be a prepend iclass, throwing the
        // metaclass chain off (and breaking `is_a?(Class)`).
        let orig_meta = self.get_metaclass(original_class);
        let new_meta = self.get_metaclass(new_id);

        // Re-prepend the original's prepended modules, in reverse so
        // the resulting chain order matches the original (the iclass
        // closest to head was the last to be prepended).
        let mut new_module = class_obj.as_class();
        for mod_id in prepended_module_ids.into_iter().rev() {
            let m = self.get_module(mod_id);
            let _ = new_module.prepend_module(m);
        }

        // Copy singleton-class method/constant/cvar tables.
        let orig_meta_info = &self[orig_meta.id()];
        let m_methods = orig_meta_info.methods.clone();
        let m_constants = orig_meta_info.constants.clone();
        let m_constant_locations = orig_meta_info.constant_locations.clone();
        let m_class_variables = orig_meta_info.class_variables.clone();
        let new_meta_info = &mut self[new_meta.id()];
        new_meta_info.methods = m_methods;
        new_meta_info.constants = m_constants;
        new_meta_info.constant_locations = m_constant_locations;
        new_meta_info.class_variables = m_class_variables;
        new_meta_info.mark_dirty();

        // Replicate `extend`-ed modules (iclasses hanging off the original
        // metaclass's superclass chain) on the new metaclass in the same
        // order. `include_module` prepends, so walk the original chain from
        // nearest to furthest and re-include in reverse.
        let mut included: Vec<ClassId> = vec![];
        let mut cur = orig_meta.superclass();
        while let Some(sc) = cur
            && sc.is_iclass()
        {
            included.push(sc.id());
            cur = sc.superclass();
        }
        let mut new_meta = new_meta;
        for mod_id in included.into_iter().rev() {
            let module = self.get_module(mod_id);
            let _ = new_meta.include_module(module);
        }

        class_obj.as_class()
    }

    /// `Kernel#clone`'s singleton-class copy (CRuby's
    /// `rb_singleton_class_clone_and_attach`): when *original* has a
    /// singleton class, give *copy* its own fresh singleton class with the
    /// same method/constant/class-variable tables and the same `extend`-ed
    /// modules. Without this the two objects share one singleton class, and
    /// `def copy.x` / `copy.extend(m)` after the clone bleed into the
    /// original (and vice versa).
    ///
    /// The caller must keep *copy* rooted: minting the singleton class and
    /// its iclasses allocates.
    pub(crate) fn clone_singleton_class(&mut self, original: Value, mut copy: Value) -> Result<()> {
        let org_sc = self[original.class()].get_module();
        if org_sc.is_singleton().is_none() {
            return Ok(());
        }
        // `clone_value` copied the class field verbatim, so the copy still
        // points at the *original's* singleton. Re-attach it to the real
        // class first so `get_singleton` mints a fresh one.
        let real = org_sc.get_real_class();
        copy.change_class(real.id());
        let mut new_sc = self.get_singleton(copy)?;
        let org_info = &self[org_sc.id()];
        let mut methods = org_info.methods.clone();
        // Entries stamp their defining class as `owner` (surfaced by
        // `Method#owner`); on the copied table that must be the *new*
        // singleton, as it is in CRuby.
        for entry in methods.values_mut() {
            if entry.owner == org_sc.id() {
                entry.owner = new_sc.id();
            }
        }
        let constants = org_info.constants.clone();
        let constant_locations = org_info.constant_locations.clone();
        let class_variables = org_info.class_variables.clone();
        // The copy's instance variables are the original's slots verbatim,
        // laid out by the original singleton's table — which holds the
        // names set after the singleton class was made, past the ones it
        // took over from the real class. The fresh singleton copied the
        // real class's table instead; give it the layout the slots have.
        let ivar_names = org_info.ivar_names.clone();
        let new_info = &mut self[new_sc.id()];
        new_info.ivar_names = ivar_names;
        new_info.methods = methods;
        new_info.constants = constants;
        new_info.constant_locations = constant_locations;
        new_info.class_variables = class_variables;
        new_info.mark_dirty();
        // Replicate `extend`-ed modules (iclasses on the original
        // singleton's superclass chain) in the same order; `include_module`
        // prepends, so walk nearest-to-furthest and re-include in reverse.
        let mut included: Vec<ClassId> = vec![];
        let mut cur = org_sc.superclass();
        while let Some(sc) = cur
            && sc.is_iclass()
        {
            included.push(sc.id());
            cur = sc.superclass();
        }
        for mod_id in included.into_iter().rev() {
            let module = self.get_module(mod_id);
            let _ = new_sc.include_module(module);
        }
        Ok(())
    }

    pub(crate) fn define_struct_class(
        &mut self,
        name: Option<IdentId>,
        superclass: Module,
    ) -> Module {
        // Named structs nest under the receiver of `new`. For
        // `Struct.new('Computer', :size)` that's Struct itself
        // (so `Struct::Computer`); for `Apple.new('Computer', :size)`
        // where `Apple < Struct`, that's Apple (so `Apple::Computer`),
        // matching CRuby's "creates a constant in subclass' namespace".
        let parent = if name.is_some() {
            Some(superclass.id())
        } else {
            None
        };
        // Struct subclasses tag their RValue as STRUCT (slot-array
        // storage) rather than OBJECT (ivar-only storage). Members are
        // stored in the per-instance slot vector instead of leaking out
        // as ivars from `instance_variables` introspection.
        let m = self.define_class_inner(name, superclass, parent, false, Some(ObjTy::STRUCT));
        // Struct itself has no alloc_func, so a class created with `<` Struct
        // would inherit None. `Struct.new(...)` however produces instantiable
        // classes — install the struct-specific allocator that allocates a
        // slot vector sized to the class's `/members` array.
        self[m.id()].set_alloc_func(struct_alloc_func);
        m
    }

    fn define_class_inner(
        &mut self,
        name_id: Option<IdentId>,
        superclass: impl Into<Option<Module>>,
        parent: Option<ClassId>,
        is_module: bool,
        instance_ty: Option<ObjTy>,
    ) -> Module {
        let class_id = self.add_class();
        let obj = self.generate_class_obj(
            name_id,
            class_id,
            superclass.into(),
            parent,
            is_module,
            instance_ty,
        );
        self.get_metaclass(class_id);
        obj
    }

    pub(crate) fn define_builtin_class(
        &mut self,
        name: &str,
        class_id: ClassId,
        superclass: impl Into<Option<Module>>,
        parent: ClassId,
        instance_ty: impl Into<Option<ObjTy>>,
    ) -> Module {
        let name_id = IdentId::get_id(name);
        self.def_builtin_class(class_id);
        self.generate_class_obj(
            Some(name_id),
            class_id,
            superclass.into(),
            Some(parent),
            false,
            instance_ty.into(),
        )
    }

    pub(crate) fn define_builtin_exception_class(
        &mut self,
        name: &str,
        class_id: ClassId,
        superclass: impl Into<Option<Module>>,
    ) -> Module {
        let m =
            self.define_builtin_class(name, class_id, superclass, OBJECT_CLASS, ObjTy::EXCEPTION);
        self.get_metaclass(class_id);
        m
    }

    /// A builtin exception class named `name` under `Object` but not
    /// bound to a constant there, as CRuby's `fatal`: its name is not a
    /// valid constant name, so `Object.const_get` refuses it and
    /// `Object.constants` does not list it.
    pub(crate) fn define_builtin_unbound_exception_class(
        &mut self,
        name: &str,
        class_id: ClassId,
        superclass: impl Into<Option<Module>>,
    ) -> Module {
        self.def_builtin_class(class_id);
        let m = self.generate_class_obj(
            None,
            class_id,
            superclass.into(),
            Some(OBJECT_CLASS),
            false,
            Some(ObjTy::EXCEPTION),
        );
        self[class_id].name = Some(name.to_string());
        self[class_id].name_permanent = true;
        self.get_metaclass(class_id);
        m
    }

    pub(crate) fn define_builtin_class_under_obj(
        &mut self,
        name: &str,
        class_id: ClassId,
        instance_ty: impl Into<Option<ObjTy>>,
    ) -> Module {
        let object_class = self.object_class();
        self.define_builtin_class(
            name,
            class_id,
            Some(object_class),
            OBJECT_CLASS,
            instance_ty,
        )
    }

    pub(crate) fn define_class_under_obj(&mut self, name: &str) -> Module {
        let name_id = IdentId::get_id(name);
        let object_class = self.object_class();
        self.define_class_inner(
            Some(name_id),
            Some(object_class),
            Some(OBJECT_CLASS),
            false,
            None,
        )
    }
}

impl Store {
    pub(crate) fn get_class_variable_names(&self, class_id: ClassId) -> Vec<IdentId> {
        self[class_id].cvar_names()
    }

    ///
    /// Add a new method *func* with *name* to the class of *class_id*.
    ///
    /// This fn increments class version.
    ///
    pub(crate) fn add_method(
        &mut self,
        class_id: ClassId,
        name: IdentId,
        func_id: FuncId,
        visibility: Visibility,
    ) {
        self.add_method_inner(class_id, name, func_id, visibility, name, None)
    }

    ///
    /// Add a method whose *original* definition name differs from the
    /// installed *name* (used by `alias_method` and `define_method`
    /// from a Method/UnboundMethod, so `Method#original_name` and the
    /// `#name(original)` inspect form can recover the source name).
    ///
    pub(crate) fn add_method_with_original(
        &mut self,
        class_id: ClassId,
        name: IdentId,
        func_id: FuncId,
        visibility: Visibility,
        original_name: IdentId,
        alias_of: Option<ClassId>,
    ) {
        self.add_method_inner(class_id, name, func_id, visibility, original_name, alias_of)
    }

    ///
    /// Add a new method *func* with *name* to the class of *class_id*.
    ///
    /// This fn increments class version.
    ///
    fn add_method_inner(
        &mut self,
        owner: ClassId,
        name: IdentId,
        func_id: FuncId,
        visibility: Visibility,
        original_name: IdentId,
        alias_of: Option<ClassId>,
    ) {
        self[func_id].set_owner_class(owner);
        if name != original_name && alias_of.is_none() {
            self[func_id].add_other_name(name);
        }
        let meta = self[func_id].meta();
        if meta.is_native() || meta.is_internal_builtin() {
            self.classes.builtin_funcs.insert(func_id);
        }
        self.insert_method(
            owner,
            name,
            MethodTableEntry {
                owner,
                func_id: Some(func_id),
                visibility,
                original_name,
                visibility_shadow: false,
                alias_of,
            },
        );
        #[cfg(feature = "perf")]
        {
            let info = self[func_id].get_wrapper_info();
            let desc = self.func_description(func_id);
            JitModule::perf_write(info, &desc);
        }
    }

    ///
    /// Add a new empty method with *name* to the class of *class_id*.
    ///
    /// This fn increments class version.
    ///
    pub(crate) fn add_empty_method(
        &mut self,
        owner: ClassId,
        name: IdentId,
        visibility: Visibility,
    ) {
        self.insert_method(
            owner,
            name,
            MethodTableEntry {
                owner,
                func_id: None,
                visibility,
                original_name: name,
                visibility_shadow: false,
                alias_of: None,
            },
        );
    }

    ///
    /// The body of the method *name* of *class_id* itself that a new
    /// definition (with the body *new*) discards, None when nothing is lost
    /// by it: CRuby warns "method redefined" for no other.
    ///
    /// That is an alias, or a body that some entry still names after the
    /// change: an alias of it, or the method made of its `Method` object.
    /// The core's twins (`collect` / `map`) are methods of their own.
    ///
    pub(crate) fn replaced_definition(
        &self,
        class_id: ClassId,
        name: IdentId,
        new: Option<FuncId>,
    ) -> Option<FuncId> {
        let entry = self.classes[class_id].methods.get(&name)?;
        let old = entry.func_id().filter(|old| Some(*old) != new)?;
        let original_name = entry.original_name();
        if entry.is_visibility_shadow() || original_name != name {
            return None;
        }
        // `alias x x` is how a program says that it means to replace `x`.
        if entry.is_alias() && self[old].name() == Some(name) || self[old].is_module_function() {
            return None;
        }
        let owners = self[old].owner_class();
        let shared = owners.iter().any(|owner| {
            self.classes[*owner].methods.iter().any(|(other, entry)| {
                entry.func_id() == Some(old)
                    && entry.original_name() == original_name
                    && !entry.is_visibility_shadow()
                    && (*owner, *other) != (class_id, name)
            })
        });
        (!shared).then_some(old)
    }

    ///
    /// Remove method.
    ///
    /// This fn increments class version.
    ///
    pub(crate) fn remove_method(&mut self, class_id: ClassId, func_name: IdentId) -> Result<()> {
        // Undefining a method leaves an entry, but there is no method in it
        // to remove.
        if self.classes[class_id]
            .methods
            .get(&func_name)
            .is_none_or(|entry| entry.func_id().is_none())
        {
            return Err(MonorubyErr::method_not_defined_in(
                self, func_name, class_id,
            ));
        }
        self.method_table_changed(func_name);
        // Removal invalidates a fast path exactly as replacement does —
        // `Integer.remove_method(:+)` must make `1 + 2` raise NoMethodError,
        // not keep answering 3. `undef_method` reaches `insert_method` via
        // `add_empty_method`, so only this path needed its own check.
        if self.basic_ops.contains(class_id, func_name) {
            self.set_bop_redefine(class_id, func_name);
        }
        self.check_refined_basic_op(class_id, func_name);
        self.remember_original_builtin(class_id, func_name, None);
        self.classes[class_id].methods.remove(&func_name);
        self.check_proc_call(class_id, func_name);
        Ok(())
    }

    ///
    /// Check whether public/protected method *name* is defined for *class_id* or its superclasses.
    ///
    pub(crate) fn method_defined(
        &self,
        class_id: ClassId,
        func_name: IdentId,
        inherit: bool,
    ) -> Option<Visibility> {
        // A function the platform lacks is not "defined" for this
        // question (CRuby's `rb_method_boundp`), though it is listed and
        // can be called.
        let implemented =
            |fid: FuncId, visi: Visibility| (!self[fid].is_not_implemented()).then_some(visi);
        if !inherit {
            let (fid, visi, _) = self.classes.get_method(class_id, func_name)?;
            return implemented(fid, visi);
        }
        // For a Module receiver (not a Class), the lookup must NOT walk
        // into `Object`/`Kernel` even though monoruby's class store
        // wires every Module's superclass chain through `Object` for
        // method-dispatch reasons. CRuby returns false for things like
        // `Module.new.method_defined?(:hash)`, since the lookup is
        // restricted to the module itself plus any modules it includes
        // via iclass entries. `Store::ancestors` already implements
        // that "stop at the first real Class" rule, so reuse it here.
        let module = self.classes[class_id].get_module();
        if module.as_val().ty() == Some(ObjTy::CLASS) {
            let entry = self.check_method_for_class(class_id, func_name)?;
            return match entry.func_id() {
                Some(fid) => implemented(fid, entry.visibility),
                None => Some(entry.visibility),
            };
        }
        for ancestor in self.ancestors(class_id) {
            if let Some((fid, visi, _)) = self.classes.get_method(ancestor.id(), func_name) {
                return implemented(fid, visi);
            }
        }
        // A refinement comes before the class it refines.
        match self[class_id].refined_class() {
            Some(refined) if !self[class_id].has_own_method(func_name) => {
                self.method_defined(refined, func_name, true)
            }
            _ => None,
        }
    }

    ///
    /// Find method *name* for object *obj* as seen from a scope whose
    /// activated refinements are *set* (`RefinementSetId::EMPTY` for
    /// none). The reflective entry points (`Object#method`,
    /// `respond_to?`, …) resolve through their *caller's* set, since
    /// Ruby 4.0 has them honour refinements.
    ///
    /// If not found, return MethodNotFound error.
    ///
    pub(crate) fn find_method_for_object(
        &self,
        obj: Value,
        func_name: IdentId,
        set: RefinementSetId,
    ) -> Result<(FuncId, Visibility, ClassId)> {
        let class = obj.class();
        if let Some(entry) = self.check_method_with_refinements(class, func_name, set)
            && let Some(func_id) = entry.func_id()
        {
            Ok((func_id, entry.visibility, entry.owner))
        } else {
            Err(MonorubyErr::method_not_found(self, func_name, obj))
        }
    }

    ///
    /// Find the instance method *name* of *class* as seen from a scope
    /// whose activated refinements are *set* (`RefinementSetId::EMPTY`
    /// for none).
    ///
    /// If not found, return MethodNotFound error.
    ///
    pub(crate) fn find_method_for_class(
        &self,
        class: ClassId,
        func_name: IdentId,
        set: RefinementSetId,
    ) -> Result<(FuncId, Visibility, ClassId)> {
        if let Some(entry) = self.check_method_with_refinements(class, func_name, set)
            && let Some(func_id) = entry.func_id()
        {
            Ok((func_id, entry.visibility, entry.owner))
        } else {
            Err(MonorubyErr::method_not_found_for_class(
                self, func_name, class,
            ))
        }
    }

    /// The instance method *func_name* of *class* as reflection names it
    /// (`Module#instance_method`, `#public_instance_method`,
    /// `#undef_method`): [`Self::find_method_for_class`] for a
    /// class, and for a module only what the module and the modules mixed
    /// into it define (see [`Self::check_instance_method`]).
    pub(crate) fn find_instance_method(
        &self,
        class: ClassId,
        func_name: IdentId,
        set: RefinementSetId,
    ) -> Result<(FuncId, Visibility, ClassId)> {
        if let Some(entry) = self.check_instance_method(class, func_name, set)
            && let Some(func_id) = entry.func_id()
        {
            Ok((func_id, entry.visibility, entry.owner))
        } else {
            Err(MonorubyErr::method_not_found_for_class(
                self, func_name, class,
            ))
        }
    }

    /*pub fn find_super(&mut self, self_val: Value, func_name: IdentId) -> Option<MethodTableEntry> {
        match self.check_super(self_val, func_name) {
            Some(entry) => Some(entry),
            None => {
                self.err_method_not_found(func_name, self_val);
                None
            }
        }
    }*/

    ///
    /// Check whether a method *name* for object *obj* exists.
    ///
    pub(crate) fn check_method(&self, obj: Value, name: IdentId) -> Option<FuncId> {
        let class_id = obj.class();
        self.check_method_for_class(class_id, name)?.func_id()
    }

    //
    // Check whether a public method *name* for object *obj* exists.
    //
    //pub(crate) fn check_public_method(&self, obj: Value, name: IdentId) -> Option<FuncId> {
    //    let class_id = obj.class();
    //    let entry = self.check_method_for_class(class_id, name)?;
    //    if entry.visibility == Visibility::Public {
    //        entry.func_id()
    //    } else {
    //        None
    //    }
    //}

    ///
    /// Change visibility of methods `names` class *class_id*.
    ///
    /// This fn increments class version.
    ///
    pub(crate) fn change_method_visibility_for_class(
        &mut self,
        class_id: ClassId,
        names: &[IdentId],
        visibility: Visibility,
    ) -> Result<()> {
        for name in names {
            // Resolve the inherited method so the local entry can carry
            // the same `FuncId`. Without this, when changing visibility
            // for an *inherited* method (e.g. `private :public_method_on_object`
            // on a fresh `Module.new`), we'd end up with an entry whose
            // `func_id` is `None`, which `is_private` / `is_public` and
            // friends treat as "no method present" — so the spec's
            // `m.private_instance_methods.include?(:foo)` would be false.
            // A name that is no method is `rb_print_undef`'s NameError
            // about the module (`undefined method 'x' for class 'C'`),
            // not the NoMethodError of a call (#1952).
            let Some(found) = self.method_for_body(class_id, *name) else {
                return Err(MonorubyErr::method_name_error(self, *name, class_id, None));
            };
            // A visibility shadow copies the *inherited* func_id, which goes
            // stale if the inherited method has since been redefined. Resolve
            // the current inherited definition from the superclass (the
            // shadow's own entry would just resolve to itself) so a repeated
            // visibility declaration re-syncs the copy.
            let inherited_from = match self[class_id].refined_class() {
                Some(refined) => Some(self.get_module(refined)),
                None => self.get_module(class_id).superclass(),
            };
            let inherited_fid = inherited_from
                .and_then(|sup| self.search_method(sup, *name))
                .and_then(|e| e.func_id());
            match self.classes[class_id].methods.get_mut(name) {
                Some(entry) => {
                    let changed = entry.visibility != visibility;
                    entry.visibility = visibility;
                    if entry.visibility_shadow
                        && let Some(fid) = inherited_fid
                    {
                        entry.func_id = Some(fid);
                    }
                    self.method_table_changed(*name);
                    // The fast paths answer without asking who may call.
                    if changed {
                        if self.basic_ops.contains(class_id, *name) {
                            self.set_bop_redefine(class_id, *name);
                        }
                        self.check_refined_basic_op(class_id, *name);
                    }
                    self.check_proc_call(class_id, *name);
                }
                None => {
                    // Optimization (matches CRuby `set_method_visibility`):
                    // if the inherited method already has the requested
                    // visibility, don't bother adding a local copy. The
                    // ruby/spec
                    // `"with argument does not clone method from the
                    // ancestor when setting to the same visibility in a
                    // child"` exercises this.
                    if found.visibility() == visibility {
                        continue;
                    }
                    // Preserve the inherited method's original definition
                    // name so `Method#original_name` survives a
                    // `private`/`public` visibility re-declaration.
                    let original_name = found.original_name();
                    // Insert a *visibility-modifier* entry that shares
                    // `func_id` with the inherited method but does NOT
                    // change the func's owner_class — otherwise asking
                    // `Object.public_instance_methods` would surface
                    // `Module.new { public :foo }`'s shadow because the
                    // func itself would now claim Module as owner.
                    self.insert_method(
                        class_id,
                        *name,
                        MethodTableEntry {
                            owner: class_id,
                            func_id: found.func_id(),
                            visibility,
                            original_name,
                            visibility_shadow: true,
                            alias_of: None,
                        },
                    );
                }
            };
        }
        Ok(())
    }

    ///
    /// The builtin *class_id* had for *name* once monoruby's builtins
    /// had defined themselves, whatever the program has done to the
    /// method since: the C API layer runs it where CRuby's C function
    /// does the work without a method call. Only *class_id*'s own table
    /// is consulted. `None` when monoruby defines no such builtin there.
    ///
    pub(crate) fn builtin_method(&self, class_id: ClassId, name: IdentId) -> Option<FuncId> {
        // Most programs displace no builtin: skip hashing the key then.
        if !self.classes.original_builtins.is_empty()
            && let Some(&fid) = self.classes.original_builtins.get(&(class_id, name))
        {
            return Some(fid);
        }
        let fid = self.classes[class_id].methods.get(&name)?.func_id()?;
        self.classes.builtin_funcs.contains(&fid).then_some(fid)
    }

    /// Whether *func_id* is one of monoruby's builtins.
    pub(crate) fn is_builtin_func(&self, func_id: FuncId) -> bool {
        self.classes.builtin_funcs.contains(&func_id)
    }

    pub(crate) fn builtin_func_count(&self) -> usize {
        self.classes.builtin_funcs.len()
    }

    /// The natives and `builtins/*.rb` methods that are a step of another
    /// method, with no counterpart in CRuby (`ClassInfoTable::is_internal_helper`,
    /// and what `Class#new` allocates with).
    pub(crate) fn internal_helpers(&self) -> HashSet<FuncId> {
        self.classes
            .builtin_funcs
            .iter()
            .copied()
            .filter(|func_id| {
                self[*func_id].name().is_some_and(|name| {
                    let name = name.get_name();
                    name.starts_with("__")
                        && (!name.ends_with("__") || name == "__builtin_allocate__")
                })
            })
            .collect()
    }

    ///
    /// [`Self::builtin_method`] along *module*'s ancestors: the first
    /// builtin for *name* on the chain, skipping what the program
    /// defined (a monkey patch, an override in a subclass, a prepended
    /// module).
    ///
    pub(crate) fn builtin_method_from(&self, module: Module, name: IdentId) -> Option<FuncId> {
        let mut module = module;
        loop {
            if let Some(fid) = self.builtin_method(module.id(), name) {
                return Some(fid);
            }
            module = module.superclass()?;
        }
    }

    ///
    /// The builtin the C API layer runs for a CRuby function that does
    /// its work without a method call (`MrApi::call_builtin`): *name* on
    /// *recv*'s ancestors from *owner* on — on its singleton class's when
    /// *recv* is *owner* itself (`Time.at`, `GC.start`). `None` when *recv*
    /// is not an *owner* (a StringIO given to `rb_io_gets`: a builtin may
    /// rely on its receiver's type) or no builtin is found; the caller
    /// then makes the method call. Memoized on the class version.
    ///
    pub(crate) fn builtin_call_target(
        &mut self,
        recv: Value,
        owner: Module,
        name: IdentId,
    ) -> Option<FuncId> {
        let version = Globals::class_version();
        if self.classes.builtin_call_version != version {
            self.classes.builtin_call_cache.clear();
            self.classes.builtin_call_version = version;
        }
        let same = owner.as_val() == recv;
        let key = (recv.class(), owner.id(), same, name);
        if let Some(&fid) = self.classes.builtin_call_cache.get(&key) {
            return fid;
        }
        let fid = (|| {
            let start = if same {
                self.get_module(recv.class())
            } else {
                // `owner` on the receiver's ancestor chain (`is_kind_of`
                // and the start of the search in one walk).
                let mut m = recv.get_class_obj(self);
                while m.id() != owner.id() {
                    m = m.superclass()?;
                }
                m
            };
            self.builtin_method_from(start, name)
        })();
        self.classes.builtin_call_cache.insert(key, fid);
        fid
    }

    ///
    /// Before *class_id*'s entry for *name* is replaced by *new* (`None`:
    /// removed or undefined), keep the builtin it held for
    /// [`Store::builtin_method`] — the first one displaced after boot.
    ///
    fn remember_original_builtin(&mut self, class_id: ClassId, name: IdentId, new: Option<FuncId>) {
        if !self.classes.original_builtins_armed {
            return;
        }
        let Some(old) = self.classes[class_id]
            .methods
            .get(&name)
            .and_then(|entry| entry.func_id())
        else {
            return;
        };
        if Some(old) != new && self.classes.builtin_funcs.contains(&old) {
            self.classes
                .original_builtins
                .entry((class_id, name))
                .or_insert(old);
        }
    }

    ///
    /// *class_id* has got a method of the function *func_id*: see
    /// [`ISeqInfo::entries`].
    ///
    pub(super) fn note_method_entry(&mut self, class_id: ClassId, func_id: FuncId) {
        let is_class = !self[class_id].get_module().is_module();
        let body = self[func_id].proc_method_body().unwrap_or(func_id);
        if let Some(iseq) = self.iseq_mut(body) {
            iseq.entries = match iseq.entries {
                MethodEntries::None if is_class => MethodEntries::OfClass(class_id),
                MethodEntries::OfClass(class) if class == class_id => iseq.entries,
                _ => MethodEntries::Several,
            };
        }
    }

    ///
    /// If the re-defined method is "basic operation", return true.
    ///
    /// This fn increments class version.
    ///
    fn insert_method(&mut self, class_id: ClassId, name: IdentId, entry: MethodTableEntry) {
        self.method_table_changed(name);
        self.remember_original_builtin(class_id, name, entry.func_id());
        if entry.original_name != name
            && entry
                .func_id
                .is_some_and(|fid| self[fid].name() == Some(name))
        {
            self.definition_name_aliased = true;
        }
        // An entry in a refinement module puts `name` on the list the
        // resolution fast paths consult, so the cost of refinements stays
        // proportional to how many names are refined
        // (`doc/refinements.md` §6.2).
        if self[class_id].refined_class().is_some() {
            self.refinements_mut().add_refined_name(name);
        }
        let func_id = entry.func_id();
        self.classes[class_id].methods.insert(name, entry);
        if let Some(func_id) = func_id {
            self.note_method_entry(class_id, func_id);
        }
        // Membership is on the `(class, method)` pair, not on whatever
        // entry was displaced: `Integer#!` / `#+@` / `#~`, `NilClass#==`
        // and friends have no entry of their own to displace (they are
        // inherited), yet defining one shadows a fast path all the same.
        if self.basic_ops.contains(class_id, name) {
            self.set_bop_redefine(class_id, name);
        }
        self.check_refined_basic_op(class_id, name);
        self.check_mixed_in_basic_op(class_id, name);
        self.check_proc_call(class_id, name);
    }

    ///
    /// Notice that `Proc#call` is no longer the builtin, after the method
    /// tables or an ancestry changed: *name* was defined in or removed
    /// from *class_id* (pass `None` for a mixin, which can put any name in
    /// front of `Proc`'s), or its visibility changed there. A refinement
    /// of `Proc#call` counts wherever it is active, as a redefined basic
    /// operation does in CRuby (`BOP_CALL`). Nothing is noticed before the
    /// builtins have finished defining themselves
    /// (`Store::record_proc_call`).
    ///
    /// The mark is never taken back: see `Store::proc_call_redefined`.
    ///
    pub(crate) fn check_proc_call(&mut self, class_id: impl Into<Option<ClassId>>, name: IdentId) {
        let Some((call, builtin)) = self.proc_call else {
            return;
        };
        if self.proc_call_redefined || name != call {
            return;
        }
        if class_id
            .into()
            .is_some_and(|id| self.classes[id].refined_class() == Some(PROC_CLASS))
            || !self
                .search_method(self[PROC_CLASS].get_module(), name)
                .is_some_and(|e| e.func_id() == Some(builtin) && e.visibility == Visibility::Public)
        {
            self.proc_call_redefined = true;
        }
    }

    ///
    /// Remember the builtin `Proc#call`: from here on a `call` that
    /// replaces it is the program's (`Self::check_proc_call`).
    ///
    pub(crate) fn record_proc_call(&mut self) {
        let call = IdentId::get_id("call");
        self.proc_call = self
            .resolve_basic_op(PROC_CLASS, call)
            .map(|fid| (call, fid));
    }

    ///
    /// A method landing in a *module* replaces the basic operation of
    /// every class that has mixed the module in: `module M; def +(o);
    /// end; end` with `Integer.prepend M` displaces `Integer#+` as
    /// surely as reopening `Integer` would, but the pair the table
    /// records names the class, not the module, so nothing marked it
    /// and both tiers kept firing the builtin.
    ///
    /// The deciding question is not "does the module define this name?"
    /// but "does the class still resolve it to the builtin?" — those
    /// differ constantly. `Comparable` defines `<`, `<=`, `>`, `>=` and
    /// `==`, and `Integer` has included it since bootstrap, so a bare
    /// `class Foo; include Comparable; end` anywhere in the program
    /// satisfies the ancestry test for `(Integer, :<)` while changing
    /// nothing at all: `Integer`'s own `<` still wins the lookup.
    /// Asking the resolution is what keeps an unrelated `include` from
    /// evicting every integer fast path in the program.
    ///
    /// Only a name that appears somewhere in `BASIC_OP_DEFS` gets past
    /// the first test, so the walk runs for `+`, `<<`, `==`, … and over
    /// the handful of classes the table pairs that name with.
    ///
    fn check_mixed_in_basic_op(&mut self, module_id: ClassId, name: IdentId) {
        if !self.basic_ops.is_basic_op_name(name) {
            return;
        }
        for class_id in self.basic_ops.classes_for_name(name) {
            // The `class_id == module_id` case is the ordinary
            // redefinition `insert_method` already handled.
            if class_id != module_id
                && self.class_in_ancestors(class_id, module_id)
                && !self.basic_op_resolves_as_armed(class_id, name)
            {
                self.set_bop_redefine(class_id, name);
            }
        }
    }

    ///
    /// Whether `class_id#name` still resolves to the method the table
    /// was armed with — the snapshot [`Store::arm_basic_ops`] takes
    /// once the builtins have finished defining themselves.
    ///
    /// A pair with no snapshot is reported as changed, so an unknown
    /// pair costs a fast path rather than correctness.
    ///
    fn basic_op_resolves_as_armed(&self, class_id: ClassId, name: IdentId) -> bool {
        let Some(armed) = self.basic_ops.armed_func(class_id, name) else {
            return false;
        };
        armed == self.resolve_basic_op(class_id, name)
    }

    /// What `class_id#name` resolves to right now, in the form the
    /// snapshot records. `None` for a name no ancestor defines — a real
    /// state for the pairs inherited from `Object` / `BasicObject`
    /// (`Integer#!`, `NilClass#==`, …).
    pub(super) fn resolve_basic_op(&self, class_id: ClassId, name: IdentId) -> Option<FuncId> {
        self.search_method(self[class_id].get_module(), name)
            .and_then(|entry| entry.func_id())
    }

    ///
    /// The other half of [`Self::check_mixed_in_basic_op`]: mixing a
    /// module in can replace a basic operation with *no definition
    /// running at all*, when the module already carried the method
    /// (`module M; def +(o); end; end` and only then `Integer.prepend
    /// M`). Called after the chain has been spliced, so the ancestry
    /// test sees the new position.
    ///
    /// Walks the mixed-in module's own chain — a module may itself have
    /// prepends and includes, and any of them can be what defines the
    /// operator.
    ///
    pub(crate) fn check_mixin_basic_ops(&mut self, module: Module) {
        // The module, or one it carries, may define `call` and now stand
        // in front of `Proc`'s.
        if let Some((call, _)) = self.proc_call {
            self.check_proc_call(None, call);
        }
        let mut names = vec![];
        let mut cur = Some(module);
        while let Some(m) = cur {
            for name in self[m.id()].methods.keys() {
                if self.basic_ops.is_basic_op_name(*name) {
                    names.push(*name);
                }
            }
            cur = m.superclass();
        }
        for name in names {
            self.check_mixed_in_basic_op(module.id(), name);
        }
    }

    ///
    /// A refinement of a basic operation invalidates the fast paths for it
    /// just as a redefinition does.
    ///
    /// The method lands in the *refinement module*, so the pair to ask
    /// about is `(the class it refines, name)` — `refine Integer { def + }`
    /// inserts `+` into an anonymous module, not into `Integer`. Both tiers
    /// then stop answering `Integer#+` without a lookup and dispatch
    /// instead, and dispatch is already refinement-aware
    /// (`Executor::find_method`, `JitContext::jit_check_method`), so the
    /// refined scope gets the refined method and every other scope gets the
    /// builtin.
    ///
    /// Reaching this from `insert_method` / `remove_method` — rather than
    /// from `refine` itself — is what covers `def`, `define_method`,
    /// `alias` and `Refinement#import_methods` in one place. See #1066.
    ///
    fn check_refined_basic_op(&mut self, class_id: ClassId, name: IdentId) {
        if let Some(refined) = self.classes[class_id].refined_class()
            && self.basic_ops.contains(refined, name)
        {
            self.basic_ops.mark_refined(refined, name);
            self.invalidate_bop_fast_paths(refined, name);
        }
    }

    fn set_bop_redefine(&mut self, class_id: ClassId, name: IdentId) {
        // Every class with a `===` pair is one a `case` dispatches on.
        if name == IdentId::_TEQ {
            self.basic_ops.disable_case_dispatch();
        }
        self.mark_bop_redefined(class_id, name);
    }

    /// [`Self::set_bop_redefine`] without its own consequences for a
    /// `case`: what a redefined `==` takes down along with it.
    fn mark_bop_redefined(&mut self, class_id: ClassId, name: IdentId) {
        self.basic_ops.mark_redefined(class_id, name);
        self.invalidate_bop_fast_paths(class_id, name);
        // No class has a `!=` of its own: it is `BasicObject#!=`, which
        // answers by calling `==`. So the `!=` fast path of a class stands
        // on that class's `==` and goes with it. (Not so for a
        // *refinement* of `==`, which `BasicObject#!=` never sees — it
        // calls `==` as C does. See `Executor::eq_values_funcall`.)
        if name == IdentId::_EQ && self.basic_ops.contains(class_id, IdentId::_NEQ) {
            self.mark_bop_redefined(class_id, IdentId::_NEQ);
        }
        // `nil`, `true` and `false` answer `===` with `rb_equal`
        // (`case_equal`): identity, then the receiver's `==`. Their
        // `===` fast path stands on that `==` in the same way.
        if name == IdentId::_EQ
            && matches!(class_id, NIL_CLASS | TRUE_CLASS | FALSE_CLASS)
            && self.basic_ops.contains(class_id, IdentId::_TEQ)
        {
            self.mark_bop_redefined(class_id, IdentId::_TEQ);
        }
    }

    ///
    /// Retire every fast path that assumed `class_id#name`, whatever replaced
    /// it. Split out from [`Self::set_bop_redefine`] so a refinement can share
    /// it: the *reaction* is the same, only the recorded reason differs (a
    /// refinement binds lexically, so the JIT can ask a finer question later —
    /// see `Store::basic_op_refined_in_scope`).
    ///
    fn invalidate_bop_fast_paths(&mut self, class_id: ClassId, name: IdentId) {
        // The VM's assembly fast paths are fixnum-only, so only an Integer
        // redefinition can invalidate one; for every other class the
        // assembly stays correct as written and the Rust helper it falls
        // through to dispatches honestly (it consults `redefined_pair`).
        // And within Integer, only the operator actually redefined loses
        // its path — that is what the per-operator guard word buys.
        let bop = if class_id == INTEGER_CLASS {
            VmBop::from_ident(name)
        } else {
            None
        };
        CODEGEN.with(|codegen| {
            let mut codegen = codegen.borrow_mut();
            codegen.set_bop_redefine(bop);
            // Only the compiled bodies that inlined *this* `(class, operator)`
            // with no runtime guard have gone stale. Everything the JIT reached
            // through a real method call is already covered by the
            // class-version guard, which every definition bumps.
            // `evict_jit_code` also zeroes each evicted iseq's `LoopStart`
            // operands, so its compiled OSR loop bodies stop being entered
            // too — the loop half of the invalidation is per iseq like the
            // method half, and an unrelated redefinition no longer costs the
            // process its loop JIT.
            let stale = self.evict_jit_code_for_bop(class_id, name);
            self.revert_evicted_entries(&mut codegen, &stale);
        });
    }

    ///
    /// `define_method` is making a method of the block *body*
    /// (`FuncInfo::is_proc_method_body`).
    ///
    /// From here on a `super` in it depends on the frame, and the JIT
    /// leaves it to the interpreter. A Proc that was called enough before
    /// may already be compiled, with the `super` of the method it is
    /// written in resolved for good: that code goes. Only units compiled
    /// from the block, or from one written in it, can be entered by the
    /// new method; one that inlined the block runs it as a block.
    ///
    pub(crate) fn set_proc_method_body(&mut self, body: FuncId) {
        if self[body].is_proc_method_body() {
            return;
        }
        self[body].set_proc_method_body();
        let Some(body) = self[body].is_iseq() else {
            return;
        };
        if !self[body].has_super {
            return;
        }
        let stale: HashSet<ISeqId> = self
            .iseqs_where(|info| info.has_super && info.has_jit_code())
            .into_iter()
            .filter(|iseq| self.lexical_chain(*iseq).any(|id| id == body))
            .collect();
        for iseq in &stale {
            self[*iseq].evict_jit_code();
            self.jit_forget_iseq(*iseq);
        }
        if !stale.is_empty() {
            CODEGEN.with(|codegen| {
                self.revert_evicted_entries(&mut codegen.borrow_mut(), &stale);
            });
        }
    }

    ///
    /// Whether the code of *iseq* may run in a method `define_method` made
    /// of it or of a block around it (`FuncInfo::is_proc_method_body`), and
    /// may as well run in the method it is written in: which one, only the
    /// frame says.
    ///
    pub(crate) fn in_proc_method_body(&self, iseq: ISeqId) -> bool {
        self.lexical_chain(iseq)
            .any(|id| self[self[id].func_id()].is_proc_method_body())
    }

    /// *iseq* and the bodies it is written in, up to the method's.
    fn lexical_chain(&self, iseq: ISeqId) -> impl Iterator<Item = ISeqId> + '_ {
        std::iter::successors(Some(iseq), |iseq| self[*iseq].outer)
    }

    ///
    /// After the compiled code of the iseqs in *stale* was thrown away
    /// (`ISeqInfo::evict_jit_code`): put their entries back so that a call
    /// interprets and warms up again.
    ///
    pub(crate) fn revert_evicted_entries(
        &mut self,
        codegen: &mut Codegen,
        stale: &HashSet<ISeqId>,
    ) {
        if stale.is_empty() {
            return;
        }
        // Put each evicted method's warm-up stub back in front of it, so
        // the next call interprets, re-warms and compiles it again — now
        // without the redefined operator inlined. x86 rewrites the entry
        // jump (left pointing at the dropped class-guard chain); aarch64's
        // dispatch slots were zeroed by `evict_jit_code`, so only the
        // counter needs resetting there. A wrapper without a stub falls
        // back to `vm_entry` on x86 (it interprets for good).
        #[cfg(target_arch = "x86_64")]
        let vm_entry = codegen.vm_entry();
        for func in self.functions.functions() {
            if let Some(iseq) = func.is_iseq() {
                // Skip trivial methods (a hinted body) — their
                // wrappers don't execute bytecode and contain no BOP
                // usage, so patching their entries would break them.
                // The wrapper reads the hint only for a method: a
                // block's wrapper runs its bytecode whatever the
                // hint says, so a hinted block still needs the
                // revert.
                if (func.is_not_block() && self[iseq].hint != ISeqHint::Normal)
                    || !stale.contains(&iseq)
                {
                    continue;
                }
                let entry = codegen.jit.get_label_address(&func.entry_label());
                let _rearmed = codegen.rearm_jit_stub(entry);
                #[cfg(target_arch = "x86_64")]
                if !_rearmed {
                    codegen.jit.apply_jmp_patch_address(entry, &vm_entry);
                }
            }
        }
        // A caller that did not inline the operator is not evicted, and
        // its direct `call`s into the evicted bodies (x86's
        // `patch_point`s) would keep reaching them: send them to the
        // entry, past which the stub just rearmed waits.
        #[cfg(target_arch = "x86_64")]
        for &iseq in stale {
            codegen.retire_patch_points(self, iseq);
        }
    }

    fn check_method_for_name(
        &self,
        lfp: Option<Lfp>,
        recv_class: ClassId,
        name: Option<IdentId>,
        super_of: Option<FuncId>,
        refinements: RefinementSetId,
        caller: Option<ClassId>,
    ) -> (Option<FuncId>, Option<Visibility>) {
        let func_id = if let Some(method_name) = name {
            // Re-ask with the *same* refinement set the compiler used;
            // asking the unrefined question would confirm an answer the
            // compiled code is no longer allowed to give
            // (`doc/refinements.md` §3.4).
            let entry = self.check_method_with_refinements(recv_class, method_name, refinements);
            let func_id = entry
                .as_ref()
                .and_then(|entry| entry.func_id())
                .map(|fid| self.site_target(method_name, refinements, fid));
            // As the frame the site is in sees it, when the record names
            // that frame's class (`InlineCacheEntry::caller`).
            let visibility = entry.map(|entry| match caller {
                Some(caller) => self.visibility_from(&entry, caller),
                None => entry.visibility(),
            });
            return (func_id, visibility);
        } else if let Some(func_id) = super_of {
            // The question the compiler asked (`jit_check_super`): the JIT
            // compiles a `super` only where its answer does not depend on
            // the frame, so it can be asked again without one.
            self[func_id]
                .name()
                .and_then(|name| self.check_super(recv_class, func_id, name, refinements))
        } else {
            // A `super` site re-resolves relative to the *executing frame of
            // the owning unit*. Without that frame (a salvage triggered from
            // an inlined specialized child, whose own lfp is not the
            // owner's) there is no sound answer — return None so the
            // comparison fails and the salvage falls back to a recompile.
            lfp.and_then(|lfp| {
                let func_id = lfp.method_func_id();
                let name = self[func_id].name().unwrap();
                self.check_super(recv_class, func_id, name, refinements)
            })
        };
        (func_id, None)
    }

    pub(crate) fn update_inline_cache(&mut self, lfp: Lfp) -> bool {
        let func_id = lfp.func_id();
        let self_class = lfp.self_val().class();
        let iseq_id = self[func_id].as_iseq();
        if let Some(version_label) = self.salvage_method_unit(iseq_id, self_class, Some(lfp)) {
            // Read the version *before* taking the mutable borrow below —
            // `Globals::class_version` borrows the same thread-local.
            let version = Globals::jit_class_version();
            CODEGEN.with(|codegen| {
                codegen
                    .borrow_mut()
                    .set_class_version(version, &version_label);
            });
            true
        } else {
            false
        }
    }

    /// Try to *salvage* the whole-method compilation unit keyed by
    /// `(iseq_id, self_class)` after its class-version guard failed:
    /// re-resolve every inline-cached callee of the unit (the map covers the
    /// root body *and* all its inlined specialized children — they were
    /// collected into one `inline_method_cache` per compilation), and when
    /// every resolution is unchanged, return the unit's shared class-version
    /// label for the caller to patch with the current global version instead
    /// of recompiling. Returns `None` when the unit must be recompiled.
    ///
    /// The *caller* writes the version word (`Codegen::set_class_version`)
    /// because callers differ in how they may touch `CODEGEN`: a call from
    /// inside a `Codegen` method already holds the thread-local's mutable
    /// borrow, so borrowing it again here would panic.
    ///
    /// `lfp` is the executing frame of the owning unit when available; it is
    /// only consulted for `super` re-resolution (see
    /// [`Self::check_method_for_name`]). A salvage triggered from an inlined
    /// specialized child passes `None`, so units containing a cached `super`
    /// site conservatively fall back to a recompile there.
    pub(crate) fn salvage_method_unit(
        &mut self,
        iseq_id: ISeqId,
        self_class: ClassId,
        lfp: Option<Lfp>,
    ) -> Option<DestLabel> {
        let iseq = &self[iseq_id];
        let Some(cache_map) = iseq.get_cache_map(self_class) else {
            // JIT entry was invalidated (e.g. by BOP redefinition). Fall back to recompile.
            #[cfg(feature = "jit-log")]
            {
                let n = crate::codegen::jit_stats::SALVAGE_FAIL_NO_ENTRY
                    .fetch_add(1, std::sync::atomic::Ordering::Relaxed);
                if n % 8192 == 0 {
                    eprintln!(
                        "[JIT] salvage-noentry sample: {} self_class={:?} invalidated={}",
                        self.func_description(self[iseq_id].func_id()),
                        self_class,
                        iseq.jit_invalidated(),
                    );
                }
            }
            return None;
        };
        for entry in cache_map {
            let (func_id, visibility) = self.check_method_for_name(
                lfp,
                entry.recv_class.id(),
                entry.name,
                entry.super_of,
                entry.refinements,
                entry.caller,
            );
            // A re-scoped method is the same method: `private :name`
            // after the compile leaves `func_id` what it was, and the
            // call the unit holds is no longer one the program may make.
            if func_id != entry.func_id || entry.visibility.is_some_and(|v| visibility != Some(v)) {
                #[cfg(feature = "jit-log")]
                crate::codegen::jit_stats::bump(
                    &crate::codegen::jit_stats::SALVAGE_FAIL_RESOLUTION_CHANGED,
                );
                return None;
            }
        }
        if let Some(deps) = self[iseq_id].get_singleton_deps(self_class)
            && !self.singleton_deps_hold(deps)
        {
            return None;
        }
        let version_label = self[iseq_id].get_jit_class_version(self_class);
        #[cfg(feature = "jit-log")]
        if version_label.is_none() {
            // JIT entry was invalidated between cache_map check and here.
            crate::codegen::jit_stats::bump(&crate::codegen::jit_stats::SALVAGE_FAIL_NO_ENTRY);
        }
        let version_label = version_label?;
        if !ivar_tys_hold(&version_label) || !ancestry_holds(self, &version_label) {
            return None;
        }
        Some(version_label)
    }

    /// Two-tier const-version salvage of a compilation unit (whole-method
    /// when `loop_index` is `None`, the loop unit at that `LoopStart`
    /// otherwise). Returns the unit's const-version snapshot word for the
    /// caller to patch to the current global version, a deferral, or a
    /// recompile request — see [`ConstSalvage`].
    ///
    /// Tier 1 — per-name epochs: if none of the names the unit folded were
    /// touched since compilation (and the wildcard didn't move), no fold can
    /// have changed; the whole unit validates without a single lookup.
    ///
    /// Tier 2 — value re-check: a site whose name *was* touched is compared
    /// against its VM inline cache. If a cache refreshed at the current
    /// version equals the fold, the assignment wrote the same value and the
    /// code is still exact. A still-stale cache defers (bounded) so the
    /// deopted execution can refresh it; a diverging cache recompiles.
    ///
    /// On success the record's epoch snapshots are refreshed in place so the
    /// next failure diffs against *this* validation point.
    pub(crate) fn salvage_const_unit(
        &mut self,
        iseq_id: ISeqId,
        self_class: ClassId,
        loop_index: Option<crate::bytecodegen::BcIndex>,
    ) -> ConstSalvage {
        let current_version = Globals::const_version();
        let current_wildcard = crate::globals::const_epoch::wildcard();
        let map_slot = match loop_index {
            None => self[iseq_id].get_const_map_mut(self_class),
            Some(index) => self[iseq_id].get_loop_const_map_mut(self_class, index),
        };
        let Some(map_slot) = map_slot else {
            #[cfg(feature = "jit-log")]
            crate::codegen::jit_stats::bump(&crate::codegen::jit_stats::SALVAGE_FAIL_NO_ENTRY);
            return ConstSalvage::Recompile;
        };
        // Take the record out: validation reads other parts of the store
        // (the sites' VM caches), which a live borrow of the map would block.
        let mut map = std::mem::take(map_slot);
        let mut outcome = self.salvage_const_map(&mut map, current_version, current_wildcard);
        match outcome {
            ConstSalvage::Healed(_) => map.stale_defers = 0,
            // Let the deopt run the site in the VM (refreshing its cache)
            // and retry on the next miss — but bounded: a fold whose site
            // the deopted execution never reaches would defer forever.
            ConstSalvage::Defer => {
                if map.stale_defers >= 3 {
                    outcome = ConstSalvage::Recompile;
                } else {
                    map.stale_defers += 1;
                }
            }
            ConstSalvage::Recompile => {}
        }
        // Put the (possibly refreshed) record back even on failure — the
        // recompile that follows replaces it wholesale anyway.
        if let Some(map_slot) = match loop_index {
            None => self[iseq_id].get_const_map_mut(self_class),
            Some(index) => self[iseq_id].get_loop_const_map_mut(self_class, index),
        } {
            *map_slot = map;
        }
        outcome
    }

    fn salvage_const_map(
        &self,
        map: &mut ConstSalvageMap,
        current_version: u64,
        current_wildcard: u64,
    ) -> ConstSalvage {
        use crate::globals::const_epoch;
        let Some(word) = map.version_word.clone() else {
            // The unit folded no constants — no const guard exists, so a
            // const-version failure cannot have come from it (stale record).
            return ConstSalvage::Recompile;
        };
        let wildcard_moved = map.wildcard != current_wildcard;
        let moved: Vec<IdentId> = map
            .name_epochs
            .iter()
            .filter(|(n, e)| const_epoch::name_epoch(*n) != *e)
            .map(|(n, _)| *n)
            .collect();
        for site in &mut map.sites {
            let suspect = wildcard_moved || site.names.iter().any(|n| moved.contains(n));
            if !suspect {
                continue;
            }
            // Tier 2: only a VM cache already refreshed at the current
            // version can prove the fold still exact.
            let stale = match self.const_cache(site.id) {
                None => true,
                Some(cur) if cur.version as u64 != current_version => true,
                Some(_) => false,
            };
            if stale {
                #[cfg(feature = "jit-log")]
                crate::codegen::jit_stats::bump(
                    &crate::codegen::jit_stats::CONST_SALVAGE_FAIL_STALE,
                );
                return ConstSalvage::Defer;
            }
            let cur = self.const_cache(site.id).unwrap();
            if cur.value != site.cache.value
                || cur.base_class != site.cache.base_class
                || cur.self_class != site.cache.self_class
            {
                #[cfg(feature = "jit-log")]
                crate::codegen::jit_stats::bump(
                    &crate::codegen::jit_stats::CONST_SALVAGE_FAIL_CHANGED,
                );
                return ConstSalvage::Recompile;
            }
            #[cfg(feature = "jit-log")]
            crate::codegen::jit_stats::bump(&crate::codegen::jit_stats::CONST_SALVAGE_VALUECMP);
            site.cache = cur.clone();
        }
        for (n, e) in &mut map.name_epochs {
            *e = const_epoch::name_epoch(*n);
        }
        map.wildcard = current_wildcard;
        ConstSalvage::Healed(word)
    }

    /// The loop (OSR) twin of [`Self::salvage_method_unit`], keyed by the
    /// loop's `(self_class, LoopStart index)` — see
    /// [`crate::globals::ISeqJitState::loop_info`]. As there, the caller
    /// patches the returned label.
    pub(crate) fn salvage_loop_unit(
        &mut self,
        iseq_id: ISeqId,
        self_class: ClassId,
        index: crate::bytecodegen::BcIndex,
        lfp: Option<Lfp>,
    ) -> Option<DestLabel> {
        let Some(info) = self[iseq_id].get_loop_jit_info(self_class, index) else {
            #[cfg(feature = "jit-log")]
            crate::codegen::jit_stats::bump(&crate::codegen::jit_stats::SALVAGE_FAIL_NO_ENTRY);
            return None;
        };
        let version_label = info.class_version_label.clone();
        let cache_map = &self[iseq_id]
            .get_loop_jit_info(self_class, index)
            .unwrap()
            .inline_cache_map;
        for entry in cache_map {
            let (func_id, visibility) = self.check_method_for_name(
                lfp,
                entry.recv_class.id(),
                entry.name,
                entry.super_of,
                entry.refinements,
                entry.caller,
            );
            // A re-scoped method is the same method: `private :name`
            // after the compile leaves `func_id` what it was, and the
            // call the unit holds is no longer one the program may make.
            if func_id != entry.func_id || entry.visibility.is_some_and(|v| visibility != Some(v)) {
                #[cfg(feature = "jit-log")]
                crate::codegen::jit_stats::bump(
                    &crate::codegen::jit_stats::SALVAGE_FAIL_RESOLUTION_CHANGED,
                );
                return None;
            }
        }
        let deps = &self[iseq_id]
            .get_loop_jit_info(self_class, index)
            .unwrap()
            .singleton_deps;
        if !self.singleton_deps_hold(deps) {
            return None;
        }
        if !ivar_tys_hold(&version_label) || !ancestry_holds(self, &version_label) {
            return None;
        }
        Some(version_label)
    }

    ///
    /// How *class_id*'s own method table dispatches *name* to the method
    /// body *fid* — directly, or through a proc-method wrapper (a
    /// `define_method`-installed entry whose wrapper jumps straight into
    /// the block body, so the running frame carries the block's FuncId):
    /// `None` if it does not, `Some(None)` if the entry is a definition,
    /// `Some(Some(from))` if it is an alias of the definition in *from*,
    /// another class further up.
    ///
    /// This is what tells the ancestor-chain positions that "own" an
    /// executing frame for `super` purposes (`walk_super_positions`):
    /// - Matching on the *name*'s own entry (rather than any registration of
    ///   the fid) mirrors CRuby's alias semantics: an `alias_method`-created
    ///   entry re-registers the fid in the aliasing class, but `super` from
    ///   the aliased method still resolves from the *original* definition's
    ///   position (the alias entry maps the alias name, not the original name
    ///   searched here).
    /// - A *visibility-shadow* entry (`public :inherited_method` in a
    ///   subclass shares the inherited fid in the subclass's table purely to
    ///   re-declare visibility) is not a position — or `super` in the
    ///   inherited method would re-enter itself.
    /// - An alias of an *inherited* method under the name searched
    ///   (`alias_method :m, :m` in a subclass, which gives the subclass its
    ///   own entry for `m`) is not a position either, but names one: the
    ///   class the alias was made from.
    ///
    #[inline(always)]
    fn body_entry(
        &self,
        class_id: ClassId,
        name: IdentId,
        fid: FuncId,
    ) -> Option<Option<ClassId>> {
        let entry = self[class_id].methods.get(&name)?;
        if entry.is_visibility_shadow() {
            return None;
        }
        let entry_fid = entry.func_id()?;
        if entry_fid != fid
            && !matches!(&self[entry_fid].kind, FuncKind::Proc(p) if p.func_id() == fid)
        {
            return None;
        }
        Some(entry.alias_of().filter(|from| *from != class_id))
    }

    ///
    /// Call *f* with each position of the method body *fid* under *name*
    /// in *self_class*'s ancestor chain, from the bottom, until it answers
    /// `Some`.
    ///
    /// A position is a module whose own table defines *name* as the body
    /// (`body_entry`), or one that an alias further down was made from:
    /// the body run through `alias_method :m, :m` of a subclass belongs to
    /// the class it was defined in, whether or not that class still maps
    /// *name* to it (it may have redefined the method since).
    ///
    /// A method of a refinement is ahead of each position of the class it
    /// refines, whichever refinements are active where it was called: only
    /// such a call runs it.
    ///
    /// This runs for every `super` the inline cache cannot answer, so the
    /// classes aliases were made from are kept without allocating: the
    /// first in a local, the rest (aliases of one body from two classes,
    /// both below it in one chain) in a Vec that stays empty otherwise.
    ///
    #[inline(always)]
    fn walk_super_positions<T>(
        &self,
        self_class: ClassId,
        name: IdentId,
        fid: FuncId,
        mut f: impl FnMut(SuperPosition) -> Option<T>,
    ) -> Option<T> {
        let mut aliased_from: Option<ClassId> = None;
        let mut more_aliased_from: Vec<ClassId> = Vec::new();
        let in_refinements = self.is_in_refinement(fid);
        let mut module = Some(self.get_module(method_class(self_class)));
        while let Some(m) = module {
            if in_refinements {
                for refinement in self.refinements_with(m, fid) {
                    match self.body_entry(refinement, name, fid) {
                        Some(None) => {
                            let position = SuperPosition {
                                module: m,
                                refinement: Some(refinement),
                            };
                            if let Some(res) = f(position) {
                                return Some(res);
                            }
                        }
                        Some(Some(from)) if aliased_from.is_none() => aliased_from = Some(from),
                        Some(Some(from)) => more_aliased_from.push(from),
                        None => {}
                    }
                }
            }
            if !m.has_origin() {
                let id = m.id();
                let here = match self.body_entry(id, name, fid) {
                    Some(None) => true,
                    entry => {
                        let named = aliased_from
                            .is_some_and(|from| from == id || more_aliased_from.contains(&id));
                        if let Some(Some(from)) = entry {
                            if aliased_from.is_none() {
                                aliased_from = Some(from);
                            } else if aliased_from != Some(from)
                                && !more_aliased_from.contains(&from)
                            {
                                more_aliased_from.push(from);
                            }
                        }
                        named
                    }
                };
                if here && let Some(res) = f(SuperPosition::own(m)) {
                    return Some(res);
                }
            }
            module = m.superclass();
        }
        None
    }

    /// Whether a refinement defines a method with the body *fid*.
    fn is_in_refinement(&self, fid: FuncId) -> bool {
        self.refinements().is_active()
            && self[fid]
                .owner_class()
                .iter()
                .any(|owner| self[*owner].refined_class().is_some())
    }

    /// The refinements that define a method with the body *fid* and are, when
    /// active, ahead of the position *module* of an ancestor chain.
    fn refinements_with(&self, module: Module, fid: FuncId) -> impl Iterator<Item = ClassId> + '_ {
        self[fid]
            .owner_class()
            .iter()
            .copied()
            .filter(move |owner| {
                self[*owner].refined_class() == Some(module.id())
                    && self.classes.takes_refinements(module)
            })
    }

    /// Where a method call on a receiver of *class_id* starts its search.
    pub(crate) fn method_search_start(&self, class_id: ClassId) -> Module {
        self.get_module(method_class(class_id))
    }

    /// What `super` calls from a method at *position* with the original name
    /// *name*, in code written where *refinements* are active.
    #[inline]
    pub(crate) fn super_method_from(
        &self,
        position: SuperPosition,
        name: IdentId,
        refinements: RefinementSetId,
    ) -> Option<FuncId> {
        let (module, after) = position.search_start()?;
        let refinements = self.refinements().entries(refinements);
        self.search_method_from(module, after, name, refinements, false)?
            .func_id()
    }

    ///
    /// The entry that *name* finds from *start* (`SuperPosition::search_start`)
    /// up the chain where *refinements* are active, given that it runs the
    /// method body *body* (`None` if it does not): its original name, and
    /// where in the chain it is for `super`.
    ///
    /// As in `walk_super_positions`, an entry that only re-declares
    /// visibility is looked through, and an alias belongs to the class it
    /// was made from.
    ///
    pub(crate) fn find_method_position(
        &self,
        start: (Module, Option<ClassId>),
        name: IdentId,
        body: FuncId,
        refinements: &[(ClassId, ClassId)],
    ) -> Option<(IdentId, SuperPosition)> {
        let (module, mut after) = start;
        let mut module = Some(module);
        while let Some(m) = module {
            if !refinements.is_empty()
                && let Some(refinement) = self
                    .classes
                    .refinements_at(m, after.take(), refinements)
                    .find(|refinement| self.defines(*refinement, name))
            {
                let position = match self.body_entry(refinement, name, body)? {
                    None => SuperPosition {
                        module: m,
                        refinement: Some(refinement),
                    },
                    // The class refined is itself above the refinement.
                    Some(from) => SuperPosition::own(Self::ancestor(m, from)?),
                };
                let entry = self[refinement].methods.get(&name)?;
                return Some((entry.original_name(), position));
            }
            if !m.has_origin()
                && let Some(entry) = self[m.id()].methods.get(&name)
                && !entry.is_visibility_shadow()
            {
                let position = match self.body_entry(m.id(), name, body)? {
                    None => m,
                    Some(from) => Self::ancestor(m.superclass()?, from)?,
                };
                return Some((entry.original_name(), SuperPosition::own(position)));
            }
            module = m.superclass();
        }
        None
    }

    /// Whether the method table of *class_id* has a definition of *name*,
    /// not only a visibility for it.
    pub(crate) fn defines(&self, class_id: ClassId, name: IdentId) -> bool {
        self[class_id]
            .methods
            .get(&name)
            .is_some_and(|entry| entry.func_id().is_some() && !entry.is_visibility_shadow())
    }

    /// The position of the methods of *class_id* in the ancestor chain from
    /// *module* on.
    fn ancestor(mut module: Module, class_id: ClassId) -> Option<Module> {
        while module.has_origin() || module.id() != class_id {
            module = module.superclass()?;
        }
        Some(module)
    }

    ///
    /// Whether the methods of *owner*, a class, a module or a refinement, are
    /// at (or, a refinement's, just ahead of) the position *module* of an
    /// ancestor chain.
    ///
    fn is_place_of(&self, module: Module, owner: ClassId) -> bool {
        match self[owner].refined_class() {
            Some(refined) => module.id() == refined && self.classes.takes_refinements(module),
            None => module.id() == owner && !module.has_origin(),
        }
    }

    ///
    /// [`Self::find_method_position`] for a method found at *place* of the
    /// ancestor chain of *self_class* under *name* (a Method object).
    ///
    pub(crate) fn method_position_at(
        &self,
        self_class: ClassId,
        place: MethodPlace,
        name: IdentId,
        body: FuncId,
    ) -> Option<(IdentId, SuperPosition)> {
        let refinement = self[place.owner]
            .refined_class()
            .map(|refined| (refined, place.owner));
        let mut nth = place.nth;
        let mut module = self.method_search_start(self_class);
        loop {
            if self.is_place_of(module, place.owner) {
                if nth == 0 {
                    return self.find_method_position(
                        (module, None),
                        name,
                        body,
                        refinement.as_slice(),
                    );
                }
                nth -= 1;
            }
            module = module.superclass()?;
        }
    }

    ///
    /// The first place in the ancestor chain of *self_class* where the
    /// function *func_id* is defined, under any of its names, as
    /// [`Self::find_method_position`]. `None` if it is nowhere (any more).
    ///
    pub(crate) fn first_method_position(
        &self,
        self_class: ClassId,
        func_id: FuncId,
    ) -> Option<(IdentId, SuperPosition)> {
        let defined_in = |class_id: ClassId| {
            self[func_id].names().into_iter().find_map(|name| {
                let entry = self[class_id].methods.get(&name)?;
                (!entry.is_visibility_shadow()
                    && !entry.is_alias()
                    && entry.func_id() == Some(func_id))
                .then(|| entry.original_name())
            })
        };
        let in_refinements = self.is_in_refinement(func_id);
        let mut module = Some(self.method_search_start(self_class));
        while let Some(m) = module {
            if in_refinements {
                for refinement in self.refinements_with(m, func_id) {
                    if let Some(name) = defined_in(refinement) {
                        let position = SuperPosition {
                            module: m,
                            refinement: Some(refinement),
                        };
                        return Some((name, position));
                    }
                }
            }
            if !m.has_origin()
                && let Some(name) = defined_in(m.id())
            {
                return Some((name, SuperPosition::own(m)));
            }
            module = m.superclass();
        }
        None
    }

    ///
    /// The method that `super` calls from *position* of the ancestor chain
    /// of *self_class* under *name* where *refinements* are active, and where
    /// it is.
    ///
    pub(crate) fn super_method_entry(
        &self,
        self_class: ClassId,
        position: SuperPosition,
        name: IdentId,
        refinements: RefinementSetId,
    ) -> Option<(MethodTableEntry, MethodPlace)> {
        let (next, after) = position.search_start()?;
        // The chain of a module ends with the modules it includes; the
        // `Object` it is linked to is not one of its ancestors
        // (`search_method_from`).
        let within_module = self.get_module(self_class).is_module();
        if within_module && position.refinement.is_none() && !next.is_iclass() {
            return None;
        }
        let refinements = self.refinements().entries(refinements);
        let entry = self.search_method_from(next, after, name, refinements, within_module)?;
        entry.func_id()?;
        let owner = entry.owner();
        // How many places of the owner are below the one searched from.
        let mut nth = 0;
        let mut below = Some(self.method_search_start(self_class));
        while let Some(m) = below
            && m.get().id() != next.get().id()
        {
            if self.is_place_of(m, owner) {
                nth += 1;
            }
            below = m.superclass();
        }
        Some((entry, MethodPlace { owner, nth }))
    }

    ///
    /// The class whose own method table holds the definition that *name*
    /// resolves to from *class_id*: the class an alias made of it now
    /// belongs to for `super` (`MethodTableEntry::alias_of`). An alias
    /// found on the way answers what it was made from, and an entry that
    /// only re-declares visibility is looked through.
    ///
    pub(crate) fn definition_class(&self, class_id: ClassId, name: IdentId) -> Option<ClassId> {
        let (class_id, entry) =
            self.definition_from(self.get_module(method_class(class_id)), name)?;
        Some(entry.alias_of().unwrap_or(class_id))
    }

    /// The first entry of *name* from *module* on that is a definition, not
    /// a re-declared visibility, and the class it is in.
    fn definition_from(
        &self,
        module: Module,
        name: IdentId,
    ) -> Option<(ClassId, &MethodTableEntry)> {
        let mut module = Some(module);
        while let Some(m) = module {
            if !m.has_origin()
                && let Some(entry) = self[m.id()].methods.get(&name)
                && !entry.is_visibility_shadow()
            {
                return Some((m.id(), entry));
            }
            module = m.superclass();
        }
        None
    }

    ///
    /// The class the body of a Method object was defined in (CRuby's
    /// `defined_class` of the method entry), for the method *name* found
    /// in *owner*'s own table with the body *func_id*. That is *owner*
    /// unless its entry only re-declares the visibility of an inherited
    /// method, or is an alias of one.
    ///
    pub(crate) fn body_class(&self, owner: ClassId, name: IdentId, func_id: FuncId) -> ClassId {
        match self[owner].methods.get(&name) {
            Some(own) if own.is_visibility_shadow() => {
                // Up from *owner* itself, past what is prepended to it.
                let start = match self[owner].refined_class() {
                    Some(refined) => self.get_module(refined),
                    None => {
                        let module = self.get_module(owner);
                        module.origin().unwrap_or(module)
                    }
                };
                self.definition_from(start, name)
                    .map(|(class_id, entry)| entry.alias_of().unwrap_or(class_id))
            }
            // Not where the method was redefined after the object was made.
            Some(own) if own.func_id() == Some(func_id) => own.alias_of(),
            _ => None,
        }
        .unwrap_or(owner)
    }

    ///
    /// Count how many positions in *self_class*'s ancestor chain dispatch
    /// *name* to the method body *current_func_id* from their own method
    /// table.
    ///
    /// A count > 1 means a frame-independent `super` resolution for this
    /// method is ambiguous: the same method body appears more than once in
    /// the chain (e.g. two anonymous modules built from the same `def`
    /// bytecode, or one module both prepended and included), and each
    /// occurrence must resolve `super` to a different target. Cached /
    /// compile-time resolvers must decline in that case; the runtime resolves
    /// per call from the frame's own position (`runtime::super_target`).
    ///
    pub(crate) fn super_occurrences(
        &self,
        self_class: ClassId,
        current_func_id: FuncId,
        name: IdentId,
    ) -> usize {
        let mut n = 0;
        let mut count = |name| {
            self.walk_super_positions(self_class, name, current_func_id, |_| {
                n += 1;
                None::<()>
            });
        };
        count(name);
        // The same `def` under another name is another position too.
        for other in self[current_func_id].names() {
            if other != name {
                count(other);
            }
        }
        n
    }

    ///
    /// Whether the method *body* is one of *class* or of an ancestor of it.
    ///
    pub(crate) fn inherits_method_body(&self, class: ClassId, body: FuncId) -> bool {
        let owner = self[body].owner_class();
        let in_refinements = self.is_in_refinement(body);
        let mut module = Some(self.get_module(class));
        while let Some(m) = module {
            if owner.contains(&m.id())
                || in_refinements && self.refinements_with(m, body).next().is_some()
            {
                return true;
            }
            module = m.superclass();
        }
        false
    }

    ///
    /// The class of the ancestor chain of *class* that brings the method at
    /// *position* in: the one that defines it, or that includes the module
    /// that does.
    ///
    pub(crate) fn includer_of(&self, class: ClassId, position: SuperPosition) -> ClassId {
        let mut includer = position.module;
        let mut module = Some(self.method_search_start(class));
        while let Some(m) = module {
            if !m.is_iclass() {
                includer = m;
            }
            if m.as_val().id() == position.module.as_val().id() {
                break;
            }
            module = m.superclass();
        }
        includer.id()
    }

    ///
    /// Check whether a super method for *current_func_id* exists in the ancestor chain.
    ///
    /// Frame-independent (cacheable) variant: returns `None` when the method
    /// body occupies more than one position in the chain, because the correct
    /// target then depends on which occurrence the calling frame is executing
    /// (see `super_occurrences`) — the runtime resolves those from the
    /// frame's position (`runtime::super_target`).
    ///
    /// *refinements* are the ones active in the code that has the `super`.
    ///
    pub(crate) fn check_super(
        &self,
        self_class: ClassId,
        current_func_id: FuncId,
        name: IdentId,
        refinements: RefinementSetId,
    ) -> Option<FuncId> {
        if self.super_occurrences(self_class, current_func_id, name) > 1 {
            return None;
        }
        self.check_super_from_any(self_class, current_func_id, name, refinements)
    }

    ///
    /// Check whether a super method for *current_func_id* exists in the ancestor chain,
    /// for a frame whose own position in it is not known.
    ///
    /// Walks the ancestor chain of *self_class* to find the modules where the
    /// current method is registered, then searches for the method *name*
    /// starting from the superclass of the matched position. If that is
    /// *current_func_id* again — a duplicate position of the same body in
    /// the chain — it goes on to the next position: that guarantees
    /// progress, but may skip a legitimate hop.
    ///
    pub(crate) fn check_super_from_any(
        &self,
        self_class: ClassId,
        current_func_id: FuncId,
        name: IdentId,
        refinements: RefinementSetId,
    ) -> Option<FuncId> {
        let mut matched = false;
        let found = self.walk_super_positions(self_class, name, current_func_id, |position| {
            matched = true;
            self.super_method_from(position, name, refinements)
                .filter(|super_fid| *super_fid != current_func_id)
        });
        if found.is_some() {
            return found;
        }
        if !matched {
            // No name-based position matched. This happens when the *entry*
            // that dispatched the frame no longer maps the name to the body —
            // e.g. a visibility shadow whose copied func_id went stale after
            // the inherited method was redefined. Fall back to the legacy
            // owner-registration walk, which tolerates such staleness.
            let owner = self[current_func_id].owner_class();
            let in_refinements = self.is_in_refinement(current_func_id);
            let mut owner_matched = false;
            let mut module = Some(self.get_module(self_class));
            while let Some(m) = module {
                let refinement = if in_refinements {
                    self.refinements_with(m, current_func_id).next()
                } else {
                    None
                };
                if refinement.is_some() || (!m.has_origin() && owner.contains(&m.id())) {
                    owner_matched = true;
                    let position = SuperPosition {
                        module: m,
                        refinement,
                    };
                    if let Some(super_fid) = self.super_method_from(position, name, refinements)
                        && super_fid != current_func_id
                    {
                        return Some(super_fid);
                    }
                }
                module = m.superclass();
            }
            // The method's defining module is not in the receiver's
            // ancestor chain — e.g. a Module's UnboundMethod bound to an
            // unrelated object via `#bind` / `#bind_call`. CRuby resolves
            // `super` against the receiver's actual class hierarchy here.
            if !owner_matched
                && let Some(entry) = self.search_method(self.get_module(self_class), name)
                && let Some(fid) = entry.func_id()
                && fid != current_func_id
            {
                return Some(fid);
            }
        }
        None
    }
}

impl Globals {
    #[cfg(feature = "profile")]
    pub(crate) fn jit_class_guard_failed(&mut self, func_id: FuncId, class_id: ClassId) {
        {
            match self.jit_class_unmatched_stats.get_mut(&(func_id, class_id)) {
                Some(c) => *c += 1,
                None => {
                    self.jit_class_unmatched_stats
                        .insert((func_id, class_id), 1);
                }
            };
        }
    }
}

/// Do the ivar type states the unit with class-version word *label*
/// assumed still hold (`crate::ivar_ty`)?
fn ivar_tys_hold(label: &DestLabel) -> bool {
    crate::ivar_ty::unit_holds(version_word_addr(label))
}

/// Do the `is_a?` answers the unit with class-version word *label* folded
/// still hold (`crate::ancestry`)?
fn ancestry_holds(store: &Store, label: &DestLabel) -> bool {
    crate::ancestry::unit_holds(store, version_word_addr(label))
}

fn version_word_addr(label: &DestLabel) -> u64 {
    crate::codegen::CODEGEN
        .with(|codegen| codegen.borrow().jit.get_label_address(label).as_ptr() as u64)
}
