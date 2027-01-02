//!
//! Facts about builtin methods that fast paths test for: the `FuncId`s of
//! well-known builtins (`Kernel#hash`, `Class#new`, `Array#each`, …) and
//! the memos answering "does this class still use the builtin".
//!

use super::*;

/// The classes whose instances `Executor::tos_direct` and
/// `runtime::concatenate_string_inner` turn into a String without calling
/// `to_s` — while that method is still the builtin one
/// (`Store::to_s_builtin_classes`).
pub(super) const TO_S_SHORTCUT_CLASSES: [ClassId; 8] = [
    INTEGER_CLASS,
    FLOAT_CLASS,
    NIL_CLASS,
    TRUE_CLASS,
    FALSE_CLASS,
    SYMBOL_CLASS,
    COMPLEX_CLASS,
    RATIONAL_CLASS,
];

/// `Store::to_s_builtin_classes` when every class still has its builtin
/// `to_s`.
const TO_S_ALL_BUILTIN: u8 = u8::MAX;

/// The native builtins with a block form, and the form's name: see
/// [`Store::block_form_name`].
const BLOCK_FORMS: &[(ClassId, &str, &str)] = &[
    (ARRAY_CLASS, "max", "__max_block"),
    (ARRAY_CLASS, "min", "__min_block"),
];

/// The answers of `defined?` that are given at run time: the others are
/// literals of the bytecode.
#[derive(Clone, Copy, Debug)]
pub(crate) enum DefinedAnswer {
    Yield,
    Super,
    GlobalVariable,
    ClassVariable,
}

/// The texts of [`DefinedAnswer`], in its order.
const DEFINED_ANSWERS: [&str; 4] = ["yield", "super", "global-variable", "class variable"];

/// The word `Store::to_s_builtin_at` holds for `classes` at `version`.
const fn to_s_memo(version: u32, classes: u8) -> u64 {
    (version as u64) << 8 | classes as u64
}

/// The part of `Store` that records well-known builtins and memoizes
/// whether a class still uses them.
pub(super) struct WellKnown {
    /// `FuncId` of the builtin `Kernel#hash` — the identity hash every
    /// object inherits unless it defines its own. Recorded at bootstrap so
    /// `Value::ruby_hash` can ask "is this receiver's `hash` still that
    /// one?" and compute the digest inline instead of dispatching. See
    /// `doc/bop_redefinition.md`.
    kernel_hash_fid: Option<FuncId>,
    /// `Kernel#eql?`, for [`Store::is_identity_key`].
    kernel_eql_fid: Option<FuncId>,
    /// The builtin `Kernel#binding`, which refuses a caller that is not a
    /// Ruby frame (#1665). See `method_call_inline_bails`.
    kernel_binding_fid: Option<FuncId>,
    string_add_fid: Option<FuncId>,
    array_hash_fid: Option<FuncId>,
    /// The builtins of [`Walker`], recorded at registration.
    walkers: [Option<FuncId>; Walker::COUNT],
    /// The standard `Kernel#respond_to?` builtin, recorded at registration:
    /// the runtime conversion probes (`default_responds_to`) take their
    /// frame-free fast path only when a receiver resolves `respond_to?` to
    /// exactly this body.
    respond_to_fid: Option<FuncId>,
    /// The builtin `BasicObject#method_missing`, whose frame no backtrace
    /// shows (`builtins::is_raise_like`).
    method_missing_fid: Option<FuncId>,
    /// The other builtins whose frame no backtrace shows: `Kernel#raise`,
    /// `Kernel#fail` and `Module#const_missing`.
    raise_fids: Vec<FuncId>,
    /// The builtin `Enumerator#each`, and the function that stands for it
    /// as the body of an Enumerator's Fiber (`enum_each_producer`).
    enumerator_each: Option<(FuncId, FuncId)>,
    /// The builtin `Kernel#block_given?`, which the JIT answers at compile
    /// time for a call site it is following into a builtin
    /// (`JitContext::forward_target`).
    block_given_fid: Option<FuncId>,
    /// The Strings of [`DefinedAnswer`], recorded at bootstrap.
    defined_answers: [Value; DEFINED_ANSWERS.len()],
    /// Natives that are the native half of a method `builtins/*.rb`
    /// defines, with that method's name — see [`Store::native_serves`].
    native_serves: HashMap<FuncId, IdentId>,
    /// Direct-mapped memo of `(class, name, class_version)` triples for
    /// which [`Store::no_conversion`] holds.
    no_conversion_memo: [std::cell::Cell<(u32, u32, u32)>; Store::NO_CONVERSION_SLOTS],
    hash_hash_fid: Option<FuncId>,
    /// `FuncId` of the Ruby `Class#new` trampoline (`builtins/class.rb`),
    /// recorded once the bootstrap sources have loaded. The JIT compares a
    /// call site's resolved target against it to recognise `Foo.new` and
    /// emit the construction frame-free — see
    /// `JitContext::inline_class_new`. `None` when the bootstrap was
    /// skipped (`MONORUBY_SKIP_STARTUP`), which simply disables that
    /// specialization.
    class_new_fid: Option<FuncId>,
    /// `FuncId` of `Array#each` as `builtins/array.rb` defines it,
    /// recorded once the bootstrap sources have loaded; see
    /// [`Store::array_each_is_basic`].
    array_each_fid: Option<FuncId>,
    /// `Hash#each`'s `FuncId` (builtins/hash.rb), as `array_each_fid`:
    /// [`Store::hash_each_is_basic`].
    hash_each_fid: Option<FuncId>,
    /// `Comparable#==` (builtins/comparable.rb), as `array_each_fid`:
    /// [`Store::is_comparable_eq`].
    comparable_eq_fid: Option<FuncId>,
    /// `FuncId` of the native twin of `Class#new` a call site resolves to
    /// instead when its scope may refine `initialize` — see
    /// [`Store::site_target`].
    class_new_refined_fid: Option<FuncId>,
    /// `FuncId` of the native `Struct#initialize`, recorded at
    /// registration. `inline_class_new` recognises a struct whose
    /// constructor is still this one and writes the arguments straight
    /// into the new object's slots.
    struct_initialize_fid: Option<FuncId>,
    /// `FuncId` of the native `Fiber#initialize`, recorded at
    /// registration: `Fiber.new` does its work without a call when a
    /// class's `initialize` is still this one.
    fiber_initialize_fid: Option<FuncId>,
    /// The ids of the `Errno::*` classes `errno::init` defines, which it
    /// defines one after another, and each one's errno by
    /// `id - errno_classes.start` (0 for an id in between that is not
    /// one); see [`Store::errno_of_class`].
    errno_classes: std::ops::Range<u32>,
    errno_numbers: Vec<i32>,
    /// `/__errno`, `SystemCallError#errno`'s hidden ivar, interned once.
    errno_ivar: Option<IdentId>,
    /// `FuncId`s of the builtin `send` / `__send__` (one on `Kernel`, one
    /// on `BasicObject`), recorded at registration. A call site that
    /// resolves to one of them and whose method-name argument is a literal
    /// Symbol is compiled as a direct call to the named method instead of
    /// the runtime name lookup — see `CallSiteInfo::send_direct` and
    /// `JitContext::compile_method_call`.
    object_send_fids: Vec<FuncId>,
    /// The builtin `Kernel#public_send`.
    public_send_fid: Option<FuncId>,
    /// The builtin `Method#call` (`#[]` and `#===` are the same function).
    method_object_call_fid: Option<FuncId>,
    /// The builtin `UnboundMethod#bind_call`.
    bind_call_fid: Option<FuncId>,
    /// The native builtins that have a block form, each with the name of
    /// the form; see [`Store::block_form_of`].
    block_forms: HashMap<FuncId, IdentId>,
    /// [`BLOCK_FORMS`]' names, interned: (method, its block form).
    block_form_names: Vec<(IdentId, IdentId)>,
    /// Receiver escape summaries of builtins (`RecvEscape`).
    recv_escape: HashMap<FuncId, inline::RecvEscape>,
    /// `BasicObject#==`: the `==` that is object identity.
    identity_eq_fid: Option<FuncId>,
    /// The builtins a frameless body may call ([`LeafCall`]).
    leaf_builtins: HashMap<FuncId, LeafCall>,
    /// FuncId of the default `BasicObject#!=`, used to recognize that an
    /// unredefined `!=` may be computed as `!(a == b)` without dispatch.
    default_neq: Option<FuncId>,
    /// FuncId of the builtin `Symbol#==`, the other `==` that compares the
    /// two words; see [`Store::is_identity_eq`].
    symbol_eq_fid: Option<FuncId>,
    /// FuncId of the builtin `Symbol#to_proc`; see
    /// [`Store::symbol_to_proc_is_builtin`].
    symbol_to_proc_fid: Option<FuncId>,
    /// [`Store::symbol_to_proc_is_builtin`]'s answer and the class version
    /// it was computed at.
    symbol_to_proc_memo: std::cell::Cell<(u32, bool)>,
    /// FuncIds of the default `initialize_copy` / `initialize_dup` /
    /// `initialize_clone` builtins. `Kernel#dup` / `#clone` compare a
    /// class's resolved hooks against these to recognize the no-op case
    /// and skip the copy-hook dispatch. Set once during builtin init.
    default_copy_hooks: Option<[FuncId; 3]>,
    /// The builtin `Array#` / `String#` / `Hash#` / `Set#initialize_copy`,
    /// each its class's `replace`, and `Range#` / `Struct#` /
    /// `Data#` / `Time#` / `Regexp#` / `MatchData#` /
    /// `File::Stat#initialize_copy`, which take over what
    /// the object is made of. A copy the
    /// hook fills is, in the end, the shallow copy (frozen, for a Data),
    /// so a class that resolves the hook to one of them counts as using
    /// the default ones.
    replacing_initialize_copy: [Option<FuncId>; 12],
    /// `Data#initialize_copy`, the one of them that freezes the copy.
    data_initialize_copy: Option<FuncId>,
    /// What `to_s` resolved to, once the builtins had finished defining
    /// themselves, on each class whose instances an interpolation formats
    /// without a dispatch (`TO_S_SHORTCUT_CLASSES`). `None` until then:
    /// while the core library is still loading, its own definitions are
    /// the builtin ones. See `to_s_builtin_classes`.
    builtin_to_s: Option<[Option<FuncId>; TO_S_SHORTCUT_CLASSES.len()]>,
    /// The builtin iterators `Enumerator#with_index` calls directly
    /// (`record_enum_direct_sources`); all `None` until the core library
    /// has loaded.
    enum_direct_sources: [Option<FuncId>; 3],
    /// Per-store slot for the exact Yielder class. Subclasses and singleton
    /// classes have their own mappings from names to slots.
    yielder_proc: Option<IvarId>,
    /// The builtin `Range#each`, recorded with `enum_direct_sources`:
    /// Range's own shortcuts past `each` stand only while a Range
    /// still resolves `each` to it (`range_each_is_builtin`).
    range_each_fid: Option<FuncId>,
    /// `range_each_is_builtin` for `Range` itself, under the class
    /// version it was resolved at.
    range_each_memo: std::cell::Cell<(u32, bool)>,
    /// String's builtin methods that the Symbol methods of the same name
    /// run on the symbol's name (`builtins::symbol::SymStr`), recorded
    /// with `builtin_to_s`.
    symbol_string_methods:
        Option<[Option<FuncId>; crate::builtins::symbol::SYMBOL_STRING_METHODS.len()]>,
    /// Version-stamped memo: the classes of `TO_S_SHORTCUT_CLASSES` whose
    /// `to_s` still resolves to `builtin_to_s`, as a bit per class in the
    /// low byte, under the class_version they were resolved at
    /// (`to_s_memo`). One word, so that "nothing has changed and every
    /// class is builtin" is a single compare.
    to_s_builtin_at: std::cell::Cell<u64>,
}

impl WellKnown {
    pub(super) fn new() -> Self {
        Self {
            kernel_hash_fid: None,
            kernel_eql_fid: None,
            kernel_binding_fid: None,
            string_add_fid: None,
            array_hash_fid: None,
            walkers: [None; Walker::COUNT],
            respond_to_fid: None,
            method_missing_fid: None,
            block_given_fid: None,
            defined_answers: [Value::nil(); DEFINED_ANSWERS.len()],
            native_serves: HashMap::default(),
            no_conversion_memo: std::array::from_fn(|_| std::cell::Cell::new((0, 0, 0))),
            hash_hash_fid: None,
            class_new_fid: None,
            array_each_fid: None,
            comparable_eq_fid: None,
            hash_each_fid: None,
            class_new_refined_fid: None,
            struct_initialize_fid: None,
            fiber_initialize_fid: None,
            errno_classes: 0..0,
            errno_numbers: vec![],
            errno_ivar: None,
            object_send_fids: vec![],
            raise_fids: vec![],
            enumerator_each: None,
            public_send_fid: None,
            method_object_call_fid: None,
            bind_call_fid: None,
            block_forms: HashMap::default(),
            block_form_names: BLOCK_FORMS
                .iter()
                .map(|(_, name, form)| (IdentId::get_id(name), IdentId::get_id(form)))
                .collect(),
            recv_escape: HashMap::default(),
            identity_eq_fid: None,
            leaf_builtins: HashMap::default(),
            default_neq: None,
            symbol_eq_fid: None,
            symbol_to_proc_fid: None,
            symbol_to_proc_memo: std::cell::Cell::new((u32::MAX, true)),
            default_copy_hooks: None,
            replacing_initialize_copy: [None; 12],
            data_initialize_copy: None,
            builtin_to_s: None,
            enum_direct_sources: [None; 3],
            yielder_proc: None,
            range_each_fid: None,
            range_each_memo: std::cell::Cell::new((u32::MAX, true)),
            symbol_string_methods: None,
            // No class_version is this wide: nothing is memoized yet.
            to_s_builtin_at: std::cell::Cell::new(u64::MAX),
        }
    }
}

impl Store {
    /// Record the builtin `Kernel#hash`. Called once, at bootstrap.
    pub(crate) fn set_kernel_hash_fid(&mut self, fid: FuncId) {
        self.well_known.kernel_hash_fid = Some(fid);
    }

    pub(crate) fn set_kernel_eql_fid(&mut self, fid: FuncId) {
        self.well_known.kernel_eql_fid = Some(fid);
    }

    /// Record the builtin `Kernel#binding`. Called once, at bootstrap.
    pub(crate) fn set_kernel_binding_fid(&mut self, fid: FuncId) {
        self.well_known.kernel_binding_fid = Some(fid);
    }

    /// The Methods the JIT's inlined `Method#call` must not call directly
    /// but hand to the builtin, so that its own frame is on the stack:
    /// `Kernel#binding`, which refuses a caller that is not a Ruby frame,
    /// and `send` / `__send__`, which `binding` looks through (#1665).
    pub(crate) fn method_call_inline_bails(&self) -> impl Iterator<Item = FuncId> + '_ {
        self.well_known
            .kernel_binding_fid
            .into_iter()
            .chain(self.well_known.object_send_fids.iter().copied())
    }

    ///
    /// Record the Ruby `Class#new` trampoline. Called once, right after the
    /// bootstrap Ruby sources load (it does not exist before that).
    ///
    pub(crate) fn record_class_new_fid(&mut self) {
        self.well_known.class_new_fid = self
            .search_method_by_class_id(CLASS_CLASS, IdentId::NEW)
            .and_then(|e| e.func_id());
    }

    /// Record `Array#each`'s and `Hash#each`'s `FuncId`s, once array.rb
    /// and hash.rb have run.
    pub(crate) fn record_array_each_fid(&mut self) {
        self.well_known.array_each_fid = self
            .search_method_by_class_id(ARRAY_CLASS, IdentId::EACH)
            .and_then(|e| e.func_id());
        self.well_known.hash_each_fid = self
            .search_method_by_class_id(HASH_CLASS, IdentId::EACH)
            .and_then(|e| e.func_id());
    }

    /// Record `Comparable#==`'s `FuncId`, once comparable.rb has run.
    pub(crate) fn record_comparable_eq_fid(&mut self) {
        self.well_known.comparable_eq_fid = self
            .get_constant_noautoload(OBJECT_CLASS, IdentId::get_id("Comparable"))
            .and_then(|v| v.is_class_or_module())
            .and_then(|m| self.search_method_by_class_id(m.id(), IdentId::_EQ))
            .and_then(|e| e.func_id());
    }

    /// Whether `fid` is the builtin `Comparable#==`.
    pub(crate) fn is_comparable_eq(&self, fid: FuncId) -> bool {
        self.well_known.comparable_eq_fid == Some(fid)
    }

    /// Whether `each` on a Hash of class `class_id` (a subclass or a
    /// singleton class included) is still the builtin `Hash#each`, which
    /// yields one `[key, value]` per entry: what a method Hash has of its
    /// own in place of Enumerable's must know before it walks the entries
    /// in another shape. One probe of the method cache; false without the
    /// bootstrap.
    pub(crate) fn hash_each_is_basic(&self, class_id: ClassId) -> bool {
        self.is_builtin_hash_each(
            self.lookup_method(
                class_id,
                IdentId::EACH,
                RefinementSetId::EMPTY,
                Globals::class_version(),
            )
            .and_then(|e| e.func_id()),
        )
    }

    /// Whether what `each` resolved to is the builtin `Hash#each`.
    pub(crate) fn is_builtin_hash_each(&self, fid: Option<FuncId>) -> bool {
        fid.is_some() && fid == self.well_known.hash_each_fid
    }

    /// Whether `each` on an Array of class `class_id` (a subclass or a
    /// singleton class included) is still the builtin `Array#each`:
    /// CRuby's `rb_method_basic_definition_p(CLASS_OF(ary), id_each)`,
    /// which decides whether a method Array takes from Enumerable may
    /// walk the storage instead of calling `each` (#2219). Without the
    /// bootstrap (`MONORUBY_SKIP_STARTUP`) there is no Ruby `each` to
    /// compare with, and the answer is yes.
    /// Memoized per class_version, as `hash_method` is.
    #[inline]
    pub(crate) fn array_each_is_basic(&self, class_id: ClassId) -> bool {
        let version = Globals::class_version();
        if let Some((v, answer)) = self[class_id].each_basic_at()
            && v == version
        {
            return answer;
        }
        self.resolve_array_each_is_basic(class_id, version)
    }

    #[cold]
    #[inline(never)]
    fn resolve_array_each_is_basic(&self, class_id: ClassId, version: u32) -> bool {
        let answer = match self.well_known.array_each_fid {
            Some(basic) => {
                self.lookup_method(class_id, IdentId::EACH, RefinementSetId::EMPTY, version)
                    .and_then(|e| e.func_id())
                    == Some(basic)
            }
            None => true,
        };
        // Not memoized before the bootstrap has recorded `Array#each`.
        if self.well_known.array_each_fid.is_some() {
            self[class_id].set_each_basic_at(version, answer);
        }
        answer
    }

    /// The Ruby `Class#new` trampoline's `FuncId`, if the bootstrap ran.
    pub(crate) fn class_new_fid(&self) -> Option<FuncId> {
        self.well_known.class_new_fid
    }

    /// Record the native twin of `Class#new`. Called at its registration.
    pub(crate) fn record_class_new_refined_fid(&mut self, fid: FuncId) {
        self.well_known.class_new_refined_fid = Some(fid);
    }

    ///
    /// The function a call site written under the refinements *set*
    /// dispatches to, given that the lookup of *name* found *fid*.
    ///
    /// That is *fid*, with one exception. `Foo.new(...)` written at a
    /// call site is, in CRuby 4.0, an allocation followed by a call of
    /// `initialize` *from that site* (`opt_new`) — so an `initialize`
    /// the site's scope refines is the one that runs, although the
    /// `Class#new` method itself (reached through `send`, a `Method`
    /// object, or C) calls `initialize` with no refinement. monoruby's
    /// `Class#new` is a Ruby method of the core library, whose own call
    /// of `initialize` sees no refinement either (#2029); a site in a
    /// refining scope therefore gets a native twin of it that asks its
    /// caller's scope. Only once some refinement defines `initialize`:
    /// until then the two cannot differ, and `Class#new` keeps its
    /// inlined fast paths.
    ///
    pub(crate) fn site_target(&self, name: IdentId, set: RefinementSetId, fid: FuncId) -> FuncId {
        if !set.is_empty()
            && name == IdentId::NEW
            && Some(fid) == self.well_known.class_new_fid
            && self.refinements.is_refined_name(IdentId::INITIALIZE)
            && let Some(twin) = self.well_known.class_new_refined_fid
        {
            twin
        } else {
            fid
        }
    }

    /// Record the `Errno::*` classes `errno::init` defined, with their
    /// errnos.
    pub(crate) fn record_errno_classes(&mut self, classes: &[(ClassId, i32)]) {
        let start = classes.iter().map(|(c, _)| c.u32()).min().unwrap_or(0);
        let end = classes.iter().map(|(c, _)| c.u32() + 1).max().unwrap_or(0);
        let mut numbers = vec![0; (end - start) as usize];
        for (c, n) in classes {
            numbers[(c.u32() - start) as usize] = *n;
        }
        self.well_known.errno_classes = start..end;
        self.well_known.errno_numbers = numbers;
        self.well_known.errno_ivar = Some(IdentId::get_id("/__errno"));
    }

    /// The hidden ivar `SystemCallError#errno` reads.
    pub(crate) fn errno_ivar(&self) -> IdentId {
        self.well_known.errno_ivar.unwrap()
    }

    /// The errno of an `Errno::*` class, or of a class just below one
    /// (`IO::EAGAINWaitReadable` < `IO::WaitReadable`'s iclass <
    /// `Errno::EAGAIN`). `None` for every other class.
    pub(crate) fn errno_of_class(&self, class_id: ClassId) -> Option<Value> {
        let number = |id: ClassId| {
            let i = id.u32().checked_sub(self.well_known.errno_classes.start)?;
            let n = *self.well_known.errno_numbers.get(i as usize)?;
            (n != 0).then(|| Value::integer(n as i64))
        };
        if let Some(n) = number(class_id) {
            return Some(n);
        }
        let mut module = self.get_module(class_id);
        for _ in 0..2 {
            module = module.superclass()?;
            if let Some(n) = number(module.id()) {
                return Some(n);
            }
        }
        None
    }

    /// Record the native `Struct#initialize`. Called at its registration.
    pub(crate) fn record_struct_initialize_fid(&mut self, fid: FuncId) {
        self.well_known.struct_initialize_fid = Some(fid);
    }

    /// The native `Struct#initialize`'s `FuncId`.
    pub(crate) fn struct_initialize_fid(&self) -> Option<FuncId> {
        self.well_known.struct_initialize_fid
    }

    /// Record the native `Fiber#initialize`. Called at its registration.
    pub(crate) fn record_fiber_initialize_fid(&mut self, fid: FuncId) {
        self.well_known.fiber_initialize_fid = Some(fid);
    }

    /// The native `Fiber#initialize`'s `FuncId`.
    pub(crate) fn fiber_initialize_fid(&self) -> Option<FuncId> {
        self.well_known.fiber_initialize_fid
    }

    /// Record a builtin `send` / `__send__`. Called at registration
    /// (`Kernel#send` and `BasicObject#__send__`).
    pub(crate) fn record_object_send_fid(&mut self, fid: FuncId) {
        self.well_known.object_send_fids.push(fid);
    }

    /// Whether `fid` is a builtin `send` / `__send__`.
    pub(crate) fn is_object_send(&self, fid: FuncId) -> bool {
        self.well_known.object_send_fids.contains(&fid)
    }

    /// Record the builtin `Kernel#public_send`.
    pub(crate) fn set_public_send_fid(&mut self, fid: FuncId) {
        self.well_known.public_send_fid = Some(fid);
    }

    /// Whether `fid` is the builtin `public_send`.
    pub(crate) fn is_public_send(&self, fid: FuncId) -> bool {
        self.well_known.public_send_fid == Some(fid)
    }

    /// Record the builtin `Method#call`.
    pub(crate) fn set_method_object_call_fid(&mut self, fid: FuncId) {
        self.well_known.method_object_call_fid = Some(fid);
    }

    /// Whether `fid` is the builtin `Method#call`.
    pub(crate) fn is_method_object_call(&self, fid: FuncId) -> bool {
        self.well_known.method_object_call_fid == Some(fid)
    }

    /// Record the builtin `UnboundMethod#bind_call`.
    pub(crate) fn set_bind_call_fid(&mut self, fid: FuncId) {
        self.well_known.bind_call_fid = Some(fid);
    }

    /// Whether `fid` is a builtin that calls the function of a Method
    /// object with the block it was given: `Method#call` (`#[]`, `#===`),
    /// `UnboundMethod#bind_call`, and the body of the Proc that
    /// `Method#to_proc` makes. CRuby's (`rb_method_call_pass_called_kw`,
    /// `umethod_bind_call`, `bmcall` in proc.c) make a Proc of that block
    /// first (`rb_block_proc`), so the method called is passed a Proc,
    /// never the block.
    pub(crate) fn calls_method_object_with_proc(&self, fid: FuncId) -> bool {
        self.well_known.method_object_call_fid == Some(fid)
            || self.well_known.bind_call_fid == Some(fid)
            || fid == METHOD_TO_PROC_BODY_FUNCID
    }

    ///
    /// The name of the block form of a method called *name* with a
    /// literal block and no argument, when some builtin has one.
    ///
    /// A block form is a native builtin's twin written in Ruby for the
    /// one shape `recv.name { .. }`: a loop that yields, private, under
    /// this name (`Array#__max_block` in builtins/array.rb). A site of
    /// that shape that resolves to the native runs the form instead
    /// ([`Self::block_form_of`]), and the JIT compiles the block into
    /// its loop, where the native calls it once per element from Rust.
    /// The name keeps resolving to the native, so the forms without a
    /// block lose nothing — the native's inline code, the elided
    /// `[a, b].max` — which a Ruby method under the name itself would
    /// cost them (#2613).
    ///
    pub(crate) fn block_form_name(&self, name: IdentId) -> Option<IdentId> {
        self.well_known
            .block_form_names
            .iter()
            .find(|(n, _)| *n == name)
            .map(|(_, form)| *form)
    }

    ///
    /// Record the block forms builtins/*.rb defines, once it has loaded:
    /// each is tied to the native it stands for, and named after it, so
    /// that its frame reads `Array#max` in a backtrace as the native's
    /// does.
    ///
    pub(crate) fn record_block_forms(&mut self) {
        for (class, name, form) in BLOCK_FORMS {
            let (name, form) = (IdentId::get_id(name), IdentId::get_id(form));
            let fid = |store: &Self, name| {
                store
                    .search_method_by_class_id(*class, name)
                    .and_then(|e| e.func_id())
            };
            if let Some(native) = fid(self, name)
                && matches!(self[native].kind, FuncKind::Builtin { .. })
                && let Some(ruby) = fid(self, form)
                && let Some(iseq) = self[ruby].is_iseq()
            {
                // A frame of the form is a frame of the method.
                self[ruby].set_name(name);
                self[iseq].rename(name);
                self.well_known.block_forms.insert(native, form);
            }
        }
    }

    /// The name of *fid*'s block form, if it is a native that has one.
    pub(crate) fn block_form_of(&self, fid: FuncId) -> Option<IdentId> {
        self.well_known.block_forms.get(&fid).copied()
    }

    pub(crate) fn set_recv_escape(&mut self, fid: FuncId, info: inline::RecvEscape) {
        self.well_known.recv_escape.insert(fid, info);
    }

    pub(crate) fn recv_escape(&self, fid: FuncId) -> Option<inline::RecvEscape> {
        self.well_known.recv_escape.get(&fid).copied()
    }

    pub(crate) fn set_identity_eq_fid(&mut self, fid: FuncId) {
        self.well_known.identity_eq_fid = Some(fid);
    }

    pub(crate) fn identity_eq_fid(&self) -> Option<FuncId> {
        self.well_known.identity_eq_fid
    }

    pub(crate) fn set_leaf_builtin(&mut self, fid: FuncId, leaf: LeafCall) {
        self.well_known.leaf_builtins.insert(fid, leaf);
    }

    pub(crate) fn leaf_builtin(&self, fid: FuncId) -> Option<LeafCall> {
        self.well_known.leaf_builtins.get(&fid).copied()
    }

    pub(crate) fn set_string_add_fid(&mut self, fid: FuncId) {
        self.well_known.string_add_fid = Some(fid);
    }

    pub(crate) fn string_add_fid(&self) -> Option<FuncId> {
        self.well_known.string_add_fid
    }

    pub(crate) fn set_array_hash_fid(&mut self, fid: FuncId) {
        self.well_known.array_hash_fid = Some(fid);
    }

    pub(crate) fn set_block_given_fid(&mut self, fid: FuncId) {
        self.well_known.block_given_fid = Some(fid);
    }

    /// Make the Strings of [`DefinedAnswer`]. They live as long as the
    /// interpreter, so JIT code may hold them.
    pub(crate) fn init_defined_answers(&mut self) {
        for (i, s) in DEFINED_ANSWERS.into_iter().enumerate() {
            let v = crate::bytecodegen::defined_answer(s);
            self.push_literal(v);
            self.well_known.defined_answers[i] = v;
        }
    }

    pub(crate) fn defined_answer(&self, answer: DefinedAnswer) -> Value {
        self.well_known.defined_answers[answer as usize]
    }

    /// Whether `fid` is the builtin `Kernel#block_given?`.
    pub(crate) fn is_kernel_block_given(&self, fid: FuncId) -> bool {
        self.well_known.block_given_fid == Some(fid)
    }

    pub(crate) fn set_native_serves(&mut self, fid: FuncId, method: IdentId) {
        self.well_known.native_serves.insert(fid, method);
    }

    ///
    /// The method of `builtins/*.rb` the native *fid* is the native half
    /// of (`BuiltinDef::serves`): `Array#__sum` serves `Array#sum`, which
    /// is written in Ruby for the sake of its block and hands every other
    /// call to `__sum`.
    ///
    /// Such a native has no frame of its own in a backtrace when the Ruby
    /// method calls it, and is shown under the method's name when anything
    /// else does — which is what lets the JIT call it in the method's place
    /// (`JitContext::forward_target`).
    ///
    pub(crate) fn native_serves(&self, fid: FuncId) -> Option<IdentId> {
        self.well_known.native_serves.get(&fid).copied()
    }

    pub(crate) fn set_respond_to_fid(&mut self, fid: FuncId) {
        self.well_known.respond_to_fid = Some(fid);
    }

    pub(crate) fn respond_to_fid(&self) -> Option<FuncId> {
        self.well_known.respond_to_fid
    }

    pub(crate) fn set_method_missing_fid(&mut self, fid: FuncId) {
        self.well_known.method_missing_fid = Some(fid);
    }

    pub(crate) fn method_missing_fid(&self) -> Option<FuncId> {
        self.well_known.method_missing_fid
    }

    /// Record the builtin `Enumerator#each` and its stand-in as the body
    /// of an Enumerator's Fiber.
    pub(crate) fn set_enumerator_each(&mut self, each: FuncId, producer: FuncId) {
        self.well_known.enumerator_each = Some((each, producer));
    }

    /// The body of the Fiber that `next` iterates an Enumerator of class
    /// `class_id` on (a subclass or a singleton class included):
    /// `enum_each_producer` while `each` is the builtin `Enumerator#each`,
    /// else the function that calls `each` (`enum_yielder`). One probe of
    /// the method cache.
    pub(crate) fn enumerator_producer(&self, class_id: ClassId) -> FuncId {
        let each = self
            .lookup_method(
                class_id,
                IdentId::EACH,
                RefinementSetId::EMPTY,
                Globals::class_version(),
            )
            .and_then(|e| e.func_id());
        match self.well_known.enumerator_each {
            Some((basic, producer)) if each == Some(basic) => producer,
            _ => ENUM_YIELDER_FUNCID,
        }
    }

    /// Record a builtin that raises for its caller: `Kernel#raise`,
    /// `Kernel#fail`, `Module#const_missing`.
    pub(crate) fn record_raise_fid(&mut self, fid: FuncId) {
        self.well_known.raise_fids.push(fid);
    }

    /// Whether `fid` is one of the builtins that raise for their caller
    /// (those, and `BasicObject#method_missing`).
    pub(crate) fn raises_for_caller(&self, fid: FuncId) -> bool {
        self.well_known.method_missing_fid == Some(fid) || self.well_known.raise_fids.contains(&fid)
    }

    pub(crate) fn set_walker(&mut self, walker: Walker, fid: FuncId) {
        self.well_known.walkers[walker as usize] = Some(fid);
    }

    ///
    /// Record in `err`'s backtrace the frame of the builtin *walker* on
    /// *self_val*, an Array / Hash that the walk of the one holding it
    /// entered without a call, as the error leaves it: CRuby has that
    /// method's C frame there (`Executor::trace_elided_frame`).
    ///
    #[cold]
    #[inline(never)]
    pub(crate) fn trace_walker_frame(&self, err: &mut MonorubyErr, walker: Walker, self_val: Value) {
        if let Some(fid) = self.well_known.walkers[walker as usize]
            && err.is_traced()
        {
            err.push_internal_trace_with_self(fid, self_val);
        }
    }

    ///
    /// Whether `class_id` resolves `==` — as `rb_funcall` finds it — to
    /// the builtin *walker* (`Walker::ArrayEq` / `Walker::HashEq`), so
    /// that a builtin comparing a nested Array / Hash may walk it itself
    /// instead of calling the method. See [`Walker`].
    ///
    #[inline]
    pub(crate) fn eq_is_walker(&self, class_id: ClassId, walker: Walker) -> bool {
        let builtin = self.well_known.walkers[walker as usize];
        builtin.is_some()
            && self.funcall_eq(class_id, Globals::class_version()) == builtin
            && !self.native_traced()
    }

    ///
    /// Whether `class_id` resolves `name` — as `rb_funcall` finds it — to
    /// the builtin *walker*. See [`Walker`].
    ///
    #[inline]
    pub(crate) fn is_walker(&self, class_id: ClassId, name: IdentId, walker: Walker) -> bool {
        let builtin = self.well_known.walkers[walker as usize];
        builtin.is_some()
            && self
                .lookup_method(
                    class_id,
                    name,
                    RefinementSetId::EMPTY,
                    Globals::class_version(),
                )
                .and_then(|entry| entry.func_id())
                == builtin
            && !self.native_traced()
    }

    pub(crate) fn set_hash_hash_fid(&mut self, fid: FuncId) {
        self.well_known.hash_hash_fid = Some(fid);
    }

    ///
    /// Whether the Array / Hash `obj` still resolves `:hash` to its
    /// builtin structural implementation, so the native digest may be
    /// used without a dispatch. A singleton (mock), a subclass override,
    /// or a monkey-patched `#hash` makes this false and the caller
    /// dispatches instead — the mock-count specs pin exactly one `#hash`
    /// call per probe. Like `has_builtin_identity_hash`, the probe
    /// behind `check_method` is cached on the class version.
    ///
    pub(crate) fn has_builtin_container_hash(&self, obj: Value, ty: ObjTy) -> bool {
        let builtin = match ty {
            ObjTy::ARRAY => self.well_known.array_hash_fid,
            ObjTy::HASH => self.well_known.hash_hash_fid,
            _ => return false,
        };
        match (builtin, self.hash_method(obj.class())) {
            (Some(builtin), Some(found)) => builtin == found,
            _ => false,
        }
    }

    ///
    /// Resolve `hash` on `class_id`, memoized per class_version — the same
    /// shape as `match_method`. Both callers below run on every Hash / Set
    /// operation whose key is not an immediate, so the uncached path (a
    /// global-method-cache probe, and an ancestor walk on a miss) is worth
    /// collapsing to a `Cell` load and a compare.
    ///
    fn hash_method(&self, class_id: ClassId) -> Option<FuncId> {
        let version = Globals::class_version();
        if let Some((v, fid)) = self[class_id].hash_method_at()
            && v == version
        {
            return fid;
        }
        let fid = self
            .lookup_method(class_id, IdentId::HASH, RefinementSetId::EMPTY, version)
            .and_then(|e| e.func_id());
        self[class_id].set_hash_method_at(version, fid);
        fid
    }

    ///
    /// Whether `obj` still inherits the builtin identity `hash`.
    ///
    /// A plain object — no `hash` of its own anywhere in its ancestry —
    /// otherwise costs a full dispatch on *every* Hash / Set lookup, which
    /// is the one place monoruby lost to CRuby (whose `rb_any_hash` special
    /// cases the same thing). The method-table probe behind this is cached
    /// on the class version, so it is a load and a compare against the
    /// interpreter frame it replaces.
    ///
    pub(crate) fn has_builtin_identity_hash(&self, obj: Value) -> bool {
        match (
            self.well_known.kernel_hash_fid,
            self.hash_method(obj.class()),
        ) {
            (Some(builtin), Some(found)) => builtin == found,
            _ => false,
        }
    }

    ///
    /// Whether an object of `class_id` is a Hash key by its identity alone: it inherits
    /// both `Kernel#hash` and `Kernel#eql?`, so it is `eql?` to nothing
    /// but itself and a Hash can file and find it without a call.
    ///
    /// With `Kernel#hash` and an `eql?` of its own it is still hashed by
    /// its identity, but a key filed under that number — one whose own
    /// `#hash` answers it — has to be shown to the method.
    ///
    /// Memoized per class_version, as `hash_method` is. `class_id` is the
    /// object's own class (`Value::class`), a singleton class included.
    ///
    #[inline]
    pub(crate) fn is_identity_key_class(&self, class_id: ClassId) -> bool {
        let version = Globals::class_version();
        if let Some((v, answer)) = self[class_id].identity_key_at()
            && v == version
        {
            return answer;
        }
        self.resolve_identity_key(class_id, version)
    }

    #[cold]
    #[inline(never)]
    fn resolve_identity_key(&self, class_id: ClassId, version: u32) -> bool {
        let resolves_to = |name: IdentId, builtin: Option<FuncId>| {
            let found = self
                .lookup_method(class_id, name, RefinementSetId::EMPTY, version)
                .and_then(|e| e.func_id());
            matches!((builtin, found), (Some(builtin), Some(found)) if builtin == found)
        };
        let answer = resolves_to(IdentId::HASH, self.well_known.kernel_hash_fid)
            && resolves_to(IdentId::EQL_, self.well_known.kernel_eql_fid);
        self[class_id].set_identity_key_at(version, answer);
        answer
    }

    pub(super) const NO_CONVERSION_SLOTS: usize = 64;

    ///
    /// Whether CRuby's `rb_check_funcall(obj, name)` on an instance of
    /// `class_id` answers "does not respond" without running anything:
    /// the class defines no `name`, and its `respond_to?`,
    /// `respond_to_missing?` and `method_missing` are the built-in ones
    /// (or absent, as on a `BasicObject`).
    ///
    /// This is the outcome of nearly every conversion probe that misses
    /// (`[1, 2].join`, a block destructuring an Integer, `"a" == :a`
    /// ...), so it is memoized: a direct-mapped table keyed by class,
    /// name and class version, which any method definition moves. A hit
    /// is one load and compare instead of four method-table probes.
    ///
    /// `version` must be the current class version.
    ///
    pub(crate) fn no_conversion(&self, class_id: ClassId, name: IdentId, version: u32) -> bool {
        let (slot, key) = self.no_conversion_slot(class_id, name, version);
        if slot.get() == key {
            return true;
        }
        let fid = |class: ClassId, m: IdentId| {
            self.lookup_method(class, m, RefinementSetId::EMPTY, version)
                .and_then(|e| e.func_id())
        };
        let builtin = |m: IdentId, owner: ClassId| match fid(class_id, m) {
            None => true,
            f => f == fid(owner, m),
        };
        let holds = fid(class_id, name).is_none()
            && builtin(IdentId::RESPOND_TO_, OBJECT_CLASS)
            && builtin(IdentId::RESPOND_TO_MISSING_, OBJECT_CLASS)
            && builtin(IdentId::METHOD_MISSING, BASIC_OBJECT_CLASS);
        if holds {
            slot.set(key);
        }
        holds
    }

    /// The four method resolutions [`Self::no_conversion`] answers from,
    /// as they stand for `class_id`: `name` itself, then `respond_to?`,
    /// `respond_to_missing?` and `method_missing`. Compiled code that
    /// folded a `true` records them (`JitContext::assume_no_conversion`),
    /// so the class-version salvage re-asks each and a later definition
    /// of any of the four retires the code.
    pub(crate) fn no_conversion_facts(
        &self,
        class_id: ClassId,
        name: IdentId,
        version: u32,
    ) -> [(IdentId, Option<FuncId>); 4] {
        [
            name,
            IdentId::RESPOND_TO_,
            IdentId::RESPOND_TO_MISSING_,
            IdentId::METHOD_MISSING,
        ]
        .map(|m| {
            let fid = self
                .lookup_method(class_id, m, RefinementSetId::EMPTY, version)
                .and_then(|e| e.func_id());
            (m, fid)
        })
    }

    /// [`Self::no_conversion`] as far as it is already known: `true`
    /// is that answer, `false` is "not decided yet".
    pub(crate) fn no_conversion_memoized(
        &self,
        class_id: ClassId,
        name: IdentId,
        version: u32,
    ) -> bool {
        let (slot, key) = self.no_conversion_slot(class_id, name, version);
        slot.get() == key
    }

    fn no_conversion_slot(
        &self,
        class_id: ClassId,
        name: IdentId,
        version: u32,
    ) -> (&std::cell::Cell<(u32, u32, u32)>, (u32, u32, u32)) {
        let key = (class_id.u32(), name.get(), version);
        let slot = (key.0.wrapping_mul(31) ^ key.1) as usize & (Self::NO_CONVERSION_SLOTS - 1);
        (&self.well_known.no_conversion_memo[slot], key)
    }

    ///
    /// `class_id` (its whole ancestor chain) defines no `to_str`.
    ///
    /// Memoized per class_version on the ClassInfo, so hot coercion checks
    /// (e.g. the reverse-dispatch test in `String#==` against a nil rhs)
    /// cost a load + compare instead of a method-table probe. Defining
    /// `to_str` later bumps class_version, which invalidates the memo.
    ///
    /// `version` must be the current class_version; it is taken as a
    /// parameter because `Globals::class_version()` borrows the CODEGEN
    /// RefCell, which is unavailable when this is called from JIT
    /// compilation (use `JitContext::class_version()` there).
    ///
    pub(crate) fn no_to_str(&self, class_id: ClassId, version: u32) -> bool {
        if self[class_id].no_to_str_at() == Some(version) {
            return true;
        }
        // The JIT hands over the abstract state's class, which may be one
        // of the synthetic tags (no module to walk): BOOL stands for a
        // slot that is `true` or `false`, BIGNUM for a heap Integer.
        // Anything else without a module is unknown — answer "may have
        // `to_str`" so the caller takes the generic path.
        if class_id == BOOL_CLASS {
            return self.no_to_str(TRUE_CLASS, version) && self.no_to_str(FALSE_CLASS, version);
        }
        if class_id == BIGNUM_CLASS {
            return self.no_to_str(INTEGER_CLASS, version);
        }
        if self[class_id].try_get_module().is_none() {
            return false;
        }
        // Resolve via the uncached ancestor walk rather than
        // `method_cache`: this runs at most once per class per
        // class_version (the memo covers repeats), and it must also be
        // callable from JIT compilation, where the global cache's RefCell
        // may already be borrowed.
        if self
            .search_method_by_class_id(class_id, IdentId::TO_STR)
            .is_none()
        {
            self[class_id].set_no_to_str_at(version);
            true
        } else {
            false
        }
    }

    pub(crate) fn set_default_neq(&mut self, fid: FuncId) {
        self.well_known.default_neq = Some(fid);
    }

    /// The builtin `BasicObject#!=`: what `!=` resolves to for a class
    /// that has none of its own.
    pub(crate) fn default_neq(&self) -> Option<FuncId> {
        self.well_known.default_neq
    }

    pub(crate) fn set_symbol_eq_fid(&mut self, fid: FuncId) {
        self.well_known.symbol_eq_fid = Some(fid);
    }

    pub(crate) fn set_symbol_to_proc_fid(&mut self, fid: FuncId) {
        self.well_known.symbol_to_proc_fid = Some(fid);
    }

    /// The builtin `Symbol#to_proc`.
    pub(crate) fn symbol_to_proc_fid(&self) -> Option<FuncId> {
        self.well_known.symbol_to_proc_fid
    }

    /// Whether `Symbol#to_proc` still resolves to the builtin, so that a
    /// `&:sym` block argument may pass the bare Symbol (CRuby's
    /// `rb_method_basic_definition_p(rb_cSymbol, idTo_proc)` in
    /// `vm_caller_setup_arg_block`). A refinement of `Symbol#to_proc` does
    /// not count, as in CRuby: the method table is asked without one.
    /// Memoized per class version: *version* is the VM's current one.
    pub(crate) fn symbol_to_proc_is_builtin(&self, version: u32) -> bool {
        let (memo_version, answer) = self.well_known.symbol_to_proc_memo.get();
        if memo_version == version {
            return answer;
        }
        let answer = self
            .lookup_method(
                SYMBOL_CLASS,
                IdentId::TO_PROC,
                RefinementSetId::EMPTY,
                version,
            )
            .and_then(|entry| entry.func_id())
            == self.well_known.symbol_to_proc_fid;
        self.well_known.symbol_to_proc_memo.set((version, answer));
        answer
    }

    /// Whether *fid* is one of the builtin `==`s that answer by comparing
    /// the two words — `BasicObject#==` (object identity) and `Symbol#==`
    /// (a Symbol is an immediate, equal only to itself). `a != b` through
    /// the default `!=` is then a compare of the words too, which is what
    /// the JIT emits for it (`builtins::object::object_ne`).
    pub(crate) fn is_identity_eq(&self, fid: FuncId) -> bool {
        Some(fid) == self.well_known.identity_eq_fid || Some(fid) == self.well_known.symbol_eq_fid
    }

    /// Record the FuncIds of the default `initialize_copy` /
    /// `initialize_dup` / `initialize_clone` builtins (see
    /// `uses_default_copy_hooks`).
    pub(crate) fn set_default_copy_hooks(&mut self, copy: FuncId, dup: FuncId, clone: FuncId) {
        self.well_known.default_copy_hooks = Some([copy, dup, clone]);
    }

    /// Record a builtin `initialize_copy` that fills the copy with what
    /// the shallow copy holds: its class's `replace` (Array's, String's,
    /// Hash's, Set's), or the members (Range's, Struct's, Data's).
    pub(crate) fn add_replacing_initialize_copy(&mut self, copy: FuncId) {
        let slot = self
            .well_known
            .replacing_initialize_copy
            .iter_mut()
            .find(|slot| slot.is_none())
            .expect("more `initialize_copy`s that fill the copy than there are slots");
        *slot = Some(copy);
    }

    /// Record `Data#initialize_copy`: it fills the copy as Struct's
    /// does, and freezes it.
    pub(crate) fn set_data_initialize_copy(&mut self, copy: FuncId) {
        self.add_replacing_initialize_copy(copy);
        self.well_known.data_initialize_copy = Some(copy);
    }

    ///
    /// `class_id` (its whole ancestor chain) uses the *default*
    /// `initialize_copy` / `initialize_dup` / `initialize_clone` builtins,
    /// i.e. none of them is user-overridden. When true, `Kernel#dup` /
    /// `#clone` can return the raw shallow copy without dispatching the
    /// (no-op) copy hook — a hot-path win for `String#dup` and friends.
    ///
    /// The builtin `Array#initialize_copy` counts as a default: it is
    /// `replace`, which leaves a shallow copy of its argument as it is.
    /// `Array#dup` / `#clone` ask this before copying without a hook.
    ///
    /// Memoized per class_version (same pattern as `no_to_str`): any
    /// method (re)definition bumps class_version and invalidates the memo.
    /// `version` must be the current class_version.
    ///
    #[inline]
    pub(crate) fn uses_default_copy_hooks(&self, class_id: ClassId, version: u32) -> bool {
        self[class_id].default_copy_at() == Some(version)
            || self.resolve_default_copy_hooks(class_id, version)
    }

    /// [`Self::uses_default_copy_hooks`], with what the hooks the copy is
    /// then made without would have done to it besides filling it:
    /// `Some(true)` when they would have frozen it, as
    /// `Data#initialize_copy` does.
    #[inline]
    pub(crate) fn default_copy_hooks(&self, class_id: ClassId, version: u32) -> Option<bool> {
        let info = &self[class_id];
        if info.default_copy_at() == Some(version)
            || self.resolve_default_copy_hooks(class_id, version)
        {
            Some(info.default_copy_freezes())
        } else {
            None
        }
    }

    /// [`Self::uses_default_copy_hooks`] past its memo.
    #[inline(never)]
    fn resolve_default_copy_hooks(&self, class_id: ClassId, version: u32) -> bool {
        let Some([copy, dup, clone]) = self.well_known.default_copy_hooks else {
            return false;
        };
        let [(_, copy_fid), (_, dup_fid), (_, clone_fid)] = self.copy_hook_facts(class_id, version);
        if (copy_fid == Some(copy)
            || (copy_fid.is_some()
                && self
                    .well_known
                    .replacing_initialize_copy
                    .contains(&copy_fid)))
            && dup_fid == Some(dup)
            && clone_fid == Some(clone)
        {
            let freezes = copy_fid == self.well_known.data_initialize_copy;
            self[class_id].set_default_copy_at(version, freezes);
            true
        } else {
            false
        }
    }

    /// The three method resolutions [`Self::uses_default_copy_hooks`]
    /// answers from, as they stand for `class_id`. Compiled code that
    /// copies without a hook on a `true` records them
    /// (`JitContext::assume_default_copy_hooks`), so the class-version
    /// salvage re-asks each and a later definition of a hook retires the
    /// code.
    pub(crate) fn copy_hook_facts(
        &self,
        class_id: ClassId,
        version: u32,
    ) -> [(IdentId, Option<FuncId>); 3] {
        [
            IdentId::INITIALIZE_COPY,
            IdentId::INITIALIZE_DUP,
            IdentId::INITIALIZE_CLONE,
        ]
        .map(|m| {
            let fid = self
                .lookup_method(class_id, m, RefinementSetId::EMPTY, version)
                .and_then(|e| e.func_id());
            (m, fid)
        })
    }

    pub(crate) fn init_yielder_slot(&mut self, name: IdentId) {
        self.well_known.yielder_proc = Some(self.get_ivar_id(YIELDER_CLASS, name));
    }

    pub(crate) fn yielder_slot(&self) -> Option<IvarId> {
        self.well_known.yielder_proc
    }

    /// Record the builtin iterators `Enumerator#with_index` / `#with_object`
    /// call directly rather than through their native adapter
    /// (`Enumerator#__direct_source`): `Array#each`, `Array#map` and
    /// `ArithmeticSequence#each`, in the order of `DirectSource` in
    /// `builtins/enumerator.rs`. Called once, when the Ruby core library
    /// has defined them, so that what a program defines later is not one.
    pub(crate) fn record_enum_direct_sources(&mut self) {
        self.well_known.enum_direct_sources = [
            (ARRAY_CLASS, "each"),
            (ARRAY_CLASS, "map"),
            (ARITHMETIC_SEQUENCE_CLASS, "each"),
        ]
        .map(|(class_id, name)| {
            self.search_method_by_class_id(class_id, IdentId::get_id(name))
                .and_then(|e| e.func_id())
        });
        self.well_known.range_each_fid = self
            .search_method_by_class_id(RANGE_CLASS, IdentId::EACH)
            .and_then(|e| e.func_id());
    }

    ///
    /// `each` on a Range of class *class_id* is still the builtin
    /// `Range#each`: not redefined in `Range`, nor overridden in a
    /// subclass, a singleton class or a module prepended to one of
    /// them.
    ///
    /// CRuby's `Range#to_a`, `#map`, `#first(n)`, `#count { }`, … are
    /// calls of `each` (most of them Enumerable's), so monoruby's own
    /// walks of the two endpoints stand for them only while this holds
    /// (#2694): another `each` may yield anything, and several values at
    /// a time. While the core library is still loading, its own
    /// definition is the builtin one.
    ///
    /// Memoized per class version for `Range` itself: *version* must be
    /// the current one.
    ///
    pub(crate) fn range_each_is_builtin(&self, class_id: ClassId, version: u32) -> bool {
        if class_id == RANGE_CLASS {
            let (memo_version, answer) = self.well_known.range_each_memo.get();
            if memo_version == version {
                return answer;
            }
        }
        let found = self
            .lookup_method(class_id, IdentId::EACH, RefinementSetId::EMPTY, version)
            .and_then(|e| e.func_id());
        let answer = self.is_builtin_range_each(found);
        if class_id == RANGE_CLASS {
            self.well_known.range_each_memo.set((version, answer));
        }
        answer
    }

    /// Whether *found*, what `each` resolved to on a Range, is the
    /// builtin `Range#each` (`range_each_is_builtin`, and the JIT's fold
    /// of it).
    pub(crate) fn is_builtin_range_each(&self, found: Option<FuncId>) -> bool {
        match self.well_known.range_each_fid {
            Some(builtin) => found == Some(builtin),
            None => true,
        }
    }

    /// The builtin `Array#each` (the first of
    /// `record_enum_direct_sources`).
    pub(crate) fn builtin_array_each(&self) -> Option<FuncId> {
        self.well_known.enum_direct_sources[0]
    }

    /// The builtin iterator recorded at `index`
    /// (`record_enum_direct_sources`).
    pub(crate) fn enum_direct_source(&self, index: usize) -> Option<FuncId> {
        self.well_known.enum_direct_sources[index]
    }

    /// Record what `to_s` resolves to on the classes an interpolation
    /// formats directly. Called once, when the builtins (the Rust ones and
    /// the Ruby core library) have finished defining themselves.
    pub(crate) fn record_builtin_to_s(&mut self) {
        self.record_proc_call();
        let resolved = TO_S_SHORTCUT_CLASSES.map(|class_id| {
            self.search_method_by_class_id(class_id, IdentId::TO_S)
                .and_then(|e| e.func_id())
        });
        self.well_known.builtin_to_s = Some(resolved);
        self.well_known.symbol_string_methods =
            Some(crate::builtins::symbol::SYMBOL_STRING_METHODS.map(|name| {
                self.search_method_by_class_id(STRING_CLASS, IdentId::get_id(name))
                    .and_then(|e| e.func_id())
            }));
    }

    /// String's builtin `which`, for a Symbol method to run on the
    /// symbol's name whatever `String#upcase` and the like have since
    /// become. `None` while the core library is still loading.
    pub(crate) fn symbol_string_method(
        &self,
        which: crate::builtins::symbol::SymStr,
    ) -> Option<FuncId> {
        self.well_known.symbol_string_methods?[which as usize]
    }

    ///
    /// The classes of `TO_S_SHORTCUT_CLASSES` on which `to_s` is still the
    /// builtin one, as a bit per class (`TO_S_ALL_BUILTIN` when nobody has
    /// touched any) — so `"#{v}"` may format a `v` of such a class itself
    /// instead of calling the method.
    ///
    /// This is the test CRuby's `objtostring` makes before its own
    /// shortcuts (`vm_objtostring`: the method entry found for the
    /// receiver's class is `rb_int_to_s`, `rb_nil_to_s`, … ), widened to
    /// the classes monoruby formats directly: a `def to_s` in the class, a
    /// module prepended to it, an `undef_method` or a `remove_method` all
    /// make the lookup answer something else, and the interpolation then
    /// dispatches.
    ///
    /// Memoized per class_version (same pattern as `no_to_str`, kept here
    /// rather than on the classes so one compare answers for all of
    /// them): an interpolation asks once, and the common case is a load
    /// and a compare. `version` must be the current class_version.
    ///
    #[inline]
    pub(crate) fn to_s_builtin_classes(&self, version: u32) -> u8 {
        let memo = self.well_known.to_s_builtin_at.get();
        if memo >> 8 == version as u64 {
            memo as u8
        } else {
            self.resolve_to_s_builtin_classes(version)
        }
    }

    /// `to_s_builtin_classes(version) == TO_S_ALL_BUILTIN`, which is what
    /// every interpolation asks first.
    #[inline]
    pub(crate) fn to_s_all_builtin(&self, version: u32) -> bool {
        self.well_known.to_s_builtin_at.get() == to_s_memo(version, TO_S_ALL_BUILTIN)
            || self.resolve_to_s_builtin_classes(version) == TO_S_ALL_BUILTIN
    }

    #[cold]
    #[inline(never)]
    fn resolve_to_s_builtin_classes(&self, version: u32) -> u8 {
        let Some(builtin) = self.well_known.builtin_to_s else {
            return TO_S_ALL_BUILTIN;
        };
        let mut classes = 0;
        for (i, class_id) in TO_S_SHORTCUT_CLASSES.into_iter().enumerate() {
            let found = self
                .lookup_method(class_id, IdentId::TO_S, RefinementSetId::EMPTY, version)
                .and_then(|e| e.func_id());
            if found.is_some() && found == builtin[i] {
                classes |= 1 << i;
            }
        }
        self.well_known
            .to_s_builtin_at
            .set(to_s_memo(version, classes));
        classes
    }

    ///
    /// `to_s` on `class_id` is still the builtin one
    /// (`to_s_builtin_classes`). A class that never had a shortcut is not
    /// builtin in this sense — nor is a singleton class of a Complex or a
    /// Rational.
    ///
    pub(crate) fn to_s_is_builtin(&self, class_id: ClassId, version: u32) -> bool {
        // The Bignum tag is a representation, not a method namespace.
        let class_id = if class_id == BIGNUM_CLASS {
            INTEGER_CLASS
        } else {
            class_id
        };
        match TO_S_SHORTCUT_CLASSES.iter().position(|c| *c == class_id) {
            Some(i) => self.to_s_builtin_classes(version) & (1 << i) != 0,
            None => false,
        }
    }

    ///
    /// Resolve `=~` on `class_id`, memoized per class_version (same
    /// pattern as `no_to_str`: the uncached ancestor walk runs at most
    /// once per class per class_version and is callable during JIT
    /// compilation, where the global cache's RefCell may be borrowed).
    /// `None` when the class (chain) defines no `=~`.
    ///
    pub(crate) fn match_method(&self, class_id: ClassId, version: u32) -> Option<FuncId> {
        if let Some((v, fid)) = self[class_id].match_method_at()
            && v == version
        {
            return Some(fid);
        }
        let fid = self
            .search_method_by_class_id(class_id, IdentId::_MATCH)?
            .func_id()?;
        self[class_id].set_match_method_at(version, fid);
        Some(fid)
    }

    ///
    /// `class_id#==` as C code calling it with `rb_funcall` finds it — no
    /// refinement, no visibility — memoized per class_version on the
    /// ClassInfo. `None`: the class has none (`undef_method :==`).
    ///
    #[inline]
    pub(crate) fn funcall_eq_entry(&self, class_id: ClassId, version: u32) -> Option<FuncallEq> {
        if let Some((v, eq)) = self[class_id].eq_method_at()
            && v == version
        {
            return Some(eq);
        }
        self.resolve_funcall_eq(class_id, version)
    }

    #[cold]
    #[inline(never)]
    fn resolve_funcall_eq(&self, class_id: ClassId, version: u32) -> Option<FuncallEq> {
        let entry = self.search_method_by_class_id(class_id, IdentId::_EQ)?;
        let func_id = entry.func_id()?;
        let eq = FuncallEq {
            func_id,
            native: self.native_unary_entry(func_id),
            public: entry.visibility() == Visibility::Public,
        };
        self[class_id].set_eq_method_at(version, eq);
        Some(eq)
    }

    /// The `FuncId` of [`Self::funcall_eq_entry`].
    pub(crate) fn funcall_eq(&self, class_id: ClassId, version: u32) -> Option<FuncId> {
        Some(self.funcall_eq_entry(class_id, version)?.func_id)
    }

    ///
    /// `func_id` as something a native method taking one argument can run
    /// in its own frame (`Lfp::become_frame_of`): a native method of
    /// exactly one required argument. Its frame is laid out as the
    /// caller's is, so only the `Meta` differs.
    ///
    fn native_unary_entry(&self, func_id: FuncId) -> Option<(Meta, BuiltinFn)> {
        let info = &self[func_id];
        let FuncKind::Builtin { abs_address } = info.kind else {
            return None;
        };
        let meta = info.meta();
        if !meta.is_simple() || info.req_num() != 1 {
            return None;
        }
        // SAFETY: `abs_address` of a `FuncKind::Builtin` was stored from a
        // `BuiltinFn` (`FuncInfo::new_native`).
        let func = unsafe { std::mem::transmute::<u64, BuiltinFn>(abs_address) };
        Some((meta, func))
    }

    ///
    /// `!=` on `class_id` resolves to a basic op (`String#!=` or the
    /// default `BasicObject#!=`), i.e. `a != b` may be computed as
    /// `!(a == b)` without dispatching `!=`. Memoized per class_version.
    ///
    /// Returns `None` when basic; otherwise the custom entry the caller
    /// must dispatch.
    ///
    pub(crate) fn custom_neq(&self, class_id: ClassId, version: u32) -> Option<MethodTableEntry> {
        if self[class_id].neq_basic_at() == Some(version) {
            return None;
        }
        // Uncached walk for the same reason as `no_to_str`. `!=` is the
        // default when it resolves to `BasicObject#!=` itself — the only
        // `!=` the builtins define, as in CRuby — and anyone may call it.
        match self.search_method_by_class_id(class_id, IdentId::_NEQ) {
            Some(entry)
                if entry.func_id().is_some()
                    && entry.func_id() == self.well_known.default_neq
                    && entry.visibility() == Visibility::Public =>
            {
                self[class_id].set_neq_basic_at(version);
                None
            }
            Some(entry) => Some(entry),
            None => None,
        }
    }
}
