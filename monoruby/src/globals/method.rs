use super::*;

/// How a builtin is bound to the class it is defined on.
#[derive(Clone, Copy, PartialEq, Eq)]
enum BuiltinBinding {
    /// An instance method of the class.
    Method,
    /// A method of the class's metaclass (`def self.m`).
    ClassMethod,
    /// `module_function`: a private instance method plus a public
    /// method of the metaclass, both the same `FuncId`.
    ModuleFunction,
}

/// What kind of native function a builtin's body is.
#[derive(Clone, Copy, PartialEq, Eq)]
enum BuiltinKind {
    Plain,
    /// A basic operation (`Integer#+` …): its redefinition evicts the
    /// code that inlined it (`doc/bop_redefinition.md`).
    BasicOp,
    /// A body with side effects on the caller's frame (`Effect`).
    Effect(Effect),
    /// Any number of positionals in fixed slots, an overflow boxed
    /// (`Lfp::variadic_args`), so a call builds no rest Array.
    Variadic,
}

///
/// One builtin method: its name and aliases, its Rust body, its
/// parameters, how it is bound and what the JIT knows about it.
/// [`Globals::define_builtin`] registers it.
///
/// ```ignore
/// globals.define_builtin(ARRAY_CLASS, builtin("shift", shift, 0).max(1));
/// globals.define_builtin(
///     ARRAY_CLASS,
///     builtin("[]", index, 1).max(2).aliases(&["slice"]).inline(inline_gen2!(array_index)),
/// );
/// ```
///
pub(crate) struct BuiltinDef<'a> {
    name: &'a str,
    address: BuiltinFn,
    aliases: &'a [&'a str],
    min: usize,
    max: usize,
    rest: bool,
    kw: &'a [&'a str],
    kw_rest: bool,
    visi: Visibility,
    binding: BuiltinBinding,
    kind: BuiltinKind,
    /// Whether the positionals past the arity sit in fixed slots
    /// ([`BuiltinKind::Variadic`]); kept apart from `kind` so that a
    /// variadic body can have an effect as well (`instance_exec`).
    variadic: bool,
    inline: Option<inline::InlineFuncInfo>,
    any_receiver: bool,
    serves: Option<&'a str>,
    /// A function this platform does not have: see
    /// [`BuiltinDef::not_implemented`].
    not_implemented: bool,
}

///
/// A builtin method *name* whose body is *address*, taking exactly
/// *arity* positional arguments; the [`BuiltinDef`] methods change the
/// rest.
///
pub(crate) fn builtin(name: &str, address: BuiltinFn, arity: usize) -> BuiltinDef<'_> {
    BuiltinDef {
        name,
        address,
        aliases: &[],
        min: arity,
        max: arity,
        rest: false,
        kw: &[],
        kw_rest: false,
        visi: Visibility::Public,
        binding: BuiltinBinding::Method,
        kind: BuiltinKind::Plain,
        variadic: false,
        inline: None,
        any_receiver: false,
        serves: None,
        not_implemented: false,
    }
}

///
/// The parameters a `#[monoruby_builtin]` body declares as arguments of
/// its own (`width: i64, pad: Option<Value>`, `#[rest] args: Array`,
/// `#[kw] exception: Option<Value>`), with the function they belong to.
/// The macro generates one as `<NAME>_SIG` next to the function, so the
/// registered parameters and the ones the body reads cannot disagree:
///
/// ```ignore
/// #[monoruby_builtin]
/// fn ljust(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr,
///          width: i64, pad: Option<Value>) -> Result<Value> { .. }
///
/// globals.define_builtin(STRING_CLASS, builtin_sig("ljust", LJUST_SIG));
/// ```
///
#[derive(Clone, Copy)]
pub(crate) struct BuiltinSig {
    pub address: BuiltinFn,
    pub min: usize,
    pub max: usize,
    pub rest: bool,
    pub kw: &'static [&'static str],
    pub kw_rest: bool,
    pub variadic: bool,
}

///
/// A builtin method *name* whose body and parameters are *sig*, the
/// constant `#[monoruby_builtin]` generated for a body that declares its
/// arguments; the [`BuiltinDef`] methods change the rest.
///
pub(crate) fn builtin_sig(name: &str, sig: BuiltinSig) -> BuiltinDef<'_> {
    let def = BuiltinDef {
        max: sig.max,
        rest: sig.rest,
        kw: sig.kw,
        kw_rest: sig.kw_rest,
        ..builtin(name, sig.address, sig.min)
    };
    if sig.variadic { def.variadic() } else { def }
}

impl<'a> BuiltinDef<'a> {
    /// Up to *max* positionals: those past the arity are optional.
    pub(crate) fn max(mut self, max: usize) -> Self {
        self.max = max;
        self
    }

    /// A rest parameter (`*args`) after the positionals.
    pub(crate) fn rest(mut self) -> Self {
        self.rest = true;
        self
    }

    /// Keyword parameters, all optional.
    pub(crate) fn kw(mut self, kw: &'a [&'a str]) -> Self {
        self.kw = kw;
        self
    }

    /// A keyword rest parameter (`**kw`).
    pub(crate) fn kw_rest(mut self) -> Self {
        self.kw_rest = true;
        self
    }

    /// More names bound to the same `FuncId`. These are not aliases in
    /// the `rb_define_alias` sense ([`Globals::define_builtin_alias`]):
    /// `Method#==` holds between them, but each names itself.
    pub(crate) fn aliases(mut self, aliases: &'a [&'a str]) -> Self {
        self.aliases = aliases;
        self
    }

    pub(crate) fn private(mut self) -> Self {
        self.visi = Visibility::Private;
        self
    }

    /// A method of the class's metaclass.
    pub(crate) fn class_method(mut self) -> Self {
        self.binding = BuiltinBinding::ClassMethod;
        self
    }

    /// A `module_function`: private instance method and public
    /// metaclass method in one.
    pub(crate) fn module_function(mut self) -> Self {
        self.binding = BuiltinBinding::ModuleFunction;
        self
    }

    /// A basic operation (see [`BuiltinKind::BasicOp`]).
    /// The native half of the method *method* that `builtins/*.rb` defines
    /// on the same class, which calls it with its own arguments for the
    /// calls it does not handle in Ruby (`Store::native_serves`).
    pub(crate) fn serves(mut self, method: &'a str) -> Self {
        self.serves = Some(method);
        self
    }

    /// A function this platform does not have (CRuby's
    /// `rb_f_notimplement`). The body raises NotImplementedError;
    /// `respond_to?` and `method_defined?` answer false for the method,
    /// and its arity is 0 whatever the definition says.
    pub(crate) fn not_implemented(mut self) -> Self {
        self.not_implemented = true;
        self
    }

    pub(crate) fn basic_op(mut self) -> Self {
        self.kind = BuiltinKind::BasicOp;
        self
    }

    pub(crate) fn effect(mut self, effect: Effect) -> Self {
        self.kind = BuiltinKind::Effect(effect);
        self
    }

    /// Any number of positionals past the arity, without a rest Array
    /// (see [`BuiltinKind::Variadic`]).
    pub(crate) fn variadic(mut self) -> Self {
        self.max = crate::executor::frame::VARIADIC_CAP;
        self.rest = true;
        self.variadic = true;
        if self.kind == BuiltinKind::Plain {
            self.kind = BuiltinKind::Variadic;
        }
        self
    }

    /// A generator the JIT inlines in place of a call.
    pub(crate) fn inline(self, inline_gen: Box<InlineGen>) -> Self {
        self.with_inline(inline::InlineFuncInfo::new_inline_gen(inline_gen))
    }

    ///
    /// The generator given to [`Self::inline`] also answers when called
    /// with no receiver class for a receiver about which nothing is known
    /// but that it resolves the name to this method: it reads the
    /// receiver's `Value` through tests that hold for every class and
    /// representation (a heap `Integer` included), or hands it to a
    /// helper that does. Such a generator may fire in the residual of a
    /// receiver dispatch, on the target its admission test found at run
    /// time (`JitContext::residual_arm`).
    ///
    pub(crate) fn any_receiver(mut self) -> Self {
        self.any_receiver = true;
        self
    }

    /// A unary-operator generator (see [`InlineGenUnary`]).
    pub(crate) fn inline_unary(self, inline_gen: Box<InlineGenUnary>) -> Self {
        self.with_inline(inline::InlineFuncInfo::new_inline_gen_unary(inline_gen))
    }

    /// A binary-operator generator (see [`InlineGenBinary`]).
    pub(crate) fn inline_binary(self, inline_gen: Box<InlineGenBinary>) -> Self {
        self.with_inline(inline::InlineFuncInfo::new_inline_gen_binary(inline_gen))
    }

    /// The JIT calls *f* on an unboxed Float.
    pub(crate) fn inline_cfunc_f_f(self, f: unsafe extern "C" fn(f64) -> f64) -> Self {
        self.with_inline(inline::InlineFuncInfo::new_cfunc_f_f(f))
    }

    /// The JIT calls *f* on two unboxed Floats.
    pub(crate) fn inline_cfunc_ff_f(self, f: extern "C" fn(f64, f64) -> f64) -> Self {
        self.with_inline(inline::InlineFuncInfo::new_cfunc_ff_f(f))
    }

    fn with_inline(mut self, info: inline::InlineFuncInfo) -> Self {
        self.inline = Some(info);
        self
    }
}

// Define builtin functions.

impl Globals {
    ///
    /// Give builtins of *class_id* the private names (`__size` for `size`)
    /// that the methods of builtins/*.rb call them by.
    ///
    /// CRuby's own methods read the object (`RHASH_SIZE`, `RANGE_BEG`) or
    /// call a C function, and are not touched by what a program or a
    /// subclass defines as `size` or `begin`; a method written in Ruby
    /// that called `size` would be (#3186). The name leads to the same
    /// `FuncId`, hence to the same inline code: what tells the builtins
    /// apart is that and never the name.
    ///
    pub(crate) fn add_internal_names(&mut self, class_id: ClassId, names: &[(&str, FuncId)]) {
        for (name, func_id) in names {
            self.add_method(
                class_id,
                IdentId::get_id(name),
                *func_id,
                Visibility::Private,
            );
        }
    }

    ///
    /// Register the builtin *def* on *class_id* and return its `FuncId`.
    ///
    pub(crate) fn define_builtin(&mut self, class_id: ClassId, def: BuiltinDef) -> FuncId {
        let BuiltinDef {
            name,
            address,
            aliases,
            min,
            max,
            rest,
            kw,
            kw_rest,
            visi,
            binding,
            kind,
            variadic,
            inline,
            any_receiver,
            serves,
            not_implemented,
        } = def;
        let func_id = match kind {
            BuiltinKind::Plain | BuiltinKind::Variadic => self
                .store
                .new_builtin_func(name, address, min, max, rest, kw, kw_rest),
            BuiltinKind::BasicOp => {
                assert!(
                    kw.is_empty() && !kw_rest,
                    "{name}: a basic op takes no keywords"
                );
                self.store
                    .new_basic_op(name.to_string(), address, min, max, rest)
            }
            BuiltinKind::Effect(effect) => self.store.new_builtin_func_with_effect(
                name.to_string(),
                address,
                min,
                max,
                rest,
                kw,
                kw_rest,
                effect,
            ),
        };
        if not_implemented {
            self.store[func_id].set_not_implemented();
        }
        match binding {
            BuiltinBinding::Method | BuiltinBinding::ClassMethod => {
                let class_id = if binding == BuiltinBinding::ClassMethod {
                    self.store.get_metaclass(class_id).id()
                } else {
                    class_id
                };
                self.gen_wrapper(func_id);
                let method_name = IdentId::get_id(name);
                // The methods Ruby makes private whatever the definition
                // says (`initialize` and its copy hooks,
                // `respond_to_missing?`), so that
                // `NameError.instance_methods(false)` does not list them.
                let own_visi = if is_always_private_method(method_name) {
                    Visibility::Private
                } else {
                    visi
                };
                self.add_method(class_id, method_name, func_id, own_visi);
                for alias in aliases {
                    self.add_method(class_id, IdentId::get_id(alias), func_id, visi);
                }
            }
            BuiltinBinding::ModuleFunction => {
                self.new_builtin_module_fn(class_id, name, func_id);
                for alias in aliases {
                    self.new_builtin_module_fn(class_id, alias, func_id);
                }
            }
        }
        if variadic {
            self.store[func_id].set_native_variadic();
        }
        if let Some(info) = inline {
            self.store.inline_info.add_inline(func_id, info);
            if any_receiver {
                let names = std::iter::once(&name).chain(aliases);
                self.store.inline_info.set_any_receiver(
                    func_id,
                    address,
                    names.map(|name| IdentId::get_id(name)),
                );
            }
        }
        if let Some(method) = serves {
            self.store
                .set_native_serves(func_id, IdentId::get_id(method));
        }
        func_id
    }

    /// [`Self::define_builtin`] on the singleton class of *obj*.
    pub(crate) fn define_builtin_singleton(&mut self, obj: Value, def: BuiltinDef) -> FuncId {
        let class_id = self.store.get_singleton(obj).unwrap().id();
        self.define_builtin(class_id, def)
    }

    /// `define_builtin(class_id, builtin(name, address, arity))`.
    pub(crate) fn define_builtin_func(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
        arity: usize,
    ) -> FuncId {
        self.define_builtin(class_id, builtin(name, address, arity))
    }

    /// `define_builtin(class_id, builtin(name, address, arity).class_method())`.
    pub(crate) fn define_builtin_class_func(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
        arity: usize,
    ) -> FuncId {
        self.define_builtin(class_id, builtin(name, address, arity).class_method())
    }

    /// `define_builtin(class_id, builtin(name, address, arity).module_function())`.
    pub(crate) fn define_builtin_module_func(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
        arity: usize,
    ) -> FuncId {
        self.define_builtin(class_id, builtin(name, address, arity).module_function())
    }

    /// A native function in no method table: callable only by whoever
    /// holds the returned `FuncId`. *name* is what backtraces call it.
    pub(crate) fn define_unbound_builtin_func_with_kw(
        &mut self,
        name: &str,
        address: BuiltinFn,
        min: usize,
        max: usize,
        rest: bool,
        kw: &[&str],
        kw_rest: bool,
    ) -> FuncId {
        let func_id = self
            .store
            .new_builtin_func(name, address, min, max, rest, kw, kw_rest);
        self.gen_wrapper(func_id);
        func_id
    }

    /// CRuby's `rb_define_alias`: *new* names the method *old* of
    /// *class_id* as an alias of it, so `original_name` (and the name an
    /// Enumerator made through it records) is *old*'s (#2282). A builtin
    /// CRuby defines under a second name with `rb_define_method` instead is
    /// a name given by [`BuiltinDef::aliases`], which names itself.
    pub(crate) fn define_builtin_alias(&mut self, class_id: ClassId, new: &str, old: &str) {
        self.alias_method_for_class(class_id, IdentId::get_id(new), IdentId::get_id(old), false)
            .unwrap_or_else(|_| panic!("define_builtin_alias: no method {old}"));
    }

    /// Bind an additional name to an already-defined module function so
    /// the two share one `FuncId` (a true alias, as CRuby's
    /// `Marshal.restore`/`Marshal.load` are). The singleton method is an
    /// alias ([`Self::define_builtin_alias`]), whose `original_name` is the
    /// function's; CRuby defines no private instance method of either
    /// name, so that side keeps its own.
    pub(crate) fn define_builtin_module_func_alias(
        &mut self,
        class_id: ClassId,
        name: &str,
        func_id: FuncId,
    ) -> FuncId {
        let old = self.store[func_id].name().unwrap().get_name();
        self.add_method(
            class_id,
            IdentId::get_id(name),
            func_id,
            Visibility::Private,
        );
        let meta = self.store.get_metaclass(class_id).id();
        self.define_builtin_alias(meta, name, &old);
        func_id
    }

    fn new_builtin_module_fn(&mut self, class_id: ClassId, name: &str, func_id: FuncId) -> FuncId {
        let method_name = IdentId::get_id(name);
        self.gen_wrapper(func_id);
        self.add_method(class_id, method_name, func_id, Visibility::Private);
        let class_id = self.store.get_metaclass(class_id).id();
        self.add_method(class_id, method_name, func_id, Visibility::Public);
        func_id
    }

    /// A native body that is entered only by its `FuncId` — a `Proc`
    /// body or an Enumerator adapter — and so is deliberately **not**
    /// a method of any class. Registering these on `Object` under the
    /// empty name let `Object.new.send("")` call one with no
    /// arguments and abort the process (#1621).
    pub(crate) fn define_anonymous_builtin(
        &mut self,
        address: BuiltinFn,
        min: usize,
        max: usize,
        rest: bool,
        kw: &[&str],
        kw_rest: bool,
    ) -> FuncId {
        let func_id = self
            .store
            .new_builtin_func("", address, min, max, rest, kw, kw_rest);
        self.gen_wrapper(func_id);
        func_id
    }

    /// A native function that is entered by its `FuncId` only, like
    /// [`Self::define_anonymous_builtin`]'s, whose frame reads as the
    /// method *name* of *owner* in a backtrace: it takes no argument.
    pub(crate) fn define_frame_builtin(
        &mut self,
        owner: ClassId,
        name: &str,
        address: BuiltinFn,
    ) -> FuncId {
        let func_id = self
            .store
            .new_builtin_func(name, address, 0, 0, false, &[], false);
        self.gen_wrapper(func_id);
        self.store[func_id].set_owner_class(owner);
        func_id
    }

    /// The function of the method *name* of *class_id* that
    /// `define_method` makes of *proc*: strict about its arguments (no
    /// spread of a lone Array, ArgumentError on a wrong number), unlike
    /// the Proc.
    ///
    /// The block is told as well: a frame of the method has the block's
    /// `FuncId`. That has to be done before the method is added, since
    /// `method_added` can call it.
    pub(crate) fn define_proc_method(
        &mut self,
        proc: Proc,
        name: IdentId,
        class_id: ClassId,
    ) -> FuncId {
        let func_id = self.store.new_proc_method(proc);
        self.store[func_id].set_method_style();
        self.store[func_id].set_name(name);
        self.store.set_proc_method_body(proc.func_id());
        self.store[proc.func_id()].add_proc_method(name, class_id);
        // Before the wrapper: it counts the call when the block is covered.
        self.store.coverage.bmethod_counter(func_id, proc.func_id());
        self.gen_wrapper(func_id);
        func_id
    }

    /// [`define_attr_reader`](Self::define_attr_reader) over the instance
    /// variable *ivar_name*, whatever the method is called.
    pub(crate) fn define_attr_reader_of(
        &mut self,
        class_id: ClassId,
        method_name: IdentId,
        ivar_name: IdentId,
        visi: Visibility,
    ) -> (IdentId, FuncId) {
        let func_id = self.store.new_attr_reader(method_name, ivar_name);
        self.gen_wrapper(func_id);
        self.add_method(class_id, method_name, func_id, visi);
        (method_name, func_id)
    }

    /// [`define_attr_writer`](Self::define_attr_writer) over the instance
    /// variable *ivar_name*: the method is `method_name=`.
    pub(crate) fn define_attr_writer_of(
        &mut self,
        class_id: ClassId,
        method_name: IdentId,
        ivar_name: IdentId,
        visi: Visibility,
    ) -> (IdentId, FuncId) {
        let method_name = IdentId::add_assign_postfix(method_name);
        let func_id = self.store.new_attr_writer(method_name, ivar_name);
        self.gen_wrapper(func_id);
        self.add_method(class_id, method_name, func_id, visi);
        (method_name, func_id)
    }

    ///
    /// Define a `Struct` member reader (`s.x`) for *class_id*: a method
    /// named *member_name* that loads slot *slot_index* from the
    /// receiver's `StructInner`. The wrapper / JIT inline expand this
    /// into a direct memory load -- no name lookup, no `member_slot_
    /// index` walk -- once the receiver class has been guarded.
    ///
    pub(crate) fn define_struct_reader(
        &mut self,
        class_id: ClassId,
        member_name: IdentId,
        slot_index: u16,
        inline: bool,
        visi: Visibility,
    ) -> IdentId {
        let func_id = self
            .store
            .new_struct_reader(member_name, slot_index, inline);
        self.gen_wrapper(func_id);
        self.add_method(class_id, member_name, func_id, visi);
        member_name
    }

    ///
    /// Define a `Struct` member writer (`s.x = v`) for *class_id*: a
    /// method named *member_name=* that stores into slot *slot_index*
    /// of the receiver's `StructInner`. `inline` is `true` when the
    /// class fits within `STRUCT_INLINE_SLOTS` members (so the slot
    /// vector is not heap-allocated).
    ///
    pub(crate) fn define_struct_writer(
        &mut self,
        class_id: ClassId,
        writer_name: IdentId,
        slot_index: u16,
        inline: bool,
        visi: Visibility,
    ) -> IdentId {
        let func_id = self
            .store
            .new_struct_writer(writer_name, slot_index, inline);
        self.gen_wrapper(func_id);
        self.add_method(class_id, writer_name, func_id, visi);
        writer_name
    }

    ///
    /// Undefine the instance method *method* of class *class_id*.
    ///
    pub(crate) fn undef_method_for_class(
        &mut self,
        class_id: ClassId,
        method: IdentId,
    ) -> Result<()> {
        // `rb_undef` searches the module's own ancestry: a module cannot
        // undefine `to_s`, which it has not got (#1966).
        // A visibility shadow found first counts as the method (#2391).
        if self
            .store
            .find_instance_method(class_id, method, RefinementSetId::EMPTY)
            .is_err()
            && !self
                .store
                .classes
                .module_has_visibility_shadow(self.store.classes.get_module(class_id), method)
        {
            return Err(MonorubyErr::undef_method_name_error(
                &self.store,
                method,
                class_id,
            ));
        }
        self.add_empty_method(class_id, method, Visibility::Undefined);
        Ok(())
    }

    ///
    /// Give alias *new_name* to the instance method *old_name* of class *class_id*.
    ///
    /// *twin*: the core's stand-in for a method CRuby defines in C with
    /// `rb_define_method` under each of two names, rather than with
    /// `rb_define_alias`. That is a method of its own, whose original name
    /// is its own (`[].method(:collect).original_name` is `:collect`, and
    /// the Enumerator `[].collect` makes records `collect`), where an
    /// alias shares the original's definition and its name (#2035).
    ///
    pub(crate) fn alias_method_for_class(
        &mut self,
        class_id: ClassId,
        new_name: IdentId,
        old_name: IdentId,
        twin: bool,
    ) -> Result<()> {
        // Inside a refinement, `alias new old` names the *refined
        // class's* method: the refinement module itself only holds what
        // the `refine` block has defined so far.
        let Some(source) = self.store.method_for_body(class_id, old_name) else {
            return Err(MonorubyErr::method_name_error(
                &self.store,
                old_name,
                class_id,
                None,
            ));
        };
        let source_class = match self.store[class_id].refined_class() {
            Some(refined) if !self.store.defines(class_id, old_name) => refined,
            _ => class_id,
        };
        // The alias inherits the *source* method's original definition
        // name, so chained aliases all report the root: `Method#name`
        // is the alias, `#original_name` the original.
        let original_name = if twin {
            new_name
        } else {
            source.original_name()
        };
        // Special "always-private" method names: aliasing TO one of these
        // forces the alias to be private regardless of the source method's
        // visibility, matching CRuby's `rb_method_entry_make`/`rb_alias`.
        let forced_visibility = if is_always_private_method(new_name) {
            Visibility::Private
        } else {
            source.visibility()
        };
        // Not found by the walk only where `method_for_body`
        // answered from outside the chain; the alias then stands for
        // itself.
        let alias_of = self
            .store
            .definition_class(source_class, old_name)
            .unwrap_or(class_id);
        self.add_method_with_original(
            class_id,
            new_name,
            source.func_id().unwrap(),
            forced_visibility,
            original_name,
            Some(alias_of),
        );
        Ok(())
    }
}

/// CRuby treats certain method names as implicitly private regardless of
/// what visibility is requested when defining or aliasing them: object
/// lifecycle hooks (`initialize`, `initialize_copy`, `initialize_clone`,
/// `initialize_dup`) and `respond_to_missing?`. The spec
/// `Module#alias_method "aliasing special methods keeps … private"`
/// exercises this for the alias path.
pub(crate) fn is_always_private_method(name: IdentId) -> bool {
    name == IdentId::INITIALIZE
        || name == IdentId::INITIALIZE_COPY
        || name == IdentId::INITIALIZE_CLONE
        || name == IdentId::INITIALIZE_DUP
        || name == IdentId::RESPOND_TO_MISSING_
}
