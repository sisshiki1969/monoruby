use super::*;

// Define builtin functions.

impl Globals {
    fn new_builtin_fn(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
        visi: Visibility,
        min: usize,
        max: usize,
        rest: bool,
        kw: &[&str],
        kw_rest: bool,
    ) -> FuncId {
        let func_id = self
            .store
            .new_builtin_func(name, address, min, max, rest, kw, kw_rest);
        let method_name = IdentId::get_id(name);
        self.gen_wrapper(func_id);
        // The methods Ruby makes private whatever the definition says
        // (`rb_scope_visibility_test` aside: `initialize` and its copy
        // hooks, `respond_to_missing?`), so that
        // `NameError.instance_methods(false)` does not list them.
        let visi = match name {
            "initialize"
            | "initialize_copy"
            | "initialize_clone"
            | "initialize_dup"
            | "respond_to_missing?" => Visibility::Private,
            _ => visi,
        };
        self.add_method(class_id, method_name, func_id, visi);
        func_id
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

    fn new_builtin_fn_rest(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
        visi: Visibility,
    ) -> FuncId {
        self.new_builtin_fn(class_id, name, address, visi, 0, 0, true, &[], false)
    }

    fn new_basic_op(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
        visi: Visibility,
        min: usize,
        max: usize,
        rest: bool,
    ) -> FuncId {
        let func_id = self
            .store
            .new_basic_op(name.to_string(), address, min, max, rest);
        let method_name = IdentId::get_id(name);
        self.gen_wrapper(func_id);
        self.add_method(class_id, method_name, func_id, visi);
        func_id
    }

    fn new_builtin_fn_with_effect(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
        visi: Visibility,
        min: usize,
        max: usize,
        rest: bool,
        effect: Effect,
    ) -> FuncId {
        let func_id = self.store.new_builtin_func_with_effect(
            name.to_string(),
            address,
            min,
            max,
            rest,
            effect,
        );
        let method_name = IdentId::get_id(name);
        self.gen_wrapper(func_id);
        self.add_method(class_id, method_name, func_id, visi);
        func_id
    }

    fn new_builtin_fns(
        &mut self,
        class_id: ClassId,
        name: &str,
        alias: &[&str],
        address: BuiltinFn,
        visi: Visibility,
        min: usize,
        max: usize,
        rest: bool,
        kw: &[&str],
        kw_rest: bool,
    ) -> FuncId {
        let fid = self.new_builtin_fn(class_id, name, address, visi, min, max, rest, kw, kw_rest);
        for alias in alias {
            self.add_method(class_id, IdentId::get_id(alias), fid, visi);
        }
        fid
    }

    fn new_builtin_fns_with_effect(
        &mut self,
        class_id: ClassId,
        name: &str,
        alias: &[&str],
        address: BuiltinFn,
        visi: Visibility,
        min: usize,
        max: usize,
        rest: bool,
        effect: Effect,
    ) -> FuncId {
        let fid =
            self.new_builtin_fn_with_effect(class_id, name, address, visi, min, max, rest, effect);
        for alias in alias {
            self.add_method(class_id, IdentId::get_id(alias), fid, visi);
        }
        fid
    }

    /// CRuby's `rb_define_alias`: *new* names the method *old* of
    /// *class_id* as an alias of it, so `original_name` (and the name an
    /// Enumerator made through it records) is *old*'s (#2282). A builtin
    /// CRuby defines under a second name with `rb_define_method` instead is
    /// an alias name of `define_builtin_funcs`, which names itself.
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

    pub(crate) fn define_builtin_func(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
        arg_num: usize,
    ) -> FuncId {
        self.new_builtin_fn(
            class_id,
            name,
            address,
            Visibility::Public,
            arg_num,
            arg_num,
            false,
            &[],
            false,
        )
    }

    pub(crate) fn define_private_builtin_func(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
        arg_num: usize,
    ) -> FuncId {
        self.new_builtin_fn(
            class_id,
            name,
            address,
            Visibility::Private,
            arg_num,
            arg_num,
            false,
            &[],
            false,
        )
    }

    pub(crate) fn define_basic_op(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
        arg_num: usize,
    ) -> FuncId {
        self.new_basic_op(
            class_id,
            name,
            address,
            Visibility::Public,
            arg_num,
            arg_num,
            false,
        )
    }

    pub(crate) fn define_builtin_funcs(
        &mut self,
        class_id: ClassId,
        name: &str,
        alias: &[&str],
        address: BuiltinFn,
        arg_num: usize,
    ) -> FuncId {
        self.define_builtin_funcs_with_kw(
            class_id,
            name,
            alias,
            address,
            arg_num,
            arg_num,
            false,
            &[],
            false,
        )
    }

    pub(crate) fn define_builtin_funcs_with_effect(
        &mut self,
        class_id: ClassId,
        name: &str,
        alias: &[&str],
        address: BuiltinFn,
        min: usize,
        max: usize,
        rest: bool,
        effect: Effect,
    ) -> FuncId {
        self.new_builtin_fns_with_effect(
            class_id,
            name,
            alias,
            address,
            Visibility::Public,
            min,
            max,
            rest,
            effect,
        )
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

    pub(crate) fn define_builtin_func_rest(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
    ) -> FuncId {
        self.define_builtin_funcs_with_kw(class_id, name, &[], address, 0, 0, true, &[], false)
    }

    pub(crate) fn define_builtin_funcs_rest(
        &mut self,
        class_id: ClassId,
        name: &str,
        alias: &[&str],
        address: BuiltinFn,
    ) -> FuncId {
        self.define_builtin_funcs_with_kw(class_id, name, alias, address, 0, 0, true, &[], false)
    }

    /// A native taking any number of positional arguments without a rest
    /// Array: the first `VARIADIC_CAP` land in fixed slots and only an
    /// overflow is boxed (`Lfp::variadic_args`). `min` is enforced by the
    /// binder as for any native.
    pub(crate) fn define_builtin_func_variadic(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
        min: usize,
    ) -> FuncId {
        self.define_builtin_funcs_variadic(class_id, name, &[], address, min)
    }

    pub(crate) fn define_builtin_funcs_variadic(
        &mut self,
        class_id: ClassId,
        name: &str,
        alias: &[&str],
        address: BuiltinFn,
        min: usize,
    ) -> FuncId {
        let fid = self.define_builtin_funcs_with_kw(
            class_id,
            name,
            alias,
            address,
            min,
            crate::executor::frame::VARIADIC_CAP,
            true,
            &[],
            false,
        );
        self.store[fid].set_native_variadic();
        fid
    }

    pub(crate) fn define_builtin_func_with(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
        min: usize,
        max: usize,
        rest: bool,
    ) -> FuncId {
        self.define_builtin_funcs_with_kw(class_id, name, &[], address, min, max, rest, &[], false)
    }

    pub(crate) fn define_builtin_funcs_with(
        &mut self,
        class_id: ClassId,
        name: &str,
        alias: &[&str],
        address: BuiltinFn,
        min: usize,
        max: usize,
        rest: bool,
    ) -> FuncId {
        self.define_builtin_funcs_with_kw(
            class_id,
            name,
            alias,
            address,
            min,
            max,
            rest,
            &[],
            false,
        )
    }

    pub(crate) fn define_builtin_funcs_with_kw(
        &mut self,
        class_id: ClassId,
        name: &str,
        alias: &[&str],
        address: BuiltinFn,
        min: usize,
        max: usize,
        rest: bool,
        kw: &[&str],
        kw_rest: bool,
    ) -> FuncId {
        self.new_builtin_fns(
            class_id,
            name,
            alias,
            address,
            Visibility::Public,
            min,
            max,
            rest,
            kw,
            kw_rest,
        )
    }

    pub(crate) fn define_builtin_func_with_kw(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
        min: usize,
        max: usize,
        rest: bool,
        kw_names: &[&str],
        kw_rest: bool,
    ) -> FuncId {
        self.define_builtin_funcs_with_kw(
            class_id,
            name,
            &[],
            address,
            min,
            max,
            rest,
            kw_names,
            kw_rest,
        )
    }

    pub(crate) fn define_private_builtin_func_with(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
        min: usize,
        max: usize,
        rest: bool,
    ) -> FuncId {
        self.new_builtin_fn(
            class_id,
            name,
            address,
            Visibility::Private,
            min,
            max,
            rest,
            &[],
            false,
        )
    }

    pub(crate) fn define_private_builtin_func_rest(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
    ) -> FuncId {
        self.new_builtin_fn_rest(class_id, name, address, Visibility::Private)
    }

    pub(crate) fn define_private_builtin_func_with_kw(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
        min: usize,
        max: usize,
        rest: bool,
        kw_names: &[&str],
        kw_rest: bool,
    ) -> FuncId {
        self.new_builtin_fn(
            class_id,
            name,
            address,
            Visibility::Private,
            min,
            max,
            rest,
            kw_names,
            kw_rest,
        )
    }

    pub(crate) fn define_builtin_module_func(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
        arg_num: usize,
    ) -> FuncId {
        let func_id =
            self.store
                .new_builtin_func(name, address, arg_num, arg_num, false, &[], false);
        self.new_builtin_module_fn(class_id, name, func_id);
        func_id
    }

    pub(crate) fn define_builtin_module_func_rest(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
    ) -> FuncId {
        let func_id = self
            .store
            .new_builtin_func(name, address, 0, 0, true, &[], false);
        self.new_builtin_module_fn(class_id, name, func_id);
        func_id
    }

    /// Like `define_builtin_module_func_with`, but also registers
    /// `aliases` sharing the SAME FuncId, so `Process.method(:waitpid) ==
    /// Process.method(:wait)` holds (Method#== compares FuncIds).
    pub(crate) fn define_builtin_module_funcs_with(
        &mut self,
        class_id: ClassId,
        name: &str,
        aliases: &[&str],
        address: BuiltinFn,
        min: usize,
        max: usize,
        rest: bool,
    ) -> FuncId {
        let func_id = self
            .store
            .new_builtin_func(name, address, min, max, rest, &[], false);
        self.new_builtin_module_fn(class_id, name, func_id);
        for alias in aliases {
            self.new_builtin_module_fn(class_id, alias, func_id);
        }
        func_id
    }

    pub(crate) fn define_builtin_module_func_with(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
        min: usize,
        max: usize,
        rest: bool,
    ) -> FuncId {
        let func_id = self
            .store
            .new_builtin_func(name, address, min, max, rest, &[], false);
        self.new_builtin_module_fn(class_id, name, func_id);
        func_id
    }

    pub(crate) fn define_builtin_module_func_with_kw(
        &mut self,
        class_id: ClassId,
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
        self.new_builtin_module_fn(class_id, name, func_id);
        func_id
    }

    pub(crate) fn define_builtin_module_func_with_effect(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
        min: usize,
        max: usize,
        rest: bool,
        effect: Effect,
    ) -> FuncId {
        let func_id = self.store.new_builtin_func_with_effect(
            name.to_string(),
            address,
            min,
            max,
            rest,
            effect,
        );
        self.new_builtin_module_fn(class_id, name, func_id);
        func_id
    }

    pub(crate) fn define_builtin_inline_func(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
        inline_gen: Box<InlineGen>,
        arg_num: usize,
    ) -> FuncId {
        self.define_builtin_inline_funcs(class_id, name, &[], address, inline_gen, arg_num)
    }

    pub(crate) fn define_basic_op_inline(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
        inline_gen: Box<InlineGenBinary>,
        arg_num: usize,
    ) -> FuncId {
        let fid = self.define_basic_op(class_id, name, address, arg_num);
        self.store.inline_info.add_inline(
            fid,
            inline::InlineFuncInfo::new_inline_gen_binary(inline_gen),
        );
        fid
    }

    /// Registers a unary-operator builtin plus its generator (see
    /// [`InlineGenUnary`]) — the unary mirror of
    /// [`define_builtin_inline_binary_funcs`](Self::define_builtin_inline_binary_funcs).
    pub(crate) fn define_builtin_inline_unary_func(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
        inline_gen: Box<InlineGenUnary>,
    ) -> FuncId {
        let fid = self.new_builtin_fn(
            class_id,
            name,
            address,
            Visibility::Public,
            0,
            0,
            false,
            &[],
            false,
        );
        self.store.inline_info.add_inline(
            fid,
            inline::InlineFuncInfo::new_inline_gen_unary(inline_gen),
        );
        fid
    }

    /// Like [`define_builtin_inline_funcs`](Self::define_builtin_inline_funcs),
    /// but registers a binary-operator generator (see [`InlineGenBinary`]).
    pub(crate) fn define_builtin_inline_binary_funcs(
        &mut self,
        class_id: ClassId,
        name: &str,
        alias: &[&str],
        address: BuiltinFn,
        inline_gen: Box<InlineGenBinary>,
        arg_num: usize,
    ) -> FuncId {
        let fid = self.new_builtin_fn(
            class_id,
            name,
            address,
            Visibility::Public,
            arg_num,
            arg_num,
            false,
            &[],
            false,
        );
        self.store.inline_info.add_inline(
            fid,
            inline::InlineFuncInfo::new_inline_gen_binary(inline_gen),
        );
        for alias in alias {
            self.add_method(class_id, IdentId::get_id(alias), fid, Visibility::Public);
        }
        fid
    }

    pub(crate) fn define_builtin_inline_funcs(
        &mut self,
        class_id: ClassId,
        name: &str,
        alias: &[&str],
        address: BuiltinFn,
        inline_gen: Box<InlineGen>,
        arg_num: usize,
    ) -> FuncId {
        self.define_builtin_inline_funcs_with(
            class_id, name, alias, address, inline_gen, arg_num, arg_num, false,
        )
    }

    pub(crate) fn define_builtin_inline_func_with(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
        inline_gen: Box<InlineGen>,
        min: usize,
        max: usize,
        rest: bool,
    ) -> FuncId {
        self.define_builtin_inline_funcs_with(
            class_id,
            name,
            &[],
            address,
            inline_gen,
            min,
            max,
            rest,
        )
    }

    pub(crate) fn define_builtin_inline_funcs_with(
        &mut self,
        class_id: ClassId,
        name: &str,
        alias: &[&str],
        address: BuiltinFn,
        inline_gen: Box<InlineGen>,
        min: usize,
        max: usize,
        rest: bool,
    ) -> FuncId {
        self.define_builtin_inline_funcs_with_kw(
            class_id,
            name,
            alias,
            address,
            inline_gen,
            min,
            max,
            rest,
            &[],
            false,
        )
    }

    pub(crate) fn define_builtin_inline_funcs_with_kw(
        &mut self,
        class_id: ClassId,
        name: &str,
        alias: &[&str],
        address: BuiltinFn,
        inline_gen: Box<InlineGen>,
        min: usize,
        max: usize,
        rest: bool,
        kw_names: &[&str],
        kw_rest: bool,
    ) -> FuncId {
        let fid = self.new_builtin_fn(
            class_id,
            name,
            address,
            Visibility::Public,
            min,
            max,
            rest,
            kw_names,
            kw_rest,
        );
        let info = inline::InlineFuncInfo::new_inline_gen(inline_gen);
        self.store.inline_info.add_inline(fid, info);
        for alias in alias {
            self.add_method(class_id, IdentId::get_id(alias), fid, Visibility::Public);
        }
        fid
    }

    pub(crate) fn define_builtin_class_func(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
        arg_num: usize,
    ) -> FuncId {
        let class_id = self.store.get_metaclass(class_id).id();
        self.define_builtin_func(class_id, name, address, arg_num)
    }

    pub(crate) fn define_builtin_class_func_with_effect(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
        min: usize,
        max: usize,
        effect: Effect,
    ) -> FuncId {
        let class_id = self.store.get_metaclass(class_id).id();
        self.define_builtin_funcs_with_effect(class_id, name, &[], address, min, max, false, effect)
    }

    pub(crate) fn define_builtin_class_funcs(
        &mut self,
        class_id: ClassId,
        name: &str,
        alias: &[&str],
        address: BuiltinFn,
        arg_num: usize,
    ) -> FuncId {
        let class_id = self.store.get_metaclass(class_id).id();
        self.define_builtin_funcs(class_id, name, alias, address, arg_num)
    }

    pub(crate) fn define_builtin_class_func_rest(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
    ) -> FuncId {
        let class_id = self.store.get_metaclass(class_id).id();
        self.new_builtin_fn_rest(class_id, name, address, Visibility::Public)
    }

    /// Rest-args class method registered under `name` and each `alias`,
    /// all sharing one `FuncId` (so `Method#==` sees them as aliases).
    pub(crate) fn define_builtin_class_funcs_rest(
        &mut self,
        class_id: ClassId,
        name: &str,
        alias: &[&str],
        address: BuiltinFn,
    ) -> FuncId {
        let class_id = self.store.get_metaclass(class_id).id();
        let fid = self.new_builtin_fn_rest(class_id, name, address, Visibility::Public);
        for alias in alias {
            self.add_method(class_id, IdentId::get_id(alias), fid, Visibility::Public);
        }
        fid
    }

    pub(crate) fn define_builtin_class_func_with(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
        min: usize,
        max: usize,
        rest: bool,
    ) -> FuncId {
        let class_id = self.store.get_metaclass(class_id).id();
        self.new_builtin_fn(
            class_id,
            name,
            address,
            Visibility::Public,
            min,
            max,
            rest,
            &[],
            false,
        )
    }

    pub(crate) fn define_builtin_class_func_with_kw(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
        min: usize,
        max: usize,
        rest: bool,
        kw_names: &[&str],
        kw_rest: bool,
    ) -> FuncId {
        let class_id = self.store.get_metaclass(class_id).id();
        self.new_builtin_fn(
            class_id,
            name,
            address,
            Visibility::Public,
            min,
            max,
            rest,
            kw_names,
            kw_rest,
        )
    }

    pub(crate) fn define_builtin_class_funcs_with(
        &mut self,
        class_id: ClassId,
        name: &str,
        alias: &[&str],
        address: BuiltinFn,
        min: usize,
        max: usize,
        rest: bool,
    ) -> FuncId {
        let class_id = self.store.get_metaclass(class_id).id();
        self.new_builtin_fns(
            class_id,
            name,
            alias,
            address,
            Visibility::Public,
            min,
            max,
            rest,
            &[],
            false,
        )
    }

    /// Keyword-taking class method registered under `name` and each
    /// `alias`, all sharing one `FuncId`.
    pub(crate) fn define_builtin_class_funcs_with_kw(
        &mut self,
        class_id: ClassId,
        name: &str,
        alias: &[&str],
        address: BuiltinFn,
        min: usize,
        max: usize,
        rest: bool,
        kw_names: &[&str],
        kw_rest: bool,
    ) -> FuncId {
        let class_id = self.store.get_metaclass(class_id).id();
        self.new_builtin_fns(
            class_id,
            name,
            alias,
            address,
            Visibility::Public,
            min,
            max,
            rest,
            kw_names,
            kw_rest,
        )
    }

    pub(crate) fn define_builtin_class_inline_func(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
        inline_gen: Box<InlineGen>,
        arg_num: usize,
    ) -> FuncId {
        let class_id = self.store.get_metaclass(class_id).id();
        self.define_builtin_inline_func(class_id, name, address, inline_gen, arg_num)
    }

    pub(crate) fn define_builtin_class_inline_func_rest(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
        inline_gen: Box<InlineGen>,
    ) -> FuncId {
        let class_id = self.store.get_metaclass(class_id).id();
        self.define_builtin_inline_func_with(class_id, name, address, inline_gen, 0, 0, true)
    }

    pub(crate) fn define_builtin_singleton_func(
        &mut self,
        obj: Value,
        name: &str,
        address: BuiltinFn,
        arg_num: usize,
    ) -> FuncId {
        let class_id = self.store.get_singleton(obj).unwrap().id();
        self.define_builtin_func(class_id, name, address, arg_num)
    }

    /// Like `define_builtin_singleton_func`, but binds `alias` to the same
    /// `FuncId`, so `obj.method(:a) == obj.method(:b)` as in CRuby
    /// (`ENV.filter!` / `ENV.select!`).
    pub(crate) fn define_builtin_singleton_funcs(
        &mut self,
        obj: Value,
        name: &str,
        alias: &[&str],
        address: BuiltinFn,
        arg_num: usize,
    ) -> FuncId {
        let class_id = self.store.get_singleton(obj).unwrap().id();
        self.define_builtin_funcs(class_id, name, alias, address, arg_num)
    }

    pub(crate) fn define_builtin_singleton_func_with(
        &mut self,
        obj: Value,
        name: &str,
        address: BuiltinFn,
        min: usize,
        max: usize,
        rest: bool,
    ) -> FuncId {
        let class_id = self.store.get_singleton(obj).unwrap().id();
        self.define_builtin_func_with(class_id, name, address, min, max, rest)
    }

    pub(crate) fn define_builtin_module_inline_func(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
        inline_gen: Box<InlineGen>,
        arg_num: usize,
    ) -> FuncId {
        let fid = self.define_builtin_module_func(class_id, name, address, arg_num);
        let info = inline::InlineFuncInfo::new_inline_gen(inline_gen);
        self.store.inline_info.add_inline(fid, info);
        fid
    }

    pub(crate) fn define_builtin_module_cfunc_f_f(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
        f: unsafe extern "C" fn(f64) -> f64,
        arg_num: usize,
    ) -> FuncId {
        let fid = self.define_builtin_module_func(class_id, name, address, arg_num);
        let info = inline::InlineFuncInfo::new_cfunc_f_f(f);
        self.store.inline_info.add_inline(fid, info);
        fid
    }

    pub(crate) fn define_builtin_cfunc_ff_f(
        &mut self,
        class_id: ClassId,
        name: &str,
        address: BuiltinFn,
        f: extern "C" fn(f64, f64) -> f64,
        arg_num: usize,
    ) -> FuncId {
        let fid = self.define_builtin_func(class_id, name, address, arg_num);
        let info = inline::InlineFuncInfo::new_cfunc_ff_f(f);
        self.store.inline_info.add_inline(fid, info);
        fid
    }

    pub(crate) fn define_proc_method(&mut self, proc: Proc) -> FuncId {
        let func_id = self.store.new_proc_method(proc);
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
        let source_class = match self.store[class_id].refined_class() {
            Some(refined) if !self.store[class_id].has_own_method(old_name) => refined,
            _ => class_id,
        };
        let (func_id, visibility, _) = self
            .find_method_for_class(source_class, old_name, RefinementSetId::EMPTY)
            .map_err(|_| MonorubyErr::method_name_error(&self.store, old_name, class_id, None))?;
        // The alias inherits the *source* method's original definition
        // name, so chained aliases all report the root: `Method#name`
        // is the alias, `#original_name` the original.
        let original_name = if twin {
            new_name
        } else {
            self.store
                .search_method_by_class_id(source_class, old_name)
                .map(|e| e.original_name())
                .unwrap_or(old_name)
        };
        // Special "always-private" method names: aliasing TO one of these
        // forces the alias to be private regardless of the source method's
        // visibility, matching CRuby's `rb_method_entry_make`/`rb_alias`.
        let forced_visibility = if is_always_private_method(new_name) {
            Visibility::Private
        } else {
            visibility
        };
        self.add_method_with_original(
            class_id,
            new_name,
            func_id,
            forced_visibility,
            original_name,
            true,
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
