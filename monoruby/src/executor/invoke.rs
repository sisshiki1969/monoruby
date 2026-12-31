//!
//! Invoking methods and blocks.
//!

use super::*;

impl Executor {
    ///
    /// Find method *name* for object *obj*, as native code calling it
    /// finds it: CRuby's `rb_funcall` / `rb_check_funcall`, which see no
    /// refinement whatever scope the builtin was called from.
    ///
    /// `[r, r1].sort` compares with the `<=>` the class defines, `puts r`
    /// prints what its `to_s` answers and `a, b = r` asks its `to_ary`,
    /// not the ones a refinement active at the call site put in front of
    /// them (#1998). A method call, an operator or an interpolation
    /// *written* in Ruby code resolves with [`Self::find_method_at_site`]
    /// instead, and the few native calls CRuby makes with `CALL_PUBLIC`
    /// (`rb_funcallv_public`: `inject(:+)`, a `Symbol#to_proc` proc) ask
    /// for the scope explicitly — see [`Self::invoke_method_public`].
    ///
    /// If not found, return MethodNotFound error.
    ///
    pub fn find_method(
        &mut self,
        globals: &mut Globals,
        recv: Value,
        func_name: IdentId,
        is_func_call: bool,
    ) -> Result<FuncId> {
        self.find_method_in(
            globals,
            recv,
            func_name,
            is_func_call,
            RefinementSetId::EMPTY,
        )
    }

    ///
    /// Find method *name* for object *obj*, called by code written in the
    /// frame the interpreter is running: under the refinements of that
    /// scope ([`Self::site_refinements`]).
    ///
    pub(crate) fn find_method_at_site(
        &mut self,
        globals: &mut Globals,
        recv: Value,
        func_name: IdentId,
        is_func_call: bool,
    ) -> Result<FuncId> {
        let mut by_caller = false;
        self.find_method_at_site_for(globals, recv, func_name, is_func_call, &mut by_caller)
    }

    ///
    /// [`Self::find_method_at_site`], with whether the answer holds for
    /// this caller only: *by_caller* is set for a protected method called
    /// through a receiver, which the `self` of the calling frame was
    /// allowed to call or was refused (`Self::protected_callable_from`).
    /// Another frame running the same call site, with the same class of
    /// receiver, may get the other answer.
    ///
    /// The flag is an out parameter, not half of a returned pair: a
    /// `(Result<FuncId>, bool)` is the size of the error, and taking the
    /// `Result` out of it copied that much on every lookup (#2967).
    ///
    pub(crate) fn find_method_at_site_for(
        &mut self,
        globals: &mut Globals,
        recv: Value,
        func_name: IdentId,
        is_func_call: bool,
        by_caller: &mut bool,
    ) -> Result<FuncId> {
        // `EMPTY` — every scope in a program that never refines anything
        // — takes the same path as before.
        let set = self.site_refinements(globals);
        let fid = match self.find_method_in_for(
            globals,
            recv,
            func_name,
            is_func_call,
            set,
            by_caller,
        ) {
            Ok(fid) => fid,
            Err(err) => match self.core_method_for_core(globals, recv, func_name) {
                Some(fid) => fid,
                None => return Err(err),
            },
        };
        Ok(globals.store.site_target(func_name, set, fid))
    }

    ///
    /// The builtin that a call written in the Ruby-written core reaches
    /// although the program made it private: in CRuby the caller is C, which
    /// runs the function of `Array#[]=` whatever its visibility is.
    ///
    #[cold]
    fn core_method_for_core(
        &self,
        globals: &Globals,
        recv: Value,
        func_name: IdentId,
    ) -> Option<FuncId> {
        if !self.in_internal_builtin() {
            return None;
        }
        let entry = globals
            .store
            .check_method_for_class(recv.class(), func_name)?;
        entry
            .func_id()
            .filter(|fid| globals.store.is_builtin_func(*fid))
    }

    ///
    /// Find method *name* for object *obj* as seen from a scope whose
    /// activated refinements are *set*.
    ///
    pub(crate) fn find_method_in(
        &mut self,
        globals: &mut Globals,
        recv: Value,
        func_name: IdentId,
        is_func_call: bool,
        set: RefinementSetId,
    ) -> Result<FuncId> {
        let mut by_caller = false;
        self.find_method_in_for(globals, recv, func_name, is_func_call, set, &mut by_caller)
    }

    ///
    /// [`Self::find_method_in`], with whether the answer holds for this
    /// caller only (see [`Self::find_method_at_site_for`]).
    ///
    fn find_method_in_for(
        &mut self,
        globals: &mut Globals,
        recv: Value,
        func_name: IdentId,
        is_func_call: bool,
        set: RefinementSetId,
        by_caller: &mut bool,
    ) -> Result<FuncId> {
        // Use the IC class (BOOL_CLASS for bools) so the VM caches a
        // single class id for `true` / `false` receivers. Lookup on
        // BOOL_CLASS is implemented in `check_method_for_class` and only
        // succeeds when both `TrueClass` and `FalseClass` resolve to the
        // same `FuncId`; otherwise it falls back to the per-class lookup.
        let class_id = recv.class_for_ic();
        let entry = globals
            .store
            .check_method_with_refinements(class_id.id(), func_name, set)
            .or_else(|| {
                if class_id == CachedClass::BOOL {
                    globals
                        .store
                        .check_method_with_refinements(recv.class(), func_name, set)
                } else {
                    None
                }
            });
        *by_caller = false;
        match entry {
            Some(entry) => {
                match entry.visibility() {
                    Visibility::Private => {
                        if !is_func_call {
                            return Err(MonorubyErr::private_method_called(
                                globals, func_name, recv,
                            ));
                        }
                    }
                    Visibility::Protected if !is_func_call => {
                        // An FCALL (implicit receiver, and every internal
                        // rb_funcall-style invocation such as the `inherited`
                        // / `const_added` hooks) bypasses the protected check
                        // exactly as it bypasses the private one — CRuby's
                        // rb_funcallv dispatches with FCALL, which skips both.
                        //
                        // For receiver-qualified calls, the caller's `self`
                        // decides — see `Self::protected_callable_from`.
                        let caller_self = self.cfp().lfp().self_val();
                        let allowed = Self::protected_callable_from(globals, &entry, caller_self);
                        *by_caller = true;
                        if !allowed {
                            return Err(MonorubyErr::protected_method_called(
                                globals, func_name, recv,
                            ));
                        }
                    }
                    _ => {}
                }
                match entry.func_id() {
                    Some(func_id) => Ok(func_id),
                    None => Err(MonorubyErr::method_not_found(globals, func_name, recv)),
                }
            }
            None => Err(MonorubyErr::method_not_found(globals, func_name, recv)),
        }
    }

    ///
    /// Whether the protected method *entry* may be called with an explicit
    /// receiver by a frame whose `self` is *caller_self*.
    ///
    /// CRuby permits a protected call when the caller's self is_a? the
    /// class the method *entry* belongs to (vm_call_method and
    /// rb_method_call_status: rb_obj_is_kind_of(self, me->defined_class))
    /// — not the receiver's class, and not the class the body was written
    /// in either: see `Store::protected_scope`. The first two diverge
    /// between sibling subclasses (a Base-defined protected method called
    /// on an A from inside a B must be allowed) and for module-defined
    /// protected methods (ActiveRecord::Calculations#aggregate_column
    /// called across Relation subclasses); the last two for a method a
    /// subclass re-scoped with `protected :name` (#2745).
    ///
    pub(crate) fn protected_callable_from(
        globals: &Globals,
        entry: &MethodTableEntry,
        caller_self: Value,
    ) -> bool {
        caller_self.is_kind_of(&globals.store, globals.store.protected_scope(entry))
    }

    ///
    /// Invoke method for *receiver* and *method*, as native code calls it
    /// (`rb_funcall`: no refinement, see [`Self::find_method`]).
    ///
    pub(crate) fn invoke_method(
        &mut self,
        globals: &mut Globals,
        method: IdentId,
        is_func_call: bool,
        receiver: Value,
        args: &[Value],
        bh: Option<BlockHandler>,
        kw_args: Option<Hashmap>,
    ) -> Option<Value> {
        self.invoke_method_styled(
            globals,
            method,
            is_func_call,
            receiver,
            args,
            bh,
            kw_args,
            MethodMissingStyle::Plain,
            false,
        )
    }

    ///
    /// [`Self::invoke_method`] for a call the code of the running frame
    /// wrote — `pattern === value` behind `case` / `when` and `rescue`,
    /// which CRuby dispatches with the refinements of that scope
    /// (`check_match`: `rb_vm_call_with_refinements`).
    ///
    pub(crate) fn invoke_method_site(
        &mut self,
        globals: &mut Globals,
        method: IdentId,
        is_func_call: bool,
        receiver: Value,
        args: &[Value],
    ) -> Option<Value> {
        self.invoke_method_styled(
            globals,
            method,
            is_func_call,
            receiver,
            args,
            None,
            None,
            MethodMissingStyle::Plain,
            true,
        )
    }

    ///
    /// [`Self::invoke_method_site`] for `send`: a function call whatever
    /// its receiver (`rb_f_send`: `CALL_FCALL`), which is what the
    /// `NoMethodError` it may end in says (`private_call?`).
    ///
    pub(crate) fn invoke_method_fcall(
        &mut self,
        globals: &mut Globals,
        method: IdentId,
        receiver: Value,
        args: &[Value],
        bh: Option<BlockHandler>,
    ) -> Option<Value> {
        self.invoke_method_styled(
            globals,
            method,
            true,
            receiver,
            args,
            bh,
            None,
            MethodMissingStyle::FCall,
            true,
        )
    }

    ///
    /// [`Self::invoke_method`], with the way the call was written for
    /// the `method_missing` a failed lookup falls back to (`missing`),
    /// and whether it resolves as a call site of the running frame does
    /// (`at_site`, [`Self::find_method_at_site`]). `method_missing`
    /// itself is always found as `rb_funcall` finds it.
    ///
    pub(super) fn invoke_method_styled(
        &mut self,
        globals: &mut Globals,
        method: IdentId,
        is_func_call: bool,
        receiver: Value,
        args: &[Value],
        bh: Option<BlockHandler>,
        kw_args: Option<Hashmap>,
        missing: MethodMissingStyle,
        at_site: bool,
    ) -> Option<Value> {
        let found = if at_site {
            self.find_method_at_site(globals, receiver, method, is_func_call)
        } else {
            self.find_method(globals, receiver, method, is_func_call)
        };
        let func_id = match found {
            Ok(id) => id,
            Err(original_err) => {
                // Fall back to method_missing, matching CRuby behavior.
                let set = if at_site {
                    self.site_refinements(globals)
                } else {
                    RefinementSetId::EMPTY
                };
                self.set_method_missing_call(missing, method, set);
                match Self::method_missing_func(globals, receiver) {
                    Some(mm_func_id) => {
                        // On the stack for the usual few arguments: this is
                        // Rails' config access path (17 a request on
                        // railsbench), and the Vec was one of its mallocs.
                        let mut mm_args: smallvec::SmallVec<[Value; 8]> =
                            smallvec::SmallVec::with_capacity(args.len() + 1);
                        mm_args.push(Value::symbol(method));
                        mm_args.extend_from_slice(args);
                        return self
                            .invoke_func(globals, mm_func_id, receiver, &mm_args, bh, kw_args);
                    }
                    None => {
                        self.set_error(original_err);
                        return None;
                    }
                }
            }
        };
        self.invoke_func(globals, func_id, receiver, args, bh, kw_args)
    }

    ///
    /// Invoke method for *receiver* and *method*.
    ///
    pub(crate) fn invoke_method_simple(
        &mut self,
        globals: &mut Globals,
        method: IdentId,
        receiver: Value,
        args: &[Value],
    ) -> Option<Value> {
        self.invoke_method(globals, method, false, receiver, args, None, None)
    }

    ///
    /// Invoke method for *receiver* and *method*.
    ///
    /// Funcall semantics (CRuby's `rb_funcall`): private methods are
    /// reachable and no refinement is seen. For the visibility-honouring
    /// dispatch (`rb_funcallv_public`) use [`Self::invoke_method_public`].
    ///
    pub(crate) fn invoke_method_inner(
        &mut self,
        globals: &mut Globals,
        method: IdentId,
        receiver: Value,
        args: &[Value],
        bh: Option<BlockHandler>,
        kw_args: Option<Hashmap>,
    ) -> Result<Value> {
        self.invoke_method_in(
            globals,
            method,
            receiver,
            args,
            bh,
            kw_args,
            true,
            RefinementSetId::EMPTY,
        )
    }

    ///
    /// Invoke method for *receiver* and *method* as CRuby's
    /// `rb_funcallv_public` does: only a public method is callable, and
    /// it is looked up under [`Self::public_funcall_refinements`]. That
    /// is how `[r, r].inject(:+)` reaches a `+` that only a refinement
    /// gives `R` although `[r, r].sum` does not.
    ///
    pub(crate) fn invoke_method_public(
        &mut self,
        globals: &mut Globals,
        method: IdentId,
        receiver: Value,
        args: &[Value],
        bh: Option<BlockHandler>,
        kw_args: Option<Hashmap>,
    ) -> Result<Value> {
        let set = self.public_funcall_refinements(globals, receiver, method);
        self.invoke_method_in(globals, method, receiver, args, bh, kw_args, false, set)
    }

    ///
    /// The refinements `rb_funcallv_public(recv, method)` resolves under.
    ///
    /// None, if the class itself answers with a public method: the call
    /// goes through CRuby's global call cache, which knows no refinement
    /// (`rb_funcallv_scope`'s fast path). Only when that fails — no such
    /// method, or one that is not public — does `rb_call0` look again,
    /// and for `CALL_PUBLIC` alone it does so with the refinements of the
    /// nearest Ruby frame ([`Self::ruby_level_refinements`]).
    ///
    pub(crate) fn public_funcall_refinements(
        &self,
        globals: &Globals,
        recv: Value,
        method: IdentId,
    ) -> RefinementSetId {
        if !globals.store.refinements().is_active()
            || !globals.store.refinements().is_refined_name(method)
        {
            return RefinementSetId::EMPTY;
        }
        match globals.store.check_method_for_class(recv.class(), method) {
            Some(entry)
                if entry.func_id().is_some() && entry.visibility() == Visibility::Public =>
            {
                RefinementSetId::EMPTY
            }
            _ => self.ruby_level_refinements(globals),
        }
    }

    ///
    /// Whether the builtin currently running was called by one of
    /// monoruby's Ruby-written core methods — see
    /// [`Self::caller_refinements`].
    ///
    pub(crate) fn called_by_core(&self) -> bool {
        self.cfp
            .and_then(|c| c.prev())
            .is_some_and(|c| c.lfp().meta().is_internal_builtin())
    }

    ///
    /// Invoke method for *receiver* and *method* as seen from a scope
    /// whose activated refinements are *set*, with the call site's
    /// func-call flag spelled out: `is_func_call = false` restricts the
    /// lookup to public methods. A failed lookup falls back to
    /// `method_missing`.
    ///
    pub(crate) fn invoke_method_in(
        &mut self,
        globals: &mut Globals,
        method: IdentId,
        receiver: Value,
        args: &[Value],
        bh: Option<BlockHandler>,
        kw_args: Option<Hashmap>,
        is_func_call: bool,
        set: RefinementSetId,
    ) -> Result<Value> {
        match self.find_method_in(globals, receiver, method, is_func_call, set) {
            Ok(func_id) => {
                self.invoke_func_named(globals, func_id, method, receiver, args, bh, kw_args)
            }
            Err(original_err) => self.invoke_method_missing_for(
                globals,
                receiver,
                method,
                args,
                bh,
                kw_args,
                original_err,
                set,
            ),
        }
    }

    ///
    /// The lookup of `receiver.method(*args)` failed with `original_err`
    /// (not found, or not visible from the call site): fall back to
    /// `method_missing`, matching CRuby. `original_err` is what the call
    /// raises when the receiver has no `method_missing` at all.
    ///
    pub(crate) fn invoke_method_missing_for(
        &mut self,
        globals: &mut Globals,
        receiver: Value,
        method: IdentId,
        args: &[Value],
        bh: Option<BlockHandler>,
        kw_args: Option<Hashmap>,
        original_err: MonorubyErr,
        set: RefinementSetId,
    ) -> Result<Value> {
        self.invoke_method_missing_styled(
            globals,
            receiver,
            method,
            args,
            bh,
            kw_args,
            original_err,
            MethodMissingStyle::Plain,
            set,
        )
    }

    ///
    /// [`Self::invoke_method_missing_for`], with the way the failed call
    /// was written: `Kernel#send` is a function call whatever its own
    /// receiver was (`rb_f_send` dispatches with `CALL_FCALL`).
    ///
    pub(crate) fn invoke_method_missing_styled(
        &mut self,
        globals: &mut Globals,
        receiver: Value,
        method: IdentId,
        args: &[Value],
        bh: Option<BlockHandler>,
        kw_args: Option<Hashmap>,
        original_err: MonorubyErr,
        style: MethodMissingStyle,
        set: RefinementSetId,
    ) -> Result<Value> {
        self.set_method_missing_call(style, method, set);
        match Self::method_missing_func(globals, receiver) {
            Some(mm_func_id) => {
                // On the stack for the usual few arguments: this is
                // Rails' config access path (17 a request on
                // railsbench), and the Vec was one of its mallocs.
                let mut mm_args: smallvec::SmallVec<[Value; 8]> =
                    smallvec::SmallVec::with_capacity(args.len() + 1);
                mm_args.push(Value::symbol(method));
                mm_args.extend_from_slice(args);
                self.invoke_func_inner(
                    globals,
                    mm_func_id,
                    receiver,
                    &mm_args,
                    bh,
                    kw_args,
                )
            }
            None => Err(original_err),
        }
    }

    /// Dispatch `lhs == rhs` for the operator written at a call site,
    /// returning the method's value untouched: the receiver's `==` as
    /// that scope sees it (its refinements; a private `==` is callable
    /// only from a func-call site), `method_missing` when the lookup
    /// fails.
    pub(crate) fn invoke_eq_raw_vis(
        &mut self,
        globals: &mut Globals,
        lhs: Value,
        rhs: Value,
        is_func_call: bool,
    ) -> Result<Value> {
        match self.find_method_at_site(globals, lhs, IdentId::_EQ, is_func_call) {
            Ok(func_id) => self.invoke_func_inner(globals, func_id, lhs, &[rhs], None, None),
            Err(err) => {
                let set = self.site_refinements(globals);
                self.invoke_method_missing_for(
                    globals,
                    lhs,
                    IdentId::_EQ,
                    &[rhs],
                    None,
                    None,
                    err,
                    set,
                )
            }
        }
    }

    pub(crate) fn invoke_method_missing(
        &mut self,
        globals: &mut Globals,
        receiver: Value,
        lfp: Lfp,
        callsite: CallSiteId,
    ) -> Option<Value> {
        // Extract all needed fields from callsite before we mutably borrow self/globals.
        let cs = &globals.store[callsite];
        let style = cs.method_missing_style();
        // The frame that wrote the call is the running one: this is
        // entered without a frame of its own.
        let set = self.site_refinements(globals);
        let cs_name = cs.name;
        let bh = cs.block_handler(lfp);

        let method_name = if let Some(name) = cs_name {
            name
        } else {
            let func_id = self.method_func_id();
            globals.store[func_id].name().unwrap()
        };
        // Without keywords the arguments are read here, on the stack for
        // the usual few: no Ruby code runs, and no allocation is made.
        let lead = Value::symbol(method_name);
        let mut args: smallvec::SmallVec<[Value; 8]> = smallvec::SmallVec::new();
        let mut kw = None;
        if cs.kw_len() == 0 {
            args.push(lead);
            cs.extend_positionals(lfp, &mut args);
        } else {
            match self.callsite_args(globals, lfp, callsite, Some(lead)) {
                Ok((a, k)) => {
                    args.extend_from_slice(&a);
                    kw = k;
                }
                Err(err) => {
                    self.set_error(err);
                    return None;
                }
            }
        }
        // method_missing should always be callable regardless of visibility.
        // In Ruby, method_missing is conventionally private, but the VM must
        // still dispatch to it when a method is not found.
        //
        // When a proxy block handler is present, we must adjust its depth by -1.
        // invoke_method_missing is called from JIT/VM code without adding a
        // frame to the CFP chain, but invoke_func (called downstream) applies
        // delegate() which increments the proxy depth by 1. Without this
        // pre-adjustment, block_arg in the method_missing body would try to
        // walk too many frames and panic.
        let bh = bh.map(|bh| bh.undelegate());
        // Building the arguments may have run Ruby code (a `**hash`'s
        // `to_hash`), and a failed call in there leaves its own style.
        self.set_method_missing_call(style, method_name, set);
        // A receiver without any (`undef_method :method_missing`) gets what
        // the default one answers.
        let func_id = Self::method_missing_func(globals, receiver)
            .or(globals.store.method_missing_fid())
            .unwrap();
        self.invoke_func(globals, func_id, receiver, &args, bh, kw)
    }

    ///
    /// The `method_missing` a failed call on `receiver` falls back to,
    /// whatever its visibility (it is private by convention) and with no
    /// refinement, as `rb_funcall` finds it. `None` when it has been
    /// undefined.
    ///
    fn method_missing_func(globals: &Globals, receiver: Value) -> Option<FuncId> {
        globals
            .store
            .check_method_for_class(receiver.class(), IdentId::METHOD_MISSING)?
            .func_id()
    }

    ///
    /// The arguments the call site `callsite` holds in `lfp`, as a method
    /// receives them: the positional ones with every splat expanded, and
    /// the keyword Hash if the site passes keywords. For a dispatch that
    /// takes the site's arguments somewhere its bytecode did not
    /// resolve — `method_missing`, a `yield` to `&:sym`.
    ///
    pub(crate) fn callsite_args(
        &mut self,
        globals: &mut Globals,
        lfp: Lfp,
        callsite: CallSiteId,
        lead: Option<Value>,
    ) -> Result<(Vec<Value>, Option<Hashmap>)> {
        let cs = &globals.store[callsite];
        let cs_kw_pos = cs.kw_pos;
        let cs_kw_len = cs.kw_len();
        // `lead` (method_missing's method name) goes first.
        let mut args = smallvec::SmallVec::new();
        args.extend(lead);
        cs.extend_positionals(lfp, &mut args);
        // The keyword window register by register, in source order — the
        // shape the rebuilt keyword Hash has to be filled in (#1407) —
        // and the registers a statically folded duplicate drops.
        let (cs_kw_order, cs_kw_dedup_at): (Vec<KwElem>, Vec<usize>) = if cs_kw_len == 0 {
            (vec![], vec![])
        } else {
            let order = cs.kw_order().to_vec();
            let dedup = (0..order.len())
                .filter(|i| cs.kw_overwritten_literal(*i))
                .collect();
            (order, dedup)
        };
        let kw = if cs_kw_len == 0 {
            None
        } else {
            // Build the kwargs into a rooted Ruby Hash (not a bare Rust
            // `HashmapInner`): `insert` / `#to_hash` re-enter Ruby, and a
            // fresh `#to_hash` result plus the half-built map must
            // survive those collections.
            let hash = self.with_temp_scope(|vm| {
                vm.temp_push(Value::hash_from_inner(HashmapInner::default()));
                let map_idx = vm.temp_len() - 1;
                // In source order: a literal `k: v` pair writes its key,
                // a `**hash` splat merges its own (`**obj` accepts any
                // #to_hash-convertible object, implicit conversion), and
                // the later of two mentions of a key wins.
                for (i, elem) in cs_kw_order.into_iter().enumerate() {
                    let Some(v) = lfp.register(cs_kw_pos + i) else {
                        continue;
                    };
                    match elem {
                        KwElem::Kw(name) => {
                            if cs_kw_dedup_at.contains(&i) {
                                continue;
                            }
                            let key = Value::symbol(name);
                            vm.temp_at(map_idx).as_hash().insert(key, v, vm, globals)?;
                        }
                        KwElem::Splat => {
                            if v.is_nil() {
                                continue;
                            }
                            let hash = v.coerce_to_hash(vm, globals)?;
                            vm.temp_push(hash.into());
                            // Walked, not iterated: a key's `hash` /
                            // `eql?` may change the Hash being splatted
                            // (`Hashmap::walk`).
                            hash.walk(vm, globals, |vm, globals, _, k, v| {
                                vm.temp_at(map_idx).as_hash().insert(k, v, vm, globals)?;
                                Ok(false)
                            })?;
                        }
                    }
                }
                Ok(vm.temp_at(map_idx).as_hash())
            })?;
            Some(hash)
        };
        Ok((args.into_vec(), kw))
    }

    /// Whether a refinement of `to_s` is in effect at the current frame.
    /// While one is, the built-in `to_s` shortcuts for immediates and
    /// Strings must not be taken — interpolating an Integer is the
    /// common case, and it has to see the refined method
    /// (`doc/refinements.md` §1(d)).
    #[inline]
    pub(crate) fn to_s_is_refined(&mut self, globals: &mut Globals) -> bool {
        globals.store.refinements().is_active()
            && globals.store.refinements().is_refined_name(IdentId::TO_S)
            && !self.site_refinements(globals).is_empty()
    }

    /// Whether every interpolated value that has a shortcut — an Integer,
    /// a Float, nil, true, false, a Symbol, a Complex or a Rational — may
    /// be formatted without calling its `to_s`: the method is still the
    /// builtin one on each of those classes
    /// (`Store::to_s_builtin_classes`; CRuby's `vm_objtostring` makes the
    /// same test, per class, before its own shortcuts) and no refinement
    /// of `to_s` is in effect at the current frame.
    ///
    /// Asked once per interpolation. In a program that redefines and
    /// refines nothing it is a read of the class version and a compare.
    #[inline(never)]
    pub(crate) fn to_s_shortcut_all(&mut self, globals: &mut Globals) -> bool {
        !self.to_s_is_refined(globals) && globals.store.to_s_all_builtin(Globals::class_version())
    }

    /// [`Self::to_s_shortcut_all`] for the one class of `receiver`: what
    /// is left to ask once some other class has had its `to_s` replaced.
    pub(super) fn to_s_shortcut(&mut self, globals: &mut Globals, receiver: Value) -> bool {
        !self.to_s_is_refined(globals)
            && globals
                .store
                .to_s_is_builtin(receiver.class(), Globals::class_version())
    }

    /// `receiver.to_s` for an interpolated value, when that needs no
    /// call: the built-in `to_s` of an immediate, a Bignum, a Complex or a
    /// Rational, and a String, which is its own answer. `None` when the
    /// method has to run (`Self::tos_dispatch`): `class Integer; def to_s
    /// = ...; end` and the like, or a refinement. `all` is what
    /// `to_s_shortcut_all` answered for this interpolation.
    ///
    /// With `exact_encoding` the result carries the encoding the method
    /// itself gives it — the Symbol's own, US-ASCII for the others —
    /// which decides the encoding of a `"#{a}#{b}"` (CRuby's
    /// `rb_str_concat_literals`). Without it the result is UTF-8, which
    /// is what the interpolated Regexp source expects.
    pub(crate) fn tos_direct(
        &mut self,
        globals: &mut Globals,
        receiver: Value,
        exact_encoding: bool,
        all: bool,
    ) -> Option<Value> {
        match receiver.unpack() {
            RV::Object(_) => None,
            // String operands round-trip via `to_s` to themselves
            // (or to whatever the user-overridden `to_s` returns),
            // so the receiver is the answer. Going through
            // `to_s(&globals.store)` would route through
            // `from_utf8_lossy` and corrupt invalid byte sequences
            // (relevant to interpolation: `"abc#{x}"` for an `x`
            // tagged UTF-8 with broken bytes).
            RV::String(_) => (!self.to_s_is_refined(globals)).then_some(receiver),
            // `Complex#to_s` and `Rational#to_s` format their parts
            // through *those* objects' `to_s`: with any of the builtin
            // ones replaced, the method has to run to find out.
            RV::Complex(_) | RV::Rational(_) if !all => None,
            _ if !all && !self.to_s_shortcut(globals, receiver) => None,
            RV::Symbol(sym) if exact_encoding => Some(Value::string_from_inner(
                crate::builtins::symbol::symbol_string_inner(sym),
            )),
            _ if exact_encoding => Some(Value::string_from_inner(
                crate::value::rvalue::RStringInner::from_encoding(
                    receiver.to_s(&globals.store).as_bytes(),
                    Encoding::UsAscii,
                ),
            )),
            _ => Some(Value::string(receiver.to_s(&globals.store))),
        }
    }

    /// `receiver.to_s`, called: the interpolated value `tos_direct` did
    /// not answer. An interpolation is written in the running frame, so
    /// it sees that scope's refinements (CRuby's `objtostring` has a call
    /// cache of its own).
    pub(crate) fn tos_dispatch(&mut self, globals: &mut Globals, receiver: Value) -> Result<Value> {
        match self.find_method_at_site(globals, receiver, IdentId::TO_S, true) {
            Ok(func_id) => self.invoke_func_inner(globals, func_id, receiver, &[], None, None),
            // An ordinary call: a `method_missing` may answer it.
            Err(err) => {
                let set = self.site_refinements(globals);
                self.invoke_method_missing_for(
                    globals,
                    receiver,
                    IdentId::TO_S,
                    &[],
                    None,
                    None,
                    err,
                    set,
                )
            }
        }
    }

    /// CRuby's `rb_obj_as_string`: a String is its own answer, anything
    /// else is asked for its `to_s`, and a `to_s` that answers something
    /// else than a String is replaced by the default `#<Class:0x…>`
    /// rendering (`rb_any_to_s`).
    pub(crate) fn obj_as_string(&mut self, globals: &mut Globals, v: Value) -> Result<Value> {
        if v.is_rstring_inner().is_some() {
            return Ok(v);
        }
        // `rb_funcall`: no refinement, whatever scope called the builtin,
        // and a `method_missing` that answers `to_s` counts.
        let s = match self.find_method(globals, v, IdentId::TO_S, true) {
            Ok(func_id) => self.invoke_func_inner(globals, func_id, v, &[], None, None)?,
            Err(err) => self.invoke_method_missing_for(
                globals,
                v,
                IdentId::TO_S,
                &[],
                None,
                None,
                err,
                RefinementSetId::EMPTY,
            )?,
        };
        if s.is_rstring_inner().is_some() {
            return Ok(s);
        }
        Ok(Value::string_from_inner(globals.store.any_to_s(v, ">")))
    }

    ///
    /// Invoke block for *block_handler*.
    ///
    /// To get BlockData, use get_block_data().
    ///  
    /// let data = vm.get_block_data(globals, block);
    ///
    #[inline]
    pub(crate) fn invoke_block(
        &mut self,
        globals: &mut Globals,
        data: &ProcData,
        args: &[Value],
    ) -> Result<Value> {
        // `&:sym` — dispatch the named method straight at `args[0]`.
        // Going through the generic path instead means a block frame for
        // `symbol_to_proc_body` plus, because that body takes `*rest`, a
        // rest `Array` allocated for every element, which for the shape
        // this exists to serve (`ary.map(&:to_s)`) is the whole cost.
        if data.func_id() == Some(SYMBOL_TO_PROC_BODY_FUNCID)
            && let Some(outer) = data.outer()
            && let Some(symbol) = outer.self_val().try_symbol()
        {
            return self.invoke_symbol_proc(globals, symbol, outer, args, None);
        }
        let invoker = self.block_invoker(globals);
        let mark = self.jit_helper_cfp;
        let res = invoker(
            self,
            globals,
            data,
            Value::nil(),
            args.as_ptr(),
            args.len(),
            None,
        );
        self.jit_helper_cfp = mark;
        res.ok_or_else(|| self.take_error())
    }

    ///
    /// [`invoke_block`](Self::invoke_block) with keyword arguments: what
    /// a `yield(*args, **kw)` hands the block.
    ///
    pub(crate) fn invoke_block_kw(
        &mut self,
        globals: &mut Globals,
        data: &ProcData,
        args: &[Value],
        kw: Option<Hashmap>,
    ) -> Result<Value> {
        if data.func_id() == Some(SYMBOL_TO_PROC_BODY_FUNCID)
            && let Some(outer) = data.outer()
            && let Some(symbol) = outer.self_val().try_symbol()
            && let Some((recv, rest)) = args.split_first()
        {
            return self.dispatch_symbol_proc(globals, symbol, outer, *recv, rest, None, kw);
        }
        let invoker = self.block_invoker(globals);
        let mark = self.jit_helper_cfp;
        let res = invoker(
            self,
            globals,
            data,
            Value::nil(),
            args.as_ptr(),
            args.len(),
            kw,
        );
        self.jit_helper_cfp = mark;
        res.ok_or_else(|| self.take_error())
    }

    ///
    /// The body of a `Symbol#to_proc` proc over *outer*, called directly:
    /// `args[0]` receives `symbol`, the rest are its arguments. The same
    /// answer as running `symbol_to_proc_body` — only without the frame
    /// and the rest array that body's `*rest` parameter forces.
    ///
    pub(crate) fn invoke_symbol_proc(
        &mut self,
        globals: &mut Globals,
        symbol: IdentId,
        outer: Lfp,
        args: &[Value],
        bh: Option<BlockHandler>,
    ) -> Result<Value> {
        let Some((recv, rest)) = args.split_first() else {
            return Err(MonorubyErr::argumenterr("no receiver given"));
        };
        self.dispatch_symbol_proc(globals, symbol, outer, *recv, rest, bh, None)
    }

    ///
    /// `recv.symbol(*args, &bh)` for a proc with `Symbol#to_proc`'s body
    /// over *outer* — the one dispatch behind `&:sym`, shared by a yield
    /// to it, `Proc#call` on it and `symbol_to_proc_body` (the general
    /// entry). Two kinds of proc share the body:
    ///
    /// - `Symbol#to_proc`'s own, which is also what a `&:sym` passes from
    ///   a scope with no refinement active: `rb_sym_proc_call`, a call
    ///   with `CALL_PUBLIC` looked up as `public_send` does, under the
    ///   refinements of the nearest Ruby frame
    ///   ([`Self::ruby_level_refinements`]); a private or protected method
    ///   is refused.
    /// - the one a `&:sym` written where refinements are active becomes at
    ///   the call site (`Globals::refined_symbol_proc`, CRuby's
    ///   `refine_sym_proc_call`): the method that scope's refinements
    ///   give, whoever yields to it, called with no visibility check.
    ///
    pub(crate) fn dispatch_symbol_proc(
        &mut self,
        globals: &mut Globals,
        symbol: IdentId,
        outer: Lfp,
        recv: Value,
        args: &[Value],
        bh: Option<BlockHandler>,
        kw: Option<Hashmap>,
    ) -> Result<Value> {
        // `&:sym` is a *call site*, and like every other call site it
        // deserves an inline cache: `ary.map(&:to_s)` asks for one symbol
        // on one class per element, and the lookup was what made it cost
        // an explicit `public_send` per element rather than a plain call.
        // (Only while no refinement is active anywhere, so never for a
        // refined proc.)
        if let Some(func_id) = self.symbol_proc_method(globals, symbol, recv) {
            return self.invoke_func_inner(globals, func_id, recv, args, bh, kw);
        }
        self.dispatch_symbol_proc_slow(globals, symbol, outer, recv, args, bh, kw)
    }

    ///
    /// [`Self::dispatch_symbol_proc`] past its cache: a refined proc, a
    /// receiver whose `symbol` is not public or is absent, or the first
    /// call for this symbol and class.
    ///
    #[inline(never)]
    pub(super) fn dispatch_symbol_proc_slow(
        &mut self,
        globals: &mut Globals,
        symbol: IdentId,
        outer: Lfp,
        recv: Value,
        args: &[Value],
        bh: Option<BlockHandler>,
        kw: Option<Hashmap>,
    ) -> Result<Value> {
        if let Some(func_id) = self.symbol_proc_method_slow(globals, symbol, recv) {
            return self.invoke_func_inner(globals, func_id, recv, args, bh, kw);
        }
        if let Some(set) = globals.refined_symbol_proc_set(outer) {
            return self.invoke_method_in(globals, symbol, recv, args, bh, kw, true, set);
        }
        // A private or protected method is refused whatever frame the call
        // comes from — a yield from a Ruby `tap` has the receiver itself
        // for `self`, which the ordinary protected rule would let through.
        // As `public_send` does, the refusal goes to `method_missing`, so
        // a receiver that handles it sees the name, and the default one
        // words the NoMethodError by the visibility.
        //
        // Under the refinements of the nearest Ruby frame, as `public_send`
        // looks up — see `Self::ruby_level_refinements`.
        // (`symbol_proc_method` answered above unless a refinement is
        // active somewhere.)
        let set = self.ruby_level_refinements(globals);
        if let Some(entry) = globals
            .store
            .check_method_with_refinements(recv.class(), symbol, set)
            && matches!(
                entry.visibility(),
                Visibility::Private | Visibility::Protected
            )
        {
            let mut mm_args = Vec::with_capacity(args.len() + 1);
            mm_args.push(Value::symbol(symbol));
            mm_args.extend_from_slice(args);
            self.reset_method_missing_vcall_in(symbol, set);
            return self.invoke_method_inner(
                globals,
                IdentId::METHOD_MISSING,
                recv,
                &mm_args,
                bh,
                kw,
            );
        }
        self.invoke_method_in(globals, symbol, recv, args, bh, kw, false, set)
    }

    ///
    /// The public method `symbol` names on `recv`, from the one-entry
    /// cache in `Globals`.
    ///
    /// `None` whenever the plain path must run instead: a receiver whose
    /// `symbol` is private, protected or absent (the refusal and the
    /// `method_missing` fallback are `dispatch_symbol_proc`'s to
    /// produce, and are not worth caching), or an active refinement, which
    /// makes the resolution depend on the calling scope rather than on the
    /// receiver's class alone. Only a *public* method is cached: the cache
    /// is keyed by the receiver's class alone, so an entry that a
    /// frame-dependent visibility rule let in would serve every later
    /// caller, whatever its frame.
    ///
    /// This is the cache probe alone, small enough to inline into each
    /// caller; a miss is [`Self::symbol_proc_method_slow`]'s.
    ///
    #[inline]
    pub(crate) fn symbol_proc_method(
        &mut self,
        globals: &mut Globals,
        symbol: IdentId,
        recv: Value,
    ) -> Option<FuncId> {
        if globals.store.refinements().is_active() {
            return None;
        }
        // The *real* class, not `class_for_ic`: the latter answers
        // `BOOL_CLASS` for both `true` and `false`, and `find_method` falls
        // back to a per-class lookup when the two resolve differently — so
        // a shared key could hand `false` the method it resolved for
        // `true`.
        globals.cached_symbol_method(symbol, recv.class(), Globals::class_version())
    }

    ///
    /// [`Self::symbol_proc_method`] for `yield recv` at the site *callid*:
    /// the same probe, which also keeps the site's `SymbolTwin` current —
    /// on a miss too, where the caller goes on to the plain path.
    ///
    #[inline(always)]
    pub(crate) fn symbol_proc_method_at(
        &mut self,
        globals: &mut Globals,
        symbol: IdentId,
        recv: Value,
        callid: CallSiteId,
    ) -> Option<FuncId> {
        if !globals.store.refinements().is_active()
            && let Some(func_id) = globals.cached_symbol_method_at(
                symbol,
                recv.class(),
                Globals::class_version(),
                callid,
            )
        {
            return Some(func_id);
        }
        globals.note_symbol_yield_miss(symbol, recv, callid)
    }

    ///
    /// Resolve `symbol` on `recv` and record it for
    /// [`Self::symbol_proc_method`], under the same conditions.
    ///
    pub(super) fn symbol_proc_method_slow(
        &mut self,
        globals: &mut Globals,
        symbol: IdentId,
        recv: Value,
    ) -> Option<FuncId> {
        if globals.store.refinements().is_active() {
            return None;
        }
        let class_id = recv.class();
        let class_version = Globals::class_version();
        let entry = globals.check_method_for_class(class_id, symbol)?;
        if entry.visibility() != Visibility::Public {
            return None;
        }
        let func_id = entry.func_id()?;
        globals.cache_symbol_method(symbol, class_id, class_version, func_id);
        Some(func_id)
    }

    // NOTE: there is deliberately no generic Rust-side safepoint helper
    // here. Callee-entry polls (`vm_init` / JIT `InitMethod`) fire on
    // every `invoke_method` / `invoke_block` dispatch, so native
    // iteration loops get a per-iteration safepoint for free. Adding a
    // GC point directly in the generic invoke paths is forbidden: Rust
    // callers hold unrooted heap `Value`s in locals across these calls
    // (e.g. `File.open {}`'s `block_close` receiver), and such a poll
    // corrupted them. The entry poll runs *inside* the callee frame,
    // after all arguments are homed into rooted slots, which is why it
    // is safe where a caller-side poll is not.

    /// Run a block with *self_val* as its `self` and *scope* as the
    /// definition scope of its frame.
    pub(crate) fn invoke_block_with_self(
        &mut self,
        globals: &mut Globals,
        data: &ProcData,
        self_val: Value,
        scope: ScopeWord,
        args: &[Value],
        kw: Option<Hashmap>,
    ) -> Result<Value> {
        self.block_scope = scope.as_value();
        if let Some(func_id) = data.func_id()
            && let Some(iseq) = globals.store[func_id].is_iseq()
            && (globals.store[iseq].late_toggle.is_some()
                || globals.store[iseq].standing_toggle().is_some())
        {
            globals.store[iseq].late_toggle = None;
            globals.store[iseq].set_standing_toggle(None);
        }
        // The eval of a trap command in the frame that polls
        // (`Self::at_poll_site`) is that frame's callee, at the poll.
        let invoker = if std::mem::take(&mut self.armed_site) {
            globals.invokers.block_with_self_at_site
        } else {
            globals.invokers.block_with_self
        };
        let mark = self.jit_helper_cfp;
        let res = invoker(
            self,
            globals,
            data as _,
            self_val,
            args.as_ptr(),
            args.len(),
            kw,
        );
        self.jit_helper_cfp = mark;
        res.ok_or_else(|| self.take_error())
    }

    pub(crate) fn module_eval(
        &mut self,
        globals: &mut Globals,
        module: Module,
        bh: BlockHandler,
    ) -> Result<Value> {
        let data = self.get_block_data(globals, bh)?;
        // A `def` in the block lands on the module, but `module Foo; end`
        // / `X = ...` use the block's captured lexical scope.
        self.invoke_block_with_self(
            globals,
            &data,
            module.get(),
            ScopeWord::CLASS_EVAL,
            &[module.get()],
            None,
        )
    }

    #[inline]
    pub(crate) fn invoke_block_once(
        &mut self,
        globals: &mut Globals,
        bh: BlockHandler,
        args: &[Value],
    ) -> Result<Value> {
        let data = self.get_block_data(globals, bh)?;
        self.invoke_block(globals, &data, args)
    }

    pub(crate) fn invoke_block_iter1(
        &mut self,
        globals: &mut Globals,
        bh: BlockHandler,
        iter: impl Iterator<Item = Value>,
    ) -> Result<()> {
        let data = self.get_block_data(globals, bh)?;
        for val in iter {
            self.invoke_block(globals, &data, &[val])?;
        }
        Ok(())
    }

    pub(crate) fn invoke_block_map1(
        &mut self,
        globals: &mut Globals,
        bh: BlockHandler,
        iter: impl Iterator<Item = Value>,
        size_hint: impl Into<Option<usize>>,
    ) -> Result<Value> {
        fn inner(
            vm: &mut Executor,
            globals: &mut Globals,
            data: &ProcData,
            iter: impl Iterator<Item = Value>,
        ) -> Result<()> {
            for v in iter {
                let res = vm.invoke_block(globals, data, &[v])?;
                vm.temp_array_push(res);
            }
            Ok(())
        }
        let data = self.get_block_data(globals, bh)?;
        self.temp_array_new(size_hint);
        let res = inner(self, globals, &data, iter);
        let v = self.temp_pop();
        res?;
        Ok(v)
    }

    pub(crate) fn invoke_block_flat_map1(
        &mut self,
        globals: &mut Globals,
        bh: BlockHandler,
        iter: impl Iterator<Item = Value>,
        size_hint: impl Into<Option<usize>>,
    ) -> Result<Value> {
        fn inner(
            vm: &mut Executor,
            globals: &mut Globals,
            data: &ProcData,
            iter: impl Iterator<Item = Value>,
        ) -> Result<()> {
            for v in iter {
                let res = vm.invoke_block(globals, &data, &[v])?;
                if let Some(ary) = res.try_array_ty() {
                    vm.temp_array_extend_from_slice(&ary);
                } else {
                    vm.temp_array_push(res);
                }
            }
            Ok(())
        }
        let data = self.get_block_data(globals, bh)?;
        self.temp_array_new(size_hint);
        let res = inner(self, globals, &data, iter);
        let v = self.temp_pop();
        res?;
        Ok(v)
    }

    ///
    /// Invoke proc.
    ///
    pub(crate) fn invoke_proc(
        &mut self,
        globals: &mut Globals,
        proc: &ProcInner,
        args: &[Value],
    ) -> Result<Value> {
        self.invoke_proc_with_block(globals, proc, args, None, None)
    }

    /// Inlined for `Enumerator::Yielder#<<`, which comes here once per
    /// element.
    #[inline(always)]
    pub(crate) fn invoke_proc_with_block(
        &mut self,
        globals: &mut Globals,
        proc: &ProcInner,
        args: &[Value],
        bh: Option<BlockHandler>,
        kw: Option<Hashmap>,
    ) -> Result<Value> {
        let proc = ProcData::from_proc(proc);
        // A proxy BlockHandler encodes its lexical scope as "walk N
        // prev-cfps from the callee's frame". `invoke_func` applies
        // `.delegate()` (+1) when entering a Ruby method so that the
        // callee can walk back to the caller. But invoking a Proc body
        // via Proc#call adds an extra cfp layer (the Proc body itself
        // sits on top of the Proc#call builtin frame), so we need one
        // more `.delegate()` here. Without it, `block_arg` inside the
        // invoked body walks back one frame short and ends up with a
        // Proc#call (Builtin) lfp as the block's outer — which later
        // panics in `as_iseq()` during constant lookup.
        let block_val = match bh {
            Some(handler) => handler.delegate().get(),
            None => Value::nil(),
        };
        let invoker = self.block_invoker(globals);
        let mark = self.jit_helper_cfp;
        let res = invoker(
            self,
            globals,
            &proc,
            block_val,
            args.as_ptr(),
            args.len(),
            kw,
        );
        self.jit_helper_cfp = mark;
        res.ok_or_else(|| {
            let err = self.take_error();
            // A `return` inside a (non-lambda) Proc unwinds to the method
            // that created it. If that method's frame is still on the
            // stack, let the `MethodReturn` keep propagating so it exits
            // there (a non-local return — `proc { return }.call`, or a
            // "long return" flowing through an intervening `Proc#call`).
            // If the creation-site method has already returned, the frame
            // is gone and the return is a `LocalJumpError`.
            if let MonorubyErrKind::MethodReturn(val, target_lfp) = err.kind() {
                if self.is_frame_on_stack(*target_lfp) {
                    err
                } else {
                    MonorubyErr::localjumperr_with_val("unexpected return", *val)
                }
            } else {
                err
            }
        })
    }

    /// `receiver.method(*args)` if the receiver has such a method, found
    /// as native code finds it (CRuby's `rb_check_funcall` without the
    /// `respond_to?` probe: no refinement, any visibility).
    pub(crate) fn invoke_method_if_exists(
        &mut self,
        globals: &mut Globals,
        method: IdentId,
        receiver: Value,
        args: &[Value],
        bh: Option<BlockHandler>,
        kw_args: Option<Hashmap>,
    ) -> Result<Option<Value>> {
        self.invoke_method_if_exists_in(
            globals,
            method,
            receiver,
            args,
            bh,
            kw_args,
            RefinementSetId::EMPTY,
        )
    }

    /// [`Self::invoke_method_if_exists`] as seen from a scope whose
    /// activated refinements are *set*.
    pub(super) fn invoke_method_if_exists_in(
        &mut self,
        globals: &mut Globals,
        method: IdentId,
        receiver: Value,
        args: &[Value],
        bh: Option<BlockHandler>,
        kw_args: Option<Hashmap>,
        set: RefinementSetId,
    ) -> Result<Option<Value>> {
        let func_id = globals
            .store
            .check_method_with_refinements(receiver.class(), method, set)
            .and_then(|entry| entry.func_id());
        Ok(match func_id {
            Some(func_id) => {
                Some(self.invoke_func_named(globals, func_id, method, receiver, args, bh, kw_args)?)
            }
            None => None,
        })
    }

    /// `obj.to_proc` for a `&obj` block argument, if `obj` has one: under
    /// the refinements of the scope that wrote the `&`
    /// ([`Self::ruby_level_refinements`]), where CRuby makes this call.
    pub(super) fn block_arg_to_proc(&mut self, globals: &mut Globals, obj: Value) -> Result<Option<Value>> {
        let set = self.ruby_level_refinements(globals);
        self.invoke_method_if_exists_in(globals, IdentId::TO_PROC, obj, &[], None, None, set)
    }

    ///
    /// Invoke func with *args*: Args.
    ///
    pub(crate) fn invoke_func(
        &mut self,
        globals: &mut Globals,
        func_id: FuncId,
        receiver: Value,
        args: &[Value],
        bh: Option<BlockHandler>,
        kw_args: Option<Hashmap>,
    ) -> Option<Value> {
        // A method whose body is a single literal (`def respond_to_missing?
        // (n, p) = false`, `def frozen? = true`, an empty `def m; end`)
        // observes neither its receiver, its arguments, nor its block:
        // answer it from the ISeq's `ConstReturn` hint without entering
        // the invoker, exactly as the JIT folds such call sites and the
        // wrapper fast-returns them. The invoker's only observable work
        // for such a body is the arity check, so the shortcut applies
        // only when the positional count binds and no keywords are in
        // play on either side (a required keyword, or keywords passed to
        // a method without any, must still raise through the normal
        // path). Blocks are excluded for the reason the wrapper excludes
        // them: iterator loops rely on the block's entry safepoint.
        let func = &globals.store[func_id];
        if let Some(iseq) = func.is_iseq()
            && func.is_not_block()
            && kw_args.is_none()
            && func.no_keyword()
            && func.positional_arity_ok(args.len())
        {
            match globals.store[iseq].hint {
                ISeqHint::ConstReturn(v) => return Some(v.into()),
                // The same, for a body that hands back one of its
                // arguments: the arity check above is what guarantees the
                // slice holds it.
                ISeqHint::ArgReturn(n) if args.len() > n => return Some(args[n]),
                _ => {}
            }
        }
        // `super` in a `define_method` body needs to know which of the
        // methods made from the body this is.
        let saved_func = self.invoked_func;
        if matches!(func.kind, FuncKind::Proc(_))
            && !saved_func.is_some_and(|f| f.func_id == func_id && f.from == self.cfp)
        {
            self.invoked_func = Some(InvokedFunc {
                func_id,
                from: self.cfp,
                name: None,
                place: None,
                outer: saved_func.as_ref().map(std::ptr::NonNull::from),
            });
        }
        let bh = bh.map(|bh| bh.delegate());
        let kw_ext = kw_args.is_some() && globals.ext.note_kw_entry(func_id);
        // The call an operator's generic helper makes for the operator
        // (`Self::at_site`) leaves the operator's pc under the callee, as
        // the call site; any other gets no call site. `site_pc` still
        // holds that pc: no Ruby code has run since the helper was
        // entered.
        let invoker = if std::mem::take(&mut self.armed_site) {
            globals.invokers.method_at_site
        } else {
            globals.invokers.method
        };
        // A frameless helper of compiled code may be calling this method
        // (`jit_helper_cfp`): compiled code the callee runs sets and clears
        // the mark around its own helpers, so put the caller's back.
        let mark = self.jit_helper_cfp;
        let res = invoker(
            self,
            globals,
            func_id,
            receiver,
            args.as_ptr(),
            args.len(),
            bh,
            kw_args,
        );
        self.jit_helper_cfp = mark;
        self.invoked_func = saved_func;
        if kw_ext {
            // Taken by the trampoline on entry; dropped here should the
            // invoker have failed before reaching it.
            globals.ext.clear_kw_entry();
        }
        res
    }

    ///
    /// Run `f`, the part of an operator's generic helper that calls a
    /// method for the operator — the receiver's `==`, the `coerce` of a
    /// `+` — so that the first method it invokes has the operator as its
    /// call site: the callee's frame is entered through
    /// `Invokers::method_at_site`, with `site_pc` (the operator's pc, as
    /// the VM or the JIT code left it on calling the helper) in its
    /// cont-frame slot. `caller` and backtraces then show the line of the
    /// operator for the frame that wrote it, and a native callee at that
    /// line, where they showed the line of the `def` and `<internal>`
    /// (#1982).
    ///
    /// For the helpers the instructions listed at the `site_pc` field
    /// call. Run from a builtin instead, the pc is a stale one, and nobody reads it: it is
    /// looked at only under a Ruby frame whose bytecode contains it.
    ///
    #[inline]
    pub(crate) fn at_site<T>(&mut self, f: impl FnOnce(&mut Self) -> T) -> T {
        self.armed_site = true;
        let res = f(self);
        self.armed_site = false;
        res
    }

    ///
    /// The invoker for a block about to run: the one that leaves
    /// [`Self::site_pc`] under the block as its call site when a helper
    /// armed it ([`Self::at_site`]) — a Hash's default proc reached from
    /// `h[k]` (#2285) — the plain one otherwise. Like the method invoker,
    /// it takes the arm: only the first invocation is the instruction's.
    ///
    #[inline]
    pub(super) fn block_invoker(&mut self, globals: &Globals) -> BlockInvoker {
        if std::mem::take(&mut self.armed_site) {
            globals.invokers.block_at_site
        } else {
            globals.invokers.block
        }
    }

    /// [`Self::site_pc`] as a helper finds it on entry, for
    /// [`Self::at_site_pc`].
    #[inline]
    pub(crate) fn site_pc(&self) -> usize {
        self.site_pc
    }

    ///
    /// [`Self::at_site`] with `site_pc` (what [`Self::site_pc`] read on
    /// entry to the helper) put back first: for a helper that calls more
    /// than one method for its instruction — each interpolated value's
    /// `to_s`, each element's `===` of a `when *list`, `coerce` and then
    /// the operator — since a method it called may have run an operator
    /// of its own, which left its own pc there.
    ///
    #[inline]
    pub(crate) fn at_site_pc<T>(&mut self, site_pc: usize, f: impl FnOnce(&mut Self) -> T) -> T {
        self.site_pc = site_pc;
        self.at_site(f)
    }

    ///
    /// Run `f`, which calls what a safepoint poll runs in place — a
    /// signal handler, the String command of a `trap`, a finalizer — so
    /// that the frame that polls is its caller at the poll's instruction
    /// (*site*), as a frame is at the call it makes: `caller` in the
    /// handler shows the interrupted line for it (#3361). A poll from
    /// Rust code leaves the callee no call site; the frame below it is
    /// then a native method's, which has the pc of its own call.
    ///
    pub(crate) fn at_poll_site<T>(&mut self, site: PollSite, f: impl FnOnce(&mut Self) -> T) -> T {
        match site.pc() {
            Some(pc) => self.at_site_pc(pc.as_ptr() as usize, f),
            None => f(self),
        }
    }

    /// [`Self::invoke_method_op`] under [`Self::at_site`].
    pub(crate) fn invoke_method_at_site(
        &mut self,
        globals: &mut Globals,
        method: IdentId,
        is_func_call: bool,
        receiver: Value,
        args: &[Value],
    ) -> Option<Value> {
        self.at_site(|vm| vm.invoke_method_op(globals, method, is_func_call, receiver, args))
    }

    ///
    /// [`Self::invoke_method`] for an operator written at a call site,
    /// `is_func_call` saying whether its receiver is `self`: such a call
    /// (`self + 1`, `-self`, `self[i]`) is a function call as any call
    /// on `self` is, and a `NoMethodError` it ends in says so
    /// (`private_call?`).
    ///
    pub(crate) fn invoke_method_op(
        &mut self,
        globals: &mut Globals,
        method: IdentId,
        is_func_call: bool,
        receiver: Value,
        args: &[Value],
    ) -> Option<Value> {
        let missing = if is_func_call {
            MethodMissingStyle::FCall
        } else {
            MethodMissingStyle::Plain
        };
        self.invoke_method_styled(
            globals,
            method,
            is_func_call,
            receiver,
            args,
            None,
            None,
            missing,
            true,
        )
    }

    pub(crate) fn invoke_func_inner(
        &mut self,
        globals: &mut Globals,
        func_id: FuncId,
        receiver: Value,
        args: &[Value],
        bh: Option<BlockHandler>,
        kw_args: Option<Hashmap>,
    ) -> Result<Value> {
        self.invoke_func(globals, func_id, receiver, args, bh, kw_args)
            .ok_or_else(|| self.take_error())
    }

    /// [`Self::invoke_func_inner`] for a call of the method *name* of the
    /// receiver's class: noted in `invoked_func` for the duration (see the
    /// field's doc).
    pub(crate) fn invoke_func_named(
        &mut self,
        globals: &mut Globals,
        func_id: FuncId,
        name: IdentId,
        receiver: Value,
        args: &[Value],
        bh: Option<BlockHandler>,
        kw_args: Option<Hashmap>,
    ) -> Result<Value> {
        let saved = self.invoked_func;
        self.invoked_func = Some(InvokedFunc {
            func_id,
            from: self.cfp,
            name: Some(name),
            place: None,
            outer: saved.as_ref().map(std::ptr::NonNull::from),
        });
        let res = self.invoke_func_inner(globals, func_id, receiver, args, bh, kw_args);
        self.invoked_func = saved;
        res
    }

    /// [`Self::invoke_func_inner`] for a call through a Method object,
    /// *found* under a name at a place of the ancestor chain: it enters
    /// *func_id* itself, whatever that name finds in the receiver's class.
    /// Noted as in [`Self::invoke_func_named`].
    pub(crate) fn invoke_method_object_func(
        &mut self,
        globals: &mut Globals,
        func_id: FuncId,
        found: (IdentId, MethodPlace),
        receiver: Value,
        args: &[Value],
        bh: Option<BlockHandler>,
        kw_args: Option<Hashmap>,
    ) -> Result<Value> {
        let saved = self.invoked_func;
        self.invoked_func = Some(InvokedFunc {
            func_id,
            from: self.cfp,
            name: Some(found.0),
            place: Some(found.1),
            outer: saved.as_ref().map(std::ptr::NonNull::from),
        });
        let res = self.invoke_func_inner(globals, func_id, receiver, args, bh, kw_args);
        self.invoked_func = saved;
        res
    }

    /// The dispatch through an invoker that entered the method whose
    /// frame's caller is *from*, or else the innermost one that satisfies
    /// *runs_body*, among those that noted anything and are still on the
    /// stack. See the `invoked_func` field.
    pub(crate) fn invoked_func(
        &self,
        from: Option<Cfp>,
        runs_body: impl Fn(FuncId) -> bool,
    ) -> Option<InvokedFunc> {
        let mut innermost = None;
        let mut next = self.invoked_func;
        while let Some(noted) = next {
            if runs_body(noted.func_id) {
                if noted.from == from {
                    return Some(noted);
                }
                innermost.get_or_insert(noted);
            }
            // SAFETY: a local of a function of this executor that has not
            // returned: it puts the note back as it does.
            next = noted.outer.map(|outer| unsafe { *outer.as_ref() });
        }
        innermost
    }
}
