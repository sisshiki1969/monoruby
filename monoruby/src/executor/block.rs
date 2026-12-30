//!
//! Block handlers and the objects made from them: procs, lambdas,
//! bindings and enumerators.
//!

use super::*;

impl Executor {
    /// Resolve the "straightforward" shape of a `BlockHandler` into the
    /// `(outer_lfp, func_id)` pair that both Proc construction and
    /// transient ProcData dispatch need.
    ///
    /// Handles three handler variants that don't require invoking any
    /// Ruby-level code:
    ///   * Proxy `(fid, depth)`: walk `depth` prev-cfps from `cfp` and
    ///     return `(cfp.lfp(), fid)`. The resulting lfp may be on the
    ///     stack; callers that need a long-lived reference must
    ///     `move_frame_to_heap` it.
    ///   * Proc: return `(proc.outer_lfp, proc.func_id)`. The outer is
    ///     already heap-allocated. `None` outer (not currently produced
    ///     by our constructors) is not handled here and the caller
    ///     should special-case it.
    ///   * Symbol (`&:sym`, carried lazily through the block slot):
    ///     build a fresh heap frame with the symbol as `self` and pair
    ///     it with `SYMBOL_TO_PROC_BODY_FUNCID`, matching what
    ///     `Symbol#to_proc` would produce.
    ///
    /// Returns `None` for anything else (e.g. an object whose `to_proc`
    /// would need to be invoked); the caller decides whether to fall
    /// back to method dispatch or raise.
    pub(super) fn resolve_block_target(
        &self,
        globals: &mut Globals,
        cfp: Cfp,
        bh: BlockHandler,
    ) -> Option<(Lfp, FuncId)> {
        if let Some((fid, depth)) = bh.try_proxy() {
            let mut vm: &Executor = self;
            let mut cfp = cfp;
            for _ in 0..depth {
                (vm, cfp) = Self::prev_cfp(vm, cfp);
            }
            Some((cfp.lfp(), fid))
        } else if let Some(proc) = bh.try_proc() {
            proc.outer_lfp().map(|outer| (outer, proc.func_id()))
        } else if let Some(symbol) = bh.try_symbol() {
            // The frame is per-symbol and immutable (`self` is the
            // symbol, nothing else), so it is built once and shared —
            // this resolution runs on every yield.
            Some((
                globals.symbol_proc_frame(symbol),
                SYMBOL_TO_PROC_BODY_FUNCID,
            ))
        } else {
            None
        }
    }

    /// Build a transient `ProcData` (for yield-style dispatch) from a
    /// BlockHandler. Falls back to invoking `to_proc` on arbitrary
    /// objects if none of the handler fast-paths apply.
    pub(crate) fn get_block_data(
        &mut self,
        globals: &mut Globals,
        bh: BlockHandler,
    ) -> Result<ProcData> {
        self.get_block_data_at(globals, bh, self.cfp())
    }

    /// Like [`Self::get_block_data`], but resolves a `BlockArgProxy`'s
    /// frame-relative depth against `cfp` instead of the current frame.
    /// For native helpers that read a block handler out of their
    /// *caller's* frame: the proxy depth is relative to the frame the
    /// handler was read from, so it must be resolved from there —
    /// resolving from the deeper native frame lands one frame short and
    /// mis-targets `break` (LocalJumpError in the wrong frame).
    pub(crate) fn get_block_data_at(
        &mut self,
        globals: &mut Globals,
        bh: BlockHandler,
        cfp: Cfp,
    ) -> Result<ProcData> {
        if let Some((outer, fid)) = self.resolve_block_target(globals, cfp, bh) {
            // outer is left un-moved: ProcData is transient and the
            // dispatch runs immediately, so the on-stack frame (for
            // proxy) is still live.
            return Ok(ProcData::new(outer, fid));
        }
        // General `to_proc` fallback: covers user-defined classes that
        // implement `to_proc` (e.g. Method#to_proc).
        if let Some(proc) = self.block_arg_to_proc(globals, bh.0)?
            && let Some(proc) = proc.is_proc()
        {
            // Nothing the collector scans holds the new Proc (or the frame
            // it closes over) while the caller runs Ruby between its calls,
            // so keep it in the block slot of the frame that holds the
            // handler, as `block_param_proc` does, which also spares later
            // `#to_proc` calls there (CRuby converts `&obj` once). That is
            // `cfp`'s frame, or for a `yield` written inside a block, the
            // method frame `get_block` reads the handler from.
            let lfp = cfp.lfp();
            for lfp in [lfp, lfp.yield_home()] {
                if lfp.block().is_some_and(|b| b.get().id() == bh.get().id()) {
                    lfp.set_block(Some(BlockHandler::new(proc.into())));
                }
            }
            return Ok(ProcData::from_proc(&proc));
        }
        Err(MonorubyErr::wrong_argument_type(globals, bh.0, "Proc"))
    }

    pub(crate) fn generate_proc(
        &mut self,
        globals: &mut Globals,
        bh: BlockHandler,
        pc: BytecodePtr,
    ) -> Result<Proc> {
        self.generate_proc_inner(globals, self.cfp(), bh, pc)
    }

    /// [`Self::generate_proc`] for a function of the core that makes a
    /// Proc of its block where its C original calls the block as it is
    /// (`Enumerator#with_index`): to the frames this moves to the heap,
    /// nothing happened ([`Self::materialize_escaped_block_handlers`]).
    pub(crate) fn generate_proc_for_core(
        &mut self,
        globals: &mut Globals,
        bh: BlockHandler,
        pc: BytecodePtr,
    ) -> Result<Proc> {
        self.generate_proc_by(globals, self.cfp(), bh, pc, true)
    }

    /// Whether the Proc the running frame is making is one CRuby does not
    /// make: the frame is a method of the core written in Ruby, C in
    /// CRuby, which reads its block parameter where the C function calls
    /// the block. The exceptions are the methods whose C originals make
    /// that Proc too: `Enumerator::Chain#each`
    /// (`ISeqInfo::block_as_proc`) and the ones of a file that says so
    /// (`SourceInfo::block_procs`: `Enumerator::Lazy`).
    fn makes_proc_for_core(&self, globals: &Globals) -> bool {
        let lfp = self.cfp().lfp();
        let meta = lfp.meta();
        let store = &globals.store;
        meta.is_internal_builtin()
            && !store[meta.func_id()].is_iseq().is_some_and(|iseq| {
                store[iseq].sourceinfo.block_procs || store[store[iseq].mother().0].block_as_proc
            })
    }

    /// Build a long-lived `Proc` from a BlockHandler. The resulting
    /// Proc may outlive the current frame, so any on-stack outer lfp
    /// is moved to the heap here.
    ///
    /// `BlockHandler` can hold an arbitrary `Value` because the
    /// bytecode for `&expr` (when `expr` isn't a Lambda / LocalVar)
    /// pushes the raw expression result without a `to_proc`
    /// conversion, and `set_frame_block` wraps it as-is. So in
    /// addition to the proxy / Proc / Symbol fast paths, we fall
    /// back to invoking `to_proc` on the value — covering Method
    /// objects (`Method#to_proc` returns a Proc) and any user class
    /// that implements `to_proc`. This mirrors `get_block_data`'s
    /// fallback so `define_method(:m, &Time.method(:now))` and the
    /// `&blk` proxy promotion behave consistently with `yield`.
    pub(crate) fn generate_proc_inner(
        &mut self,
        globals: &mut Globals,
        cfp: Cfp,
        bh: BlockHandler,
        pc: BytecodePtr,
    ) -> Result<Proc> {
        let for_core = self.makes_proc_for_core(globals);
        self.generate_proc_by(globals, cfp, bh, pc, for_core)
    }

    /// [`Self::generate_proc_inner`], with *for_core* saying whether the
    /// Proc is one CRuby does not make ([`Self::makes_proc_for_core`]).
    fn generate_proc_by(
        &mut self,
        globals: &mut Globals,
        cfp: Cfp,
        bh: BlockHandler,
        pc: BytecodePtr,
        for_core: bool,
    ) -> Result<Proc> {
        // Already-materialized Proc: keep the identity (Ruby-visible
        // object) rather than reconstructing.
        if let Some(proc) = bh.try_proc() {
            return Ok(proc);
        }
        if let Some((outer, fid)) = self.resolve_block_target(globals, cfp, bh) {
            // move_frame_to_heap is a no-op when `outer` is already on
            // the heap (Symbol case). For the proxy case it promotes
            // the stack frame so the Proc can be used past the current
            // call.
            let outer = outer.move_frame_to_heap();
            self.rekey_promoted_deferrals();
            crate::codegen::runtime::record_super_position(self, globals, outer);
            self.materialize_block_handlers(globals, outer, pc, for_core);
            return Ok(Proc::from_outer(outer, fid, pc));
        }
        // `to_proc` fallback (Method#to_proc, user classes with #to_proc,
        // ...).
        let set = self.ruby_level_refinements(globals);
        self.block_arg_to_proc_in(globals, bh.0, set)
    }

    /// `obj.to_proc` for a `&obj` block argument, under the refinement set
    /// *set* of the scope that wrote the `&`. Matches CRuby's `&obj`
    /// coercion (`vm_to_proc`): a `#to_proc` of any visibility is called,
    /// and without one the conversion protocol asks `method_missing`
    /// ([`check_funcall`], where a `nil` answer means "no conversion"). A
    /// non-Proc result and a missing `#to_proc` both raise TypeError.
    pub(crate) fn block_arg_to_proc_in(
        &mut self,
        globals: &mut Globals,
        obj: Value,
        set: RefinementSetId,
    ) -> Result<Proc> {
        let result = match self.invoke_method_if_exists_in(
            globals,
            IdentId::TO_PROC,
            obj,
            &[],
            None,
            None,
            set,
        )? {
            Some(result) => Some(result),
            None => crate::coerce::check_funcall(self, globals, obj, IdentId::TO_PROC)?
                .filter(|v| !v.is_nil()),
        };
        if let Some(result) = result {
            if let Some(proc) = result.is_proc() {
                return Ok(proc);
            }
            // `#to_proc` returned a non-Proc:
            // `can't convert X to Proc (X#to_proc gives Y)`.
            return Err(MonorubyErr::cant_convert_error(
                &globals.store,
                obj,
                result,
                "Proc",
                IdentId::TO_PROC,
            ));
        }
        // No `#to_proc`: `no implicit conversion of X into Proc`, X a
        // class name even for `true` / `false`.
        Err(MonorubyErr::typeerr(format!(
            "no implicit conversion of {} into Proc",
            obj.get_real_class_name(&globals.store)
        ))
        .quoting(&globals.store, obj))
    }

    /// [`Self::block_arg_to_proc_in`] for the `&obj` written at *pc* of
    /// the running frame, which a warning raised on the way reports as
    /// its location ([`Self::protocol_site_location`]).
    pub(crate) fn block_arg_to_proc_at(
        &mut self,
        globals: &mut Globals,
        obj: Value,
        set: RefinementSetId,
        pc: BytecodePtr,
    ) -> Result<Proc> {
        self.at_protocol_site(pc, |vm| vm.block_arg_to_proc_in(globals, obj, set))
    }

    /// Run `f`, the protocol of the instruction at *pc* of the running
    /// frame (an `&obj` conversion, a `defined?(recv.m)`), so that a
    /// warning raised on the way reports that line
    /// ([`Self::protocol_site_location`]).
    pub(crate) fn at_protocol_site<T>(
        &mut self,
        pc: BytecodePtr,
        f: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let outer = self.protocol_site.replace((self.cfp().lfp(), pc));
        let res = f(self);
        self.protocol_site = outer;
        res
    }

    /// The `file:line` of the instruction whose protocol the running
    /// frame is in the middle of, if it is one
    /// ([`Self::at_protocol_site`]).
    pub(crate) fn protocol_site_location(&self, globals: &Globals) -> Option<String> {
        let (lfp, pc) = self.protocol_site?;
        if self.cfp().lfp() != lfp {
            return None;
        }
        globals.store.location_of_pc(self.cfp(), pc)
    }

    /// The block of the frame `lfp`, a method some levels out from the
    /// current frame, as the block handler of a call made from the current
    /// frame (`&block` forwarded from inside a nested block).
    ///
    /// A proxy handler is relative to the frame that owns it, so it is
    /// re-encoded relative to the callee by counting the live control
    /// frames between the current one and `lfp`'s: `resolve_block_target`
    /// walks exactly that chain back when the callee yields. Nothing is
    /// materialized, so no frame is promoted to the heap. A Proc, a
    /// Symbol or any other handler is passed on as it is. Only when the
    /// depth does not fit a proxy does this fall back to the Proc
    /// (`block_param_proc`).
    pub(crate) fn forward_block_param(
        &mut self,
        globals: &mut Globals,
        lfp: Lfp,
        pc: BytecodePtr,
    ) -> Result<Value> {
        let bh = match lfp.block() {
            Some(bh) => bh,
            None => return Ok(Value::nil()),
        };
        let Some((fid, depth)) = bh.try_proxy() else {
            return Ok(bh.get());
        };
        let mut hops = 0usize;
        let mut cur = (&*self, self.cfp());
        while cur.1.lfp() != lfp {
            hops += 1;
            let Some(prev) = Executor::try_prev_cfp(cur.0, cur.1) else {
                return self.block_param_proc(globals, lfp, pc);
            };
            cur = prev;
        }
        // +1: the callee's frame, whose previous frame is this one.
        match u16::try_from(depth as usize + hops + 1) {
            Ok(depth) => Ok(BlockHandler::from_proxy(fid, depth).get()),
            Err(_) => self.block_param_proc(globals, lfp, pc),
        }
    }

    /// The block of the frame `lfp` as a value: `nil` without a block,
    /// else its Proc — materialized on the first read and cached back
    /// into the frame's block handler, so every read of a `&block`
    /// parameter answers the same object (`b.equal?(b)`), and `yield`
    /// and `&b` forwarding in that frame use the Proc from then on.
    pub(crate) fn block_param_proc(
        &mut self,
        globals: &mut Globals,
        lfp: Lfp,
        pc: BytecodePtr,
    ) -> Result<Value> {
        // `Lfp::block` answers `None` for both an absent and a nil handler.
        let bh = match lfp.block() {
            Some(bh) => bh,
            None => return Ok(Value::nil()),
        };
        // Already-materialized Proc: return it directly, *without*
        // locating the owner frame's Cfp. This is not just a shortcut:
        // when the owner frame belongs to a different execution context
        // — e.g. a `&block` parameter read from inside a thread
        // whose lexical home is a heap-promoted frame on the *main*
        // thread's chain — the dynamic-chain search below can never find
        // it (and walking past a thread root used to panic on
        // `parent_fiber.unwrap()`, aborting the whole process; see issue
        // #950). Cross-context handlers are always materialized when
        // their frame escapes to the heap
        // (`materialize_escaped_block_handlers`), so this early return
        // covers exactly those cases.
        if let Some(proc) = bh.try_proc() {
            return Ok(proc.into());
        }
        let cfp = if bh.try_proxy().is_none() {
            // Non-proxy handler (`&:sym`, or an arbitrary object coerced
            // through `#to_proc`): materializing it needs nothing from the
            // owner frame, and that frame may well be gone —
            // `def f(&b); ->{ b.call }; end` read from the returned lambda
            // is exactly this shape.
            self.cfp()
        } else {
            // Proxy handler: its (fid, depth) is relative to the frame
            // that owns it, so locate that frame's Cfp on the current
            // chain (crossing into parent fibers). A proxy owner is always
            // on the current chain — an escaped frame would have had its
            // handler materialized above — but walk defensively rather
            // than aborting the process on a violation.
            let mut owner = (&*self, self.cfp());
            while owner.1.lfp() != lfp {
                match Executor::try_prev_cfp(owner.0, owner.1) {
                    Some(prev) => owner = prev,
                    None => {
                        return Err(MonorubyErr::fatal(
                            "[BUG] block handler owner frame is not on the current frame chain",
                        ));
                    }
                }
            }
            owner.1
        };
        let proc = self.generate_proc_inner(globals, cfp, bh, pc)?;
        lfp.set_block(Some(BlockHandler::new(proc.into())));
        Ok(proc.into())
    }

    pub(crate) fn generate_lambda(
        &mut self,
        globals: &mut Globals,
        func_id: FuncId,
        pc: BytecodePtr,
    ) -> Proc {
        let outer_lfp = self.cfp().lfp().move_frame_to_heap();
        self.rekey_promoted_deferrals();
        crate::codegen::runtime::record_super_position(self, globals, outer_lfp);
        self.materialize_escaped_block_handlers(globals, outer_lfp, pc);
        Proc::from_outer(outer_lfp, func_id, pc)
    }

    /// A caller-relative (fixnum-encoded) block handler stored in a
    /// frame becomes unresolvable once the frame escapes to the heap
    /// and its defining call returns — but `yield` written in a
    /// `define_method` body or a long-lived Proc must still reach the
    /// captured method's block. Walk a freshly promoted outer chain
    /// and materialize such handlers into `Proc`s while the defining
    /// calls are still on the stack. Best-effort: a handler whose call
    /// frame is already gone (or whose coercion fails) is left as-is,
    /// preserving the previous behavior.
    ///
    /// CRuby does the same to a frame that moves to the heap
    /// (`vm_make_env_each`), and a method that hands such a block on
    /// with `&b` passes a Proc from then on, which `Hash#each` asks
    /// another question than a block
    /// (`kernel::yields_pair_as_values`). But monoruby moves frames
    /// CRuby does not have or does not move: a frame of the core
    /// written in Ruby, and the frames of a block that a method of the
    /// core made a Proc of for its own use
    /// ([`Self::makes_proc_for_core`]). The Proc put into one of those
    /// says so (`ProcInner::held_as_block`), and is asked as the block
    /// it was.
    pub(crate) fn materialize_escaped_block_handlers(
        &mut self,
        globals: &mut Globals,
        outer: Lfp,
        pc: BytecodePtr,
    ) {
        let for_core = self.makes_proc_for_core(globals);
        self.materialize_block_handlers(globals, outer, pc, for_core)
    }

    fn materialize_block_handlers(
        &mut self,
        globals: &mut Globals,
        outer: Lfp,
        pc: BytecodePtr,
        for_core: bool,
    ) {
        let mut frame = Some(outer);
        while let Some(f) = frame {
            if let Some(bh) = f.block()
                && bh.0.try_fixnum().is_some()
            {
                // Find the still-live call frame owning `f` (promotion
                // redirected its cfp to the heap copy).
                let mut cfp = Some(self.cfp());
                while let Some(c) = cfp {
                    if c.lfp() == f {
                        if let Ok(proc) = self.generate_proc_by(globals, c, bh, pc, for_core) {
                            let mut proc: Value = proc.into();
                            if for_core || f.meta().is_internal_builtin() {
                                proc.as_proc_inner_mut().set_held_as_block();
                            }
                            f.set_block(Some(BlockHandler::new(proc)));
                        }
                        break;
                    }
                    cfp = c.prev();
                }
            }
            frame = f.outer();
        }
    }

    pub(crate) fn generate_binding(&mut self, globals: &mut Globals, pc: BytecodePtr) -> Binding {
        // A Binding captures the Ruby scope that asked for it. Reached
        // through a builtin (`send(:binding)`, a Rust-written helper),
        // the immediate caller is that builtin's frame — a Binding
        // anchored there has no iseq at all, so `Binding#eval` raised
        // "eval with binding requires a Ruby method context" and
        // `Binding#local_variables` aborted the process on `as_iseq`.
        let lfp = self.cfp().prev().unwrap().nearest_ruby_frame().lfp();
        let binding = Binding::from_outer(lfp, pc);
        self.rekey_promoted_deferrals();
        // A Binding outlives the frames it captured, and so do the block
        // handlers in them: `def m(&b) = binding` leaves `b`'s slot empty
        // and its block as a proxy relative to `m`'s frame on the stack,
        // which `local_variable_get(:b)` (or `eval("b")`, `eval("yield")`)
        // could no longer resolve once `m` had returned (#2889). Make the
        // Procs now, while the frames are live, as a `lambda` / `proc`
        // literal does for the frames it captures.
        crate::codegen::runtime::record_super_position(self, globals, binding.outer_lfp());
        self.materialize_escaped_block_handlers(globals, binding.outer_lfp(), pc);
        binding
    }

    ///
    /// Generate a proc object for Enumerator.
    ///
    /// this method use current `self` for the `obj` field for the Enumerator.
    ///
    /// ### args
    /// - *method*: the method name to generate a proc.
    ///
    /// ### return
    /// - the generated proc object.
    ///
    pub(crate) fn generate_enumerator(
        &mut self,
        method: IdentId,
        obj: Value,
        args: Vec<Value>,
        pc: BytecodePtr,
    ) -> Result<Value> {
        self.generate_enumerator_inner(
            ENUMERATOR_CLASS,
            method,
            obj,
            args,
            None,
            pc,
            EnumSize::Unknown,
        )
    }

    /// [`generate_enumerator`](Self::generate_enumerator) with keyword
    /// arguments the method was given (`each_line(chomp: true)`).
    pub(crate) fn generate_enumerator_kw(
        &mut self,
        method: IdentId,
        obj: Value,
        args: Vec<Value>,
        kw_args: Option<Hashmap>,
        pc: BytecodePtr,
    ) -> Result<Value> {
        self.generate_enumerator_inner(
            ENUMERATOR_CLASS,
            method,
            obj,
            args,
            kw_args,
            pc,
            EnumSize::Unknown,
        )
    }

    pub(crate) fn generate_enumerator_with_size(
        &mut self,
        method: IdentId,
        obj: Value,
        args: Vec<Value>,
        pc: BytecodePtr,
        size: Option<Value>,
    ) -> Result<Value> {
        self.generate_enumerator_inner(ENUMERATOR_CLASS, method, obj, args, None, pc, size.into())
    }

    /// Like [`Self::generate_enumerator`], but also captures the keyword
    /// arguments the source method received, so they are replayed when the
    /// enumerator re-invokes the method (e.g. `String#each_line(chomp: true)`
    /// called without a block). See issue #742.
    pub(crate) fn generate_enumerator_with_kw(
        &mut self,
        method: IdentId,
        obj: Value,
        args: Vec<Value>,
        kw_args: Option<Hashmap>,
        pc: BytecodePtr,
    ) -> Result<Value> {
        self.generate_enumerator_inner(
            ENUMERATOR_CLASS,
            method,
            obj,
            args,
            kw_args,
            pc,
            EnumSize::Unknown,
        )
    }

    /// Both of the above: `to_enum` takes the keywords *and* a block to
    /// serve as the size proc.
    pub(crate) fn generate_enumerator_with_kw_and_size(
        &mut self,
        method: IdentId,
        obj: Value,
        args: Vec<Value>,
        kw_args: Option<Hashmap>,
        pc: BytecodePtr,
        size: Option<Value>,
    ) -> Result<Value> {
        self.generate_enumerator_inner(
            ENUMERATOR_CLASS,
            method,
            obj,
            args,
            kw_args,
            pc,
            size.into(),
        )
    }

    pub(crate) fn generate_enumerator_inner(
        &mut self,
        class_id: ClassId,
        method: IdentId,
        obj: Value,
        args: Vec<Value>,
        kw_args: Option<Hashmap>,
        pc: BytecodePtr,
        size: EnumSize,
    ) -> Result<Value> {
        // CRuby's `rb_enumeratorize_with_size_kw`: an Enumerator made of a
        // method of an `Enumerator::Chain` is over `chain.each`, a plain
        // Enumerator, which is what lets `chain.with_index.to_a` run
        // although `chain.with_index { }` raises (#2038).
        let obj = if crate::builtins::enumerator::is_enum_chain(obj) {
            Value::new_enumerator(
                ENUMERATOR_CLASS,
                obj,
                IdentId::EACH,
                pc,
                vec![],
                None,
                // `chain.each` is as long as the chain. (CRuby leaves this
                // one without a size, and then answers `chain.each.size`
                // with a TypeError from the size function of the outer.)
                EnumSize::Method(IdentId::get_id("size")),
            )
        } else {
            obj
        };
        // The Enumerator and nothing else: the Proc that drives external
        // iteration is made when `#next` asks for it
        // (`Enumerator::rewind`).
        let e = Value::new_enumerator(class_id, obj, method, pc, args, kw_args, size);
        Ok(e)
    }
}
