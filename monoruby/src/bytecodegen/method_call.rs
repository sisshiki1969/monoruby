use super::*;

mod arguments;

impl<'a> BytecodeGen<'a> {
    pub(super) fn emit_call(&mut self, callsite: CallSite, loc: Loc) {
        if matches!(callsite.name, Some(IdentId::EVAL | IdentId::BINDING | IdentId::__METHOD__)) {
            self.mark_super();
        }
        self.emit(BytecodeInst::MethodCall(Box::new(callsite)), loc);
        self.emit(BytecodeInst::InlineCache, loc);
    }

    pub(super) fn emit_super(&mut self, callsite: CallSite, loc: Loc) {
        // super (any form) forwards the caller's block — the enclosing
        // method uses its block (see `ISeqInfo::uses_block`).
        self.store[self.mother.0].uses_block = true;
        self.mark_super();
        self.emit(BytecodeInst::Super(Box::new(callsite)), loc);
        self.emit(BytecodeInst::InlineCache, loc);
    }

    /// This body, and so the ones around it, has a `super` or the like
    /// (`ISeqInfo::has_super`).
    pub(super) fn mark_super(&mut self) {
        let mut iseq = Some(self.iseq_id);
        while let Some(id) = iseq {
            self.store[id].has_super = true;
            iseq = self.store[id].outer;
        }
    }

    pub(super) fn emit_yield(&mut self, callsite: CallSite, loc: Loc) {
        // yield targets the mother method's block, even from a nested
        // block (see `ISeqInfo::uses_block`).
        self.store[self.mother.0].uses_block = true;
        self.emit(BytecodeInst::Yield(Box::new(callsite)), loc);
        self.emit(BytecodeInst::InlineCache, loc);
    }

    pub(super) fn emit_binary_op(
        &mut self,
        method: IdentId,
        lhs: BcReg,
        rhs: BcReg,
        ret: Option<BcReg>,
        loc: Loc,
    ) {
        let callsite = CallSite::simple(method, 1, rhs, lhs, ret);
        self.emit_call(callsite, loc);
    }

    pub(super) fn emit_method_assign(&mut self, callsite: CallSite, loc: Loc) {
        self.emit_call(callsite, loc);
    }

/// Whether CRuby compiles `node` as a *static literal*: an Array literal
    /// made of these alone is one shared object behind `duparray`, and a
    /// `min` / `max` written on it is an ordinary send rather than
    /// `opt_newarray_send`. A String literal is static only under the
    /// `frozen_string_literal` pragma.
    fn is_static_literal(&self, node: &Node) -> bool {
        match &node.kind {
            NodeKind::Nil
            | NodeKind::Bool(_)
            | NodeKind::Integer(_)
            | NodeKind::Bignum(_)
            | NodeKind::Float(_)
            | NodeKind::Imaginary(_)
            | NodeKind::Rational(_)
            | NodeKind::RImaginary(_)
            | NodeKind::Symbol(_) => true,
            NodeKind::String(_) | NodeKind::Bytes(_) | NodeKind::EncodedString(..) => {
                self.frozen_string_literal()
            }
            NodeKind::Array(elems, _) => elems.iter().all(|n| self.is_static_literal(n)),
            _ => false,
        }
    }

    /// Can evaluating the arguments run no code of the program? Only what
    /// is a load or a copy counts; a splat converts its operand, a constant
    /// may be autoloaded, and any operator is a method.
    fn args_run_no_code(arglist: &ArgList) -> bool {
        fn inert(node: &Node) -> bool {
            match &node.kind {
                NodeKind::SelfValue
                | NodeKind::Nil
                | NodeKind::Bool(_)
                | NodeKind::Integer(_)
                | NodeKind::Bignum(_)
                | NodeKind::Float(_)
                | NodeKind::Imaginary(_)
                | NodeKind::Rational(_)
                | NodeKind::RImaginary(_)
                | NodeKind::Symbol(_)
                | NodeKind::String(_)
                | NodeKind::Bytes(_)
                | NodeKind::EncodedString(..)
                | NodeKind::LocalVar(..)
                | NodeKind::InstanceVar(_) => true,
                NodeKind::Array(elems, _) => elems.iter().all(inert),
                _ => false,
            }
        }
        !arglist.splat
            && arglist.hash_splat.is_empty()
            && arglist.args.iter().all(inert)
            && arglist.kw_args.iter().all(|(_, node)| inert(node))
    }

    pub(super) fn gen_method_call(
        &mut self,
        method: IdentId,
        receiver: Option<Node>,
        arglist: ArgList,
        safe_nav: bool,
        // Bare-identifier call (`foo` with no receiver/args/parens):
        // a failed lookup raises NameError instead of NoMethodError.
        vcall: bool,
        use_mode: UseMode2,
        loc: Loc,
    ) -> Result<()> {
        let (dst, push_flag) = match use_mode {
            UseMode2::NotUse => (None, false),
            UseMode2::Push | UseMode2::Ret => (Some(self.sp().into()), true),
            UseMode2::Store(dst) => (Some(dst), false),
        };
        // `recv.new(args)` as a statement: the object still needs a slot
        // to live in while its `initialize` twin runs inline
        // (`CallSiteInfo::class_new_init`, below), so the result goes to
        // a temp that is popped right after the call. The shape test is
        // the twin's own, made on the argument list.
        let discarded_new = dst.is_none()
            && method == IdentId::NEW
            && !safe_nav
            && !arglist.splat
            && !arglist.forwarding
            && !arglist.delegate_block
            && arglist.block.is_none()
            && arglist.kw_args.is_empty()
            && arglist.hash_splat.is_empty();
        let (dst, push_flag) = if discarded_new {
            (Some(self.sp().into()), true)
        } else {
            (dst, push_flag)
        };
        let old_temp = self.temp;
        // `"lit".freeze` with no arguments, in a file without the
        // `frozen_string_literal` pragma: CRuby's `opt_str_freeze`. One
        // `StringFreeze` yields the interned frozen literal while
        // `String#freeze` is the builtin — no per-evaluation copy, no call,
        // the same object every time — and otherwise hands a chilled copy of
        // the literal to the redefined method (`runtime::string_freeze_literal`
        // consults the basic-op table). Under the pragma the literal already
        // is the interned object and `Object#freeze` on it is a cheap no-op
        // call, so there is nothing to fold.
        if !safe_nav
            && !self.frozen_string_literal()
            && method == IdentId::FREEZE
            && arglist.args.is_empty()
            && arglist.kw_args.is_empty()
            && arglist.hash_splat.is_empty()
            && arglist.block.is_none()
            && !arglist.forwarding
            && !arglist.delegate_block
            && !arglist.splat
            && let Some(NodeKind::String(s)) = receiver.as_ref().map(|r| &r.kind)
        {
            let enc = self.source_encoding();
            let v = fstring::fstr(s.as_bytes(), enc);
            self.store.push_literal(v);
            let r: BcReg = dst.unwrap_or_else(|| self.sp().into());
            // Push before emitting (as `emit_call` does): the instruction's
            // recorded stack pointer has to cover its own result slot, or the
            // JIT's abstract frame takes the temp for dead space.
            if push_flag {
                self.push();
            }
            self.emit(BytecodeInst::StringFreeze(r, v), loc);
            if use_mode.is_ret() {
                self.emit_ret(None)?;
            }
            return Ok(());
        }
        // `[e1, .., en].min` / `.max`: CRuby's `opt_newarray_send` shape
        // (`CallSiteInfo::newarray_recv`).
        let newarray_recv = !safe_nav
            && (method == IdentId::get_id("min") || method == IdentId::get_id("max"))
            && arglist.args.is_empty()
            && arglist.kw_args.is_empty()
            && arglist.hash_splat.is_empty()
            && arglist.block.is_none()
            && !arglist.forwarding
            && !arglist.delegate_block
            && match receiver.as_ref().map(|r| &r.kind) {
                Some(NodeKind::Array(elems, _)) => {
                    !elems.iter().any(|n| matches!(n.kind, NodeKind::Splat(..)))
                        && !elems.iter().all(|n| self.is_static_literal(n))
                }
                _ => false,
            };
        // `blk.call(..)` on the `&blk` parameter of the enclosing method,
        // with no block of its own: a `yield` when the parameter still
        // stands for the block the method was given and `Proc#call` is the
        // builtin (CRuby's `getblockparamproxy`), which needs no Proc and
        // so captures no frame. Two instructions ahead of the arguments
        // decide (`BlockParamYields`) and, when it is not a `yield`,
        // produce the receiver (`BlockParamRecv`); the arguments are
        // evaluated once and the two calls share them:
        //
        //         %c = block_param_yields
        //         %r = block_param_recv      ; `true` when %c
        //         <arguments>
        //         condnotbr %c, call
        //         %r = block_param_recheck   ; `nil`, or the receiver
        //         condbr %r, call
        //         %dst = yield <arguments>
        //         br merge
        //   call: %dst = %r.call(<arguments>)
        //   merge:
        //
        // CRuby looks `call` up after the arguments, so one that redefines
        // `Proc#call` is asked about again after them
        // (`BlockParamRecheck`), unless none of them can run any code.
        //
        // See `doc/block_param.md`.
        //
        // The receiver may come wrapped in a one-statement `CompStmt`:
        // the lowering does that to a local read ahead of operands that
        // can run code (`Lowerer::lower_operand_before`), so that it is
        // copied before they run. Both instructions above are ahead of
        // the arguments already, so the wrapper has nothing to add here,
        // and `blk.call(x + 1)` is as much a `yield` as `blk.call(x)`.
        let block_param_call = match &receiver {
            Some(receiver)
                if method == IdentId::get_id("call")
                    && !arglist.forwarding
                    && !arglist.delegate_block
                    && arglist.block.is_none() =>
            {
                let read = match &receiver.kind {
                    NodeKind::CompStmt(nodes) if nodes.len() == 1 => &nodes[0],
                    _ => receiver,
                };
                self.block_param_ref(read)
                    .filter(|outer| self.is_mother_method(*outer))
                    .map(|outer| (outer, receiver.loc))
            }
            _ => None,
        };
        let yields = block_param_call.map(|(outer, loc)| {
            let slot = self.block_param_slot_of(outer);
            let cond: BcReg = self.push().into();
            self.emit(BytecodeInst::BlockParamYields(cond, outer, slot), loc);
            let recv: BcReg = self.push().into();
            self.emit(BytecodeInst::BlockParamRecv(recv, outer, slot), loc);
            let recheck = (!Self::args_run_no_code(&arglist)).then_some((outer, slot));
            (cond, recv, recheck)
        });
        let recv = match receiver {
            _ if let Some((_, recv, _)) = yields => recv,
            Some(receiver) => {
                if receiver.kind == NodeKind::SelfValue {
                    BcReg::Self_
                } else if self.is_refer_block_arg(&receiver) {
                    self.push_expr(receiver)?.into()
                } else if let Some(local) = self.is_refer_local(&receiver) {
                    local
                } else {
                    self.push_expr(receiver)?.into()
                }
            }
            None => BcReg::Self_,
        };

        let nil_exit = if safe_nav {
            let nil_exit = self.new_label();
            let merge_sp = if push_flag { old_temp + 1 } else { old_temp };
            self.emit_nilbr(recv, nil_exit, merge_sp);
            if let Some(addr) = self.safe_nav_counter(loc, 0) {
                self.emit_unplaced(BytecodeInst::Cover(addr));
            }
            Some(nil_exit)
        } else {
            None
        };

        // `recv.send(:foo, ...)` / `recv.__send__(:foo, ...)` spelled with
        // a literal Symbol. Noted here, while the argument nodes are still
        // in hand, and turned into the direct-call twin by `encode_call`;
        // the JIT decides whether to use it (the VM never does), so a
        // redefinition of `send` is still honoured — see
        // `CallSiteInfo::send_direct`.
        let send_direct_name = if !safe_nav
            && (method == IdentId::get_id("send") || method == IdentId::get_id("__send__"))
            && !arglist.delegate_block
            && arglist.kw_args.is_empty()
            && arglist.hash_splat.is_empty()
            && let Some(first) = arglist.args.first()
            && let NodeKind::Symbol(sym) = &first.kind
        {
            Some(self.symbol_id(sym))
        } else {
            None
        };

        // Privileged intrinsic: `recv.__builtin_initialize__(...)` is a
        // visibility-bypassing call to `recv.initialize(...)`. Used by
        // the Ruby `Class#new` (startup.rb) so a class's private
        // `initialize` is driven without the `__send__(:initialize, ...)`
        // indirection — keeping the natural forwarding-call shape that
        // the JIT's D1 forwarding-rest deferral can specialize (the
        // forwarded `...` rest is then routed straight from the caller
        // with no rest `Array` materialized).
        let builtin_initialize =
            method == IdentId::get_id("__builtin_initialize__");
        let method = if builtin_initialize {
            IdentId::INITIALIZE
        } else {
            method
        };

        let mut callid = self.handle_arguments(arglist, method, recv, dst, loc)?;
        callid.newarray_recv = newarray_recv;

        if builtin_initialize {
            callid.bypass_visibility = true;
        }
        callid.vcall = vcall;
        // The twin hands the callee the arguments past the name, which
        // needs them contiguous from `args + 1`: plain positionals, then
        // at most one splat (`send(:foo, x, *rest)`, the shape the JIT
        // binds in line), and a `&blk` if there is one. No keywords, and
        // no literal block. `send(:foo, x, ...)` passes on what its
        // method was given, and its twin is the forwarding call
        // `foo(x, ...)`: the splat is the forwarded rest, the one
        // keyword source the forwarded `**kwrest`
        // (`CallSiteInfo::send_twin_shape`).
        let trailing_splat = callid.pos_num >= 2 && callid.splat_pos == [callid.pos_num - 1];
        if let Some(name) = send_direct_name
            && callid.block_fid.is_none()
            && callid.pos_num >= 1
            && if callid.forwarding {
                trailing_splat
                    && callid
                        .kw
                        .as_ref()
                        .is_some_and(|kw| kw.kw_args.is_empty() && kw.hash_splat_pos.len() == 1)
            } else {
                callid.kw.is_none() && (callid.splat_pos.is_empty() || trailing_splat)
            }
        {
            callid.send_direct_name = Some(name);
        }

        // `recv.new(a, b)` with nothing but plain positionals: give the
        // site the `initialize` twin the JIT's inline `Class#new` drives
        // the constructor through (`CallSiteInfo::class_new_init`).
        if method == IdentId::NEW
            && !safe_nav
            && callid.is_simple()
            && !callid.forwarding
            && callid.block_fid.is_none()
            && callid.block_arg.is_none()
        {
            callid.class_new_init = true;
        }

        if let Some((cond, recv, recheck)) = yields {
            let call = self.new_label();
            let merge = self.new_label();
            let mut site = callid.clone();
            site.name = Some(IdentId::get_id("<block>"));
            site.recv = BcReg::Self_;
            // The arguments stay live across the branch: both arms read
            // them.
            let args_temp = self.temp;
            self.emit_condbr(cond, call, false, false);
            if let Some((outer, slot)) = recheck {
                self.emit(BytecodeInst::BlockParamRecheck(recv, outer, slot), loc);
                self.emit_condbr(recv, call, true, false);
            }
            self.temp = old_temp;
            if push_flag {
                self.push();
            }
            self.emit_yield(site, loc);
            self.emit_br(merge);
            self.temp = args_temp;
            self.apply_label(call);
            self.temp = old_temp;
            if push_flag {
                self.push();
            }
            self.emit_call(callid, loc);
            self.apply_label(merge);
        } else {
            self.temp = old_temp;
            if push_flag {
                self.push();
            }
            self.emit_call(callid, loc);
        }
        if let Some(nil_exit) = nil_exit {
            // Branch coverage counts the nil side on its own.
            let else_cover = self.safe_nav_counter(loc, 1);
            if let Some(dst) = dst
                && dst != recv
            {
                let exit = self.new_label();
                self.emit_br(exit);
                self.apply_label(nil_exit);
                if let Some(addr) = else_cover {
                    self.emit_unplaced(BytecodeInst::Cover(addr));
                }
                self.emit_nil(dst);
                self.apply_label(exit);
            } else if let Some(addr) = else_cover {
                let exit = self.new_label();
                self.emit_br(exit);
                self.apply_label(nil_exit);
                self.emit_unplaced(BytecodeInst::Cover(addr));
                self.apply_label(exit);
            } else {
                self.apply_label(nil_exit);
            }
        }
        if discarded_new {
            self.pop();
        }
        if use_mode.is_ret() {
            self.emit_ret(None)?;
        }
        Ok(())
    }

    pub(super) fn gen_super(
        &mut self,
        arglist: Option<ArgList>,
        use_mode: UseMode2,
        loc: Loc,
    ) -> Result<()> {
        let (dst, ret_pop_flag) = match use_mode {
            UseMode2::NotUse => (None, false),
            UseMode2::Push | UseMode2::Ret => (Some(self.sp().into()), true),
            UseMode2::Store(dst) => (Some(dst), false),
        };
        let old = self.temp;
        let callid = self.handle_super_arguments(arglist, dst, loc)?;
        self.temp = old;
        if ret_pop_flag {
            self.push();
        };
        self.emit_super(callid, loc);
        if use_mode.is_ret() {
            self.emit_ret(None)?;
        }
        Ok(())
    }

    pub(super) fn gen_each(
        &mut self,
        param: Vec<(usize, String)>,
        iter: Node,
        block: BlockInfo,
        use_mode: UseMode2,
        loc: Loc,
    ) -> Result<()> {
        let optional_params = self.for_block_params(param);
        self.gen_each_with_params(optional_params, Some(iter), block, use_mode, false, loc)
    }

    /// The loop variables of a `for` as the parameters of the block its
    /// body becomes: each is a local of the enclosing scope, which the
    /// block assigns.
    pub(super) fn for_block_params(
        &mut self,
        param: Vec<(usize, String)>,
    ) -> Vec<(usize, BcLocal, IdentId)> {
        let mut optional_params = vec![];
        for (outer, name) in param {
            let name = self.ident(&name);
            let r = if outer == 0 {
                self.assign_local(name)
            } else {
                self.refer_dynamic_local(outer, name).unwrap()
            };
            optional_params.push((outer + 1, r, name));
        }
        optional_params
    }

    /// `<iter>.each { |<params>| <block> }`, the general shape of a
    /// `for`. With no *iter*, the receiver is the temporary on the top
    /// of the stack, and the block is the `each` arm of a counted `for`
    /// (*for_each_arm*, `ISeqInfo::for_each_arm`).
    pub(super) fn gen_each_with_params(
        &mut self,
        optional_params: Vec<(usize, BcLocal, IdentId)>,
        iter: Option<Node>,
        mut block: BlockInfo,
        use_mode: UseMode2,
        for_each_arm: bool,
        loc: Loc,
    ) -> Result<()> {
        self.level_down(&mut block.body, 0);
        if std::mem::take(&mut self.walk_overflowed) {
            bury(*block.body);
            if let Some(iter) = iter {
                bury(iter);
            }
            return Err(MonorubyErr::system_stack_error());
        }
        let recv_kind = match iter {
            None => RecvKind::Temp,
            Some(iter) if iter.kind == NodeKind::SelfValue => RecvKind::SelfValue,
            Some(iter) => {
                if let Some(local) = self.is_refer_local(&iter) {
                    RecvKind::Local(local)
                } else {
                    self.push_expr(iter)?;
                    RecvKind::Temp
                }
            }
        };

        let old_temp = self.temp;
        let arg = self.sp();
        let block_fid = if for_each_arm {
            self.handle_for_each_arm_block(optional_params, block)?
        } else {
            self.handle_block(optional_params, block)?
        };
        self.push_nil();
        self.temp = old_temp;

        let recv = match recv_kind {
            RecvKind::SelfValue => BcReg::Self_,
            RecvKind::Local(reg) => reg,
            RecvKind::Temp => self.pop().into(),
        };
        let dst = match use_mode {
            UseMode2::NotUse => None,
            UseMode2::Push | UseMode2::Ret => Some(self.push().into()),
            UseMode2::Store(dst) => Some(dst),
        };
        let callsite = CallSite::new(
            IdentId::EACH,
            0,
            None,
            vec![],
            Some(block_fid),
            None,
            arg.into(),
            recv,
            dst,
            false,
        );
        self.emit_call(callsite, loc);
        if use_mode.is_ret() {
            self.emit_ret(None)?;
        }
        Ok(())
    }

    pub(super) fn gen_yield(
        &mut self,
        arglist: ArgList,
        use_mode: UseMode2,
        loc: Loc,
    ) -> Result<()> {
        // CRuby rejects `yield` at parse time unless the surrounding
        // non-block scope is a method body: yield in a class/module
        // body, at the top level, or in a block belonging to either
        // is a SyntaxError. (`defined?(yield)` compiles to its own
        // instruction and never reaches here.)
        let mother_fid = self.store[self.mother.0].func_id();
        if !self.store[mother_fid].is_method() {
            return Err(self.syntax_error("Invalid yield", loc));
        }
        let dst = match use_mode {
            UseMode2::NotUse => None,
            UseMode2::Push | UseMode2::Ret => Some(self.push().into()),
            UseMode2::Store(dst) => Some(dst),
        };
        let old = self.temp;
        // TODO: We must check this in parser
        if arglist.forwarding {
            return Err(self.syntax_error("Delegate argument should not be given", loc));
        }
        // yield does not accept block.
        if arglist.block.is_some() {
            return Err(self.syntax_error("Block argument should not be given", loc));
        }

        // `yield [e1, .., en]`: the elements land in the temporaries just
        // past the Array's own slot, which is all the expanded twin needs
        // (`CallSiteInfo::yield_expanded`).
        let expanded = match arglist.args.as_slice() {
            [Node {
                kind: NodeKind::Array(elems, false),
                ..
            }] if arglist.kw_args.is_empty()
                && arglist.hash_splat.is_empty()
                && !arglist.delegate_block
                && (2..=expression::LITERAL_CHUNK_LEN).contains(&elems.len())
                && !elems.iter().any(|n| matches!(n.kind, NodeKind::Splat(..))) =>
            {
                Some(elems.len())
            }
            _ => None,
        };
        let mut callid =
            self.handle_no_forward(arglist, IdentId::get_id("<block>"), BcReg::Self_, dst, loc)?;
        callid.yield_expanded = expanded;
        // The arguments are dead once the yield has read them, as for a
        // method call (`gen_method_call`): their temporaries are popped
        // before the instruction, so the JIT sees them free at it.
        self.temp = old;
        self.emit_yield(callid, loc);

        if use_mode.is_ret() {
            self.emit_ret(None)?;
        }
        Ok(())
    }
}

impl<'a> BytecodeGen<'a> {
    fn level_down(&mut self, node: &mut Node, level: usize) {
        // As deep as the tree. There is no `Result` to answer with: the
        // walk stops and the caller raises for it.
        if self.walk_overflowed || crate::machine_stack::room() == 0 {
            self.walk_overflowed = true;
            return;
        }
        match &mut node.kind {
            NodeKind::LocalVar(l, _) => {
                if *l >= level {
                    *l += 1;
                }
            }
            NodeKind::MulAssign(n1, n2) => {
                n1.iter_mut().for_each(|n| {
                    if level == 0 {
                        if let NodeKind::LocalVar(0, name) = &n.kind {
                            let name = self.ident(name);
                            self.assign_local(name);
                        } else if let NodeKind::Splat(n) = &n.kind {
                            if let NodeKind::LocalVar(0, name) = &n.kind {
                                let name = self.ident(name);
                                self.assign_local(name);
                            }
                        }
                    }
                    self.level_down(n, level);
                });
                n2.iter_mut().for_each(|n| self.level_down(n, level));
            }
            NodeKind::MulAssignNested(targets) => {
                // A nested destructure group inside an mlhs: bind its own
                // `LocalVar(0)` / `Splat(LocalVar(0))` targets at level 0
                // and recurse, exactly as the `MulAssign` mlhs above.
                targets.iter_mut().for_each(|n| {
                    if level == 0 {
                        if let NodeKind::LocalVar(0, name) = &n.kind {
                            let name = self.ident(name);
                            self.assign_local(name);
                        } else if let NodeKind::Splat(n) = &n.kind {
                            if let NodeKind::LocalVar(0, name) = &n.kind {
                                let name = self.ident(name);
                                self.assign_local(name);
                            }
                        }
                    }
                    self.level_down(n, level);
                });
            }
            NodeKind::Lambda(BlockInfo { params, body, .. }) => {
                self.level_down(body, level + 1);
                // A default is evaluated in the block's own scope, where
                // depth 0 is the block's parameters (`|a, b = a|`).
                for p in params {
                    match &mut p.kind {
                        crate::ast::ParamKind::Optional(_, n) => {
                            self.level_down(n, level + 1);
                        }
                        crate::ast::ParamKind::Keyword(_, Some(n)) => {
                            self.level_down(n, level + 1);
                        }
                        _ => {}
                    }
                }
            }
            NodeKind::SelfValue
            | NodeKind::Nil
            | NodeKind::CoverBranch(..)
            | NodeKind::Integer(_)
            | NodeKind::Bignum(_)
            | NodeKind::Float(_)
            | NodeKind::Imaginary(_)
            | NodeKind::Rational(..)
            | NodeKind::RImaginary(..)
            | NodeKind::Bool(_)
            | NodeKind::String(_)
            | NodeKind::Bytes(_)
            | NodeKind::EncodedString(..)
            | NodeKind::Symbol(_)
            | NodeKind::Ident(_)
            | NodeKind::SourceEncoding
            | NodeKind::InstanceVar(_)
            | NodeKind::GlobalVar(_)
            | NodeKind::NthRef(_)
            | NodeKind::BackRef(_)
            | NodeKind::ClassVar(_)
            | NodeKind::MethodDef(..)
            | NodeKind::Redo
            | NodeKind::Retry
            | NodeKind::AliasGlobalVar(..)
            | NodeKind::DiscardLhs => {}
            // A definition's body is a scope of its own, but what it is
            // defined on or under is an expression of this one:
            // `def obj.m`, `class << obj`, `class Base::C < sup`.
            NodeKind::SingletonMethodDef(n, ..)
            | NodeKind::SingletonClassDef { singleton: n, .. } => {
                self.level_down(n, level);
            }
            NodeKind::ClassDef {
                base, superclass, ..
            } => {
                if let Some(n) = base {
                    self.level_down(n, level);
                }
                if let Some(n) = superclass {
                    self.level_down(n, level);
                }
            }
            NodeKind::CompStmt(nodes)
            | NodeKind::UndefMethod(nodes)
            | NodeKind::InterpolatedString(nodes)
            | NodeKind::Array(nodes, ..)
            | NodeKind::RegExp(nodes, ..) => {
                nodes.iter_mut().for_each(|n| self.level_down(n, level));
            }
            NodeKind::Command(n)
            | NodeKind::UnOp(_, n)
            | NodeKind::Splat(n)
            | NodeKind::Break(n)
            | NodeKind::Next(n)
            | NodeKind::Return(n)
            | NodeKind::Defined(n) => {
                self.level_down(n, level);
            }
            NodeKind::Const(ConstInfo { parent, .. }) => {
                if let Some(n) = parent {
                    self.level_down(n, level);
                }
            }
            NodeKind::AssignOp(_, n1, n2) => {
                // `a ||= 1` binds `a` when it is the first to name it:
                // as for an mlhs target, the local has to exist in the
                // enclosing scope before the shift.
                if level == 0
                    && let NodeKind::LocalVar(0, name) = &n1.kind
                {
                    let name = self.ident(name);
                    self.assign_local(name);
                }
                self.level_down(n1, level);
                self.level_down(n2, level);
            }
            NodeKind::BinOp(_, deref!(n1), deref!(n2))
            | NodeKind::While {
                cond: deref!(n1),
                body: deref!(n2),
                ..
            }
            | NodeKind::AliasMethod(deref!(n1), deref!(n2)) => {
                self.level_down(n1, level);
                self.level_down(n2, level);
            }
            NodeKind::Range {
                start: deref!(n1),
                end: deref!(n2),
                ..
            } => {
                if let Some(n1) = n1 {
                    self.level_down(n1, level);
                }
                if let Some(n2) = n2 {
                    self.level_down(n2, level);
                }
            }
            NodeKind::If {
                cond: n1,
                then_: n2,
                else_: n3,
            } => {
                self.level_down(n1, level);
                self.level_down(n2, level);
                self.level_down(n3, level);
            }
            NodeKind::Hash(pairs, splat) => {
                pairs.iter_mut().for_each(|(n1, n2)| {
                    self.level_down(n1, level);
                    self.level_down(n2, level);
                });
                splat.iter_mut().for_each(|(_, n)| self.level_down(n, level));
            }
            NodeKind::FuncCall { arglist, .. } | NodeKind::Yield(arglist) => {
                self.level_down_arglist(arglist, level);
            }
            NodeKind::MethodCall {
                receiver, arglist, ..
            } => {
                self.level_down(receiver, level);
                self.level_down_arglist(arglist, level);
            }
            NodeKind::Index { base, index } => {
                self.level_down(base, level);
                index.iter_mut().for_each(|n| self.level_down(n, level));
            }
            NodeKind::For {
                param,
                iter,
                body: deref!(body),
            } => {
                for (outer, name) in param {
                    if level == *outer {
                        let name = self.ident(name);
                        self.assign_local(name);
                    }
                    if *outer >= level {
                        *outer += 1;
                    }
                }
                self.level_down(iter, level);
                let BlockInfo { params, body, .. } = body;
                self.level_down(body, level);
                for p in params {
                    match &mut p.kind {
                        crate::ast::ParamKind::Optional(_, n) => {
                            self.level_down(n, level);
                        }
                        crate::ast::ParamKind::Keyword(_, Some(n)) => {
                            self.level_down(n, level);
                        }
                        _ => {}
                    }
                }
            }
            NodeKind::Case { cond, when_, else_ } => {
                if let Some(n) = cond {
                    self.level_down(n, level);
                }
                self.level_down(else_, level);
                for CaseBranch { when, body } in when_ {
                    when.iter_mut().for_each(|n| self.level_down(n, level));
                    self.level_down(body, level);
                }
            }
            NodeKind::Super(args) => {
                if let Some(arglist) = args {
                    self.level_down_arglist(arglist, level);
                }
            }
            NodeKind::Begin {
                body,
                rescue,
                else_,
                ensure,
            } => {
                self.level_down(body, level);
                for crate::ast::RescueEntry {
                    exception_list,
                    assign,
                    body,
                } in rescue
                {
                    exception_list
                        .iter_mut()
                        .for_each(|n| self.level_down(n, level));
                    if let Some(n) = assign {
                        // `rescue => e` *binds* `e`, so it has to be
                        // created in the enclosing scope before the level
                        // shift turns it into a dynamic reference — the
                        // lvalue path can only refer to an outer local,
                        // never create one. Same treatment the mlhs
                        // targets get above; without it a `rescue => e`
                        // directly inside a `for` body (whose body
                        // becomes a block sharing the outer scope) was a
                        // fatal "dynamic var e not found".
                        if level == 0
                            && let NodeKind::LocalVar(0, name) = &n.kind
                        {
                            let name = self.ident(name);
                            self.assign_local(name);
                        }
                        self.level_down(n, level);
                    }
                    self.level_down(body, level);
                }
                if let Some(n) = else_ {
                    self.level_down(n, level);
                }
                if let Some(n) = ensure {
                    self.level_down(n, level);
                }
            }
        }
    }

    fn level_down_arglist(&mut self, arglist: &mut ArgList, level: usize) {
        let ArgList {
            args,
            kw_args,
            hash_splat,
            block,
            ..
        } = arglist;
        args.iter_mut().for_each(|n| self.level_down(n, level));
        kw_args
            .iter_mut()
            .for_each(|(_, n)| self.level_down(n, level));
        hash_splat
            .iter_mut()
            .for_each(|n| self.level_down(n, level));
        if let Some(n) = block {
            self.level_down(n, level);
        }
    }
}
