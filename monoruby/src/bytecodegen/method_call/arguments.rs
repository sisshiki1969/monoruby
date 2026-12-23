use super::*;

impl<'a> BytecodeGen<'a> {
    pub(super) fn handle_arguments(
        &mut self,
        arglist: ArgList,
        method: impl Into<Option<IdentId>>,
        recv: BcReg,
        dst: Option<BcReg>,
        loc: Loc,
    ) -> Result<CallSite> {
        if arglist.forwarding {
            self.handle_forward(arglist, method, recv, dst, loc)
        } else {
            self.handle_no_forward(arglist, method, recv, dst, loc)
        }
    }

    pub(super) fn handle_super_arguments(
        &mut self,
        arglist: Option<ArgList>,
        dst: Option<BcReg>,
        loc: Loc,
    ) -> Result<CallSite> {
        if let Some(mut arglist) = arglist {
            // `super { ... }` — zsuper carrying a literal block: the
            // enclosing method's arguments are still forwarded
            // implicitly; only the block is overridden. (Distinct from
            // `super() { ... }`, which passes no arguments and takes the
            // explicit-arguments path below.)
            if arglist.zsuper {
                let block = arglist.block.take().map(|b| *b);
                return self.handle_super_forward(block, dst, loc);
            }
            // `super(args)` with no explicit block still forwards the
            // calling method's block, exactly like zsuper — only a
            // literal block or an explicit `&blk` / `&nil` argument
            // overrides it.
            if arglist.block.is_none() && !arglist.delegate_block {
                arglist.delegate_block = true;
            }
            self.handle_arguments(arglist, None, BcReg::Self_, dst, loc)
        } else {
            self.handle_super_forward(None, dst, loc)
        }
    }

    pub(super) fn handle_no_forward(
        &mut self,
        mut arglist: ArgList,
        method: impl Into<Option<IdentId>>,
        recv: BcReg,
        dst: Option<BcReg>,
        loc: Loc,
    ) -> Result<CallSite> {
        let (args, pos_num, splat_pos) = self.positional_args(&mut arglist)?;

        let kw = self.keyword_arg(&mut arglist)?;

        let (block_fid, block_arg) = if arglist.delegate_block {
            let (_, _, outer) = self.mother.clone();
            let block = self.push().into();
            self.emit_block_forward(block, outer, loc);
            (None, Some(block))
        } else {
            let block_arg = self.sp().into();
            let block_fid = if let Some(deref!(block)) = std::mem::take(&mut arglist.block) {
                self.block_arg(block, loc)?
            } else {
                None
            };
            let block_arg = if block_arg == self.sp().into() {
                None
            } else {
                Some(block_arg)
            };
            (block_fid, block_arg)
        };

        let callsite = CallSite::new(
            method, pos_num, kw, splat_pos, block_fid, block_arg, args, recv, dst, false,
        );
        Ok(callsite)
    }

    fn handle_forward(
        &mut self,
        arglist: ArgList,
        name: impl Into<Option<IdentId>>,
        recv: BcReg,
        dst: Option<BcReg>,
        loc: Loc,
    ) -> Result<CallSite> {
        let name = name.into();
        assert!(arglist.kw_args.is_empty());
        let (_, mother_args, outer) = self.mother.clone();
        let (args, pos_num, splat_pos) = if !arglist.args.is_empty() {
            let (args, mut len, mut splat_pos) = self.ordinary_args(arglist.args)?;
            if let Some(rest_pos) = mother_args.is_rest() {
                let dst = self.push().into();
                let src = BcLocal(rest_pos).into();
                if outer == 0 {
                    self.emit_mov(dst, src);
                } else {
                    self.emit(BytecodeInst::LoadDynVar { dst, src, outer }, loc);
                }
                splat_pos.push(len);
                len += 1;
            }
            (args, len, splat_pos)
        } else if let Some(rest_pos) = mother_args.is_rest() {
            let pos_start = if outer == 0 {
                BcLocal(rest_pos).into()
            } else {
                let dst = self.push().into();
                let src = BcLocal(rest_pos).into();
                self.emit(BytecodeInst::LoadDynVar { dst, src, outer }, loc);
                dst
            };
            (pos_start, 1, vec![0])
        } else {
            (BcLocal(0).into(), 0, vec![])
        };

        let kw = if let Some(kw_rest) = mother_args.kw_rest {
            let kw_start = if outer == 0 {
                BcLocal(kw_rest.0 - 1).into()
            } else {
                self.load_dynvar(kw_rest, outer, loc)
            };
            let hash_splat_pos = vec![kw_start];
            Some(KeywordArgs {
                kw_start,
                kw_args: Default::default(),
                hash_splat_pos,
                // The forwarded `**kwrest` is the window's only register.
                kw_order: vec![KwElem::Splat],
            })
        } else {
            None
        };

        // A delegator's `g(*a, **k)` passes no block; `g(...)` and
        // `g(*a, **k, &b)` pass the method's own.
        let block = if arglist.forward_no_block {
            None
        } else {
            let block = self.push().into();
            self.emit_block_forward(block, outer, loc);
            Some(block)
        };

        Ok(CallSite::new(
            name,
            pos_num,
            kw,
            splat_pos,
            None,
            block,
            args,
            recv,
            dst,
            true,
        ))
    }

    /// Build the zsuper callsite: forward the enclosing method's
    /// positional/keyword parameters. `block` is a literal block attached
    /// to the parenless form (`super { ... }`), which overrides the
    /// otherwise-forwarded caller block.
    fn handle_super_forward(
        &mut self,
        block: Option<Node>,
        dst: Option<BcReg>,
        loc: Loc,
    ) -> Result<CallSite> {
        let (_, mother_args, outer) = self.mother.clone();
        let pos_len = mother_args.total_positional_args();
        let splat_pos = if let Some(rest_pos) = mother_args.is_rest() {
            vec![rest_pos as usize]
        } else {
            vec![]
        };
        let pos_start = if outer == 0 {
            BcLocal(0).into()
        } else {
            let args = self.sp().into();
            for i in 0..pos_len {
                let dst = self.push().into();
                let src = BcLocal(i as _).into();
                self.emit(BytecodeInst::LoadDynVar { dst, src, outer }, loc);
            }
            args
        };
        let kw_list = &mother_args.kw_names;
        let kw = if kw_list.is_empty() && mother_args.kw_rest.is_none() {
            None
        } else if let Some(kw_rest) = mother_args.kw_rest
            && !kw_list.is_empty()
        {
            // Keyword parameters and a `**kwrest`: CRuby passes a copy of
            // the `**kwrest` with the keyword parameters stored into it
            // (`compile_super`), so the `**kwrest` comes first in the
            // window and a key found in both (`o = {k: 5}; super`) keeps
            // its place there and takes the parameter's value (#2818).
            // The frame lays the `**kwrest` out behind the keyword
            // locals, so the window is a copy in that order.
            let kw_start = self.sp().into();
            let load = |this: &mut Self, local: u16| {
                let dst = this.push().into();
                let src = BcLocal(local).into();
                if outer == 0 {
                    this.emit_mov(dst, src);
                } else {
                    this.emit(BytecodeInst::LoadDynVar { dst, src, outer }, loc);
                }
                dst
            };
            let hash_splat_pos = vec![load(self, kw_rest.0 - 1)];
            let mut kw_args = indexmap::IndexMap::<IdentId, usize>::default();
            let mut kw_order = vec![KwElem::Splat];
            for (i, name) in kw_list.iter().enumerate() {
                load(self, (pos_len + i) as u16);
                kw_args.insert(*name, i + 1);
                kw_order.push(KwElem::Kw(*name));
            }
            Some(KeywordArgs {
                kw_start,
                kw_args,
                hash_splat_pos,
                kw_order,
            })
        } else {
            let kw_start = if outer == 0 {
                BcLocal(pos_len as u16).into()
            } else {
                self.sp().into()
            };

            let mut kw_args = indexmap::IndexMap::<IdentId, usize>::default();
            for (i, name) in kw_list.iter().enumerate() {
                kw_args.insert(*name, i);
                if outer != 0 {
                    let dst = self.push().into();
                    let src = BcLocal((pos_len + i) as u16).into();
                    self.emit(BytecodeInst::LoadDynVar { dst, src, outer }, loc);
                }
            }

            let hash_splat_pos = if let Some(kw_rest) = mother_args.kw_rest {
                let kw_rest = if outer == 0 {
                    BcLocal(kw_rest.0 - 1).into()
                } else {
                    self.load_dynvar(kw_rest, outer, loc)
                };
                vec![kw_rest]
            } else {
                vec![]
            };
            // Keyword parameters alone, or a `**kwrest` alone: the window
            // is the mother's own locals.
            let mut kw_order: Vec<KwElem> = kw_list.iter().map(|n| KwElem::Kw(*n)).collect();
            kw_order.extend(hash_splat_pos.iter().map(|_| KwElem::Splat));
            Some(KeywordArgs {
                kw_start,
                kw_args,
                hash_splat_pos,
                kw_order,
            })
        };

        let (block_fid, block_arg) = if let Some(block) = block {
            // Literal block on a parenless super: it replaces the
            // caller's block. The prism bridge only routes a typed
            // `BlockNode` here (a `&expr` block-argument goes through the
            // regular SuperNode path), which lowers to `NodeKind::Lambda`,
            // so `block_arg` always yields a compiled block fid and never
            // materializes a block-argument slot.
            let block_fid = self.block_arg(block, loc)?;
            (block_fid, None)
        } else {
            let block = self.push().into();
            self.emit_block_forward(block, outer, loc);
            (None, Some(block))
        };

        Ok(CallSite::new(
            None,
            pos_len,
            kw,
            splat_pos,
            block_fid,
            block_arg,
            pos_start,
            BcReg::Self_,
            dst,
            true,
        ))
    }

    ///
    /// Emit the block handler of the method `outer` lexical levels up into
    /// `dst`, to be passed on as the block argument of a call.
    ///
    /// A *proxy* handler encodes its home frame as a **dynamic** prev-cfp
    /// hop count, relative to the frame it is given to. For `outer == 0`
    /// the home frame *is* the current frame, so the VM / JIT bump that
    /// count by a static 1. For `outer > 0` no static count is right: a
    /// block re-yielded from inside another literal block puts an unknown
    /// number of frames between the two (issue #982), so the run time
    /// counts them on the live cfp chain (`Executor::forward_block_param`).
    /// Either way the handler is forwarded without materializing a Proc,
    /// so forwarding does not promote a frame to the heap.
    ///
    fn emit_block_forward(&mut self, dst: BcReg, outer: usize, loc: Loc) {
        let slot = self.block_param_slot_of(outer);
        self.emit(BytecodeInst::BlockArgProxy(dst, outer, slot), loc);
    }

    fn load_dynvar(&mut self, slot_id: SlotId, outer: usize, loc: Loc) -> BcReg {
        let dst = self.push().into();
        let src = BcLocal(slot_id.0 - 1).into();
        self.emit(BytecodeInst::LoadDynVar { dst, src, outer }, loc);
        dst
    }

    ///
    /// Handle ordinary arguments.
    ///
    fn positional_args(&mut self, arglist: &mut ArgList) -> Result<(BcReg, usize, Vec<usize>)> {
        // Splat expansion is deferred to dispatch (the arg register
        // holds the array itself), but a `&expr` block argument
        // evaluates *after* the positionals and may mutate a splatted
        // array in between (`m(*args, &args.pop)` — CRuby expands the
        // splat eagerly, so the pop is invisible). Take an eager copy
        // by rewriting `*expr` to `*[*expr]` when the block argument
        // is a real expression (literal blocks and bare proc locals
        // can't run code before dispatch).
        let risky_block = matches!(
            arglist.block.as_deref(),
            Some(node) if !matches!(node.kind, NodeKind::Lambda(_) | NodeKind::LocalVar(..))
        );
        if risky_block {
            for arg in arglist.args.iter_mut() {
                if matches!(arg.kind, NodeKind::Splat(_)) {
                    let loc = arg.loc;
                    let inner = std::mem::replace(arg, Node::new_nil(loc));
                    *arg = Node::new_splat(Node::new_array(vec![inner], loc), loc);
                }
            }
        }
        if arglist.args.len() == 1
            //&& arglist.block.is_none()
            && arglist.kw_args.is_empty()
            && arglist.hash_splat.is_empty()
            && !arglist.forwarding
        {
            if let NodeKind::LocalVar(0, ident) = &arglist.args[0].kind {
                // in the case of "f(a)"
                if let Some(local) = self.refer_local(ident) {
                    return Ok((local, 1, vec![]));
                }
            } /*  else if let NodeKind::Splat(deref!(node)) = &arglist.args[0].kind {
            // in the case of "f(*a)"
            if let NodeKind::LocalVar(0, ident) = &node.kind {
            if let Some(local) = self.refer_local(ident) {
            return Ok((local, 1, vec![0]));
            }
            }
            }*/
        };

        self.ordinary_args(std::mem::take(&mut arglist.args))
    }

    ///
    /// Evaluate a call site's keyword arguments into one contiguous
    /// register window, **in source order**.
    ///
    /// Literal `k: v` pairs and `**hash` splats reach us in two lists
    /// (`ArgList::kw_args` / `hash_splat`) plus the record of how they
    /// interleaved (`hash_splat_after`). Walking that interleaving here
    /// buys two things Ruby requires and the old "all pairs, then all
    /// splats" walk did not (#1407): the operands are *evaluated* left
    /// to right, and `kw_order` tells every consumer which source came
    /// first, so the later one wins a duplicated key and a `**kwrest`
    /// hash keeps the source's key order.
    ///
    /// One register per element, in order, so `kw_order[i]` describes
    /// `kw_start + i` — the invariant the runtime and the encoder read
    /// the window by.
    ///
    fn keyword_arg(&mut self, arglist: &mut ArgList) -> Result<Option<KeywordArgs>> {
        let kw_args_list = std::mem::take(&mut arglist.kw_args);
        let hash_splat = std::mem::take(&mut arglist.hash_splat);
        let hash_splat_after = std::mem::take(&mut arglist.hash_splat_after);
        if kw_args_list.is_empty() && hash_splat.is_empty() {
            return Ok(None);
        }
        // An `ArgList` that carries no interleaving (nothing but the
        // prism bridge builds one with splats today) keeps the old
        // reading: every literal keyword precedes every splat.
        debug_assert_eq!(hash_splat_after.len(), hash_splat.len());
        let ranks: Vec<usize> = if hash_splat_after.len() == hash_splat.len() {
            hash_splat_after
        } else {
            vec![kw_args_list.len(); hash_splat.len()]
        };

        let mut kw_args = indexmap::IndexMap::default();
        let kw_start = self.sp().into();
        let mut hash_splat_pos = vec![];
        let mut kw_order: Vec<KwElem> = vec![];
        let mut pairs = kw_args_list.into_iter();
        let mut emitted_pairs = 0usize;
        for (node, rank) in hash_splat.into_iter().zip(ranks) {
            while emitted_pairs < rank
                && let Some((name, value)) = pairs.next()
            {
                // The offset of this pair's register from `kw_start` is
                // the number of registers pushed so far. A repeated key
                // overwrites the offset, so `kw_args` always names the
                // *last* pair with that key — "last one wins" — while
                // `kw_order` keeps every mention, which is what tells the
                // runtime where in a `**kwrest` hash the key belongs
                // (`CallSiteInfo::kw_overwritten_literal`).
                let offset = kw_order.len();
                self.push_expr(value)?;
                let name = self.ident(&name);
                kw_args.insert(name, offset);
                kw_order.push(KwElem::Kw(name));
                emitted_pairs += 1;
            }
            kw_order.push(KwElem::Splat);
            hash_splat_pos.push(self.push_expr(node)?.into());
        }
        for (name, value) in pairs {
            let offset = kw_order.len();
            self.push_expr(value)?;
            let name = self.ident(&name);
            kw_args.insert(name, offset);
            kw_order.push(KwElem::Kw(name));
        }
        Ok(Some(KeywordArgs {
            kw_start,
            kw_args,
            hash_splat_pos,
            kw_order,
        }))
    }

    fn block_arg(&mut self, block: Node, loc: Loc) -> Result<Option<FuncId>> {
        match block.kind {
            // A brace/`do` block *and* a lambda literal both lower to
            // `NodeKind::Lambda`. When the source was a lambda literal
            // passed as a block argument (`foo(&-> { ... })`) it must stay
            // a *lambda* (method-style func) so the resulting block/Proc
            // reports `lambda? == true` and keeps strict arity; an ordinary
            // block stays block-style. (See core/proc/lambda_spec "preserved
            // when passing a Proc with & ...".)
            NodeKind::Lambda(deref!(block)) => {
                return Ok(Some(if block.is_lambda {
                    self.handle_lambda(block)?
                } else {
                    self.handle_block(vec![], block)?
                }));
            }
            NodeKind::LocalVar(0, proc_local) => {
                let dst = self.push().into();
                if let Some(local) = self.refer_local(&proc_local) {
                    self.emit_mov(dst, local);
                    self.emit_block_code(dst, loc);
                } else {
                    let slot = self.block_param_slot_of(0);
                    self.emit(BytecodeInst::BlockArgProxy(dst, 0, slot), loc);
                }
            }
            NodeKind::LocalVar(outer, proc_local) => {
                let proc_local = self.ident(&proc_local);
                let dst = self.push().into();
                if let Some(src) = self.refer_dynamic_local_read(outer, proc_local) {
                    let src = src.into();
                    self.emit(BytecodeInst::LoadDynVar { dst, src, outer }, loc);
                    self.emit_block_code(dst, loc);
                } else {
                    assert_eq!(Some(proc_local), self.outer_block_param_name(outer));
                    self.emit_block_forward(dst, outer, loc);
                }
            }
            // `&nil` passes no block, and nothing else but a Symbol is
            // converted here.
            NodeKind::Nil => {
                self.push_expr(block)?;
            }
            _ => {
                let dst = self.push_expr(block)?.into();
                self.emit_block_code(dst, loc);
            }
        }
        Ok(None)
    }

    /// Convert the `&expr` value in `reg` into the block it passes, in
    /// place ([`BytecodeInst::BlockCode`]). A block parameter handed on
    /// (`&b` while `b` is still the frame's block) is not a `&expr` value
    /// and passes as the handler it is, as CRuby's `getblockparamproxy`.
    fn emit_block_code(&mut self, reg: BcReg, loc: Loc) {
        self.emit(BytecodeInst::BlockCode { dst: reg, src: reg }, loc);
    }
}
