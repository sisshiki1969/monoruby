use super::*;

#[derive(Clone, Copy)]
enum Counter {
    Local(BcReg),
    DynLocal(usize, BcLocal),
}

impl<'a> BytecodeGen<'a> {
    pub(super) fn gen_for(
        &mut self,
        param: Vec<(usize, String)>,
        iter: Node,
        body: BlockInfo,
        use_value: bool,
    ) -> Result<()> {
        let loc = iter.loc;
        // `for v in <Integer literal>..<expr>` is a counted loop written
        // out here, with no call of `Range#each` and no block, while that
        // is what `Range#each` would do (`gen_counted_for`). It binds one
        // loop variable: `for x, y in 1..3` is a block of two parameters
        // (`y` is `nil`), so it is left to `each` (#2795), as is the
        // endless `1..nil`.
        if param.len() == 1
            && !self.in_for_each_arm()
            && let NodeKind::Range {
                start: Some(start),
                end: Some(end),
                exclude_end,
                ..
            } = &iter.kind
            && let NodeKind::Integer(_) = start.kind
            && end.kind != NodeKind::Nil
        {
            let (start, end, exclude_end) = ((*start).clone(), (*end).clone(), *exclude_end);
            self.gen_counted_for(param, start, end, exclude_end, body, use_value, loc)
        } else {
            let use_mode = if use_value {
                UseMode2::Push
            } else {
                UseMode2::NotUse
            };
            self.gen_each(param, iter, body, use_mode, loc)
        }
    }

    ///
    /// `for <param> in <start>..<end>` with an Integer literal *start*.
    ///
    /// CRuby's `for` is a call of `each` with a block. The loop is
    /// compiled twice here, and a test where it is entered picks one
    /// (`__for_counted_q` asked of *end*; for an Integer a constant in
    /// compiled code, behind the guard for its class): the counted loop
    /// — a compare, the body in line and an increment — while *end* is
    /// an Integer or a Float that is a number, `Range#each` is the
    /// builtin one and so are the operators of Integer the loop counts
    /// with; otherwise the Range and a call of its `each` with the body
    /// as a block (#2796, #2810). The second copy of
    /// the body costs its compilation and nothing at run time; a `for`
    /// inside it is compiled to `each` alone (`ISeqInfo::for_each_arm`).
    ///
    fn gen_counted_for(
        &mut self,
        param: Vec<(usize, String)>,
        start: Node,
        end: Node,
        exclude_end: bool,
        body: BlockInfo,
        use_value: bool,
        loc: Loc,
    ) -> Result<()> {
        let c_name = self.ident(&param[0].1);
        let c_outer = param[0].0;
        let counter = if c_outer == 0 {
            Counter::Local(self.assign_local(c_name).into())
        } else {
            Counter::DynLocal(
                c_outer,
                self.refer_dynamic_local(c_outer, c_name).unwrap().into(),
            )
        };
        let each_body = body.clone();

        let break_dest = self.new_label();
        let next_dest = self.new_label();
        let ret = if use_value {
            Some(self.sp().into())
        } else {
            None
        };
        let loop_start = self.new_label();
        let loop_exit = self.new_label();
        let each_arm = self.new_label();
        let for_end = self.new_label();
        // `redo` restarts the body with the loop variable as the body
        // left it (CRuby: the block's parameter is not bound again), so
        // its target is behind the copy of the counter into it.
        let body_start = self.new_label();
        self.loop_push(break_dest, next_dest, body_start, ret);

        // +------+
        // | iter | (when use_value)
        // +------+
        // | tmp  |
        // +------+
        // | end  |
        // +------+
        // | dst  |
        // +------+
        let iter = if use_value {
            Some(self.push().into())
        } else {
            None
        };
        let tmp: BcReg = self.push_expr(start)?.into();
        let end: BcReg = self.push_expr(end)?.into();

        // Does the counted loop stand for `each` of this Range? Asked
        // of the end, so that an end that is no number says no.
        let dst = self.push().into();
        let mut callsite = CallSite::unary(IdentId::get_id("__for_counted_q"), end, Some(dst));
        callsite.bypass_visibility = true;
        self.emit_call(callsite, loc);
        self.pop(); // pop *dst*
        self.emit_condbr(dst, each_arm, false, false);

        if let Some(iter) = iter {
            self.emit(
                BytecodeInst::Range {
                    ret: iter,
                    start: tmp,
                    end,
                    exclude_end,
                },
                loc,
            );
        }

        self.apply_loop_head(loop_start, loc);
        let dst = self.push().into();
        self.emit(
            BytecodeInst::Cmp(
                if exclude_end {
                    CmpKind::Ge
                } else {
                    CmpKind::Gt
                },
                Some(dst),
                (tmp, end),
                true,
            ),
            loc,
        );
        self.pop(); // pop *dst*
        self.emit_condbr(dst, loop_exit, true, true);

        self.store_counter(counter, tmp, loc);
        self.apply_label(body_start);
        self.gen_expr(*body.body, UseMode2::NotUse)?;
        self.apply_label(next_dest);

        self.inc_reg(tmp, loc);
        self.emit_br(loop_start);

        self.apply_label(loop_exit);
        self.pop(); // pop *end*
        self.pop(); // pop *tmp*

        self.loop_pop();
        self.apply_label(break_dest);
        self.emit(BytecodeInst::LoopEnd, loc);
        self.emit_br(for_end);

        // The other arm: `(<tmp>..<end>).each { |<param>| <body> }`,
        // with *tmp* and *end* on the stack as the test left them.
        self.push(); // *tmp*
        self.push(); // *end*
        self.apply_label(each_arm);
        self.emit(
            BytecodeInst::Range {
                ret: tmp,
                start: tmp,
                end,
                exclude_end,
            },
            loc,
        );
        self.pop(); // pop *end*: the Range is in *tmp*
        let optional_params = self.for_block_params(param);
        let use_mode = match iter {
            Some(iter) => UseMode2::Store(iter),
            None => UseMode2::NotUse,
        };
        self.gen_each_with_params(optional_params, None, each_body, use_mode, true, loc)?;
        self.apply_label(for_end);
        Ok(())
    }

    fn inc_reg(&mut self, tmp: BcReg, loc: Loc) {
        let inc = self.push().into();
        self.emit_integer(inc, 1);
        self.emit(BytecodeInst::BinOp(BinOpK::Add, Some(tmp), (tmp, inc)), loc);
        self.pop();
    }

    fn store_counter(&mut self, counter: Counter, tmp: BcReg, loc: Loc) {
        match counter {
            Counter::Local(counter) => {
                self.emit_mov(counter, tmp);
            }
            Counter::DynLocal(outer, dyn_local) => {
                self.emit(
                    BytecodeInst::StoreDynVar {
                        dst: dyn_local.into(),
                        outer,
                        src: tmp,
                    },
                    loc,
                );
            }
        }
    }

    pub(super) fn gen_while(
        &mut self,
        cond_op: bool,
        cond: Node,
        body: Node,
        use_value: bool,
    ) -> Result<()> {
        let loop_start = self.new_label();
        let body_start = self.new_label();
        let succ_pos = self.new_label();
        let loop_exit = self.new_label();
        let ret = match use_value {
            true => Some(self.push_nil()),
            false => None,
        };
        // `next` re-checks the condition (→ `loop_start`); `redo` restarts the
        // body without re-evaluating it (→ `body_start`, after the condition).
        // `redo` is emitted as a `Redo` op, not a plain back-edge branch: the
        // interpreter runs it as a `goto` routed through the error path and
        // compiled code leaves through a side exit there, so the JIT never
        // sees a second back-edge into the loop body.
        self.loop_push(loop_exit, loop_start, body_start, ret);
        let loc = body.loc;
        // The loop's poll is at its condition, where CRuby's is (the
        // branch back): the line a signal handler's `caller` and an
        // Interrupt's backtrace show for a loop of several lines.
        self.apply_loop_head(loop_start, cond.loc);
        self.gen_opt_condbr(!cond_op, cond, succ_pos)?;
        self.apply_label(body_start);
        self.gen_expr(body, UseMode2::NotUse)?;
        self.emit_br(loop_start);
        self.apply_label(succ_pos);

        self.loop_pop();
        self.apply_label(loop_exit);
        self.emit(BytecodeInst::LoopEnd, loc);

        Ok(())
    }

    // in postfix while, we must evaluate the body expr once at least.
    pub(super) fn gen_while_begin_postfix(
        &mut self,
        cond_op: bool,
        cond: Node,
        body: Node,
        use_value: bool,
    ) -> Result<()> {
        let loop_start = self.new_label();
        let break_dest = self.new_label();
        let next_dest = self.new_label();
        let ret = match use_value {
            true => Some(self.sp().into()),
            false => None,
        };
        self.loop_push(break_dest, next_dest, loop_start, ret);
        let loc = body.loc;
        // `begin ... end while false` (and `... until true`) runs the body
        // exactly once and never takes the back edge: it is a labeled block
        // whose `break` / `next` are forward jumps, not a loop. Code
        // generators that lower a structured `block` into Ruby (dewasm's
        // Ruby backend does) nest it deeply, and a `LoopStart` per level
        // would make the JIT's back-edge analysis walk each nesting level's
        // body once per enclosing level — exponential in the depth. Emit
        // the body with no loop markers and no condition at all.
        let single_shot = match cond.kind {
            NodeKind::Bool(b) => b != cond_op,
            NodeKind::Nil => cond_op,
            _ => false,
        };
        if single_shot {
            self.apply_label(loop_start);
            self.gen_expr(body, UseMode2::NotUse)?;
            self.apply_label(next_dest);
            if use_value {
                self.push_nil();
            }
            self.loop_pop();
            self.apply_label(break_dest);
            return Ok(());
        }
        // At the condition, as in `gen_while`: the last line of
        // `begin ... end until cond`.
        self.apply_loop_head(loop_start, cond.loc);
        self.gen_expr(body, UseMode2::NotUse)?;
        self.apply_label(next_dest);
        self.gen_opt_condbr(cond_op, cond, loop_start)?;

        if use_value {
            self.push_nil();
        }
        self.loop_pop();
        self.apply_label(break_dest);
        self.emit(BytecodeInst::LoopEnd, loc);

        Ok(())
    }

    fn gen_case_teq_condbr(
        &mut self,
        when: Node,
        reg: BcReg,
        cont_pos: Label,
        jmp_if_true: bool,
        case_dispatch: bool,
    ) -> Result<()> {
        if let NodeKind::Splat(deref!(when)) = when.kind {
            let loc = when.loc;
            let old = self.temp;
            let lhs = self.push_expr(when)?.into();
            self.emit(
                BytecodeInst::ArrayTEq {
                    lhs,
                    rhs: reg,
                    rescue_clause: false,
                },
                loc,
            );
            self.temp = old;
            self.emit_condbr(lhs, cont_pos, jmp_if_true, false);
            Ok(())
        } else {
            self.gen_teq_condbr(when, reg, cont_pos, jmp_if_true, case_dispatch)
        }
    }

    /// Emit the condition test for one `when` value of a *subjectless*
    /// `case` (`case; when cond; ...`), where each `when` value is tested
    /// for plain truthiness rather than `===`.
    fn gen_case_cond_condbr(
        &mut self,
        when: Node,
        cont_pos: Label,
        jmp_if_true: bool,
    ) -> Result<()> {
        if when.is_splat() {
            // `when *arr` with no subject matches when any element of `arr`
            // is truthy. `when` is the `Splat` node itself, so wrapping it in
            // an array literal expands the splat (mirroring CRuby's
            // `splatarray`); `ArrayAny` then tests truthiness of any element
            // (CRuby's `checkmatch` with `VM_CHECKMATCH_TYPE_WHEN`), without
            // any user-visible method call.
            let loc = when.loc;
            let old = self.temp;
            let arr: BcReg = self.push().into();
            self.gen_array(arr, vec![when], loc)?;
            self.emit(BytecodeInst::ArrayAny { reg: arr }, loc);
            self.temp = old;
            self.emit_condbr(arr, cont_pos, jmp_if_true, false);
            Ok(())
        } else {
            self.gen_opt_condbr(jmp_if_true, when, cont_pos)
        }
    }

    pub(super) fn gen_case(
        &mut self,
        cond: Option<Box<Node>>,
        when_: Vec<CaseBranch>,
        else_: Node,
        use_mode: UseMode2,
    ) -> Result<()> {
        fn check_opt(when_: &[CaseBranch]) -> Option<(u16, u16)> {
            let branch_len = when_.iter().fold(0, |acc, branch| acc + branch.when.len());
            if branch_len < 8 {
                return None;
            }
            let mut min = 2048;
            let mut max = 0;
            let b = when_.iter().all(|cb| {
                cb.when.iter().all(|node| {
                    if let NodeKind::Integer(i) = node.kind {
                        if (0..2048).contains(&i) {
                            min = min.min(i);
                            max = max.max(i);
                            return true;
                        }
                    }
                    false
                })
            });
            if b {
                Some((min as u16, max as u16))
            } else {
                None
            }
        }

        let else_pos = self.new_label();
        let exit_pos = self.new_label();
        let base = self.temp;
        if let Some(deref!(cond)) = cond {
            let loc = cond.loc;
            let reg = self.push_expr(cond)?.into();
            if let Some((min, max)) = check_opt(&when_) {
                let mut table = vec![];
                let mut bodies = vec![];
                // A key the table does not answer for — one that is no
                // number, special constant or String, or any key once an
                // `===` the dispatch stands on was replaced
                // (`OptCaseInfo::find`, `runtime::opt_case`) — goes through
                // the `when` values one by one, as a `case` of fewer of
                // them does. `labels` is [fallback, else, then...].
                let fallback_pos = self.new_label();
                let mut fallback = vec![];
                let mut labels = vec![fallback_pos, else_pos];
                for branch in when_ {
                    let CaseBranch { body: deref!(body), when } = branch;
                    let then_pos = self.new_label();
                    labels.push(then_pos);
                    for when in when {
                        let idx = if let NodeKind::Integer(i) = when.kind {
                            i as u16 - min
                        } else {
                            unreachable!()
                        };
                        table.push((idx, then_pos));
                        fallback.push((when, then_pos));
                    }
                    bodies.push((then_pos, body));
                }
                self.emit(
                    BytecodeInst::OptCase {
                        reg,
                        min,
                        max,
                        table,
                        labels,
                    },
                    loc,
                );
                // Every jump forward: the JIT takes a backward one for a
                // loop's back edge.
                self.apply_label(fallback_pos);
                for (when, then_pos) in fallback {
                    self.gen_teq_condbr(when, reg, then_pos, true, true)?;
                }
                self.temp = base;
                self.emit_br(else_pos);
                for (then_pos, body) in bodies {
                    // Reached from the fallback above too, which holds the
                    // key (`reg`) still.
                    self.temp = base + 1;
                    self.apply_label(then_pos);
                    self.temp = base;
                    self.gen_expr(body, use_mode)?;
                    if !use_mode.is_ret() {
                        self.emit_br(exit_pos);
                    }
                }
            } else {
                // CRuby's `opt_case_dispatch`: a `case` whose `when` values
                // are all literals compares by value (`CaseTEq`).
                let case_dispatch = when_.iter().all(|branch| {
                    branch.when.iter().all(|node| {
                        matches!(
                            node.kind,
                            NodeKind::Nil
                                | NodeKind::Bool(_)
                                | NodeKind::Integer(_)
                                | NodeKind::Bignum(_)
                                | NodeKind::Float(_)
                                | NodeKind::Symbol(_)
                                | NodeKind::String(_)
                                | NodeKind::Bytes(_)
                                | NodeKind::EncodedString(..)
                        )
                    })
                });
                for branch in when_ {
                    let CaseBranch { body: deref!(body), mut when } = branch;
                    let succ_pos = self.new_label();
                    if when.len() == 1 {
                        let when = when.remove(0);
                        self.gen_case_teq_condbr(when, reg, succ_pos, false, case_dispatch)?;
                    } else {
                        let then_pos = self.new_label();
                        for when in when {
                            self.gen_case_teq_condbr(when, reg, then_pos, true, case_dispatch)?;
                        }
                        self.emit_br(succ_pos);
                        self.apply_label(then_pos);
                    }

                    self.temp = base;
                    self.gen_expr(body, use_mode)?;

                    if !use_mode.is_ret() {
                        self.emit_br(exit_pos);
                    }
                    self.temp = base + 1;
                    self.apply_label(succ_pos);
                }
            }
        } else {
            for branch in when_ {
                let CaseBranch { body: deref!(body), mut when } = branch;
                let succ_pos = self.new_label();
                if when.len() == 1 {
                    let when = when.remove(0);
                    self.gen_case_cond_condbr(when, succ_pos, false)?;
                } else {
                    let then_pos = self.new_label();
                    for when in when {
                        self.gen_case_cond_condbr(when, then_pos, true)?;
                    }
                    self.emit_br(succ_pos);
                    self.apply_label(then_pos);
                }

                self.gen_expr(body, use_mode)?;

                if !use_mode.is_ret() {
                    self.emit_br(exit_pos);
                }
                self.temp = base;
                self.apply_label(succ_pos);
            }
        }

        self.temp = base;
        self.apply_label(else_pos);
        self.gen_expr(else_, use_mode)?;

        self.apply_label(exit_pos);
        match use_mode {
            UseMode2::Push => assert_eq!(self.temp, base + 1),
            _ => assert_eq!(self.temp, base),
        }
        Ok(())
    }

    pub(super) fn gen_begin(
        &mut self,
        body: Node,
        rescue: Vec<RescueEntry>,
        else_: Option<Box<Node>>,
        ensure: Option<Box<Node>>,
        use_mode: UseMode2,
    ) -> Result<()> {
        let base = self.temp;
        // When this begin has rescue clauses, capture the `$!` active on
        // entry into a hidden local. CRuby restores `$!` to its previous
        // value when a rescue clause completes normally — for a nested
        // rescue that is the *outer* exception, not nil — so a matched
        // clause restores from this slot instead of clearing to nil. An
        // anonymous local (not a temp) survives the whole begin/rescue/
        // ensure region without being reused as scratch.
        let errinfo_save: Option<BcReg> = if !rescue.is_empty() || ensure.is_some() {
            let reg: BcReg = self.add_local(None).into();
            // Not an instruction of any statement: the first one of the
            // body is where a `:line` belongs.
            self.emit_unplaced(BytecodeInst::LoadGvar {
                dst: reg,
                name: IdentId::get_id(crate::globals::ERRINFO_INTERNAL_GVAR),
            });
            Some(reg)
        } else {
            None
        };
        // This region's id, shared by every exception entry it emits
        // below and by its entry on the `ensure` stack, so a replayed copy
        // of its body can name it.
        let region_id = self.new_region_id();
        self.ensure
            .push((ensure.as_deref().cloned(), errinfo_save, region_id));
        let ensure_label = self.new_label();
        let body_use = if else_.is_some() {
            // if else_ exists, rescue must also exists.
            UseMode2::NotUse
        } else if ensure.is_some() && use_mode.is_ret() {
            UseMode2::Push
        } else {
            use_mode
        };
        let rescue_use = if ensure.is_some() && use_mode.is_ret() {
            UseMode2::Push
        } else {
            use_mode
        };
        let body_start = self.new_label();
        let body_end = self.new_label();
        let range = body_start..body_end;
        self.apply_label(body_start);
        self.gen_expr(body, body_use)?;
        let finish = self.temp;
        self.apply_label(body_end);
        let else_label = self.new_label();
        if !rescue.is_empty() {
            if !body_use.is_ret() {
                self.emit_br(else_label);
            }
            self.temp = base;
            let err_reg = self.push().into();
            // The balanced stack level while matching a rescue clause: only
            // `err_reg` is live. A clause's `=> target` capture may leave
            // scratch temps above this (e.g. `rescue => self[:error]` reserves
            // base/index/src), so the match code below resets to it.
            let match_temp = self.temp;
            let rescue_pos = self.new_label();
            self.apply_label(rescue_pos);
            self.retry_labels.push(RetryTarget {
                dest: body_start,
                errinfo_save,
                ensure_depth: self.ensure.len(),
            });

            for RescueEntry {
                exception_list,
                assign,
                body: deref!(body),
            } in rescue
            {
                // What `:rescue` reports: the line of the first thing a
                // matched clause does, binding the exception or, without
                // a `=> e`, its body.
                let rescue_loc = assign.as_ref().map_or(body.loc, |assign| assign.loc);
                let cont_pos = self.new_label();
                let next_pos = self.new_label();
                if !exception_list.is_empty() {
                    for ex in exception_list {
                        if ex.is_splat() {
                            // `rescue *list` / `rescue Foo, *list`: expand the
                            // operand into an Array (splatarray semantics —
                            // `#to_a` on a non-Array), then match `err` against
                            // any element via `ArrayTEq` (the same primitive
                            // `case ... when *arr` uses). Wrapping the splat
                            // node in a one-element Array literal performs the
                            // expansion.
                            let loc = ex.loc;
                            let old = self.temp;
                            let ary = self.push_expr(Node::new_array(vec![ex], loc))?.into();
                            self.emit(
                                BytecodeInst::ArrayTEq {
                                    lhs: ary,
                                    rhs: err_reg,
                                    rescue_clause: true,
                                },
                                loc,
                            );
                            self.temp = old;
                            self.emit_condbr(ary, cont_pos, true, false);
                        } else {
                            self.gen_rescue_teq_condbr(ex, err_reg, cont_pos, true)?;
                        }
                    }
                    self.emit_br(next_pos);
                } else {
                    // A bare `rescue` (no exception list, with or without a
                    // `=> e` capture) is `rescue StandardError`: only
                    // StandardError and its subclasses are caught, so a
                    // non-StandardError (Exception, SignalException,
                    // SystemExit, …) propagates instead of being swallowed.
                    // The class itself (`::StandardError`), not whatever
                    // the name resolves to lexically: a body under
                    // BasicObject has no `StandardError` in scope, and
                    // CRuby compares against `rb_eStandardError`.
                    let std_err = Node::new_const(
                        "StandardError".to_string(),
                        true,
                        None,
                        vec![],
                        Loc::default(),
                    );
                    // The match of a clause, like one that names its
                    // classes: the instruction TracePoint's `:rescue`
                    // is raised from.
                    self.gen_rescue_teq_condbr(std_err, err_reg, cont_pos, true)?;
                    self.emit_br(next_pos);
                };
                self.apply_label(cont_pos);
                // Where the clause goes on once it has matched (binding
                // the exception, the body, or the `$!` restore of an
                // empty one): the matches in front of it are this
                // clause's, and `:rescue` reports the clause.
                self.rescue_sites.push((self.ir.len(), rescue_loc));
                // `=> target` is assigned by the clause that matched,
                // and by no other. `err_reg` is still live, and the
                // target may reserve scratch temps above it
                // (`rescue => self[:error]`: base, index, source).
                self.temp = match_temp;
                if let Some(deref!(assign)) = assign {
                    let loc = assign.loc;
                    // `rescue => recv&.attr`: assign the caught exception via a
                    // safe-navigation setter — skip the store when `recv` is nil.
                    if matches!(&assign.kind,
                        NodeKind::MethodCall { arglist, safe_nav: true, .. }
                            if arglist.args.is_empty()
                                && arglist.block.is_none()
                                && arglist.kw_args.is_empty())
                    {
                        let NodeKind::MethodCall {
                            receiver: deref!(receiver),
                            method,
                            ..
                        } = assign.kind
                        else {
                            unreachable!()
                        };
                        let setter = self.ident(&format!("{method}="));
                        let old = self.temp;
                        let recv = self.push_expr(receiver)?.into();
                        let skip = self.new_label();
                        self.emit_nilbr(recv, skip, old);
                        let arg = self.push().into();
                        self.emit_mov(arg, err_reg);
                        let callsite = CallSite::simple(setter, 1, arg, recv, None);
                        self.emit_method_assign(callsite, loc);
                        self.temp = old;
                        self.apply_label(skip);
                    } else {
                        let (lhs, rest) = self.eval_lvalue(&assign)?;
                        assert!(!rest);
                        self.emit_assign(err_reg, lhs, None, loc);
                    }
                };
                self.temp = base;
                self.rescue_depth += 1;
                self.gen_expr(body, rescue_use)?;
                self.rescue_depth -= 1;
                if !rescue_use.is_ret() {
                    // Restore `$!` to the value active before this begin when
                    // the rescue clause completes normally. CRuby restores the
                    // previous exception (nil at the top level, the outer
                    // exception when nested), rather than always clearing to nil.
                    self.emit(
                        BytecodeInst::StoreGvar {
                            val: errinfo_save.expect("rescue clause without errinfo save slot"),
                            name: IdentId::get_id(crate::globals::ERRINFO_INTERNAL_GVAR),
                        },
                        Loc::default(),
                    );
                    self.emit_br(ensure_label);
                }
                self.temp = base + 1;
                self.apply_label(next_pos);
            }
            self.retry_labels.pop();
            self.temp = finish;
            // `no_match_pos` is reached both by fall-through (no rescue clause
            // matched) and — when there is an `ensure` — as the exception
            // handler for the rescue-matching / rescue-body region below: on a
            // raise there the runtime stores the new exception into `err_reg`,
            // so running the `ensure` and re-raising `err_reg` propagates it
            // (the `ensure` body's own `raise`/`return`/`throw` still overrides
            // via `defer_unwind` / `EnsureEnd`).
            let no_match_pos = self.new_label();
            self.apply_label(no_match_pos);
            // The exception-path copy of the `ensure` body, with the
            // re-raise (`ISeqInfo::detached`).
            let detached_start = self.ir.len();
            // no rescue branch was matched.
            if let Some(deref!(ensure)) = &ensure {
                // Keep `err_reg` reserved while emitting the `ensure` body: the
                // re-raise below reads the in-flight exception back out of
                // `err_reg`, so the body's scratch temps must not reuse that
                // slot. `match_temp` sits one slot above `err_reg` (only
                // `err_reg` is live here), so generating the body from there
                // leaves the exception intact. (Without this the body would
                // start at `finish`, which can alias `err_reg` and cause a
                // non-exception value — e.g. a `puts` string — to be re-raised.)
                let saved = self.temp;
                self.temp = match_temp;
                // This inline copy IS the region's ensure body: a `return`
                // written in it must not replay it (only the outer regions
                // run), but it must still restore the region's `$!` save —
                // the runtime set `$!` to the in-flight exception when it
                // jumped here. Blank the body (keeping the save slot) and
                // bump `rescue_depth` so `gen_all_pending_ensures` emits
                // the restores.
                let region_body = self.ensure.last_mut().unwrap().0.take();
                self.rescue_depth += 1;
                self.gen_expr(ensure.clone(), UseMode2::NotUse)?;
                self.rescue_depth -= 1;
                self.ensure.last_mut().unwrap().0 = region_body;
                self.temp = saved;
            }
            // The frame is left where its `ensure` body ends: the line
            // `:return` reports for it.
            let reraise = ensure.as_ref().map_or(Loc::default(), |e| last_loc(e));
            self.emit(BytecodeInst::Raise(err_reg), reraise);
            if ensure.is_some() {
                self.detached.push((detached_start, self.ir.len()));
            }
            let handled_end = self.new_label();
            self.apply_label(handled_end);

            self.exception_table.push(ExceptionEntry {
                region_id,
                range,
                rescue: Some(rescue_pos),
                ensure: if ensure.is_some() {
                    Some(ensure_label)
                } else {
                    None
                },
                err_reg: Some(err_reg),
                // A frame suspended anywhere in the rescue-clause span
                // (matching code + clause bodies) has `$!` set to the
                // caught exception; a non-local exit passing through
                // must restore it from the region-entry save.
                rescue_range: Some(rescue_pos..no_match_pos),
                // ... and so has one that got past the clauses: no
                // clause matched, or the exception path's `ensure` body
                // is running, up to the re-raise.
                handled_range: Some(rescue_pos..handled_end),
                errinfo_save,
            });
            // An exception (or `return` / `throw`) raised while matching a
            // rescue clause or running a matched clause's body must still run
            // this frame's `ensure`. The begin-body exception entry above only
            // covers `range` (the body), so cover the rescue region too — but
            // only when there is an `ensure` to run (otherwise such an
            // exception simply propagates, which is already correct).
            if ensure.is_some() {
                self.exception_table.push(ExceptionEntry {
                    region_id,
                    range: rescue_pos..no_match_pos,
                    rescue: Some(no_match_pos),
                    ensure: Some(ensure_label),
                    err_reg: Some(err_reg),
                    rescue_range: None,
                    handled_range: None,
                    errinfo_save: None,
                });
            }
        } else {
            if let Some(else_) = else_ {
                return Err(self.syntax_error("else without rescue is useless", else_.loc));
            }
            // no rescue branch.
            if let Some(deref!(ensure)) = &ensure {
                self.emit_br(else_label);
                let err_reg = self.push().into();
                let rescue_pos = self.new_label();
                self.apply_label(rescue_pos);
                // Same protocol as the rescue+ensure exception copy above:
                // blank the region's body (a `return` inside must not
                // replay it) but keep its `$!` save slot restorable, and
                // mark the context as exception-path so the restores are
                // emitted.
                let region_body = self.ensure.last_mut().unwrap().0.take();
                self.rescue_depth += 1;
                let start = self.ir.len();
                self.gen_expr(ensure.clone(), UseMode2::NotUse)?;
                self.rescue_depth -= 1;
                self.ensure.last_mut().unwrap().0 = region_body;
                self.emit(BytecodeInst::Raise(err_reg), last_loc(ensure));
                // The exception-path copy, with its re-raise
                // (`ISeqInfo::detached`).
                self.detached.push((start, self.ir.len()));
                self.pop();
                let handled_end = self.new_label();
                self.apply_label(handled_end);

                self.exception_table.push(ExceptionEntry {
                    region_id,
                    range,
                    rescue: Some(rescue_pos),
                    ensure: Some(ensure_label),
                    err_reg: Some(err_reg),
                    rescue_range: None,
                    // The body runs with `$!` set to the exception that
                    // brought it here.
                    handled_range: Some(rescue_pos..handled_end),
                    errinfo_save,
                });
            } else {
                self.exception_table.push(ExceptionEntry {
                    region_id,
                    range,
                    rescue: None,
                    ensure: None,
                    err_reg: None,
                    rescue_range: None,
                    handled_range: None,
                    errinfo_save: None,
                });
            }
        }
        self.apply_label(else_label);
        if let Some(deref!(else_)) = else_ {
            self.gen_expr(else_, rescue_use)?;
        }
        self.apply_label(ensure_label);
        self.ensure.pop().unwrap();
        if let Some(deref!(ensure)) = ensure {
            self.gen_expr(ensure, UseMode2::NotUse)?;
            self.emit(BytecodeInst::EnsureEnd, Loc::default());
            if use_mode.is_ret() {
                self.emit_ret(None)?;
            }
        }
        match use_mode {
            UseMode2::Push => assert_eq!(self.temp, base + 1),
            _ => assert_eq!(self.temp, base),
        }

        Ok(())
    }
}

/// Where *body* ends: the end of its last statement.
fn last_loc(body: &Node) -> Loc {
    let end = match &body.kind {
        NodeKind::CompStmt(nodes) => nodes.last().map_or(body.loc.1, |node| node.loc.1),
        _ => body.loc.1,
    };
    Loc(end, end)
}

#[cfg(test)]
mod test {
    use crate::tests::*;
    #[test]
    fn for_range() {
        run_tests(&[
            "a = []; for i in 0..3; a << i; end; a << i; a",
            "a = []; for i in 0...3; a << i; end; a << i; a",
            "a = []; r = 0..3; for i in r; a << i; end; a << i; a",
            "a = []; r = 0...3; for i in r; a << i; end; a << i; a",
            "a = []; i = 42; 1.times { for i in 0..3; a << i; end }; a << i; a",
            "a = []; for i in 0..2; a << i; i = i + 10; end; [a, i]",
            "a = []; i = 42; 1.times { for i in 0..2; a << i; i = i + 10; end }; [a, i]",
            "for i in 1..nil; break i if i > 2; end",
            "a = []; for i in 1...nil; a << i; break if i > 2; end; a",
        ]);
    }

    /// #2795: several loop variables over a literal Integer Range are a
    /// block of several parameters, not the counted loop of one.
    #[test]
    fn for_range_with_several_variables() {
        run_tests(&[
            "a = []; for x, y in 1..3; a << [x, y]; end; a << x << y; a",
            "a = []; n = 3; for x, y in 0...n; a << [x, y]; end; a",
            "a = []; for x, (y, z) in 1..2; a << [x, y, z]; end; a",
            "a = []; x = y = 42; 1.times { for x, y in 1..2; a << [x, y]; end }; a << x << y; a",
            "$a = []; for $x, @y in 1..2; $a << [$x, @y]; end; $a",
            "for x, y in 1..3; end",
            "for x, y in 1..3; break x + 10 if x == 2; end",
        ]);
    }

    /// What the cases below run: `for` loops over a literal Integer
    /// Range in every shape the counted loop has (a literal or a computed
    /// end, a nest, the loop's value, `break` / `next`, a loop variable of
    /// an enclosing scope, a non-local target, a local born in the body).
    const COUNTED_FORS: &str = r##"
        def lit; a = []; for x in 1..3; a << x; end; a; end
        def upto(n); a = []; for x in 1..n; a << x; end; a << x; a; end
        def excl(n); a = []; for x in 0...n; a << x; end; a; end
        def nest(n)
          a = []
          for i in 1..n
            for j in 0...n
              for k in 0..1
                a << i * 100 + j * 10 + k
              end
            end
          end
          a
        end
        def value(n) = [(for x in 1..n; end), (for x in 1..n; break x * 2; end)]
        def skip(n); a = []; for x in 1..n; next if x.odd?; a << x; end; a; end
        def outer(n); x = 0; a = []; 1.times { for x in 1..n; a << x; end }; a << x; a; end
        def ivar(n); for @v in 1..n; end; @v; end
        def born(n); for x in 1..n; y = x; end; y; end
        def ret(n); for x in 1..n; return x; end; :none; end
        def sum(n); s = 0; for x in 1..n; s += x; end; s; end
        def all = [lit, upto(3), excl(3), nest(2), value(3), skip(4), outer(2), ivar(2), born(3), ret(3), sum(100)]
    "##;

    /// #2796: a `for` over a literal Integer Range is a call of
    /// `Range#each` as the program has it. The redefinition comes after
    /// the loops have been compiled, and goes away again.
    #[test]
    fn for_range_calls_a_redefined_each() {
        run_test_once(
            &[
                COUNTED_FORS,
                r##"
            res = []
            x = nil
            40.times { x = all }
            res << x
            class Range
              alias_method :__builtin_each, :each
              def each; yield 7; yield 8, 9; end
            end
            40.times { x = all }
            res << x
            class Range
              alias_method :each, :__builtin_each
            end
            40.times { x = all }
            res << x
            # Wrapped: another method, although it walks the same.
            class Range
              def each(&b) = __builtin_each(&b)
            end
            res << all
            class Range
              alias_method :each, :__builtin_each
            end
            res << all
            "##,
            ]
            .concat(),
        );
    }

    /// The same for an `each` that a module prepended to Range brings.
    #[test]
    fn for_range_calls_a_prepended_each() {
        run_test_once(
            &[
                COUNTED_FORS,
                r##"
            res = []
            x = nil
            40.times { x = all }
            res << x
            module ForEachTwice
              def each; super { |v| yield v; yield v }; end
            end
            Range.prepend(ForEachTwice)
            40.times { x = all }
            res << x
            "##,
            ]
            .concat(),
        );
    }

    /// CRuby's `Range#each` over two Integers calls no method of
    /// Integer, so a redefined `Integer#+` / `#>` / `#>=` does not change
    /// how many times the loop runs.
    #[test]
    fn for_range_ignores_redefined_integer_operators() {
        run_test_once(
            &[
                COUNTED_FORS,
                r##"
            res = []
            x = nil
            40.times { x = all }
            res << x
            class Integer
              alias_method :__plus, :+
              alias_method :__gt, :>
              alias_method :__ge, :>=
              def +(o) = __plus(o).__plus(1)
            end
            # Often enough for the loops to be compiled again.
            10.times { x = [lit, upto(3), excl(3), skip(4), ret(3), sum(4)] }
            class Integer
              alias_method :+, :__plus
              def >(o) = true
              def >=(o) = true
            end
            y = [lit, upto(3), excl(3), nest(2), value(3), outer(2), born(3), sum(4)]
            class Integer
              alias_method :>, :__gt
              alias_method :>=, :__ge
            end
            res << x << y
            40.times { x = all }
            res << x
            "##,
            ]
            .concat(),
        );
    }

    /// An end that is a number but no Fixnum: the counted loop compares
    /// with it as `Range#each` does.
    #[test]
    fn for_range_with_an_end_that_is_no_fixnum() {
        run_test(
            r##"
            def upto(n); a = []; for x in 1..n; a << x; break if a.size > 4; end; a; end
            def below(n); a = []; for x in 1...n; a << x; break if a.size > 4; end; a; end
            [
              upto(3.5), below(3.0), below(3.5), upto(-1.5), upto(2**70), below(2**64 - 2**64 + 3),
              upto(Float::INFINITY), upto(3r), upto(2.9),
            ]
            "##,
        );
    }

    /// An end that is no number is left to the Range (#2810): an
    /// endless one for `nil`, `bad value for range` for what an Integer
    /// cannot be compared with (a NaN too), `each` for what it can. The
    /// same once the loop is compiled for an Integer end.
    #[test]
    fn for_range_with_an_end_that_is_no_number() {
        run_test(
            r##"
            def upto(n); a = []; for x in 1..n; a << x; break if a.size > 4; end; a; end
            def below(n); a = []; for x in 1...n; a << x; break if a.size > 4; end; a; end
            def val(n); for x in 1..n; break if x > 3; end; end
            def sum(n); s = 0; for x in 1..n; s += x; end; s; end
            def t; yield; rescue => e; [e.class, e.message]; end
            o = Object.new; def o.<=>(x) = 0; def o.coerce(x) = [x, 3]
            r = []
            30.times { sum(10) }
            [nil, "a", :a, Float::NAN, 3, 3.5, 7/2r, 0, o, BasicObject.new, true, [1], 1..2].each do |e|
              r << t { upto(e) } << t { below(e) }
              r << t { v = val(e); v.is_a?(Range) ? [v.begin, v.end.equal?(e)] : v }
            end
            r << sum(10) << sum(3.5) << t { sum("a") } << t { sum(Float::NAN) } << sum(7/2r) << sum(10)
            30.times { r << upto(nil) << upto(2) << upto(2.5) }
            r
            "##,
        );
    }

    /// The body of a `for` that is a block (every `for` but the counted
    /// loop, and that one's `each` arm) shares the enclosing scope:
    /// what a definition is made on or under is an expression of that
    /// scope (#2819), `||=` may be the first to name a local, and a block
    /// parameter's default sees the block's own parameters (#2808).
    #[test]
    fn for_body_as_a_block_keeps_the_enclosing_scope() {
        run_tests(&[
            "for i in [1]; o = Object.new; class << o; def q = 1; end; r = o.q; end; r",
            "for i in [1]; o = Object.new; 2.times { class << o; FBQ ||= :q; end }; r = o.singleton_class.const_get(:FBQ); end; r",
            "for i in [1]; o = Object.new; class << o; FBW ||= :q; end; r = o.singleton_class.const_get(:FBW); end; r",
            "for i in [1]; sup = String; class FbA < sup; end; r = FbA.superclass; end; r",
            "for i in [1]; m = Module.new; class m::FbB; end; module m::FbM; end; r = m.constants.sort; end; r",
            "for i in [1]; sup = String; 1.times { class FbC < sup; end }; r = FbC.superclass; end; r",
            "for i in [1]; o = Object.new; def o.foo = 7; r = o.foo; end; r",
            "for i in [1]; o = Object.new; 1.times { def o.bar = 8 }; r = o.bar; end; r",
            "def fb_m; for i in [1, 2]; zz ||= i; yy = (yy || 0) + i; end; [zz, yy]; end; fb_m",
            "for i in [1]; r = [->(a, b = a) { b }.call(5), ->(a = a) { a }.call, ->(a, k: a) { k }.call(6)]; end; r",
            "for i in [1]; c = 3; r = [[1, 2]].map { |a, b = a| a + b + c }; l = ->(x, y = x + c) { [x, y] }.(2); end; [r, l]",
            // The same in the `each` arm of the counted loop.
            "class Range; alias_method :__fb_each, :each; def each(&b) = __fb_each(&b); end
             begin
               for i in 0..0
                 o = Object.new; class << o; def q = 1; end; def o.foo = 7
                 sup = Array; class FbD < sup; end
                 zz ||= 5
                 r = [o.q, o.foo, FbD.superclass, zz, ->(a, b = a) { b }.call(5)]
               end
             ensure
               class Range; alias_method :each, :__fb_each; end
             end
             r",
        ]);
    }

    /// A lone splat as the loop variable: `*a = <element>` per element.
    #[test]
    fn for_with_a_lone_splat() {
        run_tests(&[
            "a = []; for *x in [[1, 2], [3], 4, nil]; a << x; end; a << x; a",
            "a = []; for *x in 1..2; a << x; end; a",
            "for * in [[1]]; end",
            "a = []; for *@iv in [[1, 2], 3]; a << @iv; end; a",
            "a = []; x = 42; 1.times { for *x in [[1, [2]]]; a << x; end }; a << x; a",
            "def m; a = []; for *x in [[1, 2], [3]]; a << x; end; a; end; m",
        ]);
    }

    #[test]
    fn rescue_binding_inside_a_for_body() {
        // A `for` body becomes a block that shares the *enclosing*
        // scope, so everything it binds has to exist there before the
        // level shift turns it into a dynamic reference. `rescue => e`
        // binds, but `level_down` only recursed into the target, so a
        // `rescue => e` directly inside a `for` body was a fatal
        // "[FATAL] Bytecodegen: dynamic var e not found" — and the
        // variable still has to leak out of the loop, as Ruby's `for`
        // does.
        run_tests(&[
            r#"r = []; for o in [1, 2]; begin; raise "x#{o}"; rescue => e; r << [o, e.message]; end; end; r << e.message; r"#,
            r#"for o in [1]; begin; raise "q"; rescue => zz; end; end; zz.message"#,
            r#"def m; for o in [1]; begin; raise "q"; rescue => er; end; end; er.message; end; m"#,
            // Several clauses, and an `ensure` alongside.
            r#"r = []; for i in [1]; begin; raise "y"; rescue ArgumentError => a; r << :no; rescue => b; r << b.message; end; end; r << b.message; r"#,
            r#"r = []; for n in [1]; begin; raise "en"; rescue => e3; ensure; r << :ens; end; end; r << e3.message; r"#,
            // A real nested block inside the `for` body keeps its own
            // scope, as before.
            r#"r = []; for k in [1]; [2].each { |y| begin; raise "z"; rescue => e2; r << e2.message; end }; end; r"#,
            // The ordinary block form is unchanged.
            r#"r = []; [1].each { begin; raise "b"; rescue => be; r << be.message; end }; r"#,
        ]);
    }

    #[test]
    fn ensure_runs_when_rescue_clause_exits() {
        // An `ensure` must run — and its own `return` / `raise` must override
        // — when a rescue clause re-raises, raises a new exception, returns,
        // or throws. The rescue region (not just the begin body) is covered
        // by the ensure handler.
        run_test(
            r#"
            def m
              raise "orig"
            rescue
              raise "from rescue"
            ensure
              return "from ensure"
            end
            m
            "#,
        );
        run_test(
            r#"
            def m
              raise "orig"
            rescue
              raise "from rescue"
            ensure
              raise "from ensure"
            end
            begin; m; rescue => e; e.message; end
            "#,
        );
        // The ensure runs (side effect) even when the rescue body raises, and
        // a normally-completing ensure lets the rescue's exception propagate.
        run_test(
            r#"
            $log = []
            def m
              raise "orig"
            rescue
              raise "reraised"
            ensure
              $log << :ensure_ran
            end
            msg = (begin; m; rescue => e; e.message; end)
            [$log, msg]
            "#,
        );
        // return / throw / retry through rescue + ensure still behave.
        run_test(
            r#"
            $log = []
            def m
              raise "x"
            rescue
              return :from_rescue
            ensure
              $log << :ens
            end
            [m, $log]
            "#,
        );
        run_test(
            r#"
            $log = []
            r = catch(:t) do
              begin
                raise "x"
              rescue
                throw :t, :thrown
              ensure
                $log << :ens
              end
            end
            [r, $log]
            "#,
        );
        run_test(
            r#"
            $log = []
            def m
              n = 0
              begin
                n += 1
                raise "x" if n < 3
                n
              rescue
                retry if n < 3
              ensure
                $log << n
              end
            end
            [m, $log]
            "#,
        );
    }

    #[test]
    fn reraise_through_ensure_preserves_exception() {
        // Regression: `err_reg` (the slot the exception dispatcher stashes the
        // in-flight exception in, re-raised after the `ensure`) must not be
        // reused as a scratch temp by the `ensure` body. When it was, an
        // `ensure` that built a string (e.g. via `puts`/interpolation) left a
        // String in `err_reg`, so the re-raise handed a non-exception value to
        // the runtime and aborted the process. Here the outer `rescue` must
        // receive the original exception object, not the ensure's string.
        run_test(
            r#"
            o = StandardError.new "outer"
            i = StandardError.new "inner"
            begin
              raise o
            rescue
              begin
                begin
                  raise i
                rescue
                  raise i
                ensure
                  s = "ensure: #{i.message}"
                end
              rescue => e
                [e.class.name, e.message, e.equal?(i)]
              end
            end
            "#,
        );
        // Same shape without an outer pending exception, re-raising the bare
        // `$!` through an `ensure` whose body allocates scratch temps.
        run_test(
            r#"
            begin
              begin
                raise ArgumentError, "boom"
              rescue
                raise
              ensure
                _ = "x" * 4
              end
            rescue => e
              [e.class.name, e.message]
            end
            "#,
        );
    }

    #[test]
    fn errinfo_restored_after_rescue() {
        // CRuby restores `$!` when a rescue clause completes normally: to nil
        // at the top level, but to the *outer* exception inside a nested
        // rescue. Previously monoruby always cleared `$!` to nil.
        run_test(
            r#"
            log = []
            begin
              raise "outer"
            rescue
              begin
                raise "inner"
              rescue
                log << $!.message   # inner
              end
              log << $!.message     # outer (restored)
            end
            log << $!.inspect       # nil (restored at top level)
            log
            "#,
        );
        // Three levels deep, plus an `ensure` on the innermost.
        run_test(
            r#"
            log = []
            begin
              raise "L1"
            rescue
              begin
                raise "L2"
              rescue
                begin
                  raise "L3"
                rescue
                  log << $!.message
                ensure
                  log << $!.message
                end
                log << $!.message
              end
              log << $!.message
            end
            log << $!.inspect
            log
            "#,
        );
        // A re-raise that propagates out and is caught by the outer rescue
        // still leaves `$!` restored to nil at the top afterwards.
        run_test(
            r#"
            r = begin
              begin
                raise "a"
              rescue
                raise "b"
              end
            rescue => e
              e.message
            end
            [r, $!.inspect]
            "#,
        );
    }

    #[test]
    fn rescue_splat_exception_list() {
        // `rescue *list` matches the raised exception against every element
        // of the splatted list; `rescue Foo, *list` combines a literal entry
        // with the splat, and the operand is coerced with `#to_a`.
        run_test(
            r#"
            class E1 < StandardError; end
            class E2 < StandardError; end
            list = [E1, E2]
            r1 = begin; raise E2, "x"; rescue *list; :a; end
            r2 = begin; raise E1, "y"; rescue ArgumentError, *list; :b; end
            r3 = begin
                   begin; raise TypeError, "z"; rescue *list; :wrong; end
                 rescue TypeError
                   :propagated
                 end
            [r1, r2, r3]
            "#,
        );
        // `#to_a` coercion of a non-Array splat operand, and a single-class
        // (non-Array) operand handled as itself.
        run_test(
            r#"
            class E1 < StandardError; end
            class Custom; def to_a; [E1]; end; end
            r1 = begin; raise E1, "x"; rescue *Custom.new; :toa; end
            r2 = begin; raise E1, "y"; rescue *E1; :single; end
            [r1, r2]
            "#,
        );
    }

    #[test]
    fn break_keeps_the_loop_value() {
        // A `break` stores the loop's value into the loop's `ret` slot
        // instead of pushing it, so the generator's depth at the exit is one
        // short of the merge's at `break_dest`. The JIT discards every slot
        // above an instruction's recorded sp, so emitted at the lower depth
        // the value is dropped the instant it is stored, and the merge then
        // compiles a `ret` of an undefined slot. The calls before the result
        // are what makes the method hot enough to be compiled.
        run_test(
            r##"
            def a; begin; break; end while false; end
            def b; begin; break 7; end while false; end
            def c(x); begin; break 1 if x; break 2; end while false; end
            def d; i = 0; while true; i += 1; break i if i > 3; end; end
            def e; for i in 0..10; break i if i > 2; end; end
            def g; begin; begin; break 8; ensure; $ens = 1; end; end while false; end
            60.times { a; b; c(true); c(false); d; e; g }
            [a, b, c(true), c(false), d, e, g, $ens]
            "##,
        );
    }

    #[test]
    fn redo_loop() {
        // `redo` restarts the loop body without re-evaluating the condition
        // (so a side-effecting condition like `(i += 1)` does not re-run).
        // The `run_tests` harness wraps each snippet in a hot `for` loop, so
        // these also exercise a `while`-redo nested inside a loop-JIT'd loop.
        run_tests(&[
            "a=[]; i=0; j=0; while (i+=1)<3; a<<i; j+=1; redo if j<3; end; a",
            "a=[]; i=0; j=0; until (i+=1)>=3; a<<i; j+=1; redo if j<3; end; a",
            // `next` still re-checks the condition; `break` still exits.
            "i=0; r=[]; while (i+=1)<6; next if i==2; break if i==5; r<<i; end; r",
            // nested while, `redo` on the inner loop only
            "o=[]; x=0; while (x+=1)<3; y=0; k=0; while (y+=1)<3; k+=1; o<<[x,y]; redo if k<3 && x==1; end; end; o",
            // postfix / do-while form
            "a=[]; i=0; j=0; begin; a<<i; i+=1; j+=1; redo if j<3 && i==1; end while i<3; a",
            // a method-JIT'd body: a `while`-redo nested inside a `for` loop
            // (the redo must not corrupt the enclosing loop's counter).
            "def rr; o=[]; for k in 0..3; a=[]; i=0; j=0; while (i+=1)<3; a<<i; j+=1; redo if j<3; end; o<<a; end; o; end; rr",
        ]);
    }
}
