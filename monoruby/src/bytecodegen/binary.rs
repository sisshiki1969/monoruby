use super::*;
use ::paste::paste;

impl<'a> BytecodeGen<'a> {
    /// Generate bytecode Ir for binary operations.
    pub(super) fn gen_binop(
        &mut self,
        op: BinOp,
        lhs: Node,
        rhs: Node,
        use_mode: UseMode2,
        loc: Loc,
    ) -> Result<()> {
        match op {
            BinOp::Add => self.gen_add(use_mode, lhs, rhs, loc),
            BinOp::Sub => self.gen_sub(use_mode, lhs, rhs, loc),
            BinOp::Mul => self.gen_mul(use_mode, lhs, rhs, loc),
            BinOp::Div => self.gen_div(use_mode, lhs, rhs, loc),
            BinOp::Rem => self.gen_rem(use_mode, lhs, rhs, loc),
            BinOp::Exp => self.gen_exp(use_mode, lhs, rhs, loc),
            BinOp::BitOr => self.gen_bitor(use_mode, lhs, rhs, loc),
            BinOp::BitAnd => self.gen_bitand(use_mode, lhs, rhs, loc),
            BinOp::BitXor => self.gen_bitxor(use_mode, lhs, rhs, loc),
            BinOp::Shr => self.gen_shr(use_mode, lhs, rhs, loc),
            BinOp::Shl => self.gen_shl(use_mode, lhs, rhs, loc),
            BinOp::Match => self.gen_binop_method(IdentId::_MATCH, lhs, rhs, use_mode, loc),
            BinOp::Unmatch => self.gen_binop_method(IdentId::_UNMATCH, lhs, rhs, use_mode, loc),
            BinOp::Compare => self.gen_binop_method(IdentId::_CMP, lhs, rhs, use_mode, loc),
            BinOp::LAnd => self.gen_land(use_mode, lhs, rhs),
            BinOp::LOr => self.gen_lor(use_mode, lhs, rhs),
            BinOp::Cmp(kind) => self.gen_cmp(use_mode, kind, lhs, rhs, false, loc),
        }?;
        Ok(())
    }

    pub(super) fn gen_binop_method(
        &mut self,
        method: IdentId,
        lhs: Node,
        rhs: Node,
        use_mode: UseMode2,
        loc: Loc,
    ) -> Result<()> {
        let old = self.temp;
        let lhs = self.gen_expr_reg(lhs)?;
        let rhs = self.gen_expr_reg(rhs)?;
        self.temp = old;
        let ret = match use_mode {
            UseMode2::Push | UseMode2::Ret => Some(self.push().into()),
            UseMode2::Store(dst) => Some(dst),
            UseMode2::NotUse => None,
        };
        self.emit_binary_op(method, lhs, rhs, ret, loc);
        if use_mode == UseMode2::Ret {
            self.emit_ret(None)?;
        }
        Ok(())
    }

    ///
    /// Generate TEQ.
    ///
    /// `temp` is not moved.
    ///
    pub(super) fn gen_teq_condbr(
        &mut self,
        lhs: Node,
        rhs: BcReg,
        cont_pos: Label,
        jmp_if_true: bool,
        // A `when` value of a `case` whose `when` values are all literals
        // (`BytecodeInst::CaseTEq`).
        case_dispatch: bool,
    ) -> Result<()> {
        let loc = lhs.loc;
        let old = self.temp;
        // A `when` String literal is emitted frozen and interned, like a
        // Hash-literal key (`push_hash_key`): `"lit" === subject` never
        // exposes the receiver's identity, CRuby fstrings its
        // when-literals the same way, and the frozen literal reaches the
        // JIT as `LinkMode::C` — which is what lets `string_eq_gen` fold
        // the dispatch's compare.
        let lhs: BcReg = if matches!(
            &lhs.kind,
            NodeKind::String(_) | NodeKind::Bytes(_) | NodeKind::EncodedString(..)
        ) {
            let enc = self.source_encoding();
            let v = self.static_hash_key(&lhs, enc);
            let dst: BcReg = self.push().into();
            self.emit(BytecodeInst::FrozenLiteral(dst, v), loc);
            dst
        } else {
            self.push_expr(lhs)?.into()
        };
        if case_dispatch {
            self.emit(BytecodeInst::CaseTEq { lhs, rhs }, loc);
        } else {
            self.emit(
                BytecodeInst::Cmp(CmpKind::TEq, Some(lhs), (lhs, rhs), true),
                loc,
            );
        }
        self.temp = old;
        self.emit_condbr(lhs, cont_pos, jmp_if_true, true);
        Ok(())
    }

    ///
    /// Generate a rescue-clause match + conditional branch (same shape
    /// as `gen_teq_condbr`, but through the RescueTEq opcode, which
    /// validates that the clause is a Class/Module and dispatches
    /// `===` with funcall semantics).
    ///
    pub(super) fn gen_rescue_teq_condbr(
        &mut self,
        lhs: Node,
        rhs: BcReg,
        cont_pos: Label,
        jmp_if_true: bool,
    ) -> Result<()> {
        let loc = lhs.loc;
        let old = self.temp;
        let lhs = self.push_expr(lhs)?.into();
        self.emit(BytecodeInst::RescueTEq { lhs, rhs }, loc);
        self.temp = old;
        self.emit_condbr(lhs, cont_pos, jmp_if_true, true);
        Ok(())
    }

    pub(super) fn gen_opt_condbr(
        &mut self,
        jmp_if_true: bool,
        cond: Node,
        else_pos: Label,
    ) -> Result<()> {
        if let NodeKind::BinOp(BinOp::Cmp(kind), deref!(lhs), deref!(rhs)) = cond.kind {
            let loc = cond.loc;
            let cond = self.sp().into();
            self.gen_cmp(UseMode2::Push, kind, lhs, rhs, true, loc)?;
            self.pop();
            self.emit_condbr(cond, else_pos, jmp_if_true, true);
        } else if let NodeKind::BinOp(BinOp::LAnd, deref!(lhs), deref!(rhs)) = cond.kind {
            if jmp_if_true {
                self.gen_opt_lor_condbr(jmp_if_true, lhs, rhs, else_pos)?;
            } else {
                self.gen_opt_land_condbr(jmp_if_true, lhs, rhs, else_pos)?;
            }
        } else if let NodeKind::BinOp(BinOp::LOr, deref!(lhs), deref!(rhs)) = cond.kind {
            if jmp_if_true {
                self.gen_opt_land_condbr(jmp_if_true, lhs, rhs, else_pos)?;
            } else {
                self.gen_opt_lor_condbr(jmp_if_true, lhs, rhs, else_pos)?;
            }
        } else if let Some(outer) = self.block_param_ref(&cond) {
            // `if blk` on a `&blk` parameter: its truth needs no Proc
            // (`BlockParamTruth`), where reading it as a value would make
            // one and capture the caller's frame for it.
            let loc = cond.loc;
            let old = self.temp;
            let dst = self.push().into();
            let slot = self.block_param_slot_of(outer);
            self.emit(BytecodeInst::BlockParamTruth(dst, outer, slot), loc);
            self.temp = old;
            self.emit_condbr(dst, else_pos, jmp_if_true, false);
        } else if matches!(
            cond.kind,
            NodeKind::MethodCall { safe_nav: false, .. } | NodeKind::FuncCall { safe_nav: false, .. }
        ) {
            // A method-call condition (`if a.even?`): mark the branch
            // optimizable, like a compare's. The JIT offers the branch to
            // the call's inline generators (a predicate generator jumps
            // directly, materializing no boolean); the VM — and any call
            // the JIT compiles without a taker — still writes the temp
            // and tests it, so the flag is purely an optimization
            // license. The temp is fresh, so the branch is its sole use.
            let old = self.temp;
            let cond = self.gen_expr_reg(cond)?;
            self.temp = old;
            self.emit_condbr(cond, else_pos, jmp_if_true, true);
        } else {
            let old = self.temp;
            let cond = self.gen_expr_reg(cond)?;
            self.temp = old;
            self.emit_condbr(cond, else_pos, jmp_if_true, false);
        }
        Ok(())
    }
}

macro_rules! gen_ri_ops {
  (($op:ident, $inst:ident)) => {
      paste! {
          fn [<gen_ $op>](
              &mut self,
              use_mode: UseMode2,
              lhs: Node,
              rhs: Node,
              loc: Loc,
          ) -> Result<()> {
              let mode = self.gen_mode(lhs, rhs)?;
              let dst = match use_mode {
                  UseMode2::Push | UseMode2::Ret => Some(self.push().into()),
                  UseMode2::Store(dst) => Some(dst),
                  UseMode2::NotUse => None,
              };
              self.emit(BytecodeInst::BinOp(BinOpK::$inst, dst, mode), loc);
              if use_mode == UseMode2::Ret {
                  self.emit_ret(None)?;
              }
              Ok(())
          }
      }
  };
  (($op1:ident, $inst1:ident), $(($op2:ident, $inst2:ident)),+) => {
      gen_ri_ops!(($op1, $inst1));
      gen_ri_ops!($(($op2, $inst2)),+);
  };
}

impl<'a> BytecodeGen<'a> {
    ///
    /// Generate operand mode.
    ///
    /// ### argument
    /// - `lhs`: left hand side expression.
    /// - `rhs`: right hand side expression.
    ///
    /// ### returns
    /// - `BinopMode`: operand mode.
    ///
    /// ### note
    /// `temp` is not moved.
    ///
    fn gen_mode(&mut self, lhs: Node, rhs: Node) -> Result<(BcReg, BcReg)> {
        let old = self.temp;
        let lhs = self.gen_expr_reg(lhs)?;
        let rhs = self.gen_expr_reg(rhs)?;
        self.temp = old;
        Ok((lhs, rhs))
    }

    gen_ri_ops!(
        (add, Add),
        (sub, Sub),
        (mul, Mul),
        (div, Div),
        (bitor, BitOr),
        (bitand, BitAnd),
        (bitxor, BitXor),
        (exp, Exp),
        (rem, Rem),
        (shl, Shl),
        (shr, Shr)
    );

    ///
    /// Generate BcIr::Cmp.
    ///
    /// - Evaluate *lhs* and *rhs*.
    /// - If *dst* is Some, store the result to *dst*. (`temp` is not moved)
    /// - If *dst* is None, push the result. (`temp` is moved to +1)
    ///
    /// ### Parameters
    /// - `dst`: destination register. if None, push the result.
    /// - `kind`: kind of comparison.
    /// - `lhs`: left hand side expression.
    /// - `rhs`: right hand side expression.
    /// - `optimizable`: if true, the result is used for the next conditional branch instruction.
    /// - `loc`: location of the expression.
    ///
    fn gen_cmp(
        &mut self,
        use_mode: UseMode2,
        kind: CmpKind,
        lhs: Node,
        rhs: Node,
        optimizable: bool,
        loc: Loc,
    ) -> Result<()> {
        let old = self.temp;
        let lhs = self.gen_expr_reg(lhs)?;
        let rhs = self.gen_expr_reg(rhs)?;
        self.temp = old;
        let dst = match use_mode {
            UseMode2::Store(dst) => Some(dst),
            UseMode2::Push | UseMode2::Ret | UseMode2::NotUse => Some(self.push().into()),
        };
        self.emit(BytecodeInst::Cmp(kind, dst, (lhs, rhs), optimizable), loc);
        match use_mode {
            UseMode2::NotUse => {
                self.pop();
            }
            UseMode2::Ret => {
                self.emit_ret(None)?;
            }
            _ => {}
        }
        Ok(())
    }

    fn gen_land(&mut self, use_mode: UseMode2, lhs: Node, rhs: Node) -> Result<()> {
        let exit_pos = self.new_label();
        // Support "a &&= 100"
        if let NodeKind::MulAssign(lhs, _) = &rhs.kind {
            self.is_assign_local(&lhs[0]);
        }
        match use_mode {
            UseMode2::Store(dst) => {
                // Evaluate into a temporary rather than straight into
                // `dst`: in `x = a && b` the rhs may read `x`, and the
                // truthy value of `a` must not be visible there
                // (`name = MAPPING[name] && MAPPING[name][variant]`).
                let tmp = self.push().into();
                self.gen_store_expr(tmp, lhs)?;
                self.emit_condbr(tmp, exit_pos, false, false);
                self.gen_store_expr(tmp, rhs)?;
                self.apply_label(exit_pos);
                self.pop();
                self.emit_mov(dst, tmp);
            }
            _ => {
                let dst = self.push().into();
                self.gen_store_expr(dst, lhs)?;
                self.emit_condbr(dst, exit_pos, false, false);
                self.gen_store_expr(dst, rhs)?;
                self.apply_label(exit_pos);
                match use_mode {
                    UseMode2::NotUse => {
                        self.pop();
                    }
                    UseMode2::Ret => {
                        self.emit_ret(None)?;
                    }
                    _ => {}
                }
            }
        }
        Ok(())
    }

    fn gen_lor(&mut self, use_mode: UseMode2, lhs: Node, rhs: Node) -> Result<()> {
        let exit_pos = self.new_label();
        // Support "a ||= 100"
        if let NodeKind::MulAssign(lhs, _) = &rhs.kind {
            self.is_assign_local(&lhs[0]);
        }
        match use_mode {
            UseMode2::Store(dst) => {
                let tmp = self.push_check_expr(lhs)?.into();
                self.emit_condbr(tmp, exit_pos, true, false);
                self.gen_store_expr(tmp, rhs)?;
                self.apply_label(exit_pos);
                self.pop();
                self.emit_mov(dst, tmp);
            }
            _ => {
                let dst = self.push_check_expr(lhs)?.into();
                self.emit_condbr(dst, exit_pos, true, false);
                self.gen_store_expr(dst, rhs)?;
                self.apply_label(exit_pos);
                match use_mode {
                    UseMode2::NotUse => {
                        self.pop();
                    }
                    UseMode2::Ret => {
                        self.emit_ret(None)?;
                    }
                    _ => {}
                };
            }
        };

        Ok(())
    }

    fn gen_opt_land_condbr(
        &mut self,
        jmp_if_true: bool,
        lhs: Node,
        rhs: Node,
        else_pos: Label,
    ) -> Result<()> {
        self.gen_opt_condbr(jmp_if_true, lhs, else_pos)?;
        self.gen_opt_condbr(jmp_if_true, rhs, else_pos)
    }

    fn gen_opt_lor_condbr(
        &mut self,
        jmp_if_true: bool,
        lhs: Node,
        rhs: Node,
        else_pos: Label,
    ) -> Result<()> {
        let cont_pos = self.new_label();
        self.gen_opt_condbr(!jmp_if_true, lhs, cont_pos)?;
        self.gen_opt_condbr(jmp_if_true, rhs, else_pos)?;
        self.apply_label(cont_pos);
        Ok(())
    }
}
