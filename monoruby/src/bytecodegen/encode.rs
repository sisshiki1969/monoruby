use crate::basic_block::BasicBlockInfo;

use super::*;

struct IncomingBranches {
    branches: Vec<Vec<BcIndex>>,
}

impl std::ops::Index<BcIndex> for IncomingBranches {
    type Output = Vec<BcIndex>;
    fn index(&self, index: BcIndex) -> &Self::Output {
        &self.branches[index.to_usize()]
    }
}

impl std::ops::IndexMut<BcIndex> for IncomingBranches {
    fn index_mut(&mut self, index: BcIndex) -> &mut Self::Output {
        &mut self.branches[index.to_usize()]
    }
}

impl IncomingBranches {
    fn new(len: usize) -> Self {
        let branches = vec![vec![]; len + 1];
        Self { branches }
    }

    fn push(&mut self, src: BcIndex, dst: BcIndex) {
        if !self[dst].contains(&src) {
            self[dst].push(src);
        }
    }

    fn pop(&mut self) -> Option<Vec<BcIndex>> {
        self.branches.pop()
    }
}

impl<'a> BytecodeGen<'a> {
    pub(super) fn into_bytecode(mut self) -> Result<()> {
        self.insert_coverage();
        let func_id = self.func_id;
        for (dst, (dst_sp, src)) in std::mem::take(&mut self.merge_info) {
            let dst_idx = self[dst];
            let dst_sp = dst_sp.unwrap();
            for MergeSourceInfo {
                idx: src_idx,
                sp: src_sp,
            } in src
            {
                if dst_sp != src_sp {
                    let name = self.iseq().name();
                    eprintln!(
                        "warning: sp mismatch: {name} {:?}:{:?} <- {:?}:{:?}",
                        dst_idx, dst_sp, src_idx, src_sp
                    );
                    panic!();
                }
            }
        }
        let non_temp_num = self.labels.non_temp_num;
        let temp_num = self.temp_num;

        let covers = self
            .ir
            .iter()
            .filter(|(inst, _)| matches!(inst, BytecodeInst::Cover(_)))
            .count() as u32;
        self.ir_to_bc()?;

        for ExceptionEntry {
            range,
            region_id,
            rescue,
            ensure,
            err_reg,
            rescue_range,
            handled_range,
            errinfo_save,
        } in std::mem::take(&mut self.exception_table)
        {
            if rescue.is_none() && ensure.is_none() {
                continue;
            }
            let start = self[range.start];
            let end = self[range.end];
            let rescue = rescue.map(|l| self[l]);
            let ensure = ensure.map(|l| self[l]);
            let err_reg = err_reg.map(|reg| self.slot_id(&reg));
            let rescue_range = rescue_range.map(|r| self[r.start]..self[r.end]);
            let handled_range = handled_range.map(|r| self[r.start]..self[r.end]);
            let errinfo_save = errinfo_save.map(|reg| self.slot_id(&reg));
            self.iseq_mut().exception_push(
                start..end,
                region_id,
                rescue,
                ensure,
                err_reg,
                rescue_range,
                handled_range,
                errinfo_save,
            );
        }

        let sp: Vec<_> = std::mem::take(&mut self.sp)
            .into_iter()
            .map(|r| self.slot_id(&BcReg::from(r)))
            .collect();

        let spans: Vec<_> = std::mem::take(&mut self.replay_spans)
            .into_iter()
            .map(|s| (s.range, s.off))
            .collect();
        let rescue_sites: Vec<_> = std::mem::take(&mut self.rescue_sites)
            .into_iter()
            .map(|(idx, loc)| (idx as u32, loc))
            .collect();
        let detached: Vec<_> = std::mem::take(&mut self.detached)
            .into_iter()
            .map(|(start, end)| (start as u32, end as u32))
            .collect();
        let info = self.iseq_mut();
        info.covers = covers;
        info.set_rescue_sites(rescue_sites, detached);
        info.set_replay_spans(spans);
        info.temp_num = temp_num;
        info.non_temp_num = non_temp_num;
        info.sp = sp.into_boxed_slice();
        info.shrink_tables();
        self.store.set_func_data(func_id);
        // Precompute the lazy `(...)`-forwarding gate (consulted on every
        // generic-path call, so it must be a plain field load at runtime).
        let lazy = self
            .store
            .forwarding_trampoline_rest(func_id)
            .filter(|_| self.iseq().forwarding_no_escape);
        self.iseq_mut().lazy_forwarding_rest = lazy;
        Ok(())
    }

    fn ir_to_bc(&mut self) -> Result<()> {
        let mut ops = vec![];
        let ir = std::mem::take(&mut self.ir);
        let mut sourcemap = Vec::with_capacity(ir.len());
        let mut incoming = IncomingBranches::new(ir.len());
        for (idx, (inst, loc)) in ir.iter().enumerate() {
            let idx = BcIndex::from(idx);
            let op = self.inst_to_bc(&mut incoming, inst.clone(), idx, *loc)?;
            ops.push(op);
            sourcemap.push(*loc);
        }
        self.iseq_mut().sourcemap = sourcemap.into_boxed_slice();
        for (idx, (inst, _)) in ir.iter().enumerate() {
            let idx = BcIndex::from(idx);
            if !incoming[idx + 1].is_empty() && !inst.is_terminal() {
                incoming.push(idx, idx + 1);
            }
        }
        incoming.pop();

        self.iseq_mut().forwarding_no_escape = Self::forwarding_no_escape(&ir);
        self.iseq_mut().rest_no_capture = Self::rest_no_capture(&ir);
        self.iseq_mut().bb_info = BasicBlockInfo::new(incoming.branches, &BytecodeIr::new(ir));
        self.iseq_mut().set_bytecode(ops);

        Ok(())
    }

    ///
    /// This iseq stores into the local *slot* of the frame *outer* levels
    /// out: tell that frame's iseq (`ISeqInfo::block_assigned`).
    ///
    fn note_block_assigned(&mut self, outer: usize, slot: SlotId) {
        let mut home = self.iseq_id;
        for _ in 0..outer {
            match self.store[home].outer {
                Some(iseq) => home = iseq,
                None => return,
            }
        }
        self.store[home].note_block_assigned(slot);
    }

    ///
    /// Whether nothing in this instruction stream can observe the
    /// frame's own parameter slots beyond ordinary forwarding
    /// consumes. Disqualifiers:
    ///
    /// - `super` in any form — zsuper reads *every* param slot of the
    ///   method frame (including from `eval`'d code nested below), so a
    ///   lazily-deferred rest slot would leak its marker.
    /// - `yield` — dispatches through block paths the lazy-forwarding
    ///   resolver does not cover.
    /// - a block literal (`block_fid` on a call site) — the block body
    ///   (or a block nested inside it) can contain a zsuper that reads
    ///   this frame's param slots through the outer chain.
    /// - a lambda literal (`-> { }`) — the same nested scope as a block
    ///   literal, only created without a call: its body forwards `(...)`
    ///   by reading this frame's rest slot through the outer chain, and
    ///   the resolver keys the marker on the *calling* frame, which is
    ///   then the lambda's, not this one's — so the raw marker would be
    ///   passed on as an Integer.
    ///
    /// `defined?(super)` / `defined?(yield)` only probe callability
    /// (no argument collection), but are included for conservatism.
    ///
    /// One of the gates for the lazy `(...)`-forwarding convention;
    /// see `Store::lazy_forwarding_rest`.
    ///
    fn forwarding_no_escape(ir: &[(BytecodeInst, Loc)]) -> bool {
        ir.iter().all(|(inst, _)| match inst {
            BytecodeInst::Super(_)
            | BytecodeInst::Yield(_)
            | BytecodeInst::DefinedSuper { .. }
            | BytecodeInst::DefinedYield { .. }
            | BytecodeInst::Lambda { .. } => false,
            BytecodeInst::MethodCall(callsite) => callsite.block_fid.is_none(),
            _ => true,
        })
    }

    ///
    /// [`Self::forwarding_no_escape`] without its ban on `yield`: nothing
    /// in this instruction stream reads the frame's parameter slots
    /// through the outer chain (a block or lambda literal) or as a whole
    /// (`super`). See `ISeqInfo::rest_no_capture`.
    ///
    fn rest_no_capture(ir: &[(BytecodeInst, Loc)]) -> bool {
        ir.iter().all(|(inst, _)| match inst {
            BytecodeInst::Super(_)
            | BytecodeInst::DefinedSuper { .. }
            | BytecodeInst::Lambda { .. } => false,
            BytecodeInst::MethodCall(callsite) => callsite.block_fid.is_none(),
            _ => true,
        })
    }

    fn inst_to_bc(
        &mut self,
        incoming: &mut IncomingBranches,
        inst: BytecodeInst,
        bc_pos: BcIndex,
        inst_loc: Loc,
    ) -> Result<Bytecode> {
        let bc = match inst {
            BytecodeInst::Br(dst) => {
                // 3
                let dst = self[dst];
                incoming.push(bc_pos, dst);
                let op1 = dst - bc_pos - 1;
                // terminal inst.
                Bytecode::from(enc_l(Opcode::Br.u16(), op1 as u32))
            }
            BytecodeInst::CondBr(reg, dst, optimizable, kind) => {
                // 4, 5, 12, 13
                let dst = self[dst];
                incoming.push(bc_pos, dst);
                incoming.push(bc_pos, bc_pos + 1);
                let op1 = self.slot_id(&reg);
                let op2 = dst - bc_pos - 1;
                let base = if optimizable {
                    Opcode::OptCondBr
                } else {
                    Opcode::CondBr
                };
                let op = enc_wl(base.u16() + kind as u16, op1.0, op2 as u32);
                Bytecode::from(op)
            }
            BytecodeInst::NilBr(reg, dst) => {
                // 37
                let dst = self[dst];
                incoming.push(bc_pos, dst);
                incoming.push(bc_pos, bc_pos + 1);
                let op1 = self.slot_id(&reg);
                let op2 = dst - bc_pos - 1;
                let op = enc_wl(Opcode::NilBr.u16(), op1.0, op2 as u32);
                Bytecode::from(op)
            }
            BytecodeInst::CheckLocal(local, dst) => {
                // 20
                let op1 = self.slot_id(&local);
                let dst = self[dst];
                incoming.push(bc_pos, dst);
                incoming.push(bc_pos, bc_pos + 1);
                let op2 = dst - bc_pos - 1;
                Bytecode::from(enc_wl(Opcode::CheckLocal.u16(), op1.0, op2 as u32))
            }
            BytecodeInst::CheckKwRest(local) => {
                // 19
                let op1 = self.slot_id(&local);
                Bytecode::from(enc_wl(Opcode::CheckKwRest.u16(), op1.0, 0))
            }
            BytecodeInst::OptCase {
                reg,
                min,
                max,
                table,
                labels,
            } => {
                // 36
                // `labels` is [fallback, else, then...]: a table entry no
                // `when` names is the `else` body.
                let else_ = labels[1];
                let else_ofs = u32::try_from(self[else_] - bc_pos - 1).unwrap();
                let mut branch_table = vec![else_ofs; (max - min + 1) as usize];
                for (i, label) in table {
                    branch_table[i as usize] = u32::try_from(self[label] - bc_pos - 1).unwrap();
                }
                for label in &labels {
                    incoming.push(bc_pos, self[*label]);
                }
                let offsets = labels
                    .iter()
                    .map(|label| u32::try_from(self[*label] - bc_pos - 1).unwrap())
                    .collect::<Vec<_>>();
                let id = self.store.new_optcase(min, max, branch_table, offsets);
                let op1 = self.slot_id(&reg);
                // terminal inst.
                Bytecode::from(enc_wl(Opcode::OptCase.u16(), op1.0, id.get()))
            }
            BytecodeInst::Ret(reg) => {
                // 80
                let op1 = self.slot_id(&reg);
                // terminal inst.
                Bytecode::from(enc_w(Opcode::Ret.u16(), op1.0))
            }
            BytecodeInst::MethodRet(reg) => {
                // 81
                let op1 = self.slot_id(&reg);
                // terminal inst.
                Bytecode::from(enc_w(Opcode::MethodRet.u16(), op1.0))
            }
            BytecodeInst::BlockBreak(reg) => {
                // 82
                let op1 = self.slot_id(&reg);
                // terminal inst.
                Bytecode::from(enc_w(Opcode::BlockBreak.u16(), op1.0))
            }
            BytecodeInst::CheckExit(kind, reg) => {
                // 89
                let op1 = self.slot_id(&reg);
                Bytecode::from(enc_ww(Opcode::CheckExit.u16(), op1.0, kind as u16))
            }
            BytecodeInst::Raise(reg) => {
                // 83
                let op1 = self.slot_id(&reg);
                // terminal inst.
                Bytecode::from(enc_w(Opcode::Raise.u16(), op1.0))
            }
            BytecodeInst::Retry(dst) => {
                // 84
                let dst = self[dst];
                let op1 = dst - bc_pos - 1;
                // terminal inst.
                Bytecode::from(enc_l(Opcode::Retry.u16(), op1 as u32))
            }
            BytecodeInst::Redo(dst) => {
                // 87
                let dst = self[dst];
                let op1 = dst - bc_pos - 1;
                // terminal inst.
                Bytecode::from(enc_l(Opcode::Redo.u16(), op1 as u32))
            }
            BytecodeInst::LoopStart => {
                // 14
                Bytecode::from(enc_l(Opcode::LoopStart.u16(), 0))
            }
            BytecodeInst::Cover(addr) => {
                Bytecode::from_u64(enc_wl(Opcode::Cover.u16(), 0, 0), addr as u64)
            }
            BytecodeInst::LoopEnd => {
                // 15
                incoming.push(bc_pos, bc_pos + 1);
                Bytecode::from(enc_l(Opcode::LoopEnd.u16(), 0))
            }
            BytecodeInst::SingletonMethodDef { obj, name, func_id } => {
                // 1
                let op1 = self.slot_id(&obj);
                Bytecode::from_with_func_name_id(
                    enc_wl(Opcode::SingletonMethodDef.u16(), op1.0, 0),
                    Some(name),
                    func_id,
                )
            }
            BytecodeInst::MethodDef { name, func_id } => {
                // 2
                Bytecode::from_with_func_name_id(
                    enc_l(Opcode::MethodDef.u16(), 0),
                    Some(name),
                    func_id,
                )
            }
            BytecodeInst::Lambda { dst, func_id } => {
                // 38
                let op1 = self.slot_id(&dst);
                Bytecode::from(enc_wl(Opcode::Lambda.u16(), op1.0, func_id.get()))
            }
            BytecodeInst::FrozenLiteral(dst, val) => {
                // 6
                let op1 = self.slot_id(&dst);
                Bytecode::from_with_value(enc_wl(Opcode::FrozenLiteral.u16(), op1.0, 0), val)
            }
            BytecodeInst::Literal(reg, val) => {
                // 7
                let op1 = self.slot_id(&reg);
                Bytecode::from_with_value(enc_wl(Opcode::Literal.u16(), op1.0, 0), val)
            }
            BytecodeInst::StringFreeze(reg, val) => {
                // 8
                let op1 = self.slot_id(&reg);
                Bytecode::from_with_value(enc_wl(Opcode::StringFreeze.u16(), op1.0, 0), val)
            }
            BytecodeInst::LoadConst {
                dst,
                base,
                toplevel,
                prefix,
                name,
            } => {
                // 10
                let op1 = self.slot_id(&dst);
                let base = base.map(|base| self.slot_id(&base));
                let op2 = self.store.new_constsite(base, name, prefix, toplevel);
                Bytecode::from(enc_wl(Opcode::LoadConst.u16(), op1.0, op2.0))
            }
            BytecodeInst::StoreConst {
                src,
                toplevel,
                base: parent,
                prefix,
                name,
            } => {
                // 11
                let op1 = self.slot_id(&src);
                let base = parent.map(|base| self.slot_id(&base));
                let source = self.iseq().sourceinfo.clone();
                let line = source.get_line(&inst_loc);
                let op2 = self.store.new_constsite_with_loc(
                    base,
                    name,
                    prefix,
                    toplevel,
                    Some(ConstLoc { source, line }),
                );
                Bytecode::from(enc_wl(Opcode::StoreConst.u16(), op1.0, op2.0))
            }
            BytecodeInst::LoadIvar(reg, name) => {
                // 16
                let op1 = self.slot_id(&reg);
                Bytecode::from(enc_wl(Opcode::LoadIvar.u16(), op1.0, name.get()))
            }
            BytecodeInst::StoreIvar(reg, name) => {
                // 17
                let op1 = self.slot_id(&reg);
                Bytecode::from(enc_wl(Opcode::StoreIvar.u16(), op1.0, name.get()))
            }
            BytecodeInst::CheckConst {
                dst,
                base,
                toplevel,
                prefix,
                name,
            } => {
                // 18
                let op1 = self.slot_id(&dst);
                let base = base.map(|base| self.slot_id(&base));
                let op2 = self.store.new_constsite(base, name, prefix, toplevel);
                Bytecode::from(enc_wl(Opcode::CheckConst.u16(), op1.0, op2.0))
            }
            BytecodeInst::ClassDef {
                ret,
                base,
                superclass,
                name,
                func_id,
            } => {
                // 70
                let op1 = match ret {
                    None => SlotId::new(0),
                    Some(r) => self.slot_id(&r),
                };
                let op2 = match base {
                    None => SlotId::new(0),
                    Some(r) => self.slot_id(&r),
                };
                let op3 = match superclass {
                    None => SlotId::new(0),
                    Some(r) => self.slot_id(&r),
                };
                Bytecode::from_with_func_name_id(
                    enc_www(Opcode::ClassDef.u16(), op1.0, op2.0, op3.0),
                    Some(name),
                    func_id,
                )
            }
            BytecodeInst::ModuleDef {
                ret,
                base,
                name,
                func_id,
            } => {
                // 71
                let op1 = match ret {
                    None => SlotId::new(0),
                    Some(ret) => self.slot_id(&ret),
                };
                let op2 = match base {
                    None => SlotId::new(0),
                    Some(r) => self.slot_id(&r),
                };
                Bytecode::from_with_func_name_id(
                    enc_www(Opcode::ModuleDef.u16(), op1.0, op2.0, 0),
                    Some(name),
                    func_id,
                )
            }
            BytecodeInst::BlockArgProxy(dst, outer, slot) => {
                // 21
                let op1 = self.slot_id(&dst);
                Bytecode::from(enc_www(
                    Opcode::BlockArgProxy.u16(),
                    op1.0,
                    outer as u16,
                    slot.0,
                ))
            }
            BytecodeInst::SingletonClassDef { ret, base, func_id } => {
                // 22
                let op1 = match ret {
                    None => SlotId::new(0),
                    Some(ret) => self.slot_id(&ret),
                };
                let op2 = self.slot_id(&base);
                Bytecode::from_with_func_name_id(
                    enc_wl(Opcode::SingletonClassDef.u16(), op1.0, op2.0 as u32),
                    None,
                    func_id,
                )
            }
            BytecodeInst::BlockArg(dst, outer, slot) => {
                // 23
                let op1 = self.slot_id(&dst);
                Bytecode::from(enc_www(Opcode::BlockArg.u16(), op1.0, outer as u16, slot.0))
            }
            BytecodeInst::BlockParamTruth(dst, outer, slot) => {
                // 45
                let op1 = self.slot_id(&dst);
                Bytecode::from(enc_www(
                    Opcode::BlockParamTruth.u16(),
                    op1.0,
                    outer as u16,
                    slot.0,
                ))
            }
            BytecodeInst::BlockParamYields(dst, outer, slot) => {
                // 46
                let op1 = self.slot_id(&dst);
                Bytecode::from(enc_www(
                    Opcode::BlockParamYields.u16(),
                    op1.0,
                    outer as u16,
                    slot.0,
                ))
            }
            BytecodeInst::BlockParamRecv(dst, outer, slot) => {
                // 47
                let op1 = self.slot_id(&dst);
                Bytecode::from(enc_www(
                    Opcode::BlockParamRecv.u16(),
                    op1.0,
                    outer as u16,
                    slot.0,
                ))
            }
            BytecodeInst::BlockParamRecheck(dst, outer, slot) => {
                // 48
                let op1 = self.slot_id(&dst);
                Bytecode::from(enc_www(
                    Opcode::BlockParamRecheck.u16(),
                    op1.0,
                    outer as u16,
                    slot.0,
                ))
            }
            BytecodeInst::CheckCvar { dst, name } => {
                // 24
                let op1 = self.slot_id(&dst);
                Bytecode::from(enc_wl(Opcode::CheckCvar.u16(), op1.0, name.get()))
            }
            BytecodeInst::LoadGvar { dst, name } => {
                // 25
                let op1 = self.slot_id(&dst);
                Bytecode::from(enc_wl(Opcode::LoadGvar.u16(), op1.0, name.get()))
            }
            BytecodeInst::StoreGvar { val, name } => {
                // 26
                let op1 = self.slot_id(&val);
                Bytecode::from(enc_wl(Opcode::StoreGvar.u16(), op1.0, name.get()))
            }
            BytecodeInst::LoadCvar { dst, name } => {
                // 27
                let op1 = self.slot_id(&dst);
                Bytecode::from(enc_wl(Opcode::LoadCvar.u16(), op1.0, name.get()))
            }
            BytecodeInst::StoreCvar { val, name } => {
                // 29
                let op1 = self.slot_id(&val);
                Bytecode::from(enc_wl(Opcode::StoreCvar.u16(), op1.0, name.get()))
            }
            BytecodeInst::MethodCall(deref!(callsite)) => {
                // 30, 31
                let opcode = if callsite.is_simple() {
                    Opcode::SendSimple
                } else {
                    Opcode::Send
                };
                self.encode_call(opcode, callsite, bc_pos)?
            }
            BytecodeInst::Super(deref!(callsite)) => {
                // 32, 33
                let opcode = if callsite.is_simple() {
                    Opcode::SuperSimple
                } else {
                    Opcode::Super
                };
                self.encode_call(opcode, callsite, bc_pos)?
            }
            BytecodeInst::Yield(deref!(callsite)) => {
                // 34, 35
                let opcode = if callsite.is_simple() {
                    Opcode::YieldSimple
                } else {
                    Opcode::Yield
                };
                self.encode_call(opcode, callsite, bc_pos)?
            }
            BytecodeInst::InlineCache => self.encode_cache()?,
            BytecodeInst::UnOp {
                kind,
                dst: ret,
                recv: src,
            } => {
                let op1 = self.slot_id(&ret);
                let op2 = self.slot_id(&src);
                let callid =
                    self.new_callsite(CallSite::unary(Some(kind.into()), src, Some(ret)), bc_pos)?;
                self.store
                    .new_callsite_map_entry(self.iseq_id, bc_pos, callid);
                Bytecode::from_with_class_and_version(
                    enc_ww(Opcode::Pos.u16() + kind as u16, op1.0, op2.0),
                    None,
                    -1i32 as u32,
                )
            }
            BytecodeInst::BinOp(kind, ret, (lhs, rhs)) => {
                let op1 = ret.map_or(SlotId::self_(), |ret| self.slot_id(&ret));
                let op2 = self.slot_id(&lhs);
                let op3 = self.slot_id(&rhs);
                let name = kind.into();
                let callid =
                    self.new_callsite(CallSite::binary(Some(name), lhs, rhs, ret), bc_pos)?;
                self.store
                    .new_callsite_map_entry(self.iseq_id, bc_pos, callid);
                Bytecode::from_with_class2(enc_www(
                    Opcode::Add.u16() + kind as u16,
                    op1.0,
                    op2.0,
                    op3.0,
                ))
            }
            BytecodeInst::RescueTEq { lhs, rhs } => {
                let op1 = self.slot_id(&lhs);
                let op2 = self.slot_id(&rhs);
                Bytecode::from_with_class2(enc_www(Opcode::RescueTEq.u16(), op1.0, op1.0, op2.0))
            }
            BytecodeInst::CaseTEq { lhs, rhs } => {
                let op1 = self.slot_id(&lhs);
                let op2 = self.slot_id(&rhs);
                let callid = self.new_callsite(
                    CallSite::binary(Some(IdentId::_TEQ), lhs, rhs, Some(lhs)),
                    bc_pos,
                )?;
                self.store
                    .new_callsite_map_entry(self.iseq_id, bc_pos, callid);
                Bytecode::from_with_class2(enc_www(Opcode::TEqDispatch.u16(), op1.0, op1.0, op2.0))
            }
            BytecodeInst::Cmp(kind, ret, (lhs, rhs), optimizable) => {
                let op1 = ret.map_or(SlotId::self_(), |ret| self.slot_id(&ret));
                let op2 = self.slot_id(&lhs);
                let op3 = self.slot_id(&rhs);
                let op = if optimizable {
                    enc_www(Opcode::OptEq.u16() + kind as u16, op1.0, op2.0, op3.0)
                } else {
                    enc_www(Opcode::Eq.u16() + kind as u16, op1.0, op2.0, op3.0)
                };
                let name = kind.into();
                let callid =
                    self.new_callsite(CallSite::binary(Some(name), lhs, rhs, ret), bc_pos)?;
                self.store
                    .new_callsite_map_entry(self.iseq_id, bc_pos, callid);
                Bytecode::from_with_class2(op)
            }
            BytecodeInst::Index(ret, base, idx) => {
                let op1 = self.slot_id(&ret);
                let op2 = self.slot_id(&base);
                let op3 = self.slot_id(&idx);
                let callid = self.new_callsite(
                    CallSite::binary(Some(IdentId::_INDEX), base, idx, Some(ret)),
                    bc_pos,
                )?;
                self.store
                    .new_callsite_map_entry(self.iseq_id, bc_pos, callid);
                Bytecode::from_with_class2(enc_www(Opcode::Index.u16(), op1.0, op2.0, op3.0))
            }
            BytecodeInst::StoreIndex { base, index, src } => {
                let op1 = self.slot_id(&src);
                let op2 = self.slot_id(&base);
                let op3 = self.slot_id(&index);
                let callid = self.new_callsite(
                    CallSite::ternary(Some(IdentId::_INDEX_ASSIGN), base, index, None),
                    bc_pos,
                )?;
                self.store
                    .new_callsite_map_entry(self.iseq_id, bc_pos, callid);
                Bytecode::from_with_class2(enc_www(Opcode::IndexAssign.u16(), op1.0, op2.0, op3.0))
            }
            BytecodeInst::Array(ret, deref!(callsite)) => {
                // 39
                let op1 = self.slot_id(&ret);
                let callid = self.new_callsite(callsite, bc_pos)?;
                Bytecode::from(enc_wl(Opcode::Array.u16(), op1.0, callid.get()))
            }
            BytecodeInst::ArrayConcat { dst, src } => {
                // 41
                let op1 = self.slot_id(&dst);
                let op2 = self.slot_id(&src);
                Bytecode::from(enc_ww(Opcode::ArrayConcat.u16(), op1.0, op2.0))
            }
            BytecodeInst::HashInsert { hash, args, len } => {
                // 42
                let op1 = self.slot_id(&hash);
                let op2 = self.slot_id(&args);
                Bytecode::from(enc_www(Opcode::HashInsert.u16(), op1.0, op2.0, len))
            }
            BytecodeInst::DefinedYield { dst } => {
                // 64
                let op1 = self.slot_id(&dst);
                Bytecode::from(enc_www(Opcode::DefinedYield.u16(), op1.0, 0, 0))
            }
            BytecodeInst::DefinedConst {
                ret,
                base,
                toplevel,
                prefix,
                name,
            } => {
                // 65
                let op1 = self.slot_id(&ret);
                let base = base.map(|base| self.slot_id(&base));
                let op2 = self.store.new_constsite(base, name, prefix, toplevel);
                Bytecode::from_u32(enc_www(Opcode::DefinedConst.u16(), op1.0, 0, 0), op2.0)
            }
            BytecodeInst::DefinedMethod { ret, recv, name } => {
                // 66
                let op1 = self.slot_id(&ret);
                let op2 = self.slot_id(&recv);
                Bytecode::from_u32(
                    enc_www(Opcode::DefinedMethod.u16(), op1.0, op2.0, 0),
                    name.get(),
                )
            }
            BytecodeInst::DefinedGvar { dst, name } => {
                // 67
                let op1 = self.slot_id(&dst);
                Bytecode::from_u32(enc_www(Opcode::DefinedGvar.u16(), op1.0, 0, 0), name.get())
            }
            BytecodeInst::DefinedIvar { ret, name } => {
                // 68
                let op1 = self.slot_id(&ret);
                Bytecode::from_u32(enc_www(Opcode::DefinedIvar.u16(), op1.0, 0, 0), name.get())
            }
            BytecodeInst::DefinedCvar { dst, name } => {
                // 88
                let op1 = self.slot_id(&dst);
                Bytecode::from_u32(enc_www(Opcode::DefinedCvar.u16(), op1.0, 0, 0), name.get())
            }
            BytecodeInst::DefinedSuper { dst } => {
                // 69
                let op1 = self.slot_id(&dst);
                Bytecode::from_u32(enc_www(Opcode::DefinedSuper.u16(), op1.0, 0, 0), 0)
            }
            BytecodeInst::EnsureEnd => Bytecode::from(enc_w(Opcode::EnsureEnd.u16(), 0)),
            BytecodeInst::ConcatRegexp(ret, arg, len) => {
                let op1 = ret.map_or(SlotId::self_(), |ret| self.slot_id(&ret));
                let op2 = self.slot_id(&BcReg::from(arg));
                Bytecode::from(enc_www(
                    Opcode::ConcatRegexp.u16(),
                    op1.0,
                    op2.0,
                    len as u16,
                ))
            }

            BytecodeInst::ArrayTEq {
                lhs,
                rhs,
                rescue_clause,
            } => {
                let op1 = self.slot_id(&lhs);
                let op2 = self.slot_id(&rhs);
                let opcode = if rescue_clause {
                    Opcode::RescueArrayTEq
                } else {
                    Opcode::ArrayTEq
                };
                Bytecode::from(enc_www(opcode.u16(), 0, op1.0, op2.0))
            }
            BytecodeInst::ArrayAny { reg } => {
                let op1 = self.slot_id(&reg);
                Bytecode::from(enc_www(Opcode::ArrayAny.u16(), 0, op1.0, 0))
            }
            BytecodeInst::LoadDynVar { dst, src, outer } => {
                let op1 = self.slot_id(&dst);
                let op2 = self.slot_id(&src);
                let op3 = outer as u16;
                Bytecode::from(enc_www(Opcode::LoadDynVar.u16(), op1.0, op2.0, op3))
            }
            BytecodeInst::StoreDynVar { dst, outer, src } => {
                let op1 = self.slot_id(&dst);
                self.note_block_assigned(outer, op1);
                let op2 = outer as u16;
                let op3 = self.slot_id(&src);
                Bytecode::from(enc_www(Opcode::StoreDynVar.u16(), op1.0, op2, op3.0))
            }
            BytecodeInst::InitMethod(fn_info) => {
                // Second word: destructured-param slot range —
                // `destruct_start` in the low u16, `destruct_len` above it —
                // and the `&block` parameter's slot in bits 32..48. Read back
                // by `TraceIr` decode and the VM's `vm_init`.
                let op2 = ((fn_info.block_param_slot as u64) << 32)
                    | ((fn_info.destruct_len as u64) << 16)
                    | (fn_info.destruct_start as u64);
                Bytecode::from_u64(enc_www_fn_info(Opcode::InitMethod.u16(), &fn_info), op2)
            }
            BytecodeInst::ExpandArray(src, dst, len, rest_pos) => {
                let op1 = self.slot_id(&src);
                let op2 = self.slot_id(&dst);
                let rest = if let Some(rest) = rest_pos {
                    rest + 1
                } else {
                    0
                };
                Bytecode::from_u16(enc_www(Opcode::ExpandArray.u16(), op1.0, op2.0, len), rest)
            }
            BytecodeInst::UndefMethod { undef } => {
                Bytecode::from(enc_wl(Opcode::UndefMethod.u16(), 0, undef.get()))
            }
            BytecodeInst::AliasMethod { new, old } => {
                let op1 = self.slot_id(&new);
                let op2 = self.slot_id(&old);
                Bytecode::from(enc_ww(Opcode::AliasMethod.u16(), op1.0, op2.0))
            }
            BytecodeInst::AliasGvar { new, old } => {
                // 28 (recycled from former LoadSvar opcode slot)
                Bytecode::from_u32(enc_wl(Opcode::AliasGvar.u16(), 0, new.get()), old.get())
            }
            BytecodeInst::Hash { ret, args, len } => {
                let op1 = self.slot_id(&ret);
                let op2 = self.slot_id(&args);
                Bytecode::from(enc_www(Opcode::Hash.u16(), op1.0, op2.0, len))
            }
            BytecodeInst::ToA { dst, src } => {
                let op1 = self.slot_id(&dst);
                let op2 = self.slot_id(&src);
                Bytecode::from(enc_ww(Opcode::ToA.u16(), op1.0, op2.0))
            }
            BytecodeInst::BlockCode { dst, src } => {
                let op1 = self.slot_id(&dst);
                let op2 = self.slot_id(&src);
                Bytecode::from(enc_ww(Opcode::BlockCode.u16(), op1.0, op2.0))
            }
            BytecodeInst::Mov(dst, src) => {
                let op1 = self.slot_id(&dst);
                let op2 = self.slot_id(&src);
                Bytecode::from(enc_ww(Opcode::Mov.u16(), op1.0, op2.0))
            }
            BytecodeInst::Range {
                ret,
                start,
                end,
                exclude_end,
            } => {
                let op1 = self.slot_id(&ret);
                let op2 = self.slot_id(&start);
                let op3 = self.slot_id(&end);
                Bytecode::from(enc_www(
                    Opcode::RangeIncl.u16() + u16::from(exclude_end),
                    op1.0,
                    op2.0,
                    op3.0,
                ))
            }
            BytecodeInst::ConcatStr(ret, arg, len) => {
                let op1 = ret.map_or(SlotId::self_(), |ret| self.slot_id(&ret));
                let op2 = self.slot_id(&BcReg::from(arg));
                Bytecode::from(enc_www(Opcode::ConcatStr.u16(), op1.0, op2.0, len as u16))
            }
        };
        Ok(bc)
    }

    fn encode_call(
        &mut self,
        opcode: Opcode,
        callsite: CallSite,
        bc_pos: BcIndex,
    ) -> Result<Bytecode> {
        let CallSite {
            dst,
            args,
            pos_num,
            recv,
            send_direct_name,
            class_new_init,
            yield_expanded,
            ..
        } = callsite;
        let ret = match dst {
            None => 0,
            Some(ret) => self.slot_id(&ret).0,
        };
        let arg_slot = self.slot_id(&args);
        let recv_slot = self.slot_id(&recv);
        let dst_slot = dst.map(|r| self.slot_id(&r));
        let callid = self.new_callsite(callsite, bc_pos)?;
        self.store
            .new_callsite_map_entry(self.iseq_id, bc_pos, callid);
        if let Some(name) = send_direct_name {
            self.store.set_send_direct(callid, name);
        } else {
            self.store.open_send_profile(callid);
        }
        self.store.open_block_form(callid);
        // The `initialize` twin of `recv.new(args)`: the receiver is the
        // object this site produces (its result slot), the arguments are
        // the site's own, the result is discarded (`new` returns the
        // object), and `bypass_visibility` reaches the private
        // `initialize` as the Ruby `Class#new` does. Only the JIT's inline
        // `Class#new` looks it up (`CallSiteInfo::class_new_init`); the
        // VM runs the Ruby trampoline. A site that discards its result
        // has no slot for the object to live in and gets none.
        if class_new_init && let Some(obj) = dst_slot {
            let init = self.store.new_callsite(
                Some(IdentId::INITIALIZE),
                bc_pos,
                pos_num,
                SlotId(0),
                indexmap::IndexMap::default(),
                vec![],
                vec![],
                vec![],
                None,
                None,
                if pos_num == 0 { obj } else { arg_slot },
                obj,
                None,
                false,
                true,
                false,
            );
            self.store.set_class_new_init(callid, init);
        }
        // The expanded twin of `yield [e1, .., en]`: `yield e1, .., en`,
        // the elements being the temporaries the Array literal is built
        // from (`args + 1 ..`), with the same result slot. Only the JIT
        // looks it up, for a block that would auto-splat the Array anyway
        // (`CallSiteInfo::yield_expanded`).
        if let Some(len) = yield_expanded {
            let expanded = self.store.new_callsite(
                Some(IdentId::get_id("<block>")),
                bc_pos,
                len,
                SlotId(0),
                indexmap::IndexMap::default(),
                vec![],
                vec![],
                vec![],
                None,
                None,
                arg_slot + 1usize,
                recv_slot,
                dst_slot,
                false,
                false,
                false,
            );
            self.store.set_yield_expanded(callid, expanded);
        }
        // The scalar twin of `yield x`: the same yield, its argument
        // bound as one value (`CallSiteInfo::yield_scalar`). Only the
        // JIT looks it up, for a block that would auto-splat `x` and an
        // `x` it has proved neither an Array nor convertible.
        if matches!(opcode, Opcode::Yield | Opcode::YieldSimple) && {
            let cs = &self.store[callid];
            cs.pos_num == 1
                && !cs.has_splat()
                && !cs.has_hash_splat()
                && !cs.kw_may_exists()
                && cs.block_arg.is_none()
        } {
            let twin = self.store.new_callsite(
                Some(IdentId::get_id("<block>")),
                bc_pos,
                1,
                SlotId(0),
                indexmap::IndexMap::default(),
                vec![],
                vec![],
                vec![],
                None,
                None,
                arg_slot,
                recv_slot,
                dst_slot,
                false,
                false,
                false,
            );
            self.store.set_yield_scalar(callid, twin);
        }
        let op1 = enc_wl(opcode.u16(), ret, callid.get());
        let op2 = enc_www(
            0,
            self.slot_id(&recv).0,
            self.slot_id(&args).0,
            pos_num as _,
        );
        Ok(Bytecode::from_u64(op1, op2))
    }

    fn encode_cache(&self) -> Result<Bytecode> {
        Ok(Bytecode::from_with_class_and_version(
            enc_wl(Opcode::InlineCache.u16(), 0, 0),
            None,
            -1i32 as u32,
        ))
    }

    fn new_callsite(&mut self, callsite: CallSite, bc_pos: BcIndex) -> Result<CallSiteId> {
        let CallSite {
            name,
            pos_num,
            kw,
            splat_pos,
            block_fid,
            block_arg,
            args,
            recv,
            dst,
            forwarding,
            bypass_visibility,
            vcall,
            // Consumed by `encode_call`, which builds the twin call site
            // before handing the original here.
            send_direct_name: _,
            class_new_init: _,
            yield_expanded: _,
            newarray_recv,
        } = callsite;

        let args = self.slot_id(&args);
        let recv = self.slot_id(&recv);
        let block_arg = block_arg.map(|r| self.slot_id(&r));
        let dst = dst.map(|r| self.slot_id(&r));
        let (kw_pos, kw_args, hash_splat_pos, kw_order) = if let Some(KeywordArgs {
            kw_start,
            kw_args,
            hash_splat_pos,
            kw_order,
        }) = kw
        {
            let kw_pos = self.slot_id(&kw_start);
            let hash_splat_pos = hash_splat_pos
                .into_iter()
                .map(|r| self.slot_id(&r))
                .collect();
            let kw_order = kw_order
                .into_iter()
                .map(|e| match e {
                    KwElem::Kw(name) => crate::globals::KwElem::Kw(name),
                    KwElem::Splat => crate::globals::KwElem::Splat,
                })
                .collect();
            (kw_pos, kw_args, hash_splat_pos, kw_order)
        } else {
            (SlotId(0), indexmap::IndexMap::default(), vec![], vec![])
        };
        let callid = self.store.new_callsite(
            name,
            bc_pos,
            pos_num,
            kw_pos,
            kw_args,
            splat_pos,
            hash_splat_pos,
            kw_order,
            block_fid,
            block_arg,
            args,
            recv,
            dst,
            forwarding,
            bypass_visibility,
            vcall,
        );
        if newarray_recv {
            self.store.set_newarray_recv(callid);
        }
        Ok(callid)
    }
}

fn enc_w(opcode: u16, op1: u16) -> u64 {
    enc_www(opcode, op1, 0, 0)
}

fn enc_wl(opcode: u16, op1: u16, op2: u32) -> u64 {
    ((opcode as u64) << 48) + ((op1 as u64) << 32) + (op2 as u64)
}

fn enc_l(opcode: u16, op1: u32) -> u64 {
    enc_wl(opcode, 0, op1)
}

fn enc_ww(opcode: u16, op1: u16, op2: u16) -> u64 {
    enc_www(opcode, op1, op2, 0)
}

fn enc_www(opcode: u16, op1: u16, op2: u16, op3: u16) -> u64 {
    ((opcode as u64) << 48) + ((op1 as u64) << 32) + ((op2 as u64) << 16) + (op3 as u64)
}

fn enc_www_fn_info(opcode: u16, fn_info: &FnInitInfo) -> u64 {
    let FnInitInfo {
        reg_num,
        arg_num,
        stack_offset,
        ..
    } = fn_info;
    enc_www(
        opcode,
        *reg_num as u16,
        *arg_num as u16,
        *stack_offset as u16,
    )
}
