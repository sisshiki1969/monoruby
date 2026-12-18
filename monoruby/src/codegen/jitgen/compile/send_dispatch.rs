//! `send` with a name that is not a constant: a dispatch on the name.
//!
//! `send(mode, true, false)` with `mode` a parameter (an emulator's
//! addressing-mode or opcode dispatch, say) goes through the name lookup
//! `object_send_inline` emits and a framed call, every time. The builtin
//! `send` notes each name a site is interpreted with and makes the direct
//! call site that name amounts to (`Store::note_symbol_send`); here the
//! names are tested in turn, most frequent first, and each arm compiles the
//! call with the name proven, which the literal-name path of
//! `compile_method_call` then turns into the direct call — frameless, when
//! the target allows it:
//!
//! ```text
//!         rax <- name
//!         cmp rax, :n0 ; jne L1
//!         <n0's call, name known>
//!         br merge
//!   L1:   cmp rax, :n1 ; jne L2
//!         <n1's call, name known>
//!         br merge
//!   L2:   <the ordinary send>
//!   merge:
//! ```
//!
//! The arms are an intra-block dispatch (`dispatch.rs`), so the merge state
//! is the conservative one it declares.

use super::*;

/// How many names one site tests before the ordinary `send`.
const SEND_NAME_ARMS_MAX: usize = 12;

impl<'a> JitContext<'a> {
    ///
    /// Compile the `send` at *callid*, whose name is not known here, as a
    /// dispatch on the names it has been interpreted with. `None` when no
    /// name is worth an arm; the caller then emits the ordinary `send`.
    ///
    pub(super) fn compile_send_name_dispatch(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        recv_class: CachedClass,
        send_fid: FuncId,
        visibility: Visibility,
        callid: CallSiteId,
        recv_miss: RecvMissMode,
    ) -> JitResult<Option<CompileResult>> {
        // A name earns an arm when it resolves, for this receiver, to a
        // method written in Ruby: those are the calls the direct path can
        // expand. A builtin target is served as well by the ordinary send.
        let known = self.store.send_twins_by_count(callid);
        let names: Vec<IdentId> = known
            .iter()
            .filter(|&&(name, _, _)| {
                self.jit_check_method(recv_class, name)
                    .is_some_and(|(fid, _)| self.store[fid].is_iseq().is_some())
            })
            .map(|&(name, _, _)| name)
            .take(SEND_NAME_ARMS_MAX)
            .collect();
        if names.is_empty() {
            return Ok(None);
        }
        // A name the site was compiled before it saw (the names a method
        // sees in its first calls are a poor sample of the ones it sees
        // later) goes back to the interpreter, which learns it, and the
        // misses recompile the unit with an arm for it. Only while every
        // name known has its arm and more can be learned: otherwise a
        // rebuild would emit the same chain, and a miss is served by the
        // ordinary `send`.
        let learn = names.len() == known.len()
            && self.store.send_profile_can_learn(callid)
            && self.recv_miss_recompile_target().is_some();
        let CallSiteInfo {
            recv,
            args,
            pos_num,
            dst,
            ..
        } = self.store[callid];
        let mut operands = Vec::with_capacity(pos_num + 1);
        operands.push(recv);
        operands.extend((0..pos_num).map(|i| args + i));
        let (entry, merge) = self.declare_merge(state, ir, &operands, dst);

        // The name stays in rax along the chain of tests: only the tests
        // branch to the next one, and they leave it alone.
        let mut probe = entry.clone();
        probe.load(ir, args, GP::Rax);
        let entry = probe;
        for name in names {
            let next = self.label();
            let sym = Value::symbol(name);
            ir.lit2reg(sym, GP::Rsi);
            ir.cmp_flags(GP::Rax, GP::Rsi);
            ir.push(AsmInst::BrFlags {
                flags: CondFlags::Int(CmpKind::Ne),
                brkind: BrKind::BrIf,
                dest: next,
            });
            let mut arm = entry.clone();
            // The name is proven in this arm: the call takes the
            // literal-name path, through the twin `send` noted for it.
            arm.def_C(args, sym);
            let outcome = self.with_frameless_arm(|this| {
                this.compile_method_call(
                    &mut arm,
                    ir,
                    recv_class,
                    None,
                    send_fid,
                    visibility,
                    callid,
                    recv_miss,
                )
            })?;
            self.end_name_arm(arm, ir, &merge, outcome, true);
            ir.push(AsmInst::Label(next));
        }
        let mut rest = entry.clone();
        if learn {
            let target = self.recv_miss_recompile_target().unwrap();
            let exit = ir.new_recompile_deopt(&rest, RecompileReason::SendNameMiss, target);
            ir.push(AsmInst::Deopt(exit));
            self.bind_merge(state, ir, merge);
            return Ok(Some(CompileResult::Continue));
        }
        // Any other name, or a String: the ordinary `send`.
        let outcome = self.with_arm(false, |this| {
            this.compile_method_call(
                &mut rest,
                ir,
                recv_class,
                None,
                send_fid,
                visibility,
                callid,
                recv_miss,
            )
        })?;
        self.end_name_arm(rest, ir, &merge, outcome, false);
        self.bind_merge(state, ir, merge);
        Ok(Some(CompileResult::Continue))
    }

    /// Close an arm of the name dispatch after its call compiled to
    /// *outcome*: an arm that goes on reaches the merge, one that ended in
    /// an exit or never returns does not.
    fn end_name_arm(
        &mut self,
        mut arm: AbstractState,
        ir: &mut AsmIr,
        merge: &dispatch::DispatchMerge,
        outcome: CompileResult,
        jump: bool,
    ) {
        match outcome {
            CompileResult::Continue => self.end_arm(arm, ir, merge, jump),
            CompileResult::Deopt => ir.deopt(&arm),
            CompileResult::Recompile(reason) => self.recompile_and_deopt(&mut arm, ir, reason),
            CompileResult::Cease | CompileResult::Raise => {}
            other => unreachable!("a call answered {other:?}"),
        }
    }
}
