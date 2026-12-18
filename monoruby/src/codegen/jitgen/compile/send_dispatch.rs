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
//!
//! `send(*ary)` (an emulator's `send(*DISPATCH[opcode])`) is dispatched on
//! the Array's length and its first element together, since one name may
//! come with several lengths, each its own twin. An arm copies the
//! elements onto the temporaries above the Array's slot (the Array itself
//! stays, for a deopt to resume the `send` with), where its twin takes its
//! arguments from:
//!
//! ```text
//!         guard ary is an Array
//!         rcx <- ary[0] ; rax <- ary.size
//!         cmp rax, n0 + 1 ; jne L1 ; cmp rcx, :n0 ; jne L1
//!         copy ary[0..=n0] onto the temporaries
//!         <n0's call>
//!         ...
//! ```

use super::*;
use crate::codegen::jitgen::asmir::ArrayIndexKind;

/// How many names one site tests before the ordinary `send`.
const SEND_NAME_ARMS_MAX: usize = 16;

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
        let splat = self.store[callid].has_splat();
        let CallSiteInfo {
            recv,
            args,
            pos_num,
            dst,
            ..
        } = self.store[callid];
        let known = self.store.send_twins_by_count(callid);
        let arms: Vec<(IdentId, CallSiteId)> = known
            .iter()
            .filter(|&&(name, twin, _)| {
                self.jit_check_method(recv_class, name)
                    .is_some_and(|(fid, _)| self.store[fid].is_iseq().is_some())
                    // The elements of a `send(*ary)` go onto temporaries
                    // above the Array's slot: they must be in the frame.
                    && (!splat || args.0 as usize + 1 + self.store[twin].pos_num < self.total_reg_num())
            })
            .map(|&(name, twin, _)| (name, twin))
            .take(SEND_NAME_ARMS_MAX)
            .collect();
        if arms.is_empty() {
            return Ok(None);
        }
        // A name the site was compiled before it saw (the names a method
        // sees in its first calls are a poor sample of the ones it sees
        // later) goes back to the interpreter, which learns it, and the
        // misses recompile the unit with an arm for it. Only while every
        // name known has its arm and more can be learned: otherwise a
        // rebuild would emit the same chain, and a miss is served by the
        // ordinary `send`.
        let learn = arms.len() == known.len()
            && self.store.send_profile_can_learn(callid)
            && self.recv_miss_recompile_target().is_some();
        let mut operands = Vec::with_capacity(pos_num + 1);
        operands.push(recv);
        operands.extend((0..pos_num).map(|i| args + i));
        let (entry, merge) = self.declare_merge(state, ir, &operands, dst);

        // The name (and for `send(*ary)` the length) stays in its register
        // along the chain of tests: only the tests branch to the next one,
        // and they leave it alone.
        let mut probe = entry.clone();
        let name_reg = if splat {
            probe.load_array_ty(ir, self.store, args, GP::Rdi);
            // nil when the Array is empty, which no arm matches.
            ir.push(AsmInst::ArrayIndex {
                kind: ArrayIndexKind::U16(0),
                dst: GP::Rcx,
                base: GP::Rdi,
                idx: GP::Rsi,
            });
            probe.load(ir, args, GP::Rdi);
            ir.array_len_fixnum(GP::Rax, GP::Rdi);
            GP::Rcx
        } else {
            probe.load(ir, args, GP::Rax);
            GP::Rax
        };
        let entry = probe;
        for (name, twin) in arms {
            let next = self.label();
            let sym = Value::symbol(name);
            let count = self.store[twin].pos_num;
            if splat {
                ir.lit2reg(Value::integer(count as i64 + 1), GP::Rsi);
                ir.cmp_flags(GP::Rax, GP::Rsi);
                ir.push(AsmInst::BrFlags {
                    flags: CondFlags::Int(CmpKind::Ne),
                    brkind: BrKind::BrIf,
                    dest: next,
                });
            }
            ir.lit2reg(sym, GP::Rsi);
            ir.cmp_flags(name_reg, GP::Rsi);
            ir.push(AsmInst::BrFlags {
                flags: CondFlags::Int(CmpKind::Ne),
                brkind: BrKind::BrIf,
                dest: next,
            });
            let mut arm = entry.clone();
            if splat {
                if count > 0 {
                    // The Array is copied, name first, onto the slots
                    // after its own, which keeps it for a deopt to resume
                    // the `send` with. The length is proven: the copy
                    // cannot fail.
                    arm.load(ir, args, GP::Rdx);
                    let deopt = ir.new_deopt(&arm);
                    for i in 1..=count + 1 {
                        arm.def_S(args + i);
                    }
                    ir.expand_array_guarded(args + 1usize, count as u16 + 1, deopt);
                }
                // The call takes the literal-name path through this twin.
                self.set_splat_send_twin(callid, twin);
            } else {
                // The name is proven in this arm: the call takes the
                // literal-name path, through the twin `send` noted for it.
                arm.def_C(args, sym);
            }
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
