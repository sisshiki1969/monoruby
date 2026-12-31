//! aarch64 AsmIR→machine-code lowering.
//!
//! The arch-neutral front-end builds `AsmIr`; this drives the lowering on
//! aarch64. Every `AsmInst` and side exit is lowered: large frame/field/sp
//! offsets are materialized through scratch registers rather than bailing, and
//! the `...`-forwarding source routing (D1) is lowered here too — the
//! source-routed `SetArgumentsForwarded` copy (`a64_set_arguments_forwarded_deferred`)
//! and the deopt-time rebuild of an elided object whose elements are in the
//! caller's frame (`a64_gen_virtual_materialize`, `VirtualSrc::CallerSlots`).
//! So aarch64 never bails out of JIT compilation. See
//! `doc/aarch64-jitgen-plan.md`.

use super::*;
use crate::alloc::{BUMP_INLINE_LIMIT, CELL_SIZE_SHIFT, PAGE_DATA_OFFSET};
use crate::bytecode::layout::OPCODE_SUB_BYTE;
use crate::codegen::jitgen::asmir::ArrayIndexKind;
use crate::codegen::jitgen::asmir::compile_shared::{
    extend_ivar, set_array_integer_index, set_ivar, unreachable,
};
use crate::codegen::jitgen::lir::{
    LSplicedArm,
    LAluOp, LArg, LCond, LInst, LMem, LOperand, LReg, LSideExitKind, Lir,
};

/// Resolve a LIR register operand to its aarch64 register number. The scratch
/// pointer is `x9`.
fn a64_lreg(r: LReg) -> u32 {
    match r {
        LReg::Gp(v) => v.phys().a64().0,
        LReg::Scratch => 9,
    }
}
use monoasm_macro::monoasm_arm64;
use crate::codegen::jitgen::deopt_log::DeoptCause;
use crate::bytecode::OPCODE_SUB_POLY;
use crate::codegen::jitgen::lir::{ConstMiss, ImmediateIsA};
use crate::codegen::jitgen::{fdisp, set_fdisp};
use crate::codegen::{A64ColdStub, A64OuterSideExits};

/// The LFP (x22) and the frame pointer (x29). Inside a frameless body they
/// stay where the host frame put them, and the body addresses its window
/// through the frame displacement (`jitgen::fdisp`) instead.
const A64_LFP: u32 = 22;
const A64_FP: u32 = 29;

/// The frame displacement an access based on `base` adds: the LFP and the
/// frame pointer address the frame being emitted `fdisp` bytes above it
/// (`Codegen::gen_inline_call`); any other base register is unaffected (a
/// copy of the LFP taken with `a64_lfp_into` already has it applied).
fn a64_base_disp(base: u32) -> u32 {
    if base == A64_LFP || base == A64_FP {
        fdisp() as u32
    } else {
        0
    }
}

mod binary_op;
mod builtin;
mod constants;
mod definition;
mod index;
mod init_method;
mod method_call;
mod variables;


/// Signed aarch64 condition for a fixnum comparison. `BrIf` gives the
/// "taken-when-true" condition; `BrIfNot` gives its inverse (so a flags
/// branch lands on the fall-through case). TEq behaves like Eq for integers.
fn a64_cond_for_cmp(kind: CmpKind, brkind: BrKind) -> monoasm::Cond {
    use monoasm::Cond;
    let taken = match kind {
        CmpKind::Eq | CmpKind::TEq => Cond::Eq,
        CmpKind::Ne => Cond::Ne,
        CmpKind::Lt => Cond::Lt,
        CmpKind::Le => Cond::Le,
        CmpKind::Gt => Cond::Gt,
        CmpKind::Ge => Cond::Ge,
    };
    match brkind {
        BrKind::BrIf => taken,
        BrKind::BrIfNot => match taken {
            Cond::Eq => Cond::Ne,
            Cond::Ne => Cond::Eq,
            Cond::Lt => Cond::Ge,
            Cond::Ge => Cond::Lt,
            Cond::Le => Cond::Gt,
            Cond::Gt => Cond::Le,
            other => other,
        },
    }
}

/// Like `a64_cond_for_cmp` but for `fcmp`: NaN (unordered) must compare false
/// for every operator except `!=`. After `fcmp`, NZCV is set so that `<` needs
/// `MI` (not `LT`, which is true when unordered) and `<=` needs `LS` (not `LE`);
/// the inverse for `BrIfNot` is always the ARM bit-complement of the condition.
fn a64_float_cond_for_cmp(kind: CmpKind, brkind: BrKind) -> monoasm::Cond {
    use monoasm::Cond;
    let taken = match kind {
        CmpKind::Eq | CmpKind::TEq => Cond::Eq,
        CmpKind::Ne => Cond::Ne,
        CmpKind::Lt => Cond::Mi,
        CmpKind::Le => Cond::Ls,
        CmpKind::Gt => Cond::Gt,
        CmpKind::Ge => Cond::Ge,
    };
    match brkind {
        BrKind::BrIf => taken,
        BrKind::BrIfNot => match taken {
            Cond::Eq => Cond::Ne,
            Cond::Ne => Cond::Eq,
            Cond::Mi => Cond::Pl,
            Cond::Ls => Cond::Hi,
            Cond::Gt => Cond::Le,
            Cond::Ge => Cond::Lt,
            other => other,
        },
    }
}


/// Hot-run length (bytes) that forces a mid-stream side-exit thunk island.
/// The invariant is that a reference to a still-unbound handler label is
/// never further than the `TBZ`/`TBNZ` imm14 reach (±32 KiB) from where the
/// label gets bound. References live at or after `side_exit_watermark`; a
/// thunk island binds only the labels referenced since then (`touched`),
/// so its size is at most 8 bytes per referencing instruction — bounded by
/// the hot run itself. With an 8 KiB trigger the worst case is
/// 8 KiB (run) + 16 KiB (island of one two-word thunk per instruction)
/// ≈ 24 KiB, comfortably inside imm14.
///
/// An inline body (`AsmInst::InlineCall`) is one instruction of the frame
/// around it and has no such bound, so while one is laid down the run of
/// that frame is watched from inside the body, and the body's islands
/// bind the frame's labels too ([`A64OuterSideExits`]).
const SIDE_EXIT_DRAIN_THRESHOLD: usize = 8 * 1024;

impl A64OuterSideExits {
    /// Whether the run since the frame's last island has reached the
    /// length at which the frame itself would lay one (*now*: the
    /// current code position), with references still waiting for it.
    fn is_due(&self, now: usize) -> bool {
        !self.thunked
            && !self.entries.is_empty()
            && now - self.watermark > SIDE_EXIT_DRAIN_THRESHOLD
    }
}

/// How far the hot path may run past an out-of-line slow path's
/// conditional branch (`b.cond` / `cbnz`, imm19: ±1 MiB) before the
/// branch is handed to a range thunk (`a64_thunk_cold_stubs`). Only frames
/// this large pay the thunk's extra `b`, on the cold path; the margin
/// left covers the rest of the frame's run and its side-exit island.
const COLD_STUB_THUNK_AGE: usize = 256 * 1024;

impl Codegen {
    /// Emit the frame's accumulated side-exit handlers as one outlined
    /// island and reset the hot-run watermark. `fallthrough_in` guards the
    /// island with a `b skip` when the preceding code can fall into it;
    /// a frame-final island after an unconditional terminator skips that.
    pub(in crate::codegen::jitgen) fn a64_drain_side_exits(
        &mut self,
        frame: &mut AsmInfo,
        fallthrough_in: bool,
    ) {
        if frame.pending_side_exits.is_empty()
            && self.pending_redo_trampolines.is_empty()
            && self.pending_cold_stubs.is_empty()
            && !self.a64_outer_side_exits_due()
        {
            frame.side_exit_watermark = self.jit.get_current();
            return;
        }
        // Only when it is used: `JitMemory` keeps every label until it is
        // bound, so an unused one would stay in its list for good.
        let skip = fallthrough_in.then(|| self.jit.label());
        if let Some(skip) = &skip {
            monoasm_arm64!(&mut self.jit, b skip;);
        }
        // The island itself counts against the range invariant: every
        // reference to a still-unbound handler label sits at or after
        // `side_exit_watermark`, and a handler bound more than the
        // `TBZ`/`TBNZ` reach past it would fail its relocation. Handler
        // bodies are a write-back plus a tail branch, but a frame can
        // accumulate hundreds of them (optcarrot `--opt`), so a big island
        // re-thunks its own remainder whenever the run since the watermark
        // grows past the threshold — same trick as the mid-block pass, one
        // extra taken `b` per crossing, cold path only.
        // An inline body's island keeps the frames around the body in reach
        // as well (`A64OuterSideExits`): here, and between the handlers
        // and stubs below, each of which leaves unconditionally.
        self.a64_thunk_outer_side_exits();
        let mut pending: Vec<Option<LInst>> = std::mem::take(&mut frame.pending_side_exits)
            .into_iter()
            .map(Some)
            .collect();
        // The out-of-line slow paths (`a64_cold_stub`) go last, and the
        // island before them can itself be large: a frame with thousands
        // of guards lays down over 1 MiB of stubs. Their hot-path branches
        // reach ±1 MiB, so once the island has run
        // `COLD_STUB_THUNK_AGE` past the oldest one still referenced only
        // by its branch, every such branch is handed to a thunk at that
        // point (`a64_cold_range_check`) — once per island at most.
        let mut stubs = std::mem::take(&mut self.pending_cold_stubs);
        let mut oldest_fresh = stubs.iter().filter_map(|stub| stub.referenced_at).min();
        for i in 0..pending.len() {
            self.a64_cold_range_check(&mut stubs, 0, &mut oldest_fresh);
            self.a64_thunk_outer_side_exits();
            if self.jit.get_current() - frame.side_exit_watermark > SIDE_EXIT_DRAIN_THRESHOLD {
                // The island is outgrowing the range invariant; re-thunk the
                // *referenced* remainder (same selection as the mid-stream
                // pass) so their outstanding references resolve here, and
                // let the bodies keep flowing below.
                for idx in std::mem::take(&mut frame.touched_side_exits) {
                    let Some(LInst::SideExit { entry, .. }) = pending[idx].as_mut() else {
                        // Already emitted below — its label was bound then.
                        continue;
                    };
                    let succ = self.jit.label();
                    self.jit.bind_label(entry.clone());
                    monoasm_arm64!(&mut self.jit, b succ;);
                    *entry = succ;
                }
                frame.side_exit_watermark = self.jit.get_current();
            }
            let inst = pending[i].take().unwrap();
            self.encode_linst(inst);
        }
        // Inline bodies' ways out (`inline_redo_trampoline`): only the
        // bodies' own islands branch to them, unconditionally.
        for (redo, using_fpr, deopt) in std::mem::take(&mut self.pending_redo_trampolines) {
            self.jit.bind_label(redo);
            self.inline_fpr_restore(using_fpr);
            monoasm_arm64!(&mut self.jit, b deopt;);
        }
        // Slow paths taken off the hot path (`a64_cold_stub`), each under
        // the frame displacement of the code that branches to it.
        for i in 0..stubs.len() {
            self.a64_cold_range_check(&mut stubs, i, &mut oldest_fresh);
            self.a64_thunk_outer_side_exits();
            let entry = stubs[i].entry.clone();
            self.jit.bind_label(entry);
            let saved = set_fdisp(stubs[i].fdisp);
            let body = std::mem::replace(&mut stubs[i].body, Box::new(|_| {}));
            body(self);
            set_fdisp(saved);
        }
        if let Some(skip) = skip {
            self.jit.bind_label(skip);
        }
        frame.side_exit_watermark = self.jit.get_current();
    }

    /// Take a slow path off the hot path: `body` is laid down in the next
    /// side-exit island (`a64_drain_side_exits`) under the current frame
    /// displacement, and the returned label is its entry, for the hot
    /// path's one conditional branch (`b.cond`, `cbz` / `cbnz`; not
    /// `tbz` / `tbnz`, whose ±32 KiB the thunks here do not keep). `body`
    /// leaves with unconditional branches only: back to a label the hot
    /// path binds after its branch, or on to a deopt / error exit.
    ///
    /// x86 gets the same shape from its cold page. Before this, the poll's
    /// GC call (~36 instructions) sat inline behind a `cbz` and every
    /// version guard took a `b done` over its recompile call.
    pub(in crate::codegen) fn a64_cold_stub(
        &mut self,
        body: impl FnOnce(&mut Codegen) + 'static,
    ) -> DestLabel {
        let entry = self.jit.label();
        self.pending_cold_stubs.push(A64ColdStub {
            entry: entry.clone(),
            fdisp: fdisp(),
            referenced_at: Some(self.jit.get_current()),
            body: Box::new(body),
        });
        entry
    }

    /// The out-of-line half of `AsmInst::ColdBranch` (x86
    /// `emit_cold_branch_stub`): count the rare side (the `u32` at *cold*
    /// from *branch*), then go to *recompile* once the counts call the
    /// side cold (*watch*) or no longer call it cold (a pruned side;
    /// `Bytecode::cold_branch_side`), to *other* until then. Returns the
    /// stub's entry, for the branch.
    pub(in crate::codegen::jitgen) fn emit_cold_branch_stub(
        &mut self,
        branch: BytecodePtr,
        cold: i32,
        recompile: DestLabel,
        other: DestLabel,
        watch: bool,
    ) -> DestLabel {
        use crate::bytecode::{BRANCH_NOT_TAKEN_COUNT, BRANCH_TAKEN_COUNT, COLD_BRANCH_SHIFT};
        let base = branch.as_ptr() as u64;
        self.a64_cold_stub(move |cg| {
            let stay = cg.jit.label();
            monoasm_arm64!(&mut cg.jit,
                mov x9, (base);
                ldr w10, [x9, #(cold as u32)];
                add w10, w10, #(1);
                str w10, [x9, #(cold as u32)];
                ldr w11, [x9, #(BRANCH_TAKEN_COUNT as u32)];
                ldr w12, [x9, #(BRANCH_NOT_TAKEN_COUNT as u32)];
                add x11, x11, x12;
                lsl x10, x10, #(COLD_BRANCH_SHIFT);
                cmp x10, x11;
            );
            let cond = if watch {
                monoasm::Cond::Gt
            } else {
                monoasm::Cond::Le
            };
            cg.jit.bcond_label(cond, &stay);
            monoasm_arm64!(&mut cg.jit,
                b recompile;
            stay:
                b other;
            );
        })
    }

    /// Count a branch side in compiled code: add one to the `u32` at
    /// *offset* from *branch* (`bytecode::BRANCH_TAKEN_COUNT`).
    pub(in crate::codegen::jitgen) fn emit_branch_count(
        &mut self,
        branch: BytecodePtr,
        offset: i32,
    ) {
        let addr = branch.as_ptr() as u64 + offset as u64;
        monoasm_arm64!(&mut self.jit,
            mov x9, (addr);
            ldr w10, [x9];
            add w10, w10, #(1);
            str w10, [x9];
        );
    }

    /// The warm side's half of a watched branch (x86
    /// `emit_watch_warm_check`), right after `emit_branch_count` (w10 holds
    /// the new count): once in 2^`WATCH_WARM_CHECK_SHIFT` runs, leave
    /// through *warm_recompile* if the counts now call the rare side (the
    /// `u32` at *cold* from *branch*) cold. Each look halves both counts
    /// first (see the x86 twin).
    pub(in crate::codegen::jitgen) fn emit_watch_warm_check(
        &mut self,
        branch: BytecodePtr,
        cold: i32,
        warm_recompile: DestLabel,
    ) {
        use crate::bytecode::{
            BRANCH_NOT_TAKEN_COUNT, BRANCH_TAKEN_COUNT, COLD_BRANCH_SHIFT, WATCH_WARM_CHECK_SHIFT,
        };
        let base = branch.as_ptr() as u64;
        let mask = (1u64 << WATCH_WARM_CHECK_SHIFT) - 1;
        let back = self.jit.label();
        let back2 = back.clone();
        let stub = self.a64_cold_stub(move |cg| {
            let stay = cg.jit.label();
            monoasm_arm64!(&mut cg.jit,
                mov x9, (base);
                ldr w11, [x9, #(BRANCH_TAKEN_COUNT as u32)];
                lsr x11, x11, #(1);
                str w11, [x9, #(BRANCH_TAKEN_COUNT as u32)];
                ldr w12, [x9, #(BRANCH_NOT_TAKEN_COUNT as u32)];
                lsr x12, x12, #(1);
                str w12, [x9, #(BRANCH_NOT_TAKEN_COUNT as u32)];
                ldr w10, [x9, #(cold as u32)];
                add x11, x11, x12;
                lsl x10, x10, #(COLD_BRANCH_SHIFT);
                cmp x10, x11;
            );
            cg.jit.bcond_label(monoasm::Cond::Gt, &stay);
            monoasm_arm64!(&mut cg.jit,
                b warm_recompile;
            stay:
                b back2;
            );
        });
        monoasm_arm64!(&mut self.jit,
            mov x11, (mask);
            tst x10, x11;
        );
        self.jit.bcond_label(monoasm::Cond::Eq, &stub);
        self.jit.bind_label(back);
    }

    /// Inside a side-exit island: if the oldest hot-path branch to a stub
    /// of `stubs[from..]` not yet bound (`oldest_fresh`) is falling out of
    /// reach, bind every such stub's entry here to a `b successor` thunk.
    /// The code before is a handler's or stub's unconditional way out, so
    /// nothing falls into the thunks.
    fn a64_cold_range_check(
        &mut self,
        stubs: &mut [A64ColdStub],
        from: usize,
        oldest_fresh: &mut Option<usize>,
    ) {
        let Some(at) = *oldest_fresh else {
            return;
        };
        if self.jit.get_current() - at <= COLD_STUB_THUNK_AGE {
            return;
        }
        for stub in &mut stubs[from..] {
            if stub.referenced_at.take().is_some() {
                let succ = self.jit.label();
                self.jit.bind_label(std::mem::replace(&mut stub.entry, succ.clone()));
                monoasm_arm64!(&mut self.jit, b succ;);
            }
        }
        *oldest_fresh = None;
    }

    /// Range thunks for out-of-line slow paths whose hot-path branch has
    /// fallen [`COLD_STUB_THUNK_AGE`] behind: bind the entry here to a
    /// `b successor` (±128 MiB) and leave the body to the island under the
    /// successor. Each stub is thunked at most once — after that its only
    /// reference is the thunk's `b`. Runs with the side-exit thunk pass,
    /// i.e. at least every [`SIDE_EXIT_DRAIN_THRESHOLD`] of hot code.
    fn a64_thunk_cold_stubs(&mut self) {
        let now = self.jit.get_current();
        let due = |stub: &A64ColdStub| {
            stub.referenced_at
                .is_some_and(|at| now - at > COLD_STUB_THUNK_AGE)
        };
        if !self.pending_cold_stubs.iter().any(due) {
            return;
        }
        let mut stubs = std::mem::take(&mut self.pending_cold_stubs);
        let skip = self.jit.label();
        monoasm_arm64!(&mut self.jit, b skip;);
        for stub in stubs.iter_mut().filter(|stub| due(stub)) {
            let succ = self.jit.label();
            self.jit.bind_label(std::mem::replace(&mut stub.entry, succ.clone()));
            monoasm_arm64!(&mut self.jit, b succ;);
            stub.referenced_at = None;
        }
        self.jit.bind_label(skip);
        self.pending_cold_stubs = stubs;
    }

    /// Write the absolute dest addresses into the frame's inline `OptCase`
    /// jump tables (see `emit_opt_case`'s far arm). Runs at the frame's end,
    /// when every dest — a same-frame BB label — is bound; the JIT region is
    /// still writable (we are mid-compile), and `mark_dirty` records the
    /// bytes for the I-cache flush at the next `set_executable`.
    pub(in crate::codegen::jitgen) fn a64_patch_jump_tables(&mut self) {
        for (table, dests) in std::mem::take(&mut self.pending_jump_tables) {
            let base = self.jit.get_label_address(&table).as_ptr() as *mut u64;
            for (i, dest) in dests.iter().enumerate() {
                let addr = self.jit.get_label_address(dest).as_ptr() as u64;
                let slot = unsafe { base.add(i) };
                self.jit.mark_dirty(slot as *const u8, 8);
                // SAFETY: `slot` is inside the nop-reserved table this frame
                // emitted, still writable during compilation.
                unsafe { slot.write(addr) };
            }
        }
    }

    /// BB-edge conditional branch, branch-relaxed: the short Imm19 form
    /// (±1 MiB) normally, or — in `far_branch_mode`, i.e. a frame so large
    /// the target may be out of Imm19 reach — the *same* condition taken to
    /// a local trampoline that continues with an unconditional `b`
    /// (±128 MiB). The condition is deliberately NOT inverted: several of
    /// these branches follow an `fcmp`, where each condition encodes its
    /// own NaN (unordered) behaviour — e.g. `gt` is "greater AND ordered"
    /// while `le` is "less-equal OR unordered" — so a mechanical inversion
    /// flips which way an unordered compare branches. Keeping the condition
    /// costs the not-taken path one extra `b` in far mode only.
    ///
    /// Only BB-edge branches route through here; side-exit references are
    /// bounded by the island watermark (`a64_thunk_side_exits`) and stay
    /// short.
    pub(in crate::codegen::jitgen) fn a64_bcond_bb(
        &mut self,
        cond: monoasm::Cond,
        target: &DestLabel,
    ) {
        if self.far_branch_mode {
            let taken = self.jit.label();
            let skip = self.jit.label();
            self.jit.bcond_label(cond, &taken);
            monoasm_arm64!(&mut self.jit, b skip;);
            self.jit.bind_label(taken);
            monoasm_arm64!(&mut self.jit, b target;);
            self.jit.bind_label(skip);
        } else {
            self.jit.bcond_label(cond, target);
        }
    }

    /// Whether a frame around the inline body being emitted has
    /// references that this body is carrying out of the `TBZ` / `TBNZ`
    /// reach ([`A64OuterSideExits`]): the next island has to bind their
    /// labels.
    fn a64_outer_side_exits_due(&self) -> bool {
        let now = self.jit.get_current();
        self.outer_side_exits.iter().any(|outer| outer.is_due(now))
    }

    /// Inside an island of an inline body (where nothing falls through):
    /// bind the handler labels of the frames around the body whose
    /// references are due to `b successor` thunks, as
    /// [`Self::a64_thunk_side_exits`] does for the frame's own. Once per
    /// frame and body: no reference to a successor is made before the
    /// body is over, when the frame takes the successors back (`gen_asm`).
    fn a64_thunk_outer_side_exits(&mut self) {
        if !self.a64_outer_side_exits_due() {
            return;
        }
        let now = self.jit.get_current();
        let mut levels = std::mem::take(&mut self.outer_side_exits);
        for outer in levels.iter_mut().filter(|outer| outer.is_due(now)) {
            for (_, entry) in outer.entries.iter_mut() {
                let succ = self.jit.label();
                self.jit.bind_label(std::mem::replace(entry, succ.clone()));
                monoasm_arm64!(&mut self.jit, b succ;);
            }
            outer.thunked = true;
        }
        self.outer_side_exits = levels;
    }

    /// Lower an `AsmInst::InlineCall` of *frame*: the same as any other
    /// instruction, but the handler labels *frame* has referenced are
    /// handed to the islands of the body for its length
    /// ([`A64OuterSideExits`]), and taken back afterwards.
    fn a64_compile_inline_call(
        &mut self,
        store: &Store,
        frame: &mut AsmInfo,
        labels: &mut SideExitLabels,
        links: &[(usize, usize)],
        inst: AsmInst,
        class_version: DestLabel,
    ) {
        frame.touched_side_exits.extend(labels.take_touched());
        let entries = frame
            .touched_side_exits
            .iter()
            .map(|&idx| {
                let LInst::SideExit { entry, .. } = &frame.pending_side_exits[idx] else {
                    unreachable!("pending_side_exits holds only LInst::SideExit");
                };
                (idx, entry.clone())
            })
            .collect();
        self.outer_side_exits.push(A64OuterSideExits {
            watermark: frame.side_exit_watermark,
            entries,
            thunked: false,
        });
        self.compile_asmir(store, frame, labels, inst, class_version);
        let outer = self.outer_side_exits.pop().unwrap();
        if !outer.thunked {
            return;
        }
        // Every reference made before the call is resolved: the handlers
        // go on under the successors, and the run starts again here.
        for (idx, succ) in outer.entries {
            let LInst::SideExit { entry, .. } = &mut frame.pending_side_exits[idx] else {
                unreachable!();
            };
            *entry = succ;
        }
        frame.touched_side_exits.clear();
        for (pending_idx, label_idx) in links {
            let LInst::SideExit { entry, .. } = &frame.pending_side_exits[*pending_idx] else {
                unreachable!();
            };
            labels.set(*label_idx, entry.clone());
        }
        frame.side_exit_watermark = self.jit.get_current();
    }

    /// Range-extension thunks (mid-block): when the hot run since the last
    /// island approaches the `TBZ`/`TBNZ` imm14 reach, bind every pending
    /// handler label *here* to a one-instruction `b successor` thunk and
    /// carry the handler body forward under the fresh successor label. The
    /// guards already emitted resolve to the thunk (short range); guards
    /// still to come are re-pointed at the successor via the recorded
    /// `links`, so their distance is measured from this island, not the
    /// frame start. Only the *taken* (cold) path pays — one extra `b` per
    /// island crossed — which is what distinguishes this from the inverted
    /// tbz->tbnz+b scheme that taxed the hot path.
    pub(in crate::codegen::jitgen) fn a64_thunk_side_exits(
        &mut self,
        frame: &mut AsmInfo,
        labels: &mut SideExitLabels,
        links: &[(usize, usize)],
    ) {
        self.a64_thunk_cold_stubs();
        frame.touched_side_exits.extend(labels.take_touched());
        if frame.touched_side_exits.is_empty() && !self.a64_outer_side_exits_due() {
            frame.side_exit_watermark = self.jit.get_current();
            return;
        }
        let skip = self.jit.label();
        monoasm_arm64!(&mut self.jit, b skip;);
        // In an inline body: the frames around it first, their references
        // being the older ones.
        self.a64_thunk_outer_side_exits();
        // Bind only the labels actually referenced since their last thunk:
        // a handler-heavy frame accumulates tens of thousands of pending
        // handlers, and binding them all made the island itself outgrow the
        // imm14 reach. A label with no new reference has nothing measuring
        // a distance to it and can wait for the final island.
        for idx in std::mem::take(&mut frame.touched_side_exits) {
            let LInst::SideExit { entry, .. } = &mut frame.pending_side_exits[idx] else {
                unreachable!("pending_side_exits holds only LInst::SideExit");
            };
            let succ = self.jit.label();
            self.jit.bind_label(entry.clone());
            monoasm_arm64!(&mut self.jit, b succ;);
            *entry = succ;
        }
        // Re-point the current block's entries at the (possibly fresh)
        // successor labels so later references measure from here.
        for (pending_idx, label_idx) in links {
            let LInst::SideExit { entry, .. } = &frame.pending_side_exits[*pending_idx] else {
                unreachable!();
            };
            labels.set(*label_idx, entry.clone());
        }
        self.jit.bind_label(skip);
        frame.side_exit_watermark = self.jit.get_current();
    }

    /// Lower one block's `AsmIr`. `entry` (if any) is bound first; `exit` (if
    /// any) appends an unconditional branch to that basic block at the end.
    /// Every `AsmInst` and side exit lowers, so aarch64 never bails out of JIT
    /// compilation. (aarch64 half of the per-arch `gen_asm` the shared
    /// `gen_machine_code` driver calls; the x86 half is in
    /// `arch/x86_64/compile/mod.rs`.)
    pub(in crate::codegen::jitgen) fn gen_asm(
        &mut self,
        ir: AsmIr,
        store: &Store,
        frame: &mut AsmInfo,
        entry: Option<DestLabel>,
        exit: Option<BasicBlockId>,
        class_version: DestLabel,
        // Is this block reachable by fall-through from the code emitted just
        // before it? See `gen_machine_code`. Unused since the handlers moved
        // to outlined islands (`pending_side_exits`) — kept so the per-arch
        // `gen_asm` signatures stay identical.
        _fallthrough_in: bool,
    ) {
        let ends_unconditionally = ir.ends_unconditionally();
        // Pure-deopt block (e.g. a loop's natural exit): its whole body is
        // `[Label(bb), Deopt(d)]`, i.e. a bare jump to its deopt handler. Emit
        // the deopt inline *at* the block label instead of laying a cold
        // handler and branching to it. Combined with the empty-bridge threading
        // in `gen_machine_code`, the predecessor's branch then lands straight on
        // the deopt code with no intervening `b`. Only the plain main-block case
        // (no `entry`/`exit` wrapper) is handled; anything else falls through to
        // the ordinary path. (The block's `BcIndex` source-position marker is
        // dropped here — perf/emit-asm cosmetic only, no machine-code effect.)
        // Not in a frameless body: its exits redo the call or materialize
        // the window (`LSideExitKind::Redo` / `Materialize`), never resume
        // the interpreter in a frame that is not there.
        if entry.is_none()
            && exit.is_none()
            && !frame.frameless
            && let Some((bb, deopt)) = ir.as_pure_deopt()
            && let Some((pc, wb, chain)) = ir.pure_deopt_target(deopt)
        {
            let wb = wb.clone();
            #[cfg(feature = "emit-asm")]
            for inst in &ir.inst {
                self.record_asmir(store, frame.iseq_id, inst);
            }
            let bb_label = frame.resolve_label(&mut self.jit, bb);
            #[cfg(feature = "deopt")]
            let exit_id = crate::codegen::jitgen::deopt_log::register_exit(
                crate::codegen::jitgen::deopt_log::DeoptExit::Deopt { chain },
            );
            self.a64_gen_deopt(
                pc,
                &wb,
                bb_label,
                frame.loop_jit_spill_bytes,
                frame.base_stack_offset,
                chain,
                #[cfg(feature = "deopt")]
                exit_id,
            );
            return;
        }

        // Collect the block's side-exit (deopt/evict/error) handlers. They
        // are cold: instead of laying them inline before the block (the old
        // scheme, which cut the hot path into islands and paid a `b skip`
        // per fall-through block), they accumulate on the frame
        // (`pending_side_exits`) and are emitted as one outlined island —
        // at the frame's end, or mid-stream when the hot run since the last
        // island approaches the `TBZ`/`TBNZ` imm14 reach (guards branch to
        // the handlers *forward*, and fixnum guards use tbz/tbnz, ±32 KiB).
        // See `a64_drain_side_exits`. Labels are created eagerly for the
        // body to reference; only their binding is deferred.
        let mut labels = SideExitLabels::new();
        #[cfg(feature = "deopt")]
        let mut deopt_table: std::collections::HashMap<
            (BytecodePtr, WriteBack, u32, bool),
            (DestLabel, u32, usize),
        > = std::collections::HashMap::new();
        #[cfg(not(feature = "deopt"))]
        let mut deopt_table: std::collections::HashMap<
            (BytecodePtr, WriteBack, u32, bool),
            (DestLabel, usize),
        > = std::collections::HashMap::new();
        type RecompileKey = (
            BytecodePtr,
            WriteBack,
            RecompileReason,
            RecompileTarget,
            u32,
            bool,
        );
        #[cfg(feature = "deopt")]
        let mut recompile_table: std::collections::HashMap<RecompileKey, (DestLabel, u32, usize)> =
            std::collections::HashMap::new();
        #[cfg(not(feature = "deopt"))]
        let mut recompile_table: std::collections::HashMap<RecompileKey, (DestLabel, usize)> =
            std::collections::HashMap::new();
        // Loop-JIT entry sp-bump to undo before any exit resumes the VM.
        let bump = frame.loop_jit_spill_bytes;
        // §9 (9a, first brick): reify the side-exit handler block into a
        // whole-region `Lir` buffer, drained through `encode_linst` below. The
        // handlers sit between the `b skip` (already emitted) and `bind(skip)`,
        // so draining here — before the `skip` bind — preserves emission order
        // and is byte-identical. Labels are still created eagerly for the body to
        // reference; the drain is the seam the future phys-alloc pass slots into.
        let mut lir = Lir::new();
        // `(pending index, labels index)` pairs for this block: which entry
        // of `labels` names which accumulated handler. The range-extension
        // thunk pass (`a64_thunk_side_exits`) re-points both ends by index —
        // `DestLabel` has no identity comparison (its `PartialEq` goes
        // through the shared `LabelInfo`, under which distinct unresolved
        // labels are equal), so the correspondence is recorded here, where
        // it is known.
        let mut links: Vec<(usize, usize)> = vec![];
        let pending_base = frame.pending_side_exits.len();
        #[cfg(feature = "deopt")]
        let mut created_at_iter = ir.created_at.into_iter();
        for side_exit in ir.side_exit {
            #[cfg(feature = "deopt")]
            let created_at = created_at_iter.next().flatten();
            #[cfg(feature = "deopt")]
            let mut exit_id = u32::MAX;
            // A `SideExit::Branch` has no handler to thunk.
            let mut branch = false;
            let label = match side_exit {
                // No handler: the "exit" is the dispatch's residual arm.
                SideExit::Branch(label) => {
                    branch = true;
                    frame.resolve_label(&mut self.jit, label)
                }
                // Eviction falls back to the interpreter like a deopt (the
                // `__immediate_evict` logging is `cfg(deopt/profile)`-only).
                SideExit::Evict(Some((pc, wb))) => {
                    let label = self.jit.label();
                    #[cfg(feature = "deopt")]
                    {
                        exit_id = crate::codegen::jitgen::deopt_log::register_exit(
                            crate::codegen::jitgen::deopt_log::DeoptExit::Evict,
                        );
                    }
                    lir.push(LInst::SideExit {
                        kind: LSideExitKind::Evict,
                        pc,
                        wb,
                        entry: label.clone(),
                        loop_jit_spill_bytes: bump,
                        base: frame.base_stack_offset,
                        #[cfg(feature = "deopt")]
                        exit_id,
                    });
                    links.push((pending_base + lir.len() - 1, labels.len()));
                    label
                }
                SideExit::Deoptimize(pc, wb, chain, materialize) => {
                    let key = (pc, wb, chain, materialize);
                    if let Some(entry) = deopt_table.get(&key) {
                        #[cfg(feature = "deopt")]
                        {
                            exit_id = entry.1;
                        }
                        #[cfg(feature = "deopt")]
                        let (label, pending_idx) = (entry.0.clone(), entry.2);
                        #[cfg(not(feature = "deopt"))]
                        let (label, pending_idx) = entry.clone();
                        links.push((pending_idx, labels.len()));
                        label
                    } else {
                        let label = self.jit.label();
                        #[cfg(feature = "deopt")]
                        {
                            exit_id = crate::codegen::jitgen::deopt_log::register_exit(
                                crate::codegen::jitgen::deopt_log::DeoptExit::Deopt { chain: key.2 },
                            );
                        }
                        lir.push(LInst::SideExit {
                            kind: if !frame.frameless {
                                LSideExitKind::Deopt { chain: key.2 }
                            } else if key.3 {
                                LSideExitKind::Materialize {
                                    recompile: None,
                                    chain: key.2,
                                    error: false,
                                }
                            } else {
                                LSideExitKind::Redo { recompile: None }
                            },
                            pc: key.0,
                            wb: key.1.clone(),
                            entry: label.clone(),
                            loop_jit_spill_bytes: bump,
                            base: frame.base_stack_offset,
                            #[cfg(feature = "deopt")]
                            exit_id,
                        });
                        let pending_idx = pending_base + lir.len() - 1;
                        #[cfg(feature = "deopt")]
                        deopt_table.insert(key, (label.clone(), exit_id, pending_idx));
                        #[cfg(not(feature = "deopt"))]
                        deopt_table.insert(key, (label.clone(), pending_idx));
                        links.push((pending_idx, labels.len()));
                        label
                    }
                }
                SideExit::RecompileDeoptimize(pc, wb, reason, target, chain, materialize) => {
                    // Deduplicated like `Deoptimize` (see the x86 twin).
                    let key = (pc, wb, reason, target, chain, materialize);
                    if let Some(entry) = recompile_table.get(&key) {
                        #[cfg(feature = "deopt")]
                        {
                            exit_id = entry.1;
                        }
                        #[cfg(feature = "deopt")]
                        let (label, pending_idx) = (entry.0.clone(), entry.2);
                        #[cfg(not(feature = "deopt"))]
                        let (label, pending_idx) = entry.clone();
                        links.push((pending_idx, labels.len()));
                        label
                    } else {
                        let label = self.jit.label();
                        #[cfg(feature = "deopt")]
                        {
                            exit_id = crate::codegen::jitgen::deopt_log::register_exit(
                                crate::codegen::jitgen::deopt_log::DeoptExit::Recompile { reason, chain },
                            );
                        }
                        lir.push(LInst::SideExit {
                            kind: if !frame.frameless {
                                LSideExitKind::RecompileDeopt {
                                    reason,
                                    target,
                                    chain,
                                }
                            } else if materialize {
                                LSideExitKind::Materialize {
                                    recompile: Some((reason, target)),
                                    chain,
                                    error: false,
                                }
                            } else {
                                LSideExitKind::Redo {
                                    recompile: Some((reason, target)),
                                }
                            },
                            pc: key.0,
                            wb: key.1.clone(),
                            entry: label.clone(),
                            loop_jit_spill_bytes: bump,
                            base: frame.base_stack_offset,
                            #[cfg(feature = "deopt")]
                            exit_id,
                        });
                        let pending_idx = pending_base + lir.len() - 1;
                        #[cfg(feature = "deopt")]
                        recompile_table.insert(key, (label.clone(), exit_id, pending_idx));
                        #[cfg(not(feature = "deopt"))]
                        recompile_table.insert(key, (label.clone(), pending_idx));
                        links.push((pending_idx, labels.len()));
                        label
                    }
                }
                SideExit::Error(pc, wb, chain) => {
                    let label = self.jit.label();
                    lir.push(LInst::SideExit {
                        kind: if frame.frameless {
                            LSideExitKind::Materialize {
                                recompile: None,
                                chain,
                                error: true,
                            }
                        } else {
                            LSideExitKind::Error { chain }
                        },
                        pc,
                        wb,
                        entry: label.clone(),
                        loop_jit_spill_bytes: bump,
                        base: frame.base_stack_offset,
                        #[cfg(feature = "deopt")]
                        exit_id,
                    });
                    links.push((pending_base + lir.len() - 1, labels.len()));
                    label
                }
                // Evict(None) is a placeholder always overwritten with
                // Evict(Some(..)) before codegen (mirrors x86 gen_asm's
                // `_ => unreachable!()`).
                _ => unreachable!("unexpected {side_exit:?}"),
            };
            labels.push(
                label,
                #[cfg(feature = "deopt")]
                exit_id,
                #[cfg(feature = "deopt")]
                created_at,
            );
            // `links` records (pending, labels) index pairs in push order;
            // mirror the pending index onto the labels side too, so
            // `raw_deopt` can note which handler a lowering referenced
            // (the thunk pass binds only those).
            let pending_idx = if branch {
                usize::MAX
            } else {
                links.last().copied().unwrap().0
            };
            labels.note_pending_idx(pending_idx);
        }
        frame.pending_side_exits.extend(lir.into_insts());

        if let Some(entry) = &entry {
            self.jit.bind_label(entry.clone());
        }
        for inst in ir.inst {
            #[cfg(feature = "emit-asm")]
            self.record_asmir(store, frame.iseq_id, &inst);
            if matches!(inst, AsmInst::InlineCall { .. }) {
                let class_version = class_version.clone();
                self.a64_compile_inline_call(
                    store,
                    frame,
                    &mut labels,
                    &links,
                    inst,
                    class_version,
                );
            } else {
                self.compile_asmir(store, frame, &labels, inst, class_version.clone());
            }
            // Range-extension check, per instruction: a single block can be
            // arbitrarily large (optcarrot `--opt` generates multi-thousand-
            // instruction bodies), so the hot-run length is watched inside
            // the block, not just between blocks. In an inline body the
            // run of the frames around it counts too.
            if self.jit.get_current() - frame.side_exit_watermark > SIDE_EXIT_DRAIN_THRESHOLD
                || self.a64_outer_side_exits_due()
            {
                self.a64_thunk_side_exits(frame, &mut labels, &links);
            }
        }
        // A bridge that already left (a `Ret`, a deopt) has nothing to
        // branch to its exit block.
        if let Some(exit) = exit
            && !ends_unconditionally
        {
            let exit = frame.resolve_bb_label(&mut self.jit, exit);
            monoasm_arm64!(&mut self.jit, b exit;);
        }
        // Carry this block's outstanding references over to the frame set —
        // the next thunk (possibly in a later block) must bind them.
        frame.touched_side_exits.extend(labels.take_touched());
    }

    /// Release the spill region the loop-JIT entry pinned sp below
    /// (`emit_loop_jit_rsp_bump`) before resuming the interpreter. Unlike x86
    /// — whose VM frame is rbp-relative, so a stale sp is harmless — the
    /// aarch64 VM sets up callee frames sp-relative, so every loop-JIT exit
    /// that resumes the VM (deopt, error, raise, retry, redo) must restore sp
    /// first. `bytes` is `frame.loop_jit_spill_bytes` (0 for a non-loop frame
    /// or a loop without spill).
    ///
    /// Not the inverse of the entry, which pins an absolute depth rather than
    /// subtracting: adding the spill region back to
    /// `x29 - (total - PROLOGUE_OVERHEAD)` lands at
    /// `x29 - (base - PROLOGUE_OVERHEAD)` — the local area the VM's
    /// `init_method` reserves — whichever producer built the frame.
    /// Deliberate: the VM resumes here, and that is its own depth.
    fn a64_undo_loop_rsp_bump(&mut self, bytes: usize) {
        if bytes > 0 {
            self.a64_sp_add(bytes as u32);
        }
    }

    /// The side exit of a frameless specialized callee: leave for the redo
    /// trampoline of the `InlineCall` running it (`Codegen::gen_inline_call`),
    /// which re-executes the whole call in the interpreter. The x86 twin is
    /// `Codegen::gen_frameless_redo`. A recompile exit keeps its
    /// counter-gated recompile (with the same `BecamePolymorphic` gate as
    /// `LSideExitKind::RecompileDeopt`); a recompile that fails is not
    /// reported from here — the re-executed call meets it again.
    fn a64_gen_frameless_redo(
        &mut self,
        pc: BytecodePtr,
        entry: DestLabel,
        recompile: Option<(RecompileReason, RecompileTarget)>,
    ) {
        self.jit.bind_label(entry);
        let redo = self
            .inline_ctx
            .last()
            .expect("frameless redo outside an inline body")
            .redo
            .clone();
        if let Some((reason, target)) = recompile {
            // The conditional branches out of here land next to it: `redo`
            // is laid down in a later island (`inline_redo_trampoline`),
            // possibly beyond a `tbz`'s reach.
            let out = self.jit.label();
            if reason == RecompileReason::BecamePolymorphic {
                let poly_byte = pc.as_ptr() as u64 + OPCODE_SUB_BYTE as u64;
                monoasm_arm64!(&mut self.jit,
                    mov x9, (poly_byte);
                    ldrb w9, [x9];
                    tbz w9, #(OPCODE_SUB_POLY.trailing_zeros()), out;
                );
            }
            // Stamp the site for the recompile (`compile_binary` 2a); see
            // the x86 `gen_recompile_hook`.
            if let Some(bit) = reason.site_stamp() {
                // x9/x10 are lowering scratch; the bit is set-once, so an `add`
                // behind a `tbnz` is the `or` (`orr` has no immediate form here).
                let poly_byte = pc.as_ptr() as u64 + OPCODE_SUB_BYTE as u64;
                let stamped = self.jit.label();
                monoasm_arm64!(&mut self.jit,
                    mov x9, (poly_byte);
                    ldrb w10, [x9];
                    tbnz w10, #(bit.trailing_zeros()), stamped;
                    add w10, w10, #(bit as u32);
                    strb w10, [x9];
                stamped:
                );
            }
            self.emit_recompile_deopt(target, &out, None, reason);
            self.jit.bind_label(out);
        }
        monoasm_arm64!(&mut self.jit,
            b redo;
        );
    }

    /// The materializing side exit of a frameless callee
    /// (`LSideExitKind::Materialize`); the twin of the x86
    /// `Codegen::gen_frameless_materialize`, which documents the steps. The
    /// frame layout is the same on both arches (`doc/stack_frame.md`): the
    /// callee's window frame pointer is x29, `[x29 - 16]` its lfp slot,
    /// `[x29 - 8]` its prev cfp, `[x29]` the saved frame pointer, `[x29 + 8]`
    /// the return address (x30 of a real call), `[x29 + 16]` the call-site
    /// pc and `[x29 + 24]` the continuation word.
    fn a64_gen_frameless_materialize(
        &mut self,
        pc: BytecodePtr,
        wb: &WriteBack,
        entry: DestLabel,
        base: usize,
        chain: u32,
        recompile: Option<(RecompileReason, RecompileTarget)>,
        error: bool,
        #[cfg(feature = "deopt")] exit_id: u32,
    ) {
        self.jit.bind_label(entry);
        // From here on the frames are real ones: move x29 / x22 to the
        // callee's window (the body left them where they were,
        // `inline_frame_enter`), and address everything from there.
        let disp = set_fdisp(0);
        debug_assert_ne!(0, disp, "frameless materialize outside an inline body");
        self.inline_frame_shift(disp);
        self.a64_gen_write_back_for_deopt(wb, base);
        let cont_stub = self.jit.get_label_address(&self.chain_cont_stub).as_ptr() as u64;
        let levels: Vec<(i32, UsingFpr, ChainReplay, u64, bool, u64, Option<i32>)> = self
            .inline_ctx
            .iter()
            .rev()
            .map(|ctx| {
                (
                    ctx.delta,
                    ctx.using_fpr,
                    ctx.replay.clone(),
                    ctx.meta,
                    ctx.block,
                    ctx.block_handler,
                    ctx.lazy_home,
                )
            })
            .collect();
        assert!(!levels.is_empty(), "frameless materialize outside an inline body");
        let lfp = GP::R14.a64().0; // x22
        let mut total_delta = 0;
        for (i, (delta, using_fpr, replay, meta, block, block_handler, lazy_home)) in
            levels.into_iter().enumerate()
        {
            debug_assert!(replay.write_back_all().gp_is_empty());
            let site_pc = replay.pc().as_ptr() as u64;
            let cont_data = replay.cont_data();
            // A block whose window the yield site left without its home
            // (`InlineCtx::lazy_home`): the home's LFP as the outer, its
            // `self` as the block's.
            if block && let Some(up) = lazy_home {
                monoasm_arm64!(&mut self.jit,
                    mov x9, (up as i64 as u64);
                    add x9, x(lfp), x9;
                    stur x9, [x(lfp), #(-LFP_OUTER)];
                    ldur x10, [x9, #(-LFP_SELF)];
                    stur x10, [x(lfp), #(-LFP_SELF)];
                );
            }
            // LFP header: outer 0 (a block's outer is already in the window,
            // `InlineCtx::block`), meta, svar 0, the call site's block
            // (`InlineCtx::block_handler`).
            monoasm_arm64!(&mut self.jit,
                mov x10, (0u64);
                mov x9, (meta);
            );
            if !block {
                monoasm_arm64!(&mut self.jit,
                    stur x10, [x(lfp), #(-LFP_OUTER)];
                );
            }
            monoasm_arm64!(&mut self.jit,
                stur x9, [x(lfp), #(-LFP_META)];
                stur x10, [x(lfp), #(-LFP_SVAR)];
                mov x10, (block_handler);
                stur x10, [x(lfp), #(-LFP_BLOCK)];
                // Control frame: lfp, prev cfp (= the enclosing frame's x29 - 8).
                stur x(lfp), [x29, #(-(BP_CFP + CFP_LFP))];
                mov x9, ((delta - BP_CFP) as u64);
                add x9, x29, x9;
                stur x9, [x29, #(-BP_CFP)];
                // Continuation frame: saved frame pointer, return address,
                // call-site pc, continuation word.
                mov x9, (delta as u64);
                add x9, x29, x9;
                str x9, [x29];
                mov x9, (cont_stub);
                str x9, [x29, #(8)];
                mov x9, (site_pc);
                str x9, [x29, #(16)];
                mov x9, (cont_data);
                str x9, [x29, #(24)];
            );
            if i == 0 {
                monoasm_arm64!(&mut self.jit,
                    sub x9, x29, #(BP_CFP as u32);
                    str x9, [x19, #(EXECUTOR_CFP as u32)];
                );
            }
            self.inline_frame_unshift(delta);
            self.inline_fpr_restore(using_fpr);
            self.a64_gen_write_back_for_deopt(replay.write_back_all(), replay.base());
            total_delta += delta;
        }
        // An error exit is no deopt and has no registered exit (see the
        // x86 twin).
        #[cfg(any(feature = "deopt", feature = "profile"))]
        if !error {
            self.a64_call_log_deoptimize(
                pc,
                #[cfg(feature = "deopt")]
                exit_id,
            );
        }
        if chain != 0 {
            self.a64_call_chain_deopt(chain);
        }
        let cont = self.jit.label();
        if let Some((reason, target)) = recompile {
            if reason == RecompileReason::BecamePolymorphic {
                let poly_byte = pc.as_ptr() as u64 + OPCODE_SUB_BYTE as u64;
                monoasm_arm64!(&mut self.jit,
                    mov x9, (poly_byte);
                    ldrb w9, [x9];
                    tbz w9, #(OPCODE_SUB_POLY.trailing_zeros()), cont;
                );
            }
            // Stamp the site for the recompile (`compile_binary` 2a); see
            // the x86 `gen_recompile_hook`.
            if let Some(bit) = reason.site_stamp() {
                // x9/x10 are lowering scratch; the bit is set-once, so an `add`
                // behind a `tbnz` is the `or` (`orr` has no immediate form here).
                let poly_byte = pc.as_ptr() as u64 + OPCODE_SUB_BYTE as u64;
                let stamped = self.jit.label();
                monoasm_arm64!(&mut self.jit,
                    mov x9, (poly_byte);
                    ldrb w10, [x9];
                    tbnz w10, #(bit.trailing_zeros()), stamped;
                    add w10, w10, #(bit as u32);
                    strb w10, [x9];
                stamped:
                );
            }
            self.emit_recompile_deopt(target, &cont, None, reason);
        }
        self.jit.bind_label(cont);
        self.inline_frame_shift(total_delta);
        let pc0 = pc.as_ptr() as u64;
        monoasm_arm64!(&mut self.jit,
            mov x21, (pc0);
        );
        if error {
            let raise = self.entry_raise();
            self.a64_far_branch(&raise, false);
        } else {
            let fetch = self.vm_fetch();
            self.a64_far_branch(&fetch, false);
        }
        set_fdisp(disp);
    }

    /// `x(reg) <-` the LFP of the frame being emitted: x22, less the frame
    /// displacement inside a frameless body that left x22 alone (`fdisp`).
    pub(in crate::codegen) fn a64_lfp_into(&mut self, reg: u32) {
        debug_assert_ne!(reg, A64_LFP);
        let disp = fdisp() as u32;
        if disp == 0 {
            monoasm_arm64!(&mut self.jit, mov x(reg), x22;);
        } else if disp <= 4095 {
            monoasm_arm64!(&mut self.jit, sub x(reg), x22, #(disp););
        } else {
            monoasm_arm64!(&mut self.jit,
                mov x(reg), (disp as u64);
                sub x(reg), x22, x(reg);
            );
        }
    }

    /// Enter an inline callee's window, *delta* below the frame being
    /// emitted (`Codegen::gen_inline_call`): x29 / x22 stay where they
    /// are, and the body is emitted with the frame displacement grown by
    /// *delta* (`fdisp`), so every frame-relative access of it lands in
    /// the window.
    pub(in crate::codegen) fn inline_frame_enter(&mut self, delta: i32) {
        set_fdisp(fdisp() + delta);
    }

    /// Leave the window `inline_frame_enter` entered.
    pub(in crate::codegen) fn inline_frame_leave(&mut self, delta: i32) {
        set_fdisp(fdisp() - delta);
    }

    /// Move the frame pointer and the LFP down into an inline callee's
    /// window (for real: a materializing exit).
    pub(in crate::codegen) fn inline_frame_shift(&mut self, delta: i32) {
        let delta = delta as u32;
        if delta <= 4095 {
            monoasm_arm64!(&mut self.jit,
                sub x29, x29, #(delta);
                sub x22, x22, #(delta);
            );
        } else {
            monoasm_arm64!(&mut self.jit,
                mov x9, (delta as u64);
                sub x29, x29, x9;
                sub x22, x22, x9;
            );
        }
    }

    pub(in crate::codegen) fn inline_frame_unshift(&mut self, delta: i32) {
        let delta = delta as u32;
        if delta <= 4095 {
            monoasm_arm64!(&mut self.jit,
                add x29, x29, #(delta);
                add x22, x22, #(delta);
            );
        } else {
            monoasm_arm64!(&mut self.jit,
                mov x9, (delta as u64);
                add x29, x29, x9;
                add x22, x22, x9;
            );
        }
    }

    pub(in crate::codegen) fn inline_fpr_restore(&mut self, using_fpr: UsingFpr) {
        self.emit_fpr_restore(using_fpr, false);
    }

    /// The cold way out of an inline body: bring the caller's fprs back
    /// and take the caller's deopt (the frame registers never moved, see
    /// `inline_frame_enter`). aarch64 has no cold page: it goes into the
    /// next side-exit island (`a64_drain_side_exits`), which every way
    /// in already skips, where it needs nothing of the frame being
    /// emitted (the fprs are restored from sp).
    pub(in crate::codegen) fn inline_redo_trampoline(
        &mut self,
        redo: DestLabel,
        _delta: i32,
        using_fpr: UsingFpr,
        deopt: &DestLabel,
        _cont: &DestLabel,
    ) {
        self.pending_redo_trampolines
            .push((redo, using_fpr, deopt.clone()));
    }

    /// `LInst::InlineRet`: leave the inline callee's body for the
    /// continuation of the `InlineCall` running it.
    pub(in crate::codegen) fn emit_inline_ret(&mut self) {
        let done = self
            .inline_ctx
            .last()
            .expect("InlineRet outside an inline body")
            .done
            .clone();
        monoasm_arm64!(&mut self.jit, b done;);
    }

    /// Deopt handler: write all live Ruby values back to the LFP (so the frame
    /// is GC-consistent and the interpreter can resume), set PC, and jump to
    /// the VM fetch loop. Mirrors x86 `side_exit_with_label` (deopt path).
    fn a64_gen_deopt(
        &mut self,
        pc: BytecodePtr,
        wb: &WriteBack,
        entry: DestLabel,
        loop_jit_spill_bytes: usize,
        base: usize,
        chain: u32,
        #[cfg(feature = "deopt")] exit_id: u32,
    ) {
        self.jit.bind_label(entry);
        // Write back FIRST, while the loop sp-bump still keeps sp below the
        // spill region: the write-back boxes spilled floats with calls whose
        // callee prologues push below sp, and undoing the bump first would let
        // those pushes overwrite the spill slots being read (see the x86 twin
        // `side_exit_with_label`).
        self.a64_gen_write_back_for_deopt(wb, base);
        self.a64_undo_loop_rsp_bump(loop_jit_spill_bytes);
        // Same position as the x86 twin: after the write-back, with nothing
        // live in registers, and before the chain walk.
        #[cfg(any(feature = "deopt", feature = "profile"))]
        self.a64_call_log_deoptimize(
            pc,
            #[cfg(feature = "deopt")]
            exit_id,
        );
        // Chain escalation (`doc/chain_deopt.md` §5 step 4): convert this
        // compilation unit's `chain` suspended frames before this frame
        // resumes in the interpreter. After the write-back, so the frame is
        // fully homed in the LFP for the walk.
        if chain != 0 {
            self.a64_call_chain_deopt(chain);
        }
        let pc_ptr = pc.as_ptr() as u64;
        let fetch = self.vm_fetch();
        // PC == x21.
        monoasm_arm64!(&mut self.jit,
            mov x21, (pc_ptr);
        );
        self.a64_far_branch(&fetch, false);
    }

    /// `log_deoptimize(vm, globals, pc[, exit_id])`, which feeds the `deopt`
    /// log and the `profile` deopt table. x19 holds `&mut Executor` and x20
    /// `&mut Globals`.
    #[cfg(any(feature = "deopt", feature = "profile"))]
    fn a64_call_log_deoptimize(&mut self, pc: BytecodePtr, #[cfg(feature = "deopt")] exit_id: u32) {
        let f = crate::globals::log_deoptimize as *const () as u64;
        let pc_ptr = pc.as_ptr() as u64;
        monoasm_arm64!(&mut self.jit,
            mov x0, x19;
            mov x1, x20;
            mov x2, (pc_ptr);
        );
        #[cfg(feature = "deopt")]
        monoasm_arm64!(&mut self.jit,
            mov x3, (exit_id as u64);
        );
        monoasm_arm64!(&mut self.jit,
            str x30, [sp, #-16]!;              // save LR (16-aligned)
            mov x9, (f);
            blr x9;
            ldr x30, [sp], #16;                // restore LR
        );
    }

    /// `runtime::chain_deopt(vm, frames)` — the escalated-side-exit walk.
    /// x19 holds `&mut Executor`; `frames` (this compilation unit's frame
    /// count, a compile-time constant) goes in x1. LR is saved around the
    /// `blr` like every other runtime call emitted into a JIT body.
    fn a64_call_chain_deopt(&mut self, frames: u32) {
        let f = runtime::chain_deopt as *const () as u64;
        let frames = frames as u64;
        monoasm_arm64!(&mut self.jit,
            mov x0, x19;
            mov x1, (frames);
            str x30, [sp, #-16]!;              // save LR (16-aligned)
            mov x9, (f);
            blr x9;
            ldr x30, [sp], #16;                // restore LR
        );
    }

    /// Error handler: write back, set PC to *this* instruction, and jump to
    /// `entry_raise` (which calls `handle_error`).
    ///
    /// Unlike x86 — where `gen_handle_error` sets PC to the next instruction
    /// and `init`'s `raise:` subtracts 16 (one bytecode op) before calling
    /// `handle_error` — aarch64's `entry_raise` passes PC through unchanged
    /// (matching the VM raise ops, which leave PC at the current instruction).
    /// So point PC at the raising instruction itself; otherwise the
    /// exception-table lookup in `handle_error` is off by one and an in-frame
    /// `rescue` / `ensure` is skipped.
    fn a64_gen_handle_error(
        &mut self,
        pc: BytecodePtr,
        wb: &WriteBack,
        entry: DestLabel,
        loop_jit_spill_bytes: usize,
        base: usize,
        chain: u32,
    ) {
        self.jit.bind_label(entry);
        // Write back before undoing the bump — same spill-clobber reason as
        // `a64_gen_deopt` / the x86 `side_exit_with_label` (§39).
        self.a64_gen_write_back_for_deopt(wb, base);
        self.a64_undo_loop_rsp_bump(loop_jit_spill_bytes);
        // Chain escalation: the raise may be rescued *inside* this frame
        // (resuming it in the interpreter) or unwind through the suspended
        // callers — either way this unit's own frames must be converted
        // first (`doc/chain_deopt.md` §5 step 4 / §8.4). Frames below the
        // unit's root keep their compiled error handling, as they do for a
        // root-frame raise.
        if chain != 0 {
            self.a64_call_chain_deopt(chain);
        }
        let pc0 = pc.as_ptr() as u64;
        let raise = self.entry_raise();
        monoasm_arm64!(&mut self.jit,
            mov x21, (pc0);
        );
        self.a64_far_branch(&raise, false);
    }

    /// Write back live values to LFP slots for a side exit, r14(x22)-relative
    /// (the local frame may be on the heap after a call returns). Mirrors x86
    /// `gen_write_back_for_deopt`, including the elided objects'
    /// materialization, which runs last (see `a64_gen_virtual_materialize`).
    fn a64_gen_write_back_for_deopt(&mut self, wb: &WriteBack, base: usize) {
        // GP residents first: the fpr and literal stores below may use the
        // rax register as scratch.
        let lfp = GP::R14.a64().0; // x22
        for (reg, slot) in &wb.gp {
            let off = slot.0 as u32 * 8 + LFP_SELF as u32;
            self.a64_frame_store(reg.a64().0, lfp, off);
        }
        // Spill each live FP-pool register to its slot(s) as a boxed Float
        // Value, so the interpreter sees the up-to-date float after the deopt.
        for (fpr, slots) in &wb.fpr {
            for slot in slots {
                self.emit_fpr_to_stack(*fpr, *slot, base);
            }
        }
        for (v, slot) in &wb.literal {
            self.a64_store_imm_to_slot(v.id(), *slot, lfp);
        }
        for slot in &wb.void {
            self.a64_store_imm_to_slot(NIL_VALUE as u64, *slot, lfp);
        }
        // K1: materialize deferred `**kwrest` Hashes (each helper call
        // may allocate; every not-yet-written deferred slot still
        // physically holds the `nil` the caller stored, so the frame
        // stays GC-consistent throughout).
        for (dst, table) in wb.forward_kwrest.clone() {
            self.a64_gen_forward_kwrest_materialize(dst, &table);
        }
        // Elided allocations last of all (x86 `gen_virtual_materialize`):
        // the frame is fully homed, so GC-consistent across each call.
        for (dst, src) in wb.virtual_obj_entries().to_vec() {
            self.a64_gen_virtual_materialize(dst, src);
        }
    }

    /// Perform an elided allocation at a side exit (`WriteBack::virtual_obj`).
    /// Twin of x86 `gen_virtual_materialize`.
    fn a64_gen_virtual_materialize(&mut self, dst: SlotId, src: VirtualSrc) {
        let lfp = GP::R14.a64().0; // x22
        match src {
            VirtualSrc::Slots { src, len, .. } => {
                let f = runtime::create_array as *const () as u64;
                self.a64_addr_sub(0, lfp, conv(src) as u32);
                monoasm_arm64!(&mut self.jit,
                    mov x1, (len as u64);
                    str x30, [sp, #-16]!;      // save LR (16-aligned)
                    mov x9, (f);
                    blr x9;                    // x0 = create_array(ptr, len)
                    ldr x30, [sp], #16;        // restore LR
                );
            }
            // The elements are in the caller's frame, which has not
            // returned (this frame is still running), reached through the
            // frame pointer this frame saved or the window offset
            // (`a64_caller_slot_addr`). The caller spilled them before the
            // call, and its frame is on the control-frame chain, so the
            // allocation is GC-safe.
            VirtualSrc::CallerSlots { src, len, base } => {
                let f = runtime::create_array as *const () as u64;
                self.a64_caller_slot_addr(base, src, 0);
                monoasm_arm64!(&mut self.jit,
                    mov x1, (len as u64);
                    str x30, [sp, #-16]!;      // save LR (16-aligned)
                    mov x9, (f);
                    blr x9;                    // x0 = create_array(ptr, len)
                    ldr x30, [sp], #16;        // restore LR
                );
            }
            VirtualSrc::Literal(v) => {
                let f = Value::value_deep_copy as *const () as u64;
                monoasm_arm64!(&mut self.jit,
                    mov x0, (v.id());
                    str x30, [sp, #-16]!;      // save LR (16-aligned)
                    mov x9, (f);
                    blr x9;                    // x0 = deep copy
                    ldr x30, [sp], #16;        // restore LR
                );
            }
            VirtualSrc::Range {
                start,
                end,
                exclude_end,
            } => {
                let f = runtime::create_range as *const () as u64;
                self.a64_load_range_end(0, start);
                self.a64_load_range_end(1, end);
                monoasm_arm64!(&mut self.jit,
                    mov x2, (exclude_end as u64);
                    str x30, [sp, #-16]!;      // save LR (16-aligned)
                    mov x9, (f);
                    blr x9;                    // x0 = create_range(start, end, excl)
                    ldr x30, [sp], #16;        // restore LR
                );
            }
        }
        self.a64_frame_store(0, lfp, conv(dst) as u32);
    }

    /// `x(dst) <- the endpoint`: its constant, or the frame slot holding
    /// it (twin of x86 `load_range_end`).
    fn a64_load_range_end(&mut self, dst: u32, end: RangeEnd) {
        let lfp = GP::R14.a64().0; // x22
        match end {
            RangeEnd::Const(v) => {
                monoasm_arm64!(&mut self.jit, mov x(dst), (v.id()););
            }
            RangeEnd::Slot(slot) => self.a64_frame_load(dst, lfp, conv(slot) as u32),
        }
    }

    /// `x(addr) <- &slot`, *slot* addressed in the frame *base* names
    /// (twin of x86 `caller_slot_addr`). Uses x9 as scratch, so `addr`
    /// must not be x9.
    fn a64_caller_slot_addr(&mut self, base: SlotBase, slot: SlotId, addr: u32) {
        debug_assert_ne!(addr, 9);
        let lfp = GP::R14.a64().0; // x22
        match base {
            SlotBase::Own => self.a64_addr_sub(addr, lfp, conv(slot) as u32),
            // This frame established its own frame pointer, so the
            // caller's is the value saved at `[x29]`, and the caller's
            // slot is at `[caller_fp - rbp_local(slot)]`.
            SlotBase::SavedFp => {
                debug_assert_eq!(0, fdisp(), "a frameless body has no saved fp");
                monoasm_arm64!(&mut self.jit, ldr x9, [x29];);
                self.a64_addr_sub(addr, 9, rbp_local(slot) as u32);
            }
            // A frameless callee's lfp is the caller's shifted down by
            // `delta` (`inline_frame_shift`), so the caller's slot is
            // `delta` above.
            SlotBase::Window(delta) => {
                self.a64_addr_add(addr, lfp, (delta - conv(slot)) as u32);
            }
        }
    }

    /// Emit `addr <- base + off`; the `add` immediate caps a direct add at
    /// `off <= 4095`, above which the offset goes through `addr` first
    /// (so `addr` must differ from `base`).
    fn a64_addr_add(&mut self, addr: u32, base: u32, off: u32) {
        debug_assert_ne!(addr, base, "a64_addr_add: addr must differ from base");
        // `base + off` in the frame being emitted is `base + off - disp`
        // physically, which can go below `base`.
        let disp = a64_base_disp(base);
        if off < disp {
            let off = disp - off;
            if off <= 4095 {
                monoasm_arm64!(&mut self.jit, sub x(addr), x(base), #(off););
            } else {
                monoasm_arm64!(&mut self.jit,
                    mov x(addr), (off as u64);
                    sub x(addr), x(base), x(addr);
                );
            }
            return;
        }
        let off = off - disp;
        if off <= 4095 {
            monoasm_arm64!(&mut self.jit, add x(addr), x(base), #(off););
        } else {
            monoasm_arm64!(&mut self.jit,
                mov x(addr), (off as u64);
                add x(addr), x(base), x(addr);
            );
        }
    }

    /// Lay a `correct_rest_kw` table — (name, slot) pairs of `i32`,
    /// terminated by (0, 0) — down in the instruction stream, branched
    /// over, and return its label, so that the `adr` that takes its
    /// address always reaches it. A side-exit write-back is emitted before
    /// the unit's constant area exists, and that area sits behind the whole
    /// unit: a table put there would be past `adr`'s ±1 MiB reach from an
    /// exit early in a large unit (`a_kwrest_call_in_a_far_frame`, now that
    /// a `**kwrest` hand-over gives an ordinary callee's exits such a
    /// table). `emit_rest_kw` reads the resolved address of its table
    /// instead, which it can since the tables of the body are laid down
    /// first.
    fn a64_inline_rest_kw_table(&mut self, table: &[(IdentId, SlotId)]) -> DestLabel {
        let data = self.jit.label();
        let skip = self.jit.label();
        monoasm_arm64!(&mut self.jit, b skip;);
        self.jit.bind_label(data.clone());
        for (name, slot) in table {
            self.jit.emitl(name.get() as u32);
            self.jit.emitl(slot.0 as u32);
        }
        self.jit.emitl(0);
        self.jit.emitl(0);
        self.jit.bind_label(skip);
        data
    }

    /// K1: rebuild a deferred `**kwrest` Hash from the caller's kw slots
    /// for an interpreter resuming inside the trampoline frame. Twin of
    /// x86 `gen_forward_kwrest_materialize`: the caller `Lfp` handed to
    /// `correct_rest_kw` is derived from the caller frame pointer saved
    /// at `[x29]` (`lfp == fp - RBP_LOCAL_FRAME` in every JIT frame).
    fn a64_gen_forward_kwrest_materialize(&mut self, dst: SlotId, table: &[(IdentId, SlotId)]) {
        let lfp = GP::R14.a64().0; // x22
        let data = self.a64_inline_rest_kw_table(table);
        let f = runtime::correct_rest_kw as *const () as u64;
        debug_assert_eq!(0, fdisp(), "a frameless body has no saved fp");
        monoasm_arm64!(&mut self.jit,
            ldr x1, [x29];                     // caller fp
            mov x9, (RBP_LOCAL_FRAME as u64);
            sub x1, x1, x9;                    // caller lfp
            adr x0, data;                      // &table
            str x30, [sp, #-16]!;              // save LR
            mov x9, (f);
            blr x9;                            // x0 = kwrest Hash
            ldr x30, [sp], #16;                // restore LR
            mov x12, x0;
        );
        self.a64_frame_store(12, lfp, conv(dst) as u32);
    }

    pub(in crate::codegen) fn a64_gen_chain_replay_stub(
        &mut self,
        replay: &ChainReplay,
        cont_stub: CodePtr,
    ) -> CodePtr {
        let entry = self.jit.get_current_address();
        let wb = replay.write_back_all();
        let base = replay.base();
        let f64_to_val_addr = self.jit.get_label_address(&self.f64_to_val).as_ptr() as u64;
        // Park the three arguments where the helper calls cannot clobber
        // them, and keep LR.
        monoasm_arm64!(&mut self.jit,
            stp x23, x24, [sp, #-32]!;
            stp x25, x30, [sp, #16];
            mov x23, x0;                       // callee fp
            mov x24, x1;                       // caller fp
            mov x25, x2;                       // caller lfp
        );
        for (fpr, slots) in wb.fpr_entries() {
            if slots.is_empty() {
                continue;
            }
            match replay.fpr_save_index(*fpr) {
                Some(i) => {
                    let off = 32 + 8 * i as u32;
                    monoasm_arm64!(&mut self.jit, ldr d0, [x23, #(off)];);
                }
                None => {
                    let off = (base as u32) - 24 + 8 * ((fpr.0 - PHYS_FPR_POOL) as u32);
                    self.a64_addr_sub(9, 24, off);
                    monoasm_arm64!(&mut self.jit, ldr d0, [x9];);
                }
            }
            // Absolute call, not `bl f64_to_val`. This stub is emitted on
            // page 1 (see `register_chain_exit`) while the helper sits on
            // page 0, and the two are separately mapped: `BL` reaches
            // +/-128MB, so a label-relative branch between them is only
            // sometimes in range — it took a macOS arm64 run to fall out of
            // it ("B/BL displacement out of range"). Every other call in
            // this stub already goes through a register for the same
            // reason. x86-64's `call` has +/-2GB and does not care.
            monoasm_arm64!(&mut self.jit,
                mov x9, (f64_to_val_addr);
                blr x9;                        // x0 = Value(f64)
            );
            for slot in slots {
                self.a64_frame_store(0, 25, conv(*slot) as u32);
            }
        }
        for (v, slot) in wb.literal_entries() {
            monoasm_arm64!(&mut self.jit, mov x9, (v.id()););
            self.a64_frame_store(9, 25, conv(*slot) as u32);
        }
        for slot in wb.void_entries() {
            monoasm_arm64!(&mut self.jit, mov x9, (NIL_VALUE as u64););
            self.a64_frame_store(9, 25, conv(*slot) as u32);
        }
        debug_assert!(wb.gp_is_empty());
        // The elided objects this frame owes (`doc/escape_analysis.md` §6):
        // handed-over ones with elements in its caller's frame, and
        // templates. Here x24 is the frame's own bp, so its saved caller
        // fp is `[x24]` (what `a64_caller_slot_addr` reads at `[x29]`),
        // and x25 its lfp.
        for (dst, src) in wb.virtual_obj_entries() {
            match *src {
                VirtualSrc::CallerSlots { src, len, base } => {
                    let f = runtime::create_array as *const () as u64;
                    match base {
                        SlotBase::SavedFp => {
                            monoasm_arm64!(&mut self.jit, ldr x9, [x24];);
                            self.a64_addr_sub(0, 9, rbp_local(src) as u32);
                        }
                        SlotBase::Window(delta) => {
                            self.a64_addr_add(0, 25, (delta - conv(src)) as u32);
                        }
                        SlotBase::Own => unreachable!(),
                    }
                    monoasm_arm64!(&mut self.jit,
                        mov x1, (len as u64);
                        mov x9, (f);
                        blr x9;
                    );
                }
                // A literal handed over by the caller into a parameter.
                VirtualSrc::Literal(v) => {
                    let f = Value::value_deep_copy as *const () as u64;
                    monoasm_arm64!(&mut self.jit,
                        mov x0, (v.id());
                        mov x9, (f);
                        blr x9;
                    );
                }
                // A temporary's object never lives across a call, and a
                // Range is never handed over.
                VirtualSrc::Slots { .. } | VirtualSrc::Range { .. } => unreachable!(),
            }
            self.a64_frame_store(0, 25, conv(*dst) as u32);
        }
        for (dst, table) in wb.forward_kwrest_entries() {
            let data = self.a64_inline_rest_kw_table(table);
            let f = runtime::correct_rest_kw as *const () as u64;
            // Load the caller's fp into a scratch and subtract *out of* it:
            // `a64_addr_sub` materializes an offset over 4095 into `addr`,
            // so `addr` doubling as `base` would destroy the base before it
            // is read. The `virtual_obj` loop above has this right; this
            // one did not, and the debug assertion caught it on a macOS
            // arm64 run (`forwarded_struct_rest_native`).
            monoasm_arm64!(&mut self.jit, ldr x9, [x24];);
            self.a64_addr_sub(1, 9, RBP_LOCAL_FRAME as u32);
            monoasm_arm64!(&mut self.jit,
                adr x0, data;
                mov x9, (f);
                blr x9;
            );
            self.a64_frame_store(0, 25, conv(*dst) as u32);
        }
        // The two frame stores: the per-site continuation word into the
        // callee's cont-frame pad (CFP+32 == callee_fp - BP_CFP + 32), and
        // the callee's return address pointed at the shared VM stub.
        let cont = replay.cont_data();
        let pad_off = (32 - BP_CFP) as u32;
        let stub_addr = cont_stub.as_ptr() as u64;
        monoasm_arm64!(&mut self.jit,
            mov x9, (cont);
            str x9, [x23, #(pad_off)];
            mov x9, (stub_addr);
            str x9, [x23, #(8)];
            ldp x25, x30, [sp, #16];
            ldp x23, x24, [sp], #32;
            ret;
        );
        entry
    }

    /// `[sp - off] <- x9`. The callee frame is built at negative offsets from
    /// the current sp (mirrors x86 `[rsp - off]`).
    fn a64_store_x9_below_sp(&mut self, off: u32) {
        // Callers pass frame-field offsets (RSP_LOCAL_FRAME + LFP_*), all well
        // within the unscaled 9-bit range, so a single `stur` always suffices.
        debug_assert!(off <= 256, "store-below-sp offset out of stur range");
        monoasm_arm64!(&mut self.jit, stur x9, [sp, #(-(off as i32))];);
    }

    /// Lower `MethodRet`: an explicit `return` (possibly non-local). Set PC to
    /// *this* instruction, call `err_method_return(vm, globals, val)` with the
    /// value in rax, then jump to `entry_raise`.
    ///
    /// PC must point at the raising instruction (not the next one): aarch64's
    /// `entry_raise` passes PC straight to `handle_error` without the x86 `-16`
    /// fixup, so a `pc + 1` here would leave `handle_error`'s exception-table
    /// lookup off by one and skip the `ensure` body protecting the `return`.
    fn a64_method_ret(&mut self, pc: BytecodePtr, loop_jit_spill_bytes: usize) {
        let pc0 = pc.as_ptr() as u64;
        let f = runtime::err_method_return as *const () as u64;
        let raise = self.entry_raise();
        monoasm_arm64!(&mut self.jit,
            mov x21, (pc0);
            mov x2, x0;       // val (was in rax/x0)
            mov x0, x19;      // vm
            mov x1, x20;      // globals
            mov x9, (f);
            blr x9;
        );
        // Release the loop-JIT spill region before resuming the VM, like
        // every other exit that leaves through `entry_raise` (`emit_raise`,
        // retry/redo/ensure_end). After the `blr` — the runtime call may
        // push below sp, and undoing first would let those pushes overwrite
        // the spill slots (`a64_gen_deopt`'s ordering). `entry_raise`'s
        // no-handler path restores sp from x29 anyway; this matters for its
        // `goto` path, which resumes the VM with sp untouched.
        self.a64_undo_loop_rsp_bump(loop_jit_spill_bytes);
        self.a64_far_branch(&raise, false);
    }

    /// Lower `BlockBreak`: a `break` out of a block. Same shape as
    /// `a64_method_ret` (set PC, call the error builder with the break value in
    /// x0, jump to `entry_raise`) but through `err_block_break`, which unwinds
    /// to the block's defining method rather than the current frame's caller.
    ///
    /// As in `a64_method_ret`, PC points at *this* instruction (not `pc + 1`):
    /// aarch64's `entry_raise` hands PC to `handle_error` without the x86 `-16`
    /// fixup, so storing `pc` (the value x86 reaches via `pc + 1` then `-16`)
    /// keeps the exception-table lookup aligned with the raising instruction.
    fn a64_block_break(&mut self, pc: BytecodePtr, loop_jit_spill_bytes: usize) {
        let pc0 = pc.as_ptr() as u64;
        let f = runtime::err_block_break as *const () as u64;
        let raise = self.entry_raise();
        monoasm_arm64!(&mut self.jit,
            mov x21, (pc0);
            mov x2, x0;       // val (was in rax/x0)
            mov x0, x19;      // vm
            mov x1, x20;      // globals
            mov x9, (f);
            blr x9;
        );
        // Same ordering as `a64_method_ret`: undo after the runtime call,
        // before `b raise`.
        self.a64_undo_loop_rsp_bump(loop_jit_spill_bytes);
        self.a64_far_branch(&raise, false);
    }

    /// `[lfp - slot*8 - LFP_SELF] <- imm` via a scratch register (x9/x10).
    fn a64_store_imm_to_slot(&mut self, imm: u64, slot: SlotId, lfp: u32) {
        let off = slot.0 as u32 * 8 + LFP_SELF as u32;
        monoasm_arm64!(&mut self.jit, mov x9, (imm););
        self.a64_frame_store(9, lfp, off);
    }

    // ---- spill-aware FP-register access -----------------------------------
    // The FP register allocator keeps unboxed floats in the pool D2-D15
    // (`PHYS_FPR_POOL` = 14 ⇒ `FPRegLoc::Xmm(2..=15)`); when it needs more live
    // floats than that, the overflow spills to frame slots
    // (`FPRegLoc::Spill(off)` ⇒ `[x29-off]`, mirroring x86's `[rbp-off]`).
    // D0/D1 are reserved scratch and never alias a pool register, so they carry
    // spilled operands during an op. The common (pool-resident) case emits
    // exactly the same code as before — `read`/`wtmp` return the pool register
    // and emit nothing, `commit` is a no-op.
    //
    // Pool save/restore invariant: D2-D7 are AAPCS64 caller-saved, D8-D15
    // callee-saved, so the Rust↔JIT boundary (the invoker prologue/epilogue and
    // the fiber-switch `a64_{push,pop}_callee_save`) preserves D8-D15 for the
    // Rust caller. Within the JIT world the whole pool is treated as
    // caller-saved — `FprSave`/`FprRestore` spill the live subset around any
    // clobbering call (a JIT→JIT `blr` clobbers D2-D15; a C-call's Rust callee
    // preserves D8-D15 but the spill is harmless), and `f64_to_val`'s heap path
    // saves D2-D7 while relying on `float_heap` to preserve D8-D15.

    /// Place `src`'s value into physical D-register `dreg` unconditionally
    /// (`fmov` for a pool register, a frame load for a spill slot).
    fn a64_fpr_load(&mut self, src: FPReg, dreg: u32, base: usize) {
        match PhysMap::new(base).resolve(src) {
            FPRegLoc::Xmm(p) => {
                if p as u32 != dreg {
                    monoasm_arm64!(&mut self.jit, fmov d(dreg), d(p as u32););
                }
            }
            FPRegLoc::Spill(off) => monoasm_arm64!(&mut self.jit,
                mov x10, (off as i64 as u64);
                sub x10, x29, x10;
                ldr d(dreg), [x10];
            ),
        }
    }

    /// Spill an FP-pool register to `slot` as a boxed Float `Value` (via
    /// `f64_to_val`), r14(x22)-relative. Shared by the `FprToStack` LIR op and
    /// the deopt write-back.
    fn emit_fpr_to_stack(&mut self, src: FPReg, slot: SlotId, base: usize) {
        let lfp = GP::R14.a64().0;
        let f64_to_val = self.f64_to_val.clone();
        let off = slot.0 as u32 * 8 + LFP_SELF as u32;
        self.a64_fpr_load(src, 0, base); // value -> d0 (pool fmov or spill load)
        self.a64_far_branch(&f64_to_val, true); // x0 = Value(f64)
        self.a64_frame_store(0, lfp, off);
    }

    /// Store physical D-register `dreg` into `dst` unconditionally (`fmov` for a
    /// pool register, a frame store for a spill slot).
    fn a64_fpr_save(&mut self, dst: FPReg, dreg: u32, base: usize) {
        match PhysMap::new(base).resolve(dst) {
            FPRegLoc::Xmm(p) => {
                if p as u32 != dreg {
                    monoasm_arm64!(&mut self.jit, fmov d(p as u32), d(dreg););
                }
            }
            FPRegLoc::Spill(off) => monoasm_arm64!(&mut self.jit,
                mov x10, (off as i64 as u64);
                sub x10, x29, x10;
                str d(dreg), [x10];
            ),
        }
    }

    /// Register holding `src`'s value, ready to read: its pool register if
    /// resident (no code emitted), otherwise the spill loaded into scratch
    /// `dreg`.
    /// Materialize the constant `f` in scratch `d<dreg>` (through x9).
    fn a64_f64_to_scratch(&mut self, f: f64, dreg: u32) {
        let bits = f.to_bits();
        monoasm_arm64!(&mut self.jit,
            mov x9, (bits);
            fmov d(dreg), x9;
        );
    }

    fn a64_fpr_read(&mut self, src: FPReg, dreg: u32, base: usize) -> u32 {
        match PhysMap::new(base).resolve(src) {
            FPRegLoc::Xmm(p) => p as u32,
            FPRegLoc::Spill(_) => {
                self.a64_fpr_load(src, dreg, base);
                dreg
            }
        }
    }

    /// Register to write `dst` into: its pool register if resident, else scratch
    /// `dreg` (the caller must follow with `a64_fpr_commit`). Emits nothing.
    fn a64_fpr_wtmp(&self, dst: FPReg, dreg: u32, base: usize) -> u32 {
        match PhysMap::new(base).resolve(dst) {
            FPRegLoc::Xmm(p) => p as u32,
            FPRegLoc::Spill(_) => dreg,
        }
    }

    /// Flush scratch `dreg` back to `dst`'s spill slot; a no-op when `dst` is
    /// pool-resident (the op already wrote its pool register in place).
    fn a64_fpr_commit(&mut self, dst: FPReg, dreg: u32, base: usize) {
        if let FPRegLoc::Spill(_) = PhysMap::new(base).resolve(dst) {
            self.a64_fpr_save(dst, dreg, base);
        }
    }

    // ---- emission primitives (aarch64) ------------------------------------
    // Tiny arch-specific helpers the arch-neutral `compile_asmir` dispatcher
    // calls. The x86 twins live in `compile.rs`. Slot `s` lives at
    // `[lfp(x22) - s*8 - LFP_SELF]` (same addressing as the VM's `a64_op_ret`).

    /// Trap for statically-unreachable code: call the panicking helper.
    pub(in crate::codegen::jitgen) fn emit_unreachable(&mut self) {
        let f = unreachable as *const () as u64;
        monoasm_arm64!(&mut self.jit,
            mov x9, (f);
            blr x9;
        );
    }

    ///
    /// Per-arch (aarch64) LIR encoder seam (Phase-1 Stage 2).
    ///
    /// Lower one already-register-allocated `LInst` to machine code via
    /// `monoasm_arm64!`, emitting byte-identical output to the hand-written
    /// `emit_*` primitive it replaces (and legalizing immediates/displacements
    /// through scratch x9/x10 as the migrated families grow). Only the migrated
    /// families are implemented; the rest `todo!()` until ported. See
    /// `doc/lir.md`.
    ///
    pub(in crate::codegen::jitgen) fn encode_linst(&mut self, inst: LInst) {
        match inst {
            // dst <- src (elided when the physical registers coincide)
            LInst::Mov { dst, src } => {
                let (s, d) = (src.phys().a64().0, dst.phys().a64().0);
                if s != d {
                    monoasm_arm64!(&mut self.jit, mov x(d), x(s););
                }
            }
            // dst <- imm (monoasm_arm64! expands a 64-bit immediate to the
            // movz/movk sequence as needed)
            LInst::LoadImm { dst, imm } => {
                let d = dst.phys().a64().0;
                monoasm_arm64!(&mut self.jit, mov x(d), (imm););
            }
            // dst <- [lfp - slot]. `a64_frame_load` legalizes the (negative)
            // frame displacement: it folds small offsets into `ldur` and
            // materializes large ones through scratch x10.
            LInst::Load {
                dst,
                mem: LMem::Slot(slot) | LMem::LfpSlot(slot),
            } => {
                let lfp = GP::R14.a64().0;
                let off = slot.0 as u32 * 8 + LFP_SELF as u32;
                self.a64_frame_load(a64_lreg(dst), lfp, off);
            }
            // dst <- [base + disp] (object field). `a64_field_load` legalizes
            // the (positive) displacement: scaled ldr immediate, else scratch
            // x10 materialization.
            LInst::Load {
                dst,
                mem: LMem::Field { base, disp },
            } => {
                self.a64_field_load(a64_lreg(dst), a64_lreg(base), disp as u32);
            }
            // dst <- bool([base + disp]): 32-bit raw-bool field → Ruby bool Value.
            // `lsl` clears the low 3 bits, so `add #FALSE_VALUE` == `orr`.
            LInst::BoolFieldToReg { dst, base, disp } => {
                let (d, b) = (dst.a64().0, base.a64().0);
                monoasm_arm64!(&mut self.jit,
                    ldr w(d), [x(b), #(disp as u32)];
                    lsl x(d), x(d), #3;
                    add x(d), x(d), #(FALSE_VALUE);
                );
            }
            // dst <- fixnum(Array#size): inline-or-heap length, fixnum-tagged.
            // `lsl` clears bit 0, so `add #1` == `orr #1`. Scratch x9 holds heap_len.
            LInst::ArrayLenFixnum { dst, base } => {
                let (d, b) = (dst.a64().0, base.a64().0);
                monoasm_arm64!(&mut self.jit,
                    ldr x(d), [x(b), #(RVALUE_OFFSET_ARY_CAPA as u32)];
                    ldr x9, [x(b), #(RVALUE_OFFSET_HEAP_LEN as u32)];
                    cmp x(d), #(ARRAY_INLINE_CAPA as u32);
                    csel x(d), x9, x(d), gt;
                    lsl x(d), x(d), #1;
                    add x(d), x(d), #1;
                );
            }
            // dst <- fixnum(String#bytesize): inline-or-heap byte length, tagged.
            LInst::StringLenFixnum { dst, base } => {
                let (d, b) = (dst.a64().0, base.a64().0);
                monoasm_arm64!(&mut self.jit,
                    ldr x(d), [x(b), #(RVALUE_OFFSET_ARY_CAPA as u32)];
                    ldr x9, [x(b), #(RVALUE_OFFSET_HEAP_LEN as u32)];
                    cmp x(d), #(STRING_INLINE_CAP as u32);
                    csel x(d), x9, x(d), gt;
                    lsl x(d), x(d), #1;
                    add x(d), x(d), #1;
                );
            }
            // dst <- (src == nil) ? true : false (Ruby bool). x3(Rsi) scratch.
            LInst::IsNilToBool { dst, src } => {
                let (d, s, sc) = (dst.a64().0, src.a64().0, GP::Rsi.a64().0);
                monoasm_arm64!(&mut self.jit,
                    mov  x(d), #(FALSE_VALUE);
                    mov  x(sc), #(TRUE_VALUE);
                    cmp  x(s), #(NIL_VALUE);
                    csel x(d), x(sc), x(d), eq;
                );
            }
            // dst <- (!src) ? true : false (Ruby bool). Destroys src; x9/x3 scratch.
            LInst::NotToBool { dst, src } => {
                let (d, s, sc) = (dst.a64().0, src.a64().0, GP::Rsi.a64().0);
                monoasm_arm64!(&mut self.jit,
                    mov  x9, #(0x10);
                    orr  x(s), x(s), x9;
                    mov  x(d), #(TRUE_VALUE);
                    mov  x(sc), #(FALSE_VALUE);
                    cmp  x(s), #(FALSE_VALUE);
                    csel x(d), x(d), x(sc), eq;
                );
            }
            // dst <- lhs <kind> !!rhs, lhs a Ruby bool. Destroys rhs;
            // dst, lhs, rhs distinct. x9 scratch.
            LInst::BoolBinOp { kind, dst, lhs, rhs } => {
                let (d, l, r) = (dst.a64().0, lhs.a64().0, rhs.a64().0);
                // nil / false are the only words with `w | 0x10 == 0x14`.
                monoasm_arm64!(&mut self.jit,
                    mov  x9, #(0x10);
                    orr  x(r), x(r), x9;
                    mov  x(d), #(FALSE_VALUE);
                    mov  x9, #(TRUE_VALUE);
                    cmp  x(r), #(FALSE_VALUE);
                    csel x(r), x(d), x9, eq;
                );
                match kind {
                    BinOpK::BitAnd => monoasm_arm64!(&mut self.jit, and x(d), x(l), x(r); ),
                    BinOpK::BitOr => monoasm_arm64!(&mut self.jit, orr x(d), x(l), x(r); ),
                    BinOpK::BitXor => monoasm_arm64!(&mut self.jit,
                        eor x(d), x(l), x(r);
                        mov x9, #(FALSE_VALUE);
                        orr x(d), x(d), x9;
                    ),
                    _ => unreachable!("BoolBinOp {kind:?}"),
                }
            }
            // Math.sqrt: fcmp vs 0.0; NaN (unordered, Vs) -> sqrt, negative (Mi) -> deopt.
            LInst::MathSqrt {
                fsrc,
                fret,
                deopt,
                base,
            } => {
                self.a64_fpr_into_d0(fsrc, base);
                let do_sqrt = self.jit.label();
                monoasm_arm64!(&mut self.jit, fcmp d0, #0.0;);
                self.jit.bcond_label(monoasm::Cond::Vs, &do_sqrt);
                self.jit.bcond_label(monoasm::Cond::Mi, &deopt);
                self.jit.bind_label(do_sqrt);
                if let Some(fret) = fret {
                    monoasm_arm64!(&mut self.jit, fsqrt d0, d0;);
                    self.a64_d0_into_fpr(fret, base);
                }
            }
            // Integer#succ: tagged +1 (= +2), deopt on signed overflow.
            LInst::IntegerSucc { reg, deopt } => {
                let r = reg.a64().0;
                monoasm_arm64!(&mut self.jit, adds x(r), x(r), #(2u32););
                self.jit.bcond_label(monoasm::Cond::Vs, &deopt);
            }
            // Kernel#block_given? / defined?(yield): walk to the frame `yield` would read its
            // block from, then report whether its block slot is set &
            // non-nil. That is the *end* of the outer chain — mirroring
            // `Lfp::yield_home`: unlike `Lfp::outermost` there is NO stop at
            // a `proc_method` (define_method body) boundary; yield keeps
            // block semantics there and ignores the call-site block (CRuby).
            LInst::BlockGiven { dst, given, none } => {
                let (d, rdi) = (dst.a64().0, GP::Rdi.a64().0);
                let exit = self.jit.label();
                let walk = self.jit.label();
                let found = self.jit.label();
                self.a64_lfp_into(rdi); // rdi = current LFP
                monoasm_arm64!(&mut self.jit,
                walk:
                    ldr x9, [x(rdi)];                // outer LFP (LFP_OUTER == 0)
                    cbz x9, found;                   // no outer -> rdi is the home
                    mov x(rdi), x9;
                    b walk;
                found:
                    mov x(d), (none.id());
                    sub x9, x(rdi), #(LFP_BLOCK as u32);
                    ldr x(rdi), [x9];
                    cbz x(rdi), exit;
                    cmp x(rdi), #(NIL_VALUE);
                );
                self.jit.bcond_label(monoasm::Cond::Eq, &exit);
                monoasm_arm64!(&mut self.jit, mov x(d), (given.id()););
                self.jit.bind_label(exit);
            }
            // [lfp - slot] <- src (legalized like `Load`).
            // aarch64 already addresses every slot via the LFP, so `Slot` and
            // `LfpSlot` lower identically here (the distinction only matters on
            // x86, where ordinary `Slot` is rbp-relative).
            LInst::Store {
                src,
                mem: LMem::Slot(slot) | LMem::LfpSlot(slot),
            } => {
                let lfp = GP::R14.a64().0;
                let off = slot.0 as u32 * 8 + LFP_SELF as u32;
                self.a64_frame_store(src.a64().0, lfp, off);
            }
            // [base + disp] <- src (object field; `a64_field_store` legalizes
            // the positive displacement).
            LInst::Store {
                src,
                mem: LMem::Field { base, disp },
            } => {
                self.a64_field_store(src.a64().0, a64_lreg(base), disp as u32);
            }
            // [rsp + (disp - RSP_LOCAL_FRAME)] <- src (callee-frame arg slot).
            // `a64_rsp_slot_addr` forms the address in scratch x10.
            LInst::Store {
                src,
                mem: LMem::RspRel { disp },
            } => {
                self.a64_rsp_slot_addr(disp, 10);
                let s = src.a64().0;
                monoasm_arm64!(&mut self.jit, str x(s), [x10];);
            }
            // [lfp - slot] <- imm. aarch64 has no store-immediate, so the
            // immediate is staged through scratch x9 (no allocated GP clobbered),
            // then stored via the legalizing `a64_frame_store`.
            LInst::StoreImm {
                imm,
                mem: LMem::Slot(slot),
            } => {
                let lfp = GP::R14.a64().0;
                let off = slot.0 as u32 * 8 + LFP_SELF as u32;
                monoasm_arm64!(&mut self.jit, mov x9, (imm););
                self.a64_frame_store(9, lfp, off);
            }
            // [rsp + (disp - RSP_LOCAL_FRAME)] <- imm (callee-frame arg slot):
            // address in x10, immediate staged through x9.
            LInst::StoreImm {
                imm,
                mem: LMem::RspRel { disp },
            } => {
                self.a64_rsp_slot_addr(disp, 10);
                monoasm_arm64!(&mut self.jit, mov x9, (imm); str x9, [x10];);
            }
            // dst <op>= imm (in-place register/immediate ALU; the only Alu
            // shape produced so far, from RegAdd/RegSub). The immediate is
            // staged through scratch x9; SP (reg 31 == XZR in the
            // shifted-register form) is updated via x10. No-op when imm == 0.
            LInst::Alu {
                op,
                dst,
                lhs,
                rhs: LOperand::Imm(i),
            } if dst == lhs => {
                if i != 0 {
                    let d = dst.phys().a64().0;
                    let imm = i as u64;
                    match (op, dst.phys() == GP::Rsp) {
                        (LAluOp::Add, false) => {
                            monoasm_arm64!(&mut self.jit, mov x9, (imm); add x(d), x(d), x9;)
                        }
                        (LAluOp::Add, true) => monoasm_arm64!(&mut self.jit,
                            mov x9, (imm); mov x10, sp; add x10, x10, x9; mov sp, x10;
                        ),
                        (LAluOp::Sub, false) => {
                            monoasm_arm64!(&mut self.jit, mov x9, (imm); sub x(d), x(d), x9;)
                        }
                        (LAluOp::Sub, true) => monoasm_arm64!(&mut self.jit,
                            mov x9, (imm); mov x10, sp; sub x10, x10, x9; mov sp, x10;
                        ),
                        _ => todo!(
                            "LIR encode (aarch64): Alu {op:?} imm not yet migrated (Phase-1 Stage > 2-C)"
                        ),
                    }
                }
            }
            // Set flags from `lhs - rhs`. An `Imm` (the operand's raw tagged-
            // fixnum bits) is staged through scratch x9, matching
            // `a64_cmp_integer`.
            LInst::Cmp { lhs, rhs } => {
                let l = lhs.phys().a64().0;
                match rhs {
                    LOperand::Reg(r) => {
                        let r = r.phys().a64().0;
                        monoasm_arm64!(&mut self.jit, cmp x(l), x(r););
                    }
                    LOperand::Imm(i) => {
                        let imm = i as u64;
                        monoasm_arm64!(&mut self.jit, mov x9, (imm); cmp x(l), x9;);
                    }
                }
            }
            // Conditional branch on the preceding `Cmp` (mirrors
            // `bcond_label(a64_cond_for_cmp(..), dest)`; the BrKind inversion is
            // folded into `cond` by the builder).
            // Unconditional branch (a dispatch arm funnelling into its merge).
            LInst::Br(target) => {
                monoasm_arm64!(&mut self.jit, b target;);
            }
            LInst::CondBr { cond, target } => {
                let c = match cond {
                    LCond::Eq => monoasm::Cond::Eq,
                    LCond::Ne => monoasm::Cond::Ne,
                    LCond::Lt => monoasm::Cond::Lt,
                    LCond::Le => monoasm::Cond::Le,
                    LCond::Gt => monoasm::Cond::Gt,
                    LCond::Ge => monoasm::Cond::Ge,
                };
                self.a64_bcond_bb(c, &target);
            }
            LInst::TestBit { reg, bit } => {
                let r = reg.a64().0;
                let mask = 1u64 << bit;
                monoasm_arm64!(&mut self.jit,
                    mov x10, (mask);
                    tst x(r), x10;
                );
            }
            // Ruby-truthiness branch: `orr 0x10` folds nil(0x04)/false(0x14) to
            // FALSE_VALUE; truthy (!= FALSE) takes Ne, falsy takes Eq.
            LInst::BranchTruthy { negate, target } => {
                let rax = GP::Rax.a64().0;
                monoasm_arm64!(&mut self.jit,
                    mov x10, (0x10);
                    orr x(rax), x(rax), x10;
                    cmp x(rax), #(FALSE_VALUE as u32);
                );
                let cond = if negate {
                    monoasm::Cond::Eq
                } else {
                    monoasm::Cond::Ne
                };
                self.a64_bcond_bb(cond, &target);
            }
            LInst::BranchIfNil { target } => {
                let rax = GP::Rax.a64().0;
                monoasm_arm64!(&mut self.jit, cmp x(rax), #(NIL_VALUE as u32););
                self.a64_bcond_bb(monoasm::Cond::Eq, &target);
            }
            LInst::BranchIfNonzero { target } => {
                let rax = GP::Rax.a64().0;
                if self.far_branch_mode {
                    let skip = self.jit.label();
                    monoasm_arm64!(&mut self.jit,
                        cbz x(rax), skip;
                        b target;
                    );
                    self.jit.bind_label(skip);
                } else {
                    monoasm_arm64!(&mut self.jit, cbnz x(rax), target;);
                }
            }
            // GC write barrier (aarch64 takes the parent register explicitly).
            LInst::IvarTyCheck {
                src,
                ivarid,
                expect,
                state,
                recheck,
            } => {
                self.emit_ivar_ty_check(src, ivarid, expect, state, recheck);
            }
            LInst::IvarUnset {
                reg,
                ivarid,
                self_obj,
                deopt,
            } => {
                self.emit_ivar_unset(reg, ivarid, self_obj, &deopt);
            }
            LInst::WriteBarrier { parent, value } => {
                self.emit_write_barrier(parent, value);
            }
            // reg <- nil if reg == 0 (aarch64: branchless csel).
            LInst::NilIfZero { reg } => {
                let r = reg.a64().0;
                monoasm_arm64!(&mut self.jit,
                    mov x9, (NIL_VALUE);
                    cmp x(r), #(0u32);
                    csel x(r), x(r), x9, ne;
                );
            }
            // Class guard: deopt unless `reg`'s runtime class matches.
            LInst::GuardClass { reg, class, deopt } => {
                self.a64_guard_class(reg, class, &deopt);
            }
            // Dispatch arm: the miss is the next arm, not a side exit. aarch64
            // has no `jit_class_guard_fail` stub (the profile table is fed by
            // the x86 dispatch stub only), so guards and arms lower alike
            // here — the ops stay distinct so the distinction survives if
            // aarch64 grows the recorder.
            LInst::BrClassNe { reg, class, target } => {
                if self.far_branch_mode {
                    // `a64_guard_class` may reference its fail label with a
                    // `tbz` (Test14, ±32 KiB); in a far frame route the miss
                    // through a local veneer.
                    let miss = self.jit.label();
                    let hit = self.jit.label();
                    self.a64_guard_class(reg, class, &miss);
                    monoasm_arm64!(&mut self.jit, b hit;);
                    self.jit.bind_label(miss);
                    monoasm_arm64!(&mut self.jit, b target;);
                    self.jit.bind_label(hit);
                } else {
                    self.a64_guard_class(reg, class, &target);
                }
            }
            // Class-set guard: membership chain built from the single-class
            // guard — each class's check falls through on match (branch to
            // ok) and moves to the next candidate on mismatch; the last
            // candidate's mismatch is the real deopt.
            // Same membership chain as `GuardClassIn`, with the last
            // candidate's miss going to the next arm instead of a side exit.
            LInst::BrClassNotIn {
                reg,
                classes,
                target,
            } => {
                let ok = self.jit.label();
                let len = classes.len();
                for (i, class) in classes.iter().enumerate() {
                    if i + 1 < len {
                        let next = self.jit.label();
                        self.a64_guard_class(reg, *class, &next);
                        monoasm_arm64!(&mut self.jit,
                            b ok;
                        );
                        self.jit.bind_label(next);
                    } else if self.far_branch_mode {
                        // See `BrClassNe`: veneer the far miss.
                        let miss = self.jit.label();
                        self.a64_guard_class(reg, *class, &miss);
                        monoasm_arm64!(&mut self.jit, b ok;);
                        self.jit.bind_label(miss);
                        monoasm_arm64!(&mut self.jit, b target;);
                    } else {
                        self.a64_guard_class(reg, *class, &target);
                    }
                }
                self.jit.bind_label(ok);
            }
            LInst::GuardClassIn {
                reg,
                classes,
                deopt,
            } => {
                let ok = self.jit.label();
                let len = classes.len();
                for (i, class) in classes.iter().enumerate() {
                    if i + 1 < len {
                        let next = self.jit.label();
                        self.a64_guard_class(reg, *class, &next);
                        monoasm_arm64!(&mut self.jit,
                            b ok;
                        );
                        self.jit.bind_label(next);
                    } else {
                        self.a64_guard_class(reg, *class, &deopt);
                    }
                }
                self.jit.bind_label(ok);
            }
            // Type guard: deopt unless `reg` is an Array (immediate check, then
            // the RValue.ty byte).
            LInst::GuardArrayTy { reg, deopt } => {
                let r = reg.a64().0;
                monoasm_arm64!(&mut self.jit,
                    mov x9, (0b111);
                    and x9, x(r), x9;
                    cbnz x9, deopt;                              // immediate -> deopt
                    ldrb w9, [x(r), #(RVALUE_OFFSET_TY as u32)]; // RValue.ty (u8)
                    cmp x9, #(ObjTy::ARRAY.get() as u32);
                );
                self.jit.bcond_label(monoasm::Cond::Ne, &deopt);
            }
            // Deopt if the receiver (rdi) is frozen.
            // The `GuardClassIn` chain with a boolean in x0 instead of a side
            // exit; see `AsmInst::ClassInToBool` and the x86 lowering. Every
            // branch is local, so no far-branch veneer is needed.
            LInst::ClassInToBool { reg, classes } => {
                let rax = GP::Rax.a64().0;
                assert!(reg.a64().0 != rax);
                let hit = self.jit.label();
                let exit = self.jit.label();
                for class in classes.iter() {
                    let next = self.jit.label();
                    self.a64_guard_class(reg, *class, &next);
                    monoasm_arm64!(&mut self.jit,
                        b hit;
                    );
                    self.jit.bind_label(next);
                }
                monoasm_arm64!(&mut self.jit,
                    mov x(rax), #(FALSE_VALUE);
                    b exit;
                );
                self.jit.bind_label(hit);
                monoasm_arm64!(&mut self.jit,
                    mov x(rax), #(TRUE_VALUE);
                );
                self.jit.bind_label(exit);
            }
            // Inline `Module#===`: see `AsmInst::KindOfConst` and the x86
            // `kind_of_const`, whose layout this follows. The answer is
            // the Z flag at `exit` (set: it is one). x9 = class id /
            // scratch, x10 = target class id, x11 = display or class
            // object pointer.
            LInst::KindOfConst {
                reg,
                class,
                imm,
                depth,
                exact,
                flags,
            } => {
                assert!(!exact || depth.is_some());
                let r = reg.a64().0;
                let rax = GP::Rax.a64().0;
                assert!(r != rax && r != 9 && r != 10 && r != 11);
                let heap = self.jit.label();
                let hit = self.jit.label();
                let miss = self.jit.label();
                let exit = self.jit.label();
                monoasm_arm64!(&mut self.jit,
                    mov x9, (0b111);
                    and x9, x(r), x9;
                );
                if imm.uniform_from(0) == Some(false) {
                    // An immediate: not zero, so the flags say "is not".
                    monoasm_arm64!(&mut self.jit,
                        cmp x9, #(0);
                    );
                    self.jit.bcond_label(monoasm::Cond::Ne, &exit);
                } else {
                    monoasm_arm64!(&mut self.jit,
                        cbz x9, heap;                      // heap object
                    );
                    for i in 0..ImmediateIsA::CLASSES.len() {
                        if let Some(answer) = imm.uniform_from(i) {
                            let dest = if answer { &hit } else { &miss };
                            monoasm_arm64!(&mut self.jit, b dest; );
                            break;
                        }
                        let dest = if imm.get(i) { &hit } else { &miss };
                        match i {
                            0 => monoasm_arm64!(&mut self.jit,
                                tbnz x(r), #(0), dest;     // fixnum
                            ),
                            1 => monoasm_arm64!(&mut self.jit,
                                tbnz x(r), #(1), dest;     // flonum
                            ),
                            2 => {
                                monoasm_arm64!(&mut self.jit,
                                    mov x9, (0xff);
                                    and x9, x(r), x9;
                                    cmp x9, #(TAG_SYMBOL as u32);
                                );
                                self.jit.bcond_label(monoasm::Cond::Eq, dest);
                            }
                            3 => {
                                monoasm_arm64!(&mut self.jit,
                                    cmp x(r), #(NIL_VALUE as u32);
                                );
                                self.jit.bcond_label(monoasm::Cond::Eq, dest);
                            }
                            4 => {
                                monoasm_arm64!(&mut self.jit,
                                    cmp x(r), #(TRUE_VALUE as u32);
                                );
                                self.jit.bcond_label(monoasm::Cond::Eq, dest);
                            }
                            _ => unreachable!(),
                        }
                    }
                    // x20 is `&Globals`: never zero.
                    monoasm_arm64!(&mut self.jit,
                    hit:
                        cmp x9, x9;
                        b exit;
                    miss:
                        cmp x20, #(0);
                        b exit;
                    );
                }
                monoasm_arm64!(&mut self.jit,
                heap:
                    ldr w9, [x(r), #(RVALUE_OFFSET_CLASS as u32)];  // class id
                    mov x10, (class.u32() as u64);
                );
                match depth {
                    Some(depth) => {
                        monoasm_arm64!(&mut self.jit,
                            mov x11, (GLOBALS_CLASS_DISPLAYS as u64);
                            add x11, x20, x11;             // x20 = &Globals
                            ldr x11, [x11];                // displays table data ptr
                            ldr x11, [x11, x9, lsl #3];    // the class's display
                            ldr w9, [x11];                 // its length
                            cmp x9, #(depth + 1);
                        );
                        // Too short (or, for the exact class, of another
                        // length): not equal, so the flags say "is not".
                        let other = if exact {
                            monoasm::Cond::Ne
                        } else {
                            monoasm::Cond::Lo
                        };
                        self.jit.bcond_label(other, &exit);
                        monoasm_arm64!(&mut self.jit,
                            ldr w9, [x11, #(CLASS_DISPLAY_IDS as u32 + 4 * depth)];
                            cmp x9, x10;
                        );
                    }
                    None => {
                        let walk = self.jit.label();
                        let root = self.jit.label();
                        monoasm_arm64!(&mut self.jit,
                            cmp x9, x10;
                        );
                        self.jit.bcond_label(monoasm::Cond::Eq, &exit);
                        monoasm_arm64!(&mut self.jit,
                            mov x11, (GLOBALS_CLASS_OBJECTS as u64);
                            add x11, x20, x11;             // x20 = &Globals
                            ldr x11, [x11];                // objects table data ptr
                            ldr x11, [x11, x9, lsl #3];    // class object (or 0)
                        walk:
                            cbz x11, root;
                            ldr x11, [x11, #(MODULE_OFFSET_SUPERCLASS as u32)];
                            cbz x11, root;
                            ldr w9, [x11, #(MODULE_OFFSET_CLASS_ID as u32)];
                            cmp x9, x10;
                        );
                        self.jit.bcond_label(monoasm::Cond::Ne, &walk);
                        monoasm_arm64!(&mut self.jit,
                            b exit;
                        root:
                            cmp x20, #(0);
                        );
                    }
                }
                monoasm_arm64!(&mut self.jit,
                exit:
                );
                if !flags {
                    let done = self.jit.label();
                    monoasm_arm64!(&mut self.jit,
                        mov x(rax), (FALSE_VALUE);
                    );
                    self.jit.bcond_label(monoasm::Cond::Ne, &done);
                    monoasm_arm64!(&mut self.jit,
                        mov x(rax), (TRUE_VALUE);
                    done:
                    );
                }
            }
            LInst::GuardFrozen { deopt } => {
                let rdi = GP::Rdi.a64().0;
                monoasm_arm64!(&mut self.jit,
                    ldrb w9, [x(rdi), #(RVALUE_OFFSET_FLAG as u32)];
                    mov x10, (0b110);
                    and x9, x9, x10;       // isolate the frozen and chilled bits
                    cbnz x9, deopt;        // frozen or chilled -> deopt
                );
            }
            // Constant-load base-class guard.
            LInst::GuardConstBaseClass { base_class, deopt } => {
                let rax = GP::Rax.a64().0;
                let cached = base_class.id() as u64;
                monoasm_arm64!(&mut self.jit,
                    mov x10, (cached);
                    cmp x(rax), x10;
                );
                self.jit.bcond_label(monoasm::Cond::Ne, &deopt);
            }
            // Constant-load version guard.
            // The snapshot side is the unit's shared patchable word
            // (`Codegen::unit_const_version`), so a successful const salvage
            // re-validates every guard in the unit with one store (mirrors
            // x86). A miss always deopts; `miss` says what it tries first —
            // the salvaging recompile entry (the class-version guard's shape)
            // or, for a block root, salvage alone.
            LInst::GuardConstVersion {
                const_version: _,
                miss,
                deopt,
            } => {
                let gv_addr = self
                    .jit
                    .get_label_address(&self.jit_const_version_label())
                    .as_ptr() as u64;
                let unit_word = self
                    .unit_const_version
                    .clone()
                    .expect("const guard emitted outside a constant-folding unit");
                let unit_addr = self.jit.get_label_address(&unit_word).as_ptr() as u64;
                monoasm_arm64!(&mut self.jit,
                    mov x9, (gv_addr);
                    ldr x9, [x9];
                    mov x10, (unit_addr);
                    ldr x10, [x10];
                    cmp x9, x10;
                );
                // Out of line (`a64_cold_stub`): one `b.ne` on the hot path.
                let miss_label = self.a64_cold_stub(move |cg| {
                    match miss {
                        ConstMiss::Recompile(position) => cg.a64_call_recompile(
                            position,
                            RecompileReason::ConstVersionGuardFailed,
                        ),
                        ConstMiss::Salvage => cg.a64_call_salvage_const(),
                    }
                    monoasm_arm64!(&mut cg.jit, b deopt;);
                });
                self.jit.bcond_label(monoasm::Cond::Ne, &miss_label);
            }
            // Block-passing side-effect guard: deopt if the frame was captured
            // or invalidated.
            LInst::GuardCapture { deopt } => {
                let lfp = GP::R14.a64().0; // x22
                let off = (LFP_META as i64 - META_KIND as i64) as u32; // == 1 (kind byte)
                self.a64_addr_sub(10, lfp, off);
                monoasm_arm64!(&mut self.jit,
                    ldrb w9, [x10];
                    mov x11, (0b1000_1000u64);
                    tst x9, x11;                 // captured or invalidated?
                );
                self.jit.bcond_label(monoasm::Cond::Ne, &deopt); // set -> deopt to VM
            }
            // The inverse test: branch past the captured-frame path when the
            // frame is still on the stack.
            LInst::BrIfNotCaptured { dest } => {
                let lfp = GP::R14.a64().0; // x22
                let off = (LFP_META as i64 - META_KIND as i64) as u32;
                self.a64_addr_sub(10, lfp, off);
                monoasm_arm64!(&mut self.jit,
                    ldrb w9, [x10];
                    mov x11, (0b1000_1000u64);
                    tst x9, x11;
                );
                self.jit.bcond_label(monoasm::Cond::Eq, &dest);
            }
            // BOP-redefinition guard.
            LInst::CheckBOP { deopt, version } => {
                let flag_addr = self
                    .jit
                    .get_label_address(&self.bop_redefined_flags)
                    .as_ptr() as u64;
                monoasm_arm64!(&mut self.jit,
                    mov x9, (flag_addr);
                    ldr w9, [x9];
                    mov x10, (version as u64);
                    cmp x9, x10;      // version moved since compile -> deopt
                );
                self.jit.bcond_label(monoasm::Cond::Ne, &deopt);
            }
            // Fixnum fast-path arithmetic with an overflow deopt.
            LInst::IntegerBinOp {
                kind,
                lhs,
                rhs,
                deopt,
                no_overflow,
            } => {
                self.a64_integer_binop(lhs, rhs, kind, &deopt, no_overflow);
            }
            LInst::IntegerBinOpImm {
                kind,
                lhs,
                imm,
                deopt,
                no_overflow,
            } => {
                self.a64_integer_binop_imm(lhs, imm, kind, &deopt, no_overflow);
            }
            // Fixnum doubling: add the tagged value to itself *before* the
            // retag adjustment (safe for a shared operand register), overflow
            // -> deopt, then `-1` retags. Twin of x86 `integer_double`.
            LInst::IntegerDouble { reg, deopt } => {
                let r = reg.a64().0;
                monoasm_arm64!(&mut self.jit, adds x(r), x(r), x(r););
                self.jit.bcond_label(monoasm::Cond::Vs, &deopt);
                monoasm_arm64!(&mut self.jit, sub x(r), x(r), #(1u32););
            }
            // Fixnum unary negate (tagged); deopt on i63 overflow.
            LInst::FixnumNeg { reg, deopt } => {
                let r = reg.a64().0;
                monoasm_arm64!(&mut self.jit,
                    mov x9, (2u64);
                    subs x(r), x9, x(r);   // 2 - t  == tagged(-n)
                );
                self.jit.bcond_label(monoasm::Cond::Vs, &deopt);
            }
            // Fixnum bitwise-not (tagged); cannot overflow.
            LInst::FixnumBitNot { reg } => {
                let r = reg.a64().0;
                monoasm_arm64!(&mut self.jit,
                    mov x9, (0u64);
                    sub x(r), x9, x(r);    // -t  == tagged(~n)
                );
            }
            // ---- FP transfer / convert (spill-aware) -------------------------
            LInst::FprMove { src, dst, base } => {
                let s = self.a64_fpr_read(src, 0, base);
                let d = self.a64_fpr_wtmp(dst, 0, base);
                if s != d {
                    monoasm_arm64!(&mut self.jit, fmov d(d), d(s););
                }
                self.a64_fpr_commit(dst, 0, base);
            }
            LInst::F64ToFpr { f, dst, base } => {
                let p = self.a64_fpr_wtmp(dst, 0, base);
                let bits = f.to_bits();
                monoasm_arm64!(&mut self.jit,
                    mov x9, (bits);
                    fmov d(p), x9;
                );
                self.a64_fpr_commit(dst, 0, base);
            }
            LInst::FixnumToFpr { src, dst, base } => {
                let p = self.a64_fpr_wtmp(dst, 0, base);
                let r = src.a64().0;
                monoasm_arm64!(&mut self.jit,
                    asr x9, x(r), #(1);   // untag: value >> 1
                    scvtf d(p), x9;
                );
                self.a64_fpr_commit(dst, 0, base);
            }
            LInst::FprToStack { src, slot, base } => {
                self.emit_fpr_to_stack(src, slot, base);
            }
            LInst::FloatRetStore { src, base } => {
                // d1 is reserved scratch and never aliases a pool register,
                // so it carries the value across the `ret` to the call site.
                match src {
                    OuterFprSrc::Fpr(src) => self.a64_fpr_load(src, 1, base),
                    OuterFprSrc::Imm(bits) => monoasm_arm64!(&mut self.jit,
                        mov x9, (bits);
                        fmov d1, x9;
                    ),
                }
                // The call site tests x0 for the error signal; the value
                // itself travels in d1, so x0 only has to be non-zero.
                monoasm_arm64!(&mut self.jit, mov x0, (NIL_VALUE as u64););
            }
            LInst::FloatRetLoad { dst, base } => {
                self.a64_fpr_save(dst, 1, base);
            }
            LInst::FloatArgMove { src, dst, base } => {
                let FPRegLoc::Xmm(d) = PhysMap::new(base).resolve(dst) else {
                    unreachable!("float-argument destination is not pool-resident: {dst:?}")
                };
                self.a64_fpr_load(src, d as u32, base);
            }
            LInst::FprSwap { lhs, rhs, base } => {
                // Force both values into scratch, then store back crossed.
                self.a64_fpr_load(lhs, 0, base);
                self.a64_fpr_load(rhs, 1, base);
                self.a64_fpr_save(lhs, 1, base);
                self.a64_fpr_save(rhs, 0, base);
            }
            LInst::FloatToFpr { src, dst, deopt, base } => {
                let p = self.a64_fpr_wtmp(dst, 0, base);
                let r = src.a64().0;
                let heap = self.jit.label();
                let exit = self.jit.label();
                monoasm_arm64!(&mut self.jit,
                    tbnz x(r), #(0), deopt;   // fixnum -> deopt (expected a Float)
                    tbz x(r), #(1), heap;     // not flonum -> heap Float
                    // flonum: handle 0.0, else decode.
                    fmov d(p), xzr;
                    mov x9, (FLOAT_ZERO);
                    cmp x(r), x9;
                );
                self.jit.bcond_label(monoasm::Cond::Eq, &exit);
                monoasm_arm64!(&mut self.jit,
                    asr x9, x(r), #(63);      // sign: all-1s / all-0s
                    add x9, x9, #(2);         // 2 - signbit  (1 or 2)
                    lsr x10, x(r), #(2);
                    lsl x10, x10, #(2);       // reg & ~3
                    orr x10, x10, x9;
                    ror x10, x10, #(3);       // rotate_right 3
                    fmov d(p), x10;
                    b exit;
                    heap:
                );
                self.a64_guard_rvalue(r, FLOAT_CLASS, &deopt);
                monoasm_arm64!(&mut self.jit,
                    ldr d(p), [x(r), #(RVALUE_OFFSET_KIND as u32)];
                    exit:
                );
                self.a64_fpr_commit(dst, 0, base);
            }
            LInst::NumericToFpr {
                src,
                dst,
                deopt,
                exact,
                base,
            } => {
                // As `FloatToFpr`, a fixnum converted instead of leaving.
                let p = self.a64_fpr_wtmp(dst, 0, base);
                let r = src.a64().0;
                let fixnum = self.jit.label();
                let heap = self.jit.label();
                let exit = self.jit.label();
                let inexact = deopt.clone();
                monoasm_arm64!(&mut self.jit,
                    tbnz x(r), #(0), fixnum;
                    tbz x(r), #(1), heap;     // not flonum -> heap Float
                    // flonum: handle 0.0, else decode.
                    fmov d(p), xzr;
                    mov x9, (FLOAT_ZERO);
                    cmp x(r), x9;
                );
                self.jit.bcond_label(monoasm::Cond::Eq, &exit);
                monoasm_arm64!(&mut self.jit,
                    asr x9, x(r), #(63);      // sign: all-1s / all-0s
                    add x9, x9, #(2);         // 2 - signbit  (1 or 2)
                    lsr x10, x(r), #(2);
                    lsl x10, x10, #(2);       // reg & ~3
                    orr x10, x10, x9;
                    ror x10, x10, #(3);       // rotate_right 3
                    fmov d(p), x10;
                    b exit;
                    fixnum:
                );
                if exact {
                    // As `guard_fixnum_f64_exact`.
                    monoasm_arm64!(&mut self.jit,
                        mov x9, (1u64 << 54);
                        add x9, x9, x(r);
                        lsr x9, x9, #(55);
                        cbnz x9, inexact;
                    );
                }
                monoasm_arm64!(&mut self.jit,
                    asr x9, x(r), #(1);       // untag: value >> 1
                    scvtf d(p), x9;
                    b exit;
                    heap:
                );
                self.a64_guard_rvalue(r, FLOAT_CLASS, &deopt);
                monoasm_arm64!(&mut self.jit,
                    ldr d(p), [x(r), #(RVALUE_OFFSET_KIND as u32)];
                    exit:
                );
                self.a64_fpr_commit(dst, 0, base);
            }
            LInst::I64ToBoth { i, slot, dst, base } => {
                let p = self.a64_fpr_wtmp(dst, 0, base);
                let lfp = GP::R14.a64().0;
                let off = slot.0 as u32 * 8 + LFP_SELF as u32;
                let id = Value::integer(i).id();
                let bits = (i as f64).to_bits();
                monoasm_arm64!(&mut self.jit, mov x9, (id););
                self.a64_frame_store(9, lfp, off);
                monoasm_arm64!(&mut self.jit,
                    mov x9, (bits);
                    fmov d(p), x9;
                );
                self.a64_fpr_commit(dst, 0, base);
            }
            // ---- FP arithmetic / comparison ----------------------------------
            LInst::FloatBinOp { kind, lhs, rhs, dst, base } => {
                // Only Add/Sub/Mul/Div reach FloatBinOp (Rem/pow are method
                // calls). Operands resolve to a pool reg or load a spill into
                // d0/d1; the result writes its pool reg or scratch d0.
                let ld = self.a64_fpr_read(lhs, 0, base);
                let rd = self.a64_fpr_read(rhs, 1, base);
                let dd = self.a64_fpr_wtmp(dst, 0, base);
                match kind {
                    BinOpK::Add => monoasm_arm64!(&mut self.jit, fadd d(dd), d(ld), d(rd);),
                    BinOpK::Sub => monoasm_arm64!(&mut self.jit, fsub d(dd), d(ld), d(rd);),
                    BinOpK::Mul => monoasm_arm64!(&mut self.jit, fmul d(dd), d(ld), d(rd);),
                    BinOpK::Div => monoasm_arm64!(&mut self.jit, fdiv d(dd), d(ld), d(rd);),
                    _ => unreachable!(),
                }
                self.a64_fpr_commit(dst, 0, base);
            }
            LInst::FloatBinOpImm { kind, lhs, rhs, dst, base } => {
                // The constant goes through scratch d1 (no FP memory operand
                // on aarch64); it still takes no pool register.
                let ld = self.a64_fpr_read(lhs, 0, base);
                self.a64_f64_to_scratch(rhs, 1);
                let dd = self.a64_fpr_wtmp(dst, 0, base);
                match kind {
                    BinOpK::Add => monoasm_arm64!(&mut self.jit, fadd d(dd), d(ld), d1;),
                    BinOpK::Sub => monoasm_arm64!(&mut self.jit, fsub d(dd), d(ld), d1;),
                    BinOpK::Mul => monoasm_arm64!(&mut self.jit, fmul d(dd), d(ld), d1;),
                    BinOpK::Div => monoasm_arm64!(&mut self.jit, fdiv d(dd), d(ld), d1;),
                    _ => unreachable!(),
                }
                self.a64_fpr_commit(dst, 0, base);
            }
            LInst::FloatUnOp {
                kind,
                src,
                dst,
                base,
            } => match kind {
                UnOpK::Neg => {
                    let s = self.a64_fpr_read(src, 0, base);
                    let d = self.a64_fpr_wtmp(dst, 0, base);
                    monoasm_arm64!(&mut self.jit, fneg d(d), d(s););
                    self.a64_fpr_commit(dst, 0, base);
                }
                _ => unreachable!(),
            },
            LInst::FloatCmp { kind, lhs, rhs, base } => {
                let lp = self.a64_fpr_read(lhs, 0, base);
                let rp = self.a64_fpr_read(rhs, 1, base);
                monoasm_arm64!(&mut self.jit, fcmp d(lp), d(rp););
                let cond = a64_float_cond_for_cmp(kind, BrKind::BrIf);
                let rax = GP::Rax.a64();
                self.jit.cset(rax, cond);
                monoasm_arm64!(&mut self.jit,
                    lsl x(rax.0), x(rax.0), #(3u32);
                    mov x9, (FALSE_VALUE);
                    orr x(rax.0), x(rax.0), x9;
                );
            }
            LInst::FloatCmp3 { lhs, rhs, base } => {
                let lp = self.a64_fpr_read(lhs, 0, base);
                let rp = self.a64_fpr_read(rhs, 1, base);
                monoasm_arm64!(&mut self.jit, fcmp d(lp), d(rp););
                // fcmp: less → N=1 (`mi`); equal → Z=1; greater → `gt`;
                // unordered → C=1, V=1 (`vs`), which is none of the three.
                let rax = GP::Rax.a64().0;
                monoasm_arm64!(&mut self.jit,
                    mov x(rax), (1);                // Fixnum 0
                    mov x9, (3);                    // Fixnum 1
                    csel x(rax), x9, x(rax), gt;
                    mov x9, (-1i64 as u64);         // Fixnum -1
                    csel x(rax), x9, x(rax), mi;
                    mov x9, (NIL_VALUE);
                    csel x(rax), x9, x(rax), vs;
                );
            }
            LInst::FloatCmpFlags { lhs, rhs, base } => {
                let lp = self.a64_fpr_read(lhs, 0, base);
                let rp = self.a64_fpr_read(rhs, 1, base);
                monoasm_arm64!(&mut self.jit, fcmp d(lp), d(rp););
            }
            LInst::FloatCmpImm { kind, lhs, rhs, base } => {
                let lp = self.a64_fpr_read(lhs, 0, base);
                self.a64_f64_to_scratch(rhs, 1);
                monoasm_arm64!(&mut self.jit, fcmp d(lp), d1;);
                let cond = a64_float_cond_for_cmp(kind, BrKind::BrIf);
                let rax = GP::Rax.a64();
                self.jit.cset(rax, cond);
                monoasm_arm64!(&mut self.jit,
                    lsl x(rax.0), x(rax.0), #(3u32);
                    mov x9, (FALSE_VALUE);
                    orr x(rax.0), x(rax.0), x9;
                );
            }
            LInst::FloatCmpFlagsImm { lhs, rhs, base } => {
                let lp = self.a64_fpr_read(lhs, 0, base);
                self.a64_f64_to_scratch(rhs, 1);
                monoasm_arm64!(&mut self.jit, fcmp d(lp), d1;);
            }
            LInst::FloatCondBr { kind, brkind, dest } => {
                let cond = a64_float_cond_for_cmp(kind, brkind);
                self.a64_bcond_bb(cond, &dest);
            }
            // ---- FP pool save/restore + FP C-calls ---------------------------
            LInst::FprSave { using_fpr, cont } => {
                self.emit_fpr_save(using_fpr, cont);
            }
            LInst::FprRestore { using_fpr, cont } => {
                self.emit_fpr_restore(using_fpr, cont);
            }
            LInst::CFunc_F_F { f, src, dst, using_fpr, base } => {
                let fp = f as u64;
                monoasm_arm64!(&mut self.jit, str x30, [sp, #-16]!;);
                self.emit_fpr_save(using_fpr, false);
                self.a64_fpr_load(src, 0, base); // arg -> d0
                monoasm_arm64!(&mut self.jit,
                    mov x9, (fp);
                    blr x9;            // result in d0
                );
                self.emit_fpr_restore(using_fpr, false);
                monoasm_arm64!(&mut self.jit, ldr x30, [sp], #16;);
                self.a64_fpr_save(dst, 0, base); // result d0 -> dst
            }
            LInst::CFunc_FF_F { f, lhs, rhs, dst, using_fpr, base } => {
                let fp = f as u64;
                monoasm_arm64!(&mut self.jit, str x30, [sp, #-16]!;);
                self.emit_fpr_save(using_fpr, false);
                self.a64_fpr_load(lhs, 0, base); // arg0 -> d0
                self.a64_fpr_load(rhs, 1, base); // arg1 -> d1
                monoasm_arm64!(&mut self.jit,
                    mov x9, (fp);
                    blr x9;            // result in d0
                );
                self.emit_fpr_restore(using_fpr, false);
                monoasm_arm64!(&mut self.jit, ldr x30, [sp], #16;);
                self.a64_fpr_save(dst, 0, base); // result d0 -> dst
            }
            // Cold side-exit handler blocks. Deopt / Evict re-enter the VM.
            LInst::SideExit {
                kind,
                pc,
                wb,
                entry,
                loop_jit_spill_bytes,
                base,
                #[cfg(feature = "deopt")]
                exit_id,
            } => match kind {
                LSideExitKind::Deopt { chain } => self.a64_gen_deopt(
                    pc,
                    &wb,
                    entry,
                    loop_jit_spill_bytes,
                    base,
                    chain,
                    #[cfg(feature = "deopt")]
                    exit_id,
                ),
                // Never escalates: the handler is only reached through a
                // chain-wide eviction walk that already converted every
                // suspended frame in one pass.
                LSideExitKind::Evict => self.a64_gen_deopt(
                    pc,
                    &wb,
                    entry,
                    loop_jit_spill_bytes,
                    base,
                    0,
                    #[cfg(feature = "deopt")]
                    exit_id,
                ),
                // A monomorphically-compiled site (e.g. a `BinCmp`) whose
                // receiver-class guard missed because it went polymorphic.
                // Route the miss through the same counter-gated recompiler the
                // main-body `AsmInst::RecompileDeopt` / `GuardClassVersionSpecialized`
                // use, so the site re-JITs to the guard-free (polymorphic) path
                // instead of deopting to the VM on every off-class receiver
                // forever. `emit_recompile_deopt` runs the recompile once (or
                // falls straight through while the counter is unexhausted),
                // branching to `deopt_body` to resume in the interpreter, or to
                // `error_body` if the recompile itself raised a FatalError.
                LSideExitKind::RecompileDeopt {
                    reason,
                    target,
                    chain,
                } => {
                    let deopt_body = self.jit.label();
                    let error_body = self.jit.label();
                    self.jit.bind_label(entry);
                    // `BecamePolymorphic` is checked, not assumed: recompile
                    // only once the VM has actually stamped the site's POLY
                    // byte (`opcode_sub`, set by the interpreter on an
                    // operand/receiver *class* change). A miss the profile
                    // cannot describe as a class change never moves the
                    // byte, so the gate keeps such a site on the plain deopt
                    // instead of recompiling against an unchanged profile
                    // every N misses. (Binop/cmp ICs record a heap Integer
                    // under the `BIGNUM_CLASS` tag, so a Bignum miss *is* a
                    // class change there and heals into the dispatch; the
                    // gate still protects the send-side exits, whose ICs
                    // class every Integer alike.) Mirrors the x86 gate in
                    // `side_exit_with_label`.
                    if reason == RecompileReason::BecamePolymorphic {
                        let poly_byte = pc.as_ptr() as u64 + OPCODE_SUB_BYTE as u64;
                        monoasm_arm64!(&mut self.jit,
                            mov x9, (poly_byte);
                            ldrb w9, [x9];
                            tbz w9, #(OPCODE_SUB_POLY.trailing_zeros()), deopt_body;
                        );
                    }
                    // Stamp the site for the recompile (`compile_binary` 2a); see
                    // the x86 `gen_recompile_hook`.
                    if let Some(bit) = reason.site_stamp() {
                        // x9/x10 are lowering scratch; the bit is set-once, so an `add`
                        // behind a `tbnz` is the `or` (`orr` has no immediate form here).
                        let poly_byte = pc.as_ptr() as u64 + OPCODE_SUB_BYTE as u64;
                        let stamped = self.jit.label();
                        monoasm_arm64!(&mut self.jit,
                            mov x9, (poly_byte);
                            ldrb w10, [x9];
                            tbnz w10, #(bit.trailing_zeros()), stamped;
                            add w10, w10, #(bit as u32);
                            strb w10, [x9];
                        stamped:
                        );
                    }
                    self.emit_recompile_deopt(target, &deopt_body, Some(&error_body), reason);
                    self.a64_gen_deopt(
                        pc,
                        &wb,
                        deopt_body,
                        loop_jit_spill_bytes,
                        base,
                        chain,
                        #[cfg(feature = "deopt")]
                        exit_id,
                    );
                    self.a64_gen_handle_error(pc, &wb, error_body, loop_jit_spill_bytes, base, chain);
                }
                LSideExitKind::Error { chain } => {
                    self.a64_gen_handle_error(pc, &wb, entry, loop_jit_spill_bytes, base, chain)
                }
                LSideExitKind::Redo { recompile } => self.a64_gen_frameless_redo(pc, entry, recompile),
                LSideExitKind::Materialize {
                    recompile,
                    chain,
                    error,
                } => self.a64_gen_frameless_materialize(
                    pc,
                    &wb,
                    entry,
                    base,
                    chain,
                    recompile,
                    error,
                    #[cfg(feature = "deopt")]
                    exit_id,
                ),
            },
            LInst::CallRuntime {
                func,
                args,
                using_fpr,
                site_pc,
                helper_cfp,
            } => self.encode_call_runtime(func, args, using_fpr, site_pc, helper_cfp),
            // Macro-ops (irreducible runtime-call shapes) are delegated to the
            // arch-neutral fallback, which dispatches to the per-arch `emit_*`.
            other => self.encode_linst_macro(other),
        }
    }

    /// `LInst::CallRuntime`: the arguments go to `x0`..`x5`, the result comes
    /// back in `x0`. Frame slots are LFP-relative here, so `LMem::Slot` and
    /// `LMem::LfpSlot` address the same word.
    fn encode_call_runtime(
        &mut self,
        func: u64,
        args: Vec<LArg>,
        using_fpr: UsingFpr,
        site_pc: Option<BytecodePtr>,
        helper_cfp: bool,
    ) {
        assert!(args.len() <= 6);
        let lfp = GP::R14.a64().0; // x22
        let slot_off = |slot: SlotId| slot.0 as u32 * 8 + LFP_SELF as u32;
        self.emit_fpr_save(using_fpr, false);
        for (r, arg) in args.into_iter().enumerate() {
            let r = r as u32;
            match arg {
                LArg::Executor => monoasm_arm64!(&mut self.jit, mov x(r), x19;),
                LArg::Globals => monoasm_arm64!(&mut self.jit, mov x(r), x20;),
                LArg::Imm(i) => monoasm_arm64!(&mut self.jit, mov x(r), (i);),
                LArg::Mem(LMem::Slot(slot) | LMem::LfpSlot(slot)) => {
                    self.a64_frame_load(r, lfp, slot_off(slot))
                }
                LArg::Addr(LMem::Slot(slot) | LMem::LfpSlot(slot)) => {
                    self.a64_addr_sub(r, lfp, slot_off(slot))
                }
                LArg::LabelWord(label) => {
                    let addr = self.jit.get_label_address(&label).as_ptr() as u64;
                    monoasm_arm64!(&mut self.jit,
                        mov x11, (addr);
                        ldr x(r), [x11];
                    );
                }
                LArg::Mem(mem) | LArg::Addr(mem) => {
                    unreachable!("CallRuntime: a frame slot is expected, got {mem:?}")
                }
            }
        }
        monoasm_arm64!(&mut self.jit, str x30, [sp, #-16]!;);
        if let Some(pc) = site_pc {
            // The instruction's pc, for the helper (`Executor::site_pc`).
            monoasm_arm64!(&mut self.jit,
                mov x10, (pc.as_ptr() as u64);
                str x10, [x19, #(EXECUTOR_SITE_PC as u32)];
            );
        }
        if helper_cfp {
            // In a helper that may run Ruby: `Executor::jit_helper_cfp`.
            monoasm_arm64!(&mut self.jit,
                ldr x10, [x19, #(EXECUTOR_CFP as u32)];
                str x10, [x19, #(EXECUTOR_JIT_HELPER_CFP as u32)];
            );
        }
        monoasm_arm64!(&mut self.jit,
            mov x9, (func);
            blr x9;
        );
        if helper_cfp {
            monoasm_arm64!(&mut self.jit,
                str xzr, [x19, #(EXECUTOR_JIT_HELPER_CFP as u32)];
            );
        }
        monoasm_arm64!(&mut self.jit, ldr x30, [sp], #16;);
        self.emit_fpr_restore(using_fpr, false);
    }

    /// Emit `addr <- base - off` (a byte offset into a frame).
    ///
    /// `sub`'s 12-bit immediate caps a direct subtract at `off <= 4095`; above
    /// that the offset is materialized into `addr` first and a register subtract
    /// is used, so *any* frame offset is addressable (no bail). `addr` doubles
    /// as the materialization scratch, so it must differ from `base`.
    fn a64_addr_sub(&mut self, addr: u32, base: u32, off: u32) {
        debug_assert_ne!(addr, base, "a64_addr_sub: addr must differ from base");
        let off = off + a64_base_disp(base);
        if off <= 4095 {
            monoasm_arm64!(&mut self.jit, sub x(addr), x(base), #(off););
        } else {
            monoasm_arm64!(&mut self.jit,
                mov x(addr), (off as u64);
                sub x(addr), x(base), x(addr);
            );
        }
    }

    /// `x(dst) <- [lfp - off]`: load the value of a frame slot. Slots sit at a
    /// *negative* displacement from the LFP, which the scaled `ldr` immediate
    /// cannot encode; `ldur`'s signed 9-bit offset can, so a small frame folds
    /// to one instruction. A larger offset forms the address in scratch x10
    /// (so `dst` must not be x10).
    fn a64_frame_load(&mut self, dst: u32, lfp: u32, off: u32) {
        if off + a64_base_disp(lfp) <= 256 {
            let off = off + a64_base_disp(lfp);
            let neg = -(off as i32);
            monoasm_arm64!(&mut self.jit, ldur x(dst), [x(lfp), #(neg)];);
        } else {
            self.a64_addr_sub(10, lfp, off);
            monoasm_arm64!(&mut self.jit, ldr x(dst), [x10];);
        }
    }

    /// `[lfp - off] <- x(src)`: store into a frame slot. `stur`'s signed 9-bit
    /// offset folds a small (negative) frame displacement to one instruction;
    /// a larger offset forms the address in scratch x10 (so `src` must not be
    /// x10).
    fn a64_frame_store(&mut self, src: u32, lfp: u32, off: u32) {
        if off + a64_base_disp(lfp) <= 256 {
            let off = off + a64_base_disp(lfp);
            let neg = -(off as i32);
            monoasm_arm64!(&mut self.jit, stur x(src), [x(lfp), #(neg)];);
        } else {
            self.a64_addr_sub(10, lfp, off);
            monoasm_arm64!(&mut self.jit, str x(src), [x10];);
        }
    }

    /// `x(dst) <- [x(base) + off]`: load an object field. The scaled `ldr`
    /// immediate covers `off <= 32760` (8-aligned); a larger/unaligned offset
    /// goes through a register-offset load (byte offset materialized in scratch
    /// x10, so `dst`/`base` must not be x10).
    fn a64_field_load(&mut self, dst: u32, base: u32, off: u32) {
        if Self::a64_field_off_ok(off) {
            monoasm_arm64!(&mut self.jit, ldr x(dst), [x(base), #(off)];);
        } else {
            monoasm_arm64!(&mut self.jit,
                mov x10, (off as u64);
                ldr x(dst), [x(base), x10];
            );
        }
    }

    /// `[x(base) + off] <- x(src)`: store an object field. Large-offset safe
    /// like `a64_field_load` (`src`/`base` must not be x10).
    fn a64_field_store(&mut self, src: u32, base: u32, off: u32) {
        if Self::a64_field_off_ok(off) {
            monoasm_arm64!(&mut self.jit, str x(src), [x(base), #(off)];);
        } else {
            monoasm_arm64!(&mut self.jit,
                mov x10, (off as u64);
                str x(src), [x(base), x10];
            );
        }
    }

    /// `sp <- sp - off`, materializing offsets beyond the 12-bit `sub sp`
    /// immediate. The register form addresses sp via a GP temp (x9/x10) because
    /// reg 31 decodes as XZR — not SP — in the shifted-register add/sub.
    fn a64_sp_sub(&mut self, off: u32) {
        if off == 0 {
            return;
        }
        if off <= 4095 {
            monoasm_arm64!(&mut self.jit, sub sp, sp, #(off););
        } else {
            monoasm_arm64!(&mut self.jit,
                mov x9, (off as u64);
                mov x10, sp;
                sub x10, x10, x9;
                mov sp, x10;
            );
        }
    }

    /// `sp <- sp + off`, the inverse of `a64_sp_sub` (same sp-via-temp caveat).
    fn a64_sp_add(&mut self, off: u32) {
        if off == 0 {
            return;
        }
        if off <= 4095 {
            monoasm_arm64!(&mut self.jit, add sp, sp, #(off););
        } else {
            monoasm_arm64!(&mut self.jit,
                mov x9, (off as u64);
                mov x10, sp;
                add x10, x10, x9;
                mov sp, x10;
            );
        }
    }

    /// Unconditional jump to a side-exit (deopt) label.
    pub(in crate::codegen::jitgen) fn emit_deopt(&mut self, deopt: &DestLabel) {
        let deopt = deopt.clone();
        monoasm_arm64!(&mut self.jit, b deopt;);
    }

    /// Error check: a runtime helper returns rax==0 (None) on error; branch to
    /// the error side-exit handler in that case. Mirrors x86 `handle_error`
    /// (`testq rax,rax; jeq error`).
    pub(in crate::codegen::jitgen) fn emit_handle_error(&mut self, error: &DestLabel) {
        let error = error.clone();
        let rax = GP::Rax.a64().0;
        monoasm_arm64!(&mut self.jit, cbz x(rax), error;);
    }

    /// Stack-overflow check: if sp <= limit, write back live values, call
    /// stack_overflow(vm), and jump to the error handler. The overflow path is
    /// laid out inline but skipped on the common path. Bails (`false`) if the
    /// write-back needs an unsupported feature. `base` is unused on aarch64.
    /// Mirrors x86 `jit_check_stack`.
    pub(in crate::codegen::jitgen) fn emit_check_stack(
        &mut self,
        write_back: WriteBack,
        error: &DestLabel,
        base: usize,
    ) {
        let error = error.clone();
        let ok = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            mov x10, sp;
            ldr x11, [x19, #(crate::executor::EXECUTOR_STACK_LIMIT as u32)];
            cmp x10, x11;
        );
        self.jit.bcond_label(monoasm::Cond::Gt, &ok); // sp > limit -> ok
        self.a64_gen_write_back_for_deopt(&write_back, base);
        let f = crate::codegen::stack_overflow as *const () as u64;
        monoasm_arm64!(&mut self.jit,
            mov x0, x19;
            str x30, [sp, #-16]!;
            mov x9, (f);
            blr x9;
            ldr x30, [sp], #16;
            b error;
        );
        self.jit.bind_label(ok);
    }

    /// Safepoint poll: if any lane of the poll word is set (GC request,
    /// preempt tick, pending signal — see poll_flag.rs), write back live
    /// values, run execute_gc(vm, globals), and on error jump to the error
    /// handler. The hot path is the load and one `cbnz` to the slow path,
    /// which goes into the next side-exit island (`a64_cold_stub`). Bails
    /// (`false`) like `emit_check_stack`. Mirrors x86 `jit_execute_gc`.
    /// `AsmInst::Cover`: add one to the counter at *addr*.
    pub(in crate::codegen::jitgen) fn emit_cover(&mut self, addr: usize) {
        monoasm_arm64!(&mut self.jit,
            mov x9, (addr as u64);
            ldr x10, [x9];
            add x10, x10, #(1);
            str x10, [x9];
        );
    }

    /// `AsmInst::PollExit`: branch to *deopt* when the poll word is armed.
    pub(in crate::codegen::jitgen) fn emit_poll_exit(&mut self, deopt: &DestLabel) {
        let deopt = deopt.clone();
        let pf_addr = self
            .jit
            .get_label_address(&self.poll_flag.clone())
            .as_ptr() as u64;
        monoasm_arm64!(&mut self.jit,
            mov x9, (pf_addr);
            ldr w9, [x9];         // zero-extends into x9
            cbnz x9, deopt;
        );
    }

    /// `AsmInst::GuardProcCall`: branch to *deopt* once `Proc#call` is no
    /// longer the builtin. Scratch: x9.
    pub(in crate::codegen::jitgen) fn emit_guard_proc_call(&mut self, deopt: &DestLabel) {
        let deopt = deopt.clone();
        monoasm_arm64!(&mut self.jit,
            mov x9, (GLOBALS_PROC_CALL_REDEFINED as u64);
            add x9, x20, x9;              // x20 = &Globals
            ldrb w9, [x9];
            cbnz x9, deopt;
        );
    }

    pub(in crate::codegen::jitgen) fn emit_exec_gc(
        &mut self,
        write_back: WriteBack,
        error: &DestLabel,
        deopt: &DestLabel,
        site: BytecodePtr,
        base: usize,
    ) {
        let error = error.clone();
        let deopt = deopt.clone();
        let cont = self.jit.label();
        let pf_addr = self
            .jit
            .get_label_address(&self.poll_flag.clone())
            .as_ptr() as u64;
        let slow = {
            let cont = cont.clone();
            self.a64_cold_stub(move |cg| {
                cg.a64_exec_gc_slow(&write_back, base, &error, &deopt, site, &cont)
            })
        };
        monoasm_arm64!(&mut self.jit,
            mov x9, (pf_addr);
            ldr w9, [x9];         // zero-extends into x9
            cbnz x9, slow;        // any lane set -> poll
        );
        self.jit.bind_label(cont);
    }

    /// The poll's slow path (see `emit_exec_gc`), laid down in a side-exit
    /// island: back to `cont` once the GC (or whatever the poll word asked
    /// for) has run.
    fn a64_exec_gc_slow(
        &mut self,
        write_back: &WriteBack,
        base: usize,
        error: &DestLabel,
        deopt: &DestLabel,
        site: BytecodePtr,
        cont: &DestLabel,
    ) {
        self.a64_gen_write_back_for_deopt(write_back, base);
        let f = crate::executor::execute_gc_from_code as *const () as u64;
        // `executor::PollSite`: the poll's instruction, tagged as a
        // compiled poll's.
        let site = site.as_ptr() as u64 | crate::executor::POLL_SITE_COMPILED as u64;
        // Preserve the caller-saved halves of BOTH allocation pools across the
        // call: the GP pool (x5-x8 = GP::R8-R11) and the FP pool (d2-d7).
        // Both are AAPCS64 caller-saved and hold live pool values, and the
        // write-back above only spills them to their frame homes for GC
        // marking — the post-GC code keeps reading the *registers* (e.g. a
        // pool-resident call receiver, or an unboxed float operand), so they
        // must survive `execute_gc`. d8-d15 / x19-x28 are callee-saved, so the
        // Rust callee preserves those itself.
        //
        // x86 preserves the equivalent registers in its `exec_gc` stub:
        // `save_registers`/`restore_registers` cover r8-r11 *and* xmm2-xmm15.
        // Omitting the d2-d7 half here let `execute_gc` clobber a live unboxed
        // float, so e.g. `10.upto(Float::INFINITY)`'s enumerator saw a garbage
        // limit and terminated immediately (#1079) — the same failure the
        // recompile path below already guards against with the identical save.
        //
        // The GC is mark-and-sweep (non-moving), so a heap value the write-back
        // kept alive is not relocated and restoring the raw register value is
        // correct (Fixnum immediates are trivially fine for the same reason).
        monoasm_arm64!(&mut self.jit,
            sub sp, sp, #(80);
            str d2, [sp, #(0)];
            str d3, [sp, #(8)];
            str d4, [sp, #(16)];
            str d5, [sp, #(24)];
            str d6, [sp, #(32)];
            str d7, [sp, #(40)];
            stp x5, x6, [sp, #(48)];
            stp x7, x8, [sp, #(64)];
        );
        monoasm_arm64!(&mut self.jit,
            mov x0, x19;
            mov x1, x20;
            mov x2, (site);
            str x30, [sp, #-16]!;
            mov x9, (f);
            blr x9;
            ldr x30, [sp], #16;
        );
        monoasm_arm64!(&mut self.jit,
            ldr d2, [sp, #(0)];
            ldr d3, [sp, #(8)];
            ldr d4, [sp, #(16)];
            ldr d5, [sp, #(24)];
            ldr d6, [sp, #(32)];
            ldr d7, [sp, #(40)];
            ldp x5, x6, [sp, #(48)];
            ldp x7, x8, [sp, #(64)];
            add sp, sp, #(80);
        );
        // None -> error. The island may sit far from the error and deopt
        // exits and from `cont`, so every way out is an unconditional `b`.
        let ok = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            cbnz x0, ok;
            b error;
        );
        self.jit.bind_label(ok);
        // `executor::POLL_DEOPT`: the body was evicted while the frame
        // waited at this poll; leave for the interpreter (x86: the same
        // compare in `execute_gc_inner`).
        let poll_deopt = Value::integer(crate::executor::POLL_DEOPT).id();
        let evicted = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            mov x9, (poll_deopt);
            cmp x0, x9;
        );
        self.jit.bcond_label(monoasm::Cond::Eq, &evicted);
        monoasm_arm64!(&mut self.jit, b cont;);
        self.jit.bind_label(evicted);
        monoasm_arm64!(&mut self.jit, b deopt;);
    }

    // ---- runtime allocation primitives (aarch64) --------------------------
    // Each builds a heap object via a runtime C call. All bail (`false`) on a
    // live xmm (no FP save/restore yet) or an out-of-range frame offset.

    /// rax <- Array built from the `len` slots starting at `src`.
    /// create_array(ptr=&slot[src], len). No xmm save (matches x86).
    ///
    /// One that fits the inline buffer is allocated in line: see the
    /// x86_64 `emit_create_array`.
    pub(in crate::codegen::jitgen) fn emit_create_array(&mut self, src: SlotId, len: usize) {
        let lfp = GP::R14.a64().0;
        let rax = GP::Rax.a64().0; // x0 (result)
        let cont = self.jit.label();
        if self.inline_array_ok(len) {
            let slow = self.jit.label();
            self.emit_inline_array_cell(len, &slow);
            for k in 0..len {
                let slot = SlotId(src.0 + k as u16);
                let off = RVALUE_OFFSET_INLINE as u32 + (k as u32) * 8;
                self.a64_frame_load(12, lfp, conv(slot) as u32);
                self.a64_field_store(12, rax, off);
            }
            monoasm_arm64!(&mut self.jit, b cont;);
            self.jit.bind_label(slow);
        }
        self.emit_create_array_runtime(src, len);
        self.jit.bind_label(cont);
    }

    /// Whether an Array of `len` elements is built in line
    /// (`emit_inline_array_cell`): it fits the inline buffer and the
    /// allocator's addresses were captured at startup.
    fn inline_array_ok(&self, len: usize) -> bool {
        len <= ARRAY_INLINE_CAPA && !self.alloc_free_head_addr.is_null()
    }

    /// x0 <- a fresh inline-storage Array cell of `len`
    /// (`<= ARRAY_INLINE_CAPA`) elements: header, `var_table` and length
    /// written, the elements left to the caller, who must store all of
    /// them before the next GC safepoint. Branches to `slow` where the
    /// runtime must allocate (`emit_alloc_cell`). aarch64 twin of the
    /// x86_64 helper.
    ///
    /// #### destroy
    /// - x9, x11, x12
    fn emit_inline_array_cell(&mut self, len: usize, slow: &DestLabel) {
        let rax = GP::Rax.a64().0; // x0 (result)
        // 8-byte object header: flag=1 | ty=ARRAY<<16 | class=ARRAY_CLASS<<32.
        let header: u64 =
            ((ARRAY_CLASS.u32() as u64) << 32) | ((ObjTy::ARRAY.get() as u64) << 16) | 1;
        self.emit_alloc_cell(CellHeader::Imm(header), slow);
        monoasm_arm64!(&mut self.jit,
            mov x12, #0;
            str x12, [x(rax), #(RVALUE_OFFSET_VAR as u32)]; // var_table = None
            mov x12, (len as u64);
            str x12, [x(rax), #(RVALUE_OFFSET_ARY_CAPA as u32)]; // inline length
        );
    }

    fn emit_create_array_runtime(&mut self, src: SlotId, len: usize) {
        let lfp = GP::R14.a64().0;
        let off = src.0 as u32 * 8 + LFP_SELF as u32;
        let f = runtime::create_array as *const () as u64;
        self.a64_addr_sub(0, lfp, off); // x0 = &slot[src]
        monoasm_arm64!(&mut self.jit,
            mov x1, (len as u64);
            str x30, [sp, #-16]!;
            mov x9, (f);
            blr x9;                   // result in x0
            ldr x30, [sp], #16;
        );
    }

    /// rax <- Array literal via gen_array(vm, globals, callid, &self).
    pub(in crate::codegen::jitgen) fn emit_new_array(
        &mut self,
        callid: CallSiteId,
        inline: Option<(SlotId, u16)>,
        using_fpr: UsingFpr,
    ) {
        match inline {
            // Inline the common case (small no-splat literal) when the
            // allocator free-list addresses were captured at startup.
            Some((args, len)) if !self.alloc_free_head_addr.is_null() => {
                self.new_array_inline(callid, args, len, using_fpr);
            }
            _ => self.new_array_runtime(callid, using_fpr),
        }
    }

    /// rax(x0) <- Array literal (splat-aware) via the runtime call site.
    fn new_array_runtime(&mut self, callid: CallSiteId, using_fpr: UsingFpr) {
        let lfp = GP::R14.a64().0;
        let f = runtime::gen_array as *const () as u64;
        self.emit_fpr_save(using_fpr, false);
        self.a64_addr_sub(3, lfp, LFP_SELF as u32); // &[lfp - LFP_SELF]
        monoasm_arm64!(&mut self.jit,
            mov x0, x19;                       // vm
            mov x1, x20;                       // globals
            mov x2, (callid.get() as u64);     // callid
            str x30, [sp, #-16]!;
            mov x9, (f);
            blr x9;
            ldr x30, [sp], #16;
        );
        self.emit_fpr_restore(using_fpr, false);
    }

    /// Inline GC-cell allocation, shared by every inline constructor (array
    /// literals, plain objects). Mirrors `Allocator::alloc`'s two fast
    /// paths — pop a recycled cell from the free list, else bump-allocate
    /// out of the current page — and writes the 8-byte object header,
    /// leaving `var_table` and the type-specific body to the caller.
    ///
    /// Jumps to `slow` only where the runtime does real work: at
    /// `BUMP_INLINE_LIMIT` the allocator sets the GC alloc flag and starts a
    /// new page. The caller must emit a runtime fallback there.
    ///
    /// Callers must first check that `alloc_free_head_addr` is non-null (the
    /// allocator addresses are captured once at `Codegen::new`).
    ///
    /// #### out
    /// - x0 (Rax): the fresh cell, header already stored
    ///
    /// #### destroy
    /// - x9, x11, x12
    pub(crate) fn emit_alloc_cell(&mut self, header: CellHeader, slow: &DestLabel) {
        let rax = GP::Rax.a64().0; // x0 (result)
        // The cell acquisition itself (free-list pop / bump) lives in the
        // shared `alloc_cell` stub; only the null test and the per-site
        // header write are laid inline. The site's live x30 is preserved
        // around the `bl` (same convention as the write-barrier stub).
        let alloc_cell = self.alloc_cell.clone();
        monoasm_arm64!(&mut self.jit,
            str x30, [sp, #-16]!;
        );
        self.a64_far_branch(&alloc_cell, true);
        monoasm_arm64!(&mut self.jit,
            ldr x30, [sp], #16;
        );
        // alloc-flag / new-page territory: hand back to the runtime.
        let slow = slow.clone();
        monoasm_arm64!(&mut self.jit,
            cbz x(rax), slow;
        );
        self.emit_cell_header(header);
    }

    /// `emit_alloc_cell` with the cell acquisition laid out at the site
    /// instead of called: no `bl`/`ret`, no x30 spill around it, and the
    /// stub's "0 = take the slow path" result test folds into the
    /// acquisition's own branch. Used by the object constructors
    /// (`Class#allocate`, `Foo.new`), whose sites are few and hot; the far
    /// more numerous literal sites keep the shared stub for code size.
    ///
    /// #### out
    /// - x0 (Rax): the fresh cell, header already stored
    ///
    /// #### destroy
    /// - x9, x11, x12
    pub(crate) fn emit_alloc_cell_inline(&mut self, header: CellHeader, slow: &DestLabel) {
        self.emit_cell_acquire(slow);
        self.emit_cell_header(header);
    }

    fn emit_cell_header(&mut self, header: CellHeader) {
        let rax = GP::Rax.a64().0; // x0 (result)
        match header {
            CellHeader::Imm(h) => monoasm_arm64!(&mut self.jit,
                mov x11, (h);
            ),
            CellHeader::NewbornOf(src) => {
                let mask = crate::rvalue::NEWBORN_LITERAL_MASK;
                monoasm_arm64!(&mut self.jit,
                    mov x11, (src);
                    ldr x11, [x11];
                    mov x12, (mask);
                    and x11, x11, x12;
                );
            }
        }
        monoasm_arm64!(&mut self.jit,
            str x11, [x(rax)];         // header (offset 0); overwrites the free link
        );
    }

    /// `Allocator::alloc`'s two fast paths: pop a recycled cell from the
    /// free list, else bump-allocate out of the current page. Leaves the
    /// fresh cell (header still the free link / garbage) in x0, or
    /// branches to `fail` where the runtime must take over
    /// (`BUMP_INLINE_LIMIT`: alloc-flag / new-page territory) with the
    /// allocator state untouched. Every field is addressed off one base
    /// (`AllocFastState`), so the only 64-bit immediate is that base.
    /// aarch64 twin of the x86_64 `emit_cell_acquire`.
    ///
    /// #### destroy
    /// - x9, x11, x12
    fn emit_cell_acquire(&mut self, fail: &DestLabel) {
        // `prof`'s allocation profile counts every object in
        // `RValue::pack`, so the runtime must see every allocation.
        #[cfg(feature = "prof")]
        if crate::prof::alloc_enabled() {
            self.jit.b_label(fail);
            return;
        }
        let rax = GP::Rax.a64().0; // x0 (result)
        let st = self.alloc_fast;
        let (free, count, total, used, page) =
            (st.free, st.free_count, st.total, st.used, st.page);
        let bump = self.jit.label();
        let done = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            mov x9, (st.base);
            ldr x(rax), [x9, #(free)];  // rax = free-list head (cell ptr, or 0 = None)
            cbz x(rax), bump;
            ldr x12, [x(rax)];          // x12 = (*cell).header.next (free link @ offset 0)
            str x12, [x9, #(free)];     // free = next
            ldr x12, [x9, #(count)];
            sub x12, x12, #1;
            str x12, [x9, #(count)];
            b done;
        );
        self.jit.bind_label(bump.clone());
        monoasm_arm64!(&mut self.jit,
            ldr x12, [x9, #(used)];     // x12 = used_in_current
            cmp x12, #(BUMP_INLINE_LIMIT as u32);
        );
        // alloc-flag / new-page territory: hand back to the runtime.
        self.jit.bcond_label(monoasm::Cond::Hs, fail);
        monoasm_arm64!(&mut self.jit,
            add x11, x12, #1;
            str x11, [x9, #(used)];     // used_in_current += 1
            ldr x(rax), [x9, #(page)];  // rax = current page
            add x(rax), x(rax), x12, lsl #(CELL_SIZE_SHIFT); // + used_in_current * CELL_SIZE
        );
        if PAGE_DATA_OFFSET != 0 {
            monoasm_arm64!(&mut self.jit,
                mov x11, (PAGE_DATA_OFFSET as u64);
                add x(rax), x(rax), x11;
            );
        }
        self.jit.bind_label(done.clone());
        monoasm_arm64!(&mut self.jit,
            ldr x12, [x9, #(total)];
            add x12, x12, #1;
            str x12, [x9, #(total)];
        );
    }

    /// Bind the shared `alloc_cell` stub (see the field doc in
    /// `codegen.rs`): `emit_cell_acquire`, returning the fresh cell in x0,
    /// or 0 when the runtime must take over. No inner call, so the
    /// `bl`-written x30 carries the return address to `ret`. Emitted at
    /// the end of `Codegen::new`, after the allocator addresses are
    /// captured. aarch64 twin of the x86_64 stub.
    pub(in crate::codegen) fn gen_alloc_cell_stub(&mut self) {
        let rax = GP::Rax.a64().0; // x0 (result)
        let label = self.alloc_cell.clone();
        let fail = self.jit.label();
        self.jit.bind_label(label);
        self.emit_cell_acquire(&fail);
        monoasm_arm64!(&mut self.jit,
            ret;
        );
        self.jit.bind_label(fail);
        monoasm_arm64!(&mut self.jit,
            mov x(rax), (0);
            ret;
        );
    }

    /// Inline allocation of a small (`0..=ARRAY_INLINE_CAPA`) no-splat array
    /// literal: pop a recycled cell from the GC free list and initialise it
    /// directly as an inline-storage Array, falling back to the runtime
    /// `gen_array` when the free list is empty. See the x86_64
    /// `new_array_inline` for the correctness argument (young object needs no
    /// write barrier; no GC safepoint mid-build).
    fn new_array_inline(
        &mut self,
        callid: CallSiteId,
        args: SlotId,
        len: u16,
        using_fpr: UsingFpr,
    ) {
        let rax = GP::Rax.a64().0; // x0 (result)
        let lfp = GP::R14.a64().0; // x22
        let slow = self.jit.label();
        let cont = self.jit.label();
        self.emit_inline_array_cell(len as usize, &slow);
        for k in 0..len {
            let slot = SlotId(args.0 + k);
            let off = RVALUE_OFFSET_INLINE as u32 + (k as u32) * 8;
            self.a64_frame_load(12, lfp, conv(slot) as u32);
            self.a64_field_store(12, rax, off);
        }
        monoasm_arm64!(&mut self.jit, b cont;);
        self.jit.bind_label(slow);
        self.new_array_runtime(callid, using_fpr);
        self.jit.bind_label(cont);
    }

    /// rax <- Hash literal via gen_hash(vm, globals, &slot[args], len).
    /// x0 <- min/max of the `len` values at `args`, computed in place —
    /// the allocation-free `[a, b, …].min` / `.max` (`doc/escape_analysis.md`). Same call
    /// shape as `emit_new_hash`.
    pub(in crate::codegen::jitgen) fn emit_array_min_max(
        &mut self,
        base: SlotBase,
        args: SlotId,
        len: u16,
        min: MinMaxOp,
        using_fpr: UsingFpr,
    ) {
        let f = min.func() as u64;
        self.emit_fpr_save(using_fpr, false);
        monoasm_arm64!(&mut self.jit,
            mov x0, x19;              // vm
            mov x1, x20;              // globals
        );
        self.a64_caller_slot_addr(base, args, 2); // x2 = &slot[args]
        monoasm_arm64!(&mut self.jit,
            mov x3, (len as u64);
            str x30, [sp, #-16]!;
            mov x9, (f);
            blr x9;
            ldr x30, [sp], #16;
        );
        self.emit_fpr_restore(using_fpr, false);
    }

    /// x0 <- Array of the `len` slots at `src`, addressed in the frame
    /// `base` names (`AsmInst::CreateArrayFrom`).
    pub(in crate::codegen::jitgen) fn emit_create_array_from(
        &mut self,
        base: SlotBase,
        src: SlotId,
        len: u16,
        using_fpr: UsingFpr,
    ) {
        let f = runtime::create_array as *const () as u64;
        // In line when it fits the inline buffer, as `emit_create_array`.
        let rax = GP::Rax.a64().0; // x0 (result)
        let cont = self.jit.label();
        let inline = self.inline_array_ok(len as usize);
        if inline {
            let slow = self.jit.label();
            self.emit_inline_array_cell(len as usize, &slow);
            if len != 0 {
                // The window runs down from `src`.
                self.a64_caller_slot_addr(base, src, 13); // x13 = &slot[src]
            }
            for k in 0..len as u32 {
                let off = RVALUE_OFFSET_INLINE as u32 + k * 8;
                let neg = -((k * 8) as i32);
                monoasm_arm64!(&mut self.jit, ldur x12, [x13, #(neg)];);
                self.a64_field_store(12, rax, off);
            }
            monoasm_arm64!(&mut self.jit, b cont;);
            self.jit.bind_label(slow);
        }
        self.emit_fpr_save(using_fpr, false);
        self.a64_caller_slot_addr(base, src, 0); // x0 = &slot[src]
        monoasm_arm64!(&mut self.jit,
            mov x1, (len as u64);
            str x30, [sp, #-16]!;
            mov x9, (f);
            blr x9;                   // result in x0
            ldr x30, [sp], #16;
        );
        self.emit_fpr_restore(using_fpr, false);
        if inline {
            self.jit.bind_label(cont);
        }
    }

    /// x0 <- the value of `slot`, addressed in the frame `base` names
    /// (`AsmInst::LoadCallerSlot`).
    pub(in crate::codegen::jitgen) fn emit_load_caller_slot(
        &mut self,
        base: SlotBase,
        slot: SlotId,
    ) {
        self.a64_caller_slot_addr(base, slot, 0);
        monoasm_arm64!(&mut self.jit, ldr x0, [x0];);
    }

    /// x0 <- Hash literal from the `len` key/value slots at `args`.
    pub(in crate::codegen::jitgen) fn emit_new_hash(
        &mut self,
        args: SlotId,
        len: usize,
        using_fpr: UsingFpr,
    ) {
        if len <= HASH_INLINE_CAP && !self.alloc_free_head_addr.is_null() {
            self.new_hash_inline(args, len, using_fpr);
        } else {
            self.new_hash_runtime(args, len, using_fpr);
        }
    }

    /// x0 <- Hash literal via gen_hash(vm, globals, &slot[args], len).
    fn new_hash_runtime(&mut self, args: SlotId, len: usize, using_fpr: UsingFpr) {
        let lfp = GP::R14.a64().0;
        let off = args.0 as u32 * 8 + LFP_SELF as u32;
        let f = runtime::gen_hash as *const () as u64;
        self.emit_fpr_save(using_fpr, false);
        monoasm_arm64!(&mut self.jit,
            mov x0, x19;              // vm
            mov x1, x20;              // globals
        );
        self.a64_addr_sub(2, lfp, off); // x2 = &slot[args]
        monoasm_arm64!(&mut self.jit,
            mov x3, (len as u64);
            str x30, [sp, #-16]!;
            // In a helper that may run Ruby: `Executor::jit_helper_cfp`.
            ldr x10, [x19, #(EXECUTOR_CFP as u32)];
            str x10, [x19, #(EXECUTOR_JIT_HELPER_CFP as u32)];
            mov x9, (f);
            blr x9;
            str xzr, [x19, #(EXECUTOR_JIT_HELPER_CFP as u32)];
            ldr x30, [sp], #16;
        );
        self.emit_fpr_restore(using_fpr, false);
    }

    /// Inline allocation of a small (`0..=HASH_INLINE_CAP` pairs) Hash
    /// literal: pop a recycled cell from the GC free list and initialise it
    /// directly as an inline-representation Hash, with no runtime call.
    /// Fast-path conditions and the correctness argument (packed distinct
    /// keys — eql? is bit equality, no observable `#hash`; nil-nil
    /// placeholder pairs; young object needs no write barrier; no GC
    /// safepoint mid-build) are documented on the x86_64
    /// `new_hash_inline`; anything else falls back to `gen_hash`.
    fn new_hash_inline(&mut self, args: SlotId, len: usize, using_fpr: UsingFpr) {
        let rax = GP::Rax.a64().0; // x0 (result)
        let lfp = GP::R14.a64().0; // x22
        let slow = self.jit.label();
        let cont = self.jit.label();
        if len > 0 {
            // x9 = packed-value mask (`Value::is_packed_value`: heap iff
            // (bits & 0b111) == 0; monoasm's `and` is register-only).
            monoasm_arm64!(&mut self.jit,
                mov x9, #7;
            );
            for i in 0..len {
                let key = SlotId(args.0 + 2 * i as u16);
                self.a64_frame_load(12, lfp, conv(key) as u32);
                monoasm_arm64!(&mut self.jit,
                    and x11, x12, x9;
                    cbz x11, slow;
                );
            }
            for j in 1..len {
                for i in 0..j {
                    let ki = SlotId(args.0 + 2 * i as u16);
                    let kj = SlotId(args.0 + 2 * j as u16);
                    self.a64_frame_load(11, lfp, conv(ki) as u32);
                    self.a64_frame_load(12, lfp, conv(kj) as u32);
                    monoasm_arm64!(&mut self.jit,
                        cmp x11, x12;
                    );
                    self.jit.bcond_label(monoasm::Cond::Eq, &slow);
                }
            }
        }
        // 8-byte object header: flag=1 | ty=HASH<<16 | rep(len)<<24 |
        // class=HASH_CLASS<<32 (the ty_flags byte holds the inline
        // representation bits: pair count, eql?-keyed).
        let header: u64 = ((HASH_CLASS.u32() as u64) << 32)
            | ((len as u64) << 24)
            | ((ObjTy::HASH.get() as u64) << 16)
            | 1;
        self.emit_alloc_cell(CellHeader::Imm(header), &slow);
        monoasm_arm64!(&mut self.jit,
            mov x12, #0;
            str x12, [x(rax), #(RVALUE_OFFSET_VAR as u32)]; // var_table = None
        );
        for i in 0..HASH_INLINE_CAP {
            let pair = HASH_INLINE_PAIRS_OFFSET + i * HASH_INLINE_PAIR_STRIDE;
            let key_off = (pair + HASH_INLINE_KEY_OFFSET) as u32;
            let val_off = (pair + HASH_INLINE_VALUE_OFFSET) as u32;
            if i < len {
                let key = SlotId(args.0 + 2 * i as u16);
                let val = SlotId(args.0 + 2 * i as u16 + 1);
                self.a64_frame_load(12, lfp, conv(key) as u32);
                self.a64_field_store(12, rax, key_off);
                self.a64_frame_load(12, lfp, conv(val) as u32);
                self.a64_field_store(12, rax, val_off);
            } else {
                // An unused pair is nil-nil: 16 contiguous bytes, one
                // `stp` (the pattern is materialized once, at the first).
                if i == len {
                    monoasm_arm64!(&mut self.jit,
                        mov x12, (NIL_VALUE as u64);
                    );
                }
                monoasm_arm64!(&mut self.jit,
                    stp x12, x12, [x(rax), #(pair as i32)];
                );
            }
        }
        monoasm_arm64!(&mut self.jit, b cont;);
        self.jit.bind_label(slow);
        self.new_hash_runtime(args, len, using_fpr);
        self.jit.bind_label(cont);
    }

    /// rax <- Range via gen_range(start, end, vm, globals, exclude_end).
    pub(in crate::codegen::jitgen) fn emit_new_range(
        &mut self,
        start: SlotId,
        end: SlotId,
        exclude_end: bool,
        using_fpr: UsingFpr,
    ) {
        let lfp = GP::R14.a64().0;
        let soff = start.0 as u32 * 8 + LFP_SELF as u32;
        let eoff = end.0 as u32 * 8 + LFP_SELF as u32;
        let f = runtime::gen_range as *const () as u64;
        self.emit_fpr_save(using_fpr, false);
        self.a64_frame_load(0, lfp, soff); // x0 = start value
        self.a64_frame_load(1, lfp, eoff); // x1 = end value
        monoasm_arm64!(&mut self.jit,
            mov x2, x19;              // vm
            mov x3, x20;              // globals
            mov x4, (exclude_end as u64);
            str x30, [sp, #-16]!;
            // In a helper that may run Ruby: `Executor::jit_helper_cfp`.
            ldr x10, [x19, #(EXECUTOR_CFP as u32)];
            str x10, [x19, #(EXECUTOR_JIT_HELPER_CFP as u32)];
            mov x9, (f);
            blr x9;
            str xzr, [x19, #(EXECUTOR_JIT_HELPER_CFP as u32)];
            ldr x30, [sp], #16;
        );
        self.emit_fpr_restore(using_fpr, false);
    }

    /// x0 <- Range(start, end, exclude_end) of an elided object
    /// (`AsmInst::CreateRange`); twin of x86 `emit_create_range`.
    pub(in crate::codegen::jitgen) fn emit_create_range(
        &mut self,
        start: RangeEnd,
        end: RangeEnd,
        exclude_end: bool,
        using_fpr: UsingFpr,
    ) {
        let f = runtime::create_range as *const () as u64;
        self.emit_fpr_save(using_fpr, false);
        self.a64_load_range_end(0, start);
        self.a64_load_range_end(1, end);
        monoasm_arm64!(&mut self.jit,
            mov x2, (exclude_end as u64);
            str x30, [sp, #-16]!;
            mov x9, (f);
            blr x9;
            ldr x30, [sp], #16;
        );
        self.emit_fpr_restore(using_fpr, false);
    }

    /// `cmp x0, endpoint` through x9 (twin of x86 `cmp_range_end`): false
    /// for a nil endpoint, which bounds nothing.
    fn a64_cmp_range_end(&mut self, end: RangeEnd) -> bool {
        match end {
            RangeEnd::Const(v) if v.is_nil() => false,
            end => {
                self.a64_load_range_end(9, end);
                monoasm_arm64!(&mut self.jit, cmp x0, x9;);
                true
            }
        }
    }

    /// x0 <- `Value::bool((start..end).include?(arg))` on an elided Range
    /// (`AsmInst::RangeCover`); twin of x86 `emit_range_cover`.
    #[allow(clippy::too_many_arguments)]
    pub(in crate::codegen::jitgen) fn emit_range_cover(
        &mut self,
        start: RangeEnd,
        end: RangeEnd,
        exclude_end: bool,
        arg: SlotId,
        fid: FuncId,
        inline: bool,
        pure: bool,
        flags: bool,
        using_fpr: UsingFpr,
    ) {
        let lfp = GP::R14.a64().0;
        let f = runtime::range_cover as *const () as u64;
        let slow = self.jit.label();
        let no = self.jit.label();
        let exit = self.jit.label();
        debug_assert!(!pure || inline);
        debug_assert!(!flags || pure);
        if flags {
            // The flags of the last compare are the answer
            // (`range_cover_flags_kind`); a failed start compare sets
            // flags reading false for `lt` / `le` (1 - 0: N = Z = V = 0).
            self.a64_frame_load(0, lfp, conv(arg) as u32);
            let has_end = !matches!(end, RangeEnd::Const(v) if v.is_nil());
            if self.a64_cmp_range_end(start) && has_end {
                let cont = self.jit.label();
                self.jit.bcond_label(monoasm::Cond::Ge, &cont);
                monoasm_arm64!(&mut self.jit,
                    mov x9, #(1);
                    cmp x9, #(0);
                    b exit;
                cont:
                );
            }
            self.a64_cmp_range_end(end);
            self.jit.bind_label(exit);
            return;
        }
        if inline {
            self.a64_frame_load(0, lfp, conv(arg) as u32);
            if !pure {
                monoasm_arm64!(&mut self.jit, tbz x0, #(0), slow;);
            }
            if self.a64_cmp_range_end(start) {
                self.jit.bcond_label(monoasm::Cond::Lt, &no);
            }
            if self.a64_cmp_range_end(end) {
                let cond = if exclude_end {
                    monoasm::Cond::Ge
                } else {
                    monoasm::Cond::Gt
                };
                self.jit.bcond_label(cond, &no);
            }
            monoasm_arm64!(&mut self.jit,
                mov x0, (TRUE_VALUE);
                b exit;
            no:
                mov x0, (FALSE_VALUE);
                b exit;
            );
        }
        if pure {
            self.jit.bind_label(slow);
            self.jit.bind_label(exit);
            return;
        }
        self.jit.bind_label(slow);
        self.emit_fpr_save(using_fpr, false);
        self.a64_load_range_end(2, start);
        self.a64_load_range_end(3, end);
        self.a64_frame_load(4, lfp, conv(arg) as u32);
        monoasm_arm64!(&mut self.jit,
            mov x0, x19;              // vm
            mov x1, x20;              // globals
            mov x5, (runtime::range_op_info(fid, exclude_end));
            str x30, [sp, #-16]!;
            mov x9, (f);
            blr x9;
            ldr x30, [sp], #16;
        );
        self.emit_fpr_restore(using_fpr, false);
        self.jit.bind_label(exit);
    }

    /// x0 <- `(start..end).op` on an elided Range through
    /// `runtime::range_op_fn(op)` (`AsmInst::RangeOp`).
    pub(in crate::codegen::jitgen) fn emit_range_op(
        &mut self,
        op: ElementsOp,
        start: RangeEnd,
        end: RangeEnd,
        exclude_end: bool,
        fid: FuncId,
        using_fpr: UsingFpr,
    ) {
        let f = runtime::range_op_fn(op) as u64;
        self.emit_fpr_save(using_fpr, false);
        self.a64_load_range_end(2, start);
        self.a64_load_range_end(3, end);
        monoasm_arm64!(&mut self.jit,
            mov x0, x19;              // vm
            mov x1, x20;              // globals
            mov x4, (runtime::range_op_info(fid, exclude_end));
            str x30, [sp, #-16]!;
            mov x9, (f);
            blr x9;
            ldr x30, [sp], #16;
        );
        self.emit_fpr_restore(using_fpr, false);
    }

    /// rax <- `src` coerced to an Array: load slot `src`; if already an Array
    /// keep it, otherwise call runtime::to_a(vm, globals, val). Mirrors x86 to_a.
    pub(in crate::codegen::jitgen) fn emit_to_a(
        &mut self,
        src: SlotId,
        using_fpr: UsingFpr,
        dst: SlotId,
        deopt: DestLabel,
        version: u32,
        pc: BytecodePtr,
    ) {
        let lfp = GP::R14.a64().0;
        let off = src.0 as u32 * 8 + LFP_SELF as u32;
        let toa = self.jit.label();
        let exit = self.jit.label();
        // Reserve the FP-pool save area for the whole sequence; both the
        // already-Array fast path and the to_a C call fall through to the
        // matching restore, so sp stays balanced either way.
        self.emit_fpr_save(using_fpr, false);
        self.a64_frame_load(0, lfp, off); // val (rax)
        self.a64_guard_rvalue(GP::Rax.a64().0, ARRAY_CLASS, &toa); // not Array -> toa
        monoasm_arm64!(&mut self.jit, b exit;); // already Array
        let f = runtime::to_a as *const () as u64;
        monoasm_arm64!(&mut self.jit,
            toa:
            mov x2, x0;             // val
            mov x0, x19;            // vm
            mov x1, x20;            // globals
            str x30, [sp, #-16]!;
            // The instruction's pc, for the helper (`Executor::site_pc`).
            mov x10, (pc.as_ptr() as u64);
            str x10, [x19, #(EXECUTOR_SITE_PC as u32)];
            // In a helper that may run Ruby: `Executor::jit_helper_cfp`.
            ldr x10, [x19, #(EXECUTOR_CFP as u32)];
            str x10, [x19, #(EXECUTOR_JIT_HELPER_CFP as u32)];
            mov x9, (f);
            blr x9;                 // result in x0
            str xzr, [x19, #(EXECUTOR_JIT_HELPER_CFP as u32)];
            ldr x30, [sp], #16;
        );
        // An error is the main line's to handle. Otherwise the Ruby
        // `to_a` ran may have redefined a basic operator (#2198): the
        // exit sees the result in `dst`, past the FPR restore.
        let flag_addr = self
            .jit
            .get_label_address(&self.bop_redefined_flags)
            .as_ptr() as u64;
        let bop = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            cbz x0, exit;
            mov x9, (flag_addr);
            ldr w9, [x9];
            mov x10, (version as u64);
            cmp x9, x10;
        );
        self.jit.bcond_label(monoasm::Cond::Ne, &bop);
        monoasm_arm64!(&mut self.jit,
            exit:
        );
        self.emit_fpr_restore(using_fpr, false);
        // The slow path, out of line.
        let done = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            b done;
            bop:
        );
        self.emit_fpr_restore(using_fpr, false);
        self.a64_frame_store(0, lfp, dst.0 as u32 * 8 + LFP_SELF as u32);
        monoasm_arm64!(&mut self.jit,
            b deopt;
            done:
        );
    }

    /// rax <- `runtime::jit_block_code(vm, globals, [src], set, pc)`.
    /// Mirrors x86 `emit_block_code`: with `general`, the block goes to
    /// `dst`, `nil` and a Proc pass inline, and the call, which may fail or
    /// run Ruby, is followed by the error check and the basic-op check
    /// against `version`.
    pub(in crate::codegen::jitgen) fn emit_block_code(
        &mut self,
        src: SlotId,
        set: RefinementSetId,
        pc: BytecodePtr,
        using_fpr: UsingFpr,
        general: Option<(SlotId, DestLabel, u32, DestLabel)>,
    ) {
        let lfp = GP::R14.a64().0;
        let off = src.0 as u32 * 8 + LFP_SELF as u32;
        let Some((dst, deopt, version, error)) = general else {
            self.a64_frame_load(2, lfp, off); // val
            self.a64_block_code_call(set, pc, using_fpr);
            return;
        };
        let dst_off = dst.0 as u32 * 8 + LFP_SELF as u32;
        let packed = self.jit.label();
        let call = self.jit.label();
        let exit = self.jit.label();
        self.a64_frame_load(0, lfp, off); // val (rax)
        monoasm_arm64!(&mut self.jit,
            mov x9, #7;
            and x9, x0, x9;
            cbnz x9, packed;                 // an immediate
            ldrb w9, [x0, #(RVALUE_OFFSET_TY as u32)];
            cmp x9, #(ObjTy::PROC.get() as u32);
        );
        self.jit.bcond_label(monoasm::Cond::Eq, &exit);
        monoasm_arm64!(&mut self.jit,
            b call;
            packed:
            cmp x0, #(NIL_VALUE as u32);
        );
        self.jit.bcond_label(monoasm::Cond::Eq, &exit);
        monoasm_arm64!(&mut self.jit,
            call:
            mov x2, x0;
        );
        self.a64_block_code_call(set, pc, using_fpr);
        // The Ruby `to_proc` ran may have redefined a basic operator
        // (#2198).
        let flag_addr = self
            .jit
            .get_label_address(&self.bop_redefined_flags)
            .as_ptr() as u64;
        monoasm_arm64!(&mut self.jit,
            cbz x0, error;
        );
        self.a64_frame_store(0, lfp, dst_off);
        monoasm_arm64!(&mut self.jit,
            mov x9, (flag_addr);
            ldr w9, [x9];
            mov x10, (version as u64);
            cmp x9, x10;
        );
        let done = self.jit.label();
        self.jit.bcond_label(monoasm::Cond::Eq, &done);
        monoasm_arm64!(&mut self.jit,
            b deopt;
            exit:
        );
        if dst != src {
            self.a64_frame_store(0, lfp, dst_off);
        }
        monoasm_arm64!(&mut self.jit,
            done:
        );
    }

    /// x0 <- `runtime::jit_block_code(vm, globals, x2, set, pc)`.
    fn a64_block_code_call(&mut self, set: RefinementSetId, pc: BytecodePtr, using_fpr: UsingFpr) {
        self.emit_fpr_save(using_fpr, false);
        let f = runtime::jit_block_code as *const () as u64;
        let set = set.get() as u64;
        let pc = pc.as_ptr() as u64;
        monoasm_arm64!(&mut self.jit,
            mov x0, x19;            // vm
            mov x1, x20;            // globals
            mov x3, (set);
            mov x4, (pc);
            str x30, [sp, #-16]!;
            // In a helper that may run Ruby: `Executor::jit_helper_cfp`.
            ldr x10, [x19, #(EXECUTOR_CFP as u32)];
            str x10, [x19, #(EXECUTOR_JIT_HELPER_CFP as u32)];
            mov x9, (f);
            blr x9;                 // result in x0
            str xzr, [x19, #(EXECUTOR_JIT_HELPER_CFP as u32)];
            ldr x30, [sp], #16;
        );
        self.emit_fpr_restore(using_fpr, false);
    }

    /// rax <- a deep copy of literal `v` (a fresh mutable object per
    /// evaluation). Mirrors x86 `deepcopy_literal`.
    ///
    /// A short all-immediate Array literal (`[1, 2]` and friends, which
    /// `bytecodegen` bakes as a constant rather than compiling to
    /// `NewArray`) is copied inline: its deep copy is just a header, the
    /// inline length, and the element words. Everything else calls
    /// `value_deep_copy`.
    pub(in crate::codegen::jitgen) fn emit_deep_copy_lit(&mut self, v: Value, using_fpr: UsingFpr) {
        if self.emit_inline_string_lit(v, using_fpr) {
            return;
        }
        if self.emit_heap_array_lit(v, using_fpr) {
            return;
        }
        if let Some(elems) = v
            .inline_copyable_array()
            .filter(|_| !self.alloc_free_head_addr.is_null())
        {
            let rax = GP::Rax.a64().0; // x0 (result)
            let slow = self.jit.label();
            let cont = self.jit.label();
            self.emit_alloc_cell(CellHeader::NewbornOf(v.id()), &slow);
            monoasm_arm64!(&mut self.jit,
                mov x12, #0;
                str x12, [x(rax), #(RVALUE_OFFSET_VAR as u32)]; // var_table = None
                mov x12, (elems.len() as u64);
                str x12, [x(rax), #(RVALUE_OFFSET_ARY_CAPA as u32)]; // inline length
            );
            for (k, e) in elems.iter().enumerate() {
                let off = RVALUE_OFFSET_INLINE as u32 + (k as u32) * 8;
                monoasm_arm64!(&mut self.jit,
                    mov x12, (e.id());
                    str x12, [x(rax), #(off)];
                );
            }
            monoasm_arm64!(&mut self.jit, b cont;);
            self.jit.bind_label(slow);
            self.deep_copy_lit_call(v, using_fpr);
            self.jit.bind_label(cont);
            return;
        }
        self.deep_copy_lit_call(v, using_fpr);
    }

    ///
    /// aarch64 twin of the x86 `emit_heap_array_lit`: an all-immediate
    /// Array literal too long for the inline buffer gets its cell and
    /// header inline and its body (the exact-size element buffer) from
    /// `Value::fill_immediate_array_cell`, instead of `value_deep_copy`.
    ///
    fn emit_heap_array_lit(&mut self, v: Value, using_fpr: UsingFpr) -> bool {
        if self.alloc_free_head_addr.is_null() || !v.heap_copyable_array() {
            return false;
        }
        let slow = self.jit.label();
        let cont = self.jit.label();
        // x0 (= rax) <- the fresh cell, which is the call's first argument.
        self.emit_alloc_cell(CellHeader::NewbornOf(v.id()), &slow);
        let f = Value::fill_immediate_array_cell as *const () as u64;
        self.emit_fpr_save(using_fpr, false);
        monoasm_arm64!(&mut self.jit,
            mov x1, (v.id());
            str x30, [sp, #-16]!;
            mov x9, (f);
            blr x9;            // result (the cell) in x0 (= rax)
            ldr x30, [sp], #16;
        );
        self.emit_fpr_restore(using_fpr, false);
        monoasm_arm64!(&mut self.jit, b cont;);
        self.jit.bind_label(slow);
        self.deep_copy_lit_call(v, using_fpr);
        self.jit.bind_label(cont);
        true
    }

    ///
    /// aarch64 twin of the x86 `emit_inline_string_lit`: a String
    /// literal whose bytes fit the copy's own inline buffer is built in
    /// the fresh cell instead of going through `value_deep_copy`.
    ///
    fn emit_inline_string_lit(&mut self, v: Value, using_fpr: UsingFpr) -> bool {
        if self.alloc_free_head_addr.is_null() || crate::value::debug_frozen_string_log() {
            return false;
        }
        let Some(data) = v.inline_copyable_string() else {
            return false;
        };
        self.emit_short_string(CellHeader::NewbornOf(v.id()), data, |this| {
            this.deep_copy_lit_call(v, using_fpr);
        });
        true
    }

    /// Resolve GP::Rsi through this VM's permanent or dynamic name cache.
    /// Symbol#name returns the cached Value; Symbol#to_s makes a fresh copy.
    pub(crate) fn emit_symbol_name(&mut self, copy: bool, using_fpr: UsingFpr) {
        use crate::globals::{SYMBOL_PAGE_BITS, SYMBOL_PAGES_OFFSET};
        use crate::id_table::{CHUNK_BITS, DYNAMIC_BASE, PAGE_BITS};
        let resolved = self.jit.label();
        let slow = self.jit.label();
        let done = self.jit.label();
        let chunks = self.symbol_chunks_addr;
        if chunks != 0 && (!copy || !self.alloc_free_head_addr.is_null()) {
            let dynamic = self.jit.label();
            let slot = self.jit.label();
            monoasm_arm64!(&mut self.jit,
                lsr x0, x3, #32;
                mov x9, (DYNAMIC_BASE as u64);
                cmp x0, x9;
                b.hs dynamic;
                lsr x1, x0, #(SYMBOL_PAGE_BITS);
                mov x2, (SYMBOL_PAGES_OFFSET as u64);
                add x2, x20, x2;
                ldr x9, [x2, #(MONOVEC_LEN as u32)];
                cmp x1, x9;
                b.hs slow;
                ldr x2, [x2, #(MONOVEC_PTR as u32)];
                ldr x2, [x2, x1, lsl #3];
                mov x9, ((1u64 << SYMBOL_PAGE_BITS) - 1);
                and x0, x0, x9;
                b slot;
            );
            self.jit.bind_label(dynamic);
            monoasm_arm64!(&mut self.jit,
                sub x0, x0, x9;
                lsr x1, x0, #(PAGE_BITS + CHUNK_BITS);
                mov x2, (chunks as u64);
                ldr x9, [x2, #(MONOVEC_LEN as u32)];
                cmp x1, x9;
                b.hs slow;
                ldr x2, [x2, #(MONOVEC_PTR as u32)];
                ldr x2, [x2, x1, lsl #3];
                cbz x2, slow;
                lsr x1, x0, #(PAGE_BITS);
                mov x9, ((1u64 << CHUNK_BITS) - 1);
                and x1, x1, x9;
                ldr x2, [x2, x1, lsl #3];
                mov x9, ((1u64 << PAGE_BITS) - 1);
                and x0, x0, x9;
            );
            self.jit.bind_label(slot);
            monoasm_arm64!(&mut self.jit,
                cbz x2, slow;
                ldr x2, [x2, x0, lsl #3];
                cbz x2, slow;
            );
            if copy {
                self.emit_fstring_copy(true, &resolved);
                monoasm_arm64!(&mut self.jit, b done;);
            } else {
                monoasm_arm64!(&mut self.jit,
                    mov x0, x2;
                    b done;
                );
            }
        }
        let f = if copy {
            crate::builtins::symbol::runtime_symbol_to_string as *const () as u64
        } else {
            crate::builtins::symbol::runtime_symbol_name as *const () as u64
        };
        self.jit.bind_label(slow);
        monoasm_arm64!(&mut self.jit, mov x2, #0;);
        self.jit.bind_label(resolved);
        self.emit_fpr_save(using_fpr, false);
        monoasm_arm64!(&mut self.jit,
            mov x0, x20;
            mov x1, x3;
            str x30, [sp, #-16]!;
            mov x9, (f);
            blr x9;
            ldr x30, [sp], #16;
        );
        self.emit_fpr_restore(using_fpr, false);
        self.jit.bind_label(done);
    }

    /// GP::Rdx holds an exact String. A var table requires generic dup
    /// (copy hooks and finalizers), so exit before clobbering any state.
    pub(crate) fn emit_string_dup(&mut self, using_fpr: UsingFpr, deopt: &DestLabel) {
        let slow = self.jit.label();
        let done = self.jit.label();
        let f = crate::builtins::kernel::dup_bare_string as *const () as u64;
        let deopt = deopt.clone();
        monoasm_arm64!(&mut self.jit,
            ldr x9, [x2, #(RVALUE_OFFSET_VAR as u32)];
            cbnz x9, deopt;
        );
        if !self.alloc_free_head_addr.is_null() {
            self.emit_fstring_copy(false, &slow);
            monoasm_arm64!(&mut self.jit, b done;);
        }
        self.jit.bind_label(slow);
        self.emit_fpr_save(using_fpr, false);
        monoasm_arm64!(&mut self.jit,
            mov x0, x2;
            str x30, [sp, #-16]!;
            mov x9, (f);
            blr x9;
            ldr x30, [sp], #16;
        );
        self.emit_fpr_restore(using_fpr, false);
        self.jit.bind_label(done);
    }

    /// Only process fstrings are guaranteed to own terminated buffers.
    fn guard_process_fstring(&mut self, slow: &DestLabel) {
        use crate::rvalue::PROCESS_FSTRING_MASK;
        let slow = slow.clone();
        monoasm_arm64!(&mut self.jit,
            ldr x9, [x2];
            mov x11, (PROCESS_FSTRING_MASK as u64);
            and x9, x9, x11;
            cmp x9, x11;
            b.ne slow;
        );
    }

    /// Copy GP::Rdx into a new String in GP::Rax. Symbol#to_s also
    /// accepts inline VM-local names. For dup, require a process fstring
    /// even on the inline path. The source survives allocator refill.
    fn emit_fstring_copy(&mut self, chilled: bool, slow: &DestLabel) {
        use crate::rvalue::{STRING_SHARED_ROOT_OFFSET, STRING_SHARED_TAG};
        let header = if chilled {
            RValue::symbol_string_header()
        } else {
            self.guard_process_fstring(slow);
            RValue::dup_string_header()
        };
        let long = self.jit.label();
        let tail = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            ldr x9, [x2, #(RVALUE_OFFSET_ARY_CAPA as u32)];
            cmp x9, #(STRING_INLINE_CAP as u32 + 1);
            b.hs long;
        );
        // The non-collecting stub preserves x2 (name) and x3.
        self.emit_alloc_cell(CellHeader::Imm(header), slow);
        monoasm_arm64!(&mut self.jit,
            mov x9, #0;
            str x9, [x0, #(RVALUE_OFFSET_VAR as u32)];
        );
        for off in (RVALUE_OFFSET_ARY_CAPA..crate::rvalue::STRING_TY_OFFSET).step_by(8) {
            monoasm_arm64!(&mut self.jit,
                ldr x9, [x2, #(off as u32)];
                str x9, [x0, #(off as u32)];
            );
        }
        monoasm_arm64!(&mut self.jit, b tail;);
        self.jit.bind_label(long);
        if chilled {
            self.guard_process_fstring(slow);
        }
        self.emit_alloc_cell(CellHeader::Imm(header), slow);
        monoasm_arm64!(&mut self.jit,
            mov x9, #0;
            str x9, [x0, #(RVALUE_OFFSET_VAR as u32)];
            mov x9, (STRING_SHARED_TAG as u64);
            str x9, [x0, #(RVALUE_OFFSET_ARY_CAPA as u32)];
            ldr x9, [x2, #(RVALUE_OFFSET_HEAP_PTR as u32)];
            str x9, [x0, #(RVALUE_OFFSET_HEAP_PTR as u32)];
            ldr x9, [x2, #(RVALUE_OFFSET_HEAP_LEN as u32)];
            str x9, [x0, #(RVALUE_OFFSET_HEAP_LEN as u32)];
            str x2, [x0, #(STRING_SHARED_ROOT_OFFSET as u32)];
        );
        self.jit.bind_label(tail);
        monoasm_arm64!(&mut self.jit,
            ldr x9, [x2, #(crate::rvalue::STRING_TY_OFFSET as u32)];
            mov x11, (0xffffffu64);
            and x9, x9, x11;
            str x9, [x0, #(crate::rvalue::STRING_TY_OFFSET as u32)];
        );
    }

    pub(crate) fn emit_symbol_to_s(
        &mut self,
        sym: Value,
        data: (Vec<u8>, crate::value::Encoding, u8),
        using_fpr: UsingFpr,
    ) {
        let header = CellHeader::Imm(RValue::symbol_string_header());
        self.emit_short_string(header, data, |this| {
            let f = crate::builtins::symbol::symbol_to_string as *const () as u64;
            this.emit_fpr_save(using_fpr, false);
            monoasm_arm64!(&mut this.jit,
                mov x0, (sym.id());
                str x30, [sp, #-16]!;
                mov x9, (f);
                blr x9;
                ldr x30, [sp], #16;
            );
            this.emit_fpr_restore(using_fpr, false);
        });
    }

    fn emit_short_string(
        &mut self,
        header: CellHeader,
        (bytes, ty, cr): (Vec<u8>, crate::value::Encoding, u8),
        fallback: impl FnOnce(&mut Self),
    ) {
        if self.alloc_free_head_addr.is_null() {
            fallback(self);
            return;
        }
        let rax = GP::Rax.a64().0; // x0 (result)
        let slow = self.jit.label();
        let cont = self.jit.label();
        self.emit_alloc_cell(header, &slow);
        monoasm_arm64!(&mut self.jit,
            mov x12, #0;
            str x12, [x(rax), #(RVALUE_OFFSET_VAR as u32)]; // var_table = None
            mov x12, (bytes.len() as u64);
            // The inline `SmallVec`'s capacity slot holds its length.
            str x12, [x(rax), #(RVALUE_OFFSET_ARY_CAPA as u32)];
        );
        // Whole words, zero-padded past the end: the tail bytes sit
        // beyond the recorded length inside the same inline buffer.
        for (k, chunk) in bytes.chunks(8).enumerate() {
            let mut word = [0u8; 8];
            word[..chunk.len()].copy_from_slice(chunk);
            let off = RVALUE_OFFSET_INLINE as u32 + (k as u32) * 8;
            let w = u64::from_le_bytes(word);
            monoasm_arm64!(&mut self.jit,
                mov x12, (w);
                str x12, [x(rax), #(off)];
            );
        }
        monoasm_arm64!(&mut self.jit,
            mov x12, (crate::rvalue::string_tail_word(ty, cr));
            str x12, [x(rax), #(crate::rvalue::STRING_TY_OFFSET as u32)];
            b cont;
        );
        self.jit.bind_label(slow);
        fallback(self);
        self.jit.bind_label(cont);
    }

    fn deep_copy_lit_call(&mut self, v: Value, using_fpr: UsingFpr) {
        let imm = v.id();
        let f = v.literal_copy_fn() as *const () as u64;
        self.emit_fpr_save(using_fpr, false);
        monoasm_arm64!(&mut self.jit,
            mov x0, (imm);
            str x30, [sp, #-16]!;
            mov x9, (f);
            blr x9;            // result in x0 (= rax)
            ldr x30, [sp], #16;
        );
        self.emit_fpr_restore(using_fpr, false);
    }

    // ---- floating-point transfer primitives (aarch64) ---------------------
    // Operands resolve through the spill-aware accessors above (`a64_fpr_read`/
    // `_wtmp`/`_load`/`_save`/`_commit`). All return bool; `base` is the spill
    // base.

    /// Save the live FP pool registers (D2..) below sp before a C-call.
    /// With `cont`, the 16-byte continuation frame is reserved at the
    /// bottom (`[sp, sp+16)`) and the fp saves are placed *above* it,
    /// so the call-site pc store (`ContFramePc`, `[sp]`) and the
    /// callee never touch a live saved float.
    pub(in crate::codegen::jitgen) fn emit_fpr_save(&mut self, using_fpr: UsingFpr, cont: bool) {
        if using_fpr.not_any() && !cont {
            return;
        }
        let pad = if cont { CONTINUATION_FRAME_SIZE } else { 0 } as u32;
        let sp_offset = using_fpr.offset() as u32 + pad;
        monoasm_arm64!(&mut self.jit, sub sp, sp, #(sp_offset););
        let mut i = 0u32;
        for (xi, b) in using_fpr.iter().enumerate() {
            if *b {
                let pr = xi as u32 + 2;
                let ofs = pad + 8 * i;
                monoasm_arm64!(&mut self.jit, str d(pr), [sp, #(ofs)];);
                i += 1;
            }
        }
    }

    /// Restore the live FP pool registers and pop the save area after a C-call.
    pub(in crate::codegen::jitgen) fn emit_fpr_restore(&mut self, using_fpr: UsingFpr, cont: bool) {
        if using_fpr.not_any() && !cont {
            return;
        }
        let pad = if cont { CONTINUATION_FRAME_SIZE } else { 0 } as u32;
        let sp_offset = using_fpr.offset() as u32 + pad;
        let mut i = 0u32;
        for (xi, b) in using_fpr.iter().enumerate() {
            if *b {
                let pr = xi as u32 + 2;
                let ofs = pad + 8 * i;
                monoasm_arm64!(&mut self.jit, ldr d(pr), [sp, #(ofs)];);
                i += 1;
            }
        }
        monoasm_arm64!(&mut self.jit, add sp, sp, #(sp_offset););
    }

    /// Reload the live FP pool registers from the save area *without* popping
    /// it. Used inside a multi-C-call emit (class_def) whose save area must
    /// persist across several clobbering calls: the pool regs are reloaded
    /// before each intermediate side-exit branch (whose handler reads the pool
    /// *registers*), while the save area itself is popped only once at the end
    /// via `emit_fpr_restore`. No-op when the pool is empty.
    fn a64_fpr_reload(&mut self, using_fpr: UsingFpr) {
        let mut i = 0u32;
        for (xi, b) in using_fpr.iter().enumerate() {
            if *b {
                let pr = xi as u32 + 2;
                let ofs = 8 * i;
                monoasm_arm64!(&mut self.jit, ldr d(pr), [sp, #(ofs)];);
                i += 1;
            }
        }
    }

    /// Method epilogue: the result is already in x0; tear down the frame and
    /// return (matches the VM's `a64_op_ret`: `mov sp,x29; ldp; ret`).
    pub(in crate::codegen::jitgen) fn emit_ret(&mut self, check_deferred: bool) {
        debug_assert_eq!(0, fdisp(), "a frameless body has no method return");
        // Mirror of x86 `emit_ret`'s #1186 gate; x0 (the return value) is
        // saved around the call, x30 is dead (the epilogue reloads it).
        if check_deferred {
            let no_defer = self.jit.label();
            let f = runtime::discard_deferred_on_ret as *const () as u64;
            monoasm_arm64!(&mut self.jit,
                ldr x10, [x19, #(EXECUTOR_DEFERRED_TOP as u32)];
                cmp x10, x22;
                b.ne no_defer;
                str x0, [sp, #-16]!;
                mov x0, x19;
                mov x9, (f);
                blr x9;
                ldr x0, [sp], #16;
                no_defer:
            );
        }
        monoasm_arm64!(&mut self.jit,
            mov sp, x29;
            ldp x29, x30, [sp], #16;
            ret;
        );
    }

    /// Return through the method-return path, resuming the caller at `pc + 1`.
    pub(in crate::codegen::jitgen) fn emit_method_ret(
        &mut self,
        pc: BytecodePtr,
        loop_jit_spill_bytes: usize,
    ) {
        self.a64_method_ret(pc, loop_jit_spill_bytes);
    }

    /// Non-local exit through the block-break path (a `break` out of a block).
    pub(in crate::codegen::jitgen) fn emit_block_break(
        &mut self,
        pc: BytecodePtr,
        loop_jit_spill_bytes: usize,
    ) {
        self.a64_block_break(pc, loop_jit_spill_bytes);
    }

    /// Store the call-site pc into the outgoing cont-frame slot
    /// (`[sp]` = the callee frame's CFP+24). The 16-byte region was
    /// reserved by the preceding cont-mode `FprSave`, whose fp saves
    /// sit above it — so this is a plain store, no sp adjustment.
    /// See `AsmInst::ContFramePc`.
    pub(in crate::codegen) fn emit_cont_frame_pc(
        &mut self,
        call_site_pc: u64,
        window: Option<ISeqId>,
    ) {
        let pc = match window {
            Some(iseq) => {
                let iseq: usize = iseq.into();
                monoasm_arm64!(&mut self.jit,
                    mov x10, (iseq as u64);
                    str x10, [sp, #8];
                );
                call_site_pc | crate::executor::LEAF_CALL_PC_TAG
            }
            None => call_site_pc,
        };
        monoasm_arm64!(&mut self.jit,
            mov x10, (pc);
            str x10, [sp];
        );
    }

    /// Inline-cache class-version guard: deopt if the global class version moved
    /// since compilation (compared against the unit's patchable snapshot word,
    /// so a salvage can heal the unit in place). x86's `with_recovery`
    /// (resume-in-place) is still not ported — a salvaged miss deopts once.
    pub(in crate::codegen::jitgen) fn emit_guard_class_version(
        &mut self,
        class_version: DestLabel,
        position: Option<BytecodePtr>,
        with_recovery: bool,
        deopt: DestLabel,
    ) {
        // On a class-version miss, recompile (loop → `jit_recompile_loop`,
        // method → `jit_recompile_method`) then resume via the deopt side exit,
        // instead of deopting to the VM forever: `insert_method` bumps the
        // global class version on any `def`, so without this a hot JIT'd method
        // is stranded in the interpreter for the rest of the process after any
        // unrelated method definition. Mirrors x86 `guard_class_version` and the
        // aarch64 `GuardClassVersionSpecialized` twin; no counter — the
        // recompile bakes in the new version, so the guard won't re-fire.
        //
        // With `with_recovery` (a method-entry guard, `position == None`) the
        // miss goes through `jit_recompile_method_with_recovery`, whose
        // salvage arm re-validates the unit's assumptions and re-stamps its
        // version word without recompiling; on that arm (x0 == 2) control
        // jumps straight back to the guarded fall-through and the invocation
        // continues in compiled code — the x86 `with_recovery` jump-back.
        // Otherwise (recompiled, x0 == 1; or a recompile panic, x0 == 0 with
        // a FatalError set on vm) fall to the deopt, where the interpreter
        // resumes — or propagates the fatal — exactly as before.
        //
        // The miss path is out of line (`a64_cold_stub`): the hot path is
        // the compare and one `b.ne`.
        let recover = with_recovery && position.is_none();
        // Only when it is used: `JitMemory` keeps every label until it is
        // bound.
        let done = recover.then(|| self.jit.label());
        let miss = {
            let done = done.clone();
            let unit_word = class_version.clone();
            self.a64_cold_stub(move |cg| {
                if let Some(done) = done {
                    cg.a64_call_recompile_with_recovery(
                        RecompileReason::ClassVersionGuardFailed,
                        &unit_word,
                    );
                    let recompiled = cg.jit.label();
                    monoasm_arm64!(&mut cg.jit,
                        cmp x0, #2;
                    );
                    cg.jit.bcond_label(monoasm::Cond::Ne, &recompiled);
                    monoasm_arm64!(&mut cg.jit, b done;); // salvaged -> resume in place
                    cg.jit.bind_label(recompiled);
                } else {
                    cg.a64_call_recompile(position, RecompileReason::ClassVersionGuardFailed);
                }
                monoasm_arm64!(&mut cg.jit, b deopt;); // recompiled -> resume via deopt
            })
        };
        self.a64_guard_class_version(&class_version, &miss); // version mismatch -> miss
        if let Some(done) = done {
            self.jit.bind_label(done);
        }
    }

    /// Recompile-or-deopt point. Counter-gates a one-shot recompile, then falls
    /// through to the deopt side exit. A `Whole` target calls
    /// `jit_recompile_method` (`position` = None) / `jit_recompile_loop`
    /// (`position` = Some loop-pc); a `Specialized` target calls
    /// `jit_recompile_specialized` on its `specialized_info` slot. Mirrors x86
    /// `side_exit_with_label`'s recompile arm.
    pub(in crate::codegen::jitgen) fn emit_recompile_deopt(
        &mut self,
        target: RecompileTarget,
        deopt: &DestLabel,
        error: Option<&DestLabel>,
        reason: RecompileReason,
    ) {
        let counter = Box::into_raw(Box::new(match target {
            RecompileTarget::Whole(_) => COUNT_DEOPT_RECOMPILE,
            RecompileTarget::Specialized(_) => COUNT_DEOPT_RECOMPILE_SPECIALIZED,
        })) as u64;
        self.emit_recompile_deopt_on(target, deopt, error, reason, counter);
    }

    /// Main-body recompile point (`AsmInst::RecompileDeopt`): like a
    /// `Whole` [`Self::emit_recompile_deopt`], but every such exit of the unit
    /// draws on the unit's one shared budget word
    /// (`Codegen::unit_recompile_counter`, see `unit_recompile_budget`).
    pub(in crate::codegen::jitgen) fn emit_unit_recompile_deopt(
        &mut self,
        position: Option<BytecodePtr>,
        deopt: &DestLabel,
        error: Option<&DestLabel>,
        reason: RecompileReason,
    ) {
        let counter = self
            .unit_recompile_counter
            .expect("RecompileDeopt lowered outside jit_compile");
        self.emit_recompile_deopt_on(
            RecompileTarget::Whole(position),
            deopt,
            error,
            reason,
            counter,
        );
    }

    /// The body of [`Self::emit_recompile_deopt`] over the counter word at
    /// `counter`.
    fn emit_recompile_deopt_on(
        &mut self,
        target: RecompileTarget,
        deopt: &DestLabel,
        error: Option<&DestLabel>,
        reason: RecompileReason,
        counter: u64,
    ) {
        let deopt = deopt.clone();
        // Counter-gated one-shot recompile, then fall through to the deopt side
        // exit (which undoes any loop sp-bump, writes back live values, and
        // re-enters the VM). The call helpers (`a64_call_recompile`,
        // `a64_call_recompile_specialized`) save the caller-saved d2-d7 FP pool
        // and x5-x8 GP pool (R8-R11) around the C call because the deopt
        // write-back that follows reads both (d8-d15 / x19-x28 are
        // callee-saved).
        monoasm_arm64!(&mut self.jit,
            mov x9, (counter);
            ldr w11, [x9];
            cmp w11, #0;
        );
        self.jit.bcond_label(monoasm::Cond::Le, &deopt); // <= 0 -> just deopt
        monoasm_arm64!(&mut self.jit,
            sub w11, w11, #1;
            str w11, [x9];
            cbnz w11, deopt;                 // not yet exhausted -> just deopt
        );
        // counter hit 0: recompile once, then deopt.
        match target {
            RecompileTarget::Whole(position) => {
                self.a64_call_recompile(position, reason);
                // Check the compiler's return value: the recompiler caught a
                // panic, set a Ruby `FatalError`, and returned None (x0 = 0).
                // Branch to the error side-exit (write-back + raise via
                // entry_raise) instead of resuming the interpreter. On success
                // (x0 != 0) just deopt.
                if let Some(error) = error {
                    let error = error.clone();
                    monoasm_arm64!(&mut self.jit,
                        cbz x0, error;
                    );
                }
            }
            RecompileTarget::Specialized(idx) => {
                // `jit_recompile_specialized` returns nothing (it catches its
                // own panics and just leaves the old body installed), so there
                // is no error branch — mirrors the
                // `AsmInst::RecompileDeoptSpecialized` lowering.
                self.a64_call_recompile_specialized(self.specialized_base + idx, reason);
            }
        }
        monoasm_arm64!(&mut self.jit,
            b deopt;
        );
    }

    /// `ldr`/`str` use a 12-bit scaled (×8) immediate offset; bail above that.
    fn a64_field_off_ok(off: u32) -> bool {
        off <= 32760 && off % 8 == 0
    }

    /// Loop-JIT entry stack setup: pin `sp` to this frame's canonical depth
    /// (`a64_addr_sub` materializes an out-of-immediate-range offset).
    pub(in crate::codegen::jitgen) fn emit_loop_jit_rsp_bump(&mut self, offset: LoopRspOffset) {
        // This body is reached by `loop_start` from *either* producer of a
        // Ruby frame, and inherits that frame's `sp`. The two do not reserve
        // the same thing: the VM's `init_method` reserves the iseq's
        // `FnInitInfo::stack_offset` (`base - PROLOGUE_OVERHEAD`) and knows
        // nothing of spill slots, while an `AsmInst::Init` prologue reserves
        // `total - PROLOGUE_OVERHEAD` — the same area *plus this unit's
        // spill region*, since the region is part of `total`. Subtracting
        // `total - base` from what we inherit would therefore count the
        // spill region twice on the JIT-prologue path, landing that much
        // deeper than on the VM path.
        //
        // Pin `sp` to the frame's canonical depth instead, so both producers
        // agree: `total - PROLOGUE_OVERHEAD`, exactly what the prologue
        // reserves, which is what `offset` carries. The frames this body
        // then builds below `sp` stay where the compile assumed, which is
        // what the fixed `x29`-relative offsets addressing them
        // (`LoadDynVarSpecialized`, the spill slots) require. `x29` is
        // dependable here — `x29 - lfp` is invariant across entries.
        let below = offset.unwrap_concrete();
        self.a64_addr_sub(10, 29, below as u32);
        monoasm_arm64!(&mut self.jit, mov sp, x10;);
    }

    /// Multiple-assignment array expansion via
    /// runtime::expand_array(vm, globals, src, &dst, len, rest). `src` is
    /// already in GP::Rdx (x2) — the C-arg slot for `src` — from the
    /// preceding load; `dst` is the (descending) destination base
    /// x22-conv(dst). aarch64 C-args: x0=vm, x1=globals, x2=src, x3=&dst,
    /// x4=len, x5=rest (rest = rest_pos+1, or 0 for none). May dispatch
    /// `#to_ary` and raise — the caller emits a `HandleError` after this.
    ///
    /// `AsmInst::ExpandArrayGuarded`: the fast path below alone, its slow
    /// side leaving through *deopt*.
    ///
    pub(in crate::codegen::jitgen) fn emit_expand_array_guarded(
        &mut self,
        dst: SlotId,
        len: usize,
        deopt: &DestLabel,
    ) {
        let off = dst.0 as u32 * 8 + LFP_SELF as u32;
        let exit = self
            .expand_array_fast_path(off, len, None)
            .expect("a guarded expansion is one the fast path covers");
        self.jit.b_label(deopt);
        self.jit.bind_label(exit);
    }

    pub(in crate::codegen::jitgen) fn emit_expand_array(
        &mut self,
        dst: SlotId,
        len: usize,
        rest_pos: Option<usize>,
        using_fpr: UsingFpr,
        bop: DestLabel,
        version: u32,
        pc: BytecodePtr,
    ) {
        let rest = if let Some(rest_pos) = rest_pos {
            rest_pos as u64 + 1
        } else {
            0
        };
        let lfp = GP::R14.a64().0; // x22
        let off = dst.0 as u32 * 8 + LFP_SELF as u32;
        let f = runtime::expand_array as *const () as u64;
        // The fast path (when emitted) falls through to the runtime call
        // below on `slow`, and jumps past it on success.
        let fast = self.expand_array_fast_path(off, len, rest_pos);
        self.emit_fpr_save(using_fpr, false);
        // x2 already holds `src` (GP::Rdx). Fill the remaining C-args.
        // x19 = EXEC (&mut Executor), x20 = GLOBALS (&mut Globals).
        monoasm_arm64!(&mut self.jit,
            mov x0, x19;   // &mut Executor
            mov x1, x20;   // &mut Globals
        );
        self.a64_addr_sub(3, lfp, off);  // x3 = &dst (descending base)
        monoasm_arm64!(&mut self.jit,
            mov x4, (len as u64);        // len
            mov x5, (rest);              // rest (0 = none)
            str x30, [sp, #-16]!;
            // The instruction's pc, for the helper (`Executor::site_pc`).
            mov x10, (pc.as_ptr() as u64);
            str x10, [x19, #(EXECUTOR_SITE_PC as u32)];
            // In a helper that may run Ruby: `Executor::jit_helper_cfp`.
            ldr x10, [x19, #(EXECUTOR_CFP as u32)];
            str x10, [x19, #(EXECUTOR_JIT_HELPER_CFP as u32)];
            mov x9, (f);
            blr x9;
            str xzr, [x19, #(EXECUTOR_JIT_HELPER_CFP as u32)];
            ldr x30, [sp], #16;
        );
        self.emit_fpr_restore(using_fpr, false);
        // An error is the main line's to handle. Otherwise the `#to_ary`
        // the call ran may have redefined a basic operator (#2198).
        let flag_addr = self
            .jit
            .get_label_address(&self.bop_redefined_flags)
            .as_ptr() as u64;
        let done = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            cbz x0, done;
            mov x9, (flag_addr);
            ldr w9, [x9];
            mov x10, (version as u64);
            cmp x9, x10;
        );
        self.jit.bcond_label(monoasm::Cond::Ne, &bop);
        monoasm_arm64!(&mut self.jit,
            done:
        );
        if let Some(exit) = fast {
            self.jit.bind_label(exit);
        }
    }

    ///
    /// aarch64 twin of the x86 `expand_array_fast_path`: when `src` (x2) is
    /// already an `Array` holding at least `len` elements, destructuring is
    /// just `len` moves onto the destination slots. `off` is the byte
    /// displacement of `dst` below the LFP; slot `dst.0 + i` sits a further
    /// `i * 8` below. Cold blocks stay on this page (aarch64 b/b.cond cannot
    /// reach monoasm's second page).
    ///
    /// Returns the `exit` label the caller must bind after the runtime call
    /// (which doubles as the fall-through `slow` target), or `None` when no
    /// fast path was emitted.
    ///
    fn expand_array_fast_path(
        &mut self,
        off: u32,
        len: usize,
        rest_pos: Option<usize>,
    ) -> Option<DestLabel> {
        const MAX_INLINE_EXPAND: usize = 8;
        if rest_pos.is_some() || len == 0 || len > MAX_INLINE_EXPAND {
            return None;
        }
        let src = GP::Rdx.a64().0; // x2
        let lfp = GP::R14.a64().0; // x22
        let heap = self.jit.label();
        let copy = self.jit.label();
        let slow = self.jit.label();
        let exit = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            mov x9, (0b111);
            and x9, x(src), x9;
            cbnz x9, slow;                                  // immediate -> slow
            ldrb w9, [x(src), #(RVALUE_OFFSET_TY as u32)];
            cmp x9, #(ObjTy::ARRAY.get() as u32);
        );
        self.jit.bcond_label(monoasm::Cond::Ne, &slow);
        monoasm_arm64!(&mut self.jit,
            ldr x9, [x(src), #(RVALUE_OFFSET_ARY_CAPA as u32)];
            cmp x9, #(ARRAY_INLINE_CAPA as u32);
        );
        self.jit.bcond_label(monoasm::Cond::Gt, &heap);
        // Inline buffer: x9 is the length, the elements follow in place.
        monoasm_arm64!(&mut self.jit,
            cmp x9, #(len as u32);
        );
        self.jit.bcond_label(monoasm::Cond::Lt, &slow);
        monoasm_arm64!(&mut self.jit,
            add x11, x(src), #(RVALUE_OFFSET_INLINE as u32);
        );
        self.jit.bind_label(copy.clone());
        for i in 0..len {
            let src_disp = (i * 8) as u32;
            monoasm_arm64!(&mut self.jit, ldr x9, [x11, #(src_disp)];);
            self.a64_frame_store(9, lfp, off + (i * 8) as u32);
        }
        monoasm_arm64!(&mut self.jit,
            // Non-null x0: `expand_array` signals errors with a null return,
            // and the caller's `handle_error` checks it.
            mov x0, #(1);
            b exit;
        );
        self.jit.bind_label(heap);
        // Spilled buffer: x9 is the capacity, the length lives beside the
        // pointer.
        monoasm_arm64!(&mut self.jit,
            ldr x10, [x(src), #(RVALUE_OFFSET_HEAP_LEN as u32)];
            cmp x10, #(len as u32);
        );
        self.jit.bcond_label(monoasm::Cond::Lt, &slow);
        monoasm_arm64!(&mut self.jit,
            ldr x11, [x(src), #(RVALUE_OFFSET_HEAP_PTR as u32)];
            b copy;
        );
        // The runtime call the caller emits next *is* the slow path.
        self.jit.bind_label(slow);
        Some(exit)
    }

    // ---- exception / non-local control flow -------------------------------
    // All four branch into `entry_raise` (the shared unwind/dispatch entry,
    // bound by a64_gen_entry_raise). None carry a `using_fpr` set — an
    // in-flight exception abandons the FP pool. C-arg regs: x0=vm (x19).

    /// `raise` — runtime::raise_err(vm, err_val) then unwind. The value to
    /// raise is in the accumulator scratch (GP::Rax = x0), so it is moved into
    /// x1 *before* x0 is overwritten with the executor.
    pub(in crate::codegen::jitgen) fn emit_raise(&mut self, loop_jit_spill_bytes: usize) {
        let raise = self.entry_raise();
        let acc = GP::Rax.a64().0; // x0
        let f = runtime::raise_err as *const () as u64;
        monoasm_arm64!(&mut self.jit,
            mov x1, x(acc);          // err_val (read before clobbering x0)
            mov x0, x19;             // vm
            str x30, [sp, #-16]!;
            mov x9, (f);
            blr x9;
            ldr x30, [sp], #16;
        );
        self.a64_undo_loop_rsp_bump(loop_jit_spill_bytes);
        self.a64_far_branch(&raise, false);
    }

    /// End of an `ensure` clause — runtime::ensure_end(vm) returns a nonzero
    /// value when a pending exception must keep propagating (→ entry_raise);
    /// zero means fall through to the normal continuation.
    pub(in crate::codegen::jitgen) fn emit_ensure_end(
        &mut self,
        pc: BytecodePtr,
        loop_jit_spill_bytes: usize,
        spliced_break: Option<LSplicedArm>,
        spliced_ret: Option<LSplicedArm>,
    ) {
        let raise = self.entry_raise();
        debug_assert_eq!(0, fdisp(), "a frameless body has no ensure");
        let cont = self.jit.label();
        let pc0 = pc.as_ptr() as u64;
        if spliced_break.is_none() && spliced_ret.is_none() {
            // Mirror of x86 `emit_ensure_end`'s gate — see the reasoning
            // there: the call can only answer "nothing to do" on a path
            // that reaches compiled code, so it sits behind the same
            // one-word deferral mirror `emit_ret` tests (#1186).
            let f = runtime::ensure_end as *const () as u64;
            monoasm_arm64!(&mut self.jit,
                ldr x10, [x19, #(EXECUTOR_DEFERRED_TOP as u32)];
                cmp x10, x22;
                b.ne cont;
                mov x0, x19;             // vm
                str x30, [sp, #-16]!;
                mov x9, (f);
                blr x9;                  // x0 = 0 (continue) / nonzero (re-raise)
                ldr x30, [sp], #16;
                cbz x0, cont;            // continue: stay in the (still-bumped) loop body
            );
            // Re-raise path resumes the VM, so undo the loop sp-bump first,
            // and set PC so `handle_error`'s table lookup is aligned.
            self.a64_undo_loop_rsp_bump(loop_jit_spill_bytes);
            monoasm_arm64!(&mut self.jit,
                mov x21, (pc0);
            );
            self.a64_far_branch(&raise, false);
            self.jit.bind_label(cont.clone());
            return;
        }
        // Spliced form (#1185) — mirrors x86 `emit_ensure_end`: the runtime
        // dispatch classifies the deferred unwind (x0 = code, x1 = value);
        // codes 2/3 run the same teardown as `BlockBreakSpecialized` /
        // `MethodRetSpecialized` with the value moved into the accumulator
        // first, everything else re-raises. Spliced regions live in
        // specialized inlined frames (`try_splice_exit` refuses loop roots),
        // whose `loop_jit_spill_bytes` is 0, so no sp-bump undo is owed on
        // any arm here — but keep the undo on the re-raise path anyway to
        // stay exactly equivalent to the plain form.
        //
        // Same gate as the plain form first: the normal completion is the
        // common path. See x86 for the reasoning.
        //
        // Per kind, a hand-on arm gives the dispatch the next host's LFP
        // (x1 / x2; zero means this arm delivers) — see x86 for the codes.
        let reraise = self.jit.label();
        let f = runtime::ensure_end_spliced as *const () as u64;
        monoasm_arm64!(&mut self.jit,
            ldr x10, [x19, #(EXECUTOR_DEFERRED_TOP as u32)];
            cmp x10, x22;
            b.ne cont;
        );
        match spliced_break {
            Some(LSplicedArm::Hop { host, .. }) => monoasm_arm64!(&mut self.jit,
                mov x10, (host as u64);
                add x10, x29, x10;
                ldur x1, [x10, #(-((BP_CFP + CFP_LFP) as i32))];  // next host's LFP
            ),
            _ => monoasm_arm64!(&mut self.jit, mov x1, (0u64);),
        }
        match spliced_ret {
            Some(LSplicedArm::Hop { host, .. }) => monoasm_arm64!(&mut self.jit,
                mov x10, (host as u64);
                add x10, x29, x10;
                ldur x2, [x10, #(-((BP_CFP + CFP_LFP) as i32))];
            ),
            _ => monoasm_arm64!(&mut self.jit, mov x2, (0u64);),
        }
        monoasm_arm64!(&mut self.jit,
            mov x0, x19;             // vm
            str x30, [sp, #-16]!;
            mov x9, (f);
            blr x9;                  // x0 = code, x1 = value
            ldr x30, [sp], #16;
            cbz x0, cont;
            cmp x0, #1;
        );
        self.jit.bcond_label(monoasm::Cond::Eq, &reraise);
        for (kind, arm) in [
            (SplicedExitKind::Break, spliced_break),
            (SplicedExitKind::MethodReturn, spliced_ret),
        ] {
            let Some(arm) = arm else { continue };
            let skip = self.jit.label();
            match arm {
                LSplicedArm::Final { teardown } => {
                    let code: u64 = match kind {
                        SplicedExitKind::Break => 2,
                        SplicedExitKind::MethodReturn => 3,
                    };
                    monoasm_arm64!(&mut self.jit,
                        mov x10, (code);
                        cmp x0, x10;
                    );
                    self.jit.bcond_label(monoasm::Cond::Ne, &skip);
                    monoasm_arm64!(&mut self.jit, mov x0, x1;); // value -> accumulator
                    self.method_return_specialized(teardown);
                }
                LSplicedArm::Hop { callee, .. } => {
                    let code: u64 = match kind {
                        SplicedExitKind::Break => 4,
                        SplicedExitKind::MethodReturn => 5,
                    };
                    let tag = kind.outer_tag();
                    monoasm_arm64!(&mut self.jit,
                        mov x10, (code);
                        cmp x0, x10;
                    );
                    self.jit.bcond_label(monoasm::Cond::Ne, &skip);
                    monoasm_arm64!(&mut self.jit, mov x0, (tag););
                    self.method_return_specialized(callee);
                }
            }
            self.jit.bind_label(skip);
        }
        self.jit.bind_label(reraise);
        self.a64_undo_loop_rsp_bump(loop_jit_spill_bytes);
        monoasm_arm64!(&mut self.jit,
            mov x21, (pc0);
        );
        self.a64_far_branch(&raise, false);
        self.jit.bind_label(cont.clone());
    }

    /// Stage 1' write-through — mirror of x86 `emit_store_outer_fpr_home_f`:
    /// raw f64 of `src` to `[x29 + disp]` (an outer frame's `Sf` home),
    /// elided when `None`. d0 carries the value (reserved scratch), x10
    /// the materialized address.
    ///
    /// The value is loaded before the address is materialized: reading a
    /// spilled `src` goes through x10 too (`a64_fpr_load`), so the other
    /// order stored the value back into `src`'s own spill slot and left
    /// the home as it was.
    pub(in crate::codegen::jitgen) fn emit_store_outer_fpr_home_f(
        &mut self,
        src: OuterFprSrc,
        disp: Option<i64>,
        base: usize,
    ) {
        let Some(disp) = disp else { return };
        // The outer frame is `disp` above the frame being emitted.
        let disp = disp - fdisp() as i64;
        match src {
            OuterFprSrc::Fpr(src) => {
                self.a64_fpr_load(src, 0, base); // value -> d0 (pool fmov or spill load)
                monoasm_arm64!(&mut self.jit,
                    mov x10, (disp as u64);
                    add x10, x29, x10;
                    str d0, [x10];
                );
            }
            OuterFprSrc::Imm(bits) => {
                monoasm_arm64!(&mut self.jit,
                    mov x10, (disp as u64);
                    add x10, x29, x10;
                    mov x11, (bits);
                    str x11, [x10];
                );
            }
        }
    }

    /// Stage 1'' surrender write — mirror of x86
    /// `emit_box_outer_home_to_dynvar`: raw f64 at `[x29 + disp]` into d0,
    /// boxed via `f64_to_val` (absolute call, same page-split reasoning as
    /// `a64_gen_chain_replay_stub`), and stored to the owner's slot
    /// through the chain.
    pub(in crate::codegen::jitgen) fn emit_box_outer_home_to_dynvar(
        &mut self,
        disp: i64,
        offset: usize,
        reg: SlotId,
    ) {
        let f64_to_val_addr = self.jit.get_label_address(&self.f64_to_val).as_ptr() as u64;
        let disp = disp - fdisp() as i64;
        monoasm_arm64!(&mut self.jit,
            mov x10, (disp as u64);
            add x10, x29, x10;
            ldr d0, [x10];
            mov x9, (f64_to_val_addr);
            blr x9;              // x0 = Value
        );
        self.store_dyn_var_specialized(offset, reg, GP::Rax);
    }

    /// Stage 3a home read — mirror of x86 `emit_load_outer_fpr_home_f`:
    /// raw f64 from `[x29 + disp]` into `dst` via the d0 scratch.
    pub(in crate::codegen::jitgen) fn emit_load_outer_fpr_home_f(
        &mut self,
        dst: FPReg,
        disp: i64,
        base: usize,
    ) {
        let disp = disp - fdisp() as i64;
        monoasm_arm64!(&mut self.jit,
            mov x10, (disp as u64);
            add x10, x29, x10;
            ldr d0, [x10];
        );
        self.a64_fpr_save(dst, 0, base); // d0 -> dst (pool fmov or spill store)
    }

    /// Stage-C loop-entry init — mirror of x86
    /// `emit_guard_float_to_outer_home_f`: guard the Value in `src` to be
    /// a Float (branch to `deopt` otherwise, offending value in the
    /// `GP::Rdi`-mapped register), decode it into d0 (same decode as
    /// `LInst::FloatToFpr`), and store the raw f64 to `[x29 + disp]`.
    pub(in crate::codegen::jitgen) fn emit_guard_float_to_outer_home_f(
        &mut self,
        src: GP,
        disp: i64,
        deopt: &DestLabel,
    ) {
        let r = src.a64().0;
        let rdi = GP::Rdi.a64().0;
        let disp = disp - fdisp() as i64;
        let heap = self.jit.label();
        let exit = self.jit.label();
        let miss = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            tbnz x(r), #(0), miss;    // fixnum -> deopt (expected a Float)
            tbz x(r), #(1), heap;     // not flonum -> heap Float
            // flonum: handle 0.0, else decode.
            fmov d0, xzr;
            mov x9, (FLOAT_ZERO);
            cmp x(r), x9;
        );
        self.jit.bcond_label(monoasm::Cond::Eq, &exit);
        monoasm_arm64!(&mut self.jit,
            asr x9, x(r), #(63);      // sign: all-1s / all-0s
            add x9, x9, #(2);         // 2 - signbit  (1 or 2)
            lsr x10, x(r), #(2);
            lsl x10, x10, #(2);       // reg & ~3
            orr x10, x10, x9;
            ror x10, x10, #(3);       // rotate_right 3
            fmov d0, x10;
            b exit;
            miss:
            mov x(rdi), x(r);
            b deopt;
            heap:
        );
        self.a64_guard_rvalue(r, FLOAT_CLASS, deopt);
        monoasm_arm64!(&mut self.jit,
            ldr d0, [x(r), #(RVALUE_OFFSET_KIND as u32)];
            exit:
            mov x10, (disp as u64);
            add x10, x29, x10;
            str d0, [x10];
        );
    }

    /// `SplicedExitToOuter` (#1185, stage 2) — mirror of x86
    /// `emit_spliced_exit_to_outer`. Build the error here (x19's cfp is
    /// still the exiting frame, which is what resolves a `break`'s
    /// target) but key the deferral on the host frame's LFP, read from
    /// `[host_x29 - (BP_CFP + CFP_LFP)]`; then tag x0 and run the
    /// `method_return_specialized` teardown down to the frame the host
    /// called, whose `ret` lands at the host's call site.
    pub(in crate::codegen::jitgen) fn emit_spliced_exit_to_outer(
        &mut self,
        kind: SplicedExitKind,
        host: usize,
        callee: usize,
        expect: usize,
        pc: BytecodePtr,
    ) {
        let raise = self.entry_raise();
        let f = match kind {
            SplicedExitKind::Break => runtime::defer_block_break_at as *const () as u64,
            SplicedExitKind::MethodReturn => runtime::defer_method_return_at as *const () as u64,
        };
        let val = GP::Rdx.a64().0;
        let tag = kind.outer_tag();
        let cont = self.jit.label();
        debug_assert_eq!(0, fdisp(), "a frameless body has no spliced exit");
        monoasm_arm64!(&mut self.jit,
            mov x2, x(val);          // value
            mov x10, (host as u64);
            add x10, x29, x10;       // host frame base
            ldur x3, [x10, #(-((BP_CFP + CFP_LFP) as i32))];  // host LFP
            mov x10, (expect as u64);
            add x10, x29, x10;       // the static target's frame base
            ldur x4, [x10, #(-((BP_CFP + CFP_LFP) as i32))];  // its LFP
            mov x0, x19;             // vm
            mov x1, x20;             // globals
            str x30, [sp, #-16]!;
            mov x9, (f);
            blr x9;                  // 0 = deferred / nonzero = error in-flight
            ldr x30, [sp], #16;
            cbz x0, cont;
            mov x21, (pc.as_ptr() as u64);
        );
        self.a64_far_branch(&raise, false);
        self.jit.bind_label(cont.clone());
        monoasm_arm64!(&mut self.jit,
            mov x0, (tag);
        );
        self.method_return_specialized(callee);
    }

    /// The host-side half: branch to *dest* when x0 carries this kind's
    /// marker. Mirror of x86 `emit_spliced_exit_landing`.
    pub(in crate::codegen::jitgen) fn emit_spliced_exit_landing(
        &mut self,
        kind: SplicedExitKind,
        dest: &DestLabel,
    ) {
        let tag = kind.outer_tag();
        monoasm_arm64!(&mut self.jit, cmp x0, #(tag as u32););
        self.jit.bcond_label(monoasm::Cond::Eq, dest);
    }

    /// `dst <- sp + (ofs - RSP_LOCAL_FRAME)` (the absolute callee-slot address).
    /// The displacement is usually negative (the callee frame sits below sp).
    /// Large displacements go through a GP temp (x9): reg 31 decodes as XZR, not
    /// SP, in the shifted-register add/sub, so sp is read via an sp-aware `mov`.
    /// `dst` must not be x9.
    fn a64_rsp_slot_addr(&mut self, ofs: i32, dst: u32) {
        debug_assert_ne!(dst, 9);
        let signed = ofs - RSP_LOCAL_FRAME;
        if signed >= 0 {
            let n = signed as u32;
            if n <= 4095 {
                monoasm_arm64!(&mut self.jit, add x(dst), sp, #(n););
            } else {
                monoasm_arm64!(&mut self.jit,
                    mov x(dst), sp;
                    mov x9, (n as u64);
                    add x(dst), x(dst), x9;
                );
            }
        } else {
            let n = (-signed) as u32;
            if n <= 4095 {
                monoasm_arm64!(&mut self.jit, sub x(dst), sp, #(n););
            } else {
                monoasm_arm64!(&mut self.jit,
                    mov x(dst), sp;
                    mov x9, (n as u64);
                    sub x(dst), x(dst), x9;
                );
            }
        }
    }

    /// Per-arch (aarch64) lowering for every `AsmInst` not handled by the
    /// arch-neutral `compile_asmir` dispatcher. Returns `false` for any
    /// not-yet-ported variant (the method then stays VM-interpreted).
    pub(in crate::codegen::jitgen) fn compile_asmir_arch(
        &mut self,
        store: &Store,
        _frame: &mut AsmInfo,
        labels: &SideExitLabels,
        inst: AsmInst,
        class_version: DestLabel,
    ) {
        // The specialized (inlined-frame) AsmInst family is lowered here; every
        // other variant is handled by the shared `compile_asmir` dispatcher, so
        // the wildcard below is `unreachable!()` rather than a bail.
        match inst {
            // Specialized class-version guard: on a version mismatch, recompile
            // the specialized body (rewriting its `SpecializedCall` `bl`) then
            // deopt. Mirrors x86 `guard_class_version_specialized` (no counter —
            // the recompile bakes in the new version, so it won't re-fire).
            AsmInst::GuardClassVersionSpecialized { idx, deopt } => {
                let global_idx = self.specialized_base + idx;
                let deopt = self.deopt_label(labels, deopt, DeoptCause::Static("class version (specialized)"));
                let miss = self.a64_cold_stub(move |cg| {
                    cg.a64_call_recompile_specialized(
                        global_idx,
                        RecompileReason::ClassVersionGuardFailed,
                    );
                    monoasm_arm64!(&mut cg.jit, b deopt;);
                });
                self.a64_guard_class_version(&class_version, &miss); // mismatch -> miss
            }
            // Constant-version twin of GuardClassVersionSpecialized: on a
            // version move, recompile this specialized entry (re-folding the
            // constants at the new version), then deopt.
            AsmInst::GuardConstVersionSpecialized {
                const_version: _,
                idx,
                deopt,
            } => {
                let global_idx = self.specialized_base + idx;
                let deopt = self.deopt_label(labels, deopt, DeoptCause::Static("const version (specialized)"));
                let miss = self.a64_cold_stub(move |cg| {
                    cg.a64_call_recompile_specialized(
                        global_idx,
                        RecompileReason::ConstVersionGuardFailed,
                    );
                    monoasm_arm64!(&mut cg.jit, b deopt;);
                });
                let gv_addr = self
                    .jit
                    .get_label_address(&self.jit_const_version_label())
                    .as_ptr() as u64;
                let unit_word = self
                    .unit_const_version
                    .clone()
                    .expect("const guard emitted outside a constant-folding unit");
                let unit_addr = self.jit.get_label_address(&unit_word).as_ptr() as u64;
                monoasm_arm64!(&mut self.jit,
                    mov x9, (gv_addr);
                    ldr x9, [x9];
                    mov x10, (unit_addr);
                    ldr x10, [x10];
                    cmp x9, x10;
                );
                self.jit.bcond_label(monoasm::Cond::Ne, &miss); // mismatch -> miss
            }
            // Specialized recompile-or-deopt point (mirrors x86
            // `recompile_and_deopt_specialized`): it rebuilds the root unit,
            // so it draws on the unit's one shared budget like every main-body
            // `RecompileDeopt` (see `unit_recompile_budget`).
            AsmInst::RecompileDeoptSpecialized { idx, deopt, reason } => {
                let deopt = self.deopt_label(labels, deopt, DeoptCause::Static("recompile counter (specialized)"));
                let counter = self
                    .unit_recompile_counter
                    .expect("RecompileDeoptSpecialized lowered outside jit_compile");
                self.emit_recompile_deopt_on(
                    RecompileTarget::Specialized(idx),
                    &deopt,
                    None,
                    reason,
                    counter,
                );
            }
            AsmInst::SetArgumentsForwarded {
                callid,
                callee_fid,
                recv,
                args,
                lead_num,
                kwrest_guard,
                deferred_src,
                kw_route,
            } => {
                let offset = store[callee_fid].get_offset();
                // D1 source-routed: the whole bind is a compile-time
                // constant (see `forwarded_deferred_layout`).
                match deferred_src {
                    Some((src, len)) => {
                        let layout = store[callee_fid]
                            .forwarded_deferred_layout(lead_num, len as usize);
                        // K1: pair the routed caller slots with the
                        // callee's kw register base.
                        let kw_route =
                            kw_route.map(|route| (store[callee_fid].kw_reg_pos(), route));
                        self.a64_set_arguments_forwarded_deferred(
                            offset, recv, args, lead_num, src, layout, kw_route,
                        );
                    }
                    // Eager (rest Array materialized, or the operand of a
                    // plain trailing splat): the length is the operand's
                    // at run time (`splat_layout`; a req-only callee takes
                    // exactly the fixed req count minus the leading args).
                    // Inline the array-copy fast path with a runtime
                    // fallback.
                    None => {
                        // The eager path never routes keywords (a
                        // kw-declaring callee is only admitted with an
                        // active deferral).
                        assert!(kw_route.is_none());
                        let splat = store[callee_fid].splat_layout(lead_num);
                        let forwarding = store[callid].forwarding;
                        self.a64_set_arguments_forwarded_eager(
                            callid,
                            callee_fid,
                            offset,
                            recv,
                            args,
                            lead_num,
                            splat,
                            forwarding,
                            kwrest_guard,
                        );
                    }
                }
            }
            // Every other AsmInst variant is handled by the shared
            // `compile_asmir` dispatcher before reaching here, so the wildcard
            // is unreachable (mirrors x86 `compile_asmir_arch`'s wildcard).
            _ => unreachable!("handled by the shared compile_asmir dispatcher"),
        }
    }
}
