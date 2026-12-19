//!
//! The `Cover` instructions of a body compiled while `Coverage` is set up
//! (`crate::coverage`).
//!
//! They go in once the body has been generated, before it is encoded:
//! where the `:line` sites are is only known from the finished
//! instruction stream ([`SourceLines::line_sites`]). Labels are still
//! symbolic then, so putting an instruction in moves nothing but the few
//! tables that hold instruction indices.
//!

use super::*;
use crate::parser::{BranchKey, SiteOp};

/// A `Cover` to put in front of instruction `at`.
struct Insert {
    at: usize,
    addr: usize,
    /// Counts the entry of the method: a jump to `at` (a `retry`) does
    /// not enter it again.
    entry: bool,
}

impl<'a> BytecodeGen<'a> {
    ///
    /// The start of branch *arm* of the conditional *key*: count it,
    /// when the unit is covered for its branches.
    ///
    pub(super) fn emit_branch_cover(&mut self, key: BranchKey, arm: u8) {
        if let Some(addr) = self.store.coverage.branch_counter(key, arm) {
            // No location: it is no instruction of any node (see
            // `put_covers`).
            self.emit_unplaced(BytecodeInst::Cover(addr));
        }
    }

    /// The counter of branch *arm* of the `&.` call at *loc*, when its
    /// branches are counted.
    pub(super) fn safe_nav_counter(&mut self, loc: Loc, arm: u8) -> Option<usize> {
        let key = BranchKey {
            kind: crate::parser::branch_kind::SAFE_NAV,
            start: loc.0 as u32,
            end: loc.1 as u32,
        };
        self.store.coverage.branch_counter(key, arm)
    }

    pub(super) fn insert_coverage(&mut self) {
        if !self.store.coverage.covering() {
            return;
        }
        let mut inserts = vec![];
        let func = &self.store[self.func_id];
        let is_method = func.is_method();
        let defined = is_method || func.is_classdef();
        let is_block = !func.is_not_block();
        let whole =
            func.is_toplevel() || self.iseq().is_eval || func.name() == Some(IdentId::_MAIN);
        let loc = self.iseq().loc;
        if is_method {
            let source = &self.sourceinfo;
            let (l1, c1) = source.line_column(loc.0);
            let (l2, c2) = source.line_column(loc.1);
            if let Some(addr) = self
                .store
                .coverage
                .method_counter(self.func_id, (l1, c1, l2, c2 + 1))
            {
                // Where the body starts: a call whose parameter defaults
                // raise is not counted, as in CRuby.
                inserts.push(Insert {
                    at: self.body_start,
                    addr,
                    entry: true,
                });
            }
        }
        if is_block {
            // A block: `define_method` may make it a method.
            let source = &self.sourceinfo;
            let (l1, c1) = source.line_column(loc.0);
            let (l2, c2) = source.line_column(loc.1);
            self.store
                .coverage
                .block_compiled(self.func_id, (l1, c1, l2, c2 + 1));
        }
        if let Some(src) = self.store.coverage.unit_lines() {
            let extent = if whole {
                (0, self.sourceinfo.code.len())
            } else {
                (loc.0, loc.1)
            };
            let ops = self.ir.iter().map(|(inst, loc)| {
                let op = match inst {
                    BytecodeInst::LoopStart => SiteOp::LoopStart,
                    BytecodeInst::LoopEnd | BytecodeInst::OptCase { .. } => SiteOp::Skip,
                    _ => SiteOp::Plain,
                };
                (op, *loc)
            });
            let source = &self.sourceinfo;
            let line = |offset: usize| source.get_line(&Loc(offset, offset)).max(0) as u32;
            let sites = src.line_sites(ops, extent, defined, &self.detached, line);
            for (at, line) in sites {
                if let Some(addr) = self.store.coverage.line_counter(line) {
                    inserts.push(Insert {
                        at: at as usize,
                        addr,
                        entry: false,
                    });
                }
            }
        }
        if !inserts.is_empty() {
            self.put_covers(inserts);
        }
    }

    fn put_covers(&mut self, mut inserts: Vec<Insert>) {
        // An entry first where both are at one place.
        inserts.sort_by_key(|i| (i.at, !i.entry));
        let len = self.ir.len();
        // `before[i]`: the instructions put in front of the ones before
        // `i`; `at[i]` / `entries[i]`: those put in front of `i` itself.
        let mut at = vec![0usize; len + 1];
        let mut entries = vec![0usize; len + 1];
        for i in &inserts {
            at[i.at] += 1;
            if i.entry {
                entries[i.at] += 1;
            }
        }
        let mut before = vec![0usize; len + 1];
        for i in 1..=len {
            before[i] = before[i - 1] + at[i - 1];
        }
        let moved = |i: usize| i + before[i];
        // A jump lands on the `Cover`s of its target, which belong to the
        // statement there; not on an entry's, nor, for a loop's own back
        // edge, on those of its head, whose line counts the loop once, as
        // it is entered. (A jump from before the loop to the same place,
        // out of an `if` before it, does enter it.)
        let mut loop_head = vec![false; self.labels.labels.len()];
        for label in &self.loop_heads {
            loop_head[label.0] = true;
        }
        for (id, label) in self.labels.labels.iter_mut().enumerate() {
            let Some(label) = label else { continue };
            let i = label.to_usize();
            let skip = if loop_head[id] { at[i] } else { entries[i] };
            *label = BcIndex::from(moved(i) + skip);
        }
        for (_, (_, sources)) in self.merge_info.iter_mut() {
            for src in sources {
                src.idx = BcIndex::from(moved(src.idx.to_usize()));
            }
        }
        for (idx, _) in self.rescue_sites.iter_mut() {
            *idx = moved(*idx) + at[*idx];
        }
        for (start, end) in self.detached.iter_mut() {
            *start = moved(*start);
            *end = moved(*end);
        }
        for span in self.replay_spans.iter_mut() {
            span.range = BcIndex::from(moved(span.range.start.to_usize()))
                ..BcIndex::from(moved(span.range.end.to_usize()));
        }
        let ir = std::mem::take(&mut self.ir);
        let sp = std::mem::take(&mut self.sp);
        let mut inserts = inserts.into_iter().peekable();
        for (i, (inst, loc)) in ir.into_iter().enumerate() {
            while let Some(ins) = inserts.next_if(|ins| ins.at == i) {
                // Never between a call and its inline cache.
                debug_assert!(!matches!(inst, BytecodeInst::InlineCache));
                // No location of its own: it is no instruction of any
                // node, and TracePoint's `:line` stays on the
                // instruction it counts.
                self.ir
                    .push((BytecodeInst::Cover(ins.addr), Loc::default()));
                self.sp.push(sp[i]);
            }
            self.ir.push((inst, loc));
            self.sp.push(sp[i]);
        }
    }
}
