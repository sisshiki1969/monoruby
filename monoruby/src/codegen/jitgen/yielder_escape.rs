//!
//! Whether the yielder of an `Enumerator.new { |y| ... }` body can be
//! reached once the `each` that made it has returned.
//!
//! CRuby's yielder holds a Proc of the block that `each` was given, so it
//! still works then. Here `Generator#each` finds the block on the stack
//! (`Executor::adapter_blocks`) and makes no Proc, which would cost every
//! `each` a Proc and a heap copy of its caller's frame. [`YielderUse`] is
//! what the body's bytecode says about the need for one: a body that only
//! sends `<<` and `yield` to its yielder, itself or in the block of a
//! plain iterator (`arr.each { |x| y << x }`), keeps it to itself.
//!
//! The scan is conservative in what an instruction may do with the
//! yielder: whatever is not known to be harmless is an escape, which costs
//! time and never a wrong answer. It trusts two things. An iterator is
//! known by its name ([`block_role`]): a method called `each` that keeps
//! its block, or what the block answered (`a.map!.each { |x| y << x }`),
//! is not seen through. (The one that keeps its block and is known to,
//! `Generator#each` itself, says so: `Executor::keep_adapter_blocks`.)
//! And a yielder reached only by reflection (`binding` under another name,
//! the `Proc#binding` of a block that does not name the yielder) is not
//! looked for. In both cases the yielder raises ArgumentError after its
//! `each`, as an uninitialized one does.
//!

use super::slot_analysis::SlotSet;
use super::*;
use crate::bytecodegen::BinOpK;

/// What the body of a Generator does with its yielder.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum YielderUse {
    /// Nothing holds the yielder once the body has run.
    Kept,
    /// Only the value of the body may be the yielder (a body that ends in
    /// `y << x`).
    Returned,
    /// Anything may hold it.
    Escapes,
}

/// What a method does with the block it is given, told from its name.
#[derive(Clone, Copy, PartialEq, Eq)]
enum BlockRole {
    /// Calls it, and drops what it answers.
    ValueDropped,
    /// Calls it, and may keep what it answers.
    ValueUsed,
    /// May keep the block.
    Unknown,
}

fn block_role(name: &str) -> BlockRole {
    match name {
        "each"
        | "times"
        | "upto"
        | "downto"
        | "step"
        | "loop"
        | "each_with_index"
        | "each_with_object"
        | "with_object"
        | "each_index"
        | "each_slice"
        | "each_cons"
        | "each_entry"
        | "each_pair"
        | "each_key"
        | "each_value"
        | "each_char"
        | "each_byte"
        | "each_line"
        | "each_codepoint"
        | "each_grapheme_cluster"
        | "each_child"
        | "reverse_each"
        | "cycle"
        | "foreach"
        | "tap"
        | "__gather_each" => BlockRole::ValueDropped,
        "map" | "collect" | "flat_map" | "filter_map" | "select" | "filter" | "reject" | "find"
        | "detect" | "find_index" | "any?" | "all?" | "none?" | "inject" | "reduce"
        | "with_index" | "scan" | "gsub" | "open" | "synchronize" | "catch" | "fetch" | "then"
        | "yield_self" => BlockRole::ValueUsed,
        _ => BlockRole::Unknown,
    }
}

/// The method can hand the calling frame's locals to anyone.
fn exposes_frame(name: &str) -> bool {
    matches!(
        name,
        "binding" | "eval" | "instance_eval" | "class_eval" | "module_eval"
    )
}

/// The call *callid* makes: the one `recv.__send__(:name)` stands for.
fn called_site(store: &Store, callid: CallSiteId) -> &CallSiteInfo {
    let site = &store[callid];
    site.send_direct.map_or(site, |direct| &store[direct])
}

impl YielderUse {
    ///
    /// Of the generator body *body*, whose first argument is the yielder.
    ///
    pub(crate) fn of_body(store: &Store, body: FuncId) -> Self {
        let Some(iseq_id) = store[body].is_iseq() else {
            return YielderUse::Escapes;
        };
        let args = &store[iseq_id].args;
        let yielder = if args.req_num() > 0 {
            Some(SlotId(1))
        } else if args.total_positional_args() == 0 {
            // The body cannot name it.
            return YielderUse::Kept;
        } else {
            // `|*a|`, `|y = nil|`, ...
            return YielderUse::Escapes;
        };
        match Scan::run(store, iseq_id, &[], yielder) {
            None => YielderUse::Escapes,
            Some(Scan { returns: true, .. }) => YielderUse::Returned,
            Some(_) => YielderUse::Kept,
        }
    }
}

/// What one iseq, with the blocks in it, does with the yielder short of
/// letting it escape.
struct Scan {
    /// The yielder is named in it.
    names: bool,
    /// Its value may be the yielder.
    returns: bool,
}

impl Scan {
    ///
    /// Scan *iseq_id*. *outer*: the slots that may hold the yielder in the
    /// frames around it, the body's first. *yielder*: the slot that holds
    /// it from the start. `None` if it escapes.
    ///
    fn run(
        store: &Store,
        iseq_id: ISeqId,
        outer: &[SlotSet],
        yielder: Option<SlotId>,
    ) -> Option<Self> {
        let iseq = &store[iseq_id];
        let total = iseq.total_reg_num();
        let nbb = iseq.bb_info.len();
        // The edges into a handler and out of a `redo` are not in the basic
        // blocks: one set for the whole body then, in which nothing is
        // forgotten.
        let whole = iseq.has_exception_handler() || iseq.contains_redo();
        let mut live_in = vec![SlotSet::empty(total); nbb];
        if let Some(y) = yielder {
            live_in[0].insert(y);
        }
        let range = |b: usize| {
            let entry = &iseq.bb_info[BasicBlockId(b as u32)];
            entry.begin.to_usize()..=entry.end.to_usize()
        };
        let decode = |i: usize| {
            let pc = iseq.get_pc(BcIndex::from(i));
            (!TraceIr::is_handler_only(pc)).then(|| TraceIr::from_pc(pc, store))
        };

        // Where the yielder may be, to a fixpoint.
        loop {
            let mut changed = false;
            for b in 0..nbb {
                let mut held = live_in[b].clone();
                for ir in range(b).filter_map(decode) {
                    Self::step(store, &ir, outer, &mut held, whole);
                }
                if whole {
                    for set in &mut live_in {
                        changed |= set.union_with(&held);
                    }
                } else {
                    for succ in iseq.bb_info.succ(BasicBlockId(b as u32)) {
                        changed |= live_in[succ.index()].union_with(&held);
                    }
                }
            }
            if !changed {
                break;
            }
        }

        // What is done with it, and in `ever` every slot that holds it at
        // some point, for the blocks.
        let mut scan = Scan {
            names: false,
            returns: false,
        };
        let mut ever = SlotSet::empty(total);
        let mut blocks = vec![];
        // The Symbol literals in the slots, for `send(:name) { }`.
        let mut symbols = vec![];
        for (b, held) in live_in.iter_mut().enumerate() {
            ever.union_with(held);
            symbols.clear();
            for ir in range(b).filter_map(decode) {
                scan.check(store, &ir, held, &symbols, &mut blocks)?;
                scan.names |= Self::step(store, &ir, outer, held, whole);
                if let Some(dst) = ir.defined_slot(store) {
                    symbols.retain(|(slot, _)| *slot != dst);
                }
                if let TraceIr::Literal(dst, v) | TraceIr::FrozenLiteral(dst, v) = &ir
                    && let Some(name) = v.try_symbol()
                {
                    symbols.push((*dst, name));
                }
                ever.union_with(held);
            }
        }
        let mut frames = outer.to_vec();
        frames.push(ever);
        for (role, block) in blocks {
            let block = Scan::run(store, store[block].is_iseq()?, &frames, None)?;
            if block.names {
                scan.names = true;
                match role {
                    BlockRole::ValueDropped => {}
                    BlockRole::ValueUsed if !block.returns => {}
                    _ => return None,
                }
            }
        }
        Some(scan)
    }

    ///
    /// Move *held*, the slots that may hold the yielder, past *ir*. With
    /// *keep*, no slot is taken out. Whether *ir* read the yielder from an
    /// outer frame.
    ///
    fn step(
        store: &Store,
        ir: &TraceIr,
        outer: &[SlotSet],
        held: &mut SlotSet,
        keep: bool,
    ) -> bool {
        let (holds, loaded) = match ir {
            TraceIr::Mov(_, src) | TraceIr::BlockCode { src, .. } => (held.contains(*src), false),
            // `y << x` is `y`.
            TraceIr::BinOp {
                kind: BinOpK::Shl,
                lhs,
                ..
            } => (held.contains(*lhs), false),
            TraceIr::MethodCall { callid, .. } => {
                let site = called_site(store, *callid);
                (
                    held.contains(site.recv) && site.name == Some(IdentId::_SHL),
                    false,
                )
            }
            // A frame further out than the body's holds none.
            TraceIr::LoadDynVar(_, DynVar { reg, outer: depth }) => {
                let loaded = outer
                    .len()
                    .checked_sub(*depth)
                    .is_some_and(|i| outer[i].contains(*reg));
                (loaded, loaded)
            }
            _ => (false, false),
        };
        if let Some(dst) = ir.defined_slot(store) {
            if holds {
                held.insert(dst);
            } else if !keep {
                held.remove(dst);
            }
        }
        loaded
    }

    ///
    /// Note what *ir* does with the slots in *held*, and in *blocks* the
    /// block it passes. *symbols*: the slots known to hold a Symbol
    /// literal. `None` if the yielder escapes there.
    ///
    fn check(
        &mut self,
        store: &Store,
        ir: &TraceIr,
        held: &SlotSet,
        symbols: &[(SlotId, IdentId)],
        blocks: &mut Vec<(BlockRole, FuncId)>,
    ) -> Option<()> {
        let is_held = |slot: &SlotId| held.contains(*slot);
        match ir {
            // Its body is not known from here.
            TraceIr::Lambda => return None,
            TraceIr::MethodCall { callid, .. } => {
                let site = called_site(store, *callid);
                // With a literal block, `recv.__send__(:name) { }` has no
                // direct twin.
                let name = site.name.map(|name| name.get_name());
                let sent = matches!(name.as_deref(), Some("send" | "__send__"))
                    .then(|| symbols.iter().find(|(slot, _)| *slot == site.args))
                    .flatten()
                    .map(|(_, sent)| sent.get_name());
                let name = sent.or(name);
                let name = name.as_deref().unwrap_or("");
                if exposes_frame(name) {
                    return None;
                }
                let role = block_role(name);
                if let Some(block) = store[*callid].block_fid {
                    blocks.push((role, block));
                }
                let mut reads = ir.read_slots(store);
                // `y << x`, `y.yield(x)`
                if matches!(name, "<<" | "yield")
                    && let Some(i) = reads.iter().position(|slot| *slot == site.recv)
                {
                    reads.remove(i);
                }
                // `arr.each(&y)`: its `to_proc` answers what the block does.
                if role != BlockRole::Unknown
                    && let Some(block_arg) = store[*callid].block_arg
                    && let Some(i) = reads.iter().rposition(|slot| *slot == block_arg)
                {
                    reads.remove(i);
                }
                if reads.iter().any(is_held) {
                    return None;
                }
            }
            TraceIr::BinOp {
                kind: BinOpK::Shl,
                rhs,
                ..
            } => {
                if is_held(rhs) {
                    return None;
                }
            }
            TraceIr::Ret(slot) => self.returns |= is_held(slot),
            TraceIr::Mov(..)
            | TraceIr::BlockCode { .. }
            | TraceIr::CondBr(..)
            | TraceIr::NilBr(..)
            | TraceIr::CheckLocal(..) => {}
            _ => {
                if ir.read_slots(store).iter().any(is_held) {
                    return None;
                }
            }
        }
        Some(())
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// What `Generator#each` takes the bodies in *codes* to do.
    fn uses(codes: &[&str]) -> Vec<YielderUse> {
        let mut globals = Globals::new_test();
        let code = codes
            .iter()
            .map(|body| format!("Enumerator::Generator.new {body}"))
            .collect::<Vec<_>>()
            .join(",\n");
        let res = globals
            .run(
                format!("o = $o = nil; arr = [1]; blk = proc {{ }}\n[{code}]"),
                std::path::Path::new("yielder_escape.rb"),
            )
            .unwrap();
        res.as_array()
            .iter()
            .map(|g| {
                let body = crate::value::Generator::new(*g).body();
                globals.store.yielder_use(body.func_id())
            })
            .collect()
    }

    fn check(expected: YielderUse, codes: &[&str]) {
        for (code, found) in codes.iter().zip(uses(codes)) {
            assert_eq!(expected, found, "{code}");
        }
    }

    // Each of these would cost its `each` a Proc if it were taken for an
    // escape, which no comparison of results shows.
    #[test]
    fn kept() {
        check(
            YielderUse::Kept,
            &[
                "{ 1 }",
                "{ |y| y << 1; nil }",
                "{ |y| y << 1 << 2 << 3; p }",
                "{ |y| y << 1 << 2; arr.push(3) }",
                "{ |y| y.yield 1, 2 }",
                "{ |y| y.yield 1, k: 2 }",
                "{ |y| arr.each { |x| y << x } }",
                "{ |y| arr.each { |x| 3.times { |i| y << x + i } }; nil }",
                "{ |y| arr.each(&y) }",
                "{ |y| i = 0; loop { y << i; i += 1; break if i > 3 } }",
                "{ |y| i = 0; while i < 3; y << i; i += 1; end }",
                "{ |y| for x in arr; y << x; end }",
                "{ |y| arr.map { |x| y << x; x } }",
                "{ |y| arr.__send__(:each) { |x| y << x } }",
                "{ |y| y << (arr[0] ? 1 : 2) if arr; arr[0] }",
                "{ |y| begin; y << 1; ensure; arr.size; end; nil }",
                "{ |y, *rest| y << rest; nil }",
                "{ |y| z = y; z << 1; z = 1; arr << z }",
            ],
        );
    }

    #[test]
    fn returned() {
        check(
            YielderUse::Returned,
            &[
                "{ |y| y }",
                "{ |y| y << 1 }",
                "{ |y| y << 1 << 2 }",
                "{ |y| arr.each { |x| y << x }; y << 2 }",
                "{ |y| y << 1 unless o }",
                "{ |y| y.__send__(:<<, 1) }",
            ],
        );
    }

    #[test]
    fn escapes() {
        check(
            YielderUse::Escapes,
            &[
                "{ |y| o = y; nil }",
                "{ |y| $o = y; nil }",
                "{ |y| @o = y; nil }",
                "{ |y| arr << y; nil }",
                "{ |y| [y]; nil }",
                "{ |y| blk.call(y); nil }",
                "{ |y| y.itself; nil }",
                "{ |y| proc { y }; nil }",
                "{ |y| -> { y }; nil }",
                "{ |y| binding; nil }",
                "{ |y| arr.map { |x| y << x } }",
                "{ |y| arr.each { |x| o = y } }",
                "{ |y| arr.each { |x| break y << x } }",
                "{ |y| arr.unknown { |x| y << x } }",
                "{ |y| arr.unknown(&y) }",
                "{ |y| arr.__send__(:unknown) { |x| y << x } }",
                "{ |y| y << y; nil }",
                "{ |*y| nil }",
                "{ |y = 1| nil }",
                "{ |(y, z)| nil }",
            ],
        );
    }
}
