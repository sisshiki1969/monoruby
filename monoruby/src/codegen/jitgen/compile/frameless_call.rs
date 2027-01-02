//! Frameless specialization: running a small specialized callee inline,
//! without a Ruby frame of its own.
//!
//! An ordinary specialized call (`send_specialized`) still pays for a
//! whole method frame: the stack check, the call-site pc for
//! `Kernel#caller`, the control-frame push and pop, the callee's entry
//! poll, and the eviction / chain-deopt bookkeeping that lets a suspended
//! frame be converted later — and then the `call` / `ret` pair and a
//! prologue around a body of a few instructions. For a small body that
//! does none of the things those pieces exist for, they are most of the
//! call.
//!
//! A frameless callee has no frame at all. Its slots, its LFP header and
//! its spill slots live in a *window* the caller reserves inside its own
//! native frame, right below the caller's slot area
//! (`JitContext::note_inline_window`); the caller writes `self`, the
//! arguments and, when the compiled body reads it
//! (`AsmIr::reads_frame_header`), the header into the window as plain slot
//! stores of its own (`AbstractState::fill_window`), then
//! runs the callee's body in place (`AsmInst::InlineCall`,
//! `Codegen::gen_inline_call`), addressing the window as the frame by
//! adding the window's displacement to every frame-relative access
//! (`jitgen::fdisp`) rather than moving the native frame pointer and the
//! LFP down into it, which costs the entry nothing. The
//! body is emitted exactly as it would be for a frame of its own,
//! prologue and `ret` aside, and everything that reads the LFP finds
//! what it expects.
//! What is gone is everything that makes the frame *visible*: no control
//! frame is linked, so nothing can ever find the callee suspended, report
//! it in a backtrace, or rescue in it.
//!
//! # Exits
//!
//! That only holds while the callee is running compiled. The moment it
//! has to leave for the interpreter it needs a frame, and a side exit
//! gives it one in one of two ways:
//!
//! - A *redo* exit leaves the body for the caller's deopt at the call
//!   instruction, so the interpreter performs the whole call again, with
//!   a real frame. That is sound while the callee has not done anything
//!   observable yet — exactly `side_effect_guard`.
//! - A *materializing* exit (`LSideExitKind::Materialize`,
//!   `Codegen::gen_frameless_materialize`) is what an exit after the
//!   callee's first side effect takes, and what every error exit takes:
//!   it turns the window into the frame the interpreter would have built
//!   — the window already sits where that frame would be
//!   (`JitContext::inline_window_delta`) — links it as the current control
//!   frame, converts the caller as a chain deopt converts a suspended call
//!   site, and resumes the callee in the interpreter where it is. A frame
//!   that materializes this way is never nil-filled, so the exit's
//!   write-back stores `nil` into every slot the body has not written
//!   (`AbstractFrame::get_write_back_with_void`).
//!
//! What a frameless body still cannot contain is anything that needs the
//! frame while it keeps running compiled: a safepoint poll (a loop head
//! leaves instead, see "Loops" below) or an eviction point (the window is invisible to the collector and to the walks that
//! convert suspended frames), a call that pushes a frame, and an error
//! exit whose path can run Ruby code before it is taken (`AsmIr::new_error`
//! versus `new_error_pure`). Each of those makes the callee ineligible
//! ([`AsmIr::set_frameless_violation`]); the call site then rolls back and
//! calls it the ordinary way.
//!
//! The static check below is only a cheap pre-filter for that compile:
//! the violation tracking is what makes the result sound. A body is
//! abandoned at the end of the first basic block that commits a violation
//! (`traceir_to_asmir_inner`), so a rejected callee costs only the blocks
//! up to it.
//!
//! Those blocks include every frameless body compiled beneath them, which
//! is why a callee is sized up before it is compiled at all
//! ([`tree_cost`]): the interpreter's inline caches already say which
//! bodies its calls would bring in, and a tree that cannot fit the chain
//! (see "Size"), or that is certain to meet a call needing a frame, is
//! refused without a compile. In a program of small methods that call each
//! other thirty deep (ruby-bench's 30k_ifelse) every unit used to compile
//! sixteen levels to find the seventeenth did not fit.
//!
//! # Size
//!
//! A frameless callee may itself call frameless callees — a getter inside
//! a predicate inside an accessor — and nothing else. Every frameless
//! callee run under one call site of a framed frame (its *chain*: the
//! whole tree, siblings included) is bounded together, by the sum of the
//! bodies' bytecodes (`FRAMELESS_CHAIN_BUDGET`), on top of each body's own
//! limit (`FRAMELESS_MAX_BYTECODES`), rather than by the framed
//! specialization budget or by how deep the chain nests: what a site
//! grows the unit by is the code of the whole tree, and in real code
//! that grows with the number of calls a body makes, not with depth. A
//! callee that is already a frame of the unit is never tried: a recursion
//! ends in a call.
//!
//! # Loops
//!
//! A loop needs a safepoint at its head, which a window cannot be: the
//! collector, the scheduler, a trap handler or another thread's frame walk
//! would all run with the window invisible. So the head of a frameless
//! loop does not poll. It tests the poll word and, when a poll is due,
//! leaves through a materializing exit that resumes the interpreter at
//! the `loop_start` (`AsmInst::PollExit`), where the poll then happens in
//! a real frame — the collection, the timeslice switch, a pending
//! `Thread#raise` or signal, all with the backtrace they would have had.
//! The exit is taken only when the word is armed, which in a
//! single-threaded program is once per collection request, so finishing
//! such a call in the interpreter costs next to nothing. The loop itself
//! is compiled as in any frame: the window's locals start as `nil`
//! constants and join the back edge like a framed frame's.
//!
//! # Blocks
//!
//! A specialized `yield` (`compile_yield_specialized`) runs the same way
//! when the block's body passes the same checks (`yield_eligible`): the
//! block of `100.times { @a += 1 }` is loads, stores and arithmetic on
//! `self`, and needs none of the block frame `SetupYieldFrame` builds. What
//! a block adds to the method case is its home: `self` is the home frame's
//! `self`, and a frame of the block carries that frame's LFP at
//! `LFP_OUTER`. The yield site walks the control-frame chain to the home
//! as `setup_yield_frame` does (`AsmInst::YieldOuterLfp`) and stores both
//! into the window — the LFP as the header word a materializing exit then
//! keeps (`InlineCtx::block`), `self` as slot 0. When every frame between
//! the `yield` and the home is framed, the distance to the home is the
//! same on the specialization stack and on the runtime chain
//! (`JitBlockInfo::outer`); a frameless iterator's `yield` (below) finds
//! its home in the native frame instead (`JitContext::yield_home`).
//!
//! The block may read and write its outer frames' locals (`LoadDynVar` /
//! `StoreDynVar`), as `s` in `a.each { |x| s += x }`. Those frames are
//! frames of the unit, so the accesses compile exactly as in a framed
//! block — straight to the owner's slot at a static distance from the
//! frame pointer while the owner's locals are not captured, through the
//! header word otherwise. The only difference is that distance: the
//! window's frame pointer is its caller's moved down by the window's
//! position, not by the caller's whole frame
//! (`JitContext::specialized_ids_at_pos`). A store is a side effect like
//! an ivar store, so an exit after it materializes rather than redoes the
//! `yield`. What still keeps a block framed is anything else that reaches
//! its outer frame: a `yield` of its own, `break`, a non-local `return`.
//!
//! A `yield` need not be a simple call for this. `yield x` into
//! `{ |a, b| .. }`, and `yield(*xs)` and `yield(x, *xs)`, decide at run
//! time which parameter gets what, and nothing else about
//! them needs a frame (`yield_expand_eligible`): the window's parameter
//! slots are filled in line by `AsmInst::YieldExpandWindow` instead of
//! from the argument registers — the elements of an Array, or the value
//! itself when its class never converts with `to_ary`
//! (`runtime::yield_arg_is_scalar`, a look at a memo). The block is then
//! compiled knowing nothing about its parameters. What the fill cannot do
//! without running Ruby, or leaves to the runtime — a value that has to
//! be asked for `to_ary`, a `*splat` of something that is not an Array or
//! of an Array ending in a `ruby2_keywords` Hash — leaves before anything
//! of the `yield` is done, and the interpreter yields. That exit stamps
//! the site (`RecompileReason::ImpureHelper`), and a site so stamped
//! yields to a framed block when it is next compiled
//! (`compile_yield_specialized`): the cost is one more `yield` of a
//! builtin iterator to any caller, once a value of that kind has gone
//! through it. A method whose `yield(*xs)` is its only obstacle is
//! frameless under the same stamp: the `to_a` of the splat
//! (`TraceIr::ToA`) is an Array as it is and an exit for anything else
//! (`body_ok`).
//!
//! # Iterators
//!
//! A method called with a literal block may run frameless too, and `yield`
//! to it — `Array#each`, `Integer#times`, written in Ruby as a `while`
//! loop around a `yield` — as long as the block runs frameless in turn: a
//! block frame is a frame, so a framed `yield` is a violation like any
//! other frame-pushing call. Two things follow from the iterator having no
//! frame:
//!
//! - The block's home, the iterator's caller, is not found by walking the
//!   control frames, which do not contain the iterator: it is in the
//!   native frame being emitted, at a static distance, when the caller is
//!   the framed frame the chain runs in or a frameless frame of the chain
//!   (`AsmInst::YieldWindowLfp`), and further up the chain otherwise.
//!   A block that never looks at its home — no `self`, no instance
//!   variable, its outer locals reached at their static distance — gets
//!   none written at the `yield`: the static distance is recorded for the
//!   materializing exits, which write the home's LFP and `self` into the
//!   window themselves (`block_self_free`, `InlineCtx::lazy_home`).
//! - A materializing exit writes the call site's block into the
//!   iterator's header (`BlockHandler::from_caller`,
//!   `InlineCtx::block_handler`), so the interpreter finishing the call
//!   in a frame yields to the same block, whose home the materialized
//!   frame's previous control frame is.
//!
//! The `to_enum(..) { size }` of the iterator's `unless block_given?` arm
//! passes `body_ok` as a call with a block, and is never compiled:
//! `block_given?` folds to `true` at a call site with a literal block.
//!
//! An iterator is only tried frameless with a block that could run
//! frameless itself (`eligible`): the attempt would otherwise compile the
//! block framed before the `yield` rolls everything back. The iterators
//! written with this in mind keep the loop that matters in a body under
//! [`FRAMELESS_MAX_BYTECODES`] and call a helper for every other shape
//! (`Range#each` / `__each_generic`, `Numeric#step` / `__step_generic`).
//!
//! # A `&block` parameter
//!
//! A method that names its block (`def each(&blk)`) runs frameless like
//! one that does not, as long as it only tests the parameter or calls it
//! (`if blk`, `blk.call(x)`: `BlockParamTruth`, `BlockParamYields` /
//! `BlockParamRecv` / `BlockParamRecheck`, see `doc/block_param.md`) and
//! never assigns it, in its own body or from a block in it
//! (`block_param_assigned`). Anything else needs the Proc, which needs the
//! frame (`BlockArg`, `BlockArgProxy`: not in `body_ok`).
//!
//! The parameter's slot then stays empty for the whole call — a frameless
//! body makes no call that could reach its window behind the compiler's
//! back — so the block of the call site, a literal one or none
//! (`call_site_ok`), is all these instructions ask about, and the
//! compiler answers them (`JitContext::frameless_block_param`): the test
//! is a constant, and `blk.call(x)` is the frameless `yield` of an
//! iterator, after one test that `Proc#call` is still the builtin
//! (`AsmInst::GuardProcCall`; its exit recompiles, and the recompile
//! finds the mark set). The slot is cleared in the window for the
//! materializing exits (`fill_window`), which write the block into the
//! header as for any iterator.

use super::*;
use super::method_call::SpecializedCompileResult;
use crate::codegen::jitgen::context::{JitBlockInfo, UnitFailure};

///
/// Where the home of a block run by a frameless `yield` is at run time
/// (`JitContext::yield_home`).
///
#[derive(Clone, Copy, Debug)]
pub(in crate::codegen::jitgen) enum YieldHome {
    /// A framed frame, this many control-frame hops up from the current
    /// control frame (`AsmInst::YieldOuterLfp`).
    Cfp(usize),
    /// A frame of the native frame being emitted, this many bytes above
    /// the current frame's LFP (`AsmInst::YieldWindowLfp`).
    Window(i32),
}

/// The `LFP_BLOCK` word of a frame entered from *callid*: its literal
/// block, or none (a frameless call passes no other kind).
fn block_handler(store: &Store, callid: CallSiteId) -> u64 {
    match store[callid].block_fid {
        Some(fid) => BlockHandler::from_caller(fid).id(),
        None => 0,
    }
}

///
/// Bytecode limit for one frameless callee's body.
///
const FRAMELESS_MAX_BYTECODES: usize = 80;

///
/// Bytecode budget for one frameless chain: the bodies of every frameless
/// callee and block run inline under one call site of a framed frame,
/// siblings included (`JitContext::frameless_chain_enter`). Every call
/// site gets its own copy of the bodies, so this bounds the code a unit
/// can grow by per site.
///
/// Across ruby-bench the largest chain compiled under these two limits
/// is 133 bytecodes (optcarrot's `CPU#do_isr`, seven bodies), and the
/// budget stops a single attempt; what moved the code was the
/// per-callee limit, which used to be 40 and kept bodies such as
/// optcarrot's `PPU#render_pixel` (68) and rubyboy's `Timer#step` (73)
/// framed.
///
/// The chain is bounded by its own budget, not by the framed
/// specialization depth: charging frameless callees the framed budget
/// cut real chains at the wrong place, since one level short loses every
/// level (the bottom callee's plain call is a violation in its frameless
/// caller, whose rollback is one in its own caller, up to the top). Nor
/// by how deep it nests: the chains real code builds are wide, a
/// predicate calling a few accessors, rather than deep, and a budget on
/// the sum bounds both.
///
const FRAMELESS_CHAIN_BUDGET: usize = 160;

///
/// Can the call `callid` to *iseq_id* be tried frameless?
///
/// The callee must be a plain method — no outer frame, required and
/// optional positionals only, a `&block` parameter only when nothing
/// assigns it, no exception handler — small, and built only of
/// instructions that need no frame of their own. The call site must pass every required positional and any
/// number of the optional ones, and at most a literal block (see
/// "Iterators" above).
///
pub(super) fn eligible(
    store: &Store,
    func_id: FuncId,
    iseq_id: ISeqId,
    callid: CallSiteId,
) -> bool {
    let iseq = &store[iseq_id];
    let func = &store[func_id];
    let cs = &store[callid];
    iseq.outer.is_none()
        && callee_shape_ok(store, func_id, iseq_id, true)
        && call_site_ok(store, func_id, callid, true, true)
        && (func.req_num()..=func.reqopt_num()).contains(&cs.pos_num)
        && body_ok(store, iseq_id, false, cs.block_fid.is_some())
        // An iterator runs frameless only when its block does (a block
        // frame is a frame): with a block that cannot, the attempt would
        // compile the iterator and then the whole block, framed, only to
        // roll both back at the `yield` — for every site and every walk
        // of the loop around it (optcarrot's `341.step(589, 8) do .. end`
        // around a hundred lines of PPU: 3% of a 180-frame run).
        && cs
            .block_fid
            .is_none_or(|fid| block_could_run_frameless(store, fid) || !yields(store, iseq_id))
}

/// Could the literal block *fid* run frameless at some `yield`
/// ([`yield_eligible`] without the yield site)?
fn block_could_run_frameless(store: &Store, fid: FuncId) -> bool {
    store[fid]
        .is_iseq()
        .is_some_and(|bi| callee_shape_ok(store, fid, bi, false) && body_ok(store, bi, true, false))
}

/// Does the body of *iseq_id* `yield`?
fn yields(store: &Store, iseq_id: ISeqId) -> bool {
    let iseq = &store[iseq_id];
    (0..iseq.bytecode().len()).any(|i| {
        let pc = iseq.get_pc(BcIndex::from(i));
        matches!(TraceIr::from_pc(pc, store), TraceIr::Yield { .. })
    })
}

///
/// Can the `yield` at `callid` run the block *iseq_id* frameless?
///
/// The block is held to what [`eligible`] asks of a method, with the
/// positional count free: a block drops the arguments it has no parameter
/// for and binds `nil` to the parameters it is not given (`apply_args`,
/// `LinkMode::from_caller_inner`), which `fill_yield_window` follows. Of
/// the ways a block reaches its outer frame, only its outer locals pass
/// `body_ok`.
///
pub(super) fn yield_eligible(
    store: &Store,
    block_fid: FuncId,
    iseq_id: ISeqId,
    callid: CallSiteId,
) -> bool {
    callee_shape_ok(store, block_fid, iseq_id, false)
        && call_site_ok(store, block_fid, callid, false, false)
        && body_ok(store, iseq_id, true, false)
}

///
/// Can the `yield` at `callid` run the block *iseq_id* frameless although
/// it is not a simple call ([`yield_eligible`]), because all that stands
/// in the way is how its arguments become the parameters: `yield x` into
/// `{ |a, b| .. }`, which takes a lone value apart, or `yield(*xs)` and
/// `yield(x, *xs)`? The answer is the fill, given *imm_scalar* (`yield_lone_arg`'s
/// second answer: no immediate converts with `to_ary`).
///
/// The block is the same one — required parameters only, a body that
/// needs no frame — and what differs is the fill: which parameter gets
/// what is decided at run time, from the value
/// (`AsmInst::YieldExpandWindow`). The parameters are then values the
/// block's compile knows nothing about, where a simple call's are the
/// arguments' own states.
///
pub(super) fn yield_expand_eligible(
    store: &Store,
    block_fid: FuncId,
    iseq_id: ISeqId,
    callid: CallSiteId,
    imm_scalar: bool,
) -> Option<YieldFill> {
    let cs = &store[callid];
    let callee = &store[block_fid];
    if cs.block_fid.is_some() {
        return None;
    }
    let fill = super::method_call::yield_fill(cs, callee, imm_scalar)?;
    if cs.no_expand && fill.splat.is_none() {
        return None;
    }
    (callee_shape_ok(store, block_fid, iseq_id, false) && body_ok(store, iseq_id, true, false))
        .then_some(fill)
}

///
/// Is the basic block *target* of *iseq* reached from its entry without
/// taking a branch side the counts call cold (`Bytecode::cold_branch_side`),
/// nor, with *watched*, a rare one (`Bytecode::watch_branch_side`)? The
/// edges a frameless body compiled with cold sides pruned leaves out
/// (`JitContext::cold_side`).
///
fn reached_when_pruned(iseq: &ISeqInfo, target: BasicBlockId, watched: bool) -> bool {
    let info = &iseq.bb_info;
    let mut seen = vec![false; info.len()];
    let mut stack = vec![BasicBlockId::new(0)];
    while let Some(bb) = stack.pop() {
        if std::mem::replace(&mut seen[bb.index()], true) {
            continue;
        }
        if bb == target {
            return true;
        }
        stack.extend(succs_when_pruned(iseq, bb, watched));
    }
    false
}

///
/// The successors of *bb* but for a branch side the counts call cold, or,
/// with *watched*, a rare one (see [`reached_when_pruned`]).
///
fn succs_when_pruned(
    iseq: &ISeqInfo,
    bb: BasicBlockId,
    watched: bool,
) -> impl Iterator<Item = BasicBlockId> + '_ {
    let info = &iseq.bb_info;
    let end = info[bb].end;
    let last = iseq.get_pc(end);
    let cold = if last.is_counted_branch() {
        last.cold_branch_side()
            .or_else(|| watched.then(|| last.watch_branch_side()).flatten())
    } else {
        None
    };
    let fallthrough = (end.to_usize() + 1 < iseq.bytecode().len()).then(|| info.get_bb_id(end + 1));
    info.succ(bb)
        .iter()
        .copied()
        .filter(move |&succ| match cold {
            Some(true) => Some(succ) == fallthrough,
            Some(false) => Some(succ) != fallthrough,
            None => true,
        })
}

/// The callee's parameter list and body shape: no block parameter,
/// required positionals only, no exception handler, small.
///
/// With *keywords* (a method, not a block), a `&block` parameter that is
/// never assigned is allowed (see "A `&block` parameter" above), and so
/// are optional positionals and named keyword parameters (required or
/// with a default): the call site binds them as plain slot stores (`fill_window`),
/// and the specialized entry knows statically which ones were given
/// (`LinkMode::from_caller` binds a missing one `None`), so the body's
/// `CheckLocal` prologue is a static branch and only the defaults this
/// call site needs are compiled. A `**kwrest` would need a `Hash`, and
/// stays framed.
fn callee_shape_ok(store: &Store, func_id: FuncId, iseq_id: ISeqId, keywords: bool) -> bool {
    let iseq = &store[iseq_id];
    let func = &store[func_id];
    !((!keywords && iseq.block_param().is_some())
        || (!keywords && !func.meta().is_simple())
        || (!keywords && func.opt_num() != 0)
        || func.post_num() != 0
        || func.is_rest()
        || func.kw_rest().is_some()
        || (!keywords && !func.kw_names().is_empty())
        || iseq.has_exception_handler()
        || iseq.code_size() > FRAMELESS_MAX_BYTECODES
        // Last: it reads the body, and the blocks in it.
        || block_param_assigned(store, iseq_id))
}

///
/// Is the named `&block` parameter of the method *iseq_id* assigned
/// anywhere: by the method's own body, or by a literal block in it,
/// however deep? One that never is can be a frameless method's
/// (`JitContext::frameless_block_param`): a frameless body makes no call
/// that could reach its window otherwise (`binding`, `eval`).
///
pub(in crate::codegen::jitgen) fn block_param_assigned(store: &Store, iseq_id: ISeqId) -> bool {
    /// Does *iseq_id*, *depth* blocks inside the method, write the
    /// method's *slot*?
    fn writes(store: &Store, iseq_id: ISeqId, depth: usize, slot: SlotId) -> bool {
        let iseq = &store[iseq_id];
        // A body with a handler is never frameless, and its handler-side
        // instructions are not for `TraceIr` to read: it may write.
        if iseq.has_exception_handler() {
            return true;
        }
        (0..iseq.bytecode().len()).any(|i| {
            let pc = iseq.get_pc(BcIndex::from(i));
            let ir = TraceIr::from_pc(pc, store);
            let here = match &ir {
                TraceIr::StoreDynVar(dst, _) => dst.outer == depth && dst.reg == slot,
                _ => depth == 0 && loop_analysis::written_slots(&ir, store).contains(&slot),
            };
            // The only instruction with a literal block that a frameless
            // body, or a block run frameless in it, may hold (`body_ok`).
            let in_block = match &ir {
                TraceIr::MethodCall { callid, .. } => store[*callid]
                    .block_fid
                    .and_then(|fid| store[fid].is_iseq())
                    .is_some_and(|block| writes(store, block, depth + 1, slot)),
                _ => false,
            };
            here || in_block
        })
    }
    store[iseq_id]
        .block_param_slot()
        .is_some_and(|slot| writes(store, iseq_id, 0, slot))
}

/// The call site: plain positionals, no splat, no `**hash`, no block
/// but a literal one with *block*. Literal keywords only with
/// *keywords*, and only those `is_simple_call` accepts: every required
/// keyword given, none the callee has no parameter for.
fn call_site_ok(
    store: &Store,
    func_id: FuncId,
    callid: CallSiteId,
    keywords: bool,
    block: bool,
) -> bool {
    let cs = &store[callid];
    !((!block && cs.block_fid.is_some())
        || cs.block_arg.is_some()
        || cs.forwarding
        || !cs.splat_pos().is_empty()
        || !cs.hash_splat_pos().is_empty()
        || (!keywords && cs.kw_may_exists())
        || !store.is_simple_call(func_id, callid))
}

/// Is the body built only of instructions that need no frame of their own?
///
/// A block (*block*) may also read and write its outer frames' locals
/// (`LoadDynVar` / `StoreDynVar`): those frames are frames of the unit,
/// addressed from the window like from a block frame of its own
/// (`JitContext::specialized_ids_at_pos` counts the window's link as its
/// position in the yielding frame). A method called with a literal block
/// (*given*) may `yield` to it instead (see "Iterators" above).
///
/// A call that passes a literal block is let through when the block could
/// run frameless itself — the call is then likely a frameless iterator's —
/// or, in a method that is given a block, at all: there it is the dead
/// `to_enum(..) { size }` of the iterator's own `unless block_given?`.
/// Letting every such call through cost the compile of every unit that
/// calls a small method with an iterator in it, rolled back at the call.
fn body_ok(store: &Store, iseq_id: ISeqId, block: bool, given: bool) -> bool {
    let iseq = &store[iseq_id];
    (0..iseq.bytecode().len()).all(|i| {
        let pc = iseq.get_pc(BcIndex::from(i));
        match TraceIr::from_pc(pc, store) {
            TraceIr::Br(..)
            | TraceIr::CondBr(..)
            | TraceIr::NilBr(..)
            | TraceIr::OptCase { .. }
            | TraceIr::FrozenLiteral(..)
            | TraceIr::StringFreeze(..)
            | TraceIr::Literal(..)
            | TraceIr::Array { .. }
            | TraceIr::Hash { .. }
            | TraceIr::Range { .. }
            | TraceIr::LoadConst(..)
            | TraceIr::LoadIvar(..)
            | TraceIr::StoreIvar(..)
            | TraceIr::UnOp { .. }
            | TraceIr::BinOp { .. }
            | TraceIr::BinCmp { .. }
            | TraceIr::Index { .. }
            | TraceIr::IndexAssign { .. }
            | TraceIr::Ret(..)
            | TraceIr::Mov(..)
            | TraceIr::InitMethod(..)
            // The keyword-default prologue. Its operand is a keyword
            // parameter whose presence the specialized entry knows, so
            // it compiles to a static branch (or a test of the slot the
            // window filled).
            | TraceIr::CheckLocal(..)
            // A loop's head polls through a side exit of its own (see the
            // "Loops" section above).
            | TraceIr::LoopStart { .. }
            | TraceIr::LoopEnd
            | TraceIr::Cover(..)
            // A frameless method knows whether it was given a block; a block
            // whose method does not finds out through its outer word
            // (`AsmIr::reads_outer_word`). The same goes for `block_given?`.
            | TraceIr::DefinedYield { .. }
            // A constant, unless the answer depends on the frame, which is
            // caught as a violation.
            | TraceIr::DefinedSuper { .. }
            | TraceIr::InlineCache => true,
            // A short multiple assignment copies an `Array` in place and
            // deopts on anything else (`AsmInst::ExpandArrayGuarded`).
            TraceIr::ExpandArray {
                dst: (_, len, None),
                ..
            } => (1..=8).contains(&len),
            // A call is compiled as whatever the call site resolves to; one
            // that needs a frame or can raise is caught as a violation. A
            // literal block is either dead code, the `to_enum(..) { size }`
            // of an iterator whose `block_given?` folds, or a frameless
            // iterator's. The latter is only admitted when the site's
            // cached callee is a Ruby iterator that could run frameless
            // and the block could too: a site that resolves to a native
            // iterator or a framed one is a sure violation, and admitting
            // it compiled every enclosing body only to roll it back.
            TraceIr::MethodCall { callid, cache, .. } => {
                let cs = &store[callid];
                cs.block_arg.is_none()
                    && match cs.block_fid {
                        None => true,
                        Some(_) if given => true,
                        Some(fid) => {
                            frameless_iterator_cached(store, callid, &cache)
                                && block_could_run_frameless(store, fid)
                        }
                    }
            }
            // The operand of the `*splat` of a `yield(x, *xs)`, the next
            // instruction: an Array as it is, anything else a deopt
            // (`TraceIr::ToA` in `compile_instruction`), until one has
            // been met there. Any other splat is an argument of a call
            // that needs a frame. `blk.call(*xs)` on the method's `&blk`
            // has the branches between its `yield` and its call in between,
            // one before and one after `BlockParamRecheck`
            // (`doc/block_param.md`).
            TraceIr::ToA { .. } => {
                let at = |i: usize| {
                    (i < iseq.bytecode().len())
                        .then(|| TraceIr::from_pc(iseq.get_pc(BcIndex::from(i)), store))
                };
                let splat_yield = |i: usize| {
                    matches!(
                        at(i),
                        Some(TraceIr::Yield { callid })
                            if store[callid].pos_num != 0
                                && store[callid].splat_pos() == [store[callid].pos_num - 1]
                    )
                };
                !block
                    && given
                    && !pc.impure_helper()
                    && (splat_yield(i + 1)
                        || (matches!(at(i + 1), Some(TraceIr::CondBr(_, _, _, BrKind::BrIfNot)))
                            && matches!(at(i + 2), Some(TraceIr::BlockParamRecheck(..)))
                            && matches!(at(i + 3), Some(TraceIr::CondBr(..)))
                            && splat_yield(i + 4)))
            }
            TraceIr::LoadDynVar(..) | TraceIr::StoreDynVar(..) => block,
            // The method's own `&block` parameter, read in place: what the
            // call site passes (`JitContext::frameless_block_param`).
            TraceIr::BlockParamTruth(_, 0, _)
            | TraceIr::BlockParamYields(_, 0, _)
            | TraceIr::BlockParamRecv(_, 0, _)
            | TraceIr::BlockParamRecheck(_, 0) => !block,
            // Only a frameless `yield` compiles (a block frame is a frame),
            // and only to the literal block of the call site.
            TraceIr::Yield { .. } => !block && given,
            _ => false,
        }
    })
}

///
/// Does the frameless block *iseq_id* (one [`yield_eligible`] passed) never
/// use its `self`: no instruction reads slot 0 (a call on `self`, a `self`
/// literal), none reads an instance variable, and no call passes a
/// literal block, whose own body could reach this block's frame through
/// the chain? Then, with a compiled body that reads neither its header
/// nor its outer word (`SpecializedCompileResult::reads_outer`) and does
/// not count on rdi, the yield site writes no home into the block's
/// window and leaves it to a materializing exit (`InlineCtx::lazy_home`).
///
fn block_self_free(store: &Store, iseq_id: ISeqId) -> bool {
    let iseq = &store[iseq_id];
    (0..iseq.bytecode().len()).all(|i| {
        let pc = iseq.get_pc(BcIndex::from(i));
        let ir = TraceIr::from_pc(pc, store);
        if ir.read_slots(store).contains(&SlotId::self_()) {
            return false;
        }
        match ir {
            TraceIr::LoadIvar(..) | TraceIr::StoreIvar(..) => false,
            TraceIr::MethodCall { callid, .. } => store[callid].block_fid.is_none(),
            _ => true,
        }
    })
}

///
/// Does the call site *callid*, which passes a literal block, resolve
/// (by its inline cache) to a Ruby iterator that could run frameless
/// there? A conservative answer from what the VM has seen: a site not yet
/// executed, or a native or `method_missing` callee, is not one.
///
fn frameless_iterator_cached(store: &Store, callid: CallSiteId, cache: &MethodCache) -> bool {
    let MethodCache::Cached(entry) = cache else {
        return false;
    };
    store[entry.func_id]
        .is_iseq()
        .is_some_and(|ci| eligible(store, entry.func_id, ci, callid))
}

/// The cost of a tree that no chain can hold: more than any budget, and
/// small enough to be added up.
const NEVER_FRAMELESS: usize = u32::MAX as usize;

///
/// How many calls deep [`tree_cost`] follows a chain. A body that makes a
/// call is at least four bytecodes (the prologue, the receiver, the call,
/// the return), so a chain this deep is over the budget.
///
const TREE_COST_DEPTH: usize = FRAMELESS_CHAIN_BUDGET / 4;

///
/// The cost of the call of *func_id*, the method *iseq_id*, at *callid*
/// (see [`FramelessCosts`]). *stack* is the bodies the call is in, as far
/// as the walk that asks has come.
///
fn call_cost(
    store: &Store,
    costs: &FramelessCosts,
    func_id: FuncId,
    iseq_id: ISeqId,
    callid: CallSiteId,
    stack: &mut Vec<ISeqId>,
) -> Option<usize> {
    let key = (callid, func_id);
    if let Some(cost) = costs.borrow().get(&key) {
        return *cost;
    }
    let cost = eligible(store, func_id, iseq_id, callid).then(|| {
        let block = store[callid].block_fid.and_then(|fid| store[fid].is_iseq());
        tree_cost(store, costs, iseq_id, block, stack)
    });
    costs.borrow_mut().insert(key, cost);
    cost
}

///
/// The bytecodes a frameless compile of *iseq_id* would add to its chain:
/// its own, and those of every body it would run in line — the methods its
/// inline caches name, and the *block* it was given where it yields.
/// [`NEVER_FRAMELESS`] when one of its calls needs a frame.
///
/// An estimate, for deciding whether to try (`try_frameless_iseq`); what
/// the compile finds is what counts. It follows the paths that have run:
/// not a side the counts call cold or rare, which the second attempt or a
/// later unit leaves to the interpreter, nor past a call never executed,
/// which compiles to an exit. It can be too high, where the compile knows
/// more than the caches do — a branch on a constant argument, a receiver
/// of another class than the interpreter last saw — and the call is then
/// made in a frame. Where it cannot tell (a site with several receiver
/// classes, a call an inline generator may take) it counts nothing.
///
fn tree_cost(
    store: &Store,
    costs: &FramelessCosts,
    iseq_id: ISeqId,
    block: Option<ISeqId>,
    stack: &mut Vec<ISeqId>,
) -> usize {
    let iseq = &store[iseq_id];
    // Not compiled yet: nothing to read.
    if iseq.is_lazy() {
        return 0;
    }
    // A recursion ends in a call.
    if stack.contains(&iseq_id) || stack.len() == TREE_COST_DEPTH {
        return NEVER_FRAMELESS;
    }
    stack.push(iseq_id);
    let mut total = iseq.code_size();
    let mut seen = vec![false; iseq.bb_info.len()];
    let mut work = vec![BasicBlockId::new(0)];
    'blocks: while let Some(bb) = work.pop() {
        if std::mem::replace(&mut seen[bb.index()], true) {
            continue;
        }
        let (begin, end) = (iseq.bb_info[bb].begin, iseq.bb_info[bb].end);
        for i in begin.to_usize()..=end.to_usize() {
            match TraceIr::from_pc(iseq.get_pc(BcIndex::from(i)), store) {
                TraceIr::MethodCall { callid, cache, .. } => {
                    let MethodCache::Cached(entry) = cache else {
                        continue 'blocks;
                    };
                    total += site_cost(store, costs, callid, entry.func_id, stack);
                }
                TraceIr::Yield { .. } => {
                    if let Some(block) = block {
                        total += tree_cost(store, costs, block, None, stack);
                    }
                }
                _ => {}
            }
            if total > FRAMELESS_CHAIN_BUDGET {
                break 'blocks;
            }
        }
        work.extend(succs_when_pruned(iseq, bb, true));
    }
    stack.pop();
    total.min(NEVER_FRAMELESS)
}

///
/// What the call at *callid*, whose inline cache names *func_id*, adds to
/// the chain of the body it is in ([`tree_cost`]).
///
fn site_cost(
    store: &Store,
    costs: &FramelessCosts,
    callid: CallSiteId,
    func_id: FuncId,
    stack: &mut Vec<ISeqId>,
) -> usize {
    let cs = &store[callid];
    if cs.pmc.is_polymorphic()
        || store.class_new_fid() == Some(func_id)
        || store.inline_info.get_inline(func_id).is_some()
    {
        return 0;
    }
    let func = &store[func_id];
    match func.kind {
        FuncKind::ISeq(iseq) => {
            // Folded, or a trampoline with rules of its own.
            if store[iseq].hint != ISeqHint::Normal || func.params().forwards() {
                return 0;
            }
            call_cost(store, costs, func_id, iseq, callid, stack).unwrap_or_else(|| {
                // Some calls of the core's own methods are not compiled as
                // calls (`(0...n).include?(i)`).
                if func.meta().is_internal_builtin() && cs.block_fid.is_none() {
                    0
                } else {
                    NEVER_FRAMELESS
                }
            })
        }
        FuncKind::Builtin { .. } if store.leaf_builtin(func_id).is_none() => NEVER_FRAMELESS,
        _ => 0,
    }
}

/// See `JitContext::frameless_entry`.
#[derive(Clone, Copy)]
struct FramelessEntry {
    /// The chain's bytecode count the body would have entered at.
    chain_bc: usize,
    budget_hits: usize,
    unit_refusals: usize,
    /// The lengths of `FramelessPolicy::rejected_log` and `new_failures`:
    /// what is past them when the compile is abandoned is its own.
    rejected: usize,
    failures: usize,
    /// `FramelessPolicy::prune_cold_branches`: the compile starts pruned.
    prune: bool,
    residue: FramelessResidue,
}

/// See `JitContext::frameless_residue`.
#[derive(Clone, Copy, PartialEq)]
struct FramelessResidue {
    widened: usize,
    kept: usize,
    claim_barrier: bool,
    frame: [bool; 4],
}

impl<'a> JitContext<'a> {
    ///
    /// Should an inline generator call its builtin's *pure* helper at this
    /// site, rather than the ordinary one?
    ///
    /// Some helpers run Ruby code only in a corner of their domain — the
    /// default proc of a `Hash#[]` miss, a key whose `#hash` is
    /// user-defined — and are otherwise plain Rust. The ordinary helper
    /// handles the corner itself, which puts an error exit behind it that
    /// a frameless body cannot contain (`AsmIr::new_error`). The pure
    /// helper answers everything outside the corner and *declines* the
    /// corner (returns 0, raising nothing), and the body deopts
    /// ([`Self::pure_helper_exit`]), so the interpreter performs the
    /// operation again in a frame of its own. That is only worth it where
    /// the frame is what is at stake: in a frameless body. A site whose
    /// pure helper ever declined is stamped by its exit and takes the
    /// ordinary helper from the recompile on.
    ///
    pub(crate) fn wants_pure_helper(&self, state: &AbstractState) -> bool {
        self.in_frameless_frame() && !state.pc().impure_helper()
    }

    ///
    /// Is the call to *fid* at *callid* one a frameless body may make as
    /// it is: a leaf builtin (`globals::LeafCall`) in an argument form it
    /// is a leaf for?
    ///
    pub(super) fn leaf_call(&self, state: &AbstractState, fid: FuncId, callid: CallSiteId) -> bool {
        use crate::globals::LeafCall;
        if !self.in_frameless_frame() {
            return false;
        }
        let Some(leaf) = self.store.leaf_builtin(fid) else {
            return false;
        };
        let cs = &self.store[callid];
        if !cs.is_simple() || cs.block_fid.is_some() || cs.block_arg.is_some() {
            return false;
        }
        match leaf {
            LeafCall::Always => true,
            LeafCall::IntArgs => (cs.args..cs.args + cs.pos_num).all(|r| state.is_fixnum(r)),
        }
    }

    ///
    /// The exit after a pure helper call ([`Self::wants_pure_helper`]):
    /// deopt when it declined. The exit stamps the site and recompiles
    /// the unit after a few misses (`RecompileReason::ImpureHelper`), so a
    /// site that keeps reaching the corner goes back to the ordinary
    /// helper instead of deopting on every call.
    ///
    pub(crate) fn pure_helper_exit(&self, state: &AbstractState, ir: &mut AsmIr) {
        let deopt = self.pure_helper_miss(state, ir);
        ir.deopt_if_null(deopt);
    }

    /// Also used by an inline guard before a helper that may only
    /// accept operands requiring no Ruby coercion.
    pub(crate) fn pure_helper_miss(&self, state: &AbstractState, ir: &mut AsmIr) -> AsmDeopt {
        match self.recv_miss_recompile_target() {
            Some(target) => ir.new_recompile_deopt(state, RecompileReason::ImpureHelper, target),
            None => ir.new_deopt(state),
        }
    }

    ///
    /// Charge *iseq*'s body to the frameless chain it would join
    /// ([`FRAMELESS_CHAIN_BUDGET`]); a call from a framed frame starts a
    /// new chain. `None` when the body does not fit, which is not a
    /// rejection of the callee (`FramelessPolicy::rejected`): it may well fit in
    /// another chain. Otherwise the chain's count before the charge, for a
    /// rollback to restore.
    ///
    fn frameless_chain_enter(&mut self, iseq: ISeqId) -> Option<usize> {
        if self.frameless_chain_len() == 0 {
            self.frameless.chain_bc = 0;
        }
        let save = self.frameless.chain_bc;
        let total = save + self.store[iseq].code_size();
        if total > FRAMELESS_CHAIN_BUDGET {
            self.frameless.budget_hits += 1;
            return None;
        }
        self.frameless.chain_bc = total;
        self.frameless.entered_log.push(iseq);
        Some(save)
    }

    ///
    /// Can the call of *func_id* at *callid* be tried frameless
    /// ([`eligible`])? Whether it would fit its chain is asked later
    /// (`frameless_fits`), of the same table.
    ///
    pub(super) fn frameless_eligible(
        &self,
        func_id: FuncId,
        iseq: ISeqId,
        callid: CallSiteId,
    ) -> bool {
        let costs = &self.frameless.costs;
        call_cost(self.store, costs, func_id, iseq, callid, &mut vec![]).is_some()
    }

    ///
    /// Does the tree of the call of *func_id* at *callid*, by its estimate
    /// ([`tree_cost`]), fit what is left of the chain it would join? One
    /// that does not is counted as a miss of the budget, whichever way it
    /// does not fit: the caches it was read from go on changing, so nothing
    /// is to be remembered about the callee or about the frameless body
    /// that makes the call.
    ///
    pub(super) fn frameless_fits(
        &mut self,
        func_id: FuncId,
        iseq: ISeqId,
        callid: CallSiteId,
    ) -> bool {
        let costs = &self.frameless.costs;
        let cost = call_cost(self.store, costs, func_id, iseq, callid, &mut vec![]);
        let fits = cost
            .is_some_and(|cost| self.frameless_chain_entry_bc() + cost <= FRAMELESS_CHAIN_BUDGET);
        if !fits {
            self.frameless.budget_hits += 1;
        }
        fits
    }

    ///
    /// The count a frameless chain would stand at when the next body
    /// enters it: zero from a framed frame, which starts a new chain.
    ///
    fn frameless_chain_entry_bc(&self) -> usize {
        if self.frameless_chain_len() == 0 {
            0
        } else {
            self.frameless.chain_bc
        }
    }

    ///
    /// Is *iseq* known not to compile frameless from here? Either this
    /// unit already abandoned it somewhere (`FramelessPolicy::rejected`), or its
    /// tree did not fit the chain budget from a count no larger than the
    /// current one (`FramelessPolicy::budget_rejected`).
    ///
    /// Either refusal is counted, for the frameless compile it happens
    /// inside: that one fails with the call it leaves behind, and
    /// `frameless_reject` must know that its failure is second-hand.
    ///
    pub(super) fn frameless_refused(&mut self, iseq: ISeqId) -> bool {
        if self.frameless.rejected.contains_key(&iseq) {
            self.frameless.unit_refusals += 1;
            true
        } else if self
            .frameless
            .budget_rejected
            .get(&iseq)
            .is_some_and(|at| self.frameless_chain_entry_bc() >= *at)
        {
            self.frameless.budget_hits += 1;
            true
        } else {
            false
        }
    }

    ///
    /// Record a frameless compile of *iseq* that was abandoned. One that
    /// ran into the chain budget on the way (*budget_hits* is the counter
    /// before it began) says nothing about the callee in a shorter chain:
    /// it is only kept from being tried again from this count or a larger
    /// one. Without that distinction a small callee whose own callee
    /// happened not to fit the end of one long chain was refused at every
    /// other site of the unit, where it would have started a chain of its
    /// own.
    ///
    /// Any other failure keeps the callee from being tried again in this
    /// unit (`FramelessPolicy::rejected`), as it always did. When it is the
    /// callee's own at this *site*, it is also remembered for the
    /// compilations to come (`frameless_failed`): a failed attempt
    /// compiles the body, and everything frameless beneath it, only to
    /// roll it back, and without the memory every later compilation that
    /// reaches the site pays that again. It is not the callee's own when
    /// a body beneath it was refused only because this unit had abandoned
    /// that one elsewhere (*unit_refusals* moved): a later compilation
    /// does not try that one there again, and so may well get through
    /// here.
    ///
    fn frameless_reject(&mut self, site: FramelessSite, entry: FramelessEntry, watch: bool) {
        let iseq = site.1;
        if self.frameless.budget_hits != entry.budget_hits {
            self.frameless.budget_rejected.insert(iseq, entry.chain_bc);
        } else {
            self.frameless.rejected.insert(iseq, watch);
            self.frameless.rejected_log.push((iseq, watch));
            if self.frameless.unit_refusals == entry.unit_refusals {
                self.frameless.new_failures.push((site, watch));
                // The other walks of this compilation, and its code
                // generation pass, take it from here (`UnitFailed`),
                // unless the compile left more behind than they would
                // put back: what it logged for the outer frames stays
                // when it is rolled back (`specialized_compile`), and a
                // walk that skipped it would not be the walk that made it.
                if self.frameless_residue() != entry.residue {
                    return;
                }
                let frameless = &self.frameless;
                let failure = UnitFailure {
                    watch,
                    rejected: frameless.rejected_log[entry.rejected..].to_vec(),
                    failures: frameless.new_failures[entry.failures..].to_vec(),
                };
                frameless
                    .unit_failed
                    .table
                    .borrow_mut()
                    .insert((site, entry.prune), std::rc::Rc::new(failure));
            }
        }
    }

    ///
    /// What a frameless compile that is rolled back leaves in the context
    /// besides its rejections: the widenings and the kept views it logged
    /// for the outer frames, the claim barrier, and the flags of the frame
    /// it was called from. Equal before and after means it left none.
    ///
    fn frameless_residue(&self) -> FramelessResidue {
        let frame = self.current_frame();
        let marks = self.spec_memo_marks();
        FramelessResidue {
            widened: marks.widened,
            kept: marks.kept,
            claim_barrier: marks.claim_barrier,
            frame: [
                frame.had_deopt,
                frame.generic_yield,
                frame.has_boxed_return,
                frame.ivar_heap_accessed,
            ],
        }
    }

    ///
    /// Has a frameless compile at *site* already been abandoned on its own
    /// account in this compilation, by another walk or earlier in this one
    /// (`UnitFailed`)? Then this one is abandoned as that one was, without
    /// compiling the body: what it left in `rejected` and `new_failures`
    /// is put there again, and its `watch` is the answer.
    ///
    /// Asked where the compile would begin, past the refusals and the
    /// chain budget, which are answered for this walk and this chain.
    ///
    fn frameless_replay(&mut self, site: FramelessSite, entry: FramelessEntry) -> Option<bool> {
        let unit_failed = &self.frameless.unit_failed;
        let failure = unit_failed
            .table
            .borrow()
            .get(&(site, entry.prune))
            .cloned()?;
        unit_failed.replays.set(unit_failed.replays.get() + 1);
        for &(iseq, watch) in &failure.rejected {
            self.frameless.rejected.insert(iseq, watch);
            self.frameless.rejected_log.push((iseq, watch));
        }
        self.frameless
            .new_failures
            .extend(failure.failures.iter().copied());
        Some(failure.watch)
    }

    ///
    /// Where a frameless compile starts from, for `frameless_reject` to
    /// tell what kind of failure it was.
    ///
    fn frameless_entry(&self) -> FramelessEntry {
        FramelessEntry {
            chain_bc: self.frameless_chain_entry_bc(),
            budget_hits: self.frameless.budget_hits,
            unit_refusals: self.frameless.unit_refusals,
            rejected: self.frameless.rejected_log.len(),
            failures: self.frameless.new_failures.len(),
            prune: self.frameless.prune_cold_branches,
            residue: self.frameless_residue(),
        }
    }

    ///
    /// The key an abandoned frameless compile is remembered under
    /// (`frameless_failed`): the call site, the callee, and the classes
    /// the site knows for the receiver and the arguments.
    ///
    /// The classes are there because the body is compiled against them.
    /// `set_start_location(node)`, two attribute writes on `node`, needs a
    /// frame where the class of `node` is not known and the writes are
    /// polymorphic sends, and is frameless where the same call site has
    /// been inlined under a caller that just built the node. The call
    /// site is there because the callee and the classes do not say
    /// everything either (an argument's constant value, the caller's
    /// chain); it only costs sharing.
    ///
    fn frameless_site(
        &self,
        state: &AbstractState,
        callid: CallSiteId,
        iseq: ISeqId,
        recv_class: Option<CachedClass>,
    ) -> FramelessSite {
        use std::hash::{Hash, Hasher};
        let callsite = &self.store[callid];
        let mut h = std::collections::hash_map::DefaultHasher::new();
        recv_class.hash(&mut h);
        // Which branch sides the counts call cold: a compile that failed
        // with a side compiled may succeed with it pruned.
        for bc in self.store[iseq].bytecode() {
            if bc.is_counted_branch() {
                bc.cold_branch_side().hash(&mut h);
            }
        }
        for i in 0..callsite.pos_num {
            state.class(callsite.args + i).hash(&mut h);
        }
        (callid, iseq, h.finish())
    }

    ///
    /// Compile the call `callid` to *iseq* as a frameless specialized
    /// call. `None` when the callee turned out not to be frameless: the
    /// compile is then rolled back, leaving `state` and `ir` as they were,
    /// and the caller compiles the site some other way.
    ///
    pub(super) fn try_frameless_iseq(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        callid: CallSiteId,
        recv_class: CachedClass,
        func_id: FuncId,
        iseq: ISeqId,
    ) -> Option<CompileResult> {
        let site = self.frameless_site(state, callid, iseq, Some(recv_class));
        if self.frameless_refused(iseq) {
            self.frameless.watch = self.frameless.rejected.get(&iseq).copied().unwrap_or(false);
            return None;
        }
        if let Some(&watch) = self.frameless.failed.get(&site) {
            self.frameless.watch = watch;
            return None;
        }
        if !self.frameless_fits(func_id, iseq, callid) {
            return None;
        }
        let entry = self.frameless_entry();
        let chain_save = self.frameless_chain_enter(iseq)?;
        if let Some(watch) = self.frameless_replay(site, entry) {
            self.frameless.chain_bc = chain_save;
            self.frameless.watch = watch;
            return None;
        }
        let chain_entered = self.frameless.chain_bc;
        // The same rollback as `method_call_with_residual`'s.
        let ir_save = ir.save();
        let state_save = state.clone();
        let depth = self.stack_frame_len();
        let unfrozen_save = (self.unfrozen_slots.clone(), self.instr_unfrozen.clone());
        let spec_len = self.specialized_methods_len();
        let mut prune = self.frameless.prune_cold_branches;
        loop {
            let outer_prune = std::mem::replace(&mut self.frameless.prune_cold_branches, prune);
            self.frameless.violation_at = None;
            let res = self.specialized_iseq(
                state, ir, callid, recv_class, func_id, iseq, true, None, true,
            );
            self.frameless.prune_cold_branches = outer_prune;
            if let Ok(res) = res {
                return Some(res);
            }
            assert_eq!(
                self.stack_frame_len(),
                depth,
                "a rolled-back frameless compile left frames on the specialization stack"
            );
            ir.restore(ir_save);
            self.specialized_methods_truncate(spec_len);
            *state = state_save.clone();
            (self.unfrozen_slots, self.instr_unfrozen) = unfrozen_save.clone();
            self.discard_cond_results();
            let violation = self.frameless.violation_at.take();
            if !prune && self.pruning_may_help(iseq, violation) {
                prune = true;
                self.frameless.chain_bc = chain_entered;
                continue;
            }
            let watch = self.watch_may_help(iseq, violation);
            self.frameless_reject(site, entry, watch);
            self.frameless.chain_bc = chain_save;
            self.frameless.watch = watch;
            return None;
        }
    }

    ///
    /// Could a frameless compile of *iseq* that needed a frame succeed
    /// with the branch sides the interpreter's counts call cold
    /// (`Bytecode::cold_branch_side`) left to the interpreter
    /// (`prune_cold_branches`)? Not when it has no such side, nor when
    /// the block where it needed the frame (*violation*,
    /// `FramelessPolicy::violation_at`) is still reached without them.
    ///
    fn pruning_may_help(&self, iseq: ISeqId, violation: Option<(ISeqId, BasicBlockId)>) -> bool {
        let iseq_info = &self.store[iseq];
        if !iseq_info
            .bytecode()
            .iter()
            .any(|bc| bc.is_counted_branch() && bc.cold_branch_side().is_some())
        {
            return false;
        }
        match violation {
            Some((at, bb)) if at == iseq => !reached_when_pruned(iseq_info, bb, false),
            _ => true,
        }
    }

    ///
    /// Would *iseq*, which could not be frameless, be frameless once a
    /// rare side it has (`Bytecode::watch_branch_side`) turned cold? Only
    /// when the block where it needed the frame (*violation*) is cut off
    /// by pruning the cold and the rare sides together. The call site
    /// then specializes the callee framed rather than calling it, so that
    /// its copy in the unit watches the rare side and recompiles the unit
    /// once it has turned cold (`ColdSide::Watch`): the unit is what has
    /// to try the callee frameless again, and the callee's own compiled
    /// body cannot tell it to.
    ///
    fn watch_may_help(&self, iseq: ISeqId, violation: Option<(ISeqId, BasicBlockId)>) -> bool {
        let iseq_info = &self.store[iseq];
        if !iseq_info
            .bytecode()
            .iter()
            .any(|bc| bc.is_counted_branch() && bc.watch_branch_side().is_some())
        {
            return false;
        }
        match violation {
            Some((at, bb)) if at == iseq => !reached_when_pruned(iseq_info, bb, true),
            _ => false,
        }
    }

    ///
    /// Compile the `yield` at `callid` to the block *iseq* as a frameless
    /// specialized call — the yield counterpart of [`Self::try_frameless_iseq`],
    /// with the same rollback when the block turns out not to be frameless.
    /// Only called when [`yield_eligible`] passed, or, with *expand*,
    /// [`yield_expand_eligible`].
    ///
    pub(super) fn try_frameless_yield(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        callid: CallSiteId,
        block: &JitBlockInfo,
        iseq: ISeqId,
        // The one argument is expanded at run time
        // ([`yield_expand_eligible`]).
        expand: Option<YieldFill>,
    ) -> Option<CompileResult> {
        let site = self.frameless_site(state, callid, iseq, None);
        if self.frameless_refused(iseq) || self.frameless.failed.contains_key(&site) {
            return None;
        }
        let entry = self.frameless_entry();
        let chain_save = self.frameless_chain_enter(iseq)?;
        if self.frameless_replay(site, entry).is_some() {
            self.frameless.chain_bc = chain_save;
            return None;
        }
        let chain_entered = self.frameless.chain_bc;
        let ir_save = ir.save();
        let state_save = state.clone();
        let depth = self.stack_frame_len();
        let unfrozen_save = (self.unfrozen_slots.clone(), self.instr_unfrozen.clone());
        let spec_len = self.specialized_methods_len();
        // Tried again with cold sides pruned, as `try_frameless_iseq`.
        let mut prune = self.frameless.prune_cold_branches;
        loop {
            let outer_prune = std::mem::replace(&mut self.frameless.prune_cold_branches, prune);
            self.frameless.violation_at = None;
            let res = self.compile_yield_frameless(state, ir, callid, block, iseq, expand);
            self.frameless.prune_cold_branches = outer_prune;
            if let Ok(res) = res {
                return Some(res);
            }
            assert_eq!(
                self.stack_frame_len(),
                depth,
                "a rolled-back frameless yield left frames on the specialization stack"
            );
            ir.restore(ir_save);
            self.specialized_methods_truncate(spec_len);
            *state = state_save.clone();
            (self.unfrozen_slots, self.instr_unfrozen) = unfrozen_save.clone();
            self.discard_cond_results();
            let violation = self.frameless.violation_at.take();
            if !prune && self.pruning_may_help(iseq, violation) {
                prune = true;
                self.frameless.chain_bc = chain_entered;
                continue;
            }
            // A block is not specialized framed to watch its sides.
            self.frameless_reject(site, entry, false);
            self.frameless.chain_bc = chain_save;
            return None;
        }
    }

    ///
    /// The parameters of the block a frameless `yield` at *callid* runs
    /// that are handed over in a pool register: `(register, parameter)`
    /// for each positional that is in one at the yield, as a resident or
    /// as a valid loop pin (most often the loop's counter). The block's
    /// entry binds the parameter to the register as a dirty resident (the
    /// frameless `InitMethod`), and the yield stores nothing in the window
    /// for it (`fill_yield_window`), so `n.times { |i| s += i }` hands `i`
    /// over with no store and no load.
    ///
    /// The registers have to reach the block's entry as they are, through
    /// the flush at the call (which spills and forgets, but does not
    /// write a register), the window's fill, and the entry itself (its
    /// ivar-table check keeps them, `emit_preparation`). So every
    /// positional must be one whose fill makes no call: in its home or in
    /// a register (`S`), or a constant, bound `C` in the block. A Float in
    /// an fpr is boxed by the fill, which calls out.
    ///
    fn yield_entry_regs(
        &self,
        state: &AbstractState,
        callid: CallSiteId,
        callee_fid: FuncId,
    ) -> Vec<(GP, SlotId)> {
        let cs = &self.store[callid];
        let filled = cs.pos_num.min(self.store[callee_fid].req_num());
        let args = cs.args;
        if !(0..filled).all(|i| matches!(state.mode(args + i), LinkMode::S(_) | LinkMode::C(_))) {
            return vec![];
        }
        let mut held = state.peek_gp_residents();
        held.extend(state.peek_valid_pins());
        (0..filled)
            .filter(|i| {
                // Bound `S` in the block (`LinkMode::from_caller_inner`).
                matches!(state.mode(args + *i), LinkMode::S(_)) && cs.lead_at(args + *i).is_none()
            })
            .filter_map(|i| {
                held.iter()
                    .find(|(_, slot)| *slot == args + i)
                    .map(|(reg, _)| (*reg, SlotId(1 + i as u16)))
            })
            .collect()
    }

    ///
    /// The frameless half of `compile_yield_specialized`: compile the block
    /// frameless, then fill its window and run it inline. The block's
    /// specialization frame is pushed one level up from the yielding frame
    /// (`block.add(1)`), exactly as the framed yield pushes it, so the
    /// lexical bookkeeping of the compile is the same; what differs is the
    /// call emitted afterwards.
    ///
    fn compile_yield_frameless(
        &mut self,
        state: &mut AbstractState,
        ir: &mut AsmIr,
        callid: CallSiteId,
        block: &JitBlockInfo,
        iseq: ISeqId,
        expand: Option<YieldFill>,
    ) -> JitResult<CompileResult> {
        let dst = self.store[callid].dst;
        // Where the block's home is: up the control-frame chain from the
        // yielding frame, for `YieldOuterLfp` (`setup_yield_frame` walks
        // the same count: its `outer - 1`, from the `add(1)`'d value) — or,
        // when the yield is a frameless iterator's, in this native frame.
        let home = self.yield_home(block.outer);
        let JitBlockInfo {
            block_fid: callee_fid,
            self_class,
            outer,
        } = block.add(1);
        let args_info = if expand.is_some() {
            // Which parameter gets what is decided at run time: `self`,
            // then a value nothing is known about in every parameter.
            let mut modes = vec![LinkMode::S(Guarded::Class(self_class))];
            modes.resize(
                1 + self.store[callee_fid].req_num(),
                LinkMode::S(Guarded::Value),
            );
            JitArgumentInfo::new(modes, vec![], vec![])
        } else {
            debug_assert!(self.store.is_simple_call(callee_fid, callid));
            let (modes, _, ranges) = LinkMode::from_caller_yield(
                &self.store,
                callee_fid,
                callid,
                state,
                self_class,
                None,
            );
            JitArgumentInfo::new(modes, vec![], ranges)
        };
        // The positionals the block takes in the registers they are in
        // (an expansion decides at run time what goes where).
        let entry_regs = match expand {
            None => self.yield_entry_regs(state, callid, callee_fid),
            Some(_) => vec![],
        };
        self.pending_entry_regs = entry_regs.clone();
        // A frameless callee never asks for a stage-2 splice landing
        // (`specialized_iseq`).
        self.current_frame_mut().landing_sink = false;
        let compiled = self.compile_specialized_func(
            state,
            iseq,
            self_class,
            args_info,
            Some(outer),
            callid,
            false,
            true,
        );
        // The block's frame took them, if the compile got as far as
        // making one.
        self.pending_entry_regs.clear();
        let SpecializedCompileResult {
            entry: _,
            return_state,
            kw_routed: _,
            kw_vetoed: _,
            had_deopt: _,
            generic_yield: _,
            spec_id,
            using_fpr: frozen_using_fpr,
            float_return,
            reads_header,
            reads_outer,
            entry_rdi,
            self_ivar_base: _,
            ret_unfrozen: _,
        } = compiled?;
        // The block's body runs in a window of this frame: reserve it, and
        // find where it is.
        self.note_inline_window(spec_id);
        let delta = self.inline_window_delta();
        // A block that never looks at its home gets none written at the
        // yield (`block_self_free`): a materializing exit writes it, `up`
        // above the yielding frame and so `up + delta` above the block's.
        let lazy_home = match home {
            YieldHome::Window(up)
                if !reads_outer && !entry_rdi && block_self_free(&self.store, iseq) =>
            {
                Some(up + delta)
            }
            _ => None,
        };
        // The loop pins too: a pinned loop's `yield` is one that comes
        // here (`loop_pin_candidate`), and what it hands the block is
        // most often the loop's counter.
        let mut arg_hints = state.peek_gp_residents();
        arg_hints.extend(state.peek_valid_pins());
        // The block was compiled to find these in their registers, and
        // its compile left this frame's register file alone.
        for (reg, param) in &entry_regs {
            let arg = self.store[callid].args + (param.0 as usize - 1);
            assert!(
                arg_hints.contains(&(*reg, arg)),
                "{arg:?} left {reg:?} while the block it is handed to in it was compiled"
            );
        }
        // The save set was frozen when the block's compile began — see the
        // framed yield site and `specialized_compile`.
        let live = state.get_using_fpr(ir);
        let using_fpr = frozen_using_fpr;
        debug_assert!(using_fpr.is_superset_of(&live), "{using_fpr:?} < {live:?}");
        self.record_call_site_fpr_save(spec_id, using_fpr);
        // Where the expansion leaves when the value is not one it binds
        // in line: the interpreter performs the yield, and a site that
        // keeps coming here is stamped and yields to a framed block from
        // its recompile on (`RecompileReason::ImpureHelper`,
        // `compile_yield_specialized`).
        let expand = expand.map(|fill| (fill, self.pure_helper_miss(state, ir)));
        state.yield_frameless(
            ir,
            &self.store,
            callid,
            callee_fid,
            spec_id,
            delta,
            using_fpr,
            &arg_hints,
            home,
            reads_header,
            lazy_home,
            expand,
            &entry_regs,
        );
        let res = state.def_rax2acc_return(ir, dst, return_state, float_return);
        state.capture_guard_after_call(ir, &self.store, dst);
        Ok(res)
    }
}

impl AbstractState {
    ///
    /// Call a frameless specialized callee — the frameless counterpart of
    /// `send_specialized`: fill the callee's window in this frame and run
    /// its body inline (`AsmInst::InlineCall`).
    ///
    /// *delta* is where the window is (`JitContext::inline_window_delta`):
    /// the callee's slot `s` is this frame's pseudo slot `s + delta / 8`,
    /// and the four header words sit just above its slot 0. They are
    /// written with the frame pointer still this frame's, as plain slot
    /// stores; the `InlineCall` then addresses the window, *delta* down,
    /// as the body's frame.
    ///
    pub(super) fn send_frameless(
        &mut self,
        ir: &mut AsmIr,
        store: &Store,
        callid: CallSiteId,
        callee_fid: FuncId,
        spec_id: context::SpecializedId,
        delta: i32,
        using_fpr: UsingFpr,
        arg_hints: &[(GP, SlotId)],
        float_args: &[(SlotId, FPReg)],
        redo: Option<AsmDeopt>,
        reads_header: bool,
        // `SpecializedCompileResult::entry_rdi`.
        entry_rdi: bool,
        // `SpecializedCompileResult::self_ivar_base`.
        self_ivar_base: Option<(bool, bool)>,
    ) {
        // Taken when the callee hands the call back: deopt to this very
        // call instruction, with this frame as it stands before the call.
        // Made after `get_using_fpr`'s flush, so it reads nothing the body
        // clobbers but the fprs the `InlineCall` brings back first. A
        // caller that already changed this frame on the way to the call
        // (`inline_class_new`) supplies one taken before it did.
        let redo = redo.unwrap_or_else(|| ir.new_deopt(self));
        ir.fpr_save(using_fpr);
        self.fill_window(
            store,
            ir,
            callid,
            callee_fid,
            delta,
            arg_hints,
            float_args,
            reads_header,
            entry_rdi,
        );
        let dst = store[callid].dst;
        self.discard(dst);
        self.clear_above_next_sp();
        // What a materializing exit of the callee writes back into this
        // frame: its state at the call, `dst` untouched, the same snapshot
        // a framed call registers for the chain walk (`ChainExitSpec::new`).
        // The fprs it reads are the ones the exit restores from the save
        // above before using it. Unlike the redo, it describes the frame
        // *after* everything the site did on the way in (`inline_class_new`
        // allocates the receiver before the body runs; the interpreter
        // resumes after the call, with the object in its slot).
        let spec = ChainExitSpec::new_with(ir, ir.exit_write_back(self), using_fpr, dst, self.pc());
        // A callee on this frame's `self` starts with its ivar buffer in
        // the base register (`JitContext::traceir_to_asmir_inner`) ...
        if let Some((true, _)) = self_ivar_base {
            ir.self_ivar_base();
        }
        ir.push(AsmInst::InlineCall {
            spec_id,
            delta,
            redo,
            using_fpr,
            spec: Box::new(spec),
            block_handler: block_handler(store, callid),
            lazy_home: None,
        });
        // ... and gives it back when every return keeps it.
        if let Some((_, true)) = self_ivar_base {
            ir.assume_self_ivar_base();
        }
        // `side_effect_guard` is left alone: the callee's return state
        // carries its own, which the result store joins in. A callee that
        // did nothing observable leaves this frame's guard standing — and
        // a frameless caller free to make another frameless call after it.
    }

    ///
    /// The window counterpart of `set_arguments` for the one call shape a
    /// frameless callee accepts (`eligible`): `self`, the positionals
    /// given and a `None` for each optional one left out, the keywords,
    /// plus the header when the compiled body reads it
    /// (*reads_header*, `AsmIr::reads_frame_header`; a materializing exit
    /// writes the header itself, so nothing else needs it). Same order as
    /// `set_arguments`: the GP-pool residents go straight to their slots
    /// first, before a boxing call can take the pool with them, and the
    /// register-passed floats move last.
    ///
    fn fill_window(
        &mut self,
        store: &Store,
        ir: &mut AsmIr,
        callid: CallSiteId,
        callee_fid: FuncId,
        delta: i32,
        arg_hints: &[(GP, SlotId)],
        float_args: &[(SlotId, FPReg)],
        reads_header: bool,
        entry_rdi: bool,
    ) {
        let callee = &store[callee_fid];
        let callsite = &store[callid];
        let args = callsite.args;
        // The positionals given: every required one and a prefix of the
        // optional ones (`eligible`).
        let req = callsite.pos_num;
        debug_assert_eq!(delta % 8, 0);
        debug_assert!((callee.req_num()..=callee.reqopt_num()).contains(&req));
        // The callee's slot `s` as this frame's pseudo slot; the header
        // words are the (negative) slots above `self`.
        let window = |s: i32| SlotId((s + delta / 8) as u16);

        if reads_header {
            ir.push(AsmInst::U64ToStack(0, window(-(LFP_SELF - LFP_OUTER) / 8)));
            ir.push(AsmInst::U64ToStack(
                callee.meta().get(),
                window(-(LFP_SELF - LFP_META) / 8),
            ));
            ir.push(AsmInst::U64ToStack(0, window(-(LFP_SELF - LFP_SVAR) / 8)));
            ir.push(AsmInst::U64ToStack(
                block_handler(store, callid),
                window(-(LFP_SELF - LFP_BLOCK) / 8),
            ));
        }

        let hinted = |slot: SlotId| {
            arg_hints
                .iter()
                .find(|(reg, s)| *s == slot && *reg != GP::R11)
                .map(|(reg, _)| *reg)
        };
        let mut direct_filled = vec![];
        for i in 0..req {
            if callsite.lead_at(args + i).is_none()
                && let Some(reg) = hinted(args + i)
            {
                ir.push(AsmInst::RegToStack(reg, window(1 + i as i32)));
                direct_filled.push(i);
            }
        }
        for i in 0..req {
            // A parameter handed over in a register leaves its slot
            // unwritten: the body binds it `F` and reads the register,
            // and no safepoint or write-back ever looks at the slot
            // (see the `Init` lowering for the same argument about the
            // locals). Boxing it here would be the one allocation of the
            // call.
            let in_register = float_args.iter().any(|(param, _)| param.0 as usize == 1 + i);
            // A constant is bound `C` in the callee too
            // (`LinkMode::from_caller`, `SlotState::new_method`), and a
            // frameless body reads nothing from the slot of a `C` local:
            // its calls write their arguments from the state, and its
            // side exits hand the whole call back to this frame, whose
            // own state has the constant. Nothing is stored.
            let constant = matches!(self.arg_mode(callsite, args + i), LinkMode::C(_));
            // An elided object (`doc/escape_analysis.md`) is the same: the
            // callee's entry state holds it over this frame's slots, and
            // its window slot is never read (the collector does not see
            // the window either).
            let elided = self.virtual_at(args + i).is_some();
            if !direct_filled.contains(&i) && !in_register && !constant && !elided {
                self.fetch_to_slot(ir, args + i, window(1 + i as i32));
            }
        }
        // The elided arguments are the callee's now (see `set_arguments`).
        for slot in args..args + req {
            if let Some(src) = self.take_virtual(slot) {
                self.discard_dead_elements(src, slot);
            }
        }
        // An optional positional the call site leaves out gets the `None`
        // (0) its default prologue tests for, as a missing keyword does
        // below: bound `None` in the callee's entry too, so the prologue
        // is static, but a materializing exit before the default is
        // assigned must find the frame the interpreter would have built.
        for i in req..callee.reqopt_num() {
            ir.push(AsmInst::U64ToStack(0, window(1 + i as i32)));
        }
        // The `&block` parameter's slot, which a prologue clears to say
        // "not assigned": nothing assigns it in a frameless body
        // (`block_param_assigned`), and a materializing exit must find
        // the frame the interpreter would have built.
        if let Some(slot) = callee
            .is_iseq()
            .and_then(|iseq| store[iseq].block_param_slot())
        {
            ir.push(AsmInst::U64ToStack(0, window(slot.0 as i32)));
        }
        // The keyword parameters, from the call site's literal keywords
        // (`set_arguments`'s keyword fill). A constant is not stored, as
        // for a positional above; a keyword the call site does not give
        // gets the `None` (0) its default prologue tests for — bound
        // `None` in the callee's entry too, so the prologue is static,
        // but a materializing exit before the default is assigned must
        // find the frame the interpreter would have built.
        let kw_args = callsite.kw_args();
        let kw_reg = callee.kw_reg_pos();
        for (i, name) in callee.kw_names().iter().enumerate() {
            let dst = window((kw_reg + i).0 as i32);
            match kw_args.get(name) {
                Some(p) => {
                    let src = callsite.kw_pos + *p;
                    if !matches!(self.mode(src), LinkMode::C(_)) {
                        self.fetch_to_slot(ir, src, dst);
                    }
                }
                None => ir.push(AsmInst::U64ToStack(0, dst)),
            }
        }
        // Last: a boxing above can call out, and a call takes the whole
        // pool with it.
        for (param, dst) in float_args {
            let i = param.0 as usize - 1;
            let src = match self.mode(args + i) {
                LinkMode::F(x) | LinkMode::Sf(x, _) => x,
                mode => unreachable!("float-passed argument is not fpr-resident: {mode:?}"),
            };
            self.use_as_float_at(args + i);
            ir.float_arg_move(src, *dst);
        }
        // `self`, through rdi and after everything that could call out:
        // the body enters with rdi still holding it (nothing between here
        // and its first instruction touches rdi — the fpr saves use other
        // registers), and its entry notes that
        // (`note_rdi_holds` in the frameless `InitMethod`), so the first
        // use of `self` reads no slot.
        // Every frameless call of this frame uses the same window, and
        // nothing between two of them on `self` has to have written its
        // `self` slot (`AsmIr::window_self_live`): `self` is then already
        // there, and rdi is loaded only for a body that counts on it.
        let on_self = callsite.recv.is_self();
        if !(on_self && ir.window_self_live()) {
            self.load(ir, callsite.recv, GP::Rdi);
            ir.push(AsmInst::RegToStack(GP::Rdi, window(0)));
        } else if entry_rdi {
            self.load(ir, callsite.recv, GP::Rdi);
        }
        ir.note_window_self(on_self);
    }

    ///
    /// Run a frameless block — the yield counterpart of
    /// [`Self::send_frameless`]: fill the block's window in this frame and
    /// run its body inline (`AsmInst::InlineCall`).
    ///
    pub(super) fn yield_frameless(
        &mut self,
        ir: &mut AsmIr,
        store: &Store,
        callid: CallSiteId,
        callee_fid: FuncId,
        spec_id: context::SpecializedId,
        delta: i32,
        using_fpr: UsingFpr,
        arg_hints: &[(GP, SlotId)],
        home: YieldHome,
        reads_header: bool,
        // `JitContext::compile_yield_frameless`'s decision: the home is
        // left out of the window, this many bytes above it.
        lazy_home: Option<i32>,
        // The one argument is expanded at run time
        // (`yield_expand_eligible`): how, and the exit for a value that
        // is not bound in line.
        expand: Option<(YieldFill, AsmDeopt)>,
        // The parameters the block takes in a register
        // (`JitContext::yield_entry_regs`).
        entry_regs: &[(GP, SlotId)],
    ) {
        // The redo: deopt to this very `yield`, with this frame as it
        // stands before it. Made after `get_using_fpr`'s flush, as in
        // `send_frameless`.
        let redo = ir.new_deopt(self);
        // Ahead of the save: the expansion saves the FP pool itself
        // around the one call it may make, so its exit leaves with the
        // registers and the stack pointer as the state has them.
        if let Some((fill, deopt)) = expand {
            let args = store[callid].args;
            debug_assert_eq!(delta % 8, 0);
            // First: boxing a float calls out. The operand of a splat is
            // an Array, or an exit.
            if fill.lone_lead() {
                self.load(ir, args, GP::Rsi);
            }
            self.load(ir, args + fill.lead(), GP::Rdi);
            ir.push(AsmInst::YieldExpandWindow {
                dst: SlotId((1 + delta / 8) as u16),
                len: store[callee_fid].req_num(),
                fill,
                using_fpr,
                deopt,
            });
        }
        ir.fpr_save(using_fpr);
        self.fill_yield_window(
            store,
            ir,
            callid,
            callee_fid,
            delta,
            arg_hints,
            home,
            reads_header,
            lazy_home.is_some(),
            expand.map(|(fill, _)| fill),
            entry_regs,
        );
        let dst = store[callid].dst;
        self.discard(dst);
        self.clear_above_next_sp();
        // What a materializing exit of the block writes back into this
        // frame (`send_frameless`).
        let spec = ChainExitSpec::new_with(ir, ir.exit_write_back(self), using_fpr, dst, self.pc());
        ir.push(AsmInst::InlineCall {
            spec_id,
            delta,
            redo,
            using_fpr,
            spec: Box::new(spec),
            block_handler: 0,
            lazy_home,
        });
    }

    ///
    /// The window counterpart of `set_arguments` for a `yield`
    /// (`yield_eligible`): the positionals the block has parameters for —
    /// the rest are dropped, and a parameter the yield does not supply is
    /// bound `C(nil)` in the block (`LinkMode::from_caller_inner`), which
    /// a frameless body never reads from its slot — then the header, and
    /// last the block's home: its LFP as the `LFP_OUTER` word and its
    /// `self` as slot 0, both from `YieldOuterLfp`.
    ///
    /// A yield whose last argument is expanded at run time
    /// (`yield_expand_eligible`) has filled the parameters before this
    /// (*expanded*), but for the arguments ahead of a splat.
    ///
    /// Nothing here may write a pool register or call out when
    /// *entry_regs* is not empty: those registers are read by the block.
    ///
    fn fill_yield_window(
        &mut self,
        store: &Store,
        ir: &mut AsmIr,
        callid: CallSiteId,
        callee_fid: FuncId,
        delta: i32,
        arg_hints: &[(GP, SlotId)],
        home: YieldHome,
        reads_header: bool,
        lazy_home: bool,
        // What `AsmInst::YieldExpandWindow` has filled already.
        expanded: Option<YieldFill>,
        entry_regs: &[(GP, SlotId)],
    ) {
        let callee = &store[callee_fid];
        let callsite = &store[callid];
        let args = callsite.args;
        let given = match expanded {
            None => callsite.pos_num,
            Some(fill) if fill.lone_lead() => 0,
            Some(fill) => fill.lead(),
        };
        let filled = given.min(callee.req_num());
        debug_assert_eq!(delta % 8, 0);
        let window = |s: i32| SlotId((s + delta / 8) as u16);

        // Every register of the snapshot, r11 included: nothing between
        // the snapshot and these stores writes one (a framed call has
        // used r11 by now, `ContFramePc`'s scratch).
        let hinted = |slot: SlotId| {
            arg_hints
                .iter()
                .find(|(_, s)| *s == slot)
                .map(|(reg, _)| *reg)
        };
        let mut direct_filled = vec![];
        for i in 0..filled {
            // (The expansion has had the registers since the snapshot.)
            if expanded.is_none()
                && let Some(reg) = hinted(args + i)
            {
                // A parameter the block takes in the register is not
                // stored: the block's entry binds it there, and writes
                // the slot itself if it ever has to.
                let param = SlotId(1 + i as u16);
                match entry_regs.iter().find(|(_, p)| *p == param) {
                    Some((entry, _)) => debug_assert_eq!(*entry, reg),
                    None => ir.push(AsmInst::RegToStack(reg, window(1 + i as i32))),
                }
                direct_filled.push(i);
            }
        }
        for i in 0..filled {
            // A constant is bound `C` in the block too; nothing is stored
            // (see `fill_window`) — but to a block whose parameters are
            // expanded, which knows nothing about them. An elided argument never reaches a yield
            // (`from_caller_yield` hands none over).
            let constant = expanded.is_none() && matches!(self.mode(args + i), LinkMode::C(_));
            debug_assert!(self.virtual_at(args + i).is_none());
            if !direct_filled.contains(&i) && !constant {
                self.fetch_to_slot(ir, args + i, window(1 + i as i32));
            }
        }
        if reads_header {
            ir.push(AsmInst::U64ToStack(
                callee.meta().get(),
                window(-(LFP_SELF - LFP_META) / 8),
            ));
            ir.push(AsmInst::U64ToStack(0, window(-(LFP_SELF - LFP_SVAR) / 8)));
            ir.push(AsmInst::U64ToStack(0, window(-(LFP_SELF - LFP_BLOCK) / 8)));
        }
        // The home's LFP, unless the body never looks at it (*lazy_home*,
        // `block_self_free`): a materializing exit of the block keeps it
        // as the frame's outer (`InlineCtx::block`), or writes it there
        // itself (`InlineCtx::lazy_home`). `self` through rdi and last, as
        // `fill_window` does: the body enters with rdi still holding it
        // (`note_rdi_holds` in the frameless `InitMethod`).
        if !lazy_home {
            ir.push(match home {
                YieldHome::Cfp(outer) => AsmInst::YieldOuterLfp { outer },
                YieldHome::Window(up) => AsmInst::YieldWindowLfp { up },
            });
            ir.push(AsmInst::RegToStack(
                GP::Rax,
                window(-(LFP_SELF - LFP_OUTER) / 8),
            ));
            ir.push(AsmInst::RegToStack(GP::Rdi, window(0)));
        }
        // The block's `self` (`AsmIr::window_self_at`).
        ir.note_window_self(false);
    }

    /// `[dst] <- slot`, through rax; *dst* is a pseudo slot of this frame
    /// that no state tracks, so this bypasses `reg2stack`.
    fn fetch_to_slot(&mut self, ir: &mut AsmIr, slot: SlotId, dst: SlotId) {
        self.load(ir, slot, GP::Rax);
        ir.push(AsmInst::RegToStack(GP::Rax, dst));
    }
}
