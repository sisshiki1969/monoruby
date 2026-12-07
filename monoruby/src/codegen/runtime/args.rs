use super::*;

///
/// Set positional arguments (req, opt, rest) and keyword arguments (kw, kw_rest) to the callee frame.
///
/// This function solves the match of arguments-parameters dynamically.
///
pub(crate) fn set_frame_arguments(
    vm: &mut Executor,
    globals: &mut Globals,
    callee_lfp: Lfp,
    caller_lfp: Lfp,
    callid: CallSiteId,
) -> Result<()> {
    let callee_fid = callee_lfp.func_id();
    // Lazy `(...)` trampoline entry: a flat call site into a lazy
    // forwarding trampoline (`Store::lazy_forwarding_rest`) skips
    // materializing the rest Array — the callee's rest slot receives a
    // Fixnum(callid) marker instead, resolved at its forwarding call by
    // reading this frame's argument slots directly (they stay live and
    // GC-rooted here for the whole call). The `**kwrest` gets nil, the
    // same value the eager path stores for a keyword-less call site.
    if let Some(rest_slot) = globals.store.lazy_forwarding_rest(callee_fid) {
        let cs = &globals[callid];
        // Literal keywords (`Foo.new(a: 1)`) defer too: the `**kwrest`
        // slot then holds the same marker, and the forwarding consume
        // binds the keywords straight from this frame's keyword window
        // (`lazy_kw_pending`). A `**hash` splat still materializes.
        let kwr = globals[callee_fid].kw_rest();
        if cs.splat_pos().is_empty()
            && cs.hash_splat_pos().is_empty()
            && (cs.kw_args().is_empty() || kwr.is_some())
        {
            let marker = Value::integer(callid.get() as i64);
            let kw_marker = if cs.kw_args().is_empty() {
                Value::nil()
            } else {
                marker
            };
            unsafe {
                *callee_lfp.register_ptr(rest_slot) = Some(marker);
                if let Some(kwr) = kwr {
                    *callee_lfp.register_ptr(kwr) = Some(kw_marker);
                }
            }
            return Ok(());
        }
    }
    // Forwarding callsites (`g(x.., ...)` — most importantly the
    // `o.initialize(...)` in a Ruby-level `Class#new`) have a statically
    // known shape; route them through the same direct positional build
    // the JIT uses instead of the generic CallSiteInfo re-interpretation
    // (splat-position scan + excessive-keyword machinery). Same gate as
    // the JIT dispatch in jitgen/compile/method_call.rs; applies to iseq
    // and native callees alike (identical callee-frame protocol, same
    // `fill_positional_args` terminal). Lazy-forwarding markers are
    // handled inside `forwarded_set_arguments_core`.
    {
        let cs = &globals[callid];
        if cs.forwarding {
            if cs.splat_pos().len() == 1
                && cs.splat_pos()[0] < cs.pos_num
                && forwarded_fast_path_ok(&globals.store[callee_fid], cs)
            {
                return forwarded_set_arguments_core(
                    vm, globals, callid, callee_lfp, callee_fid, caller_lfp,
                );
            }
            // Shapes outside the direct gate (callee with *named*
            // keyword parameters, extra user splats as in `g(*a, ...)`):
            // a pending lazy marker is either bound directly (deferred
            // literal keywords into a keyword-taking callee) or
            // materialized before the generic machinery interprets the
            // splat slots.
            if resolve_lazy_forwarding(
                vm, globals, callid, callee_lfp, callee_fid, caller_lfp, true,
            )? {
                return Ok(());
            }
        }
    }
    set_callee_frame_arguments(vm, globals, callid, callee_fid, callee_lfp, caller_lfp)
}

pub(crate) fn set_frame_arguments_simple(
    vm: &mut Executor,
    globals: &mut Globals,
    callee_lfp: Lfp,
    caller_lfp: Lfp,
    callid: CallSiteId,
    src: *const Value,
    pos_num: usize,
) -> Result<()> {
    let callee_fid = callee_lfp.func_id();
    set_frame_block_for_arity(globals, callid, callee_fid, callee_lfp, caller_lfp);

    positional_simple(vm, globals, callee_fid, src, pos_num, callee_lfp)?;
    let callee = &globals.store[callee_fid];
    if !callee.no_keyword() {
        if !globals[callid].kw_may_exists() {
            // The call site writes no keyword and no `**hash`, so there
            // is nothing to bind: the keyword parameters stay unbound
            // and `**kwrest` nil, which is what `bind_keywords` leaves
            // for such a site after building and dropping an empty map.
            return handle_keyword_simple(callee, callee_lfp);
        }
        coerce_hash_splat_args(vm, globals, callid, caller_lfp)?;
        handle_keyword(vm, globals, callee_fid, callid, callee_lfp, caller_lfp, None)?;
    }

    Ok(())
}

pub(crate) fn set_frame_arguments_send_splat(
    globals: &mut Globals,
    callee_lfp: Lfp,
    src: *const Value,
) -> Result<()> {
    let callee_fid = callee_lfp.func_id();
    let callee = &globals.store[callee_fid];

    positional_send_splat(callee, src, callee_lfp)?;
    if !callee.no_keyword() {
        handle_keyword_simple(callee, callee_lfp)?;
    }
    Ok(())
}

///
/// Set block argument to the callee frame.
///
pub(crate) fn set_frame_block(caller: &CallSiteInfo, callee_lfp: Lfp, caller_lfp: Lfp) {
    let CallSiteInfo {
        block_fid,
        block_arg,
        ..
    } = *caller;

    let bh = if let Some(block_fid) = block_fid {
        let bh = BlockHandler::from_caller(block_fid);
        Some(bh)
    } else if let Some(block_arg) = block_arg {
        match caller_lfp.register(block_arg) {
            Some(v) => Some(BlockHandler::new(v)),
            None => None,
        }
    } else {
        None
    };
    callee_lfp.set_block(bh);
}

///
/// Store the call's block in the callee frame ahead of the arguments
/// when *callee_fid*'s accepted count depends on it (`BlockArity`).
///
/// The binder reads the frame's block slot to report such a method's
/// arity error (`fill_positional_args`). The interpreter stores the block
/// before binding (`vm_handle_arguments`), but JIT code writes it with
/// the rest of the frame only after the arguments are bound
/// (`SetupMethodFrame` follows `SetArguments`), so the slot would still
/// hold whatever the last call left there; the JIT's binding entries
/// call this first. Any other callee costs the one flag test.
///
pub(crate) fn set_frame_block_for_arity(
    globals: &Globals,
    callid: CallSiteId,
    callee_fid: FuncId,
    callee_lfp: Lfp,
    caller_lfp: Lfp,
) {
    if globals.store[callee_fid].block_arity().is_some() {
        set_frame_block(&globals.store[callid], callee_lfp, caller_lfp);
    }
}

///
/// Set self and positional arguments for the callee frame.
///
pub(crate) extern "C" fn jit_generic_set_arguments(
    vm: &mut Executor,
    globals: &mut Globals,
    callid: CallSiteId,
    callee_lfp: Lfp,
    callee_fid: FuncId,
) -> Option<Value> {
    let caller_lfp = vm.cfp().lfp();
    let src = caller_lfp.register_ptr(globals[callid].recv);
    let dst = callee_lfp.register_ptr(SlotId::self_());
    unsafe { *dst = *src };
    set_frame_block_for_arity(globals, callid, callee_fid, callee_lfp, caller_lfp);
    let res = resolve_lazy_forwarding(vm, globals, callid, callee_lfp, callee_fid, caller_lfp, true)
        .and_then(|done| {
            if done {
                Ok(())
            } else {
                set_callee_frame_arguments(vm, globals, callid, callee_fid, callee_lfp, caller_lfp)
            }
        });
    match res {
        Ok(_) => {}
        Err(mut err) => {
            err.push_callee_trace(&globals.store, callee_fid);
            vm.set_error(err);
            return None;
        }
    }

    Some(Value::nil())
}

///
/// Specialized self+argument setup for a forwarding call `g(x.., ...)`
/// whose callee `g` is a `no_keyword` iseq (with opt/post/rest, i.e.
/// the cases the zero-alloc inline path does not cover).
///
/// The callsite shape is statically known (single trailing splat = the
/// `...` rest Array, `lead = pos_num-1` ordinary leading args), so the
/// common no-forwarded-keyword case skips the generic
/// `set_callee_frame_arguments` CallSiteInfo re-interpretation
/// (`splat_pos` scan + excessive-keyword `ex` machinery) and builds the
/// positional buffer directly. The uncommon case where keywords are
/// actually forwarded delegates to the proven generic path so subtle
/// kw-to-rest semantics stay byte-identical.
///
pub(crate) extern "C" fn jit_forwarded_set_arguments(
    vm: &mut Executor,
    globals: &mut Globals,
    callid: CallSiteId,
    callee_lfp: Lfp,
    callee_fid: FuncId,
) -> Option<Value> {
    let caller_lfp = vm.cfp().lfp();
    // self
    let src0 = caller_lfp.register_ptr(globals[callid].recv);
    let dst0 = callee_lfp.register_ptr(SlotId::self_());
    unsafe { *dst0 = *src0 };
    set_frame_block_for_arity(globals, callid, callee_fid, callee_lfp, caller_lfp);

    match forwarded_set_arguments_core(vm, globals, callid, callee_lfp, callee_fid, caller_lfp) {
        Ok(_) => Some(Value::nil()),
        Err(mut err) => {
            err.push_callee_trace(&globals.store, callee_fid);
            vm.set_error(err);
            None
        }
    }
}

///
/// Resolve a lazy `(...)`-forwarding marker at a forwarding call site.
///
/// A lazy trampoline's rest slot holds `Fixnum(orig_callid)` instead of
/// a materialized Array (see the entry store in `set_frame_arguments`).
/// Its forwarding call `Mov`s that marker into the splat argument slot,
/// so every runtime path that interprets a forwarding call site's
/// arguments must call this first.
///
/// Returns `Ok(true)` when the callee frame's positional (and, trivially,
/// keyword — the gate requires a keyword-less callee) slots were fully
/// set by routing the original caller's argument slots straight into the
/// callee frame. Returns `Ok(false)` when there was no marker — or when
/// the shape needs the generic machinery, in which case the rest Array
/// has been materialized *in place* (both the trampoline's rest slot and
/// the splat argument slot) so downstream code sees an ordinary forward.
///
/// A `Fixnum` in the splat slot is a marker i.f.f. the calling frame is
/// itself lazy-qualified: in such a frame the (unnamed) rest slot is
/// only ever written by frame entry (marker or Array). A zsuper of a
/// reassigned named rest (`def m(*r); r = 7; super; end`) also puts a
/// Fixnum in a splat slot, but its frame never lazy-qualifies, so it
/// falls through to the generic scalar-wrapping path unchanged.
///
pub(crate) fn resolve_lazy_forwarding(
    vm: &mut Executor,
    globals: &mut Globals,
    callid: CallSiteId,
    callee_lfp: Lfp,
    callee_fid: FuncId,
    caller_lfp: Lfp,
    allow_direct: bool,
) -> Result<bool> {
    let cs = &globals[callid];
    if !cs.forwarding {
        return Ok(false);
    }
    if cs.splat_pos().len() != 1 || cs.splat_pos()[0] >= cs.pos_num {
        // Odd forwarding shape (e.g. extra user splats, `g(*a, ...)`):
        // materialize any pending marker and let the generic machinery
        // interpret the call site.
        materialize_lazy_at_callsite(vm, globals, callid, caller_lfp);
        return Ok(false);
    }
    let sp = cs.splat_pos()[0];
    let args_ptr = caller_lfp.register_ptr(cs.args) as *const Value;
    let splat_v = unsafe { *args_ptr.sub(sp) };
    let Some(LazySource {
        ptr: orig_ptr,
        len: orig_num,
        callid: orig_cid,
        lfp: orig_lfp,
    }) = lazy_marker_source(vm, globals, splat_v, caller_lfp, sp + 1 == cs.pos_num)
    else {
        return Ok(false);
    };

    if lazy_kw_pending(globals, orig_cid) {
        // Deferred literal keywords. The forwarding site may add nothing
        // of its own (its only keyword source is the `**kwrest` slot that
        // holds the marker), and the callee must take keywords: one that
        // takes none would receive them as a trailing positional Hash,
        // which the generic machinery builds.
        let callee = &globals.store[callee_fid];
        if allow_direct
            && cs.kw_args().is_empty()
            && cs.hash_splat_pos().len() == 1
            && !callee.no_keyword()
            && !callee.forbid_keyword()
            && !callee.single_arg_expand()
        {
            lazy_forward_fill(
                globals, callid, callee_lfp, callee_fid, caller_lfp, sp, orig_ptr, orig_num,
            )?;
            // Exactly what a direct `g(a: 1)` from the original caller
            // binds: the same keyword window, read in the same frame.
            handle_keyword(vm, globals, callee_fid, orig_cid, callee_lfp, orig_lfp, None)?;
            return Ok(true);
        }
        materialize_lazy_at_callsite(vm, globals, callid, caller_lfp);
        return Ok(false);
    }

    let kw_empty = cs.kw_args().is_empty()
        && cs.hash_splat_pos().iter().all(|p| {
            caller_lfp.register(*p).map_or(true, |v| {
                v.is_nil() || v.try_hash_ty().is_some_and(|h| h.len() == 0)
            })
        });
    if allow_direct
        && kw_empty
        && forwarded_fast_path_ok(&globals.store[callee_fid], &globals[callid])
        && !globals[callee_fid].single_arg_expand()
    {
        lazy_forward_fill(
            globals, callid, callee_lfp, callee_fid, caller_lfp, sp, orig_ptr, orig_num,
        )?;
        return Ok(true);
    }
    // Shape outside the fast gate (keyword-taking or block-style callee,
    // send-splat specialization, …): materialize the Array in place and
    // let the proven generic machinery run on it.
    materialize_lazy_at_callsite(vm, globals, callid, caller_lfp);
    Ok(false)
}

///
/// Fill the callee's positional slots for a lazy-forwarded call: the
/// buffer order matches the materialized forward exactly —
/// lead `[0..sp]` ++ original flat args ++ post `[sp+1..pos_num]`
/// (post is empty for a `...` forward, which must be trailing; kept
/// generic for symmetry with the materialized branch).
///
/// `#[inline(never)]`: this is the hot resolve in the *interpreter*
/// tier, but must not bloat `forwarded_set_arguments_core`'s
/// materialized-Array path, which is the JIT tier's per-call helper.
///
#[inline(never)]
#[allow(clippy::too_many_arguments)]
fn lazy_forward_fill(
    globals: &Globals,
    callid: CallSiteId,
    callee_lfp: Lfp,
    callee_fid: FuncId,
    caller_lfp: Lfp,
    sp: usize,
    orig_ptr: *const Value,
    orig_num: usize,
) -> Result<()> {
    let cs = &globals[callid];
    let pos_args = cs.pos_num;
    let args_ptr = caller_lfp.register_ptr(cs.args) as *const Value;
    let mut buf: smallvec::SmallVec<[Value; 8]> =
        smallvec::SmallVec::with_capacity(pos_args - 1 + orig_num);
    for i in 0..sp {
        buf.push(unsafe { *args_ptr.sub(i) });
    }
    for i in 0..orig_num {
        buf.push(unsafe { *orig_ptr.sub(i) });
    }
    for i in (sp + 1)..pos_args {
        buf.push(unsafe { *args_ptr.sub(i) });
    }
    fill_positional_args1(callee_lfp, &globals.store[callee_fid], &buf)?;
    store_empty_kw_rest(globals, callee_lfp, callee_fid);
    Ok(())
}

///
/// Whether a forwarding call site may take the direct positional build
/// instead of the generic `set_callee_frame_arguments` re-parse.
///
/// A keyword-less callee always may. A callee whose only keyword surface
/// is a bare `**kwrest` may too — `store_empty_kw_rest` initializes that
/// slot — but only when the call site itself carries keyword syntax.
/// That last condition is what preserves ruby2_keywords: promotion of a
/// flagged trailing Hash into the callee's keywords is gated on the call
/// site passing no keywords of its own (`r2k_promote`), and the direct
/// build does not implement it. In practice the shapes this excludes are
/// `ruby2_keywords def m(*args); super; end` and delegating blocks,
/// while the `...` forward — which always carries the `**kwrest`
/// hash-splat — stays on the fast path.
///
/// Mirrors the JIT-side gate in `jitgen/compile/method_call.rs`.
///
#[inline]
fn forwarded_fast_path_ok(callee: &FuncInfo, cs: &CallSiteInfo) -> bool {
    callee.no_keyword() || (callee.kw_names().is_empty() && cs.kw_may_exists())
}

///
/// Initialize the callee's `**kwrest` slot for a forwarded call that
/// carries no keywords.
///
/// The positional fast paths above write only positional slots, so a
/// callee that declares a bare `**kwrest` (no named keywords — the gate
/// rejects those) would otherwise be left with an uninitialized slot.
/// `nil` is what the generic path's `handle_keyword_simple` stores for a
/// keyword-less call, and it means "no keyword arguments" everywhere
/// downstream: an iseq callee's prologue turns it into `{}` via
/// `CheckKwRest`, and natives that declare a kwrest already have to
/// tolerate it (e.g. `Struct#initialize` filters its kwrest argument on
/// `try_hash_ty()` + non-empty, treating `nil` and `{}` alike).
///
#[inline]
fn store_empty_kw_rest(globals: &Globals, callee_lfp: Lfp, callee_fid: FuncId) {
    if let Some(rest) = globals[callee_fid].kw_rest() {
        unsafe { *callee_lfp.register_ptr(rest) = Some(Value::nil()) };
    }
}

///
/// If `splat_v` (the value found in a forwarding call site's splat slot)
/// is a lazy-forwarding marker of the `caller_lfp` frame, return the
/// original caller's argument window `(ptr, len)` — `ptr` is the first
/// argument slot, arguments live at descending addresses (`ptr.sub(i)`).
///
/// The original caller is the frame that pushed the trampoline: the one
/// directly below it on the control-frame chain. Its argument slots stay
/// live (and GC-scanned) for the whole duration of the trampoline call.
///
/// Returns `None` when `splat_v` is not a marker:
///
/// - not a Fixnum;
/// - a genuine user Fixnum from a zsuper of a reassigned named rest
///   (`def m(*r); r = 7; super; end`) — that frame never lazy-qualifies;
/// - a genuine user Fixnum in a *lazy* frame (`g(*7, ...)`): in a lazy
///   frame the marker only ever sits in the **trailing** splat (`...`
///   must be the last positional), so `trailing` (computed by the caller
///   as `sp + 1 == pos_num`) must hold.
///
/// The original call site behind a lazy-forwarding marker.
struct LazySource {
    /// The first positional argument slot (arguments descend from it).
    ptr: *const Value,
    /// The number of positional arguments.
    len: usize,
    callid: CallSiteId,
    /// The original caller's frame, which holds the keyword window too.
    lfp: Lfp,
}

#[inline]
fn lazy_marker_source(
    vm: &Executor,
    globals: &Globals,
    splat_v: Value,
    caller_lfp: Lfp,
    trailing: bool,
) -> Option<LazySource> {
    if !trailing {
        return None;
    }
    let orig_cid = splat_v.try_fixnum()?;
    globals.store.lazy_forwarding_rest(caller_lfp.func_id())?;
    let mut cfp = vm.cfp();
    while cfp.lfp() != caller_lfp {
        cfp = cfp
            .prev()
            .expect("lazy forwarding: trampoline frame not on cfp chain");
    }
    let orig_lfp = cfp
        .prev()
        .expect("lazy forwarding: original caller frame missing")
        .lfp();
    let callid = CallSiteId(orig_cid as u32);
    let orig_cs = &globals[callid];
    Some(LazySource {
        ptr: orig_lfp.register_ptr(orig_cs.args) as *const Value,
        len: orig_cs.pos_num,
        callid,
        lfp: orig_lfp,
    })
}

///
/// Whether the original call site behind a lazy marker passed literal
/// keywords, which the trampoline's `**kwrest` slot then defers as the
/// same marker (see the entry store in `set_frame_arguments`).
///
#[inline]
fn lazy_kw_pending(globals: &Globals, orig_cid: CallSiteId) -> bool {
    !globals[orig_cid].kw_args().is_empty()
}

///
/// The `**kwrest` Hash a deferred keyword call would have built at frame
/// entry: the original site's literal pairs in source order, an
/// overwritten pair dropped (`kw_overwritten_literal`).
///
fn lazy_kw_hash(globals: &Globals, orig_cid: CallSiteId, orig_lfp: Lfp) -> Value {
    let cs = &globals[orig_cid];
    let mut h = RubyMap::default();
    for i in 0..cs.kw_len() {
        if let KwElem::Kw(name) = cs.kw_order()[i]
            && !cs.kw_overwritten_literal(i)
        {
            h.insert_sym(RubySymbol::new(name), orig_lfp.register(cs.kw_pos + i).unwrap());
        }
    }
    Value::hash(h)
}

///
/// Materialize the pending lazy-forwarding marker (if any) behind the
/// forwarding call site `callid`: build the real rest Array from the
/// original caller's argument slots and write it into both the
/// trampoline's rest slot and the call site's splat argument slot, so
/// every downstream consumer sees an ordinary materialized forward.
/// No-op when the splat slot does not hold a marker.
///
fn materialize_lazy_at_callsite(
    vm: &Executor,
    globals: &Globals,
    callid: CallSiteId,
    caller_lfp: Lfp,
) {
    let cs = &globals[callid];
    if !cs.forwarding {
        return;
    }
    let Some(rest_slot) = globals.store.lazy_forwarding_rest(caller_lfp.func_id()) else {
        return;
    };
    let args_ptr = caller_lfp.register_ptr(cs.args) as *const Value;
    // A forwarding call site can carry extra user splats besides the
    // `...` rest (`g(*a, ...)`); only the rest slot's copy holds the
    // marker, the others are ordinary values.
    for &sp in cs.splat_pos().iter() {
        if sp >= cs.pos_num {
            continue;
        }
        let splat_v = unsafe { *args_ptr.sub(sp) };
        if let Some(src) =
            lazy_marker_source(vm, globals, splat_v, caller_lfp, sp + 1 == cs.pos_num)
        {
            let ary = Value::array_from_iter((0..src.len).map(|i| unsafe { *src.ptr.sub(i) }));
            unsafe {
                *caller_lfp.register_ptr(rest_slot) = Some(ary);
                *(args_ptr as *mut Option<Value>).sub(sp) = Some(ary);
            }
            if lazy_kw_pending(globals, src.callid) {
                let h = lazy_kw_hash(globals, src.callid, src.lfp);
                let marker = Some(splat_v);
                unsafe {
                    // The forwarding site's `**kwrest` operand (in practice
                    // the trampoline's kwrest local itself), then that local
                    // in case the operand was a copy.
                    for &p in cs.hash_splat_pos() {
                        if caller_lfp.register(p) == marker {
                            *caller_lfp.register_ptr(p) = Some(h);
                        }
                    }
                    if let Some(kwr) = globals[caller_lfp.func_id()].kw_rest() {
                        *caller_lfp.register_ptr(kwr) = Some(h);
                    }
                }
            }
        }
    }
}

///
/// Materialize every pending lazy-forwarding marker on the current
/// control-frame chain.
///
/// Called before compiling string-`eval` code or capturing a `Binding`:
/// code compiled against a live frame can reach that frame's raw
/// parameter slots (e.g. a zsuper in `eval`'d source reads the mother
/// method's rest/kwrest through the outer chain), so no marker may be
/// left in any frame such code could observe. Walks from `start` (the
/// frame the code is compiled against) down the control-frame chain,
/// which covers the whole outer chain: lazy frames are always active
/// frames (a lazy trampoline can contain no block literal, so its frame
/// cannot escape into a Proc that outlives it).
///
pub(crate) fn materialize_lazy_forwarding(globals: &mut Globals, start: Cfp) {
    let mut cfp = Some(start);
    while let Some(c) = cfp {
        let lfp = c.lfp();
        if let Some(rest_slot) = globals.store.lazy_forwarding_rest(lfp.func_id())
            && let Some(v) = lfp.register(rest_slot)
            && let Some(orig_cid) = v.try_fixnum()
        {
            let orig_lfp = c
                .prev()
                .expect("lazy forwarding: original caller frame missing")
                .lfp();
            let orig_cid = CallSiteId(orig_cid as u32);
            let orig_cs = &globals[orig_cid];
            let orig_ptr = orig_lfp.register_ptr(orig_cs.args) as *const Value;
            let ary = Value::array_from_iter(
                (0..orig_cs.pos_num).map(|i| unsafe { *orig_ptr.sub(i) }),
            );
            unsafe { *lfp.register_ptr(rest_slot) = Some(ary) };
            if lazy_kw_pending(globals, orig_cid)
                && let Some(kwr) = globals[lfp.func_id()].kw_rest()
            {
                let h = lazy_kw_hash(globals, orig_cid, orig_lfp);
                unsafe { *lfp.register_ptr(kwr) = Some(h) };
            }
        }
        cfp = c.prev();
    }
}

/// Shared body of the forwarding-call argument setup (see
/// `jit_forwarded_set_arguments`; also reached from the interpreter's
/// `set_frame_arguments`). Positional-only forwards build the callee's
/// positional buffer directly from the statically-known callsite shape;
/// actually-forwarded keywords defer to the generic path.
fn forwarded_set_arguments_core(
    vm: &mut Executor,
    globals: &mut Globals,
    callid: CallSiteId,
    callee_lfp: Lfp,
    callee_fid: FuncId,
    caller_lfp: Lfp,
) -> Result<()> {
    let cs = &globals[callid];
    // A hash-splat slot forwards no keywords when it is nil (`...` kwrest
    // with nothing to forward) — and an *empty* Hash forwards none either
    // (e.g. a `**kwrest` that went through `CheckKwRest`, or `f(**{})`).
    let kw_empty = cs.kw_args().is_empty()
        && cs.hash_splat_pos().iter().all(|p| {
            caller_lfp.register(*p).map_or(true, |v| {
                v.is_nil() || v.try_hash_ty().is_some_and(|h| h.len() == 0)
            })
        });

    if kw_empty
        && forwarded_fast_path_ok(&globals.store[callee_fid], cs)
        && !globals[callee_fid].single_arg_expand()
    {
        let pos_args = cs.pos_num;
        // gate guarantees exactly one splat; `sp` is its position (the
        // `...`/`*rest` slot). It is trailing for `g(x.., ...)` but is
        // *before* post params for implicit `super` of `def m(a,*r,z)`.
        let sp = cs.splat_pos()[0];
        let args_ptr = caller_lfp.register_ptr(cs.args) as *const Value;
        // args live at descending addresses: arg i at args_ptr.sub(i).
        // The splat slot is normally an Array, but a rest parameter
        // reassigned to a scalar and forwarded via zsuper reaches here
        // as a non-Array: CRuby wraps a scalar into `[scalar]` and
        // treats `nil` as empty.
        let splat_v = unsafe { *args_ptr.sub(sp) };
        let splat_ary = splat_v.try_array_ty();
        // Lazy `(...)`-forwarding marker in place of the rest Array:
        // source-route the original caller's argument slots straight
        // into the callee frame, skipping the intermediate Array
        // entirely (see `lazy_marker_source`). Out of line so the hot
        // materialized-Array path below keeps its code size (this is
        // the JIT tier's per-call helper).
        if splat_ary.is_none()
            && let Some(src) =
                lazy_marker_source(vm, globals, splat_v, caller_lfp, sp + 1 == pos_args)
        {
            // `kw_empty` held, so the `**kwrest` slot is nil: the original
            // site passed no keywords (`lazy_kw_pending` would have left
            // the marker there).
            debug_assert!(!lazy_kw_pending(globals, src.callid));
            return lazy_forward_fill(
                globals, callid, callee_lfp, callee_fid, caller_lfp, sp, src.ptr, src.len,
            );
        }
        let splat_len = splat_ary.as_ref().map_or(
            if splat_v.is_nil() { 0 } else { 1 },
            |a| a.len(),
        );
        // buffer order matches the generic splat branch exactly:
        // lead [0..sp] ++ splat ++ post [sp+1..pos_args]
        let mut buf: smallvec::SmallVec<[Value; 8]> =
            smallvec::SmallVec::with_capacity(pos_args - 1 + splat_len);
        for i in 0..sp {
            buf.push(unsafe { *args_ptr.sub(i) });
        }
        match &splat_ary {
            Some(ary) => buf.extend_from_slice(ary),
            None if !splat_v.is_nil() => buf.push(splat_v),
            None => {}
        }
        for i in (sp + 1)..pos_args {
            buf.push(unsafe { *args_ptr.sub(i) });
        }
        fill_positional_args1(callee_lfp, &globals.store[callee_fid], &buf)?;
        store_empty_kw_rest(globals, callee_lfp, callee_fid);
        Ok(())
    } else {
        // keywords actually forwarded: bind deferred literal keywords
        // directly, else defer to the proven generic path (materializing
        // any pending lazy marker first).
        if resolve_lazy_forwarding(vm, globals, callid, callee_lfp, callee_fid, caller_lfp, true)? {
            return Ok(());
        }
        set_callee_frame_arguments(vm, globals, callid, callee_fid, callee_lfp, caller_lfp)
    }
}

///
/// Block auto-splat coercion of a single non-Array argument.
///
/// When a block taking multiple parameters is passed a single argument
/// that is not already an Array, CRuby coerces it once via `#to_ary`:
/// an Array result is splatted into the parameters, `nil` or a missing
/// `#to_ary` leaves the argument a scalar, and any other result raises
/// `TypeError`. Returns `Ok(Some(array))` when coerced (the caller must
/// keep the returned `Value` alive while filling from its buffer),
/// `Ok(None)` to leave the value as a single scalar argument.
///
fn block_arg_to_ary(vm: &mut Executor, globals: &mut Globals, v: Value) -> Result<Option<Value>> {
    // Block auto-splat coerces a single non-Array argument via `#to_ary`.
    // CRuby gates that call on the *dynamic* predicate
    // `respond_to?(:to_ary, true)` — which a user may override, and which a
    // dynamically-defined `#to_ary` satisfies through `respond_to_missing?`
    // — rather than a raw method-table lookup. Mirror `expand_array`'s
    // multiple-assignment path and dispatch `#to_ary` through the normal
    // method-resolution machinery (so `method_missing` is honoured too).
    //
    // An object without `#respond_to?` (a `BasicObject` subclass) is
    // probed the way CRuby's `rb_check_funcall` probes it: a `#to_ary` of
    // its own counts, and otherwise `#respond_to_missing?(:to_ary, true)`
    // decides whether `#method_missing` supplies one (prism's
    // `LexCompat::Token` delegates to its array that way). Anything else
    // passes through as a single scalar argument, never a NoMethodError.
    let Some(res) = super::check_funcall_cached(vm, globals, v, IdentId::TO_ARY)? else {
        return Ok(None);
    };
    if res.is_array_ty() {
        Ok(Some(res))
    } else if res.is_nil() {
        Ok(None)
    } else {
        Err(MonorubyErr::cant_convert_error_ary(globals, v, res))
    }
}

fn check_single_arg_expand(
    splat_pos: &[usize],
    pos_args: usize,
    src: *const Value,
    ex: Option<Value>,
) -> Option<(*const Value, usize)> {
    if pos_args == 1 && ex.is_none() {
        if splat_pos.is_empty()
            && let Some(ary) = unsafe { *src }.try_array_ty()
        {
            return Some((ary.as_ref().as_ptr(), ary.len()));
        } else if splat_pos == &[0usize]
            && let Some(ary) = unsafe { *src }.try_array_ty()
            && ary.len() == 1
            && let Some(ary) = ary[0].try_array_ty()
        {
            return Some((ary.as_ref().as_ptr(), ary.len()));
        }
    } else if pos_args == 0
        && let Some(ex) = ex
        && let Some(ary) = ex.try_array_ty()
    {
        return Some((ary.as_ref().as_ptr(), ary.len()));
    }
    None
}

/// The Hash of a call site whose only keyword source is one `**h` (no
/// `k: v` of its own), after `coerce_hash_splat_args`; `None` for any
/// other shape, and for `**nil`.
fn single_kw_splat(globals: &Globals, callid: CallSiteId, caller_lfp: Lfp) -> Option<Value> {
    let cs = &globals[callid];
    if cs.kw_len() != 1 || !matches!(cs.kw_order()[0], KwElem::Splat) {
        return None;
    }
    caller_lfp
        .register(cs.kw_pos)
        .filter(|v| v.try_hash_ty().is_some())
}

/// `rb_hash_dup`, what CRuby passes for `f(**h)` when `h` is the only
/// keyword source: a Hash of `h`'s real class with its pairs, default
/// (value or proc), `compare_by_identity` and instance variables — but
/// neither its singleton class nor its frozen or ruby2_keywords state —
/// made without asking a key for its `#hash` again (#2200).
fn kw_splat_dup(globals: &mut Globals, h: Value) -> Value {
    let mut copy = h.dup();
    let real = h.real_class(&globals.store).id();
    if copy.class() != real {
        copy.change_class_fresh(real);
        globals.store.relayout_ivars(copy, h.class());
    }
    copy
}

///
/// Set arguments for the callee frame.
///
/// Coerce every `**splat` argument register at the call site to a real
/// Hash via `#to_hash` (implicit conversion): `f(**obj)` accepts any
/// #to_hash-convertible object. The caller's register is rewritten in
/// place so every downstream consumer sees a Hash.
fn coerce_hash_splat_args(
    vm: &mut Executor,
    globals: &mut Globals,
    callid: CallSiteId,
    mut caller_lfp: Lfp,
) -> Result<()> {
    for i in 0..globals[callid].hash_splat_pos().len() {
        let pos = globals[callid].hash_splat_pos()[i];
        if let Some(v) = caller_lfp.register(pos)
            && !v.is_nil()
            && v.try_hash_ty().is_none()
        {
            let converted =
                crate::coerce::check_funcall(vm, globals, v, IdentId::get_id("to_hash"))?;
            let h = match converted {
                Some(h) if h.try_hash_ty().is_some() => h,
                Some(bad) => {
                    return Err(MonorubyErr::typeerr(format!(
                        "can't convert {} to Hash ({}#to_hash gives {})",
                        v.get_real_class_name(globals),
                        v.get_real_class_name(globals),
                        bad.get_real_class_name(globals),
                    )));
                }
                None => {
                    return Err(MonorubyErr::no_implicit_conversion(
                        globals,
                        v,
                        HASH_CLASS,
                    ));
                }
            };
            // SAFETY: `pos` is a live argument slot of the caller frame.
            unsafe { caller_lfp.set_register(pos, Some(h)) };
        }
    }
    Ok(())
}

fn set_callee_frame_arguments(
    vm: &mut Executor,
    globals: &mut Globals,
    callid: CallSiteId,
    callee_fid: FuncId,
    callee_lfp: Lfp,
    caller_lfp: Lfp,
) -> Result<()> {
    // Fast path for the overwhelmingly common call/yield shape: a plain
    // positional call with no splat, no hash-splat and no keyword arguments
    // at the call site, whose callee takes neither keyword parameters (nor
    // `**kwrest`), auto-splats a lone block argument (`single_arg_expand`),
    // nor needs `**nil` / `ruby2_keywords` handling. Every `yield x` to a
    // `{ |a| }` block and most `foo(a, b)` calls land here. Binding is then
    // just `fill_positional_args`, skipping `coerce_hash_splat_args`, the
    // excess-keyword machinery, the `ruby2_keywords` promotion and the
    // otherwise-unconditional `handle_keyword` call (which allocates an
    // `unknowns` Vec and dispatches three sub-helpers even with no keywords).
    {
        let callsite = &globals.store[callid];
        let callee = &globals.store[callee_fid];
        if !callsite.has_splat()
            && !callsite.kw_may_exists()
            && callee.no_keyword()
            && !callee.forbid_keyword()
            && !callee.single_arg_expand()
            && !callee.ruby2_keywords()
        {
            let src = caller_lfp.register_ptr(callsite.args) as *const Value;
            return fill_positional_args2(callee_lfp, callee, src, callsite.pos_num);
        }
    }

    coerce_hash_splat_args(vm, globals, callid, caller_lfp)?;
    let src = caller_lfp.register_ptr(globals[callid].args) as *mut Value;
    let pos_args = globals[callid].pos_num;

    // `**nil` forbids keywords: reject any passed keyword up front, before
    // positional binding, so the error is "no keywords accepted" rather than
    // a positional arity error — `def m(a, **nil); end; m(a: 1)` must raise
    // the former, not "wrong number of arguments" (the keyword is not
    // silently reinterpreted as the positional `a`).
    if globals[callee_fid].forbid_keyword()
        && any_keyword_passed(globals, callid, caller_lfp)?
    {
        return Err(MonorubyErr::argumenterr("no keywords accepted"));
    }

    let ex = if globals[callee_fid].no_keyword()
        && globals[callid].kw_may_exists()
        && let Some(src) = single_kw_splat(globals, callid, caller_lfp)
    {
        // `**h` alone: the Hash is copied as a whole (`rb_hash_dup`),
        // its keys not hashed again (#2200).
        if src.as_hashmap_inner().len() == 0 {
            None
        } else {
            let copy = kw_splat_dup(globals, src);
            if globals[callee_fid].ruby2_keywords() {
                copy.try_hash_ty().unwrap().set_ruby2_keywords_flag();
            }
            Some(copy)
        }
    } else if globals[callee_fid].no_keyword() && globals[callid].kw_may_exists() {
        // handle excessive keyword arguments
        let mut h = RubyMap::default();
        // In source order, so the trailing Hash this becomes carries the
        // keys in the order they were written and a key mentioned twice
        // keeps the later value (#1407). Indexed rather than iterated:
        // the body re-enters Ruby (`#to_hash`, `#hash` / `#eql?`), which
        // needs `globals` mutably, so the call site is re-borrowed per
        // source instead of cloned.
        for i in 0..globals[callid].kw_len() {
            let (v, elem) = {
                let cs = &globals[callid];
                (caller_lfp.register(cs.kw_pos + i).unwrap(), cs.kw_order()[i])
            };
            match elem {
                KwElem::Kw(name) => {
                    if globals[callid].kw_overwritten_literal(i) {
                        continue;
                    }
                    h.insert_sym(RubySymbol::new(name), v);
                }
                KwElem::Splat => {
                    if v.is_nil() {
                        continue;
                    }
                    // `**obj` accepts any #to_hash-convertible object
                    // (implicit conversion), not just a Hash. Walked, not
                    // iterated: a key's `hash` / `eql?` may change the
                    // Hash being splatted (`Hashmap::walk`).
                    let src = v.coerce_to_hash(vm, globals)?;
                    src.walk(vm, globals, |vm, globals, _, k, v| {
                        h.insert(k, v, vm, globals)?;
                        Ok(false)
                    })?;
                }
            }
        }
        if h.is_empty() {
            None
        } else {
            let mut inner = crate::value::rvalue::HashmapInner::new(h);
            // A ruby2_keywords-marked callee packs its keywords as a
            // *flagged* trailing hash, so a later `*rest` splat can
            // restore them as keywords.
            if globals[callee_fid].ruby2_keywords() {
                inner.set_ruby2_keywords_flag();
            }
            Some(Value::hash_from_inner(inner))
        }
    } else {
        None
    };

    // Block auto-splat: a single non-Array argument to a multi-param block
    // is coerced via `#to_ary` (kept alive here while its buffer is read).
    // Done before binding `splat_pos` so its mutable `globals` borrow ends.
    let coerced = if globals[callee_fid].single_arg_expand()
        && pos_args == 1
        && ex.is_none()
        && globals[callid].splat_pos().is_empty()
        && !unsafe { *src }.is_array_ty()
    {
        block_arg_to_ary(vm, globals, unsafe { *src })?
    } else {
        None
    };
    // ruby2_keywords handling: when the call site passes no keywords of
    // its own and a splat's expanded tail ends with a ruby2_keywords-
    // flagged hash, that hash is "keywords in flight" (CRuby):
    //   - a callee accepting keywords binds it as its keywords;
    //   - a ruby2_keywords-marked callee keeps it as the flagged
    //     trailing positional (same object — the chain continues);
    //   - any other callee receives an *unflagged copy* as the trailing
    //     positional (the chain ends).
    let r2k_promote = !globals[callid].kw_may_exists();
    let callee_takes_kw = !globals[callee_fid].no_keyword();
    let callee_r2k = globals[callee_fid].ruby2_keywords();
    let mut r2k_kw: Option<Value> = None;
    fn r2k_hash(v: Value) -> bool {
        v.try_hash_ty().is_some() && v.as_hashmap_inner().ruby2_keywords_flag()
    }
    fn r2k_unflagged_copy(v: Value) -> Value {
        let dup = v.dup();
        dup.try_hash_ty().unwrap().unset_ruby2_keywords_flag();
        dup
    }
    let splat_pos = &globals[callid].splat_pos();
    if let Some(coerced) = coerced {
        let ary = coerced.try_array_ty().unwrap();
        fill_positional_args(
            callee_lfp,
            &globals[callee_fid],
            ary.as_ref().as_ptr(),
            ary.len(),
            true,
        )?;
    } else if globals[callee_fid].single_arg_expand()
        && let Some((ptr, len)) = check_single_arg_expand(splat_pos, pos_args, src, ex)
    {
        // single array argument expansion for blocks
        fill_positional_args(callee_lfp, &globals[callee_fid], ptr, len, true)?;
    } else if splat_pos.is_empty() && ex.is_none() {
        fill_positional_args2(callee_lfp, &globals[callee_fid], src, pos_args)?;
    } else if pos_args == 1
        && ex.is_none()
        && splat_pos == &[0]
        && let Some(ary) = unsafe { *src }.try_array_ty()
    {
        let slice: &[Value] = ary.as_ref();
        if r2k_promote && let [head @ .., last] = slice && r2k_hash(*last) {
            if callee_takes_kw {
                r2k_kw = Some(*last);
                fill_positional_args1(callee_lfp, &globals[callee_fid], head)?;
            } else if callee_r2k {
                fill_positional_args1(callee_lfp, &globals[callee_fid], slice)?;
            } else {
                let mut buf: smallvec::SmallVec<[Value; 8]> =
                    smallvec::SmallVec::from_slice(head);
                buf.push(r2k_unflagged_copy(*last));
                fill_positional_args1(callee_lfp, &globals[callee_fid], &buf)?;
            }
        } else {
            fill_positional_args1(callee_lfp, &globals[callee_fid], slice)?;
        }
    } else {
        // Forwarding (`g(x, ...)` / `super(x, ...)`) and other splat
        // calls land here. The expanded positional sequence is almost
        // always short, so build it in a stack buffer and only spill
        // to the heap for genuinely large arg lists.
        let mut buf: smallvec::SmallVec<[Value; 8]> = smallvec::SmallVec::new();
        for i in 0..pos_args {
            let v = unsafe { *src.sub(i) };
            if splat_pos.contains(&i) {
                // The splatted value is normally an Array, but a rest
                // parameter reassigned to a scalar and then forwarded
                // via zsuper (`def m(*r); r = x; super; end`) reaches
                // here as a non-Array. CRuby wraps a scalar into a
                // single-element array and treats `nil` as empty.
                if let Some(ary) = v.try_array_ty() {
                    buf.extend_from_slice(&ary);
                } else if !v.is_nil() {
                    buf.push(v);
                }
            } else {
                buf.push(v);
            }
        }
        if let Some(v) = ex {
            buf.push(v);
        }
        // Only a hash that arrived via a splat expansion is "in
        // flight" (`ex` is only built when the call site passes its
        // own keywords, which `r2k_promote` already excludes).
        if r2k_promote
            && !splat_pos.is_empty()
            && let Some(&last) = buf.last()
            && r2k_hash(last)
        {
            if callee_takes_kw {
                r2k_kw = Some(last);
                buf.pop();
            } else if !callee_r2k {
                *buf.last_mut().unwrap() = r2k_unflagged_copy(last);
            }
        }

        fill_positional_args1(callee_lfp, &globals[callee_fid], &buf)?;
    }

    // fill keyword arguments
    let callee = &globals.store[callee_fid];
    let caller = &globals.store[callid];
    if !callee.no_keyword() || !caller.kw_may_exists() {
        handle_keyword(vm, globals, callee_fid, callid, callee_lfp, caller_lfp, r2k_kw)?;
    }
    Ok(())
}

///
/// Set positional arguments.
///
pub(crate) fn positional_invoker(
    callee: &FuncInfo,
    callee_lfp: Lfp,
    args: *const Value,
    pos_args: usize,
    upward: bool,
    ex: Option<Value>,
) -> Result<()> {
    // single array argument expansion for blocks
    if callee.single_arg_expand()
        && let Some((ptr, len)) = check_single_arg_expand(&vec![], pos_args, args, ex)
    {
        return fill_positional_args(callee_lfp, callee, ptr, len, true);
    }
    if let Some(ex) = ex {
        let mut buf: Vec<Value> = unsafe {
            if upward {
                std::slice::from_raw_parts(args, pos_args).to_vec()
            } else {
                let slice = std::slice::from_raw_parts_mut(
                    (args as *mut Value).sub(pos_args).add(1),
                    pos_args,
                );
                slice.reverse();
                slice.to_vec()
            }
        };
        buf.push(ex);
        fill_positional_args1(callee_lfp, callee, &buf)
    } else {
        fill_positional_args(callee_lfp, callee, args, pos_args, upward)
    }
}

/// The positional binding of a variadic native (`Lfp::variadic_args`)
/// handed no more than its fixed slots hold — `send`, `Proc#call`, an
/// Enumerator adapter run once per element: the arguments, then `None`
/// up to and including the overflow slot, which sits right after the
/// fixed ones (a native has no post parameters). Answers `false`, having
/// stored nothing, for any other callee or count.
///
/// These are the stores `fill_positional_args` makes for the same call;
/// it is on its own so that the yield path can bind such a block body
/// without the three calls the general binder takes (#2020).
#[inline]
pub(crate) fn bind_variadic_native(
    dst: *mut Option<Value>,
    callee: &FuncInfo,
    src: *const Value,
    len: usize,
    upward: bool,
) -> bool {
    if !callee.native_rest_optional() || callee.post_num() != 0 {
        return false;
    }
    let fixed = callee.reqopt_num();
    if len < callee.req_num() || len > fixed {
        return false;
    }
    // SAFETY: the callee frame has a slot for every parameter — `fixed`
    // positional ones and the overflow slot after them — and `src` runs
    // `len` values in the direction `upward` says.
    unsafe {
        for i in 0..len {
            let v = if upward { *src.add(i) } else { *src.sub(i) };
            *dst.sub(i) = Some(v);
        }
        for i in len..=fixed {
            *dst.sub(i) = None;
        }
    }
    true
}

fn fill_positional_args1(callee_lfp: Lfp, callee: &FuncInfo, buf: &[Value]) -> Result<()> {
    fill_positional_args(callee_lfp, callee, buf.as_ptr(), buf.len(), true)
}

fn fill_positional_args2(
    callee_lfp: Lfp,
    callee: &FuncInfo,
    ptr: *const Value,
    len: usize,
) -> Result<()> {
    fill_positional_args(callee_lfp, callee, ptr, len, false)
}

///
/// Bind `buf_len` positional values at `buf_ptr` to the parameters of
/// *callee*, whose frame is *callee_lfp*.
///
/// The frame's block slot must already hold the call's block, as every
/// caller arranges: an arity error of a method with a block-dependent
/// arity (`BlockArity`) reads it to pick the range it reports.
///
fn fill_positional_args(
    callee_lfp: Lfp,
    callee: &FuncInfo,
    buf_ptr: *const Value,
    buf_len: usize,
    upward: bool,
) -> Result<()> {
    let dst = callee_lfp.register_ptr(SlotId(1));
    fn fill(dst: *mut Option<Value>, start: usize, end: usize, val: Option<Value>) {
        unsafe { std::slice::from_raw_parts_mut(dst.sub(end).add(1), end - start).fill(val) }
    }

    // The callee's slots run downward in memory (`dst.sub(i)`) whichever
    // way the source runs, so this is a reversing copy either way; the
    // direction is decided once, outside the loop. `Option<Value>` has the
    // same layout as `Value` (the NonZero niche), so `Some` is a plain store.
    fn memcpy(
        dst: *mut Option<Value>,
        offset: usize,
        ptr: *const Value,
        range: std::ops::Range<usize>,
        upward: bool,
    ) {
        let len = range.len();
        if upward {
            for i in 0..len {
                unsafe { *dst.sub(offset + i) = Some(*ptr.add(range.start + i)) };
            }
        } else {
            for i in 0..len {
                unsafe { *dst.sub(offset + i) = Some(*ptr.sub(range.start + i)) };
            }
        }
    }

    // Exact arity against required parameters only (`def m(a, b)` called
    // with two): one copy, nothing to nil-fill and no rest to build. The
    // general path below reaches the same stores through five boundary
    // computations and three empty fills.
    if !callee.is_block_style()
        && buf_len == callee.req_num()
        && callee.total_positional_args() == buf_len
    {
        memcpy(dst, 0, buf_ptr, 0..buf_len, upward);
        return Ok(());
    }

    if bind_variadic_native(dst, callee, buf_ptr, buf_len, upward) {
        return Ok(());
    }

    let min_args = callee.min_positional_args();
    let max_args = callee.max_positional_args();
    let is_block_style = callee.is_block_style();
    // For the method-style strict check, an *implicit* (trailing-
    // comma) rest doesn't accept extras — CRuby's
    // `define_method(:m) { |a,| }; m(1, 2)` raises ArgumentError.
    // Only an *explicit* `*rest`/`*` lifts the upper bound.
    // The `Symbol#to_proc` body is declared with one required parameter
    // (its receiver) so that `arity` / `parameters` read as CRuby's, but a
    // yield of nothing to `&:sym` is CRuby's "no receiver given", not an
    // arity failure (#1380).
    if buf_len == 0
        && (callee.meta().func_id() == SYMBOL_TO_PROC_BODY_FUNCID
            || callee.proc_method_body() == Some(SYMBOL_TO_PROC_BODY_FUNCID))
    {
        return Err(MonorubyErr::argumenterr("no receiver given"));
    }
    if !is_block_style && (buf_len < min_args || (buf_len > max_args && !callee.is_explicit_rest()))
    {
        let range = match callee.block_arity() {
            Some(arity) => arity.range(callee_lfp.block().is_some()),
            None => min_args..=max_args,
        };
        return Err(wrong_number_of_arg_with_kw(callee, buf_len, range));
    }

    let opt_pos = callee.req_num();
    let rest_pos = callee.reqopt_num();
    let post_pos = callee.reqopt_num() + callee.is_rest() as usize;
    let end_pos = callee.total_positional_args();
    let (slice0, slice1, rest) = if buf_len <= callee.req_num() {
        fill(dst, buf_len, opt_pos, Some(Value::nil()));
        fill(dst, opt_pos, rest_pos, None);
        fill(dst, post_pos, end_pos, Some(Value::nil()));
        (
            (0, 0..buf_len),
            (buf_len, buf_len..buf_len),
            buf_len..buf_len,
        )
    } else if buf_len <= callee.min_positional_args() {
        fill(dst, opt_pos, rest_pos, None);
        let args_num = buf_len - opt_pos;
        fill(dst, post_pos + args_num, end_pos, Some(Value::nil()));
        (
            (0, 0..opt_pos),
            (post_pos, opt_pos..buf_len),
            buf_len..buf_len,
        )
    } else if buf_len <= callee.max_positional_args() {
        let args_num = buf_len - callee.req_num() - callee.post_num();
        fill(dst, opt_pos + args_num, rest_pos, None);
        (
            (0, 0..opt_pos + args_num),
            (post_pos, opt_pos + args_num..buf_len),
            buf_len..buf_len,
        )
    } else if callee.is_rest() {
        // More args than fit the fixed params, with a `*rest` to absorb the
        // middle: pre + optionals fill from the front, post takes the last
        // `post_num`, and the rest gets everything in between.
        (
            (0, 0..rest_pos),
            (post_pos, buf_len + post_pos - end_pos..buf_len),
            rest_pos..buf_len + post_pos - end_pos,
        )
    } else {
        // More args than the params accept and no rest to absorb them —
        // only reachable for block-style (loose) binding. CRuby fills
        // positionally and drops the tail, so the post params sit right
        // after the (fully-filled) optionals rather than at the very end.
        (
            (0, 0..rest_pos),
            (post_pos, rest_pos..end_pos),
            rest_pos..rest_pos,
        )
    };

    memcpy(dst, slice0.0, buf_ptr, slice0.1, upward);
    memcpy(dst, slice1.0, buf_ptr, slice1.1, upward);
    if let Some(rest_pos) = callee.rest_pos() {
        // A variadic native takes an empty overflow as `None` (see
        // `Lfp::variadic_args`), not as an Array it would never read.
        if rest.is_empty() && callee.native_rest_optional() {
            unsafe { *dst.sub(rest_pos as usize) = None };
            return Ok(());
        }
        let ary = unsafe {
            if upward {
                // One `memcpy` into exact-capacity storage.
                Value::array_from_slice(std::slice::from_raw_parts(
                    buf_ptr.add(rest.start),
                    rest.len(),
                ))
            } else {
                Value::array_from_iter(
                    std::slice::from_raw_parts(buf_ptr.sub(rest.end).add(1), rest.len())
                        .iter()
                        .rev()
                        .cloned(),
                )
            }
        };
        unsafe { *dst.sub(rest_pos as usize) = Some(ary) };
    }

    Ok(())
}

///
/// Build the `ArgumentError` for keyword arguments a method didn't declare
/// (and that no `**kwrest` can absorb). CRuby lists *every* unknown key,
/// using the singular `unknown keyword:` for one and the plural
/// `unknown keywords:` for several. Each entry is pre-formatted
/// (`:name` for a Symbol key, the key's `#inspect` otherwise).
///
fn unknown_keyword_err(unknowns: Vec<String>) -> MonorubyErr {
    let word = if unknowns.len() == 1 {
        "keyword"
    } else {
        "keywords"
    };
    MonorubyErr::argumenterr(format!("unknown {word}: {}", unknowns.join(", ")))
}

fn positional_simple(
    vm: &mut Executor,
    globals: &mut Globals,
    callee_fid: FuncId,
    src: *const Value,
    pos_num: usize,
    callee_lfp: Lfp,
) -> Result<()> {
    let pos_args = pos_num;

    // Block auto-splat: a single non-Array argument to a multi-param block
    // is coerced via `#to_ary` (kept alive while its buffer is read).
    if globals.store[callee_fid].single_arg_expand()
        && pos_args == 1
        && !unsafe { *src }.is_array_ty()
    {
        if let Some(coerced) = block_arg_to_ary(vm, globals, unsafe { *src })? {
            let ary = coerced.try_array_ty().unwrap();
            return fill_positional_args(
                callee_lfp,
                &globals.store[callee_fid],
                ary.as_ref().as_ptr(),
                ary.len(),
                true,
            );
        }
    }

    let callee = &globals.store[callee_fid];
    // single array argument expansion for blocks
    if callee.single_arg_expand()
        && let Some((ptr, len)) = check_single_arg_expand(&[], pos_args, src, None)
    {
        return fill_positional_args(callee_lfp, callee, ptr, len, true);
    }

    fill_positional_args2(callee_lfp, callee, src, pos_args)
}

fn positional_send_splat(callee: &FuncInfo, src: *const Value, callee_lfp: Lfp) -> Result<()> {
    let ary = unsafe { *src }.try_array_ty().unwrap();
    fill_positional_args1(callee_lfp, callee, ary[1..].as_ref())
}

///
/// Handle keyword arguments.
///
fn handle_keyword(
    vm: &mut Executor,
    globals: &mut Globals,
    callee: FuncId,
    caller: CallSiteId,
    callee_lfp: Lfp,
    caller_lfp: Lfp,
    r2k_kw: Option<Value>,
) -> Result<()> {
    // `**nil` accepts no keywords: any actual keyword raises.
    if globals[callee].forbid_keyword() {
        if any_keyword_passed(globals, caller, caller_lfp)? {
            return Err(MonorubyErr::argumenterr("no keywords accepted"));
        }
        // `**nil` still reserves a kwrest argument slot that nothing
        // else writes (it binds no local); store a real Value or the
        // callee-entry GC poll marks stack garbage. Mirrors
        // `handle_keyword_simple` / the forwarding fast path.
        if let Some(kwr) = globals[callee].kw_rest() {
            unsafe { *callee_lfp.register_ptr(kwr) = Some(Value::nil()) };
        }
        return Ok(());
    }
    // A callee with neither keyword parameters nor `**kwrest` has nothing
    // to bind: any keywords the call site passed were already folded into
    // the trailing positional Hash by the caller, and there is no required
    // keyword to miss. The three helpers below would each establish that
    // for themselves — on railsbench this call was made 76 times a request,
    // most of them for exactly this shape.
    if globals[callee].no_keyword() {
        return Ok(());
    }
    let unknowns = bind_keywords(vm, globals, callee, caller, callee_lfp, caller_lfp, r2k_kw)?;
    // A missing required keyword is reported before any unknown keyword,
    // matching CRuby (`m(a: 1)` for `def m(x:)` raises "missing keyword: :x",
    // not "unknown keyword: :a").
    check_missing_keyword(&globals.store[callee], callee_lfp)?;
    if !unknowns.is_empty() {
        return Err(unknown_keyword_err(unknowns));
    }
    Ok(())
}

/// Whether the call site actually supplies at least one keyword — either a
/// literal `k: v` pair or a non-empty `**hash` splat. An empty `**{}` splat
/// supplies none.
fn any_keyword_passed(
    globals: &Globals,
    caller: CallSiteId,
    caller_lfp: Lfp,
) -> Result<bool> {
    let cs = &globals[caller];
    if !cs.kw_args().is_empty() {
        return Ok(true);
    }
    for pos in cs.hash_splat_pos().iter() {
        let h = caller_lfp.register(*pos).unwrap();
        if h.is_nil() {
            continue;
        }
        match h.try_hash_ty() {
            Some(hash) if hash.len() == 0 => {}
            _ => return Ok(true),
        }
    }
    Ok(false)
}

fn handle_keyword_simple(callee: &FuncInfo, mut callee_lfp: Lfp) -> Result<()> {
    let callee_kw_pos = callee.kw_reg_pos(); // .pos_num() + 1;
    for (id, _) in callee.kw_names().iter().enumerate() {
        unsafe {
            callee_lfp.set_register(callee_kw_pos + id, None);
        }
    }

    if let Some(rest) = callee.kw_rest() {
        unsafe { callee_lfp.set_register(rest, Some(Value::nil())) }
    }
    check_missing_keyword(callee, callee_lfp)
}

///
/// Raise ArgumentError if a required keyword parameter (one with no
/// default expression) was left unbound (None) after keyword binding.
/// Must run after *all* keyword sources (ordinary keyword arguments and
/// hash splats) have been applied. An unbound optional keyword slot is
/// left as None on purpose — the method prologue fills in the default.
///
fn check_missing_keyword(callee: &FuncInfo, callee_lfp: Lfp) -> Result<()> {
    let kw_pos = callee.kw_reg_pos();
    let mut missing = vec![];
    for (i, name) in callee.kw_names().iter().enumerate() {
        if callee.kw_is_required(i) && callee_lfp.register(kw_pos + i).is_none() {
            missing.push(*name);
        }
    }
    missing_keyword_err(&missing)
}

///
/// Positional-arity ArgumentError. When the callee also has required
/// keyword parameters, CRuby appends them to the message:
/// `wrong number of arguments (given 0, expected 1; required keyword: x)`.
///
fn wrong_number_of_arg_with_kw(
    callee: &FuncInfo,
    given: usize,
    range: std::ops::RangeInclusive<usize>,
) -> MonorubyErr {
    let required: Vec<_> = callee
        .kw_names()
        .iter()
        .enumerate()
        .filter(|(i, _)| callee.kw_is_required(*i))
        .map(|(_, name)| name.to_string())
        .collect();
    // An explicit `*rest` lifts the upper bound: CRuby reports the required
    // count with a `+` suffix (`expected 2+`) rather than a bounded range.
    // This branch is only reached for the too-few-args case (a too-many
    // error is not raised when an explicit rest is present).
    let has_rest = callee.is_explicit_rest();
    if required.is_empty() {
        return if has_rest {
            MonorubyErr::wrong_number_of_arg_min(given, *range.start())
        } else {
            MonorubyErr::wrong_number_of_arg_range(given, range)
        };
    }
    let expected = if has_rest {
        format!("{}+", range.start())
    } else if range.start() == range.end() {
        format!("{}", range.start())
    } else {
        format!("{}..{}", range.start(), range.end())
    };
    let suffix = if required.len() == 1 {
        format!("; required keyword: {}", required[0])
    } else {
        format!("; required keywords: {}", required.join(", "))
    };
    MonorubyErr::argumenterr(format!(
        "wrong number of arguments (given {given}, expected {expected}{suffix})"
    ))
}

///
/// Build CRuby-compatible `missing keyword(s)` ArgumentError (no-op for
/// an empty list): `missing keyword: :x` / `missing keywords: :x, :y`.
///
fn missing_keyword_err(missing: &[IdentId]) -> Result<()> {
    match missing {
        [] => Ok(()),
        [name] => Err(MonorubyErr::argumenterr(format!(
            "missing keyword: :{name}"
        ))),
        _ => {
            let names = missing
                .iter()
                .map(|name| format!(":{name}"))
                .collect::<Vec<_>>()
                .join(", ");
            Err(MonorubyErr::argumenterr(format!(
                "missing keywords: {names}"
            )))
        }
    }
}

///
/// Bind the call site's keywords to `callee`'s keyword parameters and
/// its `**kwrest`.
///
/// The sources — literal `k: v` pairs and `**hash` splats — are walked
/// in **source order** (`CallSiteInfo::kw_order`), which is what makes
/// the last mention of a key win (`f(**defaults, key: override)`) and a
/// `**kwrest` hash carry the source's key order. Reading the two
/// containers one after the other instead, as this used to, silently
/// dropped the override (#1407).
///
/// Returns the keys the callee declares no parameter for (empty when it
/// has a `**kwrest` to absorb them); the caller reports them *after* the
/// missing-keyword check, as CRuby does.
///
/// `r2k_kw` is one more keyword-hash source, applied last: a
/// ruby2_keywords-flagged hash promoted from the tail of a `*args`
/// splat. It behaves exactly like a final `**hash` at the call site.
///
fn bind_keywords(
    vm: &mut Executor,
    globals: &mut Globals,
    callee: FuncId,
    caller: CallSiteId,
    mut callee_lfp: Lfp,
    caller_lfp: Lfp,
    r2k_kw: Option<Value>,
) -> Result<Vec<String>> {
    // Only reached through `handle_keyword`, which has already returned
    // for a callee with neither keyword parameters nor `**kwrest`.
    debug_assert!(!globals[callee].no_keyword());

    let callee_kw_pos = globals[callee].kw_reg_pos();
    let kw_num = globals[callee].kw_names().len();
    // Every declared parameter starts unbound; the walk fills the ones
    // the call site mentions, a later mention overwriting an earlier.
    for id in 0..kw_num {
        unsafe { callee_lfp.set_register(callee_kw_pos + id, None) }
    }
    let has_kw_rest = globals[callee].kw_rest().is_some();
    let mut kw_rest = RubyMap::default();
    let mut unknowns = Vec::new();

    // Everything below re-enters Ruby (`#hash` / `#eql?` on the keys),
    // which needs `globals` mutably, so the call site and the callee are
    // read by index and re-borrowed per source rather than cloned up
    // front: this used to copy the whole `CallSiteInfo` (its Vecs, its
    // `IndexMap`, its PMC) and the callee's keyword-name Vec on every
    // keyword-passing call.
    let kw_len = globals[caller].kw_len();
    let source = |globals: &Globals, i: usize| -> (Value, KwElem) {
        if i < kw_len {
            let cs = &globals[caller];
            (caller_lfp.register(cs.kw_pos + i).unwrap(), cs.kw_order()[i])
        } else {
            (r2k_kw.unwrap(), KwElem::Splat)
        }
    };
    let param_id = |globals: &Globals, name: IdentId| -> Option<usize> {
        globals[callee].kw_names().iter().position(|n| *n == name)
    };

    // `**h` alone into a `**kwrest`: the rest is a copy of the Hash
    // (`rb_hash_dup`) less the keys the parameters take, its keys not
    // hashed again (#2200). Nothing is unknown when there is a rest.
    if has_kw_rest
        && r2k_kw.is_none()
        && let Some(src) = single_kw_splat(globals, caller, caller_lfp)
    {
        let rest = kw_splat_dup(globals, src);
        let mut rest_hash = rest.try_hash_ty().unwrap();
        for id in 0..kw_num {
            let name = globals[callee].kw_names()[id];
            // A Symbol key is taken out by the table's own probe, which
            // asks no key anything.
            if let Some(v) = rest_hash.remove(Value::symbol(name), vm, globals)? {
                unsafe { callee_lfp.set_register(callee_kw_pos + id, Some(v)) }
            }
        }
        let rest_slot = globals[callee].kw_rest().unwrap();
        unsafe { callee_lfp.set_register(rest_slot, Some(rest)) }
        return Ok(vec![]);
    }

    for i in 0..kw_len + usize::from(r2k_kw.is_some()) {
        match source(globals, i) {
            (v, KwElem::Kw(name)) => {
                // A pair a later pair overwrites, at a site whose hash is
                // built statically, was never passed at all — not to a
                // parameter, not to `**kwrest`, and not to the unknown-
                // keyword report.
                if i < kw_len && globals[caller].kw_overwritten_literal(i) {
                    continue;
                }
                if let Some(id) = param_id(globals, name) {
                    unsafe { callee_lfp.set_register(callee_kw_pos + id, Some(v)) }
                } else if has_kw_rest {
                    kw_rest.insert_sym(RubySymbol::new(name), v);
                } else {
                    unknowns.push(format!(":{name}"));
                }
            }
            (h, KwElem::Splat) => {
                // `**nil` — no keyword arguments. (A deferred / elided
                // forwarding `**kwrest` is left as nil too, so every
                // reader of a hash-splat register skips nil.)
                if h.is_nil() {
                    continue;
                }
                // Validated here (a `**obj` register was coerced to a
                // Hash by `coerce_hash_splat_args` before this ran), then
                // read as a snapshot rather than the live Hash: inserting
                // into `kw_rest` may call a key's `#hash` / `#eql?`, which
                // could mutate the source under the iteration.
                h.expect_hash_ty(globals)?;
                let src = h.as_hashmap_inner().clone_inner();
                for (k, v) in src.iter() {
                    match k.try_symbol() {
                        Some(sym) if let Some(id) = param_id(globals, sym) => unsafe {
                            callee_lfp.set_register(callee_kw_pos + id, Some(v))
                        },
                        _ if has_kw_rest => {
                            kw_rest.insert(k, v, vm, globals)?;
                        }
                        // A non-Symbol key (e.g. a String) can never name a
                        // keyword parameter, so it is always "unknown" here.
                        // CRuby reports it via the key's `inspect`
                        // (`unknown keyword: "b"`); a Symbol key uses
                        // `:name`. Collected and reported together, after
                        // missing keys.
                        Some(sym) => unknowns.push(format!(":{sym}")),
                        None => unknowns.push(k.inspect(&globals.store)),
                    }
                }
            }
        }
    }

    // CRuby names an unknown keyword once, where it was first written,
    // however often it was written.
    let mut seen: Vec<String> = Vec::new();
    unknowns.retain(|k| {
        if seen.contains(k) {
            false
        } else {
            seen.push(k.clone());
            true
        }
    });

    if let Some(rest) = globals[callee].kw_rest() {
        // No keyword source at all: the `**kwrest` local stays nil, the
        // sentinel the callee prologue materializes an empty Hash from.
        let v = if !globals[caller].kw_may_exists() && r2k_kw.is_none() {
            Value::nil()
        } else {
            Value::hash(kw_rest)
        };
        unsafe { callee_lfp.set_register(rest, Some(v)) }
    }
    Ok(unknowns)
}

///
/// Argument setup for the method/block invokers (`invoke_func` path).
///
/// In an invoker call there is no `CallSiteInfo`: arguments arrive as a
/// flat `*const Value` slice with no splat/hash-splat. `upward` selects
/// the slice direction (`true` for the forward `&[Value]` method path,
/// `false` for the reversed block-arg layout). Shared by the x86 and
/// aarch64 invokers.
pub(crate) extern "C" fn handle_invoker_arguments(
    vm: &mut Executor,
    globals: &mut Globals,
    callee_lfp: Lfp,
    arg_num: usize,
    args: *const Value,
    kw_arg: Option<Hashmap>,
) -> Option<Value> {
    match invoker_arguments_inner(vm, globals, callee_lfp, arg_num, args, true, kw_arg) {
        Ok(val) => Some(val),
        Err(mut err) => {
            err.push_callee_trace(&globals.store, callee_lfp.func_id());
            vm.set_error(err);
            None
        }
    }
}

pub(crate) extern "C" fn handle_invoker_arguments2(
    vm: &mut Executor,
    globals: &mut Globals,
    callee_lfp: Lfp,
    arg_num: usize,
    args: *const Value,
    kw_arg: Option<Hashmap>,
) -> Option<Value> {
    match invoker_arguments_inner(vm, globals, callee_lfp, arg_num, args, false, kw_arg) {
        Ok(val) => Some(val),
        Err(mut err) => {
            err.push_callee_trace(&globals.store, callee_lfp.func_id());
            vm.set_error(err);
            None
        }
    }
}

fn invoker_arguments_inner(
    vm: &mut Executor,
    globals: &mut Globals,
    mut callee_lfp: Lfp,
    arg_num: usize,
    args: *const Value,
    upward: bool,
    mut kw_arg: Option<Hashmap>,
) -> Result<Value> {
    let callee_fid = callee_lfp.func_id();
    let info = &globals.store[callee_fid];

    // Fast path, the invoker's twin of the one in
    // `set_callee_frame_arguments`: no keywords passed and a callee with
    // neither keyword parameters nor `**kwrest` (nor `**nil`), no block
    // auto-splat. Binding is then the positional fill alone; the keyword
    // scaffolding below (the parameter loop, the `**nil` check, the
    // `**kwrest` slot, the trailing-hash fold, the missing-keyword check)
    // would each find nothing to do. This is the shape of nearly every
    // call the runtime starts — `==`, `to_s`, `default`, `method_missing`,
    // a builtin yielding to a block.
    if kw_arg.as_ref().is_none_or(|m| m.is_empty())
        && info.no_keyword()
        && !info.forbid_keyword()
        && !info.single_arg_expand()
    {
        fill_positional_args(callee_lfp, info, args, arg_num, upward)?;
        return Ok(Value::nil());
    }

    // keyword
    let callee_kw_pos = info.kw_reg_pos();
    let kw_num = info.kw_names().len();
    for id in 0..kw_num {
        // Re-borrowed per keyword: `remove` re-enters Ruby for the key's
        // `#hash` / `#eql?` and needs `globals` mutably.
        let name = globals.store[callee_fid].kw_names()[id];
        let v = match &mut kw_arg {
            Some(map) => map.remove(Value::symbol(name), vm, globals)?,
            None => None,
        };
        unsafe {
            callee_lfp.set_register(callee_kw_pos + id, v);
        }
    }

    let info = &globals.store[callee_fid];
    let kw_arg = if let Some(kw_arg) = kw_arg
        && !kw_arg.is_empty()
    {
        Some(kw_arg)
    } else {
        None
    };

    // `**nil` accepts no keywords: any remaining keyword raises.
    if info.forbid_keyword() && kw_arg.is_some() {
        return Err(MonorubyErr::argumenterr("no keywords accepted"));
    }

    // keyword rest
    let ex = if let Some(kw_rest) = info.kw_rest() {
        let v = if let Some(kw_arg) = kw_arg {
            kw_arg.into()
        } else {
            Value::nil()
        };
        unsafe {
            callee_lfp.set_register(kw_rest, Some(v));
        }
        None
    } else if info.kw_names().is_empty()
        && let Some(kw_arg) = kw_arg
    {
        // Folding the keywords into a trailing positional hash: a
        // ruby2_keywords-marked callee flags it so a later `*rest`
        // splat can restore them as keywords.
        let v: Value = kw_arg.into();
        if info.ruby2_keywords() {
            v.try_hash_ty().unwrap().set_ruby2_keywords_flag();
        }
        Some(v)
    } else if let Some(kw_arg) = kw_arg {
        // The same message the call-site path builds: `unknown keyword:
        // :b` for one, `unknown keywords: :b, :c` for several, a String
        // key by its `inspect`. (This used to say `unknown keywords: ::b`
        // — the Symbol's own display already carries the colon.)
        let unknowns = kw_arg
            .iter()
            .map(|(k, _)| match k.try_symbol() {
                Some(sym) => format!(":{sym}"),
                None => k.inspect(&globals.store),
            })
            .collect();
        return Err(unknown_keyword_err(unknowns));
    } else {
        None
    };

    // Block auto-splat for a direct invocation (`Proc#call`, a builtin
    // yielding one value): a lone non-Array argument to a multi-param
    // block is coerced via `#to_ary`, as at a `yield` site. The coerced
    // array is held here while `positional_invoker` reads its buffer.
    let single_arg_expand = info.single_arg_expand();
    let coerced: Value;
    // SAFETY: with one argument `args` points at it whichever way the
    // caller laid its arguments out.
    let args = if single_arg_expand
        && arg_num == 1
        && ex.is_none()
        && !unsafe { *args }.is_array_ty()
        && let Some(ary) = block_arg_to_ary(vm, globals, unsafe { *args })?
    {
        coerced = ary;
        &coerced as *const Value
    } else {
        args
    };
    let info = &globals.store[callee_fid];

    // required + optional + post + rest
    positional_invoker(info, callee_lfp, args, arg_num, upward, ex)?;

    // After the positional check, so a call that is wrong in both ways
    // reports the positional arity error first, like CRuby.
    check_missing_keyword(info, callee_lfp)?;

    Ok(Value::nil())
}

#[cfg(test)]
mod tests {
    use crate::tests::*;

    /// The inlined block-style single-Array auto-splat (`YieldArrayExpand`):
    /// a hot specialized `yield` of one value into a plain multi-parameter
    /// block fills the parameters from the Array in machine code. Every
    /// shape the fill has to get right is driven through one hot call site
    /// per case and pinned to CRuby: exact length, short (nil-fill), empty
    /// (whose heap data pointer may be dangling — the bounds check must keep
    /// it unread), long (extras dropped), inline vs heap storage, and a
    /// three-parameter block.
    #[test]
    fn yield_array_expand_jit() {
        run_test(
            r#"
            def drive(a)
              acc = []
              a.each_with_yield { |k, v| acc << [k, v] }
              acc
            end
            class Array
              def each_with_yield
                i = 0
                n = size
                while i < n
                  yield self[i]
                  i += 1
                end
                self
              end
            end
            exact = [[1, 2], [:a, :b]]
            short = [[1], []]
            long  = [[1, 2, 3, 4]]
            heap  = [(1..10).to_a]          # > inline capacity
            out = []
            n = 0
            while n < 30
              out = [drive(exact), drive(short), drive(long), drive(heap)]
              n += 1
            end
            out
            "#,
        );
        // Three parameters, same machinery.
        run_test(
            r#"
            def drive3(a)
              acc = []
              a.each_with_yield3 { |x, y, z| acc << [x, y, z] }
              acc
            end
            class Array
              def each_with_yield3
                i = 0
                n = size
                while i < n
                  yield self[i]
                  i += 1
                end
                self
              end
            end
            r = nil
            n = 0
            while n < 30
              r = drive3([[1, 2, 3], [1, 2], [1], [], [1, 2, 3, 4, 5]])
              n += 1
            end
            r
            "#,
        );
    }

    /// The values the inline fast path must NOT swallow: a non-Array scalar
    /// (first param takes it, rest nil), a `#to_ary` respondent (whose
    /// coercion runs Ruby code), and an Array subclass (splatted directly,
    /// `#to_ary` NOT consulted). One call site sees all of them interleaved
    /// with plain Arrays, so the compiled fast path and its slow branch are
    /// both exercised in a single unit.
    #[test]
    fn yield_array_expand_jit_slow_paths() {
        run_test(
            r#"
            def drive(a)
              acc = []
              a.each_with_yield { |k, v| acc << [k, v] }
              acc
            end
            class Array
              def each_with_yield
                i = 0
                n = size
                while i < n
                  yield self[i]
                  i += 1
                end
                self
              end
            end
            class Pairish
              def initialize(k, v); @k = k; @v = v; end
              def to_ary; [@k, @v]; end
            end
            class MyArray < Array; end

            sub = MyArray.new
            sub << :s1 << :s2 << :s3
            mixed = [[1, 2], :scalar, Pairish.new(:pk, :pv), sub, nil, 4.5]
            out = nil
            n = 0
            while n < 30
              out = drive(mixed)
              n += 1
            end
            out
            "#,
        );
    }

    #[test]
    fn lazy_forwarding() {
        // The lazy `(...)`-forwarding convention: a flat call into a pure
        // forwarding trampoline defers the rest-Array materialization
        // (Fixnum(callid) marker in the rest slot), resolved at the
        // forwarding call from the original caller's argument slots.
        run_test(
            r#"
            def t(a, b = :d, *r, k: 1, &blk); [a, b, r, k, blk ? blk.call : nil]; end
            def f(...) = t(...)
            def lead(x, ...) = t(x, ...)
            def g2(...) = t(...)
            def nested(...) = g2(...)
            res = []
            res << f(1)
            res << f(1, 2, 3, 4)
            res << f(1, 2, k: 9)
            res << (f(1) { :blk })
            res << lead(10, 20, 30)
            res << nested(5, 6, 7, k: 2)
            res
            "#,
        );
    }

    #[test]
    fn lazy_forwarding_escape() {
        // Escapes from the lazy convention must observe a materialized
        // rest: a zsuper of a reassigned named rest (a genuine user
        // Fixnum in a splat slot), zsuper reached through string-eval
        // and through a captured Binding, and `send` forwarding.
        run_test(
            r#"
            class A
              def m(*a, **k); [:A, a, k]; end
            end
            class B < A
              def m(*r); r = 7; super; end
            end
            class C < A
              def m(...); eval("super"); end
            end
            class D < A
              def m(...); b = binding; b.eval("super"); end
            end
            def t(*a, **k) = [:t, a, k]
            def fs(...) = send(:t, ...)
            res = []
            res << B.new.m(1, 2)
            res << C.new.m(1, 2, x: 9)
            res << C.new.m
            res << D.new.m(3, 4)
            res << fs(1, 2, z: 3)
            res << fs
            res
            "#,
        );
    }

    #[test]
    fn lazy_forwarding_class_new() {
        // The motivating shape: a Ruby-level `Class#new` trampoline
        // (allocate + forwarded initialize). Positional, keyword, and
        // arity-error behavior must match an eager forward.
        run_test(
            r#"
            class Foo
              attr_reader :a, :b, :k
              def initialize(a = nil, b = nil, **k); @a = a; @b = b; @k = k; end
            end
            class Class
              def rnew(...)
                o = allocate
                o.send(:initialize, ...)
                o
              end
            end
            def strict(x, y) = [x, y]
            def fwd(...) = strict(...)
            res = []
            o = Foo.rnew(1, 2)
            res << [o.a, o.b, o.k]
            o = Foo.rnew(7, x: 5)
            res << [o.a, o.b, o.k]
            res << (begin; fwd(1); rescue ArgumentError => e; e.message; end)
            res << fwd(1, 2)
            res
            "#,
        );
    }

    #[test]
    fn lazy_forwarding_keywords() {
        // Literal keywords into a lazy `(...)` trampoline (the Ruby
        // `Class#new`, user-defined forwarders) defer like positionals:
        // the `**kwrest` slot holds the marker and the consume binds the
        // original site's keyword window. Everything a direct call would
        // do — defaults, duplicate keys, `**rest` surplus, errors — must
        // hold, as must the shapes that still materialize (a callee that
        // takes no keywords, a `**h` site) and an observer (`binding`).
        run_test(
            r#"
            class LK1; def initialize(a:, b: 2); @a = a; @b = b; end; def v = [@a, @b]; end
            class LK2; def initialize(x, a:, **rest); @v = [x, a, rest]; end; def v = @v; end
            class LK3; def initialize(h); @h = h; end; def v = @h; end
            class LK4; def initialize(x = 0, k: :d); @v = [x, k]; end; def v = @v; end
            class LK5; def initialize(a:); @v = [a, yield]; end; def v = @v; end
            LKS ||= Struct.new(:a, :b, keyword_init: true)
            class LK6; def initialize(a:); @v = binding.local_variable_get(:a); end; def v = @v; end
            class LK7; def self.new(...) = super(...); def initialize(a:) = @a = a; def v = @a; end
            class LK8; def initialize(a, b:); @v = [a, b]; end; def v = @v; end
            def lk_mk(...) = LK8.new(...)
            res = []
            30.times do |i|
              res << LK1.new(a: i).v
              res << LK1.new(b: 5, a: 1).v
              res << LK2.new(1, a: 2, z: 3, y: 4).v
              res << LK3.new(a: 1).v
              res << LK4.new(k: 9).v
              res << LK4.new(1).v
              res << LK5.new(a: 1) { :blk }.v
              res << LKS.new(a: 1, b: 2).to_a
              res << LK6.new(a: 4).v
              res << LK7.new(a: 7).v
              res << lk_mk(1, b: 2).v
              h = {a: 3}
              res << LK1.new(**h).v
              res << (begin; LK1.new(b: 1); rescue ArgumentError => e; e.message; end)
              res << (begin; LK1.new(a: 1, c: 1); rescue ArgumentError => e; e.message; end)
              res << (begin; LK1.new(1, a: 1); rescue ArgumentError => e; e.message; end)
              res << (begin; Object.new(a: 1); rescue ArgumentError => e; e.message; end)
            end
            res.uniq
            "#,
        );
    }

    #[test]
    fn class_new_native_initialize() {
        // With the Ruby-level `Class#new`, an argument-less class's
        // `initialize` resolves to the native `BasicObject#initialize`
        // (arity 0) — the forward must dispatch there (D1 source-routes
        // natives too) and keep CRuby's strict arity: `Object.new(1)`
        // raises ArgumentError instead of being silently accepted (the
        // old Ruby-level `Object#initialize(...)` swallowed anything).
        run_test(
            r#"
            class NoArg; end
            res = []
            res << NoArg.new.class.to_s
            res << (begin; Object.new(1); rescue ArgumentError => e; e.message; end)
            res << (begin; NoArg.new(k: 1); rescue ArgumentError => e; e.class.to_s; end)
            res << Object.instance_method(:initialize).owner.to_s
            res
            "#,
        );
    }

    #[test]
    fn forwarded_bare_kwrest_callee() {
        // A callee whose only keyword surface is a bare `**kwrest` (no
        // declared keyword names) is admitted to the forwarding fast
        // path; the kwrest slot must still be initialized. An iseq
        // callee sees `{}` (its prologue's `CheckKwRest` turns the
        // stored nil into an empty Hash), and forwarded keywords must
        // still arrive intact.
        run_test(
            r#"
            class K; def initialize(*a, **kw); @a = a; @kw = kw; end
                     attr_reader :a, :kw; end
            class F; def initialize(x, **kw); @x = x; @kw = kw; end
                     attr_reader :x, :kw; end
            def fwd(...) = K.new(...)
            res = []
            o = K.new;            res << [o.a, o.kw]
            o = K.new(1, 2);      res << [o.a, o.kw]
            o = K.new(1, x: 3);   res << [o.a, o.kw]
            o = fwd(5, y: 6);     res << [o.a, o.kw]
            o = fwd;              res << [o.a, o.kw]
            o = F.new(7);         res << [o.x, o.kw]
            o = F.new(7, z: 8);   res << [o.x, o.kw]
            res
            "#,
        );
    }

    #[test]
    fn forwarded_struct_construction() {
        // `Struct#initialize` is a native registered with rest + kwrest
        // (for `keyword_init:`), which used to disqualify it from every
        // forwarding fast path. It now takes the specialized helper, so
        // exercise the shapes that path has to get right.
        run_test(
            r#"
            S = Struct.new(:a, :b)
            K = Struct.new(:x, keyword_init: true)
            U = Struct.new(:v) do
              def initialize(v); super(v * 2); end
            end
            res = []
            res << S.new(1, 2).to_a
            res << S.new(1).to_a
            res << S[3, 4].to_a
            res << K.new(x: 9).x
            res << K[x: 8].x
            res << U.new(21).v
            res << (begin; S.new(1, 2, 3); rescue ArgumentError => e; e.message; end)
            res << S.new(1, 2).frozen?
            res
            "#,
        );
    }

    #[test]
    fn no_keywords_parameter() {
        // `**nil` accepts no keywords: passing any keyword raises
        // ArgumentError("no keywords accepted"), while no keywords / an
        // empty `**{}` splat is fine. Applies to lambdas and methods.
        run_test(
            r#"
            def rescue_msg
              yield; :no_error
            rescue ArgumentError => e
              e.message
            end
            l1 = ->(**nil) { :ok }
            l2 = lambda { |a, **nil| a }
            def m(**nil); :mok; end
            full = { a: 1 }
            empty = {}
            [
              rescue_msg { l1.call(a: 1) },
              l1.call,
              l1.call(**{}),
              l1.call(**empty),
              rescue_msg { l1.call(**full) },   # non-empty hash splat
              l2.call(3),
              rescue_msg { l2.call(3, b: 4) },
              m,                                 # method dispatch, no kw
              rescue_msg { m(x: 1) },            # method dispatch, literal kw
              rescue_msg { m(**full) },          # method dispatch, hash splat
              m(**empty),                        # method dispatch, empty splat
            ]
            "#,
        );
    }

    #[test]
    fn no_keywords_parameter_with_positional() {
        // With a required positional param, `**nil` still rejects keywords
        // with "no keywords accepted" — the keyword must NOT be reinterpreted
        // as the positional argument (which would raise a bogus "wrong
        // number of arguments"). A hash passed positionally still binds.
        run_test(
            r#"
            def rescue_msg
              yield; :no_error
            rescue ArgumentError => e
              e.message
            end
            def m(a, **nil); a; end
            [
              m({a: 1}),                       # positional hash binds to `a`
              m({"a" => 1}),                   # string-key positional hash
              rescue_msg { m(a: 1) },          # literal keyword -> rejected
              rescue_msg { m(**{a: 1}) },      # hash splat -> rejected
              rescue_msg { m("a" => 1) },      # non-symbol keyword -> rejected
              m(7),                            # plain positional
            ]
            "#,
        );
    }

    #[test]
    fn no_keywords_parameter_local_variables_and_parameters() {
        // `**nil` binds no local (it must not appear in `local_variables`)
        // but `#parameters` still reports it as `[:nokey]`.
        run_test(
            r#"
            def m(a, **nil); local_variables; end
            m(1)
            "#,
        );
        run_test(
            r#"
            def m(a, **nil); end
            method(:m).parameters
            "#,
        );
    }

    #[test]
    fn zsuper_reassigned_scalar_rest() {
        // `def m(*r); r = scalar; super; end` forwards the reassigned
        // rest via zsuper. CRuby wraps a scalar into `[scalar]` and
        // treats `nil` as empty; previously this aborted the process
        // (`expect("splat must be array")`).
        run_test(
            r#"
            class A; def a(*r); r; end; end
            class B < A; def a(*r); r = "foo"; super; end; end
            B.new.a("bar")
            "#,
        );
        run_test(
            r#"
            class A2; def a(*r, **k); [r, k]; end; end
            class B2 < A2; def a(*r); r = 7; super; end; end
            B2.new.a(1, 2)
            "#,
        );
        run_test(
            r#"
            class A3; def a(*r); r; end; end
            class B3 < A3; def a(*r); r = nil; super; end; end
            B3.new.a(1, 2)
            "#,
        );
    }

    /// The generic keyword-binding path (`hash_splat_and_kw_rest`) with
    /// every source it merges: literal `k: v` pairs, one or more `**hash`
    /// splats, declared keyword parameters and a `**kwrest`; a
    /// keyword-less callee reached through a splat; and the error order
    /// (a missing required keyword before an unknown one). Compared
    /// against CRuby, with the JIT warm.
    #[test]
    fn keyword_binding_sources() {
        run_tests(&[
            r#"def m(a:, **rest) = [a, rest]; h = {a: 1, b: 2, "c" => 3}; [m(**h), m(z: 0, **h), m(**h, **{d: 4}), m(a: 5), m(a: 6, **{})]"#,
            // (A literal pair *after* a `**hash` is not covered: bytecodegen
            // lays literal pairs out ahead of every splat, so `n(**h, b: 2)`
            // yields `{b: 2, a: 1}` where CRuby keeps source order.)
            r#"def n(**o) = o; h = {a: 1}; r = n(**h); [r, r.equal?(h), n(b: 2, **h), n(**h, **{c: 3}), n(**{}), n]"#,
            r#"def pw(x, *r) = [x, r]; a = [1, 2]; [pw(*a, k: 3), pw(1, k: 3), pw(*a), pw(*a, **{})]"#,
            r#"def q(x:, y: 2) = [x, y]; g = {x: 1}; h = {y: 9}; [q(**g), q(**g, **h), q(**h, x: 0)]"#,
            r#"def m(x:) = x; e = []; e << (m(y: 1) rescue $!.message); e << (m(**{y: 1}) rescue $!.message); e << (m(x: 1, y: 2) rescue $!.message); e << (m(**{x: 1, "y" => 2}) rescue $!.message); e"#,
            r#"def f(**nil) = :ok; e = [f, f(**{})]; e << (f(k: 1) rescue $!.message); e << (f(**{k: 1}) rescue $!.message); e"#,
            r#"class Kw; def initialize(a, b: 1, **o) = (@v = [a, b, o]); attr_reader :v; end; h = {b: 2, c: 3}; [Kw.new(1).v, Kw.new(1, **h).v, Kw.new(1, c: 4, **{d: 5}).v, Kw.new(*[1], **h).v]"#,
            // `**obj` goes through `#to_hash` (and its two failure shapes),
            // and a key present in two `**` sources takes the later value.
            r#"class ToH; def initialize(h) = (@h = h); def to_hash = @h; end; class BadH; def to_hash = 42; end; def m(a:, **r) = [a, r]; e = [m(**ToH.new({a: 1, b: 2})), m(x: 0, **ToH.new({a: 3}))]; e << (m(**BadH.new) rescue [$!.class, $!.message]); e << (m(**Object.new) rescue [$!.class, $!.message]); e << m(**{a: 1, b: 2}, **{a: 9}); e"#,
            // The invoker path (a call the runtime starts, here `send`)
            // binds keywords too, and reports an unknown one as the
            // call-site path does.
            r#"def m(a:, **r) = [a, r]; def n(a: 1) = a; e = [send(:m, a: 1, **{c: 2}), send(:m, a: 5, c: 6), send(:n, a: 2)]; e << (send(:n, b: 1) rescue [$!.class, $!.message]); e << (send(:n, b: 1, c: 2) rescue [$!.class, $!.message]); e << (send(:n, **{"b" => 1}) rescue [$!.class, $!.message]); e"#,
            // A ruby2_keywords forward delivers the flagged trailing hash
            // as keywords; a plain Hash argument stays positional.
            r#"def m(a:, **r) = [a, r]; def fwd(*args) = m(*args); ruby2_keywords :fwd; e = [fwd(a: 7, b: 8)]; e << (fwd({a: 7}) rescue [$!.class, $!.message]); e"#,
        ]);
    }

    /// Calls the runtime starts (the invoker path: `send`, a `==` from
    /// `Array#include?`, a builtin yielding into a block, `method_missing`
    /// reached from a runtime call) bind positionals through
    /// `invoker_arguments_inner`; its keyword-less fast path must give
    /// every arity shape the same answer as the general path, and stay
    /// out of the block auto-splat case.
    #[test]
    fn positional_invoker_shapes() {
        run_tests(&[
            r#"def m2(a, b) = [a, b]; def mo(a, b = 2) = [a, b]; def mr(a, *r) = [a, r]; def mp(a, *r, z) = [a, r, z]; def m0 = :none; [send(:m2, 1, 2), send(:mo, 1), send(:mo, 1, 3), send(:mr, 1), send(:mr, 1, 2, 3), send(:mp, 1, 2), send(:mp, 1, 2, 3, 4), send(:m0)]"#,
            r#"def m2(a, b) = [a, b]; e = []; e << (send(:m2, 1) rescue $!.message); e << (send(:m2, 1, 2, 3) rescue $!.message); e << (send(:m0x) rescue $!.class); e"#,
            r#"class Eq; attr_reader :v; def initialize(v) = (@v = v); def ==(o) = o.is_a?(Eq) && o.v == @v; end; a = [Eq.new(1), Eq.new(2)]; [a.include?(Eq.new(2)), a.include?(Eq.new(3)), a.index(Eq.new(1)), [1, [2, 3]].include?([2, 3])]"#,
            r#"r = []; [[1, 2], [3, 4]].each { |a, b| r << [a, b] }; [[1, 2]].each { |a| r << a }; {k: 1}.each { |k, v| r << [k, v] }; {k: 1}.each { |kv| r << kv }; [[1, [2, 3]]].each { |a, (b, c)| r << [a, b, c] }; r"#,
            r#"class MM; def method_missing(n, *a) = [n, a]; def respond_to_missing?(*) = true; end; o = MM.new; [o.send(:zz, 1, 2), o.zz(3), [o].map { |x| x.yy }, o.public_send(:ww)]"#,
            r#"def blk = yield(1, 2); def blk1 = yield([1, 2]); [blk { |a, b| [a, b] }, blk1 { |a, b| [a, b] }, blk1 { |a| a }, blk { |a| a }, blk { |*a| a }, blk1 { |a, *b| [a, b] }]"#,
        ]);
    }

    #[test]
    fn missing_required_keyword() {
        // issue #707: a call without one of the required keyword
        // arguments must raise ArgumentError (`missing keyword: :x`)
        // instead of silently binding nil. Compare the exact message
        // with CRuby via the rescue idiom; `run_test`'s warm-up loop
        // also exercises the JIT path.
        let msg = "def msg; yield; \"no error\"; rescue ArgumentError => e; e.message; end;";
        run_test(&format!("{msg} def m(x:, y: 10) = [x, y]; msg {{ m(y: 1) }}"));
        run_test(&format!("{msg} def m(x:, y:) = [x, y]; msg {{ m() }}"));
        run_test(&format!("{msg} def m(x:, **r) = [x, r]; msg {{ m(a: 1) }}"));
        run_test(&format!("{msg} def m(x:) = x; msg {{ m(**{{}}) }}"));
        // A hash splat *can* supply the required keyword.
        run_test(&format!("{msg} def m(x:) = x; h = {{x: 5}}; [msg {{ m(**h) }}, m(**h)]"));
        // Positional arity errors win and mention the required keywords.
        run_test(&format!("{msg} def m(a, x:) = [a, x]; msg {{ m() }}"));
        run_test(&format!("{msg} msg {{ lambda {{ |a, x:, y:| }}.call }}"));
        // Native forwarding (Class#new), send, Method#call, procs,
        // blocks, and define_method all take the invoker/blocks paths.
        run_test(&format!(
            "{msg} class KwOnly; def initialize(x:, y: 10) = @x = x; end; msg {{ KwOnly.new(y: 1) }}"
        ));
        run_test(&format!("{msg} def m(x:) = x; msg {{ send(:m) }}"));
        run_test(&format!("{msg} def m(x:) = x; msg {{ method(:m).call }}"));
        run_test(&format!("{msg} msg {{ proc {{ |x:| x }}.call }}"));
        run_test(&format!("{msg} msg {{ [1].each {{ |x:| x }} }}"));
        run_test(&format!(
            "{msg} define_method(:dm) {{ |x:| x }}; msg {{ dm }}"
        ));
        run_test(&format!(
            "{msg} def m(x:, y: 10) = [x, y]; def fw(...) = m(...); [msg {{ fw(y: 2) }}, fw(x: 9)]"
        ));
        // Optional-only keywords still default without error.
        run_test("def m(y: 10) = y; [m, m(y: 1)]");
    }

    #[test]
    fn kwarg_nonsymbol_key_no_panic() {
        // A non-Symbol key passed where keyword params are expected
        // (no **rest) is an "unknown keyword" reported via inspect;
        // previously `as_symbol().unwrap()` aborted the process.
        run_test_error(r#"def m(a:); a; end; m("a"=>1)"#);
        run_test_error(r#"def m(a:); end; m(:a=>1, "b"=>2)"#);
        run_test_error(r#"def m(a:); end; m(:a=>1, :c=>2)"#);
        // **rest accepts non-Symbol keys verbatim.
        run_test(r#"def m(**k); k; end; m("a"=>1, :b=>2)"#);
        run_test(r#"def m(a:); a; end; m(a: 5)"#);
    }
}
#[cfg(test)]
mod fast_yield_tests {
    use crate::tests::*;

    #[test]
    fn simple_yield_argument_shapes() {
        // The simple-yield direct-copy path (jit_handle_arguments_no_
        // block_for_yield) must agree with the generic path on every
        // block binding rule. Each case iterates enough for the JIT to
        // compile the yielding loop, and run_test compares the final
        // values against CRuby.
        run_tests(&[
            // exact arity — the direct-copy fast path
            r#"def a; s = 0; 200.times { |i| yield i }; s; end
               acc = []; a { |x| acc << x }; [acc.size, acc.first, acc.last]"#,
            // fewer args than params: nil-fill (loose block binding)
            r#"acc = nil; def b; 100.times { yield 7 }; end
               b { |x, y| acc = [x, y] }; acc"#,
            // more args than params: extras dropped
            r#"acc = nil; def c; 100.times { yield 1, 2, 3 }; end
               c { |x, y| acc = [x, y] }; acc"#,
            // single-Array auto-splat into a multi-param block
            r#"acc = nil; def d; 100.times { yield [4, 5] }; end
               d { |x, y| acc = [x, y] }; acc"#,
            // single-param block keeps a passed Array whole
            r#"acc = nil; def e; 100.times { yield [4, 5] }; end
               e { |x| acc = x }; acc"#,
            // optional / rest / keyword blocks stay on the flexible path
            r#"acc = nil; def f; 100.times { yield 1 }; end
               f { |x, y = 9| acc = [x, y] }; acc"#,
            r#"acc = nil; def g; 100.times { yield 1, 2, 3 }; end
               g { |x, *r| acc = [x, r] }; acc"#,
            r#"acc = nil; def h; 100.times { yield 1 }; end
               h { |x, k: 5| acc = [x, k] }; acc"#,
            // zero-arg yield into a param-less block
            r#"n = 0; def z; 300.times { yield }; end
               z { n += 1 }; n"#,
        ]);
    }
}
