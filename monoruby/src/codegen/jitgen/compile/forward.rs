//! Forwarding builtins: a builtin written in Ruby whose body, for the call
//! site at hand, only hands the call on to its native half.
//!
//! Many methods of `builtins/*.rb` are written in Ruby for the sake of one
//! shape — the one that yields — and pass every other shape to a native:
//!
//! ```ruby
//! def find_index(item = (no_item = true; nil))
//!   unless no_item
//!     __warn_caller "warning: given block not used" if block_given?
//!     return __index_eq(item)
//!   end
//!   ...
//! ```
//!
//! `a.index(x)` then runs the frame of `find_index` only to make one call
//! in it. Neither inlining removes that frame: the body as a whole is far
//! past the frameless budget, and even a body of one line would keep it,
//! because a frameless body may only call *leaf* natives and `__index_eq`
//! calls `==` (see `frameless_call`). The frame is 40 to 100 instructions
//! on top of a native call of 200 to 700 (issue #2618).
//!
//! Which optional parameters a call site passes and whether it passes a
//! block are known when the site is compiled, so the path the call takes
//! through the prologue of such a method is too. [`JitContext::forward_target`]
//! walks that path; when it does nothing but call a method on `self` with
//! the site's own arguments, in order, and return what that returns, the
//! site is compiled as a call of that method.
//!
//! ## What makes this unobservable
//!
//! - Only a native declared as the native half of this very method takes
//!   part (`BuiltinDef::serves`, `Store::native_serves`): backtraces show
//!   such a native under the method's name (`Array#sum`, not
//!   `Array#__sum`) when it is called from outside `builtins/`, and no
//!   frame for it when it is called from the Ruby body, so both shapes read
//!   `in 'Array#sum'` at the caller's line.
//! - Only a method of `builtins/*.rb` is replaced, at a call site outside
//!   `builtins/`. Its frame is the one a C function has in CRuby.
//! - The instructions the walk steps over have no effect: moves, immediate
//!   literals, branches on values the site fixes, `block_given?`.
//! - Tracing runs no compiled code, so a TracePoint sees the Ruby method.
//!
//! The unit records three resolutions for the class-version repair: the
//! site's own name to the builtin, `block_given?` to `Kernel`'s when the
//! walk folded it, and the forwarded name to the native.

use super::*;

/// What a slot holds on the one path a call site takes through its callee.
#[derive(Clone, Copy, PartialEq)]
enum Held {
    /// Not followed.
    Unknown,
    /// An optional parameter the site does not pass, before its default
    /// expression has run.
    Missing,
    /// The site's *n*th positional argument.
    Arg(usize),
    /// An immediate.
    Const(Value),
}

/// The walk gives up past this many instructions. The prologues it is for
/// take about twenty.
const FORWARD_WALK_LIMIT: usize = 64;

impl<'a> JitContext<'a> {
    ///
    /// Does the builtin *func_id*, called from *callid* with a receiver of
    /// *recv_class*, only forward the call to its native half? Then the
    /// name it calls the native by, the native and its visibility.
    ///
    /// Pushes the `block_given?` resolution the answer relied on.
    ///
    pub(super) fn forward_target(
        &mut self,
        recv_class: CachedClass,
        func_id: FuncId,
        callid: CallSiteId,
    ) -> Option<(IdentId, FuncId, Visibility)> {
        let store = self.store;
        let iseq_id = store[func_id].is_iseq()?;
        if !store[func_id].meta().is_internal_builtin() {
            return None;
        }
        // The receiver's class has to be *proven* for the native looked up
        // below to be this receiver's, and a site the VM has seen take a
        // second receiver class keeps the path that serves them all (the
        // class-set guard): see the same tests on the `send` rewrite.
        if self.in_set_guarded_arm()
            || store[callid].pmc.is_polymorphic()
            || !self.refinements().is_empty()
        {
            return None;
        }
        let (name, block_given) = forward_walk(store, func_id, iseq_id, callid, |name| {
            self.jit_check_method(recv_class, name)
        })?;
        let (target, visibility) = self.jit_check_method(recv_class, name)?;
        if store.native_serves(target) != store[func_id].name()
            // Called from builtins/*.rb the native has no frame in a
            // backtrace (`builtins::kernel::push_builtin_trace`), and the
            // method's own would go missing with it.
            || crate::globals::is_builtins_path(&self.iseq().sourceinfo.path)
        {
            return None;
        }
        if let Some((called, fid, visibility)) = block_given {
            let name = Some(called);
            self.deps.inline_method_cache.push(InlineCacheEntry {
                recv_class,
                name,
                refinements: self.refinements(),
                func_id: Some(fid),
                super_of: self.super_of(name),
                visibility: Some(visibility),
                caller: Some(self.self_class()),
            });
        }
        Some((name, target, visibility))
    }
}

///
/// Walk the method *iseq_id* along the path the call site *callid* takes
/// into it. If that path ends in `return m(a0, .., an)` — `m` called on
/// `self`, the arguments being the site's own in order — the name `m`, and
/// the `Kernel#block_given?` the walk folded on the way, if any, with the
/// name it was called by (`builtins/*.rb` goes by `__block_given?`).
///
/// *resolve* answers what a name called on `self` resolves to.
///
fn forward_walk(
    store: &Store,
    func_id: FuncId,
    iseq_id: ISeqId,
    callid: CallSiteId,
    resolve: impl Fn(IdentId) -> Option<(FuncId, Visibility)>,
) -> Option<(IdentId, Option<(IdentId, FuncId, Visibility)>)> {
    let iseq = &store[iseq_id];
    let func = &store[func_id];
    let cs = &store[callid];
    // The parameters the walk models are required and optional positionals:
    // anything else binds through code of its own. The site passes
    // positionals only, as many as the method takes.
    if iseq.outer.is_some()
        || iseq.block_param().is_some()
        || func.post_num() != 0
        || func.is_rest()
        || func.kw_rest().is_some()
        || !func.kw_names().is_empty()
        || !cs.is_simple()
        || cs.block_arg.is_some()
        || cs.forwarding
        || !(func.req_num()..=func.reqopt_num()).contains(&cs.pos_num)
    {
        return None;
    }
    let given = cs.block_fid.is_some();
    let len = iseq.bytecode().len();
    // Locals start out nil (`InitMethod`); a temporary is written before
    // it is read.
    let mut held = vec![Held::Const(Value::nil()); iseq.total_reg_num()];
    held[0] = Held::Unknown;
    for i in 0..func.reqopt_num() {
        *held.get_mut(1 + i)? = if i < cs.pos_num {
            Held::Arg(i)
        } else {
            Held::Missing
        };
    }
    let slot = |s: SlotId| s.0 as usize;
    let truthy = |v: Value| !(v.is_nil() || v == Value::bool(false));
    let jump = |from: usize, disp: i32| (from as i64 + 1 + disp as i64) as usize;
    let mut block_given = None;
    let mut i = 0usize;
    let mut steps = 0;
    while i < len && steps < FORWARD_WALK_LIMIT {
        steps += 1;
        match TraceIr::from_pc(iseq.get_pc(BcIndex::from(i)), store) {
            TraceIr::InitMethod(..) | TraceIr::InlineCache => i += 1,
            TraceIr::Br(disp) => i = jump(i, disp),
            // The default expression of an optional parameter runs when
            // the site does not pass it.
            TraceIr::CheckLocal(local, disp) => {
                i = if *held.get(slot(local))? == Held::Missing {
                    i + 1
                } else {
                    jump(i, disp)
                }
            }
            TraceIr::Literal(dst, v) | TraceIr::FrozenLiteral(dst, v) => {
                *held.get_mut(slot(dst))? = if v.is_packed_value() {
                    Held::Const(v)
                } else {
                    Held::Unknown
                };
                i += 1;
            }
            TraceIr::Mov(dst, src) => {
                let v = *held.get(slot(src))?;
                *held.get_mut(slot(dst))? = v;
                i += 1;
            }
            TraceIr::CondBr(cond, disp, _, kind) => {
                let Held::Const(v) = *held.get(slot(cond))? else {
                    return None;
                };
                let taken = match kind {
                    BrKind::BrIf => truthy(v),
                    BrKind::BrIfNot => !truthy(v),
                };
                i = if taken { jump(i, disp) } else { i + 1 };
            }
            TraceIr::MethodCall { callid: inner, .. } => {
                let inner = &store[inner];
                if !inner.recv.is_self() || !inner.is_simple() || inner.block_fid.is_some() {
                    return None;
                }
                let name = inner.name?;
                if inner.pos_num == 0
                    && let Some((fid, visibility)) = resolve(name)
                    && store.is_kernel_block_given(fid)
                {
                    block_given = Some((name, fid, visibility));
                    if let Some(dst) = inner.dst {
                        *held.get_mut(slot(dst))? = Held::Const(Value::bool(given));
                    }
                    i += 1;
                    continue;
                }
                // The call the method hands this one on to? It takes the
                // site's arguments and nothing else, and no block: the
                // site's own would be lost.
                if given || inner.pos_num != cs.pos_num {
                    return None;
                }
                for n in 0..inner.pos_num {
                    if *held.get(slot(inner.args + n))? != Held::Arg(n) {
                        return None;
                    }
                }
                return returns_result(store, iseq, i + 1, inner.dst?)
                    .then_some((name, block_given));
            }
            _ => return None,
        }
    }
    None
}

/// Does the code at *i* only carry the value in *res* to a `ret`?
fn returns_result(store: &Store, iseq: &ISeqInfo, mut i: usize, mut res: SlotId) -> bool {
    let len = iseq.bytecode().len();
    let mut steps = 0;
    while i < len && steps < 16 {
        steps += 1;
        match TraceIr::from_pc(iseq.get_pc(BcIndex::from(i)), store) {
            TraceIr::InlineCache => i += 1,
            TraceIr::Br(disp) => i = (i as i64 + 1 + disp as i64) as usize,
            TraceIr::Mov(dst, src) if src == res => {
                res = dst;
                i += 1;
            }
            TraceIr::Ret(r) => return r == res,
            _ => return false,
        }
    }
    false
}
