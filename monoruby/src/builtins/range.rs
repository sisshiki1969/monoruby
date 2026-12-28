use super::*;
use jitgen::{AbstractState, JitContext};
use num::BigInt;

//
// Range class
//

pub(super) fn init(globals: &mut Globals) {
    globals.define_builtin_class_under_obj("Range", RANGE_CLASS, ObjTy::RANGE);
    // No class-level `new` here: `Range.new` resolves to the generic
    // `Class#new` (builtins/class.rb) — allocate via `range_alloc_func`,
    // then dispatch `#initialize`. Routing through the one true dispatch
    // path keeps subclass-overridden `initialize` (positional *and*
    // keyword arguments) working; the old direct `Range.new` builtin
    // flattened subclass keywords into the third positional slot, where
    // they were silently taken as the `exclude_end` flag.
    globals.store[RANGE_CLASS].set_alloc_func(range_alloc_func);
    globals.define_builtin(
        RANGE_CLASS,
        builtin_sig("initialize", RANGE_INITIALIZE_SIG).private(),
    );
    let init_copy_fid = globals.define_builtin(
        RANGE_CLASS,
        builtin_sig("initialize_copy", RANGE_INITIALIZE_COPY_SIG).private(),
    );
    globals.store.add_replacing_initialize_copy(init_copy_fid);
    let begin_fid = globals.define_builtin(
        RANGE_CLASS,
        builtin("begin", begin, 0).inline(inline_gen2!(range_begin)),
    );
    // `first` / `last` are Ruby (builtins/range.rb), which answer an
    // endpoint without a call; `first(n)` comes here.
    globals.define_builtin(RANGE_CLASS, builtin_sig("__first", FIRST_SIG).private());
    let end_fid = globals.define_builtin(
        RANGE_CLASS,
        builtin("end", end, 0).inline(inline_gen2!(range_end)),
    );
    let exclude_end_fid = globals.define_builtin(
        RANGE_CLASS,
        builtin("exclude_end?", exclude_end, 0).inline(inline_gen2!(range_exclude_end)),
    );
    // `RANGE_BEG`, `RANGE_END` and `RANGE_EXCL` for builtins/range.rb.
    // Public, since it asks them of other Ranges as well.
    for (name, fid) in [
        ("__begin", begin_fid),
        ("__end", end_fid),
        ("__exclude_end?", exclude_end_fid),
    ] {
        globals.add_method(RANGE_CLASS, IdentId::get_id(name), fid, Visibility::Public);
    }
    globals.define_builtin_func(RANGE_CLASS, "each", each, 0);
    //globals.define_builtin_func(RANGE_CLASS, "reject", reject, 0);
    globals.define_builtin(
        RANGE_CLASS,
        builtin_sig("include?", INCLUDE__SIG).aliases(&["member?"]),
    );
    globals.define_builtin(RANGE_CLASS, builtin_sig("__cover_num_q", COVER_NUM_Q_SIG));
    globals.define_builtin(
        RANGE_CLASS,
        builtin_sig("__str_include_char_q", STR_INCLUDE_CHAR_Q_SIG),
    );
    globals.define_builtin(RANGE_CLASS, builtin_sig("===", TEQ_SIG));
    // Fast paths kept reachable from the Ruby-level map / flat_map
    // (builtins/range.rb), which add the blockless Enumerator and the
    // non-Integer walk. Each answers `nil` when its fast path does not
    // apply, and the Ruby side falls through to `Enumerable`.
    globals.define_builtin(
        RANGE_CLASS,
        builtin("__builtin_each_q", builtin_each_q, 0)
            .private()
            .inline(inline_gen2!(range_builtin_each_q)),
    );
    globals.define_builtin_func(RANGE_CLASS, "__builtin_map", map, 0);
    globals.define_builtin_func(RANGE_CLASS, "__builtin_flat_map", flat_map, 0);
    globals.define_builtin(RANGE_CLASS, builtin("entries", toa, 0).aliases(&["to_a"]));
    // The Float half of `Range#size` (builtins/range.rb).
    globals.define_builtin(
        RANGE_CLASS,
        builtin("__float_size", float_size, 0).private(),
    );
    globals.define_builtin_func(RANGE_CLASS, "min", min, 0);
    globals.define_builtin_func(RANGE_CLASS, "max", max, 0);
    // Fast paths kept reachable from the Ruby-level min/max overrides
    // (builtins/range.rb), which add the `min(n)` / `max(n)` forms.
    globals.define_builtin_func(RANGE_CLASS, "__builtin_min", min, 0);
    globals.define_builtin_func(RANGE_CLASS, "__builtin_max", max, 0);
    // Reached from `Range#sum` (builtins/range.rb), which owns the
    // block / fallback decision.
    globals.define_builtin(RANGE_CLASS, builtin_sig("__builtin_sum", INT_SUM_SIG));
    // Reached from `Range#minmax` (builtins/range.rb), which hands a call
    // with a block to `Enumerable`.
    globals.define_builtin_func(RANGE_CLASS, "__builtin_minmax", minmax, 0);
    globals.define_builtin_func(RANGE_CLASS, "inspect", inspect, 0);
    globals.define_builtin_func(RANGE_CLASS, "to_s", to_s, 0);
}

///
/// The receiver escape summaries of `Range`'s methods, for the escape
/// analysis (`doc/escape_analysis.md`): a Range is immutable, so a method
/// of its own that returns neither `self` nor an object holding it
/// (`each`, `step`, `%` do) is transparent, and the ones below are
/// answered from the endpoints in place. Run once startup.rb has loaded
/// builtins/range.rb, which defines most of them (over the builtins
/// here), so the summaries land on the resolved methods.
///
pub(crate) fn init_recv_escape_ruby(globals: &mut Globals) {
    use crate::executor::inline::{ElementsOp, RecvEscape};
    let table: &[(&str, RecvEscape)] = &[
        ("include?", RecvEscape::elements(ElementsOp::RangeCover)),
        ("member?", RecvEscape::elements(ElementsOp::RangeCover)),
        ("cover?", RecvEscape::elements(ElementsOp::RangeCover)),
        ("===", RecvEscape::elements(ElementsOp::RangeCover)),
        ("size", RecvEscape::elements(ElementsOp::RangeSize)),
        ("count", RecvEscape::elements(ElementsOp::RangeCount)),
        ("sum", RecvEscape::elements(ElementsOp::RangeSum)),
        ("min", RecvEscape::elements(ElementsOp::Min)),
        ("max", RecvEscape::elements(ElementsOp::Max)),
        ("first", RecvEscape::elements(ElementsOp::First)),
        ("last", RecvEscape::elements(ElementsOp::Last)),
        ("begin", RecvEscape::elements(ElementsOp::RangeBegin)),
        ("end", RecvEscape::elements(ElementsOp::RangeEndpoint)),
        ("exclude_end?", RecvEscape::elements(ElementsOp::RangeExcludeEnd)),
        ("to_a", RecvEscape::transparent()),
        ("entries", RecvEscape::transparent()),
        ("==", RecvEscape::transparent()),
        ("eql?", RecvEscape::transparent()),
        ("hash", RecvEscape::transparent()),
        ("map", RecvEscape::transparent()),
        ("collect", RecvEscape::transparent()),
        ("flat_map", RecvEscape::transparent()),
        ("collect_concat", RecvEscape::transparent()),
        ("reject", RecvEscape::transparent()),
        ("minmax", RecvEscape::transparent()),
        ("to_set", RecvEscape::transparent()),
        ("overlap?", RecvEscape::transparent()),
        ("bsearch", RecvEscape::transparent()),
        ("all?", RecvEscape::transparent()),
    ];
    for (name, info) in table {
        let fid = globals
            .store
            .check_method_for_class(RANGE_CLASS, IdentId::get_id(name))
            .and_then(|e| e.func_id())
            .unwrap_or_else(|| panic!("Range#{name} is not defined"));
        globals.store.set_recv_escape(fid, *info);
    }
}

///
/// ### Range#initialize
///
/// - initialize(first, last, exclude_end = false) -> self
///
/// Private hook called by `Class#new`. Explicit `Range.new` is strict:
/// CRuby probes `first <=> last` once, propagates any raised exception,
/// and turns a `nil` result into `ArgumentError`. Range *literals* are
/// more lax (see `gen_range`) so monoruby's incomplete user-type
/// comparators don't reject hand-written ranges. Per CRuby, a second
/// `initialize` raises (FrozenError on a frozen direct instance,
/// NameError otherwise), and direct `Range` instances come out frozen
/// while subclass instances stay mutable.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Range/s/new.html]
#[monoruby_builtin]
fn range_initialize(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    start: Value,
    end: Value,
    arg2: Option<Value>,
) -> Result<Value> {
    let mut self_ = lfp.self_val();
    if self_.as_range().is_initialized() {
        self_.ensure_not_frozen(&globals.store)?;
        return Err(MonorubyErr::nameerr("'initialize' called twice"));
    }
    let exclude_end = arg2.map(|v| v.as_bool()).unwrap_or(false);
    if !start.is_nil() && !end.is_nil() {
        let cmp = vm.compare_values_inner(globals, start, end)?;
        if cmp.is_none() {
            return Err(MonorubyErr::argumenterr("bad value for range"));
        }
    }
    self_.as_range_mut().initialize(start, end, exclude_end);
    self_.write_barrier(start);
    self_.write_barrier(end);
    if self_.class() == RANGE_CLASS {
        // CRuby freezes direct Range instances (literal, Range.new,
        // allocate+initialize); subclass instances stay unfrozen.
        self_.set_frozen();
    }
    Ok(self_)
}

///
/// ### Range#initialize_copy
///
/// - initialize_copy(orig) -> self
///
/// What fills a copy: `dup` / `clone` hand the copy hooks an
/// uninitialized range (`kernel::blank_before_copy_hooks`). As
/// `initialize`, it fills a range once (CRuby's `range_modify`, ahead of
/// the checks on *orig*), and it leaves the range unfrozen.
#[monoruby_builtin]
fn range_initialize_copy(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    orig: Value,
) -> Result<Value> {
    let mut self_ = lfp.self_val();
    self_.ensure_not_frozen(&globals.store)?;
    if self_.as_range().is_initialized() {
        return Err(MonorubyErr::nameerr("'initialize' called twice"));
    }
    if self_.id() == orig.id() {
        return Ok(self_);
    }
    let from = match orig.is_range() {
        Some(from) if self_.real_class(globals).id() == orig.real_class(globals).id() => {
            from.clone()
        }
        _ => {
            return Err(MonorubyErr::typeerr(
                "initialize_copy should take same class object",
            ));
        }
    };
    self_.write_barrier(from.start());
    self_.write_barrier(from.end());
    *self_.as_range_mut() = from;
    Ok(self_)
}

/// Allocator for `Range` and its subclasses. The result is uninitialized,
/// so that `Range#initialize` can reject a second call.
pub(crate) extern "C" fn range_alloc_func(class_id: ClassId, _: &mut Globals) -> Value {
    Value::range_uninit_with_class(class_id)
}

///
/// ### Range#begin
///
/// - begin -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Range/i/begin.html]
#[monoruby_builtin]
fn begin(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(lfp.self_val().as_range().start())
}

fn range_begin(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() {
        return false;
    }
    let dst = callsite.dst;
    if let Some(range) = state.is_range_literal(callsite.recv) {
        if let Some(start) = range.start().is_immediate() {
            state.def_C(dst, start);
            return true;
        }
    }
    state.load(ir, callsite.recv, GP::Rdi);
    ir.load_field_to_reg(GP::Rax, GP::Rdi, crate::rvalue::RANGE_START_OFFSET as i32);

    state.def_reg2acc(ir, GP::Rax, dst);
    true
}

///
/// Range#end
///
/// - end -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Range/i/end.html]
#[monoruby_builtin]
fn end(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(lfp.self_val().as_range().end())
}

fn range_end(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() {
        return false;
    }
    let dst = callsite.dst;
    if let Some(range) = state.is_range_literal(callsite.recv) {
        if let Some(end) = range.end().is_immediate() {
            state.def_C(dst, end);
            return true;
        }
    }
    state.load(ir, callsite.recv, GP::Rdi);
    ir.load_field_to_reg(GP::Rax, GP::Rdi, crate::rvalue::RANGE_END_OFFSET as i32);

    state.def_reg2acc(ir, GP::Rax, dst);
    true
}

///
/// `Range#__first(n, builtin_each)` (internal): the `first(n)` form of
/// `Range#first` (builtins/range.rb), which has refused a beginless
/// Range already and says whether `each` is the builtin one.
///
#[monoruby_builtin]
fn first(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    builtin_each: Value,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let range = self_.as_range();
    let n = arg0.num2long(vm, globals)?;
    if n < 0 {
        return Err(MonorubyErr::argumenterr(
            "negative array size (or size too big)",
        ));
    }
    // `rb_ary_new2(n)`: longer than ARY_MAX_SIZE is refused.
    if n > i64::MAX / 8 {
        return Err(MonorubyErr::argumenterr("array size too big"));
    }
    let n = n as usize;
    // … and one the allocator refuses is a NoMemoryError.
    if n > 0x0fff_ffff && !crate::builtins::kernel::array_capa_available(n) {
        return Err(crate::builtins::string::no_memory_error(vm, globals));
    }
    // `range_first` walks `each`, which a program may have redefined
    // or a subclass overridden: *builtin_each* is `__builtin_each_q`.
    if builtin_each.as_bool()
        && let Some((start, end)) = range.try_fixnum()
    {
        let vec: Vec<Value> = (start..end).take(n).map(Value::integer).collect();
        return Ok(Value::array_from_vec(vec));
    }
    // Anything the Integer..Integer fast path cannot index — an
    // endless or `Float::INFINITY`-ended range, a String range —
    // walks `#each` and stops after `n`, exactly as CRuby's
    // `range_first` does. `__range_first_by_each` lives in
    // `builtins/range.rb`.
    vm.invoke_method_inner(
        globals,
        IdentId::get_id("__range_first_by_each"),
        self_,
        &[Value::integer(n as i64)],
        None,
        None,
    )
}

/// Range#exclude_end?
/// - exclude_end? -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Range/i/exclude_end=3f.html]
#[monoruby_builtin]
fn exclude_end(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(Value::bool(lfp.self_val().as_range().exclude_end()))
}

fn range_exclude_end(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() {
        return false;
    }
    let dst = callsite.dst;
    if let Some(range) = state.is_range_literal(callsite.recv) {
        let exclude_end = range.exclude_end();
        state.def_C(dst, Immediate::bool(exclude_end));
        return true;
    }
    state.load(ir, callsite.recv, GP::Rdi);
    // Pure-LIR bool-field read (no arch-specific closure): load the 32-bit
    // exclude-end flag from `[Rdi + off]` and convert it to a Ruby bool Value.
    ir.bool_field_to_reg(GP::Rax, GP::Rdi, crate::rvalue::RANGE_EXCLUDE_END_OFFSET as i32);
    state.def_reg2acc(ir, GP::Rax, dst);
    true
}

///
/// ### Range#each
///
/// - each {|item| .... } -> self
/// - [NOT SUPPORTED] each -> Enumerator
///
/// [https://docs.ruby-lang.org/ja/latest/method/Range/i/each.html]
#[monoruby_builtin]
fn each(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let bh = lfp.expect_block()?;
    let self_ = lfp.self_val();
    let range = self_.as_range();
    if let Some((start, end)) = range.try_fixnum() {
        let iter = (start..end).map(Value::integer);
        vm.invoke_block_iter1(globals, bh, iter)?;
        Ok(self_)
    } else {
        Err(MonorubyErr::runtimeerr("not supported"))
    }
}

/*
///
/// ### Enumerable#reject
///
/// - reject {|item| ... } -> [object]
/// - reject -> Enumerator
///
/// [https://docs.ruby-lang.org/ja/latest/method/Enumerable/i/reject.html]
#[monoruby_builtin]
fn reject(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let range = self_.as_range();
    if let Some(bh) = lfp.block() {
        let data = vm.get_block_data(globals, bh)?;
        let mut res = vec![];
        let mut elem = range.start;
        let end = range.end;
        while !vm
            .invoke_method_inner(globals, IdentId::_EQ, elem, &[end], None)?
            .as_bool()
        {
            if !vm.invoke_block(globals, &data, &[elem])?.as_bool() {
                res.push(elem);
            };
            elem = vm.invoke_method_inner(globals, IdentId::get_id("succ"), elem, &[], None)?;
        }
        Ok(Value::array_from_vec(res))
    } else {
        vm.generate_enumerator(IdentId::get_id("reject"), lfp.self_val(), vec![])
    }
}*/

/// Shared implementation of the Range cover/include logic.
///
/// Mirrors CRuby's `range_include_internal`:
/// - Numeric endpoints (Fixnum, Float, BigInt) and nil-bounded numeric ranges
///   are handled with comparison-based cover check (r_cover_p equivalent).
/// - Both-nil ranges return `true` for numeric values.
/// - String ranges use lexicographic comparison.
/// - Beginless/endless ranges with non-numeric, non-nil endpoints raise TypeError.
/// - All other combinations return `false`.
pub(crate) fn range_include_impl(start: Value, end: Value, val: Value, excl: bool) -> Result<bool> {
    /// Convert a Value to f64 if it is numeric; return None otherwise.
    #[inline]
    fn to_f64(v: Value) -> Option<f64> {
        match v.unpack() {
            RV::Fixnum(n) => Some(n as f64),
            RV::Float(f) => Some(f),
            RV::BigInt(b) => b.to_f64(),
            _ => None,
        }
    }

    /// Check `lower <= val` (or lower is None ≡ -∞).
    #[inline]
    fn above(lower: Option<f64>, val: f64) -> bool {
        lower.map_or(true, |lo| lo <= val)
    }

    /// Check `val <= upper` (or upper is None ≡ +∞), respecting exclusivity.
    #[inline]
    fn below(val: f64, upper: Option<f64>, excl: bool) -> bool {
        upper.map_or(true, |hi| if excl { val < hi } else { val <= hi })
    }

    match (start.unpack(), end.unpack()) {
        // ── Both endpoints are Fixnum ───────────────────────────────────────
        (RV::Fixnum(s), RV::Fixnum(e)) => Ok(match val.unpack() {
            RV::Fixnum(v) => s <= v && if excl { v < e } else { v <= e },
            RV::BigInt(v) => {
                let s = num::BigInt::from(s);
                let e = num::BigInt::from(e);
                &s <= v && if excl { v < &e } else { v <= &e }
            }
            RV::Float(v) => above(Some(s as f64), v) && below(v, Some(e as f64), excl),
            _ => false,
        }),
        (RV::BigInt(s), RV::Fixnum(e)) => Ok(match val.unpack() {
            RV::Fixnum(v) => {
                let e = num::BigInt::from(e);
                let v = num::BigInt::from(v);
                s <= &v && if excl { v < e } else { v <= e }
            }
            RV::BigInt(v) => {
                let e = num::BigInt::from(e);
                &s <= &v && if excl { v < &e } else { v <= &e }
            }
            RV::Float(v) => {
                let s = s.to_f64().unwrap();
                let e = e as f64;
                above(Some(s), v) && below(v, Some(e), excl)
            }
            _ => false,
        }),
        (RV::Fixnum(s), RV::BigInt(e)) => Ok(match val.unpack() {
            RV::Fixnum(v) => {
                let s = num::BigInt::from(s);
                let v = num::BigInt::from(v);
                s <= v && if excl { &v < e } else { &v <= e }
            }
            RV::BigInt(v) => {
                let s = num::BigInt::from(s);
                &s <= v && if excl { v < &e } else { v <= &e }
            }
            RV::Float(v) => {
                let s = s as f64;
                let e = e.to_f64().unwrap();
                above(Some(s), v) && below(v, Some(e), excl)
            }
            _ => false,
        }),
        (RV::BigInt(s), RV::BigInt(e)) => Ok(match val.unpack() {
            RV::Fixnum(v) => {
                let v = num::BigInt::from(v);
                s <= &v && if excl { &v < e } else { &v <= e }
            }
            RV::BigInt(v) => s <= &v && if excl { v < e } else { v <= e },
            RV::Float(v) => {
                let s = s.to_f64().unwrap();
                let e = e.to_f64().unwrap();
                above(Some(s), v) && below(v, Some(e), excl)
            }
            _ => false,
        }),

        // ── Both endpoints are Float ────────────────────────────────────────
        (RV::Float(s), RV::Float(e)) => {
            let Some(v) = to_f64(val) else {
                return Ok(false);
            };
            Ok(above(Some(s), v) && below(v, Some(e), excl))
        }

        // ── Mixed Fixnum / Float ────────────────────────────────────────────
        (RV::Fixnum(s), RV::Float(e)) => {
            let Some(v) = to_f64(val) else {
                return Ok(false);
            };
            Ok(above(Some(s as f64), v) && below(v, Some(e), excl))
        }
        (RV::BigInt(s), RV::Float(e)) => {
            let Some(v) = to_f64(val) else {
                return Ok(false);
            };
            Ok(above(Some(s.to_f64().unwrap()), v) && below(v, Some(e), excl))
        }
        (RV::Float(s), RV::Fixnum(e)) => {
            let Some(v) = to_f64(val) else {
                return Ok(false);
            };
            Ok(above(Some(s), v) && below(v, Some(e as f64), excl))
        }
        (RV::Float(s), RV::BigInt(e)) => {
            let Some(v) = to_f64(val) else {
                return Ok(false);
            };
            Ok(above(Some(s), v) && below(v, Some(e.to_f64().unwrap()), excl))
        }

        // ── Beginless numeric (nil..end) ────────────────────────────────────
        (RV::Nil, RV::Fixnum(e)) => {
            let Some(v) = to_f64(val) else {
                return Ok(false);
            };
            Ok(below(v, Some(e as f64), excl))
        }
        (RV::Nil, RV::BigInt(e)) => {
            let Some(v) = to_f64(val) else {
                return Ok(false);
            };
            Ok(below(v, Some(e.to_f64().unwrap()), excl))
        }
        (RV::Nil, RV::Float(e)) => {
            let Some(v) = to_f64(val) else {
                return Ok(false);
            };
            Ok(below(v, Some(e), excl))
        }

        // ── Endless numeric (beg..nil) ──────────────────────────────────────
        (RV::Fixnum(s), RV::Nil) => {
            let Some(v) = to_f64(val) else {
                return Ok(false);
            };
            Ok(above(Some(s as f64), v))
        }
        (RV::BigInt(s), RV::Nil) => {
            let Some(v) = to_f64(val) else {
                return Ok(false);
            };
            Ok(above(Some(s.to_f64().unwrap()), v))
        }
        (RV::Float(s), RV::Nil) => {
            let Some(v) = to_f64(val) else {
                return Ok(false);
            };
            Ok(above(Some(s), v))
        }

        // ── Both nil (beginless-endless range) ──────────────────────────────
        // linear objects (Fixnum, Float, BigInt) are always included.
        (RV::Nil, RV::Nil) if val.is_linear() => Ok(true),

        // ── Both endpoints are String ────────────────────────────────────────
        // Use lexicographic comparison (matches CRuby for single-char strings;
        // for multi-byte strings this is equivalent to Range#cover?).
        (RV::String(s), RV::String(e)) => Ok(match val.unpack() {
            RV::String(v) => s <= v && if excl { v < e } else { v <= e },
            _ => false,
        }),

        // ── Beginless/endless with non-numeric, non-nil endpoint ────────────
        // CRuby raises TypeError here.
        (RV::Nil, _) | (_, RV::Nil) => Err(MonorubyErr::typeerr(
            "cannot determine inclusion in beginless/endless ranges",
        )),

        // ── All other types ─────────────────────────────────────────────────
        // CRuby falls through to Enumerable#include? (iterates the range).
        // We return false as a conservative fallback.
        _ => Ok(false),
    }
}

///
/// ### Range#include?
///
/// - include?(obj) -> bool
/// - member?(obj) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Range/i/include=3f.html]
///
/// The numeric case of `Range#cover?` / `#include?` / `#===`, answered
/// in Rust.
///
/// Those three are written in Ruby (`builtins/range.rb`) because their
/// general semantics need `succ` iteration, `to_str` coercion and `<=>`
/// on arbitrary objects. The numeric case is none of that — two
/// comparisons — but it was reaching that answer through `include?`,
/// four `is_a?` tests, `cover?`, and `__cover_val_q`'s two
/// `Integer#<=>` calls: about ten dispatches for what a bounds check
/// should cost. `(0...n).include?(i)` is the ordinary way to write one
/// (it is 31 % of ruby-bench's `lee`), so it gets the short path.
///
/// Returns `nil` — not `false` — when the shape is anything else, so
/// the Ruby side falls through to the general implementation. That is
/// every non-numeric endpoint or argument, and a redefined `<=>` on
/// Integer or Float, which the general path honours and this one
/// cannot.
///
#[monoruby_builtin]
fn cover_num_q(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    fn is_num(v: Value) -> bool {
        matches!(v.unpack(), RV::Fixnum(_) | RV::Float(_) | RV::BigInt(_))
    }
    use crate::executor::op::cmp_redefined;
    let self_ = lfp.self_val();
    let range = self_.as_range();
    let (start, end, val) = (range.start(), range.end(), arg0);
    if !is_num(val)
        || !(start.is_nil() || is_num(start))
        || !(end.is_nil() || is_num(end))
        || cmp_redefined(globals, INTEGER_CLASS)
        || cmp_redefined(globals, FLOAT_CLASS)
    {
        return Ok(Value::nil());
    }
    let b = range_include_impl(start, end, val, range.exclude_end())?;
    Ok(Value::bool(b))
}

///
/// The one-character case of `Range#include?` on a String range:
/// `rb_str_include_range_p`'s short cut, which compares bytes instead of
/// walking `String#upto` (`("a".."z").include?(c)`, the ordinary way to
/// test a character class).
///
/// Both endpoints and `val` are Strings in ASCII-compatible encodings and
/// both endpoints are one byte long: `val` of any other length is not in
/// the range, and one ASCII byte is compared with the endpoints'. Returns
/// `nil` for every other shape, which the Ruby side answers by walking.
///
#[monoruby_builtin]
fn str_include_char_q(
    _: &mut Executor,
    _: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let range = self_.as_range();
    let (start, end, val) = (range.start(), range.end(), arg0);
    let (Some(b), Some(e), Some(v)) = (
        start.is_rstring_inner(),
        end.is_rstring_inner(),
        val.is_rstring_inner(),
    ) else {
        return Ok(Value::nil());
    };
    if !b.encoding().is_ascii_compatible()
        || !e.encoding().is_ascii_compatible()
        || !v.encoding().is_ascii_compatible()
    {
        return Ok(Value::nil());
    }
    let (b, e, v) = (b.as_bytes(), e.as_bytes(), v.as_bytes());
    if b.len() != 1 || e.len() != 1 {
        return Ok(Value::nil());
    }
    if v.len() != 1 {
        return Ok(Value::bool(false));
    }
    let (b, e, v) = (b[0], e[0], v[0]);
    if !(b.is_ascii() && e.is_ascii() && v.is_ascii()) {
        return Ok(Value::nil());
    }
    let res = (b <= v && v < e) || (!range.exclude_end() && b <= v && v == e);
    Ok(Value::bool(res))
}

#[monoruby_builtin]
fn include_(
    _: &mut Executor,
    _: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let range = self_.as_range();
    let b = range_include_impl(range.start(), range.end(), arg0, range.exclude_end())?;
    Ok(Value::bool(b))
}

///
/// ### Range#===
///
/// - self === obj -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Range/i/=3d=3d=3d.html]
#[monoruby_builtin]
fn teq(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr, arg0: Value) -> Result<Value> {
    let self_ = lfp.self_val();
    let range = self_.as_range();
    let b = range_include_impl(range.start(), range.end(), arg0, range.exclude_end())?;
    Ok(Value::bool(b))
}

/// `each` on *range* is the builtin `Range#each`
/// (`Store::range_each_is_builtin`): what lets a method that is a walk
/// of `each` in CRuby count over the endpoints instead.
fn each_is_builtin(globals: &Globals, range: Value) -> bool {
    globals
        .store
        .range_each_is_builtin(range.class(), Globals::class_version())
}

///
/// ### Range#__builtin_each_q
///
/// - __builtin_each_q -> bool
///
/// Whether `each` on this Range is still the builtin `Range#each`, for
/// the methods of `builtins/range.rb` that walk the Range themselves
/// where CRuby calls `each` (#2694).
#[monoruby_builtin]
fn builtin_each_q(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(Value::bool(each_is_builtin(globals, lfp.self_val())))
}

/// `__builtin_each_q` in compiled code.
fn range_builtin_each_q(
    state: &mut AbstractState,
    _: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    recv_class: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    each_known(state, ctx, store, callid, recv_class, |found| {
        store.is_builtin_range_each(found)
    })
}

/// "Is `each` of the receiver still the builtin one?" in compiled code,
/// where the receiver's class is known: the answer itself, which *builtin*
/// gives for what `each` resolves to. That resolution is recorded as the
/// unit's assumption, so a later definition of `each` that changes it fails
/// the unit's class-version guard for good (`doc/jit_invalidation.md`).
pub(super) fn each_known(
    state: &mut AbstractState,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    recv_class: Option<CachedClass>,
    builtin: impl Fn(Option<FuncId>) -> bool,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() {
        return false;
    }
    let Some(class) = recv_class else {
        return false;
    };
    let found = store
        .lookup_method(
            class.id(),
            IdentId::EACH,
            RefinementSetId::EMPTY,
            ctx.class_version(),
        )
        .and_then(|e| e.func_id());
    ctx.assume_funcall_resolution(class, IdentId::EACH, found);
    state.def_C(callsite.dst, Immediate::bool(builtin(found)));
    true
}

///
/// The Integer fast path behind `Range#map` / `#collect`: a counted loop
/// over the two Fixnum endpoints, with no `<=>` / `succ` dispatch per
/// element. `nil` means "not this shape" — `builtins/range.rb` then hands
/// the call to `Enumerable#map`, which walks `Range#each`. It is called
/// only for a Range whose `each` is the builtin one.
#[monoruby_builtin]
fn map(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let bh = lfp.expect_block()?;
    let self_ = lfp.self_val();
    let range = self_.as_range();
    if let Some((start, end)) = range.try_fixnum() {
        if end <= start {
            return Ok(Value::array_from_vec(vec![]));
        }

        let iter = (start..end).map(Value::integer);
        vm.invoke_block_map1(globals, bh, iter, (end - start).unsigned_abs() as usize)
    } else {
        Ok(Value::nil())
    }
}

/// The Integer fast path behind `Range#flat_map` / `#collect_concat`,
/// answering `nil` off it exactly as [`map`] does.
#[monoruby_builtin]
fn flat_map(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let bh = lfp.expect_block()?;
    let self_ = lfp.self_val();
    let range = self_.as_range();
    if let Some((start, end)) = range.try_fixnum() {
        if end <= start {
            return Ok(Value::array_from_vec(vec![]));
        }

        let iter = (start..end).map(Value::integer);
        vm.invoke_block_flat_map1(globals, bh, iter, (end - start).unsigned_abs() as usize)
    } else {
        Ok(Value::nil())
    }
}

/// CRuby's `rb_str_upto_each` walk, for the Range endpoints that are
/// Strings.
///
/// The walk stops when the current value equals `end.succ`, not when it
/// passes `end`, and bails as soon as the successor outgrows `end` or
/// comes back empty. Both guards are load-bearing for an empty
/// endpoint: `"".succ` is `""`, so a "walk until we pass `end`" loop
/// never moves and `("".."")` took the process down (#1480). They also
/// make `("".."")` empty — `""` is already `end.succ` — while
/// `("".."b")` yields exactly once.
fn str_range_walk(
    start: &str,
    end: &str,
    exclude_end: bool,
    mut f: impl FnMut(&str) -> Result<()>,
) -> Result<()> {
    if start > end || (exclude_end && start == end) {
        return Ok(());
    }
    let after_end = builtins::string::str_next(end);
    let mut current = start.to_string();
    while current != after_end {
        // The successor is taken before `f` runs, as CRuby does.
        let next = if exclude_end || current != end {
            Some(builtins::string::str_next(&current))
        } else {
            None
        };
        f(&current)?;
        let Some(next) = next else { break };
        current = next;
        if exclude_end && current == end {
            break;
        }
        if current.len() > end.len() || current.is_empty() {
            break;
        }
    }
    Ok(())
}

/// The last value an exclusive String range yields — the predecessor of
/// `end` along `String#succ` — or `None` when the range yields nothing.
/// Walking to `end` needs the same termination guards as
/// [`str_range_walk`]: `end` may be unreachable from `start` (`"b"..."a"`)
/// and an empty `start` never moves.
fn str_range_predecessor(start: &str, end: &str) -> Option<String> {
    let mut prev = None;
    let _ = str_range_walk(start, end, true, |s| {
        prev = Some(s.to_string());
        Ok(())
    });
    prev
}

///
/// ### Range#entries
///
/// - to_a -> Array
/// - entries -> Array
///
/// [https://docs.ruby-lang.org/ja/latest/method/Range/i/entries.html]
#[monoruby_builtin]
fn toa(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let range = self_.as_range();
    if let Some((start, end)) = range.try_fixnum() {
        let vec = (start..end).map(Value::integer).collect();
        Ok(Value::array_from_vec(vec))
    } else if let Some(start) = range.start().is_str()
        && let Some(end) = range.end().is_str()
    {
        let mut v = vec![];
        str_range_walk(&start, &end, range.exclude_end(), |s| {
            v.push(Value::string_from_str(s));
            Ok(())
        })?;
        Ok(Value::array_from_vec(v))
    } else {
        Err(MonorubyErr::runtimeerr("not supported"))
    }
}

///
/// ### Range#__float_size
///
/// - __float_size -> Integer | Float
///
/// `Range#size` of a Range with a Float at one end: CRuby's
/// `ruby_float_step_size` of the two ends and a step of 1, as an Integer,
/// or `Infinity` for an infinite end.
#[monoruby_builtin]
fn float_size(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let range = self_.as_range();
    let (start, end, excl) = (range.start(), range.end(), range.exclude_end());
    arithmetic_sequence::float_interval_size(vm, globals, start, end, excl)
}

///
/// ### Range#min
///
/// - min -> object | nil
/// - min {|a, b| ... } -> object | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Range/i/min.html]
#[monoruby_builtin]
fn min(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let range = self_.as_range();
    let start = range.start();
    let end = range.end();

    // No block
    if start.is_nil() {
        return Err(MonorubyErr::rangeerr(
            "cannot get the minimum of beginless range",
        ));
    }
    // Check for empty range
    if !end.is_nil() {
        let cmp = vm.compare_values_inner(globals, start, end)?;
        match cmp {
            Some(std::cmp::Ordering::Greater) => return Ok(Value::nil()),
            Some(std::cmp::Ordering::Equal) => {
                if range.exclude_end() {
                    return Ok(Value::nil());
                }
            }
            _ => {}
        }
    }
    Ok(start)
}

///
/// ### Range#max
///
/// - max -> object | nil
/// - max {|a, b| ... } -> object | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Range/i/max.html]
#[monoruby_builtin]
fn max(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let range = self_.as_range();
    let start = range.start();
    let end = range.end();

    // No block
    if end.is_nil() {
        return Err(MonorubyErr::rangeerr(
            "cannot get the maximum of endless range",
        ));
    }

    // Check for empty range
    if !start.is_nil() {
        let cmp = vm.compare_values_inner(globals, start, end)?;
        match cmp {
            Some(std::cmp::Ordering::Greater) => return Ok(Value::nil()),
            Some(std::cmp::Ordering::Equal) => {
                if range.exclude_end() {
                    return Ok(Value::nil());
                }
                return Ok(end);
            }
            _ => {}
        }
    }

    if range.exclude_end() {
        // For exclusive ranges, need integer end or string end
        if let Some(i) = end.try_fixnum() {
            // Ruby 4.0+: beginless exclusive Integer ranges return end - 1.
            return Ok(Value::integer(i - 1));
        } else if let RV::BigInt(b) = end.unpack() {
            return Ok(Value::bigint(b - 1));
        } else if let Some(end_str) = end.is_str() {
            // For exclusive string ranges, iterate to find the predecessor
            if let Some(start_str) = start.is_str() {
                let Some(prev) = str_range_predecessor(start_str, end_str) else {
                    return Ok(Value::nil());
                };
                return Ok(Value::string_from_str(&prev));
            }
            return Err(MonorubyErr::typeerr("cannot exclude non Integer end value"));
        } else {
            return Err(MonorubyErr::typeerr("cannot exclude non Integer end value"));
        }
    }

    Ok(end)
}

///
/// An Integer `Value` (Fixnum or Bignum) as one of the two, or `None` for
/// anything else.
///
enum IntVal {
    Fix(i64),
    Big(BigInt),
}

fn int_val(v: Value) -> Option<IntVal> {
    match v.unpack() {
        RV::Fixnum(i) => Some(IntVal::Fix(i)),
        RV::BigInt(b) => Some(IntVal::Big(b.clone())),
        _ => None,
    }
}

impl IntVal {
    fn to_bigint(&self) -> BigInt {
        match self {
            Self::Fix(i) => BigInt::from(*i),
            Self::Big(b) => b.clone(),
        }
    }
}

///
/// ### Range#sum — the Integer closed form
///
/// The arithmetic series `init + beg + (beg+1) + ... + end`, computed as
/// `init + (beg + end) * (end - beg + 1) / 2` instead of iterating, which
/// is what CRuby's `int_range_sum` does.
///
/// Called only from `Range#sum` in builtins/range.rb, and only when no
/// block was given. `nil` means the shape did not apply — the endpoints or
/// `init` are not all Integers — and tells the caller to fall back to
/// `Enumerable#sum`. That is never a real result here: a sum of Integers
/// is an Integer, and an empty range answers `init`, which this path is
/// only reached with when it is one too.
///
/// Beyond the speed, this is what makes `(1..10**20).sum` answer at all:
/// summing term by term never finishes.
///
#[monoruby_builtin]
fn int_sum(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let range = self_.as_range();
    let (Some(beg), Some(end), Some(init)) = (
        int_val(range.start()),
        int_val(range.end()),
        int_val(arg0),
    ) else {
        return Ok(Value::nil());
    };
    let excl = range.exclude_end();
    // Fixnums are i63, so `beg + end` and `end - beg + 1` each fit in i64
    // and their product in i128 — no overflow check needed, and the
    // division by 2 is exact because one of the two factors is even.
    if let (IntVal::Fix(beg), IntVal::Fix(end), IntVal::Fix(init)) = (&beg, &end, &init) {
        let (beg, mut end, init) = (*beg as i128, *end as i128, *init as i128);
        if excl {
            end -= 1;
        }
        if end < beg {
            return Ok(Value::integer(init as i64));
        }
        let sum = init + (beg + end) * (end - beg + 1) / 2;
        return Ok(match i64::try_from(sum) {
            Ok(i) => Value::integer(i),
            Err(_) => Value::bigint(BigInt::from(sum)),
        });
    }
    let (beg, mut end, init) = (beg.to_bigint(), end.to_bigint(), init.to_bigint());
    if excl {
        end -= 1u32;
    }
    if end < beg {
        return Ok(Value::bigint(init));
    }
    let sum = init + (&beg + &end) * (&end - &beg + 1u32) / 2u32;
    Ok(Value::bigint(sum))
}

///
/// ### Range#minmax
///
/// - minmax -> [object, object]
/// - minmax {|a, b| ... } -> [object, object]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Range/i/minmax.html]
#[monoruby_builtin]
fn minmax(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let range = self_.as_range();
    let start = range.start();
    let end = range.end();

    if start.is_nil() {
        return Err(MonorubyErr::rangeerr(
            "cannot get the minimum of beginless range",
        ));
    }
    if end.is_nil() {
        return Err(MonorubyErr::rangeerr(
            "cannot get the maximum of endless range",
        ));
    }

    // No block: compute min and max directly
    // Check for empty range
    let cmp = vm.compare_values_inner(globals, start, end)?;
    match cmp {
        Some(std::cmp::Ordering::Greater) => {
            return Ok(Value::array_from_vec(vec![Value::nil(), Value::nil()]));
        }
        Some(std::cmp::Ordering::Equal) => {
            if range.exclude_end() {
                return Ok(Value::array_from_vec(vec![Value::nil(), Value::nil()]));
            }
            return Ok(Value::array_from_vec(vec![start, end]));
        }
        _ => {}
    }

    // Get max value
    let max_val = if range.exclude_end() {
        if let Some(i) = end.try_fixnum() {
            Value::integer(i - 1)
        } else if let RV::BigInt(b) = end.unpack() {
            Value::bigint(b - 1)
        } else if let Some(end_str) = end.is_str() {
            if let Some(start_str) = start.is_str() {
                match str_range_predecessor(start_str, end_str) {
                    Some(prev) => Value::string_from_str(&prev),
                    None => return Ok(Value::nil()),
                }
            } else {
                return Err(MonorubyErr::typeerr("cannot exclude non Integer end value"));
            }
        } else if matches!(
            start.unpack(),
            RV::Fixnum(_) | RV::BigInt(_) | RV::Float(_)
        ) || end.is_kind_of(&globals.store, NUMERIC_CLASS)
        {
            // An end that is a Numeric and no Integer (`range_max`:
            // `(1r...3r)`), or a numeric start with a non-numeric
            // end: CRuby raises immediately rather than running an
            // unbounded loop.
            return Err(MonorubyErr::typeerr("cannot exclude non Integer end value"));
        } else {
            // Generic non-numeric exclusive range: iterate
            // via `each` (uses `#succ`) and take the last
            // yielded element. Mocked / user-defined types
            // only need to respond to `<=>` / `succ`.
            let arr = vm
                .invoke_method_inner(
                    globals,
                    IdentId::get_id("to_a"),
                    self_,
                    &[],
                    None,
                    None,
                )?
                .as_array();
            if arr.is_empty() {
                return Ok(Value::array_from_vec(vec![Value::nil(), Value::nil()]));
            }
            arr[arr.len() - 1]
        }
    } else {
        end
    };

    Ok(Value::array_from_vec(vec![start, max_val]))
}

///
/// ### Range#inspect
///
/// - inspect -> String
///
/// CRuby's `inspect_range`: each endpoint through `rb_inspect` (so a
/// user-defined `#inspect` shows), a lone `nil` endpoint left out, and
/// the result in the encoding the pieces negotiate — `(1..2).inspect`
/// is US-ASCII, and a beginless range starts from an empty ASCII-8BIT
/// buffer, so `(..1).inspect` is ASCII-8BIT (#1841).
///
/// [https://docs.ruby-lang.org/ja/latest/method/Range/i/inspect.html]
#[monoruby_builtin]
fn inspect(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    use crate::builtins::encoding::{InspectBuf, inspect_resenc, rb_inspect_in};
    let self_val = lfp.self_val();
    let range = self_val.as_range();
    let (start, end, excl) = (range.start(), range.end(), range.exclude_end());
    let sep = if excl { "..." } else { ".." };
    crate::value::exec_recursive(
        self_val.id(),
        || {
            let resenc = inspect_resenc(globals);
            let mut buf = if !start.is_nil() || end.is_nil() {
                let s = rb_inspect_in(vm, globals, start, resenc)?;
                InspectBuf::from_piece(&globals.store, s.as_rstring_inner())?
            } else {
                InspectBuf::new("")
            };
            buf.cat(sep);
            if start.is_nil() || !end.is_nil() {
                let s = rb_inspect_in(vm, globals, end, resenc)?;
                buf.append(&globals.store, s.as_rstring_inner())?;
            }
            Ok(buf.into_value())
        },
        Value::string_from_inner(RStringInner::from_encoding(
            if excl {
                b"(... ... ...)"
            } else {
                b"(... .. ...)"
            },
            Encoding::Ascii8,
        )),
    )
}

///
/// ### Range#to_s
///
/// - to_s -> String
///
/// CRuby's `range_to_s`: each endpoint through `to_s`, the result
/// starting from a copy of the first one's (#1841).
///
/// [https://docs.ruby-lang.org/ja/latest/method/Range/i/to_s.html]
#[monoruby_builtin]
fn to_s(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    use crate::builtins::encoding::{InspectBuf, rb_obj_as_string};
    let self_val = lfp.self_val();
    let range = self_val.as_range();
    let (start, end, excl) = (range.start(), range.end(), range.exclude_end());
    vm.with_temp_scope(|vm| {
        let s = rb_obj_as_string(vm, globals, start)?;
        // The begin's `#to_s` is a fresh String only this local holds
        // while the end's `#to_s` runs, which can collect.
        vm.temp_push(s);
        let e = rb_obj_as_string(vm, globals, end)?;
        let mut buf = InspectBuf::from_piece(&globals.store, s.as_rstring_inner())?;
        buf.cat(if excl { "..." } else { ".." });
        buf.append(&globals.store, e.as_rstring_inner())?;
        Ok(buf.into_value())
    })
}

#[cfg(test)]
mod tests;
