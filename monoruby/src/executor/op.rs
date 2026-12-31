use super::*;

pub(crate) mod binary_ops;
mod sort;

pub(crate) use binary_ops::*;
use num::{BigInt, FromPrimitive};
use paste::paste;
pub(crate) use sort::*;

/// Compare BigInt with f64 precisely without losing precision.
/// Returns Ordering (Less, Equal, Greater) of bigint relative to float.
/// Returns None if the float is NaN.
pub(crate) fn bigint_cmp_float(bigint: &BigInt, f: f64) -> Option<std::cmp::Ordering> {
    use std::cmp::Ordering;
    if f.is_nan() {
        return None;
    }
    if f.is_infinite() {
        return if f > 0.0 {
            Some(Ordering::Less)
        } else {
            Some(Ordering::Greater)
        };
    }
    // Convert float to its exact BigInt truncation
    let f_trunc = f.trunc();
    let f_bigint = match BigInt::from_f64(f_trunc) {
        Some(v) => v,
        None => return Some(Ordering::Less), // shouldn't happen for finite f
    };
    match bigint.cmp(&f_bigint) {
        Ordering::Greater => Some(Ordering::Greater),
        Ordering::Less => Some(Ordering::Less),
        Ordering::Equal => {
            // BigInt == trunc(f), so compare with fractional part
            let frac = f - f_trunc;
            if frac > 0.0 {
                Some(Ordering::Less) // bigint < bigint + positive_frac
            } else if frac < 0.0 {
                Some(Ordering::Greater) // bigint > bigint + negative_frac
            } else {
                Some(Ordering::Equal)
            }
        }
    }
}

/// Compare a fixnum with an f64 exactly, as CRuby's `rb_integer_float_cmp`
/// does. `i as f64` rounds once `|i| > 2**53`, so `2**53 + 1 == 2.0**53`
/// would wrongly hold; past that bound the float is compared through its
/// integral part instead. Returns the ordering of `i` relative to `f`, or
/// `None` if `f` is NaN.
pub(crate) fn fixnum_cmp_float(i: i64, f: f64) -> Option<std::cmp::Ordering> {
    use std::cmp::Ordering;
    const EXACT: i64 = 1 << 53;
    if (-EXACT..=EXACT).contains(&i) {
        return (i as f64).partial_cmp(&f);
    }
    if f.is_nan() {
        return None;
    }
    // `i` is an i63, so a float outside the i64 range is decided by its sign.
    if f >= 9223372036854775808.0 {
        return Some(Ordering::Less);
    }
    if f < -9223372036854775808.0 {
        return Some(Ordering::Greater);
    }
    let t = f.trunc();
    // `t` is integral and within the i64 range, so the cast is exact.
    match i.cmp(&(t as i64)) {
        Ordering::Equal => 0.0f64.partial_cmp(&(f - t)),
        ord => Some(ord),
    }
}

///
/// The order of two numbers, each an Integer (Fixnum or Bignum) or a
/// Float, by value: the one comparison behind CRuby's `rb_int_cmp`,
/// `flo_cmp` and `rb_integer_float_cmp`, which the interpreter's
/// operators (`<` and friends, `==`, `===`, `<=>`, `case` dispatch) and
/// the builtins `Integer#<=>` / `Float#<=>` all answer through.
///
/// `None` when either operand is not such a number; `Some(None)` when
/// the two are unordered (a NaN).
///
#[inline]
pub(crate) fn num_cmp(lhs: Value, rhs: Value) -> Option<Option<std::cmp::Ordering>> {
    use std::cmp::Ordering;
    Some(match (lhs.unpack(), rhs.unpack()) {
        (RV::Fixnum(l), RV::Fixnum(r)) => Some(l.cmp(&r)),
        (RV::Fixnum(l), RV::BigInt(r)) => Some(BigInt::from(l).cmp(r)),
        (RV::Fixnum(l), RV::Float(r)) => fixnum_cmp_float(l, r),
        (RV::BigInt(l), RV::Fixnum(r)) => Some(l.cmp(&BigInt::from(r))),
        (RV::BigInt(l), RV::BigInt(r)) => Some(l.cmp(r)),
        (RV::BigInt(l), RV::Float(r)) => bigint_cmp_float(l, r),
        (RV::Float(l), RV::Fixnum(r)) => fixnum_cmp_float(r, l).map(Ordering::reverse),
        (RV::Float(l), RV::BigInt(r)) => bigint_cmp_float(r, l).map(Ordering::reverse),
        (RV::Float(l), RV::Float(r)) => l.partial_cmp(&r),
        _ => return None,
    })
}

///
/// `lhs == rhs` for two numbers by value (see [`num_cmp`]); `None` when
/// either is not an Integer or a Float.
///
#[inline]
pub(crate) fn num_eq(lhs: Value, rhs: Value) -> Option<bool> {
    num_cmp(lhs, rhs).map(|ord| ord == Some(std::cmp::Ordering::Equal))
}

//
// Generic operations.
//

/// `#object_id` / `#__id__` of *v*, for the JIT's inline form.
pub extern "C" fn object_id_value(v: Value, globals: &mut Globals) -> Value {
    Value::integer(globals.object_id(v) as i64)
}

///
/// A needle for a linear `rb_equal` search (`Array#include?`, `#index`,
/// `#count`, `#delete`), prepared once so the scan itself can skip work.
///
/// The scan always answers "same object" from the bits. What this adds is
/// the rest of the answer for the needle classes worth naming: for an
/// Integer, a Symbol, `nil`, `true` or `false`, an element of that same
/// class with different bits is *unequal*, and for a String the contents
/// settle it either way. Neither needs an `==` to run. That is the whole
/// of `[1, 2, 3].include?(9)` and `%w[a b].include?("b")`, which otherwise
/// dispatch once per element.
///
/// `None` means every element goes through the dispatch, which is also
/// what a redefined `==` on the needle's class produces: `BASIC_OP_DEFS`
/// tracks these pairs, so the redefinition is visible here.
///
pub(crate) struct EqSearch {
    needle: Value,
    decided: Option<EqDecided>,
    /// Monomorphic cache of `==` for the elements that do reach a
    /// dispatch: an array is nearly always of one class, so the lookup is
    /// done for the first such element and reused while that class — and
    /// the class version the lookup was valid at — still holds.
    ///
    /// `Array#index` used to hoist one lookup out of the loop by asking
    /// the *argument* for its `==`, which is the wrong receiver; this
    /// keeps the saving with the right one.
    cached_eq: Option<(ClassId, u32, ResolvedEq)>,
}

///
/// What `==` resolved to for one element class.
///
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum ResolvedEq {
    /// The inherited `BasicObject#==`, which *is* the identity test the
    /// scan already made — so an element of this class that is not the
    /// needle is unequal, and the call can be skipped entirely. This is
    /// the ordinary object: a class that defines no `==` of its own.
    Identity,
    /// A real `==` to call.
    Method(FuncId),
}

///
/// The class of element an [`EqSearch`] can rule out from the bits alone.
///
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum EqDecided {
    /// Two Fixnums are equal exactly when their bits are. (A Float
    /// element is *not* decided — `1 == 1.0` is true — so it dispatches.)
    Fixnum,
    /// Two Symbols likewise.
    Symbol,
    /// `nil` / `true` / `false`, each equal only to itself.
    NilBool,
    /// Two Strings compare by content, and by encoding compatibility —
    /// the answer `String#==` itself gives, reached here without the
    /// dispatch.
    String,
}

impl EqSearch {
    pub(crate) fn new(globals: &Globals, needle: Value) -> Self {
        let eq_redefined = |class: ClassId| {
            globals.store.basic_op_redefined()
                && globals.store.basic_op_redefined_for(class, IdentId::_EQ)
        };
        let decided = if needle.is_fixnum() {
            (!eq_redefined(INTEGER_CLASS)).then_some(EqDecided::Fixnum)
        } else if needle.symbol_word().is_some() {
            (!eq_redefined(SYMBOL_CLASS)).then_some(EqDecided::Symbol)
        } else if is_nil_or_bool(needle) {
            // Three classes answer for this one shape, so all three have
            // to still be the builtin.
            (!eq_redefined(NIL_CLASS) && !eq_redefined(TRUE_CLASS) && !eq_redefined(FALSE_CLASS))
                .then_some(EqDecided::NilBool)
        } else if needle.is_rstring_inner().is_some() && needle.class() == STRING_CLASS {
            // A String *subclass* is left out: its `==` is the builtin
            // only until the subclass defines one, which this check does
            // not track.
            (!eq_redefined(STRING_CLASS)).then_some(EqDecided::String)
        } else {
            None
        };
        Self {
            needle,
            decided,
            cached_eq: None,
        }
    }

    ///
    /// The answer for `elem`, when the needle's class decides it — the
    /// identity test having already failed, so the immediate classes
    /// answer `false` and only a String has content left to compare.
    ///
    #[inline]
    fn decide(&self, elem: Value) -> Option<bool> {
        match self.decided {
            Some(EqDecided::Fixnum) => elem.is_fixnum().then_some(false),
            Some(EqDecided::Symbol) => elem.symbol_word().is_some().then_some(false),
            Some(EqDecided::NilBool) => is_nil_or_bool(elem).then_some(false),
            Some(EqDecided::String) => {
                // Only an exact String: a subclass may define its own
                // `==`, and CRuby runs it (`SubString.new("z") == "q"` is
                // whatever the subclass says). Such an element falls
                // through to the dispatch below, which resolves it.
                if elem.class() != STRING_CLASS {
                    return None;
                }
                let needle = self.needle.is_rstring_inner()?;
                let elem = elem.is_rstring_inner()?;
                // `String#==`: same bytes *and* compatible encodings.
                Some(elem.eq(needle) && elem.compatible_encoding(needle).is_some())
            }
            None => None,
        }
    }
}

fn is_nil_or_bool(v: Value) -> bool {
    let bits = v.id();
    v.is_nil() || bits == TRUE_VALUE || bits == FALSE_VALUE
}

///
/// The class to look `==` up on for an element that `eq_values_vis_raw`
/// does *not* answer from its own arms, or `None` for one it does.
///
/// Purely a routing question — either answer is correct, since the two
/// paths agree — so the arms listed here need only track
/// `eq_values_vis_raw` closely enough to be worth caching for.
///
fn dispatched_eq_class(elem: Value) -> Option<ClassId> {
    // `None`: nil / booleans / Integer / Float / Symbol as immediates.
    let class = elem.try_rvalue()?.class();
    // The heap ones: a Bignum, a boxed Float, a String.
    (class != INTEGER_CLASS && class != FLOAT_CLASS && class != STRING_CLASS).then_some(class)
}

/// The `FuncId` of the inherited `BasicObject#==` — the identity test.
fn basic_object_eq(globals: &Globals) -> Option<FuncId> {
    globals
        .store
        .check_method_for_class(BASIC_OBJECT_CLASS, IdentId::_EQ)
        .and_then(|entry| entry.func_id())
}

macro_rules! cmp_values {
    (($op:ident, $op_str:expr)) => {
        paste! {
            /// Guarded entry: for callers that reach the operator *without*
            /// a method lookup (the VM and JIT generic paths). Every arm of
            /// the implementation answers non-fixnum receivers (BigInt /
            /// Float) directly, which is sound only while the operator is
            /// still the builtin — so a redefinition has to take over here.
            /// Gated on one bool for unmodified programs.
            pub(crate) extern "C" fn [<cmp_ $op _values>](
                vm: &mut Executor,
                globals: &mut Globals,
                lhs: Value,
                rhs: Value,
                is_func_call: bool,
            ) -> Option<Value> {
                if vm.dispatch_redefined_op(globals, lhs.class(), $op_str) {
                    return vm.invoke_method_at_site(globals, $op_str, is_func_call, lhs, &[rhs]);
                }
                [<cmp_ $op _values_raw>](vm, globals, lhs, rhs, is_func_call)
            }

            /// The operator itself. This is the body of the builtin
            /// `<class>#<op>`, reached only through a real method lookup,
            /// so it must *not* consult the basic-op flag: an alias or a
            /// `super` that lands here would otherwise dispatch the name
            /// straight back to the redefinition and recurse forever.
            pub(crate) extern "C" fn [<cmp_ $op _values_raw>](
                vm: &mut Executor,
                globals: &mut Globals,
                lhs: Value,
                rhs: Value,
                is_func_call: bool,
            ) -> Option<Value> {
                if let Some(ord) = num_cmp(lhs, rhs) {
                    // NaN comparisons are always false.
                    return Some(Value::bool(
                        ord.is_some_and(|ord| ord.$op(&std::cmp::Ordering::Equal)),
                    ));
                }
                if !matches!(lhs.unpack(), RV::Fixnum(_) | RV::BigInt(_) | RV::Float(_)) {
                    // Original receiver `lhs`: honor the call site's
                    // func-call flag so a private relational operator is
                    // callable only from `self OP x` (matches CRuby).
                    return vm.invoke_method_at_site(globals, $op_str, is_func_call, lhs, &[rhs]);
                }
                // `rb_num_coerce_relop`: the operator applied to the pair
                // `rhs.coerce(lhs)` answers; a `rhs` that does not coerce,
                // or a nil answer, is the comparison failure for the
                // original operands. Both calls are made at the operator,
                // as in `binary_ops::try_coerce_and_apply`.
                let site_pc = vm.site_pc();
                match vm.at_site_pc(site_pc, |vm| {
                    crate::value::coerce::do_coerce(vm, globals, lhs, rhs, true)
                }) {
                    Ok(Some((x, y))) => {
                        let res = vm.at_site_pc(site_pc, |vm| {
                            vm.invoke_method_simple(globals, $op_str, x, &[y])
                        })?;
                        if !res.is_nil() {
                            return Some(res);
                        }
                    }
                    Ok(None) => {}
                    Err(e) => {
                        // Propagate exception from coerce
                        vm.set_error(e);
                        return None;
                    }
                }
                vm.set_error(cmperr(&globals.store, lhs, rhs));
                None
            }
        }
    };
    (($op1:ident, $op_str1:expr), $(($op2:ident, $op_str2:expr)),+) => {
        cmp_values!(($op1, $op_str1));
        cmp_values!($(($op2, $op_str2)),+);
    };
}

cmp_values!(
    (ge, IdentId::_GE),
    (gt, IdentId::_GT),
    (le, IdentId::_LE),
    (lt, IdentId::_LT)
);

///
/// How the builtin `==` of `nil`, a boolean, an Integer, a Float, a Symbol
/// or a String answers for one pair of operands.
///
enum EqArm {
    /// Decided by the two values alone.
    Decided(bool),
    /// The receiver hands the question to the argument — `rhs == lhs`,
    /// asked as C asks it and coerced to a boolean: `num_equal` for the
    /// numbers, `rb_str_equal` for a String whose argument responds to
    /// `to_str`.
    Reverse,
    /// The receiver is none of those: its `==` is a lookup.
    Dispatch,
}

///
/// The builtin `==` of the classes whose values the operator answers for
/// without a call. Runs no Ruby code.
///
#[inline(always)]
fn eq_arm(store: &Store, lhs: Value, rhs: Value) -> EqArm {
    // See `cmp_values`: Integers that fit an `i128` compare there.
    if let (Some(l), Some(r)) = (lhs.as_i128(), rhs.as_i128()) {
        return EqArm::Decided(l == r);
    }
    if let Some(b) = num_eq(lhs, rhs) {
        return EqArm::Decided(b);
    }
    let b = match (lhs.unpack(), rhs.unpack()) {
        (RV::Nil, RV::Nil) => true,
        (RV::Nil, _) => false,
        // CRuby's `num_equal`: `rhs == lhs`.
        (RV::Fixnum(_) | RV::BigInt(_) | RV::Float(_), _) => return EqArm::Reverse,
        (RV::Bool(lhs), RV::Bool(rhs)) => lhs.eq(&rhs),
        (RV::Bool(_), _) => false,
        (RV::Symbol(lhs), RV::Symbol(rhs)) => lhs.eq(&rhs),
        (RV::Symbol(_), _) => false,
        (RV::String(lhs), RV::String(rhs)) => {
            // CRuby `String#==` is content-equal AND encoding-
            // compatible: same bytes with incompatible encodings
            // (e.g. UTF-8 vs UTF-32LE on non-ASCII content)
            // compare *unequal*. The empty-string special case
            // in `compatible_encoding` keeps `"".UTF-16BE ==
            // "".UTF-8` true.
            lhs.eq(rhs) && lhs.compatible_encoding(rhs).is_some()
        }
        (RV::String(_), _) => {
            // CRuby's `String#==` dispatches to `rhs == self` when
            // the rhs *responds to* `to_str` (it does NOT actually
            // call `to_str`). Without this branch, the fast path
            // would short-circuit to `false` and never reach the
            // builtin, masking custom `==` defined alongside
            // `to_str` on a mock. `no_to_str` is a version-stamped
            // memo, so the common `str == nil` case costs a load
            // instead of a method-table probe.
            if store.no_to_str(rhs.class(), Globals::class_version()) {
                false
            } else {
                return EqArm::Reverse;
            }
        }
        _ => return EqArm::Dispatch,
    };
    EqArm::Decided(b)
}

/// What [`Executor::plain_eq`] found.
enum PlainEq {
    /// `BasicObject#==`: the identity test, with nothing to call.
    Identity,
    Method(FuncId),
}

impl Executor {
    ///
    /// The `==` the operator written in *scope* calls on a receiver of
    /// *class* — one whose `==` is a lookup whatever the argument
    /// ([`dispatched_eq_class`]) — where that is the class's own public
    /// `==` (any `==` for a func-call site) and nothing else has a say:
    /// the pair is no replaced basic operation (which also covers traced
    /// C calls, where even `BasicObject#==` is a call), and no refinement
    /// of `==` is active in the scope. `None` otherwise: the ordinary
    /// path decides.
    ///
    /// This is the answer [`Self::find_method_at_site`] gives for such a
    /// receiver, read from the class's own memo (`Store::funcall_eq_entry`)
    /// instead of the method cache: a site whose receivers are of several
    /// classes runs the generic helper every time, and the lookup was
    /// most of its cost (#2652).
    ///
    #[inline(always)]
    fn plain_eq(
        &self,
        globals: &Globals,
        class: ClassId,
        is_func_call: bool,
        scope: PureScope,
    ) -> Option<PlainEq> {
        let store = &globals.store;
        if store.basic_op_redefined() && store.basic_op_redefined_for(class, IdentId::_EQ) {
            return None;
        }
        if store.refinements().is_active()
            && store.refinements().is_refined_name(IdentId::_EQ)
            && scope == PureScope::Frame
            && self.in_refined_scope(globals)
        {
            return None;
        }
        let eq = store.funcall_eq_entry(class, Globals::class_version())?;
        if !eq.public && !is_func_call {
            // A protected `==` depends on the caller's `self`, a private
            // one raises.
            return None;
        }
        Some(if store.identity_eq_fid() == Some(eq.func_id) {
            PlainEq::Identity
        } else {
            PlainEq::Method(eq.func_id)
        })
    }

    ///
    /// `==` as a builtin asks it — CRuby's `rb_funcall(lhs, idEq, 1, rhs)`,
    /// which is what `rb_equal` comes down to once the two are not the
    /// same object: a private `==` is callable, no refinement is in
    /// effect, and a receiver with no `==` gets `method_missing`. The
    /// method's value is returned untouched.
    ///
    pub(crate) fn eq_values(
        &mut self,
        globals: &mut Globals,
        lhs: Value,
        rhs: Value,
    ) -> Result<Value> {
        self.eq_values_funcall(globals, lhs, rhs)
    }

    ///
    /// The `==` operator as written at a call site: the fast paths
    /// produce booleans, a *reverse* dispatch (`1 == obj` re-asking `obj
    /// == 1`) coerces the answer to a boolean as CRuby's `num_equal`
    /// does, and a direct dispatch of the receiver's own `==` returns the
    /// method's value untouched (`obj == 1` evaluates to whatever
    /// `obj.==` returned).
    ///
    /// The direct dispatch is the one made on behalf of the scope that
    /// wrote the operator: it honors the call site's func-call flag (a
    /// private `==` is callable only from a func-call site) and the
    /// refinements that scope activated. The reverse dispatches are the
    /// builtin's own and ask as C does ([`Self::eq_values_funcall`]).
    ///
    #[inline(always)]
    pub(crate) fn eq_values_vis(
        &mut self,
        globals: &mut Globals,
        lhs: Value,
        rhs: Value,
        is_func_call: bool,
    ) -> Result<Value> {
        // One class test in front of two bodies, each out of the other's
        // frame: a receiver whose `==` is a lookup and nothing else never
        // enters the arms, and one of the arms' own classes pays the test
        // alone.
        match dispatched_eq_class(lhs) {
            Some(class) => self.eq_values_vis_plain(globals, class, lhs, rhs, is_func_call),
            None => self.eq_values_vis_arms(globals, lhs, rhs, is_func_call),
        }
    }

    /// [`Self::eq_values_vis`] for a receiver of *class*, whose `==` is a
    /// lookup ([`dispatched_eq_class`]).
    #[inline(never)]
    fn eq_values_vis_plain(
        &mut self,
        globals: &mut Globals,
        class: ClassId,
        lhs: Value,
        rhs: Value,
        is_func_call: bool,
    ) -> Result<Value> {
        match self.plain_eq(globals, class, is_func_call, PureScope::Frame) {
            // As CRuby's `opt_eq` answers for `rb_obj_equal`.
            Some(PlainEq::Identity) => Ok(Value::bool(lhs.id() == rhs.id())),
            Some(PlainEq::Method(func_id)) => {
                self.at_site(|vm| vm.invoke_func_inner(globals, func_id, lhs, &[rhs], None, None))
            }
            None => self.eq_values_vis_arms(globals, lhs, rhs, is_func_call),
        }
    }

    /// [`Self::eq_values_vis`] for the receivers [`Self::plain_eq`] leaves.
    #[inline(never)]
    fn eq_values_vis_arms(
        &mut self,
        globals: &mut Globals,
        lhs: Value,
        rhs: Value,
        is_func_call: bool,
    ) -> Result<Value> {
        // Every arm of the implementation answers without a lookup for nil /
        // booleans / Integer / Float / Symbol / String, so a redefined `==`
        // on the receiver's class has to take over here.
        if self.dispatch_redefined_op(globals, lhs.class(), IdentId::_EQ) {
            return self.at_site(|vm| {
                let set = vm.site_refinements(globals);
                vm.invoke_method_in(
                    globals,
                    IdentId::_EQ,
                    lhs,
                    &[rhs],
                    None,
                    None,
                    is_func_call,
                    set,
                )
            });
        }
        // The String arms below are `String#==`'s own; an instance of a
        // subclass takes the lookup, so a `==` the subclass defines wins
        // (`BCrypt::Password#==`). CRuby's fast path is for exactly
        // `rb_cString` too.
        if let Some(rv) = lhs.try_rvalue()
            && rv.ty() == ObjTy::STRING
            && rv.class() != STRING_CLASS
        {
            return self.at_site(|vm| vm.invoke_eq_raw_vis(globals, lhs, rhs, is_func_call));
        }
        match eq_arm(&globals.store, lhs, rhs) {
            EqArm::Decided(b) => Ok(Value::bool(b)),
            // The builtin `==` runs here with no frame of its own.
            EqArm::Reverse => {
                self.at_site(|vm| vm.eq_reverse(globals, lhs, rhs, Some(IdentId::_EQ)))
            }
            EqArm::Dispatch => {
                self.at_site(|vm| vm.invoke_eq_raw_vis(globals, lhs, rhs, is_func_call))
            }
        }
    }

    /// `==` without the basic-op check — this is the body of the builtin
    /// `Integer#==` / `Float#==` / `String#==`, reached only through a
    /// real lookup. Re-dispatching `==` from inside it would send an alias
    /// of the original straight back to the redefinition and recurse
    /// forever.
    pub(crate) fn eq_values_raw(
        &mut self,
        globals: &mut Globals,
        lhs: Value,
        rhs: Value,
    ) -> Result<Value> {
        match eq_arm(&globals.store, lhs, rhs) {
            EqArm::Decided(b) => Ok(Value::bool(b)),
            EqArm::Reverse => self.eq_reverse(globals, lhs, rhs, None),
            EqArm::Dispatch => self.funcall_eq_dispatch(globals, lhs.class(), lhs, rhs),
        }
    }

    ///
    /// The reverse dispatch of a builtin `==`: `rhs == lhs` asked as C
    /// asks it, as a boolean.
    ///
    /// `elided`: the builtin is being computed in place — by the
    /// operator, or for a builtin's `rb_equal` — where CRuby has called
    /// the method of that name (`Integer#==`, `Float#===`, `String#==`).
    /// An error coming out of `rhs`'s `==` is traced through that method
    /// there, so it is here.
    ///
    pub(crate) fn eq_reverse(
        &mut self,
        globals: &mut Globals,
        lhs: Value,
        rhs: Value,
        elided: Option<IdentId>,
    ) -> Result<Value> {
        match self.eq_values_funcall(globals, rhs, lhs) {
            Ok(v) => Ok(Value::bool(v.as_bool())),
            Err(mut err) => {
                if let Some(name) = elided {
                    let func_id = globals
                        .store
                        .search_method_by_class_id(lhs.class(), name)
                        .and_then(|entry| entry.func_id());
                    self.trace_elided_frame(&mut err, func_id, lhs);
                }
                Err(err)
            }
        }
    }

    ///
    /// Record in `err`'s backtrace the frame of a builtin method that was
    /// computed with no frame — `BasicObject#!=` negating `==` in place,
    /// `Integer#==` asking its argument — as the error passes the point
    /// where CRuby has that method's C frame. The entry has no location
    /// of its own: like every C frame it is shown at the line of the Ruby
    /// frame below it (`MonorubyErr::push_trace`).
    ///
    pub(crate) fn trace_elided_frame(
        &self,
        err: &mut MonorubyErr,
        func_id: Option<FuncId>,
        self_val: Value,
    ) {
        if let Some(func_id) = func_id
            && err.is_traced()
        {
            err.push_internal_trace_with_self(func_id, self_val);
        }
    }

    pub(crate) fn eq_values_bool(
        &mut self,
        globals: &mut Globals,
        lhs: Value,
        rhs: Value,
    ) -> Result<bool> {
        Ok(self.eq_values(globals, lhs, rhs)?.as_bool())
    }

    ///
    /// `lhs != rhs` for `BasicObject#!=` itself, whose frame `lfp` holds
    /// the two operands: `!(lhs == rhs)` with `==` asked as
    /// [`Self::eq_values_funcall`] asks it.
    ///
    /// A native `==` — Struct's, Array's, Rational's — takes the frame
    /// over instead of getting one of its own through the invoker: the
    /// frame already is what that `==` wants, receiver and argument. That
    /// is one native frame for `a != b`, which is what the class-level
    /// `!=` methods used to cost. While it runs the frame is `==`'s (in
    /// `caller`, as where the interpreter negates `==` with no `!=` frame
    /// at all); it is `!=`'s again afterwards, so an error coming out of
    /// `==` is traced through both, as in CRuby.
    ///
    pub(crate) fn default_ne_in_frame(
        &mut self,
        globals: &mut Globals,
        mut lfp: Lfp,
        pc: BytecodePtr,
    ) -> Result<bool> {
        let lhs = lfp.self_val();
        let rhs = lfp.arg(0);
        if globals.store.native_traced() {
            // C calls are traced: `==` is a call of its own, which raises
            // its `:c_call` / `:c_return` as `rb_funcall` does in CRuby.
            let res = match globals
                .store
                .funcall_eq(lhs.class(), Globals::class_version())
            {
                Some(func_id) => {
                    self.invoke_func_inner(globals, func_id, lhs, &[rhs], None, None)?
                }
                None => self.eq_method_missing(globals, lhs, rhs)?,
            };
            return Ok(!res.as_bool());
        }
        let Some(class) = dispatched_eq_class(lhs) else {
            return Ok(!self.eq_values_funcall(globals, lhs, rhs)?.as_bool());
        };
        let Some(eq) = globals
            .store
            .funcall_eq_entry(class, Globals::class_version())
        else {
            // No `==` at all: `method_missing` answers.
            return Ok(!self.eq_method_missing(globals, lhs, rhs)?.as_bool());
        };
        let res = match eq.native {
            Some((meta, func)) => {
                let own = *lfp.meta();
                lfp.become_frame_of(meta);
                let res = func(self, globals, lfp, pc);
                lfp.become_frame_of(own);
                res.ok_or_else(|| self.take_error())?
            }
            None => self.invoke_func_inner(globals, eq.func_id, lhs, &[rhs], None, None)?,
        };
        Ok(!res.as_bool())
    }

    ///
    /// `lhs == rhs` as C code asks it — the default `!=`
    /// (`rb_obj_not_equal`), a builtin comparing elements (`rb_equal`),
    /// the reverse dispatch of `Integer#==` (`num_equal`). All of them
    /// call `==` with `rb_funcall`: a private `==` is callable, no
    /// refinement of `==` is in effect — not even one the scope that
    /// wrote the `!=` or called the builtin activated (#1967, #1970) —
    /// and a receiver with no `==` at all gets `method_missing` (#1971).
    /// So unlike [`Self::eq_values_vis`] this never asks which scope is
    /// running.
    ///
    pub(crate) fn eq_values_funcall(
        &mut self,
        globals: &mut Globals,
        lhs: Value,
        rhs: Value,
    ) -> Result<Value> {
        if let Some(class) = dispatched_eq_class(lhs) {
            // A receiver whose `==` is a lookup either way.
            self.funcall_eq_dispatch(globals, class, lhs, rhs)
        } else if globals
            .store
            .basic_op_globally_redefined_for(lhs.class(), IdentId::_EQ)
            && !self.in_internal_builtin()
        {
            self.funcall_eq_dispatch(globals, lhs.class(), lhs, rhs)
        } else {
            // nil, a boolean, an Integer, a Float, a Symbol or a String
            // whose `==` is the builtin: the arms of the implementation,
            // with no frame for it. A *refinement* of it marks the pair
            // as well (`basic_op_redefined_for`), which is no reason to
            // dispatch here.
            match eq_arm(&globals.store, lhs, rhs) {
                EqArm::Decided(b) => Ok(Value::bool(b)),
                EqArm::Reverse => self.eq_reverse(globals, lhs, rhs, Some(IdentId::_EQ)),
                EqArm::Dispatch => self.funcall_eq_dispatch(globals, lhs.class(), lhs, rhs),
            }
        }
    }

    ///
    /// Call `class#==` on `lhs` as `rb_funcall` finds it: the method the
    /// class resolves with no refinement and no visibility check
    /// (`Store::funcall_eq`), `method_missing` when there is none.
    ///
    fn funcall_eq_dispatch(
        &mut self,
        globals: &mut Globals,
        class: ClassId,
        lhs: Value,
        rhs: Value,
    ) -> Result<Value> {
        match globals.store.funcall_eq(class, Globals::class_version()) {
            // `BasicObject#==` itself: nothing to call.
            Some(func_id) if globals.store.identity_eq_fid() == Some(func_id) => {
                Ok(Value::bool(lhs.id() == rhs.id()))
            }
            Some(func_id) => self.invoke_func_inner(globals, func_id, lhs, &[rhs], None, None),
            None => self.eq_method_missing(globals, lhs, rhs),
        }
    }

    ///
    /// `lhs == rhs` for a receiver that has no `==` (`undef_method :==`
    /// on a BasicObject subclass): `method_missing(:==, rhs)`, as for any
    /// other call (#1971).
    ///
    fn eq_method_missing(
        &mut self,
        globals: &mut Globals,
        lhs: Value,
        rhs: Value,
    ) -> Result<Value> {
        let err = MonorubyErr::method_not_found(globals, IdentId::_EQ, lhs);
        self.invoke_method_missing_for(
            globals,
            lhs,
            IdentId::_EQ,
            &[rhs],
            None,
            None,
            err,
            RefinementSetId::EMPTY,
        )
    }

    ///
    /// CRuby's `rb_equal`: an object is equal to *itself* without `==`
    /// being asked at all, and only otherwise is `elem == needle`
    /// dispatched.
    ///
    /// The identity step is not an optimization — it is observable, and
    /// its absence was a bug. `Array#include?` and friends go through
    /// `rb_equal`, so an element that *is* the argument is found however
    /// its `==` answers: a class whose `==` returns false is still found
    /// in an array holding it, and `n = Float::NAN; [n].include?(n)` is
    /// true even though `n == n` is false. Both answered wrongly here.
    ///
    /// Operand order matters as much: the *element* is the receiver.
    ///
    pub(crate) fn rb_equal(
        &mut self,
        globals: &mut Globals,
        elem: Value,
        needle: Value,
    ) -> Result<bool> {
        if elem.id() == needle.id() {
            return Ok(true);
        }
        self.eq_values_bool(globals, elem, needle)
    }

    ///
    /// `rb_equal(lhs, rhs)` for two elements that are not the same
    /// object, asked by the builtin `==` of an Array or a Hash.
    ///
    /// A nested Array / Hash whose `==` is still the builtin is walked
    /// from here (see [`Walker`]): one Rust call per nesting level, which
    /// is why this is inlined into the walk.
    ///
    #[inline(always)]
    pub(crate) fn eq_element(
        &mut self,
        globals: &mut Globals,
        lhs: Value,
        rhs: Value,
    ) -> Result<bool> {
        if let Some(l) = lhs.try_rvalue()
            && let Some(r) = rhs.try_rvalue()
        {
            let walker = match (l.ty(), r.ty()) {
                (ObjTy::ARRAY, ObjTy::ARRAY) => Some(Walker::ArrayEq),
                (ObjTy::HASH, ObjTy::HASH) => Some(Walker::HashEq),
                _ => None,
            };
            if let Some(walker) = walker
                && globals.store.eq_is_walker(l.class(), walker)
            {
                crate::machine_stack::check()?;
                // A nested Array / Hash is reachable only through what
                // holds it, which an element's `==` may change: the two
                // are held while they are compared.
                let held = self.temp_len();
                self.temp_push(lhs);
                self.temp_push(rhs);
                let mut res = if walker == Walker::ArrayEq {
                    crate::builtins::array::eq_arrays(self, globals, lhs, rhs)
                } else {
                    crate::builtins::hash::eq_hashes(self, globals, lhs, rhs)
                };
                self.temp_clear(held);
                if let Err(err) = &mut res {
                    globals.store.trace_walker_frame(err, walker, lhs);
                }
                return res;
            }
        }
        self.eq_values_deep(globals, lhs, rhs)
    }

    /// [`Self::eq_values_bool`] out of line: its frame is gone before the
    /// walk goes on.
    #[inline(never)]
    fn eq_values_deep(&mut self, globals: &mut Globals, lhs: Value, rhs: Value) -> Result<bool> {
        self.eq_values_bool(globals, lhs, rhs)
    }

    ///
    /// [`Executor::rb_equal`] against a needle prepared by
    /// [`EqSearch::new`], for a linear search: the same answer, with no
    /// dispatch for the elements the needle's class decides by itself.
    ///
    #[inline]
    pub(crate) fn rb_equal_search(
        &mut self,
        globals: &mut Globals,
        search: &mut EqSearch,
        elem: Value,
    ) -> Result<bool> {
        if elem.id() == search.needle.id() {
            return Ok(true);
        }
        if let Some(answer) = search.decide(elem) {
            // The needle's class settles it against this element, with no
            // `==` to run.
            return Ok(answer);
        }
        // Kept out of line so the two tests above — the whole of a scan
        // over one class — inline into the caller's loop.
        self.rb_equal_search_slow(globals, search, elem)
    }

    fn rb_equal_search_slow(
        &mut self,
        globals: &mut Globals,
        search: &mut EqSearch,
        elem: Value,
    ) -> Result<bool> {
        let Some(class) = dispatched_eq_class(elem) else {
            // A class `eq_values_bool` answers from its own arms, with no
            // lookup and no frame — cheaper than any dispatch.
            return self.eq_values_bool(globals, elem, search.needle);
        };
        let version = Globals::class_version();
        let resolved = match search.cached_eq {
            Some((cached_class, cached_version, resolved))
                if cached_class == class && cached_version == version =>
            {
                resolved
            }
            _ => {
                // As `rb_equal` finds it: no refinement, no visibility.
                let Some(func_id) = globals.store.funcall_eq(class, version) else {
                    // No `==` at all: `method_missing`, not cached.
                    return Ok(self
                        .eq_method_missing(globals, elem, search.needle)?
                        .as_bool());
                };
                let resolved = if Some(func_id) == basic_object_eq(globals) {
                    ResolvedEq::Identity
                } else {
                    ResolvedEq::Method(func_id)
                };
                search.cached_eq = Some((class, version, resolved));
                resolved
            }
        };
        match resolved {
            ResolvedEq::Identity => Ok(false),
            ResolvedEq::Method(func_id) => Ok(self
                .invoke_func_inner(globals, func_id, elem, &[search.needle], None, None)?
                .as_bool()),
        }
    }

    /// `!=`: a custom `!=` returns the method's value untouched, honoring
    /// the call site's func-call flag. The default — `BasicObject#!=`, the
    /// only `!=` the builtins define — negates `==` as
    /// [`Self::eq_values_funcall`] asks it.
    pub(crate) fn ne_values_vis(
        &mut self,
        globals: &mut Globals,
        lhs: Value,
        rhs: Value,
        is_func_call: bool,
    ) -> Result<Value> {
        // Check if the receiver has a custom != method (not the default
        // BasicObject#!=). If so, dispatch to it (honoring its
        // visibility) instead of negating ==. `custom_neq` is memoized per
        // class_version, so the common unredefined case costs a load
        // instead of a method-table probe per comparison. That memo knows
        // nothing of refinements, so a scope that activated some asks the
        // lookup — a refinement can define `!=` as well.
        // While C calls are traced, `BasicObject#!=` is called as well,
        // as CRuby calls it then (and it calls `==`).
        let traced = globals.store.native_traced() && !self.in_internal_builtin();
        if traced
            || self.in_refined_scope(globals)
            || globals
                .store
                .custom_neq(lhs.class(), Globals::class_version())
                .is_some()
        {
            let func_id = self.find_method_at_site(globals, lhs, IdentId::_NEQ, is_func_call)?;
            if traced || Some(func_id) != globals.store.default_neq() {
                return self
                    .at_site(|vm| vm.invoke_func_inner(globals, func_id, lhs, &[rhs], None, None));
            }
        }
        // `BasicObject#!=`, computed here with no frame for it.
        match self.at_site(|vm| vm.eq_values_funcall(globals, lhs, rhs)) {
            Ok(eq) => Ok(Value::bool(!eq.as_bool())),
            Err(mut err) => {
                let ne = globals.store.default_neq();
                self.trace_elided_frame(&mut err, ne, lhs);
                Err(err)
            }
        }
    }
}

///
/// Whose scope a pure `==` / `!=` helper answers for.
///
/// What `==` means at a site depends on where the site was written: under
/// which refinements, and on which side of the boundary of monoruby's
/// Ruby-written core, which stands in for CRuby's C and sees neither a
/// refinement nor a redefinition of an operator
/// (`Executor::site_refinements`, `Executor::dispatch_redefined_op`).
/// The ordinary helpers read both off the control frame they are called
/// from. A frameless body has none: the nearest control frame is the one
/// *hosting* it, which may have been written somewhere else — a callee
/// inlined across a `using`, a user's block run inside `Array#each`. So
/// the JIT says which it is (`JitContext::pure_eq_scope`).
///
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum PureScope {
    /// The nearest control frame's: the body was written in the scope of
    /// the frame hosting it.
    Frame,
    /// User code with no refinement active, whatever frame hosts it.
    Plain,
}

impl Executor {
    ///
    /// `lhs == rhs` where it is decided without running Ruby code or
    /// raising: the pairs [`Self::eq_values_vis`] answers by itself, and a
    /// receiver whose `==` is `BasicObject#==`. `None` for the rest — a
    /// user-defined (or redefined) `==`, a reverse dispatch, a lookup that
    /// fails. This is `==` for a frameless body
    /// (`JitContext::wants_pure_helper`), written in *scope*.
    ///
    #[inline(always)]
    fn eq_values_pure(
        &mut self,
        globals: &mut Globals,
        lhs: Value,
        rhs: Value,
        is_func_call: bool,
        scope: PureScope,
    ) -> Option<bool> {
        // As in `eq_values_vis`.
        match dispatched_eq_class(lhs) {
            Some(class) => {
                self.eq_values_pure_plain(globals, class, lhs, rhs, is_func_call, scope)
            }
            None => self.eq_values_pure_arms(globals, lhs, rhs, is_func_call, scope),
        }
    }

    /// [`Self::eq_values_pure`] for a receiver of *class*, whose `==` is
    /// a lookup ([`dispatched_eq_class`]).
    #[inline(never)]
    fn eq_values_pure_plain(
        &mut self,
        globals: &mut Globals,
        class: ClassId,
        lhs: Value,
        rhs: Value,
        is_func_call: bool,
        scope: PureScope,
    ) -> Option<bool> {
        match self.plain_eq(globals, class, is_func_call, scope) {
            Some(PlainEq::Identity) => Some(lhs.id() == rhs.id()),
            Some(PlainEq::Method(_)) => None,
            None => self.eq_values_pure_arms(globals, lhs, rhs, is_func_call, scope),
        }
    }

    /// [`Self::eq_values_pure`] for the receivers [`Self::plain_eq`]
    /// leaves.
    #[inline(never)]
    fn eq_values_pure_arms(
        &mut self,
        globals: &mut Globals,
        lhs: Value,
        rhs: Value,
        is_func_call: bool,
        scope: PureScope,
    ) -> Option<bool> {
        let redefined = match scope {
            PureScope::Frame => self.dispatch_redefined_op(globals, lhs.class(), IdentId::_EQ),
            PureScope::Plain => {
                globals.store.basic_op_redefined()
                    && globals
                        .store
                        .basic_op_redefined_for(lhs.class(), IdentId::_EQ)
            }
        };
        if redefined {
            return None;
        }
        if let Some(rv) = lhs.try_rvalue()
            && rv.ty() == ObjTy::STRING
            && rv.class() != STRING_CLASS
        {
            return None;
        }
        // Two Fixnums are answered here, so the arms below see a Fixnum
        // only next to something else.
        if let (Some(l), Some(r)) = (lhs.as_i128(), rhs.as_i128()) {
            return Some(l == r);
        }
        if let Some(b) = num_eq(lhs, rhs) {
            return Some(b);
        }
        Some(match (lhs.unpack(), rhs.unpack()) {
            // nil, true, false and Symbols are equal only to themselves.
            (RV::Nil | RV::Bool(_) | RV::Symbol(_), _) => lhs.id() == rhs.id(),
            // The reverse dispatch `rhs == lhs` (funcall semantics), where
            // that one is decided here; *rhs* is no number, so this does
            // not come back.
            (RV::Fixnum(_) | RV::BigInt(_) | RV::Float(_), _) => {
                return self.eq_values_pure(globals, rhs, lhs, true, scope);
            }
            (RV::String(lhs), RV::String(rhs)) => {
                lhs.eq(rhs) && lhs.compatible_encoding(rhs).is_some()
            }
            (RV::String(_), _) => {
                if globals
                    .store
                    .no_to_str(rhs.class(), Globals::class_version())
                {
                    false
                } else {
                    return None;
                }
            }
            _ => {
                let fid = match scope {
                    PureScope::Frame => self
                        .find_method_at_site(globals, lhs, IdentId::_EQ, is_func_call)
                        .ok()?,
                    // No frame to ask, and none needed: no refinement is
                    // active where the site was written. Anything but a
                    // public method (or a func-call site, which sees them
                    // all) is left to the interpreter, in a frame whose
                    // `self` the protected check can read.
                    PureScope::Plain => {
                        let entry = globals.store.check_method_with_refinements(
                            lhs.class(),
                            IdentId::_EQ,
                            RefinementSetId::EMPTY,
                        )?;
                        if !is_func_call && entry.visibility() != Visibility::Public {
                            return None;
                        }
                        entry.func_id()?
                    }
                };
                if globals.store.identity_eq_fid() != Some(fid) {
                    return None;
                }
                lhs.id() == rhs.id()
            }
        })
    }

    /// `!=` for a frameless body written in *scope*; see
    /// [`Self::eq_values_pure`].
    fn ne_values_pure(
        &mut self,
        globals: &mut Globals,
        lhs: Value,
        rhs: Value,
        is_func_call: bool,
        scope: PureScope,
    ) -> Option<bool> {
        // A scope with refinements may see another `!=`, and its `==` is
        // not the one the default `!=` calls: left to `cmp_ne_values`.
        if (scope == PureScope::Frame && self.in_refined_scope(globals))
            || globals
                .store
                .custom_neq(lhs.class(), Globals::class_version())
                .is_some()
        {
            return None;
        }
        self.eq_values_pure(globals, lhs, rhs, is_func_call, scope)
            .map(|b| !b)
    }
}

/// The pure `==` / `!=` helpers of one [`PureScope`]: [`cmp_eq_values`] /
/// [`cmp_ne_values`] where no Ruby code has to run, 0 (nothing raised)
/// where it would.
macro_rules! pure_eq_helpers {
    ($eq:ident, $ne:ident, $scope:expr) => {
        pub(crate) extern "C" fn $eq(
            vm: &mut Executor,
            globals: &mut Globals,
            lhs: Value,
            rhs: Value,
            is_func_call: bool,
        ) -> Option<Value> {
            vm.eq_values_pure(globals, lhs, rhs, is_func_call, $scope)
                .map(Value::bool)
        }

        pub(crate) extern "C" fn $ne(
            vm: &mut Executor,
            globals: &mut Globals,
            lhs: Value,
            rhs: Value,
            is_func_call: bool,
        ) -> Option<Value> {
            vm.ne_values_pure(globals, lhs, rhs, is_func_call, $scope)
                .map(Value::bool)
        }
    };
}

pure_eq_helpers!(cmp_eq_values_pure, cmp_ne_values_pure, PureScope::Frame);
pure_eq_helpers!(
    cmp_eq_values_pure_plain,
    cmp_ne_values_pure_plain,
    PureScope::Plain
);

/// The pure `==` (`ne` false) or `!=` helper answering for *scope*.
pub(crate) fn pure_eq_helper(scope: PureScope, ne: bool) -> crate::executor::BinaryOpFn {
    match (scope, ne) {
        (PureScope::Frame, false) => cmp_eq_values_pure,
        (PureScope::Frame, true) => cmp_ne_values_pure,
        (PureScope::Plain, false) => cmp_eq_values_pure_plain,
        (PureScope::Plain, true) => cmp_ne_values_pure_plain,
    }
}

// `==` / `!=` wrappers return the dispatched method's value as-is (the
// fast paths inside `eq_values` / `ne_values` produce booleans).
macro_rules! eq_values {
    ($op:ident) => {
        paste! {
            pub(crate) extern "C" fn [<cmp_ $op _values>](
                vm: &mut Executor,
                globals: &mut Globals,
                lhs: Value,
                rhs: Value,
                is_func_call: bool,
            ) -> Option<Value> {
                match vm.[<$op _values_vis>](globals, lhs, rhs, is_func_call) {
                    Ok(v) => Some(v),
                    Err(err) => {
                        vm.set_error(err);
                        None
                    }
                }
            }
        }
    };
    ($op1:ident, $($op2:ident),+) => {
        eq_values!($op1);
        eq_values!($($op2),+);
    };
}

eq_values!(eq, ne);

#[test]
fn cmp_values() {
    let mut globals = Globals::new(0, false, true);
    let mut vm = Executor::default();
    let pairs = [
        (Value::nil(), Value::nil(), true),
        (Value::nil(), Value::integer(100), false),
        (Value::nil(), Value::float(100.0), false),
        (Value::bool(true), Value::bool(true), true),
        (Value::bool(true), Value::bool(false), false),
        (Value::bool(true), Value::nil(), false),
        (Value::integer(100), Value::integer(100), true),
        (Value::integer(100), Value::integer(200), false),
        (Value::integer(100), Value::float(100.0), true),
        (Value::integer(100), Value::float(200.0), false),
        (Value::integer(100), Value::nil(), false),
        (Value::integer(100), Value::bool(true), false),
        (Value::integer(100), Value::bool(false), false),
        (Value::integer(100), Value::symbol(IdentId::TO_S), false),
        (Value::integer(100), Value::string_from_str("100"), false),
        (
            Value::symbol(IdentId::TO_S),
            Value::symbol(IdentId::TO_S),
            true,
        ),
        (
            Value::symbol(IdentId::TO_S),
            Value::symbol(IdentId::NAME),
            false,
        ),
    ];
    for (lhs, rhs, ans) in pairs {
        assert_eq!(
            ans,
            Executor::eq_values_bool(&mut vm, &mut globals, lhs, rhs).unwrap()
        );
        assert_eq!(
            ans,
            !Executor::ne_values_vis(&mut vm, &mut globals, lhs, rhs, true)
                .unwrap()
                .as_bool()
        );
    }
}

/// Plain `a === b` (the non-optimizable TEq opcode): a public-only call,
/// except when the receiver is the literal `self` — the call site's
/// func-call flag carries that, so `self === b` may reach a private `===`.
pub(crate) extern "C" fn cmp_teq_values(
    vm: &mut Executor,
    globals: &mut Globals,
    lhs: Value,
    rhs: Value,
    is_func_call: bool,
) -> Option<Value> {
    cmp_teq_values_impl(vm, globals, lhs, rhs, is_func_call)
}

/// `===` dispatch for the *optimizable* TEq opcode, which bytecodegen
/// only emits for case/when and rescue matching: CRuby dispatches
/// those `===` calls with funcall semantics, so a private `===` is
/// allowed regardless of the receiver (`is_func_call` is unused).
pub(crate) extern "C" fn cmp_teq_case_values(
    vm: &mut Executor,
    globals: &mut Globals,
    lhs: Value,
    rhs: Value,
    _is_func_call: bool,
) -> Option<Value> {
    cmp_teq_values_impl(vm, globals, lhs, rhs, true)
}

/// `===` for a `when` value of a `case` whose `when` values are all
/// literals (the CaseTEq opcode): CRuby compiles such a `case` to
/// `opt_case_dispatch`, which looks a key that is a special constant, a
/// Float, a Bignum or a String up in a table of the literals, by value,
/// and calls no `===` at all — unless the `===` of one of those classes
/// was ever replaced ([`Store::case_dispatch_enabled`]). So a redefined
/// `NilClass#==`, which `nil === 1` would call, is not asked. Any other
/// key is matched by calling `===`, as case/when does
/// ([`cmp_teq_case_values`]).
pub(crate) extern "C" fn cmp_teq_dispatch_values(
    vm: &mut Executor,
    globals: &mut Globals,
    lhs: Value,
    rhs: Value,
    _is_func_call: bool,
) -> Option<Value> {
    if globals.store.case_dispatch_enabled()
        && let Some(b) = case_dispatch_eq(lhs, rhs)
    {
        return Some(Value::bool(b));
    }
    cmp_teq_values_impl(vm, globals, lhs, rhs, true)
}

/// Whether the literal *lit* is the table entry `opt_case_dispatch`
/// finds for *key* — numbers by value (an integral Float on either side
/// is its Integer), Strings by content, the rest by identity — or `None`
/// for a key it does not look up.
fn case_dispatch_eq(lit: Value, key: Value) -> Option<bool> {
    let key_is_number = matches!(key.unpack(), RV::Fixnum(_) | RV::BigInt(_) | RV::Float(_));
    if let Some(key_str) = key.is_rstring_inner() {
        return Some(lit.is_rstring_inner().is_some_and(|l| *l == *key_str));
    }
    if !(key.is_packed_value() || key_is_number) {
        return None;
    }
    Some(num_eq(lit, key).unwrap_or_else(|| lit.id() == key.id()))
}

/// `===` dispatch for rescue-clause matching (the RescueTEq opcode):
/// the clause must be a Class or Module — CRuby raises TypeError
/// before any `===` dispatch — and the call itself has funcall
/// semantics like case/when (`is_func_call` is unused).
pub(crate) extern "C" fn cmp_teq_rescue_values(
    vm: &mut Executor,
    globals: &mut Globals,
    lhs: Value,
    rhs: Value,
    _is_func_call: bool,
) -> Option<Value> {
    if lhs.is_class_or_module().is_none() {
        vm.set_error(MonorubyErr::typeerr(
            "class or module required for rescue clause",
        ));
        return None;
    }
    cmp_teq_values_impl(vm, globals, lhs, rhs, true)
}

fn cmp_teq_values_impl(
    vm: &mut Executor,
    globals: &mut Globals,
    lhs: Value,
    rhs: Value,
    private_ok: bool,
) -> Option<Value> {
    if vm.dispatch_redefined_op(globals, lhs.class(), IdentId::_TEQ) {
        return vm
            .at_site(|vm| vm.invoke_method_site(globals, IdentId::_TEQ, private_ok, lhs, &[rhs]));
    }
    // See `cmp_values`: Integers that fit an `i128` compare there.
    if let (Some(l), Some(r)) = (lhs.as_i128(), rhs.as_i128()) {
        return Some(Value::bool(l == r));
    }
    let b = match (lhs.unpack(), rhs.unpack()) {
        (RV::Nil, RV::Nil) => true,
        (RV::Nil, _) => false,
        (RV::Symbol(lhs), RV::Symbol(rhs)) => lhs == rhs,
        (RV::Symbol(_), _) => false,
        (RV::Bool(lhs), RV::Bool(rhs)) => lhs == rhs,
        (RV::Bool(_), _) => false,
        (RV::Fixnum(_) | RV::BigInt(_) | RV::Float(_), _) => match num_eq(lhs, rhs) {
            Some(b) => b,
            // Reverse dispatch for Integer / Float === non-numeric
            None => return teq_reverse(vm, globals, lhs, rhs),
        },
        _ => {
            return vm.at_site(|vm| {
                vm.invoke_method_site(globals, IdentId::_TEQ, private_ok, lhs, &[rhs])
            });
        }
    };
    Some(Value::bool(b))
}

/// `Integer#===` / `Float#===` are their `==`: for an argument that is
/// no number, `rhs == lhs` as `num_equal` asks it, as a boolean.
fn teq_reverse(vm: &mut Executor, globals: &mut Globals, lhs: Value, rhs: Value) -> Option<Value> {
    match vm.at_site(|vm| vm.eq_reverse(globals, lhs, rhs, Some(IdentId::_TEQ))) {
        Ok(v) => Some(v),
        Err(err) => {
            vm.set_error(err);
            None
        }
    }
}

pub(crate) fn cmp_teq_values_bool(
    vm: &mut Executor,
    globals: &mut Globals,
    lhs: Value,
    rhs: Value,
) -> Result<bool> {
    if vm.dispatch_redefined_op(globals, lhs.class(), IdentId::_TEQ) {
        return vm
            .invoke_method_inner(globals, IdentId::_TEQ, lhs, &[rhs], None, None)
            .map(|v| v.as_bool());
    }
    // See `cmp_values`: Integers that fit an `i128` compare there.
    if let (Some(l), Some(r)) = (lhs.as_i128(), rhs.as_i128()) {
        return Ok(l == r);
    }
    let b = match (lhs.unpack(), rhs.unpack()) {
        (RV::Nil, RV::Nil) => true,
        (RV::Nil, _) => false,
        (RV::Symbol(lhs), RV::Symbol(rhs)) => lhs == rhs,
        (RV::Symbol(_), _) => false,
        (RV::Bool(lhs), RV::Bool(rhs)) => lhs == rhs,
        (RV::Bool(_), _) => false,
        (RV::Fixnum(_) | RV::BigInt(_) | RV::Float(_), _) => match num_eq(lhs, rhs) {
            Some(b) => b,
            // Reverse dispatch: try rhs == lhs
            None => {
                return Ok(vm
                    .eq_reverse(globals, lhs, rhs, Some(IdentId::_TEQ))?
                    .as_bool());
            }
        },
        _ => {
            return vm
                .invoke_method_inner(globals, IdentId::_TEQ, lhs, &[rhs], None, None)
                .map(|v| v.as_bool());
        }
    };
    Ok(b)
}

/// How the process ends for an error of its exit sequence (CRuby's
/// `exiting_split`).
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum ExitBy {
    /// With this status: a `SystemExit`'s own, 1 for any other error.
    Status(i32),
    /// Killed by this signal, as a `SignalException` that nothing
    /// rescued ends it.
    Signal(i32),
}

/// An error of the scheduler's `close`, the EXIT trap or an `at_exit`
/// handler ([`Executor::run_at_exit_handlers`]).
struct ExitSequenceError {
    /// The exception, rooted on the temp stack.
    exception: Value,
    by: ExitBy,
    /// What its report is made of, where it has one.
    report: Option<MonorubyErr>,
}

impl ExitSequenceError {
    /// The report, with the causes that are not in `shown`: through
    /// `$stderr` where the program replaced it, as every report.
    fn report(&self, vm: &mut Executor, globals: &mut Globals, shown: &mut Vec<u64>) {
        if let Some(report) = &self.report
            && !globals.report_through_replaced_stderr(vm, report, shown)
        {
            report.show_error_message_and_unshown_causes(&globals.store, shown);
        }
    }
}

/// How many dead objects' finalizers one safepoint has to run before it
/// asks for another collection (`Executor::run_pending_finalizers`): an
/// eighth of the cells a collection's budget of pages holds.
const FINALIZER_BATCH_FOR_GC: usize = 16_384;

impl Executor {
    /// Run the `Kernel#at_exit` handlers (LIFO) at program termination.
    /// Invoked once from `Globals::run` after the script body finishes,
    /// regardless of how it finished, and before the other threads are
    /// killed; [`Self::run_finalizers`] follows once they are gone.
    ///
    /// Each handler is dispatched via `#call`, matching CRuby: at_exit
    /// blocks are Procs.
    ///
    /// The order is CRuby's `rb_ec_teardown`: the main thread's fiber
    /// scheduler is closed, what `Signal.trap(:EXIT)` set runs, then the
    /// handlers. An error in any of them does not stop the others:
    ///
    /// - The scheduler's is reported at once, as an uncaught exception
    ///   is, and is `$!` from then on.
    /// - The trap's is kept until the handlers are through and reported
    ///   then, with its `#cause` chain (which starts at the exception the
    ///   program ended with, the trap's `$!`). The handlers see no `$!`
    ///   at all after it, not even the program's.
    /// - A handler's is reported at once and is `$!` for the handlers
    ///   that follow. Its causes are shown, up to the exception that was
    ///   `$!` before it and to any cause an earlier handler's report
    ///   showed (`rb_ec_exec_end_proc`).
    ///
    /// A `SystemExit` has no report, nor has a plain `SignalException`.
    ///
    /// What is returned is how the process ends for the *last* of these
    /// errors (`None`: there was none, the script's own end decides): the
    /// trap's when it raised, whatever the handlers did after it, else
    /// the last handler's, else the scheduler's. CRuby takes it from the
    /// `$!` the sequence leaves behind (`rb_ec_cleanup`, `mode0`).
    pub(crate) fn run_at_exit_handlers(&mut self, globals: &mut Globals) -> Option<ExitBy> {
        // The exceptions are in Rust locals across Ruby calls.
        let root_len = self.temp_len();
        let mut last = None;
        if let Err(err) = crate::builtins::close_scheduler(self, globals) {
            let err = self.exit_sequence_error(globals, err);
            err.report(self, globals, &mut vec![]);
            self.set_errinfo(err.exception);
            last = Some(err.by);
        }
        let call = IdentId::get_id("call");
        // What `Signal.trap(:EXIT)` set runs before the at_exit handlers
        // (CRuby order), once: a handler is called with the pseudo-
        // signal's number, a String command is evaluated.
        use crate::codegen::signal_table::SignalDisposition;
        let trap_res = match std::mem::replace(&mut globals.exit_trap, SignalDisposition::Default) {
            SignalDisposition::Command(command) => {
                // Only a compiled poll has to wait.
                let scope = self.trap_command_scope(globals, PollSite::Runtime).unwrap();
                self.eval_trap_command(globals, command, scope)
            }
            SignalDisposition::Handler(handler) => {
                let signo = Value::integer(0);
                self.invoke_method_inner(globals, call, handler, &[signo], None, None)
            }
            _ => Ok(Value::nil()),
        };
        let trap_error = match trap_res {
            Ok(_) => None,
            Err(err) => {
                // Made an exception while `$!` is still what the trap
                // saw: that is its cause.
                let err = self.exit_sequence_error(globals, err);
                self.set_errinfo(Value::nil());
                Some(err)
            }
        };
        // The exceptions a handler's report does not show as causes.
        let mut shown = vec![];
        // at_exit handlers run in reverse registration order.
        while let Some(handler) = globals.at_exit_handlers.pop() {
            if let Err(err) = self.invoke_method_inner(globals, call, handler, &[], None, None) {
                let before = self.errinfo();
                let err = self.exit_sequence_error(globals, err);
                if !before.is_nil() {
                    shown.push(before.id());
                }
                err.report(self, globals, &mut shown);
                // `$!` for the handlers that remain (the `$!.message`
                // at_exit specs rely on it), the SystemExit of an `exit`
                // in a handler included.
                self.set_errinfo(err.exception);
                last = Some(err.by);
            }
        }
        if let Some(err) = trap_error {
            err.report(self, globals, &mut vec![]);
            last = Some(err.by);
        }
        self.temp_clear(root_len);
        last
    }

    /// An error of the exit sequence as the exception it is, which is
    /// left on the temp stack: its cause is the `$!` of this moment, and
    /// the texts of its report are rendered while Ruby can still run
    /// ([`MonorubyErr::render_report_messages`]).
    fn exit_sequence_error(
        &mut self,
        globals: &mut Globals,
        err: MonorubyErr,
    ) -> ExitSequenceError {
        let exit_status = match err.kind() {
            MonorubyErrKind::SystemExit(status) => Some(*status as i32),
            _ => None,
        };
        self.set_error(err);
        let exception = self.take_ex_obj(globals);
        self.temp_push(exception);
        if let Some(status) = exit_status {
            return ExitSequenceError {
                exception,
                by: ExitBy::Status(status),
                report: None,
            };
        }
        let report = MonorubyErr::new_from_exception(exception.is_exception().unwrap())
            .with_original(exception);
        // CRuby's `exiting_split`: a signal exception ends the process
        // by its signal, with a report unless it is a plain one.
        let (by, shows) = match report.signal_exception_signo(&globals.store) {
            Some((signo, is_interrupt)) => (ExitBy::Signal(signo), is_interrupt),
            None => (ExitBy::Status(1), true),
        };
        if shows {
            MonorubyErr::render_report_messages(self, globals, exception);
        }
        ExitSequenceError {
            exception,
            by,
            report: shows.then_some(report),
        }
    }

    /// Run the `ObjectSpace` finalizers at program termination — last,
    /// after the `at_exit` handlers and after the other threads have
    /// been killed (CRuby: `rb_objspace_call_finalizer`, after
    /// `rb_thread_terminate_all`). Finalizers may be any callable (Proc,
    /// Method, or an object with `call`) and receive the object's id; an
    /// error is reported and does not affect the exit status.
    pub(crate) fn run_finalizers(&mut self, globals: &mut Globals) {
        // From here on nothing starts a run from a safepoint: what a
        // collection inside a finalizer finds dead is run below, after
        // that finalizer.
        globals.finalizers.set_running(true);
        self.drain_pending_finalizers(globals, PollSite::Runtime);
        let call = IdentId::get_id("call");
        // Object by object, in the order the objects were first given a
        // finalizer, and each object's finalizers in the order they were
        // defined (CRuby's order). An entry leaves the table only when its
        // turn comes, so a finalizer that runs earlier can still add to
        // it or undefine it; what a finalizer defines for an object whose
        // turn has passed, or for a new one, runs in the next round.
        while !globals.finalizers.is_empty() {
            for (seq, key) in globals.finalizers.order() {
                let Some((obj, callables)) = globals.finalizers.take(seq, key) else {
                    continue;
                };
                // Out of the table, nothing else may hold them: root the
                // object and the finalizers still to run.
                let temp = self.temp_len();
                self.temp_push(obj);
                for callable in &callables {
                    self.temp_push(*callable);
                }
                let arg = Value::integer(globals.object_id(obj) as i64);
                for callable in callables {
                    if let Err(err) =
                        self.invoke_method_inner(globals, call, callable, &[arg], None, None)
                    {
                        self.report_finalizer_error(globals, callable, err);
                    }
                }
                self.temp_clear(temp);
                self.drain_pending_finalizers(globals, PollSite::Runtime);
            }
        }
    }

    /// Run the finalizers of the objects a collection found dead. Called
    /// at the safepoint that ran the collection (`execute_gc`), never
    /// inside it; a finalizer is any Ruby code, and what it raises stops
    /// only itself (CRuby: `finalize_deferred`). *site* is that safepoint:
    /// the frame that polls is the finalizers' caller there.
    pub(crate) fn run_pending_finalizers(&mut self, globals: &mut Globals, site: PollSite) {
        if globals.finalizers.running() || !globals.finalizers.has_pending() {
            return;
        }
        globals.finalizers.set_running(true);
        let ran = self.drain_pending_finalizers(globals, site);
        globals.finalizers.set_running(false);
        // The objects just finalized are garbage now, but the collection
        // that found them dead had to keep them. A large batch of them
        // pins a cell in every page they were allocated from, so no page
        // empties and the heap grows by a collection's budget each time.
        // Collect again soon; there is little to mark.
        if ran >= FINALIZER_BATCH_FOR_GC {
            crate::alloc::request_gc(false);
        }
    }

    /// Run the queue of dead objects' finalizers to its end, and answer
    /// how many objects that was.
    fn drain_pending_finalizers(&mut self, globals: &mut Globals, site: PollSite) -> usize {
        if !globals.finalizers.has_pending() {
            return 0;
        }
        // `$!` belongs to the code the safepoint interrupted.
        let errinfo = self.errinfo();
        let temp = self.temp_len();
        self.temp_push(errinfo);
        let call = IdentId::get_id("call");
        let mut ran = 0;
        while let Some((obj, callables)) = globals.finalizers.start_next() {
            ran += 1;
            let arg = Value::integer(globals.object_id(obj) as i64);
            for callable in callables {
                if let Err(err) = self.at_poll_site(site, |vm| {
                    vm.invoke_method_inner(globals, call, callable, &[arg], None, None)
                }) {
                    self.report_finalizer_error(globals, callable, err);
                }
            }
        }
        globals.finalizers.finish();
        self.set_errinfo(errinfo);
        self.temp_clear(temp);
        ran
    }

    /// Report what a finalizer raised, as CRuby's `run_finalizer` does:
    /// `rb_warn("Exception in finalizer %+"PRIsVALUE, finalizer)`, then
    /// the exception as an uncaught one is reported (`rb_ec_error_print`:
    /// its `detailed_message`, backtrace and causes). Any exception is
    /// reported, a `SystemExit` and an uncaught `throw` too, and the
    /// finalizers after it still run. Nothing is said under
    /// `$VERBOSE = nil`.
    fn report_finalizer_error(&mut self, globals: &mut Globals, callable: Value, err: MonorubyErr) {
        let verbose = globals
            .get_gvar(IdentId::get_id("$VERBOSE"))
            .is_some_and(|v| !v.is_nil());
        if !verbose {
            return;
        }
        let temp = self.temp_len();
        err.for_each_value(|v| self.temp_push(v));
        // `rb_inspect`: the `inspect`, and the `to_s` of an answer that is
        // no String. One that raises names the finalizer the plain way
        // (CRuby loses the whole report to that exception).
        let inspect = self
            .invoke_method_inner(globals, IdentId::INSPECT, callable, &[], None, None)
            .and_then(|v| match v.is_rstring() {
                Some(_) => Ok(v),
                None => self.invoke_method_inner(globals, IdentId::TO_S, v, &[], None, None),
            })
            .ok()
            .and_then(|v| v.is_rstring())
            .and_then(|s| s.to_str().map(|s| s.to_string()).ok())
            .unwrap_or_else(|| callable.inspect(&globals.store));
        let msg = format!("warning: Exception in finalizer {inspect}");
        let located = self
            .finalizer_warning_location(globals)
            .map_or(msg.clone(), |loc| format!("{loc}: {msg}"));
        let _ = self.ruby_warn(globals, &located);
        // A `return` / `break` out of the finalizer's frame is no
        // exception object.
        if !matches!(
            err.kind(),
            MonorubyErrKind::MethodReturn(..) | MonorubyErrKind::BlockBreak(..)
        ) {
            self.set_error(err);
            // The backtrace goes on into the code the safepoint
            // interrupted, as far as the frames below tell.
            if self.cfp.is_some() {
                self.complete_backtrace_for_rescue(globals);
            }
            let obj = self.take_ex_obj(globals);
            self.temp_push(obj);
            MonorubyErr::render_report_messages(self, globals, obj);
            let err =
                MonorubyErr::new_from_exception(obj.is_exception().unwrap()).with_original(obj);
            if !globals.report_through_replaced_stderr(self, &err, &mut vec![]) {
                err.show_error_message_and_all_loc(&globals.store);
            }
        }
        self.temp_clear(temp);
    }

    /// Where `rb_warn` says a finalizer's warning comes from: the Ruby
    /// code the safepoint interrupted, or the program's name alone when
    /// the finalizers run at exit, with no Ruby frame left.
    fn finalizer_warning_location(&self, globals: &Globals) -> Option<String> {
        if self.cfp.is_some()
            && let Some(loc) = self.nearest_caller_location(&globals.store)
        {
            return Some(loc);
        }
        globals
            .get_gvar(IdentId::get_id("$0"))
            .and_then(|v| v.is_rstring())
            .and_then(|s| s.to_str().map(|s| s.to_string()).ok())
    }

    /// Emit a Ruby warning: CRuby's `rb_warn`. Once `builtins/*.rb` has
    /// loaded it goes through `Kernel#__rb_warn`, which is silent under
    /// `$VERBOSE = nil` and hands the message to `Warning.warn` (#2415).
    /// During bootstrap the message is written to `$stderr` as it is.
    pub(crate) fn ruby_warn(&mut self, globals: &mut Globals, msg: &str) -> Result<()> {
        let main = globals.main_object;
        let rb_warn = IdentId::get_id("__rb_warn");
        if globals.store.check_method(main, rb_warn).is_some() {
            let msg_val = Value::string(msg.to_string());
            self.invoke_method_inner(globals, rb_warn, main, &[msg_val], None, None)?;
            return Ok(());
        }
        let stderr_id = IdentId::get_id("$stderr");
        let stderr = globals.get_gvar(stderr_id).unwrap_or(Value::nil());
        let write_id = IdentId::get_id("write");
        let msg_val = Value::string(format!("{}\n", msg));
        self.invoke_method_inner(globals, write_id, stderr, &[msg_val], None, None)?;
        Ok(())
    }

    /// Emit a `:deprecated`-category warning. `msg` is printed verbatim
    /// (include any `warning: ` prefix). Routed through
    /// `Kernel#__warn_deprecated` so CRuby's gating applies: silent
    /// unless `Warning[:deprecated]` is enabled — mspec turns it on, so
    /// `should complain` still sees it, while a fresh command-line
    /// subprocess (e.g. `-naF:` autosplit) leaves it off and stays quiet.
    /// Silent during bootstrap, before the helper is defined.
    pub(crate) fn warn_deprecated(&mut self, globals: &mut Globals, msg: &str) -> Result<()> {
        let main = globals.main_object;
        if globals
            .store
            .check_method(main, IdentId::get_id("__warn_deprecated"))
            .is_none()
        {
            return Ok(());
        }
        let msg_val = Value::string(msg.to_string());
        self.invoke_method_inner(
            globals,
            IdentId::get_id("__warn_deprecated"),
            main,
            &[msg_val],
            None,
            None,
        )?;
        Ok(())
    }

    /// Emit CRuby's `:performance` warning for every basic operation
    /// redefined since the last call — "Redefining 'Integer#+' disables
    /// interpreter and JIT optimizations" (`rb_free_method_entry` /
    /// `rb_vm_check_redefinition_opt_method`). Like CRuby it goes
    /// through `Warning.warn`, so it is silent unless
    /// `Warning[:performance]` is on and an override sees it.
    ///
    /// `loc` is the `"file:line"` of the definition that did it; without
    /// one the message goes out bare, as `warn` does past the stack top.
    pub(crate) fn warn_redefined_basic_ops(
        &mut self,
        globals: &mut Globals,
        loc: Option<String>,
    ) -> Result<()> {
        let pairs = globals.store.take_basic_op_warnings();
        if pairs.is_empty() {
            return Ok(());
        }
        // Nothing is ever queued before `arm_basic_ops`, which runs once
        // `builtins/*.rb` — `__warn_performance` among them — has
        // loaded, so the helper is always there by the time a pair
        // arrives.
        let main = globals.main_object;
        let prefix = loc.map_or_else(String::new, |loc| format!("{loc}: "));
        for (class_id, name) in pairs {
            let class_name = globals.store.get_class_name(class_id);
            let msg = format!(
                "{prefix}warning: Redefining '{class_name}#{name}' disables interpreter and JIT optimizations"
            );
            let msg_val = Value::string(msg);
            self.invoke_method_inner(
                globals,
                IdentId::get_id("__warn_performance"),
                main,
                &[msg_val],
                None,
                None,
            )?;
        }
        Ok(())
    }

    ///
    /// The `(source, loc)` of the Ruby (iseq) frame that called the
    /// current native builtin, at its call site.
    ///
    /// Unlike [`Self::nearest_caller_location`] this takes the *first*
    /// Ruby caller whether or not it is one of the interpreter's own
    /// `builtins/` files: what it answers is where a definition was
    /// written, not who to blame for a warning, and an `attr_accessor`
    /// in an internal file was still written there. Returns `None` when
    /// no iseq caller is found.
    ///
    pub(crate) fn nearest_caller_site(&self, store: &Store) -> Option<(SourceInfoRef, Loc)> {
        // Same walk as `nearest_caller_location` — see there for the
        // call-site pc mechanics.
        let mut inner_cfp = self.cfp();
        let mut cfp = inner_cfp.prev()?;
        loop {
            let func_id = cfp.lfp().func_id();
            if let Some(iseq_id) = store[func_id].is_iseq() {
                let info = &store[iseq_id];
                let loc = {
                    let slot = inner_cfp.caller_pc_slot();
                    if slot != 0
                        && slot % 8 == 0
                        && let Some(pc) =
                            unsafe { crate::bytecode::BytecodePtr::from_raw(slot as *mut _) }
                        && info.contains_pc(pc)
                    {
                        info.sourcemap[info.get_pc_index(Some(pc)).to_usize()]
                    } else {
                        info.loc
                    }
                };
                return Some((info.sourceinfo.clone(), loc));
            }
            inner_cfp = cfp;
            cfp = cfp.prev()?;
        }
    }

    ///
    /// The `"file:line"` of the nearest Ruby (iseq) caller of the current
    /// native builtin frame.
    ///
    /// Used for CRuby-style warnings that prefix the caller's location
    /// (e.g. `Array#inject`'s "given block not used", emitted with an
    /// implicit `uplevel: 1`). Returns `None` when no iseq caller is found.
    ///
    pub(crate) fn nearest_caller_location(&self, store: &Store) -> Option<String> {
        // Walk callers via each inner frame's saved call-site pc, exactly
        // like `Kernel#caller` / `complete_backtrace_for_rescue`, skipping
        // native frames until the first Ruby (iseq) caller. Iseq frames
        // from the interpreter's own `builtins/` tree (svar-transparent,
        // e.g. the Ruby `Class#new` trampoline) are skipped too: CRuby
        // implements those methods in C, so its warnings attribute to the
        // user frame beneath them. They are only a fallback when no
        // non-internal Ruby caller exists (bootstrap code).
        let mut inner_cfp = self.cfp();
        let mut cfp = inner_cfp.prev()?;
        let mut internal_fallback: Option<String> = None;
        loop {
            let func_id = cfp.lfp().func_id();
            if let Some(iseq_id) = store[func_id].is_iseq() {
                let info = &store[iseq_id];
                let loc = {
                    let slot = inner_cfp.caller_pc_slot();
                    if slot != 0
                        && slot % 8 == 0
                        && let Some(pc) =
                            unsafe { crate::bytecode::BytecodePtr::from_raw(slot as *mut _) }
                        && info.contains_pc(pc)
                    {
                        info.sourcemap[info.get_pc_index(Some(pc)).to_usize()]
                    } else {
                        info.loc
                    }
                };
                let location = format!(
                    "{}:{}",
                    info.sourceinfo.file_name(),
                    info.sourceinfo.get_line(&loc)
                );
                // Internal builtins stand in for CRuby's C frames, which
                // carry no source location of their own.
                if !store[func_id].meta().is_internal_builtin() {
                    return Some(location);
                }
                if internal_fallback.is_none() {
                    internal_fallback = Some(location);
                }
            }
            inner_cfp = cfp;
            match cfp.prev() {
                Some(prev) => cfp = prev,
                None => return internal_fallback,
            }
        }
    }

    ///
    /// Like [`Self::ruby_warn`], but prefixes the message with the nearest
    /// Ruby caller's `"file:line: "` (CRuby's `rb_warn` / `warn(uplevel: 1)`
    /// behaviour). Falls back to the bare message when no caller is found.
    ///
    pub(crate) fn ruby_warn_caller(&mut self, globals: &mut Globals, msg: &str) -> Result<()> {
        match self.nearest_caller_location(&globals.store) {
            Some(loc) => self.ruby_warn(globals, &format!("{loc}: {msg}")),
            None => self.ruby_warn(globals, msg),
        }
    }

    ///
    /// [`Self::ruby_warn_caller`] in the `:deprecated` category
    /// ([`Self::warn_deprecated`]).
    ///
    pub(crate) fn warn_deprecated_caller(
        &mut self,
        globals: &mut Globals,
        msg: &str,
    ) -> Result<()> {
        // `$;` and `$,` are asked about by every `split` and `join` of a
        // program that sets them (`ruby -F`): with the category off, as
        // it is by default, no location is looked up.
        if !globals.warning_category_enabled(WarningCategory::Deprecated) {
            return Ok(());
        }
        match self.nearest_caller_location(&globals.store) {
            Some(loc) => self.warn_deprecated(globals, &format!("{loc}: {msg}")),
            None => self.warn_deprecated(globals, msg),
        }
    }

    pub(crate) fn compare_values(
        &mut self,
        globals: &mut Globals,
        lhs: Value,
        rhs: Value,
    ) -> Result<std::cmp::Ordering> {
        self.compare_values_inner(globals, lhs, rhs)?
            // `cmperr` is CRuby's `rb_cmperr`, which names the argument by
            // class unless it is an immediate or a Float: `[1, "a"].min`
            // reports "comparison of String with 1 failed", not the
            // argument's `to_s` (which read as an unquoted `a`).
            .ok_or_else(|| cmperr(&globals.store, lhs, rhs))
    }

    pub(crate) fn compare_values_inner(
        &mut self,
        globals: &mut Globals,
        lhs: Value,
        rhs: Value,
    ) -> Result<Option<std::cmp::Ordering>> {
        use std::cmp::Ordering;
        // The arms below answer `<=>` for the immediate/String classes
        // without a lookup, which is only sound while nobody replaced the
        // builtin — the `(class, "<=>")` pairs in `BASIC_OP_DEFS` are what
        // license it. A redefinition anywhere arms the flag; only then is
        // the receiver's own pair worth checking. (Before this check
        // `[3,1,2].sort` kept comparing fixnums directly through a
        // redefined `Integer#<=>`, where CRuby raises.)
        if self.dispatch_redefined_op(globals, lhs.class(), IdentId::_CMP) {
            return Ok(self.dispatch_cmp(globals, lhs, rhs)?);
        }
        // Two 128-bit Integers (fixnums or inline Bignums) compare as
        // `i128`, before `unpack` would ask either for a `BigInt`.
        if let (Some(l), Some(r)) = (lhs.as_i128(), rhs.as_i128()) {
            return Ok(Some(l.cmp(&r)));
        }
        let res = match (lhs.unpack(), rhs.unpack()) {
            (RV::Nil, RV::Nil) => Some(Ordering::Equal),
            (RV::Nil, _) => None,
            (RV::Symbol(lhs), RV::Symbol(rhs)) => Some(lhs.compare(&rhs)),
            (RV::Symbol(_), _) => None,
            (RV::Bool(lhs), RV::Bool(rhs)) if lhs == rhs => Some(Ordering::Equal),
            (RV::Bool(_), _) => None,
            // What cannot coerce an Integer or a Float is not comparable
            // with one. Anything else — a Rational, a Complex, an object
            // with a `coerce` — is for the number's own `<=>` to decide
            // (`[3, 2r, 1].sort`, `(1..2r)`).
            (
                RV::Fixnum(_) | RV::BigInt(_) | RV::Float(_),
                RV::Nil | RV::Bool(_) | RV::Symbol(_) | RV::String(_),
            ) => None,
            (
                RV::Fixnum(_) | RV::BigInt(_) | RV::Float(_),
                RV::Fixnum(_) | RV::BigInt(_) | RV::Float(_),
            ) => num_cmp(lhs, rhs).unwrap(),
            // `String#<=>` is a byte compare with an encoding tie-break —
            // no Ruby code runs for a String pair, so answering it here
            // saves the dispatch every comparison of a string sort paid.
            //
            // Only for two operands that are exactly `String`, as CRuby's
            // `OPTIMIZED_CMP` asks (`RBASIC_CLASS(a) == rb_cString`): a
            // subclass, or a String with a singleton class, may have a
            // `<=>` of its own, which the (String, `<=>`) pair checked
            // above says nothing about (#2628).
            (RV::String(l), RV::String(r))
                if lhs.class() == STRING_CLASS && rhs.class() == STRING_CLASS =>
            {
                Some(crate::builtins::string::string_byte_then_encoding_cmp(l, r))
            }
            _ => return Ok(self.dispatch_cmp(globals, lhs, rhs)?),
        };
        Ok(res)
    }

    ///
    /// `lhs <=> rhs` through a real dispatch, with CRuby's `rb_cmpint`
    /// reading of the result (anything but -1/0/1 is "not comparable").
    ///
    fn dispatch_cmp(
        &mut self,
        globals: &mut Globals,
        lhs: Value,
        rhs: Value,
    ) -> Result<Option<std::cmp::Ordering>> {
        let res = self.invoke_method_inner(globals, IdentId::_CMP, lhs, &[rhs], None, None)?;
        if res.is_nil() {
            return Ok(None);
        }
        // `rb_cmpint` reads the *sign*, so a comparator returning ±5 (or a
        // Bignum, or anything that can compare itself with 0) orders just
        // as one returning ±1 does. Reading only -1/0/1 made
        // `[W.new(2), W.new(1)].sort` raise where CRuby sorts, whenever
        // `W#<=>` returned a difference rather than a unit.
        //
        // A `nil` answer — the "these two are not comparable" one, which
        // `<=>` reports as `nil` rather than by raising — was returned
        // above, so anything `cmpint` raises while reading the sign of a
        // non-`nil` result is a real error and propagates. CRuby does the
        // same: a comparator returning a String raises from the `res > 0`
        // inside `rb_cmpint` ("comparison of String with 0 failed"), and
        // that error is what the caller sees.
        Ok(Some(self.cmpint(globals, res, lhs, rhs)?))
    }
}

///
/// `lhs <=> rhs` for a `String` receiver, for compiled code that resolved
/// the call to the builtin `String#<=>` and holds the guards for it
/// (`JitContext::string_cmp3`): the receiver is exactly a `String` and
/// its `<=>` is the builtin. A String argument of any class is compared
/// here, as `rb_str_cmp_m` compares it, without asking it; for any other
/// argument (one with a `to_str` and a `<=>` of its own, say) the method
/// is called, as the call instruction would have.
///
pub(crate) extern "C" fn string_cmp_values(
    vm: &mut Executor,
    globals: &mut Globals,
    lhs: Value,
    rhs: Value,
    is_func_call: bool,
) -> Option<Value> {
    if let (Some(l), Some(r)) = (lhs.is_rstring_inner(), rhs.is_rstring_inner()) {
        return Some(Value::from_ord(
            crate::builtins::string::string_byte_then_encoding_cmp(l, r),
        ));
    }
    vm.invoke_method_at_site(globals, IdentId::_CMP, is_func_call, lhs, &[rhs])
}

///
/// `lhs <=> rhs` for two numbers (Integer or Float, either way round) as
/// the builtin `Integer#<=>` / `Float#<=>` answers it, and 0 — nothing
/// raised — for any other argument, which takes Ruby code to answer
/// (`coerce`): the residual arm of an inlined `<=>` in a frameless body
/// (`JitContext::cmp3_dispatch`), which deopts on the 0. The site's
/// guards say that the receiver's `<=>` is the builtin.
///
pub(crate) extern "C" fn cmp_values_pure(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lhs: Value,
    rhs: Value,
    _is_func_call: bool,
) -> Option<Value> {
    num_cmp(lhs, rhs).map(|ord| ord.map_or(Value::nil(), Value::from_ord))
}

/// Guarded entry for callers that skipped the method lookup. See
/// [`neg_value_raw`] for why the implementation cannot carry this itself.
pub(crate) extern "C" fn neg_value(
    vm: &mut Executor,
    globals: &mut Globals,
    lhs: Value,
    is_func_call: bool,
) -> Option<Value> {
    if vm.dispatch_redefined_op(globals, lhs.class(), IdentId::_UMINUS) {
        return vm.invoke_method_at_site(globals, IdentId::_UMINUS, is_func_call, lhs, &[]);
    }
    neg_value_raw(vm, globals, lhs, is_func_call)
}

/// The body of the builtin `Integer#-@` / `Float#-@`. Reached only through
/// a real lookup, so it must not re-dispatch `-@` on the basic-op flag —
/// an alias of the original would otherwise recurse forever.
pub(crate) extern "C" fn neg_value_raw(
    vm: &mut Executor,
    globals: &mut Globals,
    lhs: Value,
    is_func_call: bool,
) -> Option<Value> {
    let v = match lhs.unpack() {
        RV::Fixnum(lhs) => match lhs.checked_neg() {
            Some(lhs) => Value::integer(lhs),
            None => Value::bigint(-BigInt::from(lhs)),
        },
        // An inline Bignum negates in `i128` (`as_i128` precedes `unpack`
        // so the object is not asked for a `BigInt`).
        _ if let Some(l) = lhs.as_i128()
            && let Some(n) = l.checked_neg() =>
        {
            Value::from_i128(n)
        }
        RV::BigInt(lhs) => Value::bigint(-lhs),
        RV::Float(lhs) => Value::float(-lhs),
        RV::Complex(c) => {
            let (re, im) = (c.re, c.im);
            let is_builtin_real =
                |v: Value| matches!(v.unpack(), RV::Fixnum(_) | RV::BigInt(_) | RV::Float(_));
            if is_builtin_real(re.get()) && is_builtin_real(im.get()) {
                Value::complex(-re, -im)
            } else {
                // Custom Numeric components: dispatch `-@` to each part via
                // `Complex#-@` (`neg_op`, not `neg_value`), so no recursion.
                return vm.invoke_method_at_site(globals, IdentId::_UMINUS, is_func_call, lhs, &[]);
            }
        }
        _ => {
            return vm.invoke_method_at_site(globals, IdentId::_UMINUS, is_func_call, lhs, &[]);
        }
    };
    Some(v)
}

/// Guarded entry for callers that skipped the method lookup. See
/// [`neg_value_raw`].
pub(crate) extern "C" fn pos_value(
    vm: &mut Executor,
    globals: &mut Globals,
    lhs: Value,
    is_func_call: bool,
) -> Option<Value> {
    if vm.dispatch_redefined_op(globals, lhs.class(), IdentId::_UPLUS) {
        return vm.invoke_method_at_site(globals, IdentId::_UPLUS, is_func_call, lhs, &[]);
    }
    pos_value_raw(vm, globals, lhs, is_func_call)
}

/// The body of the builtin `+@`. See [`neg_value_raw`].
pub(crate) extern "C" fn pos_value_raw(
    vm: &mut Executor,
    globals: &mut Globals,
    lhs: Value,
    is_func_call: bool,
) -> Option<Value> {
    let v = match lhs.unpack() {
        RV::Fixnum(lhs) => Value::integer(lhs),
        RV::BigInt(lhs) => Value::bigint(lhs.clone()),
        RV::Float(lhs) => Value::float(lhs),
        _ => {
            return vm.invoke_method_at_site(globals, IdentId::_UPLUS, is_func_call, lhs, &[]);
        }
    };
    Some(v)
}

/// Guarded entry for callers that skipped the method lookup. See
/// [`neg_value_raw`].
pub(crate) extern "C" fn not_value(
    vm: &mut Executor,
    globals: &mut Globals,
    lhs: Value,
    is_func_call: bool,
) -> Option<Value> {
    if vm.dispatch_redefined_op(globals, lhs.class(), IdentId::_NOT) {
        return vm.invoke_method_at_site(globals, IdentId::_NOT, is_func_call, lhs, &[]);
    }
    not_value_raw(vm, globals, lhs, is_func_call)
}

/// The body of the builtin `!`. See [`neg_value_raw`].
pub(crate) extern "C" fn not_value_raw(
    vm: &mut Executor,
    globals: &mut Globals,
    lhs: Value,
    is_func_call: bool,
) -> Option<Value> {
    let v = match lhs.unpack() {
        RV::Fixnum(_)
        | RV::BigInt(_)
        | RV::Float(_)
        | RV::String(_)
        | RV::Symbol(_)
        | RV::Complex(_)
        | RV::Bool(true) => Value::bool(false),
        RV::Bool(false) | RV::Nil => Value::bool(true),
        _ => {
            return vm.invoke_method_at_site(globals, IdentId::_NOT, is_func_call, lhs, &[]);
        }
    };
    Some(v)
}

/// Guarded entry for callers that skipped the method lookup. See
/// [`neg_value_raw`].
pub(crate) extern "C" fn bitnot_value(
    vm: &mut Executor,
    globals: &mut Globals,
    lhs: Value,
    is_func_call: bool,
) -> Option<Value> {
    if vm.dispatch_redefined_op(globals, lhs.class(), IdentId::_BNOT) {
        return vm.invoke_method_at_site(globals, IdentId::_BNOT, is_func_call, lhs, &[]);
    }
    bitnot_value_raw(vm, globals, lhs, is_func_call)
}

/// The body of the builtin `Numeric#~`. See [`neg_value_raw`].
pub(crate) extern "C" fn bitnot_value_raw(
    vm: &mut Executor,
    globals: &mut Globals,
    lhs: Value,
    is_func_call: bool,
) -> Option<Value> {
    let v = match lhs.unpack() {
        RV::Fixnum(lhs) => Value::integer(!lhs),
        _ if let Some(l) = lhs.as_i128() => Value::from_i128(!l),
        RV::BigInt(lhs) => Value::bigint(!lhs),
        _ => {
            return vm.invoke_method_at_site(globals, IdentId::_BNOT, is_func_call, lhs, &[]);
        }
    };
    Some(v)
}

pub(crate) fn integer_index1(
    vm: &mut Executor,
    globals: &mut Globals,
    base: Value,
    index: Value,
) -> Result<Value> {
    // Handle Integer#[Range]
    if let Some(range) = index.is_range() {
        let start_val = range.start();
        let end_val = range.end();
        let exclude_end = range.exclude_end();

        // Check for Float::INFINITY in range boundaries
        fn check_float_domain(val: Value, globals: &Globals) -> Result<()> {
            if let Some(f) = val.try_float() {
                if f.is_infinite() || f.is_nan() {
                    let msg = if f.is_nan() {
                        "NaN".to_string()
                    } else if f > 0.0 {
                        "Infinity".to_string()
                    } else {
                        "-Infinity".to_string()
                    };
                    let class_id = globals
                        .store
                        .get_constant_noautoload(OBJECT_CLASS, IdentId::get_id("FloatDomainError"))
                        .map(|v| v.as_class_id());
                    return Err(match class_id {
                        Some(cid) => MonorubyErr::new(MonorubyErrKind::Other(cid), msg),
                        None => MonorubyErr::rangeerr(msg),
                    });
                }
            }
            Ok(())
        }
        check_float_domain(start_val, globals)?;
        check_float_domain(end_val, globals)?;

        let is_beginless = start_val.is_nil();
        let is_endless = end_val.is_nil();

        // Handle beginless range (..i)
        if is_beginless {
            let end = end_val.coerce_to_int_i64(vm, globals)?;
            let end = if exclude_end { end } else { end + 1 };
            // Extract bits 0..end from base
            let extracted = match base.unpack() {
                RV::Fixnum(b) => {
                    if end <= 0 {
                        0i64
                    } else if end >= 64 {
                        b
                    } else {
                        b & ((1i64 << end) - 1)
                    }
                }
                RV::BigInt(b) => {
                    if end <= 0 {
                        0i64
                    } else {
                        let mask = (BigInt::from(1) << end as usize) - 1;
                        let result: BigInt = b & mask;
                        // Convert to i64 if possible
                        use num::ToPrimitive;
                        result.to_i64().unwrap_or(1) // non-zero means raise
                    }
                }
                _ => unreachable!(),
            };
            if extracted != 0 {
                return Err(MonorubyErr::argumenterr(
                    "The beginless range for Integer#[] results in infinity",
                ));
            }
            return Ok(Value::integer(0));
        }

        // Handle endless range (i..)
        if is_endless {
            let start = start_val.coerce_to_int_i64(vm, globals)?;
            return match base.unpack() {
                RV::Fixnum(b) => {
                    if start >= 0 {
                        if start >= 64 {
                            Ok(Value::integer(if b < 0 { -1 } else { 0 }))
                        } else {
                            Ok(Value::integer(b >> start))
                        }
                    } else {
                        // Negative start in endless range: shift left
                        Ok(Value::bigint(BigInt::from(b) << (-start) as usize))
                    }
                }
                RV::BigInt(b) => {
                    if start >= 0 {
                        Ok(Value::bigint(b >> start as usize))
                    } else {
                        Ok(Value::bigint(b << (-start) as usize))
                    }
                }
                _ => unreachable!(),
            };
        }

        let start = start_val.coerce_to_int_i64(vm, globals)?;
        let end_raw = end_val.coerce_to_int_i64(vm, globals)?;
        let end = if exclude_end { end_raw } else { end_raw + 1 };
        let width = end - start;
        // Check if range is "reversed": for inclusive a..b where b < a, or
        // exclusive a...b where b < a (but NOT a...a which is 0-width)
        let is_reversed = if exclude_end { end_raw < start } else { end_raw < start };
        let shifted = |base: &BigInt| -> BigInt {
            if start >= 0 {
                base >> start
            } else {
                base << (-start) as usize
            }
        };
        // When reversed, extract all bits from start (no masking)
        if is_reversed {
            return match base.unpack() {
                RV::Fixnum(base) => {
                    if start >= 0 {
                        if start >= 64 {
                            Ok(Value::integer(if base < 0 { -1 } else { 0 }))
                        } else {
                            Ok(Value::integer(base >> start))
                        }
                    } else {
                        Ok(Value::bigint(BigInt::from(base) << (-start) as usize))
                    }
                }
                RV::BigInt(base) => Ok(Value::bigint(shifted(base))),
                _ => unreachable!(),
            };
        }
        // Use BigInt path when width >= 64 since mask won't fit in i64
        let base_bigint = match base.unpack() {
            RV::Fixnum(base) => {
                if width < 64 {
                    let mask = (1i64 << width) - 1;
                    return Ok(Value::integer(
                        (if start >= 0 {
                            base >> start
                        } else {
                            base << -start
                        }) & mask,
                    ));
                }
                BigInt::from(base)
            }
            RV::BigInt(base) => base.clone(),
            _ => unreachable!(),
        };
        let shifted_val = shifted(&base_bigint);
        let bits = shifted_val.bits() as i64;
        let val = if width > bits + 1 && shifted_val >= BigInt::ZERO {
            shifted_val
        } else {
            let mask = (BigInt::from(1) << width as usize) - 1;
            shifted_val & mask
        };
        return Ok(Value::bigint(val));
    }
    match (base.unpack(), index.unpack()) {
        (RV::Fixnum(base), RV::Fixnum(index)) => {
            let val = if index < 0 {
                0
            } else if index > 63 {
                base.is_negative().into()
            } else {
                (base >> index) & 1
            };
            Ok(Value::integer(val))
        }
        (RV::Fixnum(_), RV::BigInt(_)) => Ok(Value::integer(0)),
        (RV::Fixnum(_), _) => Err(MonorubyErr::no_implicit_conversion(
            globals,
            index,
            INTEGER_CLASS,
        )),
        (RV::BigInt(base), RV::Fixnum(index)) => {
            if index < 0 {
                Ok(Value::integer(0))
            } else {
                let i = (base >> index) & num::BigInt::from(1);
                Ok(Value::bigint(i))
            }
        }
        (RV::BigInt(_), RV::BigInt(_)) => Ok(Value::integer(0)),
        (RV::BigInt(_), _) => Err(MonorubyErr::no_implicit_conversion(
            globals,
            index,
            INTEGER_CLASS,
        )),
        _ => unreachable!(),
    }
}
