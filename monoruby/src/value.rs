use num::ToPrimitive;
use rubymap::RubyEql;
use std::{collections::HashSet, fmt::Debug, hash::Hash, ops::Deref};

use super::*;
use crate::{
    alloc::{Allocator, GC},
    builtins::TimeInner,
};
use num::{BigInt, FromPrimitive};

use crate::ast::{ConstInfo, Node, NodeKind};

pub mod coerce;
pub mod numeric;
pub(crate) mod range_bounds;
pub mod rvalue;

pub use numeric::*;
pub use rvalue::*;

pub const NIL_VALUE: u64 = 0x04; // 0000_0100
pub const FALSE_VALUE: u64 = 0x14; // 0001_0100
pub const TRUE_VALUE: u64 = 0x1c; // 0001_1100
pub const TAG_SYMBOL: u64 = 0x0c; // 0000_1100

pub const FLOAT_ZERO: u64 = (0b1000 << 60) | 0b10;

/// The other shortest digit string, when the double lies exactly halfway
/// between two of them and Rust's choice is the odd one.
///
/// `23855792383581.3125` is equally far from `…581.312` and `…581.313`,
/// both of which read back as it. `ruby_dtoa` (mode 0) settles such a
/// tie on the even last digit; Rust's shortest formatting rounds it up.
/// `digits` / `decpt` are Rust's digits and the position of the point.
///
/// A double is `m * 2^e` with `m` odd, and for `e < 0` its exact decimal
/// expansion has `-e` fractional digits, the last one a 5. It is a
/// midpoint of two strings with `frac` fractional digits exactly when
/// `-e == frac + 1`, which is the only test the common case pays for.
#[inline]
fn shortest_digits_tie_to_even(f: f64, digits: &str, decpt: i32) -> Option<String> {
    let bits = f.to_bits();
    let biased = ((bits >> 52) & 0x7ff) as i32;
    let frac_bits = bits & ((1u64 << 52) - 1);
    let (m, e) = if biased == 0 {
        (frac_bits, -1074)
    } else {
        (frac_bits | (1u64 << 52), biased - 1075)
    };
    let tz = m.trailing_zeros();
    let (m, e) = (m >> tz, e + tz as i32);
    let frac = digits.len() as i32 - decpt;
    if -e != frac + 1 {
        return None;
    }
    shortest_digits_tie(f, m, e, digits, frac)
}

/// The rest of [`shortest_digits_tie_to_even`], for a double `m * 2^e`
/// that is a midpoint of two strings with `frac` fractional digits.
#[cold]
#[inline(never)]
fn shortest_digits_tie(f: f64, m: u64, e: i32, digits: &str, frac: i32) -> Option<String> {
    // `5^27 < 2^63`: past that the exact expansion has more than the 18
    // digits a tie of two 17-digit strings can have.
    // (`digits` keeps the zeros Rust writes before the point of a value
    // below 1: "015982437133789063" for 0.15982437133789063.)
    let significant = digits.trim_start_matches('0').len();
    if !(1..=27).contains(&-e) || significant > 17 {
        return None;
    }
    // The exact value is `n * 10^-(frac + 1)`, Rust's `d * 10^-frac`.
    let n = (m as u128) * 5u128.pow((-e) as u32);
    let d: u128 = digits.parse().ok()?;
    let other = if n == d * 10 + 5 {
        d + 1
    } else if d > 0 && n == d * 10 - 5 {
        d - 1
    } else {
        return None;
    };
    if d % 2 == 0 {
        return None;
    }
    let other = format!("{other:0width$}", width = digits.len());
    // One of two shortest strings neither ends in a zero nor has another
    // length; and it has to read back as the same double.
    if other.len() != digits.len()
        || other.trim_start_matches('0').len() != significant
        || other.ends_with('0')
    {
        return None;
    }
    let reads_back = format!("{other}e{}", -frac)
        .parse::<f64>()
        .is_ok_and(|g| g == f.abs());
    reads_back.then_some(other)
}

/// Format an f64 value as a String matching CRuby's `Float#to_s` / `Float#inspect` output.
///
/// Uses Rust's `{:?}` formatting (Ryu algorithm, shortest round-trip representation)
/// and then reformats to match CRuby's conventions:
/// - Special values: "NaN", "Infinity", "-Infinity"
/// - Preserves `-0.0`
/// - Fixed notation when the decimal point falls inside the significant
///   digits (`3002399751580331.5`, whatever the magnitude), or when the value
///   is integral with at most 15 digits (`100000000000000.0`); scientific
///   notation otherwise (`1.0e+15`) and when the decimal exponent is <= -5 —
///   `flo_to_s` in CRuby's numeric.c
/// - Scientific exponent always includes sign and at least two digits (`e+02`, `e-05`)
pub fn ruby_float_to_s(f: f64) -> String {
    if f.is_nan() {
        return "NaN".to_string();
    }
    if f.is_infinite() {
        return if f > 0.0 {
            "Infinity".to_string()
        } else {
            "-Infinity".to_string()
        };
    }
    if f == 0.0 {
        return if f.is_sign_negative() {
            "-0.0".to_string()
        } else {
            "0.0".to_string()
        };
    }

    // Rust's Debug format for f64 uses the Ryu algorithm, producing the shortest
    // string that round-trips back to the same f64 value — the same property as
    // CRuby's ruby_dtoa (mode 0).
    let s = format!("{:?}", f);

    let (negative, rest) = if let Some(r) = s.strip_prefix('-') {
        (true, r)
    } else {
        (false, s.as_str())
    };

    // Parse mantissa and optional exponent from Rust's output (e.g., "1.23e-10" or "123.456")
    let (mantissa_str, exp_offset) = if let Some(pos) = rest.find('e') {
        let exp: i32 = rest[pos + 1..].parse().unwrap();
        (&rest[..pos], Some(exp))
    } else {
        (rest, None)
    };

    let dot_pos = mantissa_str.find('.').unwrap_or(mantissa_str.len());
    let mut all_digits = String::with_capacity(mantissa_str.len());
    all_digits.push_str(&mantissa_str[..dot_pos]);
    if dot_pos < mantissa_str.len() {
        all_digits.push_str(&mantissa_str[dot_pos + 1..]);
    }
    // Strip trailing zeros to get significant digits only (matching ruby_dtoa output)
    let digits = all_digits.trim_end_matches('0');
    let digits = if digits.is_empty() { "0" } else { digits };

    // decpt: position of the decimal point (number of digits before it)
    let decpt = if let Some(exp) = exp_offset {
        exp + dot_pos as i32
    } else {
        dot_pos as i32
    };

    let even = shortest_digits_tie_to_even(f, digits, decpt);
    let digits = even.as_deref().unwrap_or(digits);

    let mut result = String::with_capacity(digits.len() + 8);
    if negative {
        result.push('-');
    }

    let ndigits = digits.len() as i32;

    if decpt > 0 && (decpt < ndigits || decpt <= 15) {
        // Fixed notation: the point falls inside the digits, or the value is
        // integral and short enough to pad with zeros
        if decpt >= ndigits {
            // All significant digits before decimal point, pad with zeros
            result.push_str(digits);
            for _ in 0..(decpt - ndigits) {
                result.push('0');
            }
            result.push_str(".0");
        } else {
            // Decimal point falls within the digits
            result.push_str(&digits[..decpt as usize]);
            result.push('.');
            result.push_str(&digits[decpt as usize..]);
        }
    } else if decpt <= 0 && decpt > -4 {
        // Fixed notation with leading zeros: 0.000...digits
        result.push_str("0.");
        for _ in 0..(-decpt) {
            result.push('0');
        }
        result.push_str(digits);
    } else {
        // Scientific notation: d.dddde+dd
        result.push_str(&digits[..1]);
        result.push('.');
        if ndigits > 1 {
            result.push_str(&digits[1..]);
        } else {
            result.push('0');
        }
        let exp = decpt - 1;
        if exp >= 0 {
            result.push_str(&format!("e+{:02}", exp));
        } else {
            result.push_str(&format!("e-{:02}", -exp));
        }
    }

    result
}

/// Integer representation for sprintf (supports both Fixnum and BigInt).
pub(crate) enum IntegerBase {
    Fixnum(i64),
    BigInt(num::BigInt),
}

#[derive(Clone, Copy)]
pub enum RoundHalf {
    Up,
    Down,
    Even,
}

#[derive(Clone, Copy, PartialEq, Eq, Hash)]
#[repr(transparent)]
pub struct Value(std::num::NonZeroU64);

/// A copied weak map is a new cell, and the collector tracks cells:
/// `dup` / `clone` must enrol it or its (initially empty) pairs would
/// never be swept.
fn register_if_weakmap(v: Value) -> Value {
    if v.try_rvalue().is_some_and(|rv| rv.ty() == ObjTy::WEAKMAP) {
        crate::value::rvalue::weakmap_register(v);
    }
    v
}

impl std::fmt::Debug for Value {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{:?}", self.unpack())
    }
}

impl std::fmt::Display for Value {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.unpack())
    }
}

impl std::default::Default for Value {
    fn default() -> Self {
        Value::nil()
    }
}

impl From<Immediate> for Value {
    fn from(imm: Immediate) -> Self {
        Value(imm.0)
    }
}

impl From<RubySymbol> for Value {
    fn from(sym: RubySymbol) -> Self {
        Value(sym.0)
    }
}

impl std::borrow::Borrow<RubySymbol> for Value {
    fn borrow(&self) -> &RubySymbol {
        // SAFETY: If self is a packed value, it is safe to interpret its bits as RubySymbol.
        // If self is not a packed value, this function should not be called.
        assert!(self.is_symbol());
        unsafe { &*(self as *const Value as *const RubySymbol) }
    }
}

impl GC<RValue> for Value {
    // Inlined into the loops that mark the elements of an Array, the pairs
    // of a Hash and the instance variables of an object. Most of what
    // those loops see is immediates, which must cost a test and a branch
    // there and not a call: with this function out of line, three of four
    // calls on splay were for a Fixnum, `nil` or a static Symbol, and the
    // mark phase ran a quarter more instructions (#3365).
    #[inline]
    fn mark(&self, alloc: &mut Allocator<RValue>) {
        if let Some(rvalue) = self.try_rvalue() {
            rvalue.mark(alloc)
        } else if self.is_symbol() {
            // `cold_path` keeps the two tests of a runtime symbol apart:
            // folded into one condition they are eight instructions for
            // every immediate, where the tag alone sends everything but
            // a Symbol on after two.
            std::hint::cold_path();
            if self.id() >> 32 >= crate::id_table::DYNAMIC_BASE as u64 {
                self.mark_runtime_symbol(alloc);
            }
        }
    }
}

impl Value {
    /// A runtime symbol is the one immediate a collection has something
    /// to do for: its identifier is collected with its last reference.
    #[inline(never)]
    fn mark_runtime_symbol(self, alloc: &mut Allocator<RValue>) {
        alloc.mark_symbol((self.id() >> 32) as u32);
    }
}

// The recursion guards record the containers currently being walked, keyed
// by object id. Every `==`, `eql?`, `hash` and `inspect` of an Array / Hash
// / Struct enters and leaves one, so they are stacks rather than hash sets:
// the walk nests, an entry is pushed on the way in and popped on the way
// out, and the stack is only as deep as the structure being walked (each
// level is a Rust frame too). A hash set paid a hash, a probe, and — since
// the ids never repeat — tombstones that made it rehash in place every so
// often (railsbench: ~13k instructions a request).
pub(crate) struct RecursionStack<T: Copy + PartialEq>(Vec<T>);

impl<T: Copy + PartialEq> RecursionStack<T> {
    /// Push *id*; `false` (and nothing pushed) when it is already on the
    /// stack, i.e. the walk has come back round to it.
    fn insert(&mut self, id: T) -> bool {
        if self.0.contains(&id) {
            return false;
        }
        self.0.push(id);
        true
    }

    /// Remove *id*: normally the top of the stack, but a Fiber switch
    /// inside a walk can finish an inner walk under an outer one.
    fn remove(&mut self, id: &T) {
        if self.0.last() == Some(id) {
            self.0.pop();
        } else if let Some(pos) = self.0.iter().rposition(|x| x == id) {
            self.0.remove(pos);
        }
    }
}

thread_local! {
    static HASH_RECURSION_GUARD: std::cell::RefCell<RecursionStack<u64>> = const { std::cell::RefCell::new(RecursionStack(Vec::new())) };
    static INSPECT_RECURSION_GUARD: std::cell::RefCell<RecursionStack<u64>> = const { std::cell::RefCell::new(RecursionStack(Vec::new())) };
    static COMPARE_RECURSION_GUARD: std::cell::RefCell<RecursionStack<(u64, u64)>> = const { std::cell::RefCell::new(RecursionStack(Vec::new())) };
    /// Apart from `COMPARE_RECURSION_GUARD`: `Kernel#<=>` calls the `==`
    /// of an Array or a Hash with the same pair, which is no recursion.
    static OBJ_CMP_RECURSION_GUARD: std::cell::RefCell<RecursionStack<(u64, u64)>> = const { std::cell::RefCell::new(RecursionStack(Vec::new())) };
}

/// Execute `f` with recursion protection for inspect/to_s.
/// If `id` is already in the guard, returns `on_recursive` without calling `f`.
pub(crate) fn exec_recursive<F>(id: u64, f: F, on_recursive: Value) -> Result<Value>
where
    F: FnOnce() -> Result<Value>,
{
    let is_recursive = INSPECT_RECURSION_GUARD.with(|guard| !guard.borrow_mut().insert(id));
    if is_recursive {
        return Ok(on_recursive);
    }
    let result = f();
    INSPECT_RECURSION_GUARD.with(|guard| guard.borrow_mut().remove(&id));
    result
}

/// [`exec_recursive`] in two halves, for a walk that is one level of a
/// native recursion: `false` when *id* is being inspected already, else
/// it is entered and [`leave_inspect`] is owed.
#[inline]
pub(crate) fn enter_inspect(id: u64) -> bool {
    INSPECT_RECURSION_GUARD.with(|guard| guard.borrow_mut().insert(id))
}

#[inline]
pub(crate) fn leave_inspect(id: u64) {
    INSPECT_RECURSION_GUARD.with(|guard| guard.borrow_mut().remove(&id));
}

/// [`exec_recursive_paired`] in two halves, as [`enter_inspect`].
#[inline]
pub(crate) fn enter_paired(pair: (u64, u64)) -> bool {
    COMPARE_RECURSION_GUARD.with(|guard| guard.borrow_mut().insert(pair))
}

#[inline]
pub(crate) fn leave_paired(pair: (u64, u64)) {
    COMPARE_RECURSION_GUARD.with(|guard| guard.borrow_mut().remove(&pair));
}

thread_local! {
    /// The id of the tag an inner recursion threw to unwind to the
    /// outermost call, while that throw is in flight.
    static OUTER_RECURSION_TAG: std::cell::Cell<Option<u64>> = const { std::cell::Cell::new(None) };
}

/// Execute `f` with **outer**-recursion protection, CRuby's
/// `rb_exec_recursive_outer`: when `id` comes round again under `f` at
/// any depth (via the same guard set), the inner call does not run but
/// *throws* to the outermost call, which then returns `on_recursive`
/// instead of `f`'s result. The throw unwinds whatever Ruby ran in
/// between, as CRuby's does: a key whose `#hash` deletes itself from the
/// Hash being probed stops after one nesting level instead of recursing
/// until the stack runs out (#2226). A `rescue` does not catch it, and
/// an `ensure` runs.
///
/// [`Value::hash_value`] puts it around the hash of every element or key
/// that is not a leaf — an Array, a Hash, an object with a `#hash` of its
/// own — as `rb_hash` does, so that two structures that are cyclic at
/// different depths still hash to the same value (the spec requirement
/// that `car.hash == similar_car.hash` when one wraps the other and one
/// is directly self-cyclic).
//
// Inlined, so that `f`'s `Result` (large in its `Err`) is written straight
// into the caller's instead of being copied out; the rare paths are out of
// line.
#[inline(always)]
pub(crate) fn exec_recursive_outer<T, F>(id: u64, f: F, on_recursive: T) -> Result<T>
where
    F: FnOnce() -> Result<T>,
{
    // The guard set is this function's alone, so the call that finds it
    // empty is the outermost.
    let Some(outermost) = HASH_RECURSION_GUARD.with(|g| {
        let mut g = g.borrow_mut();
        let outermost = g.0.is_empty();
        g.insert(id).then_some(outermost)
    }) else {
        return Err(throw_to_outermost());
    };
    let result = f();
    HASH_RECURSION_GUARD.with(|g| {
        g.borrow_mut().remove(&id);
    });
    // Rebuilt rather than passed on, so that only an error is moved.
    match result {
        Ok(v) => Ok(v),
        Err(err) if outermost && is_throw_to_outermost(&err) => Ok(on_recursive),
        Err(err) => Err(err),
    }
}

/// Inner recursion: unwind to the outermost [`exec_recursive_outer`].
/// The tag is a fresh object, so no `catch` of the program's can take
/// it; the throw in flight holds it.
#[cold]
#[inline(never)]
fn throw_to_outermost() -> MonorubyErr {
    let tag = Value::object(OBJECT_CLASS);
    OUTER_RECURSION_TAG.set(Some(tag.id()));
    MonorubyErr::throw(tag, Value::nil())
}

/// Whether *err*, reaching the outermost [`exec_recursive_outer`], is the
/// throw an inner one started.
#[cold]
#[inline(never)]
fn is_throw_to_outermost(err: &MonorubyErr) -> bool {
    let tag = OUTER_RECURSION_TAG.take();
    matches!(err.kind(), MonorubyErrKind::Throw(t, _) if Some(t.id()) == tag)
}

/// Execute `f` with recursion protection for paired operations (==, <=>, eql?).
///
/// Uses a `(lhs_id, rhs_id)` pair to detect when the same pair of containers
/// is being compared recursively. Works for Array, Hash, Set, and any
/// container type.
///
/// If the pair is already being compared, returns `on_recursive` immediately.
pub(crate) fn exec_recursive_paired<F>(
    lhs_id: u64,
    rhs_id: u64,
    f: F,
    on_recursive: Value,
) -> Result<Value>
where
    F: FnOnce() -> Result<Value>,
{
    let pair = (lhs_id, rhs_id);
    let is_recursive = COMPARE_RECURSION_GUARD.with(|guard| !guard.borrow_mut().insert(pair));
    if is_recursive {
        return Ok(on_recursive);
    }
    let result = f();
    COMPARE_RECURSION_GUARD.with(|guard| guard.borrow_mut().remove(&pair));
    result
}

/// Execute `f`, the body of `Kernel#<=>` on the pair, or answer nil when
/// that is running for the pair already.
pub(crate) fn exec_recursive_obj_cmp<F>(lhs_id: u64, rhs_id: u64, f: F) -> Result<Value>
where
    F: FnOnce() -> Result<Value>,
{
    let pair = (lhs_id, rhs_id);
    if !OBJ_CMP_RECURSION_GUARD.with(|guard| guard.borrow_mut().insert(pair)) {
        return Ok(Value::nil());
    }
    let result = f();
    OBJ_CMP_RECURSION_GUARD.with(|guard| guard.borrow_mut().remove(&pair));
    result
}

/// Salt of a Float's hash value, written after its bits: the bits of a
/// heap Float can be those of any immediate, and would otherwise hash
/// as it does.
const FLOAT_HASH_SALT: u64 = 0x9e37_79b9_7f4a_7c15;

/// A hasher on the process seed: the one every hash value of a natively
/// hashed object comes from (see [`Value::hash_value`]).
#[inline(always)]
pub(crate) fn hash_value_hasher() -> rubymap::RubyHasher {
    use std::hash::BuildHasher;
    rubymap::RubyRandomState::new().build_hasher()
}

impl Value {
    /// The hash value of a packed (immediate) `Value`, and whether it is
    /// the flonum `0.0`. See [`Self::hash_value`]; this is its arm for an
    /// immediate, apart and infallible so that the vm-free probes
    /// (`packed_digest` in `rvalue/hash.rs`, the JIT's inline probe) file
    /// a key exactly where the general one does.
    ///
    /// An immediate is its own identity, so its tagged bits are the
    /// content: one fold of them into the seed. `0.0` is the exception —
    /// it is `eql?` to a heap Float, `-0.0`, which has no flonum form
    /// (CRuby's `flo_eql` compares the values) — and takes the hash value
    /// of that one ([`Self::float_hash_value`]). Bit equality is not
    /// `eql?` for it either, which is what a caller wants the flag for;
    /// the answer is a constant in every other use.
    #[inline(always)]
    pub(crate) fn packed_hash_value(self, hash_builder: &rubymap::RubyRandomState) -> (i64, bool) {
        use std::hash::{BuildHasher, Hasher};
        debug_assert!(self.is_packed_value());
        if self.id() == FLOAT_ZERO {
            return (Self::float_hash_value(0.0), true);
        }
        let mut h = hash_builder.build_hasher();
        h.write_u64(self.id());
        (h.hash_value(), false)
    }

    /// The hash value of a Float that is not a non-zero flonum: a heap
    /// Float, or either zero.
    #[inline]
    pub(crate) fn float_hash_value(f: f64) -> i64 {
        use std::hash::Hasher;
        // `0.0` and `-0.0` are `eql?`.
        let bits = if f == 0.0 { 0 } else { f.to_bits() };
        let mut h = hash_value_hasher();
        h.write_u64(bits);
        h.write_u64(FLOAT_HASH_SALT);
        h.hash_value()
    }

    /// The hash value of an Integer that is not a Fixnum.
    pub(crate) fn bignum_hash_value(b: &BigInt) -> i64 {
        use std::hash::Hash;
        let mut h = hash_value_hasher();
        b.hash(&mut h);
        h.hash_value()
    }

    /// The hash value of an object that inherits `Kernel#hash`: its
    /// identity.
    #[inline]
    pub(crate) fn identity_hash_value(self) -> i64 {
        use std::hash::Hasher;
        match self.try_rvalue() {
            None => self.packed_hash_value(&rubymap::RubyRandomState::new()).0,
            Some(_) => {
                let mut h = hash_value_hasher();
                h.write_u64(self.id());
                h.hash_value()
            }
        }
    }

    ///
    /// The *hash value* of `self`: the Integer its `#hash` answers, found
    /// without a call where the method is the builtin one.
    ///
    /// This number is all a Hash knows a key by, together with `eql?`. A
    /// map files every key under [`rubymap::digest_of_hash_value`] of it
    /// (`RubyHash::ruby_digest` below), so that an object whose `#hash`
    /// answers another object's hash value — a delegator, a wrapper
    /// around a String or an Integer — meets that object in its bucket
    /// and `eql?` decides, as in CRuby, whose `any_hash` is one function
    /// for both (#2204). The builtin `#hash` methods of the types hashed
    /// here answer this same function, each from its own entry.
    ///
    /// The values come from the map's own hasher on the process seed
    /// ([`hash_value_hasher`]), so they differ from process to process.
    ///
    pub(crate) fn hash_value(self, e: &mut Executor, g: &mut Globals) -> Result<i64> {
        let Some(rv) = self.try_rvalue() else {
            return Ok(self.packed_hash_value(&rubymap::RubyRandomState::new()).0);
        };
        // SAFETY: the RValue pointer is valid, and `ty()` names the
        // variant of the union each arm reads.
        unsafe {
            match rv.ty() {
                ObjTy::BIGNUM => Ok(Self::bignum_hash_value(rv.as_bignum())),
                ObjTy::FLOAT => Ok(Self::float_hash_value(rv.as_float())),
                // By content, whatever the class: CRuby's `any_hash`
                // takes `rb_str_hash` for every `T_STRING` and never
                // calls a subclass's `#hash`.
                ObjTy::STRING => Ok(rv.as_rstring().hash_value()),
                // The native structural hash applies only while the
                // object's `:hash` still resolves to the builtin one (a
                // class-version-cached probe): a singleton/mock or
                // monkey-patched `#hash` on an Array or Hash key must be
                // dispatched — the mock-count specs pin exactly one
                // `#hash` call per probe. `Set` (`ObjTy::HASH` with its
                // own, order-independent `Set#hash`) falls through the
                // same way.
                //
                // `rb_hash` guards the call (`rb_exec_recursive_outer_mid`)
                // and `Array#hash` / `Hash#hash` themselves do not, so a
                // cyclic structure hashes the same whether it is asked
                // directly or found inside another: `a.hash == [a].hash`
                // for `a = [a]`.
                //
                // One nesting level of the structure is one level of
                // this recursion, in Rust all the way: the machine stack
                // is checked at each (#2743).
                ObjTy::ARRAY if g.store.has_builtin_container_hash(self, ObjTy::ARRAY) => {
                    crate::machine_stack::check()?;
                    self.array_hash_value(e, g, true)
                }
                ObjTy::HASH if g.store.has_builtin_container_hash(self, ObjTy::HASH) => {
                    crate::machine_stack::check()?;
                    exec_recursive_outer(
                        self.id(),
                        || crate::builtins::hash::hash_hash_value(e, g, self),
                        0,
                    )
                }
                // A plain object — one that inherits the builtin identity
                // `hash` — is the common case for a Hash or Set keyed by
                // object identity, and dispatching `#hash` for every
                // lookup was the one place monoruby lost to CRuby (whose
                // `rb_any_hash` special cases exactly this).
                _ if g.store.has_builtin_identity_hash(self) => Ok(self.identity_hash_value()),
                _ => {
                    // `rb_hash`: send `#hash`, and coerce an answer that
                    // is not an Integer with `#to_int`.
                    // Under the outer-recursion guard, as `rb_hash` calls it
                    // (`rb_exec_recursive_outer_mid`): a `#hash` that comes
                    // back to `self` makes the outermost call 0.
                    let h = exec_recursive_outer(
                        self.id(),
                        || e.invoke_method_inner(g, IdentId::HASH, self, &[], None, None),
                        Value::integer(0),
                    )?;
                    match h.unpack() {
                        RV::Fixnum(i) => Ok(i),
                        RV::BigInt(b) => Ok(Self::bignum_hash_value(b)),
                        _ => h.coerce_to_int_i64(e, g),
                    }
                }
            }
        }
    }

    /// `rb_ary_hash`: the length, then each element's hash value. A
    /// structure that is cyclic at any depth hashes to the one sentinel
    /// (CRuby's `rb_exec_recursive_outer`, which `rb_hash` puts around
    /// each element), so `rec.hash == [[rec]].hash` when
    /// `rec.eql?([[rec]])`. `guarded` is whether the Array is itself an
    /// element (or a key) being hashed — `rb_hash`'s guard — rather than
    /// the receiver of `Array#hash`, which has none.
    pub(crate) fn array_hash_value(
        self,
        e: &mut Executor,
        g: &mut Globals,
        guarded: bool,
    ) -> Result<i64> {
        use std::hash::Hasher;
        // An Array of leaves — the composite key `[id, :name]` — cannot
        // lead back to itself, and none of its elements is asked: no
        // guard, no call.
        let ary = self.as_array();
        let mut h = hash_value_hasher();
        h.write_u64(ary.len() as u64);
        if ary.iter().all(|v| match v.leaf_hash_value() {
            Some(hash_value) => {
                h.write_i64(hash_value);
                true
            }
            None => false,
        }) {
            return Ok(h.hash_value());
        }
        let mut body = || {
            let mut h = hash_value_hasher();
            h.write_u64(self.as_array().len() as u64);
            // An element's `#hash` is Ruby and may change the receiver,
            // so the length is read and the element taken afresh each
            // round (#2172) — and through a reference made afresh too:
            // one `&ArrayInner` held over the calls lets the compiler
            // read the length once, and the loop then walks elements the
            // method has popped.
            let mut i = 0;
            while let Some(v) = self.as_array().get(i).copied() {
                // An Array / Hash nested in another is hashed by
                // `Value::hash_value` calling itself and is reachable
                // only through the one that holds it, which an element's
                // `hash` may change: it is held meanwhile (#2944).
                let hash_value = if v.is_container() {
                    let held = e.temp_len();
                    e.temp_push(v);
                    let res = v.hash_value(e, g);
                    e.temp_clear(held);
                    res?
                } else {
                    v.hash_value(e, g)?
                };
                h.write_i64(hash_value);
                i += 1;
            }
            Ok(h.hash_value())
        };
        if guarded {
            exec_recursive_outer(self.id(), body, 0)
        } else {
            body()
        }
    }

    /// `recursive_eql` of array.c: whether each element of the Array
    /// `self` is `eql?` to the one of the Array `other` at its position.
    ///
    /// An element's `eql?` is Ruby and may shrink, clear or grow either
    /// Array, so nothing of them is held over the call: the length of
    /// `self` is read and both elements are taken afresh each round, an
    /// element `other` no longer has being nil (`rb_ary_elt`).
    pub(crate) fn array_elements_eql(
        self,
        other: Value,
        vm: &mut Executor,
        globals: &mut Globals,
    ) -> Result<bool> {
        // The leading elements that are settled without a call — the
        // whole of a composite key like `[id, :name]` — are compared
        // through the two slices: nothing runs meanwhile.
        let mut i = 0;
        for (lhs, rhs) in self.as_array().iter().zip(other.as_array().iter()) {
            if lhs.id() != rhs.id() {
                if lhs.is_packed_value() && rhs.is_packed_value() {
                    return Ok(false);
                }
                break;
            }
            i += 1;
        }
        while let Some(lhs) = self.as_array().get(i).copied() {
            let rhs = other.as_array().get(i).copied().unwrap_or_default();
            // An Array / Hash nested in another is compared by
            // `Value::eql` calling itself and is reachable only through
            // the one that holds it, which an element's `eql?` may
            // change: the two are held meanwhile (#2944).
            let equal = if lhs.is_container() && rhs.is_container() {
                let held = vm.temp_len();
                vm.temp_push(lhs);
                vm.temp_push(rhs);
                let res = lhs.eql(&rhs, vm, globals);
                vm.temp_clear(held);
                res?
            } else {
                lhs.eql(&rhs, vm, globals)?
            };
            if !equal {
                return Ok(false);
            }
            i += 1;
        }
        Ok(true)
    }

    /// An Array or a Hash (a Set included): what the walks of a nested
    /// structure enter without a call.
    #[inline]
    fn is_container(self) -> bool {
        self.try_rvalue()
            .is_some_and(|rv| matches!(rv.ty(), ObjTy::ARRAY | ObjTy::HASH))
    }

    /// [`Self::hash_value`] of a value that holds no other and is hashed
    /// without a call: an immediate, a Bignum, a Float, a String.
    #[inline]
    fn leaf_hash_value(self) -> Option<i64> {
        let Some(rv) = self.try_rvalue() else {
            return Some(self.packed_hash_value(&rubymap::RubyRandomState::new()).0);
        };
        // SAFETY: `ty()` names the variant of the union each arm reads.
        unsafe {
            match rv.ty() {
                ObjTy::BIGNUM => Some(Self::bignum_hash_value(rv.as_bignum())),
                ObjTy::FLOAT => Some(Self::float_hash_value(rv.as_float())),
                ObjTy::STRING => Some(rv.as_rstring().hash_value()),
                _ => None,
            }
        }
    }
}

impl RubyHash<Executor, Globals, MonorubyErr> for Value {
    /// What a Value adds to the hash of a structure it is part of: its
    /// hash value, so that an element counts the same whether the number
    /// came from a builtin or from its own `#hash` (the "calls to_int on
    /// result of calling hash on each element" core/array spec).
    fn ruby_hash<H: std::hash::Hasher>(
        &self,
        state: &mut H,
        e: &mut Executor,
        g: &mut Globals,
    ) -> Result<()> {
        state.write_i64(self.hash_value(e, g)?);
        Ok(())
    }

    /// See [`Value::hash_value`]. The map's own hasher is not consulted:
    /// the digest is a function of the hash value alone, the same for
    /// every map.
    #[inline]
    fn ruby_digest<S: std::hash::BuildHasher>(
        &self,
        _: &S,
        e: &mut Executor,
        g: &mut Globals,
    ) -> Result<u64> {
        Ok(rubymap::digest_of_hash_value(self.hash_value(e, g)?))
    }
}

impl RubyEql<Executor, Globals, MonorubyErr> for Value {
    fn eql(&self, other: &Self, vm: &mut Executor, globals: &mut Globals) -> Result<bool> {
        if self.id() == other.id() {
            return Ok(true);
        }
        match (self.try_rvalue(), other.try_rvalue()) {
            (None, None) => Ok(self.id() == other.id()),
            (Some(lhs), Some(rhs)) => {
                // SAFETY: Both lhs and rhs are valid RValue pointers. Type checking via ty()
                // ensures we're accessing the correct variants of their unions.
                unsafe {
                    Ok(match (lhs.ty(), rhs.ty()) {
                        (ObjTy::BIGNUM, ObjTy::BIGNUM) => lhs.as_bignum() == rhs.as_bignum(),
                        (ObjTy::FLOAT, ObjTy::FLOAT) => lhs.as_float() == rhs.as_float(),
                        (ObjTy::COMPLEX, ObjTy::COMPLEX) => {
                            lhs.as_complex().eql(rhs.as_complex(), vm, globals)?
                        }
                        // Byte equality only between two *plain* Strings.
                        // CRuby's `rb_any_cmp` gates its String
                        // short-circuit on `RBASIC(a)->klass == rb_cString`
                        // for both operands; a subclass falls through to
                        // `rb_eql` below, so a redefined `eql?` on it is
                        // observed. (`any_hash` has no such gate, so a
                        // subclass still hashes by content — only the
                        // comparison moves.)
                        (ObjTy::STRING, ObjTy::STRING)
                            if self.class() == STRING_CLASS && other.class() == STRING_CLASS =>
                        {
                            lhs.as_rstring() == rhs.as_rstring()
                        }
                        (ObjTy::ARRAY, ObjTy::ARRAY) => {
                            if lhs.as_array().len() != rhs.as_array().len() {
                                return Ok(false);
                            }
                            // Nested Arrays are compared by this
                            // function calling itself.
                            crate::machine_stack::check()?;
                            let (lhs, rhs) = (*self, *other);
                            return exec_recursive_paired(
                                lhs.id(),
                                rhs.id(),
                                || Ok(Value::bool(lhs.array_elements_eql(rhs, vm, globals)?)),
                                Value::bool(true),
                            )
                            .map(|v| v == Value::bool(true));
                        }
                        (ObjTy::RANGE, ObjTy::RANGE) => {
                            lhs.as_range().eql(rhs.as_range(), vm, globals)?
                        }
                        (ObjTy::HASH, ObjTy::HASH) => {
                            crate::machine_stack::check()?;
                            let lhs_id = self.id();
                            let rhs_id = other.id();
                            return exec_recursive_paired(
                                lhs_id,
                                rhs_id,
                                || {
                                    let r = lhs.as_hashmap().eql(&rhs.as_hashmap(), vm, globals)?;
                                    Ok(Value::bool(r))
                                },
                                Value::bool(true),
                            )
                            .map(|v| v == Value::bool(true));
                        }
                        //(ObjTy::METHOD, ObjTy::METHOD) => *self.method() == *other.method(),
                        //(ObjTy::UNBOUND_METHOD, ObjTy::UNBOUND_METHOD) => *self.method() == *other.method(),
                        //(ObjTy::INVALID, _) => panic!("Invalid rvalue. (maybe GC problem) {:?}", self),
                        //(_, ObjTy::INVALID) => panic!("Invalid rvalue. (maybe GC problem) {:?}", other),
                        _ => vm
                            .invoke_method_inner(
                                globals,
                                IdentId::EQL_,
                                *self,
                                &[*other],
                                None,
                                None,
                            )?
                            .as_bool(),
                    })
                }
            }
            // An immediate asked about a heap value: its `eql?` is the
            // builtin one, which knows one such pair — a flonum `0.0` and
            // a heap `-0.0`. (`rb_eql` would send `eql?` here too; the
            // answer of `Integer#eql?` or `Symbol#eql?` is known.)
            (None, Some(heap)) => Ok(self.id() == FLOAT_ZERO
                && heap.ty() == ObjTy::FLOAT
                // SAFETY: `ty()` says the payload is a float.
                && unsafe { heap.as_float() } == 0.0),
            // A heap value asked about an immediate. A Float answers as
            // above; anything else is sent `eql?`, as `rb_eql` sends it:
            // an object whose `#hash` is an Integer's or a Symbol's hash
            // value meets that key in its bucket, and its own `eql?`
            // says whether it is the same key (#2204).
            (Some(heap), None) => {
                if heap.ty() == ObjTy::FLOAT {
                    // SAFETY: `ty()` says the payload is a float.
                    Ok(other.id() == FLOAT_ZERO && unsafe { heap.as_float() } == 0.0)
                } else {
                    Ok(vm
                        .invoke_method_inner(globals, IdentId::EQL_, *self, &[*other], None, None)?
                        .as_bool())
                }
            }
        }
    }
}

/// Per-process random hash state (CVE-2011-4815 hardening).
///
/// The `#hash` of the builtin classes that mix their parts themselves
/// (Struct, Set, Time, Regexp, Rational, Complex, MatchData, Method,
/// Proc) is produced by a SipHash keyed with this state, so hash values
/// are consistent within a process but differ between processes,
/// preventing precomputed hash-flooding attacks. The values a Hash
/// computes without a call — immediates, Integers, Floats, Strings,
/// Arrays, Hashes, objects with `Kernel#hash` — come from the map's own
/// seeded mixer instead ([`Value::hash_value`]).
static HASH_STATE: std::sync::LazyLock<std::collections::hash_map::RandomState> =
    std::sync::LazyLock::new(std::collections::hash_map::RandomState::new);

/// A hasher keyed with the per-process random [`HASH_STATE`], for a
/// `#hash` method that mixes several parts.
pub(crate) fn seeded_hasher() -> std::collections::hash_map::DefaultHasher {
    use std::hash::BuildHasher;
    HASH_STATE.build_hasher()
}

impl Value {
    /// Convert a 64-bit `#hash` digest into a Ruby Integer, folding it
    /// into Fixnum (i63) range. Ruby-visible hash digests must stay
    /// Fixnums: CRuby hash values are always Fixnums (a C `long`), and
    /// `Hash#hash`'s pair mixing reads element digests back with
    /// `try_fixnum` — a Bignum digest would silently degrade to 0 there.
    pub(crate) fn from_hash_digest(h: u64) -> Self {
        Value::integer((h as i64) >> 1)
    }
}

impl Value {
    /// Structural equality as used by the differential test harness: bit
    /// equality, sign/payload-insensitive NaN equality, or deep RValue
    /// comparison. Non-panicking; [`Self::assert_eq`] builds on it, and the
    /// snapshot-oracle heal path in `tests.rs` uses it to decide whether a
    /// stored entry disagrees with monoruby's own result.
    pub(crate) fn test_eq(store: &Store, lhs: Self, rhs: Self) -> bool {
        if lhs == rhs {
            return true;
        }
        // NaNs of any sign/payload count as equal for assertion purposes:
        // e.g. x86's 0.0/0.0 yields a negative quiet NaN while a
        // reconstructed f64::NAN is positive, so bit comparison misses.
        if let (RV::Float(a), RV::Float(b)) = (lhs.unpack(), rhs.unpack())
            && a.is_nan()
            && b.is_nan()
        {
            return true;
        }
        match (lhs.try_rvalue(), rhs.try_rvalue()) {
            (Some(lhs), Some(rhs)) => RValue::eq(store, lhs, rhs),
            _ => false,
        }
    }

    /// This function is only used for system assertion.
    pub(crate) fn assert_eq(store: &Store, lhs: Self, rhs: Self) {
        if !Self::test_eq(store, lhs, rhs) {
            panic!("{} != {}", lhs.inspect(store), rhs.inspect(store))
        }
    }
}

impl Value {
    pub(crate) fn from_u64(id: u64) -> Self {
        Value(std::num::NonZeroU64::new(id).unwrap())
    }

    fn from_ptr(ptr: *mut RValue) -> Self {
        Value::from_u64(ptr as u64)
    }

    /// The `Value` that points at `rv`. A heap `Value` *is* the address
    /// of its `RValue`, so this is a re-tag, not a conversion: the
    /// reference already proves the object is live.
    pub(crate) fn from_rvalue_ref(rv: &RValue) -> Self {
        Value::from_u64(rv as *const RValue as u64)
    }

    pub(crate) fn class(&self) -> ClassId {
        if self.is_fixnum() {
            INTEGER_CLASS
        } else if self.is_flonum() {
            FLOAT_CLASS
        } else if let Some(rv) = self.try_rvalue() {
            rv.class()
        } else if self.is_symbol() {
            SYMBOL_CLASS
        } else {
            match self.0.get() {
                NIL_VALUE => NIL_CLASS,
                TRUE_VALUE => TRUE_CLASS,
                FALSE_VALUE => FALSE_CLASS,
                _ => unreachable!("Illegal packed value. 0x{:016x}", self.0),
            }
        }
    }

    ///
    /// Class id used for inline-cache and JIT type-prediction purposes.
    ///
    /// Identical to [`Value::class`] except for boolean values: both `true`
    /// and `false` report [`BOOL_CLASS`] so a polymorphic-on-true/false
    /// call site does not deopt on every flip. The returned class id has
    /// no Ruby-visible counterpart — `true.class` and `false.class` still
    /// return `TrueClass` and `FalseClass`.
    ///
    /// Method lookup using [`BOOL_CLASS`] is **not** valid (the class has
    /// no method table); callers must translate it back to `TRUE_CLASS`
    /// (which holds the same `FuncId` as `FALSE_CLASS` for any method
    /// shared between booleans, by construction in `bool_class::init`).
    ///
    pub(crate) fn class_for_ic(&self) -> CachedClass {
        let v = self.0.get();
        CachedClass::from_class(if v == TRUE_VALUE || v == FALSE_VALUE {
            BOOL_CLASS
        } else {
            self.class()
        })
    }

    #[allow(dead_code)]
    pub(crate) fn debug_class(&self) -> Option<ClassId> {
        let class = if self.is_fixnum() {
            INTEGER_CLASS
        } else if self.is_flonum() {
            FLOAT_CLASS
        } else if let Some(rv) = self.try_rvalue() {
            rv.debug_class()?
        } else if self.is_symbol() {
            SYMBOL_CLASS
        } else {
            match self.0.get() {
                NIL_VALUE => NIL_CLASS,
                TRUE_VALUE => TRUE_CLASS,
                FALSE_VALUE => FALSE_CLASS,
                _ => return None,
            }
        };
        Some(class)
    }

    pub(crate) fn ty(&self) -> Option<ObjTy> {
        self.try_rvalue().map(|rv| rv.ty())
    }

    ///
    /// Returns true if `self` is frozen.
    ///
    /// Packed values (Fixnum, Symbol, true, false, nil) are always frozen.
    ///
    pub(crate) fn is_frozen(&self) -> bool {
        match self.try_rvalue() {
            Some(rv) => {
                // All Numeric values are immutable/frozen in Ruby, including
                // the heap-allocated ones (Bignum, out-of-range Float,
                // Complex, Rational).
                matches!(
                    rv.ty(),
                    ObjTy::BIGNUM | ObjTy::FLOAT | ObjTy::COMPLEX | ObjTy::RATIONAL
                ) || rv.is_frozen()
            }
            None => true, // packed values are always frozen
        }
    }

    ///
    /// Set the frozen flag on `self`.
    ///
    /// Panics if `self` is a packed value (they are always frozen).
    ///
    pub(crate) fn set_frozen(&mut self) {
        if !self.is_process_string() {
            self.rvalue_mut().set_frozen()
        }
    }

    /// Make the String `self` an fstring (`Header::is_fstr`): frozen, and
    /// refused a singleton class.
    pub(crate) fn set_fstring(&mut self) {
        self.rvalue_mut().set_fstr()
    }

    /// Clear the frozen flag on `self` (used by `clone(freeze: false)`).
    /// No-op for packed values, which are always frozen.
    pub(crate) fn clear_frozen(&mut self) {
        if !self.is_packed_value() {
            self.rvalue_mut().clear_frozen()
        }
    }

    ///
    /// Ensure `self` is not frozen. Returns FrozenError if it is.
    ///
    pub(crate) fn ensure_not_frozen(&self, store: &Store) -> Result<()> {
        if self.is_frozen() {
            Err(MonorubyErr::cant_modify_frozen(store, *self))
        } else {
            Ok(())
        }
    }

    ///
    /// Returns true if `self` is a "chilled" String — a String returned by
    /// `Symbol#to_s` that behaves mutable but should emit a one-shot
    /// deprecation warning on first mutation.
    ///
    pub(crate) fn is_chilled(&self) -> bool {
        match self.try_rvalue() {
            Some(rv) => rv.is_chilled(),
            None => false,
        }
    }

    pub(crate) fn set_chilled(&mut self) {
        self.rvalue_mut().set_chilled()
    }

    pub(crate) fn clear_chilled(&mut self) {
        self.rvalue_mut().clear_chilled()
    }

    /// True for chilled strings born from source literals (as opposed
    /// to `Symbol#to_s` results) — their mutation warning differs.
    pub(crate) fn is_chilled_literal(&self) -> bool {
        match self.try_rvalue() {
            Some(rv) => rv.is_chilled_literal(),
            None => false,
        }
    }

    pub(crate) fn set_chilled_literal(&mut self) {
        self.rvalue_mut().set_chilled_literal()
    }

    ///
    /// Ensure `self` (a String) is mutable. If it is "chilled", emit a
    /// one-shot deprecation warning (gated by `Warning[:deprecated]`), clear
    /// the chilled flag, and proceed. If it is truly frozen, raise
    /// `FrozenError`. Otherwise do nothing. Must only be called on String
    /// receivers; behaves like `ensure_not_frozen` for non-chilled values.
    ///
    pub(crate) fn ensure_string_mutable(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
    ) -> Result<()> {
        // Neither frozen nor chilled, which a temporarily locked String
        // is as well: nothing to say.
        if self.try_rvalue().is_some_and(|rv| rv.is_plainly_mutable()) {
            return Ok(());
        }
        self.warn_chilled_mutation(vm, globals)?;
        self.ensure_str_unlocked_and_unfrozen(&globals.store)
    }

    /// The rest of CRuby's `str_modifiable` after the chilled String's
    /// warning: `rb_check_lockedtmp`, then `rb_check_frozen`. For a
    /// String mutator that warned earlier (`warn_chilled_mutation`) and
    /// stores only after Ruby code of its arguments has run.
    pub(crate) fn ensure_str_unlocked_and_unfrozen(&self, store: &Store) -> Result<()> {
        if self.is_str_tmplocked() {
            return Err(MonorubyErr::str_tmplocked());
        }
        self.ensure_not_frozen(store)
    }

    /// Whether `self` is a String under `rb_str_locktmp`: native code
    /// holds a pointer into its buffer, and a mutator must refuse it.
    pub(crate) fn is_str_tmplocked(&self) -> bool {
        self.try_rvalue().is_some_and(|rv| rv.is_str_tmplocked())
    }

    /// CRuby's `rb_str_locktmp` / `rb_str_unlocktmp` for a caller that
    /// has made sure of the String's state (`ensure_string_mutable`
    /// before locking; a locked String cannot be frozen, so the unlock
    /// has nothing to refuse). `self` must be a String.
    pub(crate) fn set_str_tmplocked(&mut self, on: bool) {
        self.rvalue_mut().set_str_tmplocked(on)
    }

    ///
    /// The chilled half of [`ensure_string_mutable`](Self::ensure_string_mutable),
    /// without the frozen check: warn once and clear the flag. Used by
    /// the operations CRuby warns about but does not refuse on a frozen
    /// receiver — `singleton_class_of` hands a frozen String a frozen
    /// singleton class rather than raising.
    ///
    pub(crate) fn warn_chilled_mutation(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
    ) -> Result<()> {
        self.warn_chilled_mutation_at(vm, globals, None)
    }

    ///
    /// [`warn_chilled_mutation`](Self::warn_chilled_mutation) with the
    /// warning's `file:line` given, for a mutation the runtime makes on
    /// behalf of a Ruby frame whose pc it cannot read (`def s.m`). `None`
    /// attributes it to the running frame, as `caller` sees it.
    ///
    pub(crate) fn warn_chilled_mutation_at(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
        at: Option<String>,
    ) -> Result<()> {
        // A chilled string that was later `freeze`d raises FrozenError
        // without the chilled warning (CRuby behaves the same).
        if self.is_chilled() && !self.is_frozen() {
            let literal_born = self.is_chilled_literal();
            let origin = string_origin(self.id());
            self.clear_chilled();
            if literal_born {
                emit_chilled_literal_mutation_warning(vm, globals, origin, at)?;
            } else {
                emit_chilled_string_mutation_warning(vm, globals, *self, at)?;
            }
        }
        Ok(())
    }

    /// Change the class of a freshly created object, which nothing can
    /// reference yet (so no ivar type state can name its old class).
    pub(crate) fn change_class_fresh(&mut self, new_class_id: ClassId) {
        if let Some(rv) = self.try_rvalue_mut() {
            rv.change_class(new_class_id, false);
        } else {
            let class = self.class();
            unreachable!("the class of primitive class {class:?} can not be changed.");
        }
    }

    /// See [`RValue::copy_var_table`]. Both are heap objects.
    pub(crate) fn copy_var_table(&mut self, from: Value) {
        self.rvalue_mut().copy_var_table(from.rvalue());
    }

    pub(crate) fn change_class(&mut self, new_class_id: ClassId) {
        if let Some(rv) = self.try_rvalue_mut() {
            rv.change_class(new_class_id, true);
        } else {
            let class = self.class();
            unreachable!("the class of primitive class {class:?} can not be changed.");
        }
    }

    /// `nil`, `true` or `false`: the values whose class is their own
    /// singleton class. They are frozen, and yet take singleton methods
    /// and `extend`, which land in NilClass / TrueClass / FalseClass.
    pub(crate) fn is_special_singleton(self) -> bool {
        matches!(self.0.get(), NIL_VALUE | TRUE_VALUE | FALSE_VALUE)
    }

    pub(crate) fn get_singleton(self, store: &mut Store) -> Result<Value> {
        if let Some(class) = self.is_class_or_module() {
            Ok(store.get_metaclass(class.id()).as_val())
        } else if self.is_packed_value() {
            if self.is_special_singleton() {
                Ok(store[self.class()].get_module().as_val())
            } else {
                Err(MonorubyErr::typeerr("can't define singleton"))
            }
        } else {
            Ok(store.get_singleton(self)?.as_val())
        }
    }

    ///
    /// Get class object of *self.
    ///
    pub(crate) fn get_class_obj(self, store: &Store) -> Module {
        store[self.class()].get_module()
    }

    pub(crate) fn real_class(self, store: &Store) -> Module {
        self.get_class_obj(store).get_real_class()
    }

    pub(crate) fn get_real_class_name(self, store: &Store) -> String {
        store.get_class_name(self.real_class(store).id())
    }

    /// What a type error names an argument by (CRuby's
    /// `rb_builtin_class_name`): `nil`, `true` and `false` by keyword,
    /// everything else by its real class — `no implicit conversion of nil
    /// into String`, `wrong argument type true (expected Module)`, but
    /// `... of Symbol into String`.
    pub(crate) fn builtin_class_name(self, store: &Store) -> String {
        match self.unpack() {
            RV::Nil => "nil".to_string(),
            RV::Bool(b) => b.to_string(),
            _ => self.get_real_class_name(store),
        }
    }

    /// What a failed numeric coercion names the operand by (CRuby's
    /// `coerce_failed`): a special constant — nil, true, false, a
    /// Symbol, a Fixnum, a flonum — by `inspect`, so `1 + :a` says
    /// `:a can't be coerced into Integer` and `1 + nil` says `nil`;
    /// anything else by its class.
    pub(crate) fn coerce_failed_name(self, store: &Store) -> String {
        if self.is_packed_value() {
            self.inspect(store)
        } else {
            self.get_real_class_name(store)
        }
    }

    pub(crate) fn is_kind_of(self, store: &Store, class: ClassId) -> bool {
        let answer = crate::ancestry::is_a(self.get_class_obj(store), class);
        // The class displays compiled code answers this from
        // (`AsmInst::KindOfConst`) must say the same.
        #[cfg(debug_assertions)]
        if let Some(depth) = store.display_depth(class) {
            let obj_class = self.get_class_obj(store).id();
            assert_eq!(
                store.display_is_a(obj_class, class, depth),
                answer,
                "class display of {obj_class:?} disagrees with its superclass chain about {class:?}",
            );
        }
        answer
    }

    pub fn is_nil(&self) -> bool {
        self.id() == NIL_VALUE
    }

    pub(crate) fn deep_copy(&self) -> Self {
        if let Some(rv) = self.try_rvalue() {
            rv.deep_copy().pack()
        } else {
            *self
        }
    }

    pub(crate) extern "C" fn value_deep_copy(mut val: Value) -> Self {
        // A literal of an always-frozen class (a Range, a Regexp, a
        // Bignum) is the object itself at every evaluation, as the
        // `FrozenLiteral` instruction loads it; a copy would only differ
        // in identity.
        if val.class().is_always_frozen() {
            return val;
        }
        // A big string literal's template converts (once) into a CoW
        // sharer of a hidden frozen root; each per-execution copy below
        // is then an O(1) view clone inheriting the cached code range,
        // instead of an O(len) byte copy — ERB/heredoc-sized templates
        // pay that on every evaluation. Mutating a copy un-shares it
        // through the ordinary CoW machinery. (A non-string template —
        // e.g. an Array or Hash literal — passes through it unchanged.)
        crate::value::rvalue::share_string_buffer(&mut val);
        let mut v = val.deep_copy();
        // A string-literal template in a pragma-less file is marked
        // chilled; each per-execution copy inherits the mark (and,
        // under --debug-frozen-string-literal, the creation site).
        if val.is_chilled_literal() {
            v.set_chilled_literal();
            if debug_frozen_string_log()
                && let Some(origin) = string_origin(val.id())
            {
                record_string_origin(v.id(), origin);
            }
        } else if debug_frozen_string_log()
            && let Some(template) = val.try_array_ty()
            && let Some(copy) = v.try_array_ty()
        {
            // The chilled String elements of an all-literal Array.
            for (t, c) in template.iter().zip(copy.iter()) {
                if t.is_chilled_literal()
                    && let Some(origin) = string_origin(t.id())
                {
                    record_string_origin(c.id(), origin);
                }
            }
        }
        v
    }

    pub(crate) fn dup(&self) -> Self {
        if let Some(rv) = self.try_rvalue() {
            register_if_weakmap(rv.dup().pack())
        } else {
            *self
        }
    }

    pub(crate) fn clone_value(&self) -> Self {
        if let Some(rv) = self.try_rvalue() {
            register_if_weakmap(rv.clone_value().pack())
        } else {
            *self
        }
    }

    pub(crate) fn id(&self) -> u64 {
        self.0.get()
    }

    pub fn as_bool(&self) -> bool {
        self.id() & !0x10 != NIL_VALUE
    }

    pub fn set_instance_var(&mut self, store: &mut Store, name: &str, val: Value) -> Result<()> {
        store.set_ivar(*self, IdentId::get_id(name), val)
    }
}

//
// constructors
//
impl Value {
    pub fn nil() -> Self {
        Immediate::nil().into()
    }

    pub fn bool(b: bool) -> Self {
        Immediate::bool(b).into()
    }

    pub fn symbol(id: IdentId) -> Self {
        Immediate::from_u64((id.get() as u64) << 32 | TAG_SYMBOL).into()
    }

    pub fn symbol_from_str(s: &str) -> Self {
        let id = IdentId::get_id(s);
        Value::symbol(id)
    }

    /// A symbol literal takes its source file's encoding: a non-ASCII
    /// symbol in a non-UTF-8 source (e.g. `# encoding: binary`) is
    /// interned per (bytes, encoding) — distinct from the same bytes
    /// in a UTF-8 source — and `Symbol#{to_s,encoding}` report the
    /// recorded encoding (CRuby).
    pub(crate) fn symbol_from_source_str(s: &str, src_enc: Encoding) -> Self {
        if s.is_ascii() || matches!(src_enc, Encoding::Utf8(_) | Encoding::UsAscii) {
            return Self::symbol_from_str(s);
        }
        Value::symbol(IdentId::get_id_from_bytes(s.as_bytes().to_vec(), src_enc))
    }

    /// As [`Value::symbol_from_source_str`], for a symbol literal's name
    /// as the parser handed it over: the raw bytes of a non-UTF-8 source
    /// keep those bytes (`:\x87]` in Windows-31J is `[0x87, 0x5D]`),
    /// interned under the source encoding.
    pub(crate) fn symbol_from_source_name(name: &IdentName, src_enc: Encoding) -> Self {
        // A non-ASCII symbol of a US-ASCII source (`:"\xff"`) is
        // ASCII-8BIT, as its string literals are.
        let src_enc = match src_enc {
            Encoding::UsAscii if !name.is_ascii() => Encoding::Ascii8,
            e => e,
        };
        match name {
            IdentName::Utf8(s) => Self::symbol_from_source_str(s, src_enc),
            IdentName::Bytes(b) => Value::symbol(IdentId::get_id_from_bytes(b.clone(), src_enc)),
        }
    }

    fn fixnum(num: i64) -> Self {
        Immediate::fixnum(num).into()
    }

    pub fn flonum(num: f64) -> Option<Self> {
        Immediate::flonum(num).map(|imm| imm.into())
    }

    pub fn is_i63(num: i64) -> bool {
        let top = ((num as u64) >> 62) ^ ((num as u64) >> 63);
        top & 0b1 == 0
    }

    /// Does *num* fit the fixnum range `[-2**62, 2**62)`?
    pub fn is_i63_i128(num: i128) -> bool {
        const MIN: i128 = -(1 << 62);
        const MAX: i128 = (1 << 62) - 1;
        (MIN..=MAX).contains(&num)
    }

    pub(crate) fn from_ord(ord: std::cmp::Ordering) -> Self {
        Value::i32(ord as i32)
    }

    /// Inverse of `from_ord`. Reads a `<=>` return value (which Ruby
    /// constrains to `-1` / `0` / `1` / `nil`) and converts to
    /// `Option<Ordering>`. Returns `None` for any value outside that
    /// set, matching CRuby's "if `<=>` returned nil, leave the result
    /// nil too" semantics.
    pub(crate) fn ord_from(v: Value) -> Option<std::cmp::Ordering> {
        match v.try_fixnum()? {
            n if n < 0 => Some(std::cmp::Ordering::Less),
            0 => Some(std::cmp::Ordering::Equal),
            n if n > 0 => Some(std::cmp::Ordering::Greater),
            _ => None,
        }
    }

    pub fn check_fixnum(i: i64) -> Option<Value> {
        if Self::is_i63(i) {
            Some(Value::fixnum(i))
        } else {
            None
        }
    }

    pub fn i32(num: i32) -> Self {
        Value::fixnum(num as i64)
    }

    pub fn integer(num: i64) -> Self {
        if Self::is_i63(num) {
            Value::fixnum(num)
        } else {
            RValue::new_int128(num as i128).pack()
        }
    }

    pub fn integer_from_u64(num: u64) -> Self {
        Self::from_i128(num as i128)
    }

    ///
    /// The Integer *num*: a fixnum when it fits, else a Bignum holding the
    /// `i128` inline (no `BigInt` is built — see `rvalue::BignumInner`).
    ///
    pub fn from_i128(num: i128) -> Self {
        if Self::is_i63_i128(num) {
            Value::fixnum(num as i64)
        } else {
            RValue::new_int128(num).pack()
        }
    }

    ///
    /// The Integer as an `i128`: a fixnum, or a Bignum that fits one.
    /// `None` for a wider Bignum and for every non-Integer. Never
    /// allocates; the integer operators take this path before touching a
    /// `BigInt`.
    ///
    #[inline]
    pub fn as_i128(&self) -> Option<i128> {
        if let Some(i) = self.try_fixnum() {
            Some(i as i128)
        } else if let Some(rv) = self.try_rvalue()
            && rv.ty() == ObjTy::BIGNUM
        {
            // SAFETY: the type was just checked.
            unsafe { rv.bignum_as_i128() }
        } else {
            None
        }
    }

    const INTEGRAL_LIMIT: f64 = 9007199254740992.0;

    pub fn integer_from_f64(f: f64) -> Option<Value> {
        if f.is_nan() || f.is_infinite() {
            return None;
        }

        let f = f.round();
        if f < -Self::INTEGRAL_LIMIT || f > Self::INTEGRAL_LIMIT {
            return Some(Value::bigint(BigInt::from_f64(f)?));
        }

        Some(Value::integer(f as i64))
    }

    pub fn float(num: f64) -> Self {
        if let Some(v) = Self::flonum(num) {
            v
        } else {
            RValue::new_float(num).pack()
        }
    }

    pub extern "C" fn float_heap(num: f64) -> Value {
        RValue::new_float(num).pack()
    }

    pub fn complex(re: impl Into<Real>, im: impl Into<Real>) -> Self {
        let re = re.into();
        let im = im.into();
        RValue::new_complex(re, im).pack()
    }

    pub fn complex_from(complex: num::complex::Complex<Real>) -> Self {
        RValue::new_complex_from(complex).pack()
    }

    pub fn rational(n: impl Into<IntegerRepr>, d: impl Into<IntegerRepr>) -> Self {
        RValue::new_rational(RationalInner::new(n, d)).pack()
    }

    pub fn rational_from_inner(inner: RationalInner) -> Self {
        RValue::new_rational(inner).pack()
    }

    pub fn bigint(bigint: BigInt) -> Self {
        if let Ok(i) = i128::try_from(&bigint) {
            Value::from_i128(i)
        } else {
            RValue::new_bigint(bigint).pack()
        }
    }

    pub(crate) fn class_empty(id: ClassId, superclass: Option<Module>) -> Self {
        RValue::new_class(id, superclass, ModuleType::RealClass).pack()
    }

    pub(crate) fn singleton_class_empty(
        id: ClassId,
        superclass: Option<Module>,
        attach_obj: Value,
    ) -> Self {
        RValue::new_singleton_class(id, superclass, attach_obj).pack()
    }

    pub(crate) fn extension_class_empty(id: ClassId, superclass: Option<Module>) -> Self {
        RValue::new_extension_class(id, superclass).pack()
    }

    pub(crate) fn module_empty(id: ClassId, superclass: Option<Module>) -> Self {
        RValue::new_module(id, superclass).pack()
    }

    pub(crate) fn iclass(id: ClassId, superclass: Option<Module>) -> Self {
        RValue::new_iclass(id, superclass).pack()
    }

    pub fn object(class_id: ClassId) -> Self {
        RValue::new_object(class_id).pack()
    }

    /// Like `object`, but pre-allocates the spilled ivar table with
    /// room for `spill` entries (ivars beyond `OBJECT_INLINE_IVAR`).
    pub fn object_with_ivar_capacity(class_id: ClassId, spill: usize) -> Self {
        RValue::new_object_with_ivar_capacity(class_id, spill).pack()
    }

    /// Create a `Struct` subclass instance with `len` slots all set to
    /// nil. The class id determines which `Struct.new(...)`-derived
    /// class this instance belongs to.
    pub fn struct_object(class_id: ClassId, len: usize) -> Self {
        RValue::new_struct_obj(class_id, len).pack()
    }

    pub fn yielder_object() -> Self {
        // `Enumerator::Yielder` has a fixed builtin class id, so a yielder
        // instance can be built without a `Globals` handle. The class is kept
        // alive by the class table (see `Store::mark`).
        Value::object(crate::globals::YIELDER_CLASS)
    }

    /// Build a String value without scanning the bytes. The
    /// `RStringInner`'s `cr` starts as `Unknown`; the first
    /// operation that needs the code range lazy-classifies. Use
    /// for runtime-constructed strings (concatenation results,
    /// `to_s` output, etc.) where the cost of an unconditional
    /// scan would be wasted on the many cases that never query cr.
    pub fn string(s: String) -> Self {
        RValue::new_string(s).pack()
    }

    /// A string CRuby builds with `rb_usascii_str_new`: the names it
    /// gives things — a class, a module, an encoding — and the text it
    /// renders values into. US-ASCII when every byte is ASCII, which is
    /// nearly always, and the natural UTF-8 when a name carries
    /// something wider (#1476).
    ///
    /// The tag is invisible until the string meets another one, and
    /// then it decides: a US-ASCII name yields to whatever it is
    /// appended to, where a UTF-8 one wins over a US-ASCII receiver.
    pub fn string_usascii(s: String) -> Self {
        if s.is_ascii() {
            Self::string_from_inner(RStringInner::from_encoding(
                s.as_bytes(),
                crate::value::Encoding::UsAscii,
            ))
        } else {
            Self::string(s)
        }
    }

    /// [`Self::string_usascii`] from a borrowed string.
    pub fn string_usascii_from_str(s: &str) -> Self {
        Self::string_usascii(s.to_string())
    }

    /// What a `to_s` answers: CRuby builds the *name* of a thing with
    /// `rb_usascii_str_new` and the `#<…>` fallback for a thing that
    /// has no name with `rb_sprintf`, and the two tag their result
    /// differently ([`Self::string_usascii`], [`Self::string_sprintf`]).
    /// The shape of the text is what tells them apart.
    pub fn string_name_or_repr(s: String) -> Self {
        if s.starts_with("#<") {
            Self::string_sprintf(s)
        } else {
            Self::string_usascii(s)
        }
    }

    /// A string CRuby builds with `rb_sprintf`: the `#<…>` renderings
    /// an object falls back on when it has nothing better to say about
    /// itself. `rb_sprintf` starts its buffer with *no* encoding, so a
    /// result that came out all-ASCII is tagged ASCII-8BIT; a
    /// non-ASCII argument appended on the way — a class name, an
    /// exception message — gives the result that argument's encoding
    /// instead (#1494).
    ///
    /// The arguments monoruby has here are already interpolated into
    /// `s`, which is UTF-8 by construction, so the second case is just
    /// "leave it alone".
    pub fn string_sprintf(s: String) -> Self {
        if s.is_ascii() {
            Self::string_from_inner(RStringInner::from_encoding(
                s.as_bytes(),
                crate::value::Encoding::Ascii8,
            ))
        } else {
            Self::string(s)
        }
    }

    /// Build a String value and pre-scan it so the cr is set to
    /// SevenBit / Valid up front. Use for long-lived strings
    /// (bytecodegen literal templates) whose cr is queried by every
    /// `deep_copy` clone — paying the scan once at construction
    /// avoids redoing it lazily on each clone.
    pub fn string_scanned(s: String) -> Self {
        RValue::new_string_scanned(s).pack()
    }

    pub fn bytes(s: Vec<u8>) -> Self {
        RValue::new_bytes(s).pack()
    }

    pub fn string_from_str(s: &str) -> Self {
        RValue::new_string_from_str(s).pack()
    }

    /// Build a String whose encoding tag is copied from `template`.
    /// Used by string-producing operations (case mapping, reverse,
    /// succ, gsub-without-regex, partition, scan, …) to preserve
    /// the receiver's declared encoding rather than always returning
    /// a UTF-8 result. Fall back to UTF-8 when `template` isn't a
    /// String — non-String receivers don't carry an encoding tag.
    pub fn string_from_str_with_encoding_of(s: &str, template: Value) -> Self {
        let enc = template
            .is_rstring_inner()
            .map(|r| r.encoding())
            .unwrap_or(crate::value::Encoding::UTF8);
        Self::string_from_inner(crate::value::RStringInner::from_encoding_scanned(
            s.as_bytes(),
            enc,
        ))
    }

    /// Same as `string_from_str_with_encoding_of` but for raw byte
    /// slices. The byte stream is interpreted under the
    /// receiver's encoding (no UTF-8 validation), so this is the
    /// right choice when `s` may legitimately contain non-UTF-8
    /// bytes (e.g. `byteslice`'s output of an EUC-JP haystack).
    pub fn string_from_bytes_with_encoding_of(s: &[u8], template: Value) -> Self {
        let enc = template
            .is_rstring_inner()
            .map(|r| r.encoding())
            .unwrap_or(crate::value::Encoding::UTF8);
        Self::string_from_inner(crate::value::RStringInner::from_encoding_scanned(s, enc))
    }

    pub fn bytes_from_slice(b: &[u8]) -> Self {
        RValue::new_bytes_from_slice(b).pack()
    }

    ///
    /// Build a String from a source-file byte literal (e.g. `"\xC3\xA9"`).
    ///
    /// `enc` is the encoding declared by the source file's `# encoding:`
    /// magic comment (defaulting to UTF-8 when the source has no magic
    /// comment, per Ruby 2.0+ semantics). The bytes are *not* re-validated
    /// against `enc` — invalid byte sequences survive verbatim, so e.g.
    /// `"\x80"` in a `# encoding: utf-8` file is tagged UTF-8 but
    /// `valid_encoding?` returns false, exactly like CRuby.
    ///
    pub fn string_from_source_bytes(b: &[u8], enc: Encoding) -> Self {
        // Source-byte literals are bytecode-time templates that get
        // `deep_copy`-cloned at every literal-load. Pre-classify so
        // the cr is fixed on the template; clones inherit it for free
        // instead of each one re-running the encoding check.
        Self::string_from_inner(RStringInner::from_encoding_scanned(b, enc))
    }

    ///
    /// Build a String literal carrying the file's declared source
    /// encoding. The Prism lowerer hands us a Rust `String` (i.e. valid
    /// UTF-8 bytes) when the literal's bytes happened to UTF-8-decode,
    /// but the *declared* source encoding may still be e.g. binary or
    /// US-ASCII — so we honour `enc` rather than always tagging UTF-8.
    /// Pre-scanned so deep_copy clones inherit `cr` for free.
    ///
    pub fn string_from_source_str(s: &str, enc: Encoding) -> Self {
        if matches!(enc, Encoding::Utf8(_)) {
            // Hot path: the common case (no magic comment) reuses the
            // existing UTF-8 scanned constructor verbatim.
            return Self::string_scanned(s.to_owned());
        }
        Self::string_from_inner(RStringInner::from_encoding_scanned(s.as_bytes(), enc))
    }

    pub fn string_from_vec(b: Vec<u8>) -> Self {
        RValue::new_string_from_vec(b).pack()
    }

    pub fn string_from_inner(inner: RStringInner) -> Self {
        RValue::new_string_from_inner(inner).pack()
    }

    pub fn string_from_inner_with_class(inner: RStringInner, class_id: ClassId) -> Self {
        RValue::new_string_from_inner_with_class(inner, class_id).pack()
    }

    ///
    /// Return the value to store as a Hash key: a mutable String is dup'd
    /// and frozen (CRuby freezes String keys so later mutation of the
    /// source String can't corrupt the hash), while frozen Strings and
    /// non-String keys are returned unchanged. The dup is built from the
    /// bytes so it does not inherit any singleton methods from the source.
    ///
    /// Callers storing into a `compare_by_identity` Hash must skip this
    /// (identity hashes key on the original object).
    ///
    pub(crate) fn frozen_hash_key(self, store: &Store) -> Value {
        // Any String key, whatever its encoding or byte validity: CRuby
        // dups and freezes a non-frozen String key on insert. (`is_str`
        // would skip a String holding invalid UTF-8 — a BINARY key —
        // and leave it mutable inside the Hash.) Only a String proper:
        // an instance of a subclass is stored as it is
        // (`RHASH_STRING_KEY_P`).
        let Some(rv) = self.try_rvalue() else {
            return self;
        };
        if rv.ty() != ObjTy::STRING || rv.is_frozen() {
            return self;
        }
        // The usual key has no singleton class: its class word says
        // String without a walk to the real class.
        let bare = rv.class() == STRING_CLASS;
        if !bare && rv.real_class(store).id() != STRING_CLASS {
            return self;
        }
        // SAFETY: the type check above ensures this RValue is a String.
        let inner = unsafe { rv.as_rstring() };
        // `rb_hash_key_str`: the copy of a bare String — no singleton
        // class, no instance variables — is its fstring (`rb_fstring`),
        // the one String of that content, which `-str` and a frozen
        // literal answer too, and which refuses a singleton class of
        // its own; any other key gets a plain frozen copy
        // (`rb_str_new_frozen`).
        if bare && !rv.has_var_table() {
            rvalue::fstring::fstr(inner.as_bytes(), inner.encoding())
        } else {
            let mut dup = Value::string_from_inner(inner.clone());
            dup.set_frozen();
            dup
        }
    }

    pub fn array(ary: ArrayInner) -> Self {
        RValue::new_array(ary).pack()
    }

    pub fn array_with_class(ary: ArrayInner, class_id: ClassId) -> Self {
        RValue::new_array_with_class(ary, class_id).pack()
    }

    pub fn array1(elem: Value) -> Self {
        Value::array(ArrayInner::from(smallvec::smallvec![elem]))
    }

    pub fn array2(v1: Value, v2: Value) -> Self {
        Value::array(ArrayInner::from(smallvec::smallvec![v1, v2]))
    }

    pub fn array_empty() -> Self {
        Value::array(ArrayInner::new())
    }

    pub fn array_empty_with_class(class_id: ClassId) -> Self {
        RValue::new_array_with_class(ArrayInner::new(), class_id).pack()
    }

    pub fn array_with_capacity(len: usize) -> Self {
        Value::array(ArrayInner::with_capacity(len))
    }

    pub fn array_from_vec(v: Vec<Value>) -> Self {
        Value::array(ArrayInner::from_vec(v))
    }

    pub fn array_from_iter(iter: impl Iterator<Item = Value>) -> Self {
        Value::array(ArrayInner::from_iter(iter))
    }

    /// A new Array holding a copy of `slice`. One `memcpy` into
    /// exact-capacity storage, where `array_from_iter` over the slice
    /// would push element by element with a capacity check each time.
    pub fn array_from_slice(slice: &[Value]) -> Self {
        Value::array(ArrayInner::from_slice(slice))
    }

    pub fn array_from_vec_with_class(v: Vec<Value>, class_id: ClassId) -> Self {
        RValue::new_array_from_vec_with_class(v, class_id).pack()
    }

    pub fn hash(map: RubyMap<Value, Value>) -> Self {
        RValue::new_hash(map).pack()
    }

    pub fn hash_from_inner(inner: HashmapInner) -> Self {
        RValue::new_hash_from_inner(inner).pack()
    }

    /// An empty Hash pre-sized for `n` entries (see
    /// `HashmapInner::with_capacity`).
    pub fn hash_with_capacity(n: usize) -> Self {
        RValue::new_hash_from_inner(HashmapInner::with_capacity(n)).pack()
    }

    pub fn hash_with_class_and_default_proc(class_id: ClassId, default_proc: Proc) -> Self {
        RValue::new_hash_with_class_and_default_proc(class_id, default_proc).pack()
    }

    pub fn hash_with_class_and_default(class_id: ClassId, default: Value) -> Self {
        RValue::new_hash_with_class_and_default(class_id, default).pack()
    }

    pub fn regexp(regexp: RegexpInner) -> Self {
        RValue::new_regexp(regexp).pack()
    }

    pub fn regexp_with_class(regexp: RegexpInner, class_id: ClassId) -> Self {
        RValue::new_regexp_with_class(regexp, class_id).pack()
    }

    //pub(crate) fn new_io(io: IoInner) -> Self {
    //    RValue::new_io(io).pack()
    //}

    pub(crate) fn new_io_with_class(io: IoInner, class_id: ClassId) -> Self {
        RValue::new_io_with_class(io, class_id).pack()
    }

    pub(crate) fn new_io_stdin() -> Self {
        RValue::new_io_stdin().pack()
    }

    pub(crate) fn new_io_stdout() -> Self {
        RValue::new_io_stdout().pack()
    }

    pub(crate) fn new_io_stderr() -> Self {
        RValue::new_io_stderr().pack()
    }

    pub(crate) fn new_file(
        file: std::fs::File,
        name: String,
        path_raw: Option<(Vec<u8>, crate::value::Encoding)>,
        readable: bool,
        writable: bool,
    ) -> Self {
        RValue::new_file(file, name, path_raw, readable, writable).pack()
    }

    pub fn range(start: Value, end: Value, exclude_end: bool) -> Self {
        // Range objects are frozen since Ruby 3.0.
        let mut v = RValue::new_range(start, end, exclude_end).pack();
        v.set_frozen();
        v
    }

    pub fn new_io_buffer(inner: IoBufferInner) -> Self {
        RValue::new_io_buffer(inner).pack()
    }

    pub fn new_argf(class_id: ClassId, inner: ArgfInner) -> Self {
        RValue::new_argf(class_id, inner).pack()
    }

    /// An `Encoding::Converter` over a resolved encoding pair.
    pub fn new_converter(class_id: ClassId, inner: ConverterInner) -> Self {
        RValue::new_converter(class_id, inner).pack()
    }

    /// An empty `ObjectSpace::WeakMap`, registered with the collector so
    /// its pairs are broken as their halves die.
    pub fn new_weakmap(class_id: ClassId) -> Self {
        let v = RValue::new_weakmap(class_id).pack();
        crate::value::rvalue::weakmap_register(v);
        v
    }

    pub fn new_weakkeymap(class_id: ClassId) -> Self {
        let v = RValue::new_weakkeymap(class_id).pack();
        crate::value::rvalue::weakmap_register(v);
        v
    }

    /// An object of `class_id` carrying native data (see `NativeData`).
    pub fn new_native(class_id: ClassId, inner: Box<dyn NativeData>) -> Self {
        RValue::new_native(class_id, inner).pack()
    }

    /// The native payload of `self` as `T`, if `self` is a native object
    /// of that kind.
    pub(crate) fn try_native<T: NativeData>(&self) -> Option<&T> {
        let rv = self.try_rvalue()?;
        if rv.ty() != ObjTy::NATIVE {
            return None;
        }
        rv.as_native().as_any().downcast_ref::<T>()
    }

    /// GC wrapper for a promoted heap frame's `Box<[u64]>` buffer
    /// (`ObjTy::FRAME`, internal only — see `Lfp::move_frame_to_heap`).
    pub(crate) fn new_frame(base: *mut u64, len: usize) -> Self {
        RValue::new_frame(base, len).pack()
    }

    pub fn arithmetic_sequence(begin: Value, end: Value, step: Value, exclude_end: bool) -> Self {
        RValue::new_arithmetic_sequence(begin, end, step, exclude_end).pack()
    }

    /// A `Range.allocate`d, not-yet-initialized range: `Range#initialize`
    /// fills it in (and rejects a second call per CRuby). Not frozen —
    /// CRuby only freezes direct `Range` instances, which `#initialize`
    /// handles after populating the fields.
    pub fn range_uninit_with_class(class_id: ClassId) -> Self {
        RValue::new_range_uninit_with_class(class_id).pack()
    }

    pub fn new_exception(err: MonorubyErr) -> Self {
        RValue::new_exception(err).pack()
    }

    pub fn new_exception_from(message: String, class_id: ClassId) -> Self {
        Value::new_exception(MonorubyErr::new(
            MonorubyErrKind::from_class_id(class_id),
            message,
        ))
    }

    pub fn new_exception_from_with_class(
        message: String,
        err_class_id: ClassId,
        obj_class_id: ClassId,
    ) -> Self {
        let err = MonorubyErr::with_message(MonorubyErrKind::from_class_id(err_class_id), message);
        RValue::new_exception_with_class(err, obj_class_id).pack()
    }

    /// `err` boxed as-is in an exception object of `class_id`, kind
    /// included, for an error that has no class of its own (a non-local
    /// exit) to travel as a value.
    pub(crate) fn new_exception_boxed(err: MonorubyErr, class_id: ClassId) -> Self {
        RValue::new_exception_with_class(err, class_id).pack()
    }

    ///
    /// An exception object of `class_id` with no message yet: `#message`
    /// reports the class's name, rendered on demand.
    ///
    pub fn new_exception_with_class_default_message(class_id: ClassId) -> Self {
        let err = MonorubyErr::with_class_default_message(
            MonorubyErrKind::from_class_id(class_id),
            class_id,
        );
        RValue::new_exception_with_class(err, class_id).pack()
    }

    pub fn new_time(time: TimeInner) -> Self {
        RValue::new_time(time).pack()
    }

    pub fn new_time_with_class(time: TimeInner, class_id: ClassId) -> Self {
        RValue::new_time_with_class(time, class_id).pack()
    }

    pub(in crate::value) fn new_proc(block: ProcInner) -> Self {
        RValue::new_proc(block).pack()
    }

    pub fn new_method(receiver: Value, func_id: FuncId, owner: ClassId) -> Self {
        RValue::new_method(receiver, func_id, owner).pack()
    }

    pub fn new_method_named(
        receiver: Value,
        func_id: FuncId,
        owner: ClassId,
        lookup_name: IdentId,
        original_name: IdentId,
    ) -> Self {
        RValue::new_method_named(receiver, func_id, owner, lookup_name, original_name, 0).pack()
    }

    /// [`Self::new_method_named`] for `UnboundMethod#bind` (see
    /// `RValue::new_method_named`).
    pub(crate) fn new_method_bound(
        receiver: Value,
        func_id: FuncId,
        owner: ClassId,
        lookup_name: IdentId,
        original_name: IdentId,
    ) -> Self {
        let flags = rvalue::METHOD_BOUND;
        RValue::new_method_named(receiver, func_id, owner, lookup_name, original_name, flags).pack()
    }

    /// [`Self::new_method_named`] for `Method#super_method` (see
    /// `RValue::new_method_named`).
    pub(crate) fn new_method_super(
        receiver: Value,
        func_id: FuncId,
        owner: ClassId,
        lookup_name: IdentId,
        original_name: IdentId,
    ) -> Self {
        let flags = rvalue::METHOD_SUPER;
        RValue::new_method_named(receiver, func_id, owner, lookup_name, original_name, flags).pack()
    }

    pub fn new_method_missing_proxy(
        receiver: Value,
        mm_func_id: FuncId,
        target: IdentId,
        owner: ClassId,
    ) -> Self {
        RValue::new_method_missing_proxy(receiver, mm_func_id, target, owner).pack()
    }

    pub fn new_unbound_method(func_id: FuncId, owner: ClassId) -> Self {
        RValue::new_unbound_method(func_id, owner).pack()
    }

    /// `klass` is the class the method was taken from; see
    /// `UMethodInner::klass`.
    pub fn new_unbound_method_named(
        func_id: FuncId,
        owner: ClassId,
        lookup_name: IdentId,
        original_name: IdentId,
        klass: ClassId,
    ) -> Self {
        RValue::new_unbound_method_named(func_id, owner, lookup_name, original_name, klass).pack()
    }

    pub fn new_unbound_method_missing_proxy(
        mm_func_id: FuncId,
        target: IdentId,
        owner: ClassId,
    ) -> Self {
        RValue::new_unbound_method_missing_proxy(mm_func_id, target, owner).pack()
    }

    pub(crate) fn new_fiber(inner: crate::value::rvalue::FiberInner) -> Self {
        RValue::new_fiber(inner).pack()
    }

    pub(crate) fn new_fiber_with_class(
        inner: crate::value::rvalue::FiberInner,
        class_id: ClassId,
    ) -> Self {
        RValue::new_fiber_with_class(inner, class_id).pack()
    }

    pub(crate) fn new_thread(class_id: ClassId, inner: crate::value::rvalue::ThreadInner) -> Self {
        RValue::new_thread(class_id, inner).pack()
    }

    pub(crate) fn new_enumerator(
        class_id: ClassId,
        obj: Value,
        method: IdentId,
        pc: BytecodePtr,
        args: Vec<Value>,
        kw_args: Option<Hashmap>,
        size: EnumSize,
    ) -> Self {
        RValue::new_enumerator(class_id, obj, method, pc, args, kw_args, size).pack()
    }

    pub(crate) fn new_uninit_enumerator(class_id: ClassId) -> Self {
        RValue::new_uninit_enumerator(class_id).pack()
    }

    pub(crate) fn new_binding(outer_lfp: Lfp, pc: Option<BytecodePtr>) -> Self {
        RValue::new_binding(outer_lfp, pc).pack()
    }

    /// Construct a MatchData for a byte-oriented match on a non-UTF-8
    /// subject (`Regex::captures_bytes`). `heystack` is the subject
    /// String Value whose raw bytes the capture offsets index.
    pub(crate) fn new_matchdata_bytes(
        captures: &naraku_regex::CapturesBytes,
        heystack: Value,
        regex: Regexp,
    ) -> Self {
        RValue::new_match_data_from_inner(
            MatchDataInner::from_captures_bytes(captures, heystack).with_regex(regex),
        )
        .pack()
    }

    pub(crate) fn unpack(&self) -> RV<'_> {
        if let Some(i) = self.try_fixnum() {
            RV::Fixnum(i)
        } else if let Some(f) = self.try_flonum() {
            RV::Float(f)
        } else if self.id() == 0 {
            RV::Invalid
        } else if let Some(rv) = self.try_rvalue() {
            rv.unpack()
        } else if self.is_symbol() {
            RV::Symbol(self.as_symbol())
        } else {
            match self.0.get() {
                NIL_VALUE => RV::Nil,
                TRUE_VALUE => RV::Bool(true),
                FALSE_VALUE => RV::Bool(false),
                _ => unreachable!("Illegal packed value. 0x{:016x}", self.0),
            }
        }
    }
}

// display

impl Value {
    ///
    /// Inspection for debugging.
    ///
    pub fn debug(&self, store: &Store) -> String {
        match self.unpack() {
            RV::Invalid => "UNDEFINED".to_string(),
            RV::Nil => "nil".to_string(),
            RV::Bool(b) => format!("{:?}", b),
            RV::Fixnum(n) => format!("{}", n),
            RV::BigInt(n) => format!("{}", n),
            RV::Float(f) => ruby_float_to_s(f),
            RV::Complex(_) => self.as_complex().debug(store),
            RV::Rational(r) => r.inspect(),
            RV::Symbol(id) => inspect_symbol(id, store.inspect_escape()),
            RV::String(s) => inspect_string(s, store.inspect_escape()),
            RV::Object(rvalue) => rvalue.debug(store),
        }
    }

    pub fn debug_check(&self, store: &Store) -> Option<String> {
        let s = match self.unpack() {
            RV::Invalid => return None,
            RV::Nil => "nil".to_string(),
            RV::Bool(b) => format!("{:?}", b),
            RV::Fixnum(n) => format!("{}", n),
            RV::BigInt(n) => format!("{}", n),
            RV::Float(f) => ruby_float_to_s(f),
            RV::Complex(_) => self.as_complex().debug(store),
            RV::Rational(r) => r.inspect(),
            RV::Symbol(id) => inspect_symbol(id, store.inspect_escape()),
            RV::String(s) => inspect_string(s, store.inspect_escape()),
            RV::Object(rvalue) => rvalue.debug(store),
        };
        Some(s)
    }

    pub fn debug_tos(&self, store: &Store) -> String {
        let s = match self.unpack() {
            RV::Nil => "".to_string(),
            RV::Symbol(id) => id.to_string(),
            RV::String(s) => String::from_utf8_lossy(s.as_bytes()).into_owned(),
            RV::Complex(_) => self.as_complex().to_s_str(store),
            RV::Rational(r) => r.to_s(),
            _ => self.debug(store),
        };
        s
    }

    pub fn to_s(&self, store: &Store) -> String {
        let s = match self.unpack() {
            RV::Object(rvalue) => rvalue.to_s(store),
            _ => self.debug_tos(store),
        };
        s
    }

    pub fn inspect(&self, store: &Store) -> String {
        let mut set = HashSet::new();
        self.inspect_inner(store, &mut set)
    }

    pub(crate) fn inspect_inner(&self, store: &Store, set: &mut HashSet<u64>) -> String {
        // Only track heap-allocated objects for recursion detection.
        // Packed values (Fixnum, Flonum, Symbol, nil, true, false) cannot
        // form reference cycles.
        if !self.is_packed_value() {
            if !set.insert(self.id()) {
                return match self.ty() {
                    Some(ObjTy::HASH) => {
                        if self.rvalue().class() == SET_CLASS {
                            "Set[...]".to_string()
                        } else {
                            "{...}".to_string()
                        }
                    }
                    Some(ObjTy::ARRAY) => "[...]".to_string(),
                    // A `Struct` / `Data` that contains itself renders
                    // its class label: `#<struct S:...>` / `#<data D:...>`.
                    Some(ObjTy::STRUCT) => {
                        crate::builtins::data_class::recursive_struct_label(store, *self)
                    }
                    _ => "...".to_string(),
                };
            }
        }
        let s = match self.unpack() {
            RV::Object(rvalue) => rvalue.inspect(store, set),
            _ => self.debug(store),
        };
        // Remove from set after processing so sibling references to the
        // same object are not falsely detected as recursion.
        if !self.is_packed_value() {
            set.remove(&self.id());
        }
        s
    }
}

/// `--debug` / `--debug-frozen-string-literal`: record where frozen and
/// chilled string literals were created so mutation errors/warnings can
/// point at the definition site.
static DEBUG_FROZEN_STRING_LOG: std::sync::atomic::AtomicBool =
    std::sync::atomic::AtomicBool::new(false);

/// Creation sites (`file:line`) of frozen/chilled string literals,
/// keyed by `Value::id()`. Only populated under
/// `--debug-frozen-string-literal`, so unbounded growth is confined to
/// debug runs.
static STRING_LITERAL_ORIGIN: std::sync::LazyLock<
    std::sync::Mutex<std::collections::HashMap<u64, String>>,
> = std::sync::LazyLock::new(|| std::sync::Mutex::new(std::collections::HashMap::new()));

/// Turn on frozen/chilled-literal creation-site tracking
/// (`--debug` / `--debug-frozen-string-literal`).
pub fn set_debug_frozen_string_log() {
    DEBUG_FROZEN_STRING_LOG.store(true, std::sync::atomic::Ordering::Relaxed);
}

pub(crate) fn debug_frozen_string_log() -> bool {
    DEBUG_FROZEN_STRING_LOG.load(std::sync::atomic::Ordering::Relaxed)
}

pub(crate) fn record_string_origin(id: u64, origin: String) {
    STRING_LITERAL_ORIGIN.lock().unwrap().insert(id, origin);
}

pub(crate) fn string_origin(id: u64) -> Option<String> {
    if !debug_frozen_string_log() {
        return None;
    }
    STRING_LITERAL_ORIGIN.lock().unwrap().get(&id).cloned()
}

///
/// Emit the CRuby-compatible warning for mutating a chilled string
/// literal (a literal in a file without a `frozen_string_literal`
/// pragma). Gated by `Warning[:deprecated]`, like CRuby's
/// `rb_category_warn(RB_WARN_CATEGORY_DEPRECATED, ...)`. Under
/// `--debug-frozen-string-literal` a second line points at the
/// literal's creation site.
///
pub(crate) fn emit_chilled_literal_mutation_warning(
    vm: &mut Executor,
    globals: &mut Globals,
    origin: Option<String>,
    at: Option<String>,
) -> Result<()> {
    if !globals.warning_category_enabled(WarningCategory::Deprecated) {
        return Ok(());
    }
    if debug_frozen_string_log() {
        let detail = origin.map(|origin| format!("{origin}: info: the string was created here"));
        warn_deprecated_here(
            vm,
            globals,
            "literal string will be frozen in the future",
            detail,
            at,
        )
    } else {
        warn_deprecated_here(
            vm,
            globals,
            "literal string will be frozen in the future \
             (run with --debug-frozen-string-literal for more information)",
            None,
            at,
        )
    }
}

///
/// CRuby's `rb_category_warn(RB_WARN_CATEGORY_DEPRECATED, ...)` from
/// the runtime: `file:line: warning: msg` (the Ruby frame running, or the
/// call site of the builtin that is running), with an optional second
/// line, through `Kernel#warn(category: :deprecated)` so `$VERBOSE`,
/// `Warning[:deprecated]` and a `Warning.warn` override all apply
/// (#2441).
///
pub(crate) fn warn_deprecated_here(
    vm: &mut Executor,
    globals: &mut Globals,
    msg: &str,
    detail: Option<String>,
    at: Option<String>,
) -> Result<()> {
    let main = globals.main_object;
    if let Some(at) = at {
        let mut msg = format!("{at}: warning: {msg}");
        if let Some(detail) = detail {
            msg.push('\n');
            msg.push_str(&detail);
        }
        return vm.warn_deprecated(globals, &msg);
    }
    let helper = IdentId::get_id("__warn_deprecated_here");
    // Silent during bootstrap, before the helper is defined: the
    // interpreter's own files make no chilled strings.
    if globals.store.check_method(main, helper).is_none() {
        return Ok(());
    }
    let mut args = vec![Value::string_from_str(msg)];
    if let Some(detail) = detail {
        args.push(Value::string(detail));
    }
    vm.invoke_method_inner(globals, helper, main, &args, None, None)?;
    Ok(())
}

///
/// Emit the CRuby-compatible deprecation warning for mutating a chilled
/// string (one returned by `Symbol#to_s`). Gated by `Warning[:deprecated]`;
/// goes through `Warning.warn`, whose default writes to Ruby-level
/// `$stderr`, so that mspec's `complain` matcher can capture it. The chilled flag should be cleared on the caller *before*
/// invoking this helper so that failing tests still leave the string in a
/// consistent state.
///
pub(crate) fn emit_chilled_string_mutation_warning(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    at: Option<String>,
) -> Result<()> {
    if !globals.warning_category_enabled(WarningCategory::Deprecated) {
        return Ok(());
    }

    // The current bytes of a chilled string still carry the original
    // symbol name (monoruby only produces chilled strings from
    // Symbol#to_s, and the flag is cleared on first mutation). Re-intern
    // so the message shows the same form CRuby would have printed.
    let sym = match self_val.is_rstring() {
        Some(s) => {
            let bytes = s.as_bytes();
            let src = s.encoding();
            let canon = if bytes.is_ascii() && src.is_ascii_compatible() {
                Encoding::UsAscii
            } else {
                src
            };
            // `Encoding::UTF8` only — see `string::str_to_sym`.
            if matches!(canon, Encoding::UsAscii | Encoding::UTF8) {
                match std::str::from_utf8(bytes) {
                    Ok(utf8) => IdentId::get_id(utf8),
                    Err(_) => IdentId::get_id_from_bytes(bytes.to_vec(), Encoding::Ascii8),
                }
            } else {
                IdentId::get_id_from_bytes(bytes.to_vec(), canon)
            }
        }
        None => return Ok(()),
    };
    let msg = format!(
        "string returned by {}.to_s will be frozen in the future",
        inspect_symbol(sym, globals.store.inspect_escape())
    );
    warn_deprecated_here(vm, globals, &msg, None, at)
}

///
/// Emit a `warning: <msg>` line on Ruby-level `$stderr`. Used by
/// builtins that need to surface verbose-only warnings (e.g.
/// `Module#attr` with a boolean argument). The caller is responsible
/// for the `$VERBOSE`/`Warning[:...]` gating; this helper just formats
/// the message and writes it through `$stderr.write` so mspec's
/// `should complain` matcher catches the output.
///
pub(crate) fn emit_verbose_warning(
    vm: &mut Executor,
    globals: &mut Globals,
    msg: &str,
) -> Result<()> {
    let stderr = globals
        .get_gvar(IdentId::get_id("$stderr"))
        .unwrap_or(Value::nil());
    if stderr.is_nil() {
        return Ok(());
    }
    let line = format!("warning: {msg}\n");
    let msg_val = Value::string(line);
    vm.invoke_method_inner(
        globals,
        IdentId::get_id("write"),
        stderr,
        &[msg_val],
        None,
        None,
    )?;
    Ok(())
}

///
/// Emit the CRuby-compatible "constant ... is deprecated" warning when
/// reading a constant marked via `Module#deprecate_constant`. Gated by
/// `Warning[:deprecated]`, and delivered as CRuby's
/// `rb_category_warn(RB_WARN_CATEGORY_DEPRECATED, ...)` is: through
/// `Warning.warn(msg, category: :deprecated)` (`Kernel#__warn_deprecated`),
/// so an override of `Warning.warn` sees it with its category, and silent
/// under `$VERBOSE = nil` (#2469). `qualified_name` is the full
/// `OwnerName::ConstantName` path that CRuby includes in the message.
///
pub(crate) fn emit_deprecated_constant_warning(
    vm: &mut Executor,
    globals: &mut Globals,
    qualified_name: &str,
) -> Result<()> {
    if !globals.warning_category_enabled(WarningCategory::Deprecated) {
        return Ok(());
    }

    let at = vm
        .const_read_location(globals)
        .map_or(String::new(), |loc| format!("{loc}: "));
    let msg = format!("{at}warning: constant {qualified_name} is deprecated\n");
    vm.warn_deprecated(globals, &msg)
}

///
/// Render a symbol as its Ruby inspect form (`:name` or `:"escaped name"`).
///
/// Simple names — identifiers, operators, `$gv`/`@iv`/`@@cv` — are emitted
/// without quotes. Anything else is wrapped in `:"..."` and escaped through
/// `RStringInner::inspect`. This matches CRuby's `rb_sym_inspect` behavior and
/// is shared between `Symbol#inspect`, `Value::debug`, and the
/// `Symbol#to_s`-chilled-string deprecation warning.
///
/// `escape` is [`Store::inspect_escape`]: under it a name carrying
/// non-ASCII cannot be rendered bare, because the `\uXXXX` its
/// characters become is only a symbol literal inside quotes — CRuby's
/// `sym_inspect` falls back to `rb_str_inspect` for exactly the names
/// its result encoding cannot print. `:あ` is `:あ` under a UTF-8
/// locale and `:"\u3042"` under a `C` one.
pub(crate) fn inspect_symbol(id: IdentId, escape: bool) -> String {
    let ident_name = id.get_ident_name_clone();
    // A symbol whose recorded source encoding is ASCII-incompatible
    // (UTF-16/32, ISO-2022-JP, UTF-7, …) is always quoted and
    // byte-escaped, never rendered bare.
    let ascii_incompat_enc = id
        .symbol_encoding()
        .is_some_and(|e| !e.is_ascii_compatible());
    // Nor is one of UTF8-MAC or its like, which is not the result
    // encoding.
    let other_utf8 = matches!(
        id.symbol_encoding(),
        Some(e @ Encoding::Utf8(_)) if e != Encoding::UTF8
    );
    let escaped_nonascii = (escape || other_utf8) && !ident_name.is_ascii();
    if !ascii_incompat_enc
        && !escaped_nonascii
        && is_simple_symbol(&ident_name)
        && symbol_prints(id, &ident_name)
    {
        let mut res = String::from(":");
        match &ident_name {
            IdentName::Utf8(name) => res.push_str(name),
            IdentName::Bytes(bytes) => res.push_str(&String::from_utf8_lossy(bytes)),
        }
        return res;
    }
    let (bytes, default_enc) = match &ident_name {
        IdentName::Utf8(s) => {
            let enc = if s.is_ascii() {
                Encoding::UsAscii
            } else {
                Encoding::UTF8
            };
            (s.as_bytes(), enc)
        }
        IdentName::Bytes(b) => (b.as_slice(), Encoding::Ascii8),
    };
    let enc = id.symbol_encoding().unwrap_or(default_enc);
    let inner = RStringInner::from_encoding(bytes, enc);
    let body = inner.inspect();
    let body = if escape {
        escape_nonascii_to_u(&body)
    } else {
        body
    };
    format!(":\"{body}\"")
}

/// The name of a symbol whose encoding is the result encoding itself, a
/// non-UTF-8 multibyte one (`:\x87]` in Windows-31J under
/// `-E Windows-31J`), with its stand-in for the symbol-name predicates
/// ([`RStringInner::symname_stand_in`]). Such a symbol's `#inspect` is
/// bytes in that encoding, which the UTF-8 renderings
/// ([`inspect_symbol`], [`symbol_hash_label`]) cannot hold; `None` for
/// every other symbol, which they render.
///
/// Callers test the result encoding first, inline
/// ([`may_be_native_mbc`](crate::value::rvalue::may_be_native_mbc)):
/// under a UTF-8 or a `C` locale every symbol `#inspect` would otherwise
/// pay for the call.
#[cold]
fn resenc_symbol(id: IdentId, store: &Store) -> Option<(RStringInner, Option<String>)> {
    let resenc = store.inspect_escape_encoding();
    if !crate::value::rvalue::inspects_natively(resenc) {
        return None;
    }
    if id.symbol_encoding() != Some(resenc) {
        return None;
    }
    let name = crate::builtins::symbol::symbol_string_inner(id);
    // Only a name `inspect_in` copies bytes of: non-ASCII, in `resenc`.
    name.inspect_in(resenc)?;
    let stand_in = name.symname_stand_in();
    Some((name, stand_in))
}

/// `Symbol#inspect` (CRuby's `sym_inspect`) for a symbol of the result
/// encoding's own multibyte encoding: `:` and the name as it is when
/// `rb_str_symname_p` accepts it, else `:` and `String#inspect` of the
/// name — in that encoding. `None` hands over to [`inspect_symbol`].
#[inline]
pub(crate) fn inspect_symbol_in_resenc(id: IdentId, store: &Store) -> Option<RStringInner> {
    if !store.inspect_escape()
        || !crate::value::rvalue::may_be_native_mbc(store.inspect_escape_encoding())
    {
        return None;
    }
    let (name, stand_in) = resenc_symbol(id, store)?;
    let enc = name.encoding();
    let mut out = vec![b':'];
    if stand_in.is_some_and(|s| is_simple_symbol(&IdentName::Utf8(s))) {
        out.extend_from_slice(name.as_bytes());
    } else {
        out.push(b'"');
        out.extend(name.inspect_in(enc)?);
        out.push(b'"');
    }
    Some(RStringInner::from_encoding(&out, enc))
}

/// `Hash#inspect`'s label for such a symbol key (`symbol_key_needs_quote`
/// in CRuby's `inspect_i`): the bare name, or `"name"` rendered as
/// `String#inspect` renders it, in the symbol's encoding. `None` hands
/// over to [`symbol_hash_label`].
#[inline]
pub(crate) fn symbol_hash_label_in_resenc(id: IdentId, store: &Store) -> Option<RStringInner> {
    if !store.inspect_escape()
        || !crate::value::rvalue::may_be_native_mbc(store.inspect_escape_encoding())
    {
        return None;
    }
    let (name, stand_in) = resenc_symbol(id, store)?;
    let enc = name.encoding();
    let out = if stand_in.is_some_and(|s| is_label_symbol(&s)) {
        name.as_bytes().to_vec()
    } else {
        let mut out = vec![b'"'];
        out.extend(name.inspect_in(enc)?);
        out.push(b'"');
        out
    };
    Some(RStringInner::from_encoding(&out, enc))
}

/// Hash short-form key label for a symbol. CRuby renders `{ sym: v }`
/// where `sym` is the bare name only if it is a plain identifier
/// (optionally with a single trailing `?`/`!`); operators, `=`-suffix
/// setters, `@`/`$`-prefixed names, digit-leading or empty names use
/// the quoted `"name":` form. This is *stricter* than
/// `Symbol#inspect`'s `is_simple_symbol` (which leaves operators
/// unquoted), so it needs its own predicate.
pub(crate) fn symbol_hash_label(id: IdentId, escape: bool) -> String {
    let name = id.get_ident_name_clone();
    if let Some(s) = name.as_str() {
        // Under `escape` mode (non-UTF-8 `default_external`) a name
        // with non-ASCII can't be a bare label — it must be quoted so
        // the caller's `\u` pass can escape it.
        let other_utf8 = matches!(
            id.symbol_encoding(),
            Some(e @ Encoding::Utf8(_)) if e != Encoding::UTF8
        );
        if is_label_symbol(s)
            && !((escape || other_utf8) && !s.is_ascii())
            && symbol_prints(id, &name)
        {
            return s.to_string();
        }
    }
    let (bytes, default_enc): (&[u8], Encoding) = match &name {
        IdentName::Utf8(s) => (
            s.as_bytes(),
            if s.is_ascii() {
                Encoding::UsAscii
            } else {
                Encoding::UTF8
            },
        ),
        IdentName::Bytes(b) => (b.as_slice(), Encoding::Ascii8),
    };
    let enc = id.symbol_encoding().unwrap_or(default_enc);
    let inner = RStringInner::from_encoding(bytes, enc);
    format!("\"{}\"", inner.inspect())
}

/// `String#inspect`: the quoted form, with non-ASCII escaped to
/// `\uXXXX` when the result encoding cannot show it (`escape` is
/// [`Store::inspect_escape`]). CRuby decides this per character in
/// `rb_str_inspect`; monoruby's strings here are UTF-8, so the whole
/// rendering escapes or none of it does.
pub(crate) fn inspect_string(s: &RStringInner, escape: bool) -> String {
    let body = s.inspect();
    if escape {
        format!("\"{}\"", escape_nonascii_to_u(&body))
    } else {
        format!("\"{body}\"")
    }
}

/// Replace every non-ASCII character with `\uXXXX` / `\u{XXXXX}`,
/// leaving ASCII bytes untouched. Used by container `#inspect` when
/// `Encoding.default_external` is not UTF-8.
pub(crate) fn escape_nonascii_to_u(s: &str) -> String {
    if s.is_ascii() {
        return s.to_string();
    }
    let mut out = String::with_capacity(s.len());
    for ch in s.chars() {
        if ch.is_ascii() {
            out.push(ch);
        } else {
            let cp = ch as u32;
            if cp <= 0xFFFF {
                out.push_str(&format!("\\u{:04X}", cp));
            } else {
                out.push_str(&format!("\\u{{{:X}}}", cp));
            }
        }
    }
    out
}

/// `true` iff `s` is a plain-identifier symbol name (with an optional
/// single trailing `?`/`!`) — the names CRuby renders bare as a Hash
/// short-form key.
fn is_label_symbol(s: &str) -> bool {
    if s.is_empty() {
        return false;
    }
    let body = match s.as_bytes().last() {
        Some(b'!') | Some(b'?') => &s[..s.len() - 1],
        _ => s,
    };
    if body.is_empty() {
        return false;
    }
    is_plain_identifier(body)
}

/// `sym_printable`: whether every character of a symbol's name prints
/// (`rb_enc_isprint`). `rb_str_symname_p` asks it on top of the name's
/// shape, so a name that is an identifier — any character outside ASCII
/// is an identifier character — is still quoted and escaped when one of
/// them is a control, a line separator or unassigned: `:"\u0080"`,
/// `:"\u2028"` (#2833). Asked of UTF-8 names only.
fn symbol_prints(id: IdentId, name: &IdentName) -> bool {
    let Some(s) = name.as_str() else {
        return true;
    };
    if s.is_ascii()
        || id
            .symbol_encoding()
            .is_some_and(|e| !matches!(e, Encoding::Utf8(_)))
    {
        return true;
    }
    // U+0085 is in Onigmo's `Print` table, so a name holding it stays
    // bare in CRuby; `rb_str_inspect` escapes it by a rule of its own,
    // and the regexp engine's `[[:print:]]`, asked here, leaves it out.
    s.chars()
        .all(|c| c.is_ascii() || c == '\u{85}' || crate::value::rvalue::unicode_prints(c))
}

/// Test whether a symbol name can be rendered without surrounding quotes.
pub(crate) fn is_simple_symbol(name: &IdentName) -> bool {
    let s = match name.as_str() {
        Some(s) => s,
        None => return false,
    };
    if s.is_empty() {
        return false;
    }
    if is_operator_symbol(s) {
        return true;
    }
    if let Some(rest) = s.strip_prefix("@@") {
        return is_plain_identifier(rest);
    }
    if let Some(rest) = s.strip_prefix('@') {
        return is_plain_identifier(rest);
    }
    if let Some(rest) = s.strip_prefix('$') {
        return is_global_var_tail(rest);
    }
    is_method_identifier(s)
}

fn is_operator_symbol(s: &str) -> bool {
    matches!(
        s,
        "|" | "^"
            | "&"
            | "<=>"
            | "=="
            | "==="
            | "=~"
            | ">"
            | ">="
            | "<"
            | "<="
            | "<<"
            | ">>"
            | "+"
            | "-"
            | "*"
            | "/"
            | "%"
            | "**"
            | "~"
            | "+@"
            | "-@"
            | "[]"
            | "[]="
            | "`"
            | "!"
            | "!="
            | "!~"
    )
}

fn is_ident_start_char(c: char) -> bool {
    c == '_' || c.is_ascii_alphabetic() || (c as u32) >= 0x80
}

fn is_ident_cont_char(c: char) -> bool {
    c == '_' || c.is_ascii_alphanumeric() || (c as u32) >= 0x80
}

fn is_plain_identifier(s: &str) -> bool {
    let mut chars = s.chars();
    match chars.next() {
        Some(c) if is_ident_start_char(c) => {}
        _ => return false,
    }
    chars.all(is_ident_cont_char)
}

fn is_method_identifier(s: &str) -> bool {
    let bytes = s.as_bytes();
    let body_end = match bytes.last() {
        Some(b'!') | Some(b'?') | Some(b'=') => bytes.len() - 1,
        _ => bytes.len(),
    };
    if body_end == 0 {
        return false;
    }
    is_plain_identifier(&s[..body_end])
}

fn is_global_var_tail(rest: &str) -> bool {
    if rest.is_empty() {
        return false;
    }
    // $1234: digits only
    if rest.bytes().all(|b| b.is_ascii_digit()) {
        return true;
    }
    // $-X: dash + exactly one identifier-ish char
    if let Some(after_dash) = rest.strip_prefix('-') {
        let mut chars = after_dash.chars();
        if let (Some(c), None) = (chars.next(), chars.next()) {
            return is_ident_cont_char(c);
        }
        return false;
    }
    // Single-character special globals like $~, $*, $$, $?, $!, ...
    if rest.len() == 1 {
        let c = rest.as_bytes()[0];
        if matches!(
            c,
            b'~' | b'*'
                | b'$'
                | b'?'
                | b'!'
                | b'@'
                | b'/'
                | b'\\'
                | b';'
                | b','
                | b'.'
                | b'<'
                | b'>'
                | b':'
                | b'"'
                | b'&'
                | b'\''
                | b'`'
                | b'+'
                | b'='
        ) {
            return true;
        }
    }
    // $name: plain identifier, no !/?/= suffix allowed
    is_plain_identifier(rest)
}

impl Value {
    ///
    /// Check if `self` is a packed value.
    ///
    pub fn is_packed_value(&self) -> bool {
        self.0.get() & 0b0111 != 0
    }

    /// Return `Some(Immediate)` if `self` is a packed (immediate) value.
    pub fn is_immediate(&self) -> Option<Immediate> {
        if self.is_packed_value() {
            Some(Immediate(self.0))
        } else {
            None
        }
    }

    ///
    /// Check if `self` is an immediate, Float or Range object.
    ///
    pub fn is_frozen_literal(&self) -> bool {
        self.is_packed_value()
            || self.is_float()
            || self.is_range().is_some()
            || self.class() == COMPLEX_CLASS
        // Bignum is excluded
    }

    ///
    /// Get a reference to RValue from `self`.
    ///
    /// return None if `self` was a packed value.
    ///
    pub(crate) fn try_rvalue(&self) -> Option<&RValue> {
        if self.is_packed_value() {
            None
        } else {
            // SAFETY: Non-packed values contain a valid pointer to an RValue
            // in the GC arena or the process fstring pool. The pointer
            // remains valid while the Value is reachable.
            Some(unsafe { &*(self.id() as *const RValue) })
        }
    }

    ///
    /// Get a mutable reference to RValue from `self`.
    ///
    /// Packed values and immutable process strings have no mutable cell.
    ///
    pub(crate) fn try_rvalue_mut(&mut self) -> Option<&mut RValue> {
        if self.is_packed_value() || self.is_process_string() {
            None
        } else {
            // SAFETY: Non-packed values contain a valid pointer to an RValue
            // allocated by the GC allocator. The pointer remains valid and we have
            // exclusive mutable access through &mut self.
            Some(unsafe { &mut *(self.id() as *mut RValue) })
        }
    }

    ///
    /// Get a mutable reference to RValue from `self`, or a FrozenError if
    /// `self` is frozen.
    ///
    /// Immediates and heap Numerics (Bignum, out-of-range Float, Complex,
    /// Rational) count as frozen — see `Value::is_frozen`. The returned
    /// reference borrows `self`, not `store`, so callers may re-borrow the
    /// store mutably while holding the RValue.
    ///
    pub(crate) fn try_rvalue_mut_or_frozen(&mut self, store: &Store) -> Result<&mut RValue> {
        if self.is_frozen() {
            return Err(MonorubyErr::cant_modify_frozen(store, *self));
        }
        // `is_frozen()` is true for every packed value, so `self` is a heap
        // RValue here and `try_rvalue_mut()` always yields `Some`.
        Ok(self.try_rvalue_mut().unwrap())
    }

    ///
    /// Get a reference to RValue from `self`.
    ///
    /// ### Panics
    /// Panics if `self` was a packed value.
    ///
    pub(crate) fn rvalue(&self) -> &RValue {
        self.try_rvalue().unwrap()
    }

    ///
    /// Get a mutable reference to RValue from `self`.
    ///
    /// ### Panics
    /// Panics if `self` was a packed value.
    ///
    pub(crate) fn rvalue_mut(&mut self) -> &mut RValue {
        self.try_rvalue_mut().unwrap()
    }

    ///
    /// Generational GC write barrier (see `RValue::write_barrier`).
    ///
    /// Convenience for call sites that hold the container as a `Value`
    /// (e.g. an `Array`/`Hashmap`/`Struct` wrapper's backing value).
    /// Call *after* storing `child` into one of `self`'s fields. A no-op
    /// when `self` is an immediate. Inert until promotion is enabled in
    /// a later phase. See `doc/gc.md`.
    ///
    /// Used by the container barriers wired in a later phase (Array /
    /// Hash / Struct call sites); `allow(dead_code)` until then.
    ///
    #[inline]
    pub(crate) fn write_barrier(&mut self, child: Value) {
        if let Some(rv) = self.try_rvalue_mut() {
            rv.write_barrier(child);
        }
    }

    ///
    /// Bulk write barrier for a container `Value` (see
    /// `RValue::write_barrier_bulk`). No-op for immediates.
    ///
    #[inline]
    pub(crate) fn write_barrier_bulk(&mut self) {
        if let Some(rv) = self.try_rvalue_mut() {
            rv.write_barrier_bulk();
        }
    }

    ///
    /// Store `value` into struct slot `index` of `self`, then run the
    /// generational GC write barrier. The single Rust mutation point for
    /// `Struct` members (there is no `Struct` Value wrapper to intercept).
    ///
    pub(crate) fn set_struct_slot(&mut self, index: usize, value: Value) {
        self.as_struct_mut().set(index, value);
        self.write_barrier(value);
    }

    /// Every member back to `nil`, as in an allocated Struct / Data.
    pub(crate) fn clear_struct_slots(&mut self) {
        self.as_struct_mut().fill_nil();
    }

    ///
    /// Check if `self` is a fixnum.
    ///
    pub(crate) fn is_fixnum(&self) -> bool {
        self.0.get() & 0b1 == 1
    }

    ///
    /// Check if `self` is a fixnum.
    ///
    /// If `self` is a fixnum, return it as i64.
    /// Otherwise, return None.
    ///
    pub fn try_fixnum(&self) -> Option<i64> {
        if self.is_fixnum() {
            Some((self.0.get() as i64) >> 1)
        } else {
            None
        }
    }

    pub fn is_integer(&self) -> bool {
        match self.unpack() {
            RV::Fixnum(_) | RV::BigInt(_) => true,
            _ => false,
        }
    }

    pub(crate) fn try_symbol_or_string(&self) -> Option<IdentId> {
        if let Some(sym) = self.try_symbol() {
            return Some(sym);
        }
        // A String names an identifier by its bytes, under its encoding
        // as `String#to_sym` interns them: ASCII in an ASCII-compatible
        // encoding and UTF-8 text are the plain names, and anything else
        // — an EUC-JP constant name, a UTF-16 method name, whose bytes
        // may well be valid UTF-8 (`"A".encode("UTF-16LE")`) — keeps
        // its encoding.
        let inner = self.is_rstring_inner()?;
        let (bytes, enc) = (inner.as_bytes(), inner.encoding());
        if (bytes.is_ascii() && enc.is_ascii_compatible()) || enc == crate::value::Encoding::UTF8 {
            if let Ok(s) = std::str::from_utf8(bytes) {
                return Some(IdentId::get_id(s));
            }
        }
        Some(IdentId::get_id_from_bytes(bytes.to_vec(), enc))
    }

    ///
    /// [`try_symbol_or_string`] for a query that must not intern: `Some(Some)`
    /// for a Symbol or a String naming an identifier that already exists,
    /// `Some(None)` for a String that names nothing yet — which such a query
    /// answers as "absent" — and `None` for anything else.
    ///
    pub(crate) fn try_symbol_or_existing_string(&self) -> Option<Option<IdentId>> {
        if let Some(sym) = self.try_symbol() {
            return Some(Some(sym));
        }
        // The same reading of a String as `try_symbol_or_string`'s.
        let inner = self.is_rstring_inner()?;
        let (bytes, enc) = (inner.as_bytes(), inner.encoding());
        if (bytes.is_ascii() && enc.is_ascii_compatible()) || enc == crate::value::Encoding::UTF8 {
            if let Ok(s) = std::str::from_utf8(bytes) {
                return Some(IdentId::try_get_id(s));
            }
        }
        Some(IdentId::try_get_id_from_bytes(bytes, enc))
    }

    ///
    /// Check if `self` is a flonum.
    ///
    pub(crate) fn is_flonum(&self) -> bool {
        self.0.get() & 0b11 == 2
    }

    ///
    /// Check if `self` is a Float.
    ///
    pub(crate) fn is_float(&self) -> bool {
        if self.is_flonum() {
            true
        } else if let Some(rv) = self.try_rvalue() {
            rv.class() == FLOAT_CLASS
        } else {
            false
        }
    }

    fn try_flonum(&self) -> Option<f64> {
        fn as_flonum(v: &Value) -> f64 {
            let u = v.0.get();
            if u == FLOAT_ZERO {
                return 0.0;
            }
            let bit = 0b10 - ((u >> 63) & 0b1);
            let num = ((u & !3) | bit).rotate_right(3);
            f64::from_bits(num)
        }
        if self.is_flonum() {
            Some(as_flonum(self))
        } else {
            None
        }
    }

    pub fn try_float(&self) -> Option<f64> {
        if let Some(f) = self.try_flonum() {
            return Some(f);
        } else if let Some(rv) = self.try_rvalue() {
            if rv.ty() == ObjTy::FLOAT {
                // SAFETY: The type check ensures this RValue contains a float,
                // so accessing it via as_float() is safe.
                return Some(unsafe { rv.as_float() });
            }
        }
        None
    }

    pub fn try_complex(&self) -> Option<&ComplexInner> {
        if self.ty()? == ObjTy::COMPLEX {
            // SAFETY: The type check ensures this RValue contains a complex number,
            // so accessing it via as_complex() is safe.
            Some(unsafe { self.rvalue().as_complex() })
        } else {
            None
        }
    }

    pub fn as_complex(&self) -> &ComplexInner {
        assert_eq!(Some(ObjTy::COMPLEX), self.ty());
        // SAFETY: The assert ensures this RValue contains a complex number.
        unsafe { self.rvalue().as_complex() }
    }

    pub fn try_rational(&self) -> Option<&RationalInner> {
        if self.ty()? == ObjTy::RATIONAL {
            // SAFETY: The type check ensures this RValue contains a Rational.
            Some(unsafe { self.rvalue().as_rational() })
        } else {
            None
        }
    }

    pub fn as_rational(&self) -> &RationalInner {
        assert_eq!(Some(ObjTy::RATIONAL), self.ty());
        // SAFETY: The assert ensures this RValue contains a Rational.
        unsafe { self.rvalue().as_rational() }
    }

    // https://github.com/ruby/ruby/blob/3251792f491bd6f8bff71c6fd3352f66ac635902/range.c#L357
    pub fn is_linear(&self) -> bool {
        match self.unpack() {
            RV::Fixnum(_) | RV::BigInt(_) | RV::Float(_) | RV::Complex(_) => true,
            RV::Object(rv) if rv.ty() == ObjTy::TIME => true,
            _ => false,
        }
    }

    /// A runtime symbol is immediate, but its identifier can be collected.
    pub(crate) fn needs_gc_root(self) -> bool {
        !self.is_packed_value() || self.is_runtime_symbol()
    }

    fn is_runtime_symbol(self) -> bool {
        self.is_symbol() && self.id() >> 32 >= crate::id_table::DYNAMIC_BASE as u64
    }

    #[inline]
    fn is_symbol(&self) -> bool {
        self.id() & 0xff == TAG_SYMBOL
    }

    pub fn as_symbol(&self) -> IdentId {
        self.try_symbol().unwrap()
    }

    pub fn try_symbol(&self) -> Option<IdentId> {
        self.symbol_word().map(IdentId::permanent)
    }

    /// Read-only, non-escaping use only. If the ID can survive a GC
    /// independently of this Value, take try_symbol instead.
    pub(crate) fn symbol_word(&self) -> Option<IdentId> {
        if self.is_symbol() {
            // The interpreter never builds a symbol with id 0; the C API
            // layer can hand one in (`ID2SYM((ID)0)`), and it must come
            // out as "not a Symbol" rather than a panic in `IdentId::from`.
            IdentId::try_from_u32((self.id() >> 32) as u32)
        } else {
            None
        }
    }

    fn as_module_inner(&self) -> &ModuleInner {
        assert!(self.rvalue().ty() == ObjTy::MODULE || self.rvalue().ty() == ObjTy::CLASS);
        // SAFETY: The assert ensures this RValue contains a module or class.
        unsafe { self.rvalue().as_module() }
    }

    fn as_module_inner_mut(&mut self) -> &mut ModuleInner {
        assert!(self.rvalue().ty() == ObjTy::MODULE || self.rvalue().ty() == ObjTy::CLASS);
        // SAFETY: The assert ensures this RValue contains a module or class.
        unsafe { self.rvalue_mut().as_module_mut() }
    }

    pub(crate) fn as_array(self) -> Array {
        if self.ty() != Some(ObjTy::ARRAY) {
            crate::alloc::report_stale_object("Value::as_array", self);
            panic!("as_array: not an ARRAY: ty={:?}", self.ty());
        }
        Array::new_unchecked(self)
    }

    ///
    /// Frozen-checked acquisition of the `Array` wrapper for mutation.
    ///
    /// Fuses the two preconditions of mutating a container — it must not
    /// be frozen, and its mutations must run the generational write
    /// barrier — into a single call: the frozen check happens here, and
    /// the returned `Array` wrapper's methods (`push`, `set_index`, …)
    /// run the write barrier. So a mutating builtin is just
    /// `lfp.self_val().as_array_mut(&globals.store)?.push(v)`, and neither
    /// concern can be forgotten or drift apart. See
    /// `doc/gc.md`.
    ///
    pub(crate) fn as_array_mut(self, store: &Store) -> Result<Array> {
        self.ensure_not_frozen(store)?;
        Ok(self.as_array())
    }

    ///
    /// Get a reference of underlying array from `self`.
    ///
    pub(crate) fn as_array_inner(&self) -> &ArrayInner {
        assert_eq!(ObjTy::ARRAY, self.rvalue().ty());
        // SAFETY: The assert ensures this RValue contains an array.
        unsafe { self.rvalue().as_array() }
    }

    fn as_array_inner_mut(&mut self) -> &mut ArrayInner {
        assert_eq!(ObjTy::ARRAY, self.rvalue().ty());
        // SAFETY: The assert ensures this RValue contains an array.
        unsafe { self.rvalue_mut().as_array_mut() }
    }

    /// See `RValue::inline_copyable_array`: the elements of a literal the
    /// JIT can copy inline instead of calling `value_deep_copy`.
    pub(crate) fn inline_copyable_array(&self) -> Option<Vec<Value>> {
        self.try_rvalue()?.inline_copyable_array()
    }

    ///
    /// The runtime function a compiled literal instantiates this template
    /// with: [`Self::immediate_array_literal_copy`] for an all-immediate
    /// Array too long for the inline buffer, [`Self::value_deep_copy`]
    /// for everything else.
    ///
    pub(crate) fn literal_copy_fn(&self) -> extern "C" fn(Value) -> Value {
        if self.heap_copyable_array() {
            Self::immediate_array_literal_copy
        } else {
            Self::value_deep_copy
        }
    }

    ///
    /// The per-evaluation copy of an all-immediate Array literal past the
    /// inline capacity (`RValue::heap_copyable_array`, checked when the
    /// code was compiled). `value_deep_copy` would get the same object:
    /// an Array is not of an always-frozen class, neither the String CoW
    /// conversion nor the chilled mark applies to it, and each element's
    /// deep copy is the element itself — paid here as one exact-size copy
    /// of the element words instead of a dispatch per element.
    ///
    pub(crate) extern "C" fn immediate_array_literal_copy(val: Value) -> Self {
        val.rvalue().copy_immediate_array().pack()
    }

    /// Whether [`Self::immediate_array_literal_copy`] /
    /// [`Self::fill_immediate_array_cell`] apply to this literal template.
    pub(crate) fn heap_copyable_array(&self) -> bool {
        self.try_rvalue().is_some_and(|rv| rv.heap_copyable_array())
    }

    ///
    /// The JIT's form of [`Self::immediate_array_literal_copy`]: it has
    /// already allocated `cell` inline (header written, as for a short
    /// literal) and leaves only the body — the ivar table and the
    /// exact-size element buffer — to this call, which returns the cell.
    ///
    pub(crate) extern "C" fn fill_immediate_array_cell(cell: *mut RValue, template: Value) -> Self {
        // SAFETY: the compiled caller allocated `cell` immediately before
        // this call, wrote its header and nothing else, and compiled the
        // call only for a `heap_copyable_array` template.
        unsafe { template.rvalue().init_immediate_array_copy(cell) };
        Value::from_ptr(cell)
    }

    pub(crate) fn inline_copyable_string(&self) -> Option<(Vec<u8>, Encoding, u8)> {
        self.try_rvalue()?.inline_copyable_string()
    }

    pub(crate) fn try_array_ty(&self) -> Option<Array> {
        let rv = self.try_rvalue()?;
        match rv.ty() {
            ObjTy::ARRAY => Some(self.as_array()),
            _ => None,
        }
    }

    pub(crate) fn is_array_ty(&self) -> bool {
        self.try_array_ty().is_some()
    }

    pub(crate) fn is_process_string(&self) -> bool {
        self.try_rvalue().is_some_and(RValue::is_process_string)
    }

    pub(crate) fn as_rstring_inner(&self) -> &RStringInner {
        assert_eq!(ObjTy::STRING, self.rvalue().ty());
        // SAFETY: The assert ensures this RValue contains a string.
        unsafe { self.rvalue().as_rstring() }
    }

    pub(crate) fn as_rstring_inner_mut(&mut self) -> &mut RStringInner {
        assert_eq!(ObjTy::STRING, self.rvalue().ty());
        // SAFETY: The assert ensures this RValue contains a string.
        unsafe { self.rvalue_mut().as_rstring_mut() }
    }

    ///
    /// Mutation-checked acquisition of the `RString` wrapper (the String
    /// counterpart of `as_array_mut` / `as_hash_mut`).
    ///
    /// Runs `ensure_string_mutable` — emit the one-shot deprecation
    /// warning and clear the flag for a *chilled* string (`Symbol#to_s`),
    /// or raise `FrozenError` for a truly frozen one — then returns the
    /// `RString` wrapper for in-place mutation. A String's bytes are not
    /// `Value` references, so no write barrier is needed; this fuses only
    /// the chilled + frozen preconditions with acquisition. The wrapper is
    /// owned (not a borrow), so it can be mutated across several branches.
    ///
    pub(crate) fn as_string_mut(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
    ) -> Result<RString> {
        self.ensure_string_mutable(vm, globals)?;
        Ok(RString::new_unchecked(*self))
    }

    pub(crate) fn is_exception(&self) -> Option<&ExceptionInner> {
        let rv = self.try_rvalue()?;
        // SAFETY: The type check ensures this RValue contains an exception.
        unsafe {
            match rv.ty() {
                ObjTy::EXCEPTION => Some(rv.as_exception()),
                _ => None,
            }
        }
    }

    /// See [`RValue::exception_is_uninitialized`]. False for anything but
    /// an exception.
    pub(crate) fn exception_is_uninitialized(&self) -> bool {
        self.try_rvalue()
            .is_some_and(|rv| rv.ty() == ObjTy::EXCEPTION && rv.exception_is_uninitialized())
    }

    pub(crate) fn set_exception_uninitialized(&mut self) {
        if let Some(rv) = self.try_rvalue_mut() {
            rv.set_exception_uninitialized(true);
        }
    }

    /// See [`RValue::exception_receiver_first`].
    pub(crate) fn exception_receiver_first(&self) -> bool {
        self.try_rvalue()
            .is_some_and(|rv| rv.ty() == ObjTy::EXCEPTION && rv.exception_receiver_first())
    }

    pub(crate) fn set_exception_receiver_first(&mut self) {
        if let Some(rv) = self.try_rvalue_mut()
            && rv.ty() == ObjTy::EXCEPTION
        {
            rv.set_exception_receiver_first();
        }
    }

    pub(crate) fn set_exception_initialized(&mut self) {
        if let Some(rv) = self.try_rvalue_mut()
            && rv.ty() == ObjTy::EXCEPTION
        {
            rv.set_exception_uninitialized(false);
        }
    }

    pub(crate) fn is_exception_mut(&mut self) -> Option<&mut ExceptionInner> {
        let rv = self.try_rvalue_mut()?;
        // SAFETY: The type check ensures this RValue contains an exception.
        unsafe {
            match rv.ty() {
                ObjTy::EXCEPTION => Some(rv.as_exception_mut()),
                _ => None,
            }
        }
    }

    pub(crate) fn try_hash_ty(self) -> Option<Hashmap> {
        match self.try_rvalue()?.ty() {
            ObjTy::HASH => Some(Hashmap::new(self)),
            _ => None,
        }
    }

    pub(crate) fn as_hash(self) -> Hashmap {
        self.try_hash_ty()
            .unwrap_or_else(|| panic!("Value expected to be a hash but was {:?}", self.ty()))
    }

    ///
    /// Frozen-checked acquisition of the `Hashmap` wrapper for mutation
    /// (see `as_array_mut`): the frozen check runs here, the returned
    /// wrapper's `insert` / `set_defalut_*` run the write barrier.
    ///
    pub(crate) fn as_hash_mut(self, store: &Store) -> Result<Hashmap> {
        self.ensure_not_frozen(store)?;
        Ok(self.as_hash())
    }

    pub(crate) fn as_hashmap_inner(&self) -> HashRef<'_> {
        assert_eq!(ObjTy::HASH, self.rvalue().ty());
        // SAFETY: The assert ensures this RValue contains a hash.
        unsafe { self.rvalue().as_hashmap() }
    }

    /// Read-only access to the slot array of a `Struct` subclass
    /// instance. Asserts the receiver is a STRUCT-typed RValue.
    pub(crate) fn as_struct(&self) -> &StructInner {
        assert_eq!(ObjTy::STRUCT, self.rvalue().ty());
        // SAFETY: The assert ensures this RValue is a Struct instance.
        unsafe { self.rvalue().as_struct_inner() }
    }

    /// Mutable access to the slot array of a `Struct` subclass instance.
    ///
    /// Private on purpose: the only store path is the barriered
    /// `Value::set_struct_slot`, so a raw `&mut StructInner` (which could
    /// bypass the generational write barrier) cannot leak to builtins.
    fn as_struct_mut(&mut self) -> &mut StructInner {
        assert_eq!(ObjTy::STRUCT, self.rvalue().ty());
        // SAFETY: The assert ensures this RValue is a Struct instance.
        unsafe { self.rvalue_mut().as_struct_inner_mut() }
    }

    /// Returns Some(&StructInner) if `self` is a Struct instance, else None.
    pub(crate) fn try_struct(&self) -> Option<&StructInner> {
        if let Some(rv) = self.try_rvalue() {
            if rv.ty() == ObjTy::STRUCT {
                // SAFETY: ty() check ensures STRUCT variant.
                return Some(unsafe { rv.as_struct_inner() });
            }
        }
        None
    }

    /// Private on purpose (like `as_array_inner_mut`): outside this
    /// module tree, a mutable hash inner is only reachable through the
    /// `Hashmap` wrapper, whose `DerefMut`/inherent methods run the
    /// generational write barrier. This makes barrier bypass a type
    /// error rather than a code-review concern.
    fn as_hashmap_inner_mut(&mut self) -> HashRefMut<'_> {
        assert_eq!(ObjTy::HASH, self.rvalue().ty());
        // SAFETY: The assert ensures this RValue contains a hash.
        unsafe { self.rvalue_mut().as_hashmap_mut() }
    }

    pub(crate) fn as_regexp_inner(&self) -> &RegexpInner {
        assert_eq!(ObjTy::REGEXP, self.rvalue().ty());
        // SAFETY: The assert ensures this RValue contains a regexp.
        unsafe { self.rvalue().as_regex() }
    }

    pub(crate) fn as_regexp_inner_mut(&mut self) -> &mut RegexpInner {
        assert_eq!(ObjTy::REGEXP, self.rvalue().ty());
        // SAFETY: The assert ensures this RValue contains a regexp.
        unsafe { self.rvalue_mut().as_regex_mut() }
    }

    pub(crate) fn is_regex(&self) -> Option<Regexp> {
        let rv = self.try_rvalue()?;
        match rv.ty() {
            ObjTy::REGEXP => Some(Regexp::new_unchecked(*self)),
            _ => None,
        }
    }

    pub(crate) fn as_regexp(self) -> Regexp {
        self.is_regex().unwrap()
    }

    pub(crate) fn is_class_or_module(&self) -> Option<Module> {
        match self.try_rvalue()?.ty() {
            ObjTy::CLASS | ObjTy::MODULE => Some(Module::new_unchecked(*self)),
            _ => None,
        }
    }

    pub(crate) fn is_class(&self) -> Option<Module> {
        if self.try_rvalue()?.ty() == ObjTy::CLASS {
            Some(Module::new_unchecked(*self))
        } else {
            None
        }
    }

    pub(crate) fn is_module(&self) -> Option<Module> {
        if self.try_rvalue()?.ty() == ObjTy::MODULE {
            Some(Module::new_unchecked(*self))
        } else {
            None
        }
    }

    pub(crate) fn as_class(&self) -> Module {
        assert!(matches!(
            self.ty(),
            Some(ObjTy::CLASS) | Some(ObjTy::MODULE)
        ));
        Module::new_unchecked(*self)
    }

    pub(crate) fn as_class_id(&self) -> ClassId {
        self.as_class().id()
    }

    pub(crate) fn as_time(&self) -> &TimeInner {
        match self.rvalue().ty() {
            ObjTy::TIME => self.rvalue().as_time(),
            _ => unreachable!(),
        }
    }

    pub(crate) fn as_time_mut(&mut self) -> &mut TimeInner {
        match self.rvalue().ty() {
            ObjTy::TIME => self.rvalue_mut().as_time_mut(),
            _ => unreachable!(),
        }
    }

    pub(crate) fn is_range(&self) -> Option<&RangeInner> {
        if let Some(rvalue) = self.try_rvalue() {
            // SAFETY: The type check ensures this RValue contains a range.
            unsafe {
                match rvalue.ty() {
                    ObjTy::RANGE => Some(self.rvalue().as_range()),
                    _ => None,
                }
            }
        } else {
            None
        }
    }

    pub(crate) fn is_proc(self) -> Option<Proc> {
        if let Some(rvalue) = self.try_rvalue() {
            match rvalue.ty() {
                ObjTy::PROC => Some(Proc::new(self)),
                _ => None,
            }
        } else {
            None
        }
    }

    pub(crate) fn is_method(&self) -> Option<&MethodInner> {
        if let Some(rvalue) = self.try_rvalue() {
            match rvalue.ty() {
                ObjTy::METHOD => Some(self.rvalue().as_method()),
                _ => None,
            }
        } else {
            None
        }
    }

    pub(crate) fn is_umethod(&self) -> Option<&UMethodInner> {
        if let Some(rvalue) = self.try_rvalue() {
            match rvalue.ty() {
                ObjTy::UMETHOD => Some(self.rvalue().as_umethod()),
                _ => None,
            }
        } else {
            None
        }
    }

    pub(crate) fn expect_class_or_module(&self, store: &Store) -> Result<Module> {
        match self.is_class_or_module() {
            Some(class) => Ok(class),
            None => {
                let name = self.inspect(store);
                Err(MonorubyErr::is_not_class_nor_module(name))
            }
        }
    }

    /// The namespace check of a qualified constant path (`X::Y`,
    /// `class X::Y`, `X::Y = v`): CRuby's `vm_check_if_namespace`, which
    /// words its TypeError differently from the generic class-or-module
    /// checks.
    pub(crate) fn expect_namespace(&self, store: &Store) -> Result<Module> {
        self.is_class_or_module().ok_or_else(|| {
            MonorubyErr::typeerr(format!("{} is not a class/module", self.inspect(store)))
        })
    }

    /*pub(crate) fn expect_class_or_module_rescue(&self) -> Result<ClassId> {
        match self.is_class_or_module() {
            Some(class) => Ok(class),
            None => Err(MonorubyErr::is_not_class_nor_module_rescue()),
        }
    }*/

    pub(crate) fn expect_class(&self, globals: &Globals) -> Result<Module> {
        match self.is_class() {
            Some(class) => Ok(class),
            None => {
                let name = self.to_s(&globals.store);
                Err(MonorubyErr::is_not_class(name))
            }
        }
    }

    pub(crate) fn expect_module(&self, globals: &Globals) -> Result<Module> {
        self.is_module().ok_or_else(|| {
            let name = self.to_s(&globals.store);
            MonorubyErr::is_not_class(name)
        })
    }

    pub(crate) fn expect_symbol_or_string(&self, store: &Store) -> Result<IdentId> {
        if let Some(inner) = self.is_rstring_inner() {
            crate::builtins::string::check_symbol_bytes(store, inner, true)?;
        }
        self.try_symbol_or_string()
            .ok_or_else(|| MonorubyErr::is_not_symbol_nor_string(store, *self))
    }

    /// [`expect_symbol_or_string`] that looks up instead of interning; see
    /// [`try_symbol_or_existing_string`].
    pub(crate) fn expect_symbol_or_existing_string(
        &self,
        store: &Store,
    ) -> Result<Option<IdentId>> {
        if let Some(inner) = self.is_rstring_inner() {
            crate::builtins::string::check_symbol_bytes(store, inner, true)?;
        }
        self.try_symbol_or_existing_string()
            .ok_or_else(|| MonorubyErr::is_not_symbol_nor_string(store, *self))
    }

    pub(crate) fn expect_bytes(&self, store: &Store) -> Result<&[u8]> {
        if let Some(s) = self.is_rstring_inner() {
            Ok(&s)
        } else {
            Err(MonorubyErr::no_implicit_conversion(
                store,
                *self,
                STRING_CLASS,
            ))
        }
    }

    pub(crate) fn expect_string(&self, store: &Store) -> Result<String> {
        self.expect_str(store).map(|s| s.to_string())
    }

    pub(crate) fn expect_str(&self, store: &Store) -> Result<&str> {
        if let Some(s) = self.is_rstring_inner() {
            s.check_utf8()
        } else {
            Err(MonorubyErr::no_implicit_conversion(
                store,
                *self,
                STRING_CLASS,
            ))
        }
    }

    pub(crate) fn expect_integer(&self, store: &Store) -> Result<i64> {
        if let RV::Fixnum(i) = self.unpack() {
            Ok(i)
        } else {
            Err(MonorubyErr::no_implicit_conversion(
                store,
                *self,
                INTEGER_CLASS,
            ))
        }
    }

    pub(crate) fn expect_array_ty(&self, store: &Store) -> Result<Array> {
        if let Some(ary) = self.try_array_ty() {
            Ok(ary)
        } else {
            Err(MonorubyErr::no_implicit_conversion(
                store,
                *self,
                ARRAY_CLASS,
            ))
        }
    }

    pub(crate) fn expect_hash_ty(self, store: &Store) -> Result<Hashmap> {
        if let Some(h) = self.try_hash_ty() {
            Ok(h)
        } else {
            Err(MonorubyErr::no_implicit_conversion(store, self, HASH_CLASS))
        }
    }

    pub(crate) fn try_bytes(&self) -> Option<&RStringInner> {
        if let Some(rv) = self.try_rvalue() {
            // SAFETY: The type check ensures this RValue contains a string.
            unsafe {
                match rv.ty() {
                    ObjTy::STRING => Some(rv.as_rstring()),
                    _ => None,
                }
            }
        } else {
            None
        }
    }

    ///
    /// [`Self::is_rstring_inner`] restricted to a String whose class is
    /// exactly `String` — the condition under which a Hash may compare it
    /// by bytes instead of dispatching `eql?` (see
    /// `rvalue::hash::plain_string`).
    ///
    /// One `try_rvalue` for both questions: the type tag and the class sit
    /// in the same header word, and this is on the hash-probe path.
    ///
    pub(crate) fn is_plain_rstring_inner(&self) -> Option<&RStringInner> {
        let rv = self.try_rvalue()?;
        // SAFETY: the type check ensures this RValue contains a string.
        unsafe {
            match rv.ty() {
                ObjTy::STRING if rv.class() == STRING_CLASS => Some(rv.as_rstring()),
                _ => None,
            }
        }
    }

    pub(crate) fn is_rstring_inner(&self) -> Option<&RStringInner> {
        let rv = self.try_rvalue()?;
        // SAFETY: The type check ensures this RValue contains a string.
        unsafe {
            match rv.ty() {
                ObjTy::STRING => Some(rv.as_rstring()),
                _ => None,
            }
        }
    }

    pub(crate) fn is_rstring(&self) -> Option<RString> {
        let rv = self.try_rvalue()?;
        match rv.ty() {
            ObjTy::STRING => Some(RString::new_unchecked(*self)),
            _ => None,
        }
    }

    pub(crate) fn as_str(&self) -> &str {
        assert_eq!(ObjTy::STRING, self.rvalue().ty());
        // SAFETY: The assert ensures this RValue contains a string.
        // Panics if the string contains invalid UTF-8. Prefer expect_str()
        // for user-facing code paths.
        unsafe {
            self.rvalue()
                .as_str()
                .expect("as_str called on non-UTF-8 string")
        }
    }

    pub(crate) fn is_str(&self) -> Option<&str> {
        let rv = self.try_rvalue()?;
        // SAFETY: The type check ensures this RValue contains a string.
        // Returns None if the value is not a String OR if it contains
        // invalid UTF-8 byte sequences.
        unsafe {
            match rv.ty() {
                ObjTy::STRING => rv.as_str(),
                _ => None,
            }
        }
    }

    pub(crate) fn replace_string(&mut self, replace: String) {
        assert_eq!(ObjTy::STRING, self.rvalue().ty());
        // SAFETY: The assert ensures this RValue contains a string.
        unsafe { *self.rvalue_mut().as_rstring_mut() = RStringInner::from_string(replace) };
    }

    /// Replace the underlying `RStringInner` with the supplied one.
    /// Used by `sub!` / `gsub!` to land an already-built result
    /// (with cached cr / encoding) without an extra String round-trip.
    ///
    /// `inner` may be a view of another String's buffer (a clone of a
    /// sharer, `string_copy_inner`), which makes `self` one more sharer
    /// of that buffer's root: an edge the collector has to be told of,
    /// since `self` may be old and the root young (#2783).
    #[inline(always)]
    pub(crate) fn replace_with_inner(&mut self, inner: RStringInner) {
        assert_eq!(ObjTy::STRING, self.rvalue().ty());
        let root = inner.shared_root();
        // SAFETY: The assert ensures this RValue contains a string.
        unsafe { *self.rvalue_mut().as_rstring_mut() = inner };
        if let Some(root) = root {
            self.write_barrier(root);
        }
    }

    pub(crate) fn as_range(&self) -> &RangeInner {
        assert_eq!(ObjTy::RANGE, self.rvalue().ty());
        // SAFETY: The assert ensures this RValue contains a range.
        unsafe { self.rvalue().as_range() }
    }

    pub(crate) fn as_range_mut(&mut self) -> &mut RangeInner {
        assert_eq!(ObjTy::RANGE, self.rvalue().ty());
        // SAFETY: The assert ensures this RValue contains a range.
        unsafe { self.rvalue_mut().as_range_mut() }
    }

    pub(crate) fn as_iobuffer(&self) -> IoBuffer {
        assert_eq!(ObjTy::IO_BUFFER, self.rvalue().ty());
        IoBuffer::new_unchecked(*self)
    }

    pub(crate) fn as_io_inner(&self) -> &IoInner {
        assert_eq!(ObjTy::IO, self.rvalue().ty());
        // SAFETY: The assert ensures this RValue contains an IO object.
        unsafe { self.rvalue().as_io() }
    }

    pub(crate) fn as_io_inner_mut(&mut self) -> &mut IoInner {
        assert_eq!(ObjTy::IO, self.rvalue().ty());
        // SAFETY: The assert ensures this RValue contains an IO object.
        unsafe { self.rvalue_mut().as_io_mut() }
    }

    pub(crate) fn as_proc_inner(&self) -> &ProcInner {
        assert_eq!(ObjTy::PROC, self.rvalue().ty());
        // SAFETY: The assert ensures this RValue contains a proc.
        unsafe { self.rvalue().as_proc() }
    }

    pub(crate) fn as_proc_inner_mut(&mut self) -> &mut ProcInner {
        assert_eq!(ObjTy::PROC, self.rvalue().ty());
        // SAFETY: The assert ensures this RValue contains a proc.
        unsafe { self.rvalue_mut().as_proc_mut() }
    }

    pub fn as_method(&self) -> &MethodInner {
        assert_eq!(ObjTy::METHOD, self.rvalue().ty());
        self.rvalue().as_method()
    }

    pub fn as_umethod(&self) -> &UMethodInner {
        assert_eq!(ObjTy::UMETHOD, self.rvalue().ty());
        self.rvalue().as_umethod()
    }

    pub(crate) fn as_thread_inner(&self) -> &crate::value::rvalue::ThreadInner {
        assert_eq!(self.ty(), Some(ObjTy::THREAD));
        // SAFETY: type checked immediately above.
        unsafe { self.rvalue().as_thread() }
    }

    pub(crate) fn as_thread_inner_mut(&mut self) -> &mut crate::value::rvalue::ThreadInner {
        assert_eq!(self.ty(), Some(ObjTy::THREAD));
        // SAFETY: type checked immediately above.
        unsafe { self.rvalue_mut().as_thread_mut() }
    }

    pub fn as_fiber_inner(&self) -> &FiberInner {
        assert_eq!(ObjTy::FIBER, self.rvalue().ty());
        // SAFETY: The assert ensures this RValue contains a fiber.
        unsafe { self.rvalue().as_fiber() }
    }

    pub fn as_fiber_inner_mut(&mut self) -> &mut FiberInner {
        assert_eq!(ObjTy::FIBER, self.rvalue().ty());
        // SAFETY: The assert ensures this RValue contains a fiber.
        unsafe { self.rvalue_mut().as_fiber_mut() }
    }

    pub fn as_enumerator_inner(&self) -> &EnumeratorInner {
        assert_eq!(ObjTy::ENUMERATOR, self.rvalue().ty());
        // SAFETY: The assert ensures this RValue contains an enumerator.
        unsafe { self.rvalue().as_enumerator() }
    }

    pub fn as_enumerator_inner_mut(&mut self) -> &mut EnumeratorInner {
        assert_eq!(ObjTy::ENUMERATOR, self.rvalue().ty());
        // SAFETY: The assert ensures this RValue contains an enumerator.
        unsafe { self.rvalue_mut().as_enumerator_mut() }
    }

    pub fn try_iobuffer_inner(&self) -> Option<&IoBufferInner> {
        let rv = self.try_rvalue()?;
        (rv.ty() == ObjTy::IO_BUFFER).then(|| rv.as_io_buffer())
    }

    pub fn as_iobuffer_inner(&self) -> &IoBufferInner {
        self.rvalue().as_io_buffer()
    }

    pub fn as_iobuffer_inner_mut(&mut self) -> &mut IoBufferInner {
        self.rvalue_mut().as_io_buffer_mut()
    }

    /// The receiver's ConverterInner. `None` unless the value really
    /// is an `Encoding::Converter` (`ObjTy::CONVERTER`).
    pub fn try_converter_inner(&self) -> Option<&ConverterInner> {
        let rv = self.try_rvalue()?;
        (rv.ty() == ObjTy::CONVERTER).then(|| rv.as_converter())
    }

    pub fn as_converter_inner(&self) -> &ConverterInner {
        self.rvalue().as_converter()
    }

    pub fn as_converter_inner_mut(&mut self) -> &mut ConverterInner {
        self.rvalue_mut().as_converter_mut()
    }

    /// The receiver's WeakMapInner. `None` unless the value really is
    /// an `ObjectSpace::WeakMap` (`ObjTy::WEAKMAP`).
    pub fn try_weakmap_inner(&self) -> Option<&WeakMapInner> {
        let rv = self.try_rvalue()?;
        (rv.ty() == ObjTy::WEAKMAP).then(|| rv.as_weakmap())
    }

    pub fn as_weakmap_inner_mut(&mut self) -> &mut WeakMapInner {
        self.rvalue_mut().as_weakmap_mut()
    }

    /// The receiver's ArgfInner. `None` unless the value is an ARGF
    /// object (`ObjTy::ARGF`) — e.g. a bare `ARGF.class.allocate`.
    pub fn try_argf_inner(&self) -> Option<&ArgfInner> {
        let rv = self.try_rvalue()?;
        (rv.ty() == ObjTy::ARGF).then(|| rv.as_argf())
    }

    pub fn try_argf_inner_mut(&mut self) -> Option<&mut ArgfInner> {
        let rv = self.try_rvalue()?;
        if rv.ty() == ObjTy::ARGF {
            Some(self.rvalue_mut().as_argf_mut())
        } else {
            None
        }
    }

    pub fn as_arithmetic_sequence_inner(&self) -> &ArithmeticSequenceInner {
        assert_eq!(ObjTy::ARITHMETIC_SEQUENCE, self.rvalue().ty());
        // SAFETY: The assert ensures this RValue contains an arithmetic sequence.
        unsafe { self.rvalue().as_arithmetic_sequence() }
    }

    pub fn as_arithmetic_sequence_inner_mut(&mut self) -> &mut ArithmeticSequenceInner {
        assert_eq!(ObjTy::ARITHMETIC_SEQUENCE, self.rvalue().ty());
        // SAFETY: The assert ensures this RValue contains an arithmetic sequence.
        unsafe { self.rvalue_mut().as_arithmetic_sequence_mut() }
    }

    pub fn as_binding_inner(&self) -> &BindingInner {
        assert_eq!(ObjTy::BINDING, self.rvalue().ty());
        // SAFETY: The assert ensures this RValue contains a binding.
        unsafe { self.rvalue().as_binding() }
    }

    pub fn as_binding_inner_mut(&mut self) -> &mut BindingInner {
        assert_eq!(ObjTy::BINDING, self.rvalue().ty());
        // SAFETY: The assert ensures this RValue contains a binding.
        unsafe { self.rvalue_mut().as_binding_mut() }
    }

    pub fn as_match_data(&self) -> &MatchDataInner {
        assert_eq!(ObjTy::MATCHDATA, self.rvalue().ty());
        // SAFETY: The assert ensures this RValue contains match data.
        unsafe { self.rvalue().as_match_data() }
    }

    pub(crate) fn as_match_data_mut(&mut self) -> &mut MatchDataInner {
        assert_eq!(ObjTy::MATCHDATA, self.rvalue().ty());
        // SAFETY: The assert ensures this RValue contains match data.
        unsafe { self.rvalue_mut().as_match_data_mut() }
    }
}

impl Value {
    /// The value a literal stands for — how the test harness reads back
    /// the answer CRuby printed.
    ///
    /// The tree is built in Rust locals, which the collector does not
    /// scan, and storing a Hash key may dispatch its `#hash` (a Range, a
    /// Rational): a collection there would take the values built so far.
    /// None runs until the whole value is there.
    pub(crate) fn from_ast(node: &Node, globals: &mut Globals) -> Value {
        let mut vm = Executor::default();
        let gc_was_enabled = crate::alloc::ALLOC
            .with(|alloc| std::mem::replace(&mut alloc.borrow_mut().gc_enabled, false));
        let res = Self::from_ast_inner(node, &mut vm, globals, Encoding::UTF8);
        crate::alloc::ALLOC.with(|alloc| alloc.borrow_mut().gc_enabled = gc_was_enabled);
        res
    }

    fn from_ast_inner(
        node: &Node,
        vm: &mut Executor,
        globals: &mut Globals,
        src_enc: Encoding,
    ) -> Value {
        use crate::ast::NReal;

        match &node.kind {
            NodeKind::CompStmt(stmts) => {
                assert_eq!(1, stmts.len(), "multiple statements {stmts:?}");
                Self::from_ast_inner(&stmts[0], vm, globals, src_enc)
            }
            NodeKind::Integer(num) => Value::integer(*num),
            NodeKind::Bignum(num) => Value::bigint(num.clone()),
            NodeKind::Float(num) => Value::float(*num),
            NodeKind::Imaginary(r) => match r {
                NReal::Float(f) => Value::complex(0, *f),
                NReal::Integer(i) => Value::complex(0, *i),
                NReal::Bignum(b) => Value::complex(0, b.clone()),
            },
            NodeKind::Rational(deref!((n, d))) => Value::rational(n.clone(), d.clone()),
            NodeKind::RImaginary(deref!((n, d))) => {
                let f = n.to_f64().unwrap_or(f64::INFINITY) / d.to_f64().unwrap_or(f64::INFINITY);
                Value::complex(0, f)
            }
            NodeKind::Bool(b) => Value::bool(*b),
            NodeKind::Nil => Value::nil(),
            NodeKind::Symbol(sym) => Value::symbol_from_source_name(sym, src_enc),
            NodeKind::String(s) => Value::string_from_source_str(s, src_enc),
            NodeKind::Bytes(b) => Value::string_from_source_bytes(b, src_enc),
            NodeKind::EncodedString(b, name) => {
                let enc = Encoding::try_from_str(name).unwrap_or(Encoding::UTF8);
                Value::string_from_source_bytes(b, enc)
            }
            NodeKind::Array(v, ..) => {
                let iter = v
                    .iter()
                    .map(|node| Self::from_ast_inner(node, vm, globals, src_enc));
                Value::array_from_iter(iter)
            }
            NodeKind::Const(ConstInfo {
                toplevel,
                parent,
                prefix,
                name,
            }) => {
                assert_eq!(false, *toplevel);
                assert_eq!(None, *parent);
                if prefix.len() == 0 {
                    // CRuby's `p` prints non-finite Floats as the bare
                    // words `Infinity` / `NaN` (and `-Infinity`, which
                    // arrives as UnOp(Neg, Const("Infinity"))). They are
                    // not constants — map them to the float values when
                    // reconstructing the expected result (issue #930).
                    match name.as_str() {
                        "Infinity" => return Value::float(f64::INFINITY),
                        "NaN" => return Value::float(f64::NAN),
                        _ => {}
                    }
                    let constant = IdentId::get_id(name);
                    globals
                        .get_constant_noautoload(OBJECT_CLASS, constant)
                        .unwrap_or_else(|| {
                            panic!(
                                "test harness: cannot reconstruct CRuby output: \
                                 unresolved constant `{name}`"
                            )
                        })
                } else {
                    let mut module = globals
                        .get_constant_noautoload(OBJECT_CLASS, IdentId::get_id(&prefix[0]))
                        .unwrap();
                    for id in &prefix[1..] {
                        module = globals
                            .get_constant_noautoload(
                                module.is_class_or_module().unwrap().id(),
                                IdentId::get_id(id),
                            )
                            .unwrap();
                    }
                    globals
                        .get_constant_noautoload(
                            module.is_class_or_module().unwrap().id(),
                            IdentId::get_id(name),
                        )
                        .unwrap()
                }
            }
            NodeKind::Range {
                start: deref!(start),
                end: deref!(end),
                exclude_end,
                ..
            } => {
                let start = if let Some(start) = start {
                    Self::from_ast_inner(start, vm, globals, src_enc)
                } else {
                    Value::nil()
                };
                let end = if let Some(end) = end {
                    Self::from_ast_inner(end, vm, globals, src_enc)
                } else {
                    Value::nil()
                };
                Value::range(start, end, *exclude_end)
            }
            NodeKind::Hash(v, _splat) => {
                let mut map = RubyMap::default();
                for (k, v) in v.iter() {
                    let k = Self::from_ast_inner(k, vm, globals, src_enc);
                    let v = Self::from_ast_inner(v, vm, globals, src_enc);
                    map.insert(k, v, vm, globals).unwrap();
                }
                Value::hash(map)
            }
            NodeKind::UnOp(crate::ast::UnOp::Neg, deref!(inner)) => {
                let v = Self::from_ast_inner(inner, vm, globals, src_enc);
                match v.unpack() {
                    RV::Float(f) => Value::float(-f),
                    RV::Fixnum(i) => Value::integer(-i),
                    RV::BigInt(b) => Value::bigint(-b.clone()),
                    _ => panic!(
                        "test harness: cannot reconstruct negated CRuby output: {:?}",
                        node.kind
                    ),
                }
            }
            NodeKind::BinOp(crate::ast::BinOp::Div, deref!(lhs), deref!(rhs)) => {
                // CRuby's `p` outputs rationals as `(num/den)`, which parses as BinOp(Div).
                match (&lhs.kind, &rhs.kind) {
                    (NodeKind::Integer(n), NodeKind::Integer(d)) => Value::rational(*n, *d),
                    (
                        NodeKind::UnOp(crate::ast::UnOp::Neg, deref!(inner)),
                        NodeKind::Integer(d),
                    ) => {
                        if let NodeKind::Integer(n) = &inner.kind {
                            Value::rational(-n, *d)
                        } else {
                            unreachable!("{:?}", node.kind)
                        }
                    }
                    _ => {
                        let l = Self::from_ast_inner(lhs, vm, globals, src_enc);
                        let r = Self::from_ast_inner(rhs, vm, globals, src_enc);
                        match (l.unpack(), r.unpack()) {
                            (RV::Float(a), RV::Float(b)) => Value::float(a / b),
                            (RV::Fixnum(a), RV::Fixnum(b)) if b != 0 => Value::rational(a, b),
                            _ => panic!(
                                "test harness: cannot reconstruct division in \
                                 CRuby output: {:?}",
                                node.kind
                            ),
                        }
                    }
                }
            }
            NodeKind::BinOp(crate::ast::BinOp::Add, deref!(lhs), deref!(rhs)) => {
                let lhs = Self::from_ast_inner(lhs, vm, globals, src_enc);
                if let NodeKind::Imaginary(im) = &rhs.kind {
                    Value::complex(Real::try_from(globals, lhs).unwrap(), im.clone())
                } else {
                    unreachable!()
                }
            }
            NodeKind::BinOp(crate::ast::BinOp::Sub, deref!(lhs), deref!(rhs)) => {
                let lhs = Self::from_ast_inner(lhs, vm, globals, src_enc);
                if let NodeKind::Imaginary(im) = &rhs.kind {
                    Value::complex(
                        Real::try_from(globals, lhs).unwrap(),
                        -Real::from(im.clone()),
                    )
                } else {
                    unreachable!()
                }
            }
            _ => unreachable!("{:?}", node.kind),
        }
    }

    pub(crate) fn from_const_ast(node: &Node, src_enc: Encoding) -> Value {
        use crate::ast::NReal;
        match &node.kind {
            NodeKind::Integer(num) => Value::integer(*num),
            NodeKind::Bignum(num) => Value::bigint(num.clone()),
            NodeKind::Float(num) => Value::float(*num),
            NodeKind::Imaginary(r) => match r {
                NReal::Float(f) => Value::complex(0, *f),
                NReal::Integer(i) => Value::complex(0, *i),
                NReal::Bignum(b) => Value::complex(0, b.clone()),
            },
            NodeKind::Rational(deref!((n, d))) => Value::rational(n.clone(), d.clone()),
            NodeKind::RImaginary(deref!((n, d))) => {
                let f = n.to_f64().unwrap_or(f64::INFINITY) / d.to_f64().unwrap_or(f64::INFINITY);
                Value::complex(0, f)
            }
            NodeKind::Bool(b) => Value::bool(*b),
            NodeKind::Nil => Value::nil(),
            NodeKind::Symbol(sym) => Value::symbol_from_source_name(sym, src_enc),
            NodeKind::String(s) => Value::string_from_source_str(s, src_enc),
            NodeKind::Bytes(b) => Value::string_from_source_bytes(b, src_enc),
            NodeKind::EncodedString(b, name) => {
                let enc = Encoding::try_from_str(name).unwrap_or(Encoding::UTF8);
                Value::string_from_source_bytes(b, enc)
            }
            NodeKind::Array(v, ..) => {
                let iter = v.iter().map(|node| Self::from_const_ast(node, src_enc));
                Value::array_from_iter(iter)
            }
            NodeKind::Range {
                start: deref!(start),
                end: deref!(end),
                exclude_end,
                ..
            } => {
                let start = if let Some(start) = start {
                    Self::from_const_ast(start, src_enc)
                } else {
                    Value::nil()
                };
                let end = if let Some(end) = end {
                    Self::from_const_ast(end, src_enc)
                } else {
                    Value::nil()
                };
                Value::range(start, end, *exclude_end)
            }
            _ => unreachable!("{:?}", node.kind),
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
#[repr(transparent)]
pub struct Immediate(std::num::NonZeroU64);

impl Deref for Immediate {
    type Target = Value;

    fn deref(&self) -> &Self::Target {
        unsafe { &*(self as *const Immediate as *const Value) }
    }
}

impl AsRef<Value> for Immediate {
    fn as_ref(&self) -> &Value {
        self.deref()
    }
}

impl Debug for Immediate {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let v: Value = (*self).into();
        write!(f, "{:?}", v)
    }
}

impl Immediate {
    fn from_u64(u: u64) -> Immediate {
        Immediate(std::num::NonZeroU64::new(u).unwrap())
    }

    ///
    /// ## Safety: Caller must ensure `u` is not zero.
    ///
    const unsafe fn from_u64_unchecked(u: u64) -> Immediate {
        Immediate(unsafe { std::num::NonZeroU64::new_unchecked(u) })
    }

    pub const fn nil() -> Self {
        unsafe { Immediate::from_u64_unchecked(NIL_VALUE) }
    }

    pub const fn bool(b: bool) -> Self {
        unsafe { Immediate::from_u64_unchecked(if b { TRUE_VALUE } else { FALSE_VALUE }) }
    }

    fn fixnum(num: i64) -> Self {
        unsafe { Immediate::from_u64_unchecked((num << 1) as u64 | 0b1) }
    }

    pub fn symbol(id: IdentId) -> Self {
        unsafe { Immediate::from_u64_unchecked((id.get() as u64) << 32 | TAG_SYMBOL) }
    }

    pub fn flonum(num: f64) -> Option<Self> {
        if num == 0.0 {
            // -0.0 == 0.0 in IEEE 754, but Ruby distinguishes them.
            // Store -0.0 as a heap float to preserve the sign bit.
            if num.is_sign_negative() {
                return None;
            }
            return Some(unsafe { Self::from_u64_unchecked(FLOAT_ZERO) });
        }
        let unum = f64::to_bits(num);
        let exp = ((unum >> 60) & 0b111) + 1;
        if (exp & 0b0110) == 0b0100 {
            Some(unsafe { Self::from_u64_unchecked(((unum.rotate_left(3)) & !1) | 2) })
        } else {
            None
        }
    }

    pub fn check_fixnum(i: i64) -> Option<Self> {
        if Value::is_i63(i) {
            Some(Immediate::fixnum(i))
        } else {
            None
        }
    }

    pub fn try_fixnum(self) -> Option<Fixnum> {
        let i = (*self).try_fixnum()?;
        Some(Fixnum(i))
    }

    pub fn try_flonum(self) -> Option<Flonum> {
        let f = (*self).try_float()?;
        Some(Flonum(f))
    }
}

/// A Value that is guaranteed to be a Fixnum (i63 integer).
#[derive(Clone, Copy, PartialEq, Eq)]
pub struct Fixnum(i64);

impl Fixnum {
    pub fn get(&self) -> i64 {
        self.0
    }
}

impl From<Fixnum> for Immediate {
    fn from(f: Fixnum) -> Self {
        Immediate::fixnum(f.0)
    }
}

impl From<Fixnum> for Value {
    fn from(f: Fixnum) -> Self {
        Value::fixnum(f.0)
    }
}

/// A Value that is guaranteed to be a Flonum (inline-encoded f64).
#[derive(Clone, Copy, PartialEq)]
pub struct Flonum(f64);

impl Flonum {
    pub fn get(&self) -> f64 {
        self.0
    }
}

impl From<Flonum> for Immediate {
    fn from(f: Flonum) -> Self {
        Immediate::flonum(f.0).unwrap()
    }
}

impl From<Flonum> for Value {
    fn from(f: Flonum) -> Self {
        Value::float(f.0)
    }
}

#[derive(Clone, Copy, PartialEq, Eq)]
#[repr(transparent)]
pub struct RubySymbol(std::num::NonZeroU64);

impl Deref for RubySymbol {
    type Target = Value;

    fn deref(&self) -> &Self::Target {
        unsafe { &*(self as *const RubySymbol as *const Value) }
    }
}

impl AsRef<Value> for RubySymbol {
    fn as_ref(&self) -> &Value {
        self.deref()
    }
}

impl RubySymHash for RubySymbol {
    fn ruby_hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.0.hash(state);
    }

    /// Where every other probe files the Symbol: under the digest of its
    /// hash value ([`Value::packed_hash_value`]).
    #[inline]
    fn ruby_digest<S: std::hash::BuildHasher>(&self, _: &S) -> u64 {
        let (hash_value, _) = self.packed_hash_value(&rubymap::RubyRandomState::new());
        rubymap::digest_of_hash_value(hash_value)
    }
}

impl RubySymEql for RubySymbol {
    fn eql(&self, other: &Self) -> bool {
        self.0 == other.0
    }
}

impl RubySymbol {
    pub fn new(id: IdentId) -> Self {
        RubySymbol(Value::symbol(id).0)
    }
}

#[derive(Clone, PartialEq)]
pub enum RV<'a> {
    Invalid,
    Nil,
    Bool(bool),
    Fixnum(i64),
    BigInt(&'a BigInt),
    Float(f64),
    Symbol(IdentId),
    Complex(&'a num::complex::Complex<Real>),
    Rational(&'a RationalInner),
    String(&'a RStringInner),
    Object(&'a RValue),
}

impl<'a> std::fmt::Debug for RV<'a> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            RV::Invalid => write!(f, "INVALID"),
            RV::Nil => write!(f, "nil"),
            RV::Bool(b) => write!(f, "{b:?}"),
            RV::Fixnum(n) => write!(f, "{n}"),
            RV::BigInt(n) => write!(f, "Bignum({n})"),
            RV::Float(n) => write!(f, "{}", ruby_float_to_s(*n)),
            RV::Complex(c) => write!(f, "{:?}", c),
            RV::Rational(r) => write!(f, "{}", r.inspect()),
            RV::Symbol(id) => write!(f, ":{}", id),
            RV::String(s) => write!(f, "\"{}\"", String::from_utf8_lossy(s.as_bytes())),
            RV::Object(rvalue) => write!(f, "{rvalue:?}"),
        }
    }
}

impl<'a> std::fmt::Display for RV<'a> {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            RV::Invalid => write!(f, "INVALID"),
            RV::Nil => write!(f, "nil"),
            RV::Bool(b) => write!(f, "{b:?}"),
            RV::Fixnum(n) => write!(f, "{n}"),
            RV::BigInt(n) => write!(f, "{n}"),
            RV::Float(n) => write!(f, "{}", ruby_float_to_s(*n)),
            RV::Complex(c) => write!(f, "{}", c),
            RV::Rational(r) => write!(f, "{}", r.to_s()),
            RV::Symbol(id) => write!(f, ":{}", id),
            RV::String(s) => write!(f, "\"{}\"", String::from_utf8_lossy(s.as_bytes())),
            RV::Object(rvalue) => write!(f, "{rvalue:?}"),
        }
    }
}
