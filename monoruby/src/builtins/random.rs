use super::*;
use crate::globals::prng::{
    Mt, MtDraw, MtInPlace, build_mt, next_real, next_real_inclusive, rand_int, ulong_limited,
};
use num::{Signed, Zero};

//
// Random class
//

pub(super) fn init(globals: &mut Globals) {
    // CRuby's `Random::Base`: the generator methods, with no allocator (an
    // extension's generator class gives its own).
    //
    // It is made with no name: it is `Random`'s superclass and a constant
    // of `Random` at once.
    let object = globals.object_class();
    let base = globals.store.define_unnamed_class(Some(object));
    let klass = globals.define_class("Random", base, OBJECT_CLASS).id();
    let base = base.id();
    globals.store[base].set_name("Base".to_string());
    globals.store[base].set_parent(klass);
    globals.set_constant_by_str(klass, "Base", globals.store[base].get_module().as_val());
    globals.store[base].clear_alloc_func();
    globals.store[klass].set_alloc_func(crate::default_alloc_func);
    globals.define_builtin(klass, builtin_sig("srand", RANDOM_SRAND_SIG).class_method());
    globals.define_builtin(klass, builtin_sig("rand", RANDOM_RAND_SIG).class_method());
    globals.define_builtin(
        klass,
        builtin_sig("random_number", RANDOM_RAND_SIG).class_method(),
    );
    globals.define_builtin(klass, builtin_sig("urandom", URANDOM_SIG).class_method());
    globals.define_builtin(klass, builtin_sig("bytes", RANDOM_BYTES_SIG).class_method());
    globals.define_builtin_class_func(klass, "new_seed", new_seed, 0);
    globals.define_builtin_class_func(klass, "seed", random_seed, 0);
    globals.define_builtin(
        base,
        builtin_sig("initialize", RANDOM_INIT_M_SIG).private(),
    );
    globals.define_builtin(
        klass,
        builtin_sig("initialize_copy", RANDOM_INIT_COPY_SIG).private(),
    );
    globals.define_builtin(base, builtin_sig("rand", RAND_SIG));
    // CRuby defines `Random::Formatter#random_number` in C (random.c) and the
    // stdlib `random/formatter` builds its helpers on it; binding it here on
    // the instance side (the class side is bound above) keeps the vendored
    // formatter working for `Random.new.alphanumeric` etc. The Formatter
    // module wiring itself lives in `builtins/random.rb`.
    globals.define_builtin(klass, builtin_sig("random_number", RAND_SIG));
    globals.define_builtin(base, builtin_sig("bytes", INSTANCE_BYTES_SIG));
    globals.define_builtin_func(base, "seed", inst_seed, 0);
    // `state` and `left`: the generator as CRuby's debugging accessors
    // show it (random.c, `rand_mt_state` / `rand_mt_left`), private, on
    // an instance and, for the default generator, on the class.
    globals.define_builtin(klass, builtin("state", inst_state, 0).private());
    globals.define_builtin(klass, builtin("left", inst_left, 0).private());
    globals.define_builtin(
        klass,
        builtin("state", default_state, 0).class_method().private(),
    );
    globals.define_builtin(
        klass,
        builtin("left", default_left, 0).class_method().private(),
    );
    globals.define_builtin(klass, builtin_sig("==", INST_EQ_SIG));
    // CRuby keeps both halves of the Marshal protocol private on Random.
    globals.define_builtin(klass, builtin("marshal_dump", marshal_dump, 0).private());
    globals.define_builtin(
        klass,
        builtin_sig("marshal_load", MARSHAL_LOAD_SIG).private(),
    );
}

/// The number of words in the Mersenne-Twister state table. CRuby's
/// `left` counts *down* from here as words are consumed, where
/// monoruby's `Mt` counts an index *up*: `left == MT_WORDS + 1 - mti`
/// throughout, including the `mti == MT_WORDS` state a freshly seeded
/// generator starts in (`left == 1`, "regenerate on the next draw").
const MT_WORDS: usize = 624;

///
/// ### Random#marshal_dump
///
/// `[state, left, seed]`, as CRuby's `rand_mt_dump` writes it: the 624
/// state words packed least-significant-word-first into one Integer,
/// the count of words left in the current block, and the seed.
///
#[monoruby_builtin]
fn marshal_dump(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let (mt, _) = load_mt(globals, self_);
    let (seed, _) = load_state(globals, self_);
    Ok(Value::array_from_vec(vec![mt_state(&mt), mt_left(&mt), seed]))
}

/// The 624 state words of a generator packed least-significant-word-first
/// into one Integer (CRuby's `rand_mt_state`).
fn mt_state(mt: &Mt) -> Value {
    let mut bytes = Vec::with_capacity(MT_WORDS * 4);
    for w in mt.words() {
        bytes.extend_from_slice(&w.to_le_bytes());
    }
    Value::bigint(num::BigInt::from_bytes_le(num::bigint::Sign::Plus, &bytes))
}

/// The count of words left in the generator's current block (CRuby's
/// `rand_mt_left`).
fn mt_left(mt: &Mt) -> Value {
    Value::integer((MT_WORDS + 1 - mt.index()) as i64)
}

///
/// ### Random#marshal_load
///
/// Restores the generator from `marshal_dump`'s triple, so a dump
/// written by CRuby loads here and goes on producing the same sequence.
///
#[monoruby_builtin]
fn marshal_load(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg: Value,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let ary = arg
        .try_array_ty()
        .ok_or_else(|| MonorubyErr::wrong_argument_type(&globals.store, arg, "Array"))?;
    if ary.len() != 3 {
        return Err(MonorubyErr::argumenterr("marshaled random data is too short"));
    }
    let state = match ary[0].unpack() {
        RV::BigInt(n) => n.clone(),
        RV::Fixnum(i) => num::BigInt::from(i),
        _ => return Err(MonorubyErr::typeerr("marshaled random state is not an Integer")),
    };
    let (_, mut bytes) = state.to_bytes_le();
    bytes.resize(MT_WORDS * 4, 0);
    let mut words = [0u32; MT_WORDS];
    for (i, c) in bytes[..MT_WORDS * 4].chunks_exact(4).enumerate() {
        words[i] = u32::from_le_bytes([c[0], c[1], c[2], c[3]]);
    }
    // CRuby clamps a `left` past the table size; anything below 1 would
    // mean "no words consumed yet", which is `left == 1` here too.
    let left = ary[1].coerce_to_i64(&globals.store)?.clamp(1, MT_WORDS as i64) as usize;
    let mt = Mt::from_words(words, MT_WORDS + 1 - left);
    globals.store.set_ivar(self_, ivar_seed(), ary[2])?;
    store_mt(globals, self_, &mt, 0)?;
    Ok(Value::nil())
}

// --- CRuby-compatible Mersenne-Twister helpers ---------------------------
//
// A per-instance `Random` keeps three internal ivars: its original seed
// (`Random#seed`), the number of 32-bit words drawn so far, and the
// generator's *live* state — the 624-word MT table plus position,
// serialized into a binary String (`Mt::to_bytes`). Each operation
// deserializes the state, draws, and writes the advanced state back, so
// a draw costs O(1) regardless of how many preceded it.
//
// It used to persist only `(seed, count)` and rebuild the generator from
// the seed on every call, replaying every previously drawn word — O(n)
// per draw, quadratic over a generator's lifetime. yjit-bench `splay`
// draws from one `Random.new(42)` forever: each iteration was slower
// than the last (1.0 s → 1.9 s and climbing), the harness never
// converged, and the run hit the 400 s cap. The rebuild path survives
// as `mt_at`, the fallback for an instance whose state ivar is missing
// (e.g. an allocated-but-uninitialized object).

// The hidden ivar names, interned once: `IdentId::get_id` takes the
// identifier table's lock and hashes the name (~170 Ir), and a draw
// reads these five times — most of a `Random#rand` call.
fn ivar_seed() -> IdentId {
    static ID: std::sync::OnceLock<IdentId> = std::sync::OnceLock::new();
    *ID.get_or_init(|| IdentId::get_id("/random_seed"))
}
fn ivar_cnt() -> IdentId {
    static ID: std::sync::OnceLock<IdentId> = std::sync::OnceLock::new();
    *ID.get_or_init(|| IdentId::get_id("/random_cnt"))
}
fn ivar_state() -> IdentId {
    static ID: std::sync::OnceLock<IdentId> = std::sync::OnceLock::new();
    *ID.get_or_init(|| IdentId::get_id("/random_state"))
}

fn load_state(globals: &Globals, self_: Value) -> (Value, u64) {
    let seed = globals
        .store
        .get_ivar(self_, ivar_seed())
        .unwrap_or(Value::integer(0));
    let cnt = globals
        .store
        .get_ivar(self_, ivar_cnt())
        .and_then(|v| v.try_fixnum())
        .unwrap_or(0) as u64;
    (seed, cnt)
}

fn mt_at(seed: Value, cnt: u64) -> Mt {
    let mut mt = build_mt(seed);
    for _ in 0..cnt {
        mt.next_u32();
    }
    mt
}

/// The instance's live generator and draw count. Deserialized from the
/// state ivar; rebuilt from `(seed, count)` only when that ivar is
/// absent or malformed.
fn load_mt(globals: &Globals, self_: Value) -> (Mt, u64) {
    let (seed, cnt) = load_state(globals, self_);
    let mt = globals
        .store
        .get_ivar(self_, ivar_state())
        .and_then(|v| v.is_rstring_inner().and_then(|s| Mt::from_bytes(s.as_bytes())))
        .unwrap_or_else(|| mt_at(seed, cnt));
    (mt, cnt)
}

/// Persist the generator and draw count. The state String is rewritten
/// in place when present (it is private to this instance — `dup`
/// clones it in `initialize_copy`), else created.
fn store_mt(globals: &mut Globals, self_: Value, mt: &Mt, cnt: u64) -> Result<()> {
    let bytes = mt.to_bytes();
    match globals.store.get_ivar(self_, ivar_state()) {
        Some(mut v) if v.is_rstring_inner().is_some() => {
            v.replace_with_inner(RStringInner::bytes(&bytes));
        }
        _ => {
            globals
                .store
                .set_ivar(self_, ivar_state(), Value::bytes(bytes))?;
        }
    }
    globals
        .store
        .set_ivar(self_, ivar_cnt(), Value::integer(cnt as i64))?;
    Ok(())
}

/// Run `f` over the instance's live generator *in place* — the
/// `/random_state` String is advanced where it lies (`MtInPlace`), so a
/// draw costs O(1) instead of a 2.5 KB deserialize/serialize round trip.
/// The count ivar is updated afterwards. A missing or malformed state
/// String is materialized from `(seed, count)` first.
///
/// `f` must not run Ruby code: it holds a mutable borrow of the state
/// String's buffer. Coerce arguments before calling this.
fn with_mt_in_place<R>(
    globals: &mut Globals,
    self_: Value,
    f: impl FnOnce(&mut MtInPlace<'_>, &mut u64) -> R,
) -> Result<R> {
    let (seed, mut cnt) = load_state(globals, self_);
    let state_ok = globals
        .store
        .get_ivar(self_, ivar_state())
        .and_then(|v| v.is_rstring_inner().map(|s| s.len() == Mt::STATE_BYTES))
        .unwrap_or(false);
    if !state_ok {
        let mt = mt_at(seed, cnt);
        globals
            .store
            .set_ivar(self_, ivar_state(), Value::bytes(mt.to_bytes()))?;
    }
    let mut state = globals.store.get_ivar(self_, ivar_state()).unwrap();
    let res = {
        let bytes = state.as_rstring_inner_mut().as_bytes_mut();
        match MtInPlace::new(bytes) {
            Some(mut mt) => f(&mut mt, &mut cnt),
            None => {
                // A state String of the right length but an impossible
                // position: rebuild it and go again.
                let fresh = mt_at(seed, cnt).to_bytes();
                bytes.copy_from_slice(&fresh);
                let mut mt = MtInPlace::new(bytes).expect("freshly serialized state");
                f(&mut mt, &mut cnt)
            }
        }
    };
    globals
        .store
        .set_ivar(self_, ivar_cnt(), Value::integer(cnt as i64))?;
    Ok(res)
}

///
/// A multi-draw session over one `Random` instance's generator.
///
/// The generator is loaded once, advanced across every draw — one per
/// element for `Array#shuffle` — and written back by `finish`.
///
pub(super) struct RandomDraw {
    receiver: Value,
    mt: Mt,
    cnt: u64,
}

impl RandomDraw {
    pub(super) fn new(globals: &Globals, receiver: Value) -> Self {
        let (mt, cnt) = load_mt(globals, receiver);
        Self { receiver, mt, cnt }
    }

    /// Uniform integer in `[0, max]` — CRuby's `rb_random_ulong_limited`
    /// drawn from this instance's generator.
    pub(super) fn ulong_limited(&mut self, max: u64) -> u64 {
        ulong_limited(&mut self.mt, &mut self.cnt, max)
    }

    /// Persist the advanced generator back onto the receiver.
    pub(super) fn finish(self, globals: &mut Globals) -> Result<()> {
        store_mt(globals, self.receiver, &self.mt, self.cnt)
    }
}

fn random_seed_value() -> Value {
    let mut buf = [0u8; 16];
    let _ = getrandom::fill(&mut buf);
    Value::bigint(num::BigInt::from_bytes_le(num::bigint::Sign::Plus, &buf))
}

/// CRuby `rb_to_int`-style seed coercion (`to_int`); Integers are kept
/// exactly (so huge Bignum seeds survive).
fn coerce_seed(vm: &mut Executor, globals: &mut Globals, arg: Value) -> Result<Value> {
    match arg.unpack() {
        RV::Fixnum(_) | RV::BigInt(_) => Ok(arg),
        _ => arg.coerce_to_int(vm, globals),
    }
}

fn to_bigint(v: Value) -> num::BigInt {
    match v.unpack() {
        RV::Fixnum(i) => num::BigInt::from(i),
        RV::BigInt(b) => b.clone(),
        RV::Float(f) => num::BigInt::from(f as i64),
        _ => num::BigInt::from(0),
    }
}

///
/// ### Random#initialize
///
/// - new(seed = Random.new_seed) -> Random
///
/// [https://docs.ruby-lang.org/ja/latest/method/Random/s/new.html]
#[monoruby_builtin]
fn random_init_m(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let seed = match arg0 {
        None => random_seed_value(),
        Some(v) => coerce_seed(vm, globals, v)?,
    };
    globals.store.set_ivar(self_, ivar_seed(), seed)?;
    let mt = build_mt(seed);
    // A fresh state String: never share one between instances.
    globals
        .store
        .set_ivar(self_, ivar_state(), Value::bytes(mt.to_bytes()))?;
    globals
        .store
        .set_ivar(self_, ivar_cnt(), Value::integer(0))?;
    Ok(Value::nil())
}

///
/// ### Random#initialize_copy (the #dup / #clone hook)
///
/// The shallow copy shares the state String with the original, and the
/// state is advanced in place — give the copy its own so the two
/// generators continue independently (CRuby: a dup'd Random replays the
/// same sequence as its source from that point on).
#[monoruby_builtin]
fn random_init_copy(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    src: Value,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let (mt, cnt) = load_mt(globals, src);
    globals
        .store
        .set_ivar(self_, ivar_state(), Value::bytes(mt.to_bytes()))?;
    globals
        .store
        .set_ivar(self_, ivar_cnt(), Value::integer(cnt as i64))?;
    Ok(self_)
}

///
/// ### Random#seed
///
/// [https://docs.ruby-lang.org/ja/latest/method/Random/i/seed.html]
#[monoruby_builtin]
fn inst_seed(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let (seed, _) = load_state(globals, lfp.self_val());
    Ok(seed)
}

///
/// ### Random#state
///
/// Private: the generator's state table as one Integer, the first
/// element of what `marshal_dump` writes.
#[monoruby_builtin]
fn inst_state(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let (mt, _) = load_mt(globals, lfp.self_val());
    Ok(mt_state(&mt))
}

///
/// ### Random#left
///
/// Private: how many words of the current block are left to draw.
#[monoruby_builtin]
fn inst_left(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let (mt, _) = load_mt(globals, lfp.self_val());
    Ok(mt_left(&mt))
}

///
/// ### Random.state
///
/// Private: `Random#state` of the default generator.
#[monoruby_builtin]
fn default_state(_: &mut Executor, globals: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(globals.random_with_mt(|mt, _| mt_state(mt)))
}

///
/// ### Random.left
///
/// Private: `Random#left` of the default generator.
#[monoruby_builtin]
fn default_left(_: &mut Executor, globals: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(globals.random_with_mt(|mt, _| mt_left(mt)))
}

///
/// ### Random#==
///
/// Two `Random`s are equal iff they would produce the same subsequent
/// sequence (same seed and same number of values drawn).
#[monoruby_builtin]
fn inst_eq(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    other: Value,
) -> Result<Value> {
    let self_ = lfp.self_val();
    if self_.class() != other.class() {
        return Ok(Value::bool(false));
    }
    let (ma, _) = load_mt(globals, self_);
    let (mb, _) = load_mt(globals, other);
    Ok(Value::bool(ma == mb))
}

///
/// ### Random.seed
///
/// - seed -> Integer
///
/// The seed of the default generator.
#[monoruby_builtin]
fn random_seed(_: &mut Executor, globals: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(globals.random_seed_value())
}

///
/// ### Random.srand
///
/// - srand -> Integer
/// - srand(number) -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/Random/s/srand.html]
#[monoruby_builtin]
fn random_srand(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    // The previous seed is echoed back *exactly* as given (a Bignum seed
    // returns that Bignum), so the reported value is kept as a Value.
    let old_seed = globals.random_seed_value();
    let arg = match arg0 {
        None => {
            globals.random_init(None);
            return Ok(old_seed);
        }
        Some(v) => {
            // Coerce non-Integers through #to_int (CRuby).
            if v.try_fixnum().is_some() || matches!(v.unpack(), RV::BigInt(_)) {
                v
            } else if let Some(res) = crate::coerce::check_funcall(vm, globals, v, IdentId::TO_INT)?
            {
                if res.try_fixnum().is_none() && !matches!(res.unpack(), RV::BigInt(_)) {
                    return Err(MonorubyErr::no_implicit_conversion(
                        &globals.store,
                        v,
                        INTEGER_CLASS,
                    ));
                }
                res
            } else {
                return Err(MonorubyErr::no_implicit_conversion(
                    &globals.store,
                    v,
                    INTEGER_CLASS,
                ));
            }
        }
    };
    // Every word of the seed feeds the Mersenne Twister (CRuby
    // rand_init); the exact Integer is reported back by the next srand.
    globals.random_init_with(arg);
    Ok(old_seed)
}

///
/// ### Random.rand
///
/// - rand -> Float
/// - rand(max) -> Integer | Float
/// - rand(range) -> Integer | Float
///
/// Also bound as `Random.random_number`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Random/s/rand.html]
#[monoruby_builtin]
fn random_rand(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    // Same argument handling as `Random#rand`, drawn from the global
    // PRNG (CRuby: `Random.rand` is `Random::DEFAULT.rand`).
    let req = prepare_rand(vm, globals, arg0)?;
    Ok(globals.random_with_mt(|mt, c| draw_rand(mt, c, req)))
}

///
/// ### Random#rand
///
/// - rand -> Float
/// - rand(max) -> Integer
/// - rand(range) -> Integer | Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/Random/i/rand.html]
#[monoruby_builtin]
fn rand(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let self_ = lfp.self_val();
    // Argument coercion may run Ruby code; it happens before the
    // generator's buffer is borrowed for the draw.
    let req = prepare_rand(vm, globals, arg0)?;
    with_mt_in_place(globals, self_, |mt, c| draw_rand(mt, c, req))
}

/// A `Random#rand` request with its argument fully coerced, so the draw
/// itself runs no Ruby code.
enum RandReq {
    /// `rand` — a Float in `[0, 1)`.
    Real,
    /// `rand(int)` with a positive Fixnum — an Integer in `[0, max)`,
    /// drawn as CRuby's `rand_int` draws a Fixnum limit
    /// (`random_ulong_limited`), without the BigInt round trip.
    SmallInt(u64),
    /// `rand(int)` — an Integer in `[0, max)`.
    Int(num::BigInt),
    /// `rand(float)` — a Float in `[0, max)` (`0.0` means `[0, 1)`).
    FloatMax(f64),
    /// `rand(a..b)` over Integers (Fixnum or Bignum end points).
    IntRange(IntSpan),
    /// `rand(a..b)` with a Float end point: `s + real * (e - s)`, the
    /// real drawn inclusively for `..` (CRuby `int_pair_to_real_inclusive`)
    /// and half-open for `...`.
    FloatRange { start: f64, end: f64, excl: bool },
}

/// CRuby's `domain_error` for a Range without one of its ends
/// (`rand(1..)`, `rand(..1)`): `Errno::EDOM`.
pub(super) fn range_domain_error(globals: &Globals) -> MonorubyErr {
    MonorubyErr::errno_plain(
        &globals.store,
        &std::io::Error::from_raw_os_error(libc::EDOM),
    )
}

fn prepare_rand(vm: &mut Executor, globals: &mut Globals, arg: Option<Value>) -> Result<RandReq> {
    let arg = match arg {
        Some(v) => v,
        None => return Ok(RandReq::Real),
    };
    // Range: `rand(a..b)` / `rand(a...b)`.
    if let Some(r) = arg.is_range() {
        let start = r.start();
        let end = r.end();
        let excl = r.exclude_end();
        if start.is_nil() || end.is_nil() {
            return Err(range_domain_error(globals));
        }
        // `Random#rand` rejects an empty range (`Kernel#rand` is the one
        // that answers nil).
        let empty = |globals: &Globals| {
            MonorubyErr::argumenterr(format!(
                "invalid argument - {}",
                arg.inspect(&globals.store)
            ))
        };
        if let Some(span) = IntSpan::new(start, end, excl) {
            if span.is_empty() {
                return Err(empty(globals));
            }
            return Ok(RandReq::IntRange(span));
        }
        // If either end point is a Float, both are treated as Floats.
        if let (Some(s), Some(e)) = (num_to_f(start), num_to_f(end)) {
            if e < s || (excl && e <= s) {
                return Err(empty(globals));
            }
            return Ok(RandReq::FloatRange { start: s, end: e, excl });
        }
        return Err(MonorubyErr::argumenterr("bad value for range"));
    }
    // `rand(nil)` is not `rand`: CRuby's `check_random_number` names the
    // argument, which reads as nothing.
    if arg.is_nil() {
        return Err(MonorubyErr::argumenterr("invalid argument - "));
    }
    // Float maximum.
    if arg.is_float() {
        let max = arg.try_float().unwrap();
        if max < 0.0 {
            return Err(MonorubyErr::argumenterr(format!("invalid argument - {max}")));
        }
        return Ok(RandReq::FloatMax(max));
    }
    if let Some(max) = arg.try_fixnum()
        && max > 0
    {
        return Ok(RandReq::SmallInt(max as u64));
    }
    // Integer maximum (Fixnum or Bignum), or anything #to_int-coercible.
    let max = match arg.unpack() {
        RV::Fixnum(_) | RV::BigInt(_) => arg,
        // A TypeError for what has no `to_int`, not a NoMethodError.
        _ => arg.coerce_to_int(vm, globals)?,
    };
    let big = to_bigint(max);
    if big.is_negative() || big.is_zero() {
        return Err(MonorubyErr::argumenterr(format!(
            "invalid argument - {big}"
        )));
    }
    Ok(RandReq::Int(big))
}

/// The draw for a prepared request, against any generator.
fn draw_rand<M: MtDraw>(mt: &mut M, c: &mut u64, req: RandReq) -> Value {
    match req {
        RandReq::Real => Value::float(next_real(mt, c)),
        RandReq::SmallInt(max) => Value::integer(ulong_limited(mt, c, max - 1) as i64),
        RandReq::Int(big) => rand_int(mt, c, &big),
        RandReq::FloatMax(max) => {
            let f = next_real(mt, c);
            Value::float(if max == 0.0 { f } else { f * max })
        }
        RandReq::IntRange(span) => span.draw(mt, c),
        RandReq::FloatRange { start, end, excl } => {
            let f = if excl { next_real(mt, c) } else { next_real_inclusive(mt, c) };
            Value::float(start + f * (end - start))
        }
    }
}

/// An Integer or Float end point as a Float (a Bignum included), for a
/// range `rand` with at least one Float end.
pub(crate) fn num_to_f(v: Value) -> Option<f64> {
    match v.unpack() {
        RV::Float(f) => Some(f),
        RV::Fixnum(i) => Some(i as f64),
        RV::BigInt(b) => Some(num::ToPrimitive::to_f64(b).unwrap_or(f64::NAN)),
        _ => None,
    }
}

/// The integer draw behind `rand(a..b)` / `rand(a...b)` when both end
/// points are Integers: `start + [0, span)`. Bounds or a span outside
/// `i64` take the multi-word path (CRuby `rand_range` →
/// `random_ulong_limited_big`), which consumes the generator exactly as
/// `rand(span)` with a Bignum `span` does.
pub(crate) enum IntSpan {
    Small {
        start: i64,
        span: i64,
    },
    Big {
        start: num::BigInt,
        span: num::BigInt,
    },
}

impl IntSpan {
    /// `None` unless both end points are Integers (Fixnum or Bignum).
    pub(crate) fn new(start: Value, end: Value, excl: bool) -> Option<Self> {
        let incl = if excl { 0 } else { 1 };
        if let (Some(s), Some(e)) = (start.try_fixnum(), end.try_fixnum())
            && let Some(span) = e.checked_sub(s).and_then(|d| d.checked_add(incl))
        {
            return Some(IntSpan::Small { start: s, span });
        }
        let big = |v: Value| match v.unpack() {
            RV::Fixnum(i) => Some(num::BigInt::from(i)),
            RV::BigInt(b) => Some(b.clone()),
            _ => None,
        };
        let (s, e) = (big(start)?, big(end)?);
        let span = &e - &s + incl;
        Some(IntSpan::Big { start: s, span })
    }

    pub(crate) fn is_empty(&self) -> bool {
        match self {
            IntSpan::Small { span, .. } => *span <= 0,
            IntSpan::Big { span, .. } => !span.is_positive(),
        }
    }

    /// Draw from a non-empty span.
    pub(crate) fn draw<M: MtDraw>(&self, mt: &mut M, c: &mut u64) -> Value {
        match self {
            IntSpan::Small { start, span } => {
                let r = ulong_limited(mt, c, *span as u64 - 1) as i64;
                // `start + r` stays within `[start, end]`, both i64.
                Value::integer(start + r)
            }
            IntSpan::Big { start, span } => {
                let r = to_bigint(rand_int(mt, c, span));
                Value::bigint(start + r)
            }
        }
    }
}

///
/// ### Random.bytes
///
/// - bytes(size) -> String
///
/// Returns a binary string of `size` random bytes drawn from the
/// global PRNG. Equivalent to monoruby's `Random.urandom` but uses
/// the seeded global PRNG (for reproducibility under `Random.srand`)
/// rather than the OS entropy source.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Random/s/bytes.html]
#[monoruby_builtin]
fn random_bytes(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    random_bytes_inner(vm, globals, arg0)
}

///
/// ### Random#bytes
///
/// - bytes(size) -> String
///
/// Draws `size` bytes from this instance's stream. CRuby fills the
/// buffer in little-endian 32-bit chunks (`rand_mt::Mt::fill_bytes`
/// implements the same), so the byte sequence is CRuby-identical.
#[monoruby_builtin]
fn instance_bytes(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let size = bytes_size(vm, globals, arg0)?;
    // ceil(size/4) 32-bit words are consumed (a trailing partial word
    // still draws a full u32, matching CRuby).
    let words = size.div_ceil(4) as u64;
    let mut buf = zeroed_bytes(vm, globals, size)?;
    with_mt_in_place(globals, self_, |mt, cnt| {
        mt.fill_bytes(&mut buf);
        *cnt += words;
    })?;
    Ok(Value::bytes(buf))
}

///
/// ### Random.new_seed
///
/// - new_seed -> Integer
///
/// Returns a fresh, non-deterministic integer suitable as a seed for
/// `Random.new`. Drawn from OS entropy so it is unaffected by
/// `Kernel#srand` / `Random.srand`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Random/s/new_seed.html]
#[monoruby_builtin]
fn new_seed(_vm: &mut Executor, _globals: &mut Globals, _lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let mut buf = [0u8; 16];
    if let Err(e) = getrandom::fill(&mut buf) {
        return Err(MonorubyErr::runtimeerr(format!(
            "Random.new_seed: {}",
            e
        )));
    }
    let bytes = num::BigInt::from_bytes_le(num::bigint::Sign::Plus, &buf);
    Ok(Value::bigint(bytes))
}

///
/// ### Random.urandom
///
/// - urandom(size) -> String
#[monoruby_builtin]
fn urandom(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    // CRuby reads this one with NUM2ULONG (`random_raw_seed`), so a Bignum
    // is named after `unsigned long` and a Float is range-checked rather
    // than converted with `to_int`; a value that fits an `unsigned long`
    // but not a `long` is a negative size, which `rb_str_new` rejects
    // like `-1`.
    match arg0.unpack() {
        RV::BigInt(b) if b.bits() > 64 => Err(MonorubyErr::rangeerr(
            "bignum too big to convert into 'unsigned long'",
        )),
        RV::BigInt(b) if *b < num::BigInt::from(i64::MIN) => Err(MonorubyErr::rangeerr(
            "bignum out of range of unsigned long",
        )),
        RV::BigInt(_) => Err(MonorubyErr::argumenterr(
            "negative string size (or size too big)",
        )),
        RV::Float(f) if !(f < 18446744073709551616.0 && f >= -9223372036854775808.0) => {
            Err(MonorubyErr::float_out_of_range_of_integer(f))
        }
        RV::Float(f) if f >= 9223372036854775808.0 => Err(MonorubyErr::argumenterr(
            "negative string size (or size too big)",
        )),
        _ => random_bytes_inner(vm, globals, arg0),
    }
}

/// The size argument of `Random.bytes` / `Random#bytes`:
/// CRuby's `NUM2LONG(rb_to_int(len))`, then `rb_str_new`'s check. So a
/// Float truncates (`bytes(2.5)` is two bytes, `bytes(-0.5)` none) and a
/// negative size is `rb_str_new`'s "negative string size (or size too
/// big)" (#1930).
fn bytes_size(vm: &mut Executor, globals: &mut Globals, size_arg: Value) -> Result<usize> {
    let size = size_arg.coerce_to_int_i64(vm, globals)?;
    if size < 0 {
        return Err(MonorubyErr::argumenterr(
            "negative string size (or size too big)",
        ));
    }
    Ok(size as usize)
}

/// A buffer of `size` zero bytes, or NoMemoryError when the allocator
/// refuses the size (`Random.bytes(2**62)`), where `vec![0; size]` would
/// abort the process.
fn zeroed_bytes(vm: &mut Executor, globals: &mut Globals, size: usize) -> Result<Vec<u8>> {
    let mut buf = Vec::new();
    if !crate::alloc::may_allocate(size) || buf.try_reserve_exact(size).is_err() {
        return Err(crate::builtins::string::no_memory_error(vm, globals));
    }
    buf.resize(size, 0);
    Ok(buf)
}

fn random_bytes_inner(vm: &mut Executor, globals: &mut Globals, size_arg: Value) -> Result<Value> {
    let size = bytes_size(vm, globals, size_arg)?;
    if size == 0 {
        return Ok(Value::bytes(vec![]));
    }
    // CRuby `rb_rand_bytes`: little-endian 32-bit words off the default
    // PRNG, a trailing partial word consuming a full draw.
    let mut v = zeroed_bytes(vm, globals, size)?;
    globals.random_fill_bytes(&mut v);
    Ok(Value::bytes(v))
}

#[cfg(test)]
mod tests {
    use crate::tests::*;

    /// `Random::Base`: `Random`'s superclass, with the generator methods
    /// and no allocator (#2592).
    #[test]
    fn random_base() {
        run_test(
            r##"
            def e = (yield rescue "#{$!.class}: #{$!.message}")
            b = Random::Base
            sub = Class.new(Random) { def rand(*) = [:sub, super] }
            [b.name, b.superclass, Random.superclass, Random.ancestors.take(4), b.ancestors.take(3),
             b.instance_methods(false).sort, b.private_instance_methods(false),
             %i[rand bytes seed initialize].map { |m| Random.instance_method(m).owner },
             e { b.new }, e { b.allocate }, e { Class.new(b).new }.sub(/0x\h+/, ""),
             Random.new(5).rand(100), Random.new(5).bytes(3), Random.new(5).seed, sub.new(5).rand(100),
             Marshal.load(Marshal.dump(Random.new(3))) == Random.new(3), Random.new(3).dup.rand(1000),
             [1, 2, 3, 4].shuffle(random: Random.new(7))]
            "##,
        );
    }

    #[test]
    fn rand_fixnum_limit_stream() {
        // A positive Fixnum limit draws through `ulong_limited`, which
        // must consume the generator exactly as CRuby's `rand_int` does
        // (and as `Kernel#rand` and a Bignum limit do).
        run_test(
            r##"
            srand(42); a = 20.times.map { Random.rand(7) }
            srand(42); b = 20.times.map { rand(7) }
            r = Random.new(3); c = [r.rand(1000), r.rand(2**70), r.rand(1), r.rand(2**62 - 1), r.rand(5)]
            def e = (yield rescue "#{$!.class}: #{$!.message}")
            [a, a == b, c, e { Random.rand(0) }, e { Random.rand(-3) }, e { Random.new(1).rand(-1) }]
            "##,
        );
    }

    #[test]
    fn random() {
        run_test(
            r#"
        Random.srand(1234)
        Random.srand(4567)
        "#,
        );
    }

    #[test]
    fn instance_rand() {
        run_test(
            r#"
        rng = Random.new(42)
        a = rng.rand
        a.is_a?(Float) && a >= 0.0 && a < 1.0
        "#,
        );
        run_test(
            r#"
        rng = Random.new(42)
        a = rng.rand(100)
        a.is_a?(Integer) && a >= 0 && a < 100
        "#,
        );
        run_test(
            r#"
        rng = Random.new(42)
        a = rng.rand(1.5)
        a.is_a?(Float) && a >= 0.0 && a < 1.5
        "#,
        );
        run_test(
            r#"
        rng = Random.new(42)
        a = rng.rand(0.0)
        a.is_a?(Float) && a >= 0.0 && a < 1.0
        "#,
        );
        run_test_error("Random.new(42).rand(0)");
        run_test_error("Random.new(42).rand(-1)");
        run_test_error("Random.new(42).rand(-100)");
        run_test_error("Random.new(42).rand(-1.5)");
        run_test_error("Random.new(42).rand(-0.1)");
    }

    #[test]
    fn random_rand() {
        run_test(
            r#"
        Random.srand(42)
        a = Random.rand
        a.is_a?(Float) && a >= 0.0 && a < 1.0
        "#,
        );
        run_test(
            r#"
        Random.srand(42)
        results = 10.times.map { Random.rand }
        results.all? { |x| x.is_a?(Float) && x >= 0.0 && x < 1.0 } && results.uniq.size == results.size
        "#,
        );
        // Class-form `Random.rand(n)` honors the int max — used to be ignored.
        run_test(
            r#"
        Random.srand(42)
        a = Random.rand(100)
        a.is_a?(Integer) && a >= 0 && a < 100
        "#,
        );
    }

    #[test]
    fn random_random_number() {
        run_test(
            r#"
        Random.srand(42)
        a = Random.random_number
        b = Random.random_number(50)
        a.is_a?(Float) && a >= 0.0 && a < 1.0 && b.is_a?(Integer) && b >= 0 && b < 50
        "#,
        );
    }

    #[test]
    fn random_class_bytes() {
        run_test(
            r#"
        s = Random.bytes(8)
        [s.is_a?(String), s.bytesize, s.encoding == Encoding::BINARY]
        "#,
        );
        run_test_error("Random.bytes(-1)");
    }

    #[test]
    fn random_instance_bytes() {
        run_test(
            r#"
        s = Random.new.bytes(15)
        [s.is_a?(String), s.bytesize]
        "#,
        );
    }

    #[test]
    fn random_new_seed() {
        // `Random.new_seed` returns an Integer (Bignum) and varies
        // between calls.
        run_test(
            r#"
        a = Random.new_seed
        b = Random.new_seed
        [a.is_a?(Integer), b.is_a?(Integer), a != b]
        "#,
        );
    }

    #[test]
    fn urandom() {
        run_test(
            r##"
        Random.urandom(0).size
        Random.urandom(1).size
        Random.urandom(7).size
        Random.urandom(7.9).size
        Random.urandom(16).size
        Random.urandom(20).size
        "##,
        );
        run_test_error("Random.urandom(-1)");
        run_test_error("Random.urandom('woo')");
    }

    #[test]
    fn random_draws_in_place_across_refills() {
        // The state String is advanced where it lies; the table is
        // regenerated in place every 624 words. Walk well past several
        // refills through every draw kind, then compare the stream, the
        // count-sensitive `==`, and a dup's independence with CRuby.
        run_test(
            r##"
            r = Random.new(42)
            1300.times { r.rand }
            a = [r.rand, r.rand(100), r.rand(1 << 40), r.rand(2 ** 70) % 1000, r.rand(1.5), r.rand(3..9), r.rand(3...4), r.rand(1.0..2.0), r.rand(1.0...2.0), r.rand(1..2.5), r.bytes(6).bytes]
            700.times { r.bytes(3) }
            a << r.rand << r.rand(7)
            d = r.dup
            a << (d == r) << d.rand << r.rand << (d == r)
            s = Random.new(42); 1300.times { s.rand }
            a << (s.rand == a[0])
            o = Object.new; def o.to_int; 10; end
            a << r.rand(o).between?(0, 9)
            a
            "##,
        );
        run_test_error("Random.new(1).rand(-1)");
        run_test_error("Random.new(1).rand(0)");
        run_test_error("Random.new(1).rand(-0.5)");
        run_test_error(r#"Random.new(1).rand("x"..."y")"#);
        run_test_error("Random.new(1).rand(5..1)");
        run_test_error("Random.new(1).rand(5...5)");
    }

    #[test]
    fn random_live_state() {
        // dup / clone get their own generator (initialize_copy): the copy
        // continues the source's stream independently, and stays == to
        // its source only while both have drawn the same number of words.
        run_tests(&[
            r#"(a=Random.new(7); a.rand; b=a.dup; [a.rand(100), b.rand(100), a == b])"#,
            r#"(a=Random.new(7); b=a.clone; x=b.rand; [x == Random.new(7).rand, a == b, a.rand == x])"#,
            r#"(a=Random.new(9); b=a.dup; 3.times { b.rand }; [a.rand(1000), b.rand(1000)])"#,
            r#"(a=Random.new(5); b=a.dup; a.bytes(7); b.bytes(7); a == b)"#,
            // Bytes and shuffle/sample draw from — and advance — the same
            // live state as rand.
            r#"(r=Random.new(11); [r.bytes(5).bytes, r.rand(100), (1..10).to_a.shuffle(random: r), r.rand(100)])"#,
            r#"(r=Random.new(13); [(1..20).to_a.sample(3, random: r), r.rand])"#,
            // The private state digest tracks the generator.
            r#"(r=Random.new(3); s0=r.send(:state); r.rand; [s0 == r.send(:state), r.send(:state) == Random.new(3).tap { |q| q.rand }.send(:state)])"#,
            r#"(r=Random.new(2**70); r.rand(2**40); r.rand(2**40))"#,
        ]);
        // An allocated-but-uninitialized instance has no state ivar: the
        // rebuild-from-(seed, count) fallback serves it.
        run_test(
            r#"
        r = Random.allocate
        a = r.rand
        b = r.rand(10)
        [a.is_a?(Float) && a >= 0.0 && a < 1.0, b.is_a?(Integer) && b >= 0 && b < 10, r.seed.is_a?(Integer)]
        "#,
        );
    }

    #[test]
    fn random_cruby_parity() {
        // Bit-identical to CRuby (run_tests compares against `ruby`):
        // seed accessor, deterministic stream, bytes, ranges, ==, eql,
        // seed coercion.
        run_tests(&[
            r#"Random.new(36788).seed"#,
            r#"Random.new(3.4).seed"#,
            r#"Random.new(Rational(20,2)).seed"#,
            r#"Random.new(Complex(20)).seed"#,
            r#"Random.new(33).bytes(8).bytes"#,
            r#"(r=Random.new(33); r.bytes(1000); r.bytes(4).bytes)"#,
            r#"Random.new(2**(63*4)).bytes(4).bytes"#,
            r#"Random.new(33).rand(2**32)"#,
            r#"(20.times.map { Random.new(33).rand(90) }).uniq.size >= 1"#,
            r#"(p=Random.new(33); a=20.times.map{p.rand(90)}; q=Random.new(33); b=20.times.map{q.rand(90)}; a==b)"#,
            r#"(p=Random.new(7); 10.times.map { p.rand(1000000000000) })"#,
            r#"Random.new(42) == Random.new(42)"#,
            r#"Random.new(42) == Random.new(42.5)"#,
            r#"(a=Random.new(1); b=Random.new(1); a.rand; a == b)"#,
            r#"Random.new(1) == Object.new"#,
            r#"Random.new(42).rand(0.0..1).is_a?(Float)"#,
            r#"Random.new(42).rand(0..1.0).is_a?(Float)"#,
            r#"(r=Random.new(99); r.rand(1..6); r.rand(1...10))"#,
            r#"begin; Random.new(Complex(20,2)); :no; rescue RangeError; :range; end"#,
            r#"(o=Object.new; def o.to_int; 99; end; Random.rand(o).is_a?(Integer))"#,
        ]);
    }

    #[test]
    fn rand_bignum_range() {
        // A Range with a Bignum bound (or a span past i64) draws from the
        // span with the multi-word path, matching CRuby's seeded stream
        // for Kernel#rand, Random.rand and Random#rand alike (#1662).
        run_tests(&[
            r#"(srand(3); 4.times.map { rand(-(2**80)..2**80) })"#,
            r#"(srand(3); [rand(-(2**62)..2**62), rand(0..2**64), rand(2**64..2**64+3)])"#,
            r#"(srand(3); [rand(2**81..2**80), rand(2**80...2**80), rand(2**80..2**80)])"#,
            r#"(srand(5); 3.times.map { rand(1.0..2**80) })"#,
            r#"(r=Random.new(1); 4.times.map { r.rand(2**80..2**81) })"#,
            r#"(r=Random.new(1); [r.rand(2**80...2**81), r.rand(-(2**62)..2**62), r.rand(2**64-1..2**64+1), r.rand(-5..2**70)])"#,
            r#"(r=Random.new(1); [r.rand(-(2**100)...-(2**99)), r.rand(1.0..2**80), r.random_number(0...2**64)])"#,
            r#"(r=Random.new(1); begin; r.rand(2**81..2**80); rescue ArgumentError => e; e.message; end)"#,
            r#"(Random.srand(7); [Random.rand(1..10), Random.rand(2**80..2**81), Random.random_number(-3...2**65)])"#,
            r#"begin; Random.rand(2**80...2**80); rescue ArgumentError => e; e.message; end"#,
        ]);
    }

    #[test]
    fn marshal_round_trip() {
        // `Random` had no Marshal protocol at all: a dump loaded back
        // with `NoMethodError: undefined method 'marshal_load'`, and one
        // written by CRuby could not be read. The wire form is CRuby's
        // `[state, left, seed]`, where `left` counts the words remaining
        // in the current block — the complement of the index monoruby's
        // generator keeps.
        run_test_once(
            r##"
            r = []
            [0, 1, 5, 623, 624, 625, 1000].each do |k|
              g = Random.new(42)
              k.times { g.bytes(4) }
              d = g.send(:marshal_dump)
              r << [k, d[1], d[2], d[0].bit_length]
            end
            g = Random.new(42)
            1000.times { g.rand }
            l = Marshal.load(Marshal.dump(g))
            r << (l == g)
            r << [l.seed, g.seed]
            # The two generators go on in lock step.
            r << [3.times.map { l.rand }, 3.times.map { g.rand }]
            r << Marshal.load(Marshal.dump(Random.new(7))).rand
            r
            "##,
        );
    }
}
