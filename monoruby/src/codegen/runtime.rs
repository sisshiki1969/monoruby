use super::*;
use crate::builtins::tracepoint;
use crate::executor::inline::ElementsOp;

mod args;
pub(crate) use args::*;

pub const PROCDATA_OUTER: i64 = std::mem::offset_of!(ProcData, outer) as _;
pub const PROCDATA_FUNCID: i64 = std::mem::offset_of!(ProcData, func_id) as _;

//
// Runtime functions.
//

/// Escalated side exit (`doc/chain_deopt.md` §5 step 4 / §6): run the
/// chain-deopt walk from a deopting frame, converting every suspended JIT
/// frame in the caller chain into an interpreter frame before this frame
/// falls back to the interpreter (or starts unwinding a raise).
///
/// Called from a chain-escalated side-exit handler **after** its deopt
/// write-back, so the current frame is fully homed in the LFP. Each frame is
/// converted in place by the call site's own **compiled** conversion stub —
/// the write-back replay (boxing floats, materializing deferred rest
/// arrays/kwrest hashes), the return-address rewrite, and the cont-frame pad
/// write are all emitted code, so the walk itself allocates nothing and is
/// safe to run under the `CODEGEN` borrow. The deopting frame's *own*
/// return-address slot is rewritten too — that is what converts its caller
/// once the now-interpreted frame eventually returns.
///
/// `frames` is how many suspended frames to convert: the deopting frame's
/// depth in its compilation, so the walk covers this unit's own frames and
/// stops. Frames below the unit's root belong to other compilations, hold
/// neither a narrowed return tag of ours nor an unboxed local of ours, and
/// keep their compiled bodies — the same situation a root-frame side exit
/// (which does not escalate at all) has always left them in.
pub(super) extern "C" fn chain_deopt(vm: &mut Executor, frames: u32) {
    let cfp = vm.cfp();
    #[cfg(feature = "chain-deopt-log")]
    eprintln!(
        "### chain deopt: escalated from {:?}, {frames} frame(s)",
        cfp.lfp().func_id()
    );
    CODEGEN.with(|codegen| {
        codegen
            .borrow_mut()
            .chain_deopt_into(cfp, Some(frames as usize))
    });
}

///
/// A capture (`binding`, `eval`, `instance_eval` / `class_eval` with a
/// String) is about to read the frame *target*; *from* is the capturing
/// builtin's own frame, above *target* on the control-frame chain.
///
/// If *target* is a compiled frame, some of its state may not be in its
/// slots: an object escape analysis left unallocated, an unboxed Float, a
/// local the JIT folded to a constant. A capture point the JIT knew about
/// (a direct call to `binding` / `eval`) homes all of that first, but a
/// capture can also come in through a call the JIT took for something else
/// (`send(:eval, ...)`, a block, `[o].include?(...)` with `==` aliased to
/// `eval`) or through a frameless helper (an operator, `[]`, a Hash
/// literal's `hash`). Then:
///
/// - *target* suspended at a registered call site: run that site's
///   chain-deopt conversion now, before the capture copies the frame. The
///   frame gets its write-back and resumes in the interpreter when the call
///   returns, where it also sees what `eval` wrote into its locals.
/// - *target* inside a frameless helper (`Executor::jit_helper_cfp`): fail
///   with `JitReenter`. The error leaves the helper through the
///   instruction's ordinary error exit, which writes the frame back, and
///   `handle_error` resumes the interpreter at the same instruction, which
///   runs it again on the consistent frame.
///
pub(crate) fn convert_frame_for_capture(vm: &Executor, from: Cfp, target: Cfp) -> Result<()> {
    let mut callee = from;
    while let Some(prev) = callee.prev() {
        if prev == target {
            if vm.jit_helper_cfp == target.as_ptr() as usize {
                return Err(MonorubyErr::jit_reenter());
            }
            CODEGEN.with(|codegen| codegen.borrow_mut().convert_for_capture(callee));
            return Ok(());
        }
        callee = prev;
    }
    Ok(())
}

/// Detach a shared (copy-on-write) String receiver so the JIT's inline
/// byte-store fast path can write its buffer in place instead of deopting
/// (see `RStringInner::detach`). Infallible; copies with a plain malloc, so
/// it never allocates a `Value` and never runs a GC.
pub(crate) extern "C" fn str_detach(mut v: Value) {
    v.as_rstring_inner_mut().detach();
}

///
/// [`str_detach`] for the inline `String#<<`, which is about to append:
/// the owned buffer comes with room to grow into
/// (`RStringInner::detach_for_append`), so the retried append finds its
/// byte's place instead of reallocating the copy just made.
pub(crate) extern "C" fn str_detach_for_append(mut v: Value) {
    v.as_rstring_inner_mut().detach_for_append();
}

///
/// What the site *callid*, which resolved its name to *fid*, calls: the
/// block form of *fid* when the site is `recv.max { .. }` and *fid* a
/// native that has one (`CallSiteInfo::block_form`), else *fid*.
///
/// The form is the same method as a Ruby loop, which is what the JIT
/// wants to compile the block into, and it has to run here too: a body
/// the interpreter never ran has no inline cache for the compiler to
/// read. The JIT goes the same way from the name
/// (`JitContext::compile_method_call`), so that what its code assumes is
/// what the name resolves to.
///
fn block_form_target(
    vm: &mut Executor,
    globals: &mut Globals,
    callid: CallSiteId,
    recv: Value,
    fid: FuncId,
) -> FuncId {
    if let Some(twin) = globals[callid].block_form
        && let Some(form) = globals.store.block_form_of(fid)
        && globals[twin].name == Some(form)
        && let Ok(target) = vm.find_method_at_site(globals, recv, form, true)
    {
        target
    } else {
        fid
    }
}

/// `Value::class`, with the heap object's read in line (the call is
/// ~23 instructions, and [`find_method`] answers a protected call's site
/// with two of them on every execution).
#[inline(always)]
fn class_of(v: Value) -> ClassId {
    match v.try_rvalue() {
        Some(rv) => rv.class(),
        None => v.class(),
    }
}

/// Resolve the method for a call-site inline-cache miss.
///
/// Returns the resolved `FuncId` in the **low 32 bits** (0 = not found /
/// method_missing; the error, if any, is set on the executor) and the
/// `ClassId` to **tag the inline cache with** in the **high 32 bits**.
///
/// For most receivers the tag is the receiver's class. `true` / `false`
/// are unified under `BOOL_CLASS` *only when both `TrueClass` and
/// `FalseClass` resolve the name to the same method* (the
/// `check_bool_method_with_version` rule). Otherwise the cache is tagged
/// with the receiver's real class, so the *other* boolean misses and
/// re-resolves instead of hitting this entry and running the wrong
/// class's method (#713). Super dispatch (no callsite name) is tagged
/// with the real class unconditionally.
pub(super) extern "C" fn find_method(
    vm: &mut Executor,
    globals: &mut Globals,
    callid: CallSiteId,
    recv: Value,
) -> u64 {
    let name = globals[callid].name;
    // A protected method called through a receiver: the site comes here
    // on every execution, and the answer for this class of receiver and
    // this class of caller is the one made last time.
    if let Some(fid) = globals[callid].protected_target_for(
        class_of(recv),
        class_of(vm.cfp().lfp().self_val()),
        Globals::class_version(),
    ) {
        return fid.get() as u64;
    }
    // A failing `super` may be about this call alone (the `self` of a
    // block that several classes took by `define_method`), so its site
    // looks again next time.
    let mut cacheable = name.is_some();
    let mut by_caller = false;
    let fid = if let Some(func_name) = name {
        let is_func_call = globals[callid].is_func_call();
        let fid =
            vm.find_method_at_site_for(globals, recv, func_name, is_func_call, &mut by_caller);
        // Such a call was allowed, or refused, for the `self` of this
        // frame, which is no part of the inline cache's key: the cache
        // stays empty (#2666, `ProtectedTarget`).
        cacheable = !by_caller;
        fid.map(|fid| block_form_target(vm, globals, callid, recv, fid))
    } else {
        find_super(vm, globals, callid).map(|(fid, c)| {
            cacheable = c;
            fid
        })
    }
    .map_err(|err| vm.set_error(err))
    .ok();
    // A call site's cache never names a method whose body is still to be
    // compiled (`LazyBody`): what reads a cached target — the warning
    // below, the JIT — reads what the body's compile decides. A body
    // that does not compile is not this function's error to raise (zero
    // here means "no such method"): the call goes on to the method's
    // entry, which compiles it again and raises, and the site caches
    // nothing.
    let compiled = fid.is_none_or(|f| crate::bytecodegen::compile_lazy(globals, f).is_ok());
    if !compiled {
        cacheable = false;
    } else if let Some(f) = fid {
        warn_unused_block(vm, globals, callid, f);
    }
    // A super target can be frame-dependent, not just receiver-class-
    // dependent: when the method body occupies several positions in the
    // receiver's ancestor chain (each occurrence supers to the next), or
    // when the body is a define_method block (its super name follows the
    // name the method was *called* under, and one body may be installed
    // under several names). Tag the cache with 0 — never a valid ClassId
    // — so the callsite re-resolves on every execution.
    if !cacheable {
        // A protected call that was allowed: the site remembers it for
        // this class of caller, and the PMC gets the receiver class as
        // it does from a cached site — the JIT asks the visibility of
        // what it reads there for the `self` it compiles for.
        // (`true` and `false` are one receiver class to a cache and two
        // to a method table: they come the long way.)
        let ic_class = recv.class_for_ic();
        if by_caller
            && compiled
            && let Some(fid) = fid
            && ic_class != CachedClass::BOOL
        {
            let site = &mut globals.store[callid];
            site.set_protected_target(ProtectedTarget {
                recv: ic_class,
                caller: class_of(vm.cfp().lfp().self_val()),
                version: Globals::class_version(),
                fid,
            });
            let tag = if ic_class == CachedClass::INTEGER && !recv.is_fixnum() {
                CachedClass::from_class(BIGNUM_CLASS)
            } else {
                ic_class
            };
            site.pmc.record(tag, None, Some(fid));
        }
        return fid.map_or(0, |f| f.get()) as u64;
    }
    let cache_class = {
        let ic_class = recv.class_for_ic();
        if ic_class == CachedClass::BOOL {
            let unified = match name {
                Some(name) => globals
                    .store
                    .check_method_for_class(BOOL_CLASS, name)
                    .is_some(),
                None => false,
            };
            if unified {
                CachedClass::BOOL
            } else {
                // The method is not unified across TrueClass/FalseClass:
                // cache the real bool class so the ways stay distinct.
                CachedClass::from_class(recv.class())
            }
        } else if ic_class == CachedClass::INTEGER && !recv.is_fixnum() {
            // Representation refinement, as the binop caches do (see
            // `BIGNUM_CLASS`): a heap Integer is tagged apart from the
            // fixnums, so a fixnum-cached site that starts seeing Bignums
            // misses (POLY stamp + PMC entry) and the JIT can give the two
            // representations an arm each. The VM's own probe in `vm_send`
            // computes the same tag, so a Bignum-cached site keeps hitting.
            CachedClass::from_class(BIGNUM_CLASS)
        } else {
            ic_class
        }
    };
    // Feed the call site's polymorphic method cache: this slow path runs
    // exactly when the single-entry bytecode cache missed, so the PMC
    // accumulates the receiver classes a polymorphic site cycles through
    // (and one entry for a monomorphic site's first execution).
    if let Some(f) = fid {
        globals.store[callid].pmc.record(cache_class, None, Some(f));
    }
    ((cache_class.u32() as u64) << 32) | fid.map_or(0, |f| f.get()) as u64
}

///
/// Number of entries of a generic send's cache. A power of two: the top
/// bits of a product are the index ([`GenericSendCache::index`]).
pub(crate) const GENERIC_SEND_WAYS: usize = 32;

/// How far the product is shifted down to leave an index.
pub(crate) const GENERIC_SEND_INDEX_SHIFT: u32 = u64::BITS - GENERIC_SEND_WAYS.ilog2();

///
/// The multipliers a [`GenericSendCache`] picks from: odd 32-bit constants
/// of well-known hash functions, in the high half of the word so that the
/// product with a 32-bit class id keeps its low 32 bits on top. Which ones
/// they are does not matter, only that they scatter the ids differently.
///
const GENERIC_SEND_MULTIPLIERS: [u64; 16] = [
    0x9E37_79B1 << 32,
    0x85EB_CA77 << 32,
    0xC2B2_AE3D << 32,
    0x27D4_EB2F << 32,
    0x1656_67B1 << 32,
    0xD3A2_646D << 32,
    0xFD70_46C5 << 32,
    0xB55A_4F09 << 32,
    0x7FEB_352D << 32,
    0x846C_A68B << 32,
    0xCC9E_2D51 << 32,
    0x1B87_3593 << 32,
    0xE654_6B65 << 32,
    0x2545_F491 << 32,
    0x5BD1_E995 << 32,
    0x6C07_8965 << 32,
];

/// The most classes a multiplier is looked for: with more than this many
/// in [`GENERIC_SEND_WAYS`] entries, hardly any keeps them all apart.
const GENERIC_SEND_SPREAD_MAX: usize = 20;

/// How many searches for a multiplier may fail before a table stops
/// searching. A site with more classes than the table can hold displaces
/// an entry on most executions, and must not pay for a search each time.
const GENERIC_SEND_SPREAD_FAILURES: u32 = 4;

///
/// One entry of a [`GenericSendCache`]: a receiver class (as the JIT's
/// `get_class` answers it: `BOOL_CLASS` for `true` / `false`, `Integer` for
/// every Integer), the VM class version the target was resolved under, the
/// admitted target, and how many times the compiled probe hit this entry.
/// `class == 0` (never a valid `ClassId`) is an empty entry.
///
#[repr(C)]
#[derive(Clone, Copy, Default)]
pub(crate) struct GenericSendWay {
    pub class: u32,
    pub version: u32,
    pub fid: u32,
    pub hits: u32,
}

///
/// The inline cache of a JIT generic send: a direct-mapped table of
/// [`GENERIC_SEND_WAYS`] entries, indexed by a hash of the receiver's class
/// id. One per call site (`Store::generic_send_cache`), shared by
/// every compilation of that site and heap-leaked, so its address can be
/// baked into the code on both arches.
///
/// A site that calls a protected method has one per class of the caller's
/// `self` instead, named in `caller`: whether such a call is allowed is
/// decided by that class, and code is compiled for one class of `self`, so
/// only frames of that class probe the table (#2886).
///
/// A megamorphic site's receivers mostly resolve to one method (`is_a?`,
/// `nil?`, `respond_to?`: 96% of the misses of the one-entry cache this
/// replaced, across ruby-bench), but the admission is per class, so a
/// single entry was refilled by every change of class at 390 instructions
/// a time.
///
/// The hash is a multiplication by a constant that belongs to the table,
/// and changes when two of the site's classes turn out to share an entry
/// ([`Self::enter`]). No fixed function of the id will do (#2997): a class
/// is created together with its metaclass, so ordinary classes have ids 2
/// apart, the built-in ones are numbered consecutively, and an application's
/// are as far apart as its load order puts them. Whatever the function,
/// some site has two hot classes that displace each other on every
/// execution, which costs as much as having no cache.
///
/// `hits` is the one count of a site's traffic the JIT has: the VM's
/// polymorphic method cache counts misses. `JitContext::
/// pmc_same_target_classes` reads it to move a class that turns out to be
/// frequent here into the site's class-set guard at the next compile.
/// It wraps; the reader only compares shares.
///
#[repr(C)]
pub(crate) struct GenericSendCache {
    /// The target the admission test admitted for the send that follows
    /// it: written by the probe on a hit and by
    /// [`jit_generic_send_check`] on a miss, read by `GenericSend`.
    pub fid: u32,
    /// The class of `self` in the frames that probe this table, or 0 for a
    /// table that frames of every class share. Only the former may hold a
    /// protected method.
    caller: u32,
    /// One of [`GENERIC_SEND_MULTIPLIERS`]: see [`Self::index`]. Read by
    /// the probe.
    multiplier: u64,
    /// Searches for another multiplier that found none
    /// ([`GENERIC_SEND_SPREAD_FAILURES`]).
    failures: u32,
    _pad: u32,
    pub ways: [GenericSendWay; GENERIC_SEND_WAYS],
}

impl GenericSendCache {
    pub(crate) fn new(caller: Option<ClassId>) -> Self {
        Self {
            fid: 0,
            caller: caller.map_or(0, |class| class.u32()),
            multiplier: GENERIC_SEND_MULTIPLIERS[0],
            failures: 0,
            _pad: 0,
            ways: [GenericSendWay::default(); GENERIC_SEND_WAYS],
        }
    }

    /// The entry of the class with id *class*. The compiled probe computes
    /// the same (`emit_guard_send_resolvable` on both arches).
    fn index(multiplier: u64, class: u32) -> usize {
        ((class as u64).wrapping_mul(multiplier) >> GENERIC_SEND_INDEX_SHIFT) as usize
    }

    ///
    /// Enter *fid* as the target of the class with id *class*, resolved
    /// under the class version *version* (in a table of `respond_to?`
    /// answers, the answer: [`jit_respond_to`]).
    ///
    /// If that takes the entry of another class that is still valid, the
    /// table first looks for a multiplier under which the two, and every
    /// other valid entry, stay apart.
    ///
    fn enter(&mut self, class: u32, version: u32, fid: u32) {
        let mut way = &mut self.ways[Self::index(self.multiplier, class)];
        if way.class != 0
            && way.class != class
            && way.version == version
            && self.failures < GENERIC_SEND_SPREAD_FAILURES
        {
            self.spread(class, version);
            way = &mut self.ways[Self::index(self.multiplier, class)];
        }
        *way = GenericSendWay {
            class,
            version,
            fid,
            // This execution counts as one, like a hit of the probe. A
            // class that displaced another starts over.
            hits: if way.class == class {
                way.hits.wrapping_add(1)
            } else {
                1
            },
        };
    }

    ///
    /// Move to a multiplier that gives the class with id *newcomer* and
    /// every class with an entry of *version* an entry of its own, or count
    /// a failure and leave the table as it is.
    ///
    /// The entries move along with their hit counts. One of an older class
    /// version has to be resolved again anyway, so it does not constrain
    /// the choice: it moves too if its new place is free (its count is
    /// still wanted), and is dropped if not.
    ///
    #[cold]
    #[inline(never)]
    fn spread(&mut self, newcomer: u32, version: u32) {
        let old = self.ways;
        let live = || {
            old.iter()
                .filter(move |way| way.class != 0 && way.version == version)
        };
        let multiplier = if live().count() < GENERIC_SEND_SPREAD_MAX {
            GENERIC_SEND_MULTIPLIERS.into_iter().find(|&multiplier| {
                let mut taken = 1u32 << Self::index(multiplier, newcomer);
                live().all(|way| {
                    let bit = 1u32 << Self::index(multiplier, way.class);
                    let free = taken & bit == 0;
                    taken |= bit;
                    free
                })
            })
        } else {
            None
        };
        let Some(multiplier) = multiplier else {
            self.failures += 1;
            return;
        };
        self.multiplier = multiplier;
        self.ways = [GenericSendWay::default(); GENERIC_SEND_WAYS];
        for way in live() {
            self.ways[Self::index(multiplier, way.class)] = *way;
        }
        let newcomer = Self::index(multiplier, newcomer);
        for way in old {
            let index = Self::index(multiplier, way.class);
            if way.class != 0 && index != newcomer && self.ways[index].class == 0 {
                self.ways[index] = way;
            }
        }
    }
}

pub(crate) const GENERIC_SEND_CACHE_FID: i32 = std::mem::offset_of!(GenericSendCache, fid) as i32;
pub(crate) const GENERIC_SEND_CACHE_WAYS: i32 = std::mem::offset_of!(GenericSendCache, ways) as i32;
pub(crate) const GENERIC_SEND_CACHE_MULTIPLIER: i32 =
    std::mem::offset_of!(GenericSendCache, multiplier) as i32;
pub(crate) const GENERIC_SEND_WAY_SHIFT: u32 = std::mem::size_of::<GenericSendWay>().ilog2();
pub(crate) const GENERIC_SEND_WAY_VERSION: i32 =
    std::mem::offset_of!(GenericSendWay, version) as i32;
pub(crate) const GENERIC_SEND_WAY_FID: i32 = std::mem::offset_of!(GenericSendWay, fid) as i32;
pub(crate) const GENERIC_SEND_WAY_HITS: i32 = std::mem::offset_of!(GenericSendWay, hits) as i32;

const _: () = assert!(GENERIC_SEND_WAYS.is_power_of_two());
// `GenericSendCache::spread` keeps the taken entries in a `u32`.
const _: () = assert!(GENERIC_SEND_WAYS <= u32::BITS as usize);
const _: () = assert!(std::mem::size_of::<GenericSendWay>() == 16);

///
/// The admission test of a JIT generic send (`AsmInst::GuardSendResolvable`),
/// on a miss of its inline cache: may the compiled residual call whatever
/// *recv*'s class resolves this call site's name to?
///
/// Answers `0` — deopt, and let the VM run the call — when the name does
/// not resolve, or resolves to a method this call site's visibility blocks
/// (both are the VM's `method_missing` / `NoMethodError` business), or when
/// the target can capture its caller's frame (`eval` / `binding`): a
/// compiled caller keeps locals in registers, so it cannot hand its frame
/// out. Otherwise the resolved `FuncId`, which is also left in *cache* —
/// where `GenericSend` reads it, with no Ruby code run in between — and
/// entered in its table under the receiver's class. A refused target is
/// never cached, so it keeps missing and keeps deopting.
///
/// Either way the class the residual serves reaches the call site's PMC,
/// as it does from [`find_method`]: a site whose receivers the compiled
/// dispatch does not cover keeps recording them.
///
pub(crate) extern "C" fn jit_generic_send_check(
    vm: &mut Executor,
    globals: &mut Globals,
    callid: CallSiteId,
    recv: Value,
    cache: &mut GenericSendCache,
) -> u64 {
    let version = Globals::class_version();
    let caller = class_of(vm.cfp().lfp().self_val());
    // A protected method this class of caller may call on this class of
    // receiver, if the site has resolved the pair (`ProtectedTarget`).
    let protected = globals[callid].protected_target_for(class_of(recv), caller, version);
    // What the compiled probe keys the table with (`get_class`).
    let key = recv.class_for_ic();
    // Such a target is entered in the table of this class of caller, and
    // has no entry in one that callers of every class share: there it
    // comes back here each time. (The class of `self` is compared rather
    // than assumed: the object may have been given a singleton class since
    // its frame was entered.)
    let protected_tag = if cache.caller == caller.u32() {
        key.u32()
    } else {
        0
    };
    let (tag, fid) = if let Some(fid) = protected {
        (protected_tag, fid)
    } else if let Some(fid) = generic_send_resolve(vm, globals, callid, recv, key, version) {
        (key.u32(), fid)
    } else {
        let res = find_method(vm, globals, callid, recv);
        if res as u32 == 0 {
            vm.discard_error();
            return 0;
        }
        let fid = FuncId::new(res as u32);
        let mut tag = (res >> 32) as u32;
        // The answer depended on the frame: for a protected method it is
        // the site's to repeat now.
        if tag == 0
            && globals[callid].protected_target_for(class_of(recv), caller, version) == Some(fid)
        {
            tag = protected_tag;
        }
        (tag, fid)
    };
    if globals.store[fid].possibly_capture_without_block() {
        return 0;
    }
    cache.fid = fid.get();
    // `find_method` tags a receiver apart from its probe key in three
    // cases. A heap Integer (`BIGNUM_CLASS`) resolves as every Integer
    // does, so it shares the `Integer` entry. `true` / `false` whose
    // classes resolve the name differently (#713), and a target that
    // depends on the frame (tag 0: a `super`, a protected method in a
    // shared table), have no entry: they come back here each time.
    if tag == key.u32() || tag == BIGNUM_CLASS.u32() {
        cache.enter(key.u32(), version, fid.get());
    }
    fid.get() as u64
}

///
/// Whether *recv*, a heap value, calls the any-receiver builtin of name
/// *bit* (`InlineTable::native_target_name`), for a receiver whose class
/// does not say so yet (`AsmInst::GuardNativeTarget`): 1 or 0. A yes is
/// noted in the class (`NativeTargets`), so that the compiled test passes
/// from then on; a no is not, and the site leaves for the interpreter.
///
/// Only for a scope with no refinement active, like the code that calls
/// it. Runs no Ruby code.
///
pub(crate) extern "C" fn jit_native_target(globals: &mut Globals, recv: Value, bit: u32) -> u64 {
    let version = Globals::class_version();
    let class = recv.class();
    let store = &mut globals.store;
    let name = store.inline_info.native_target_name(bit);
    let native = store
        .lookup_method(class, name, RefinementSetId::EMPTY, version)
        .filter(|entry| entry.is_public())
        .and_then(|entry| entry.func_id())
        .is_some_and(|fid| store.inline_info.native_target_bit(name, fid) == Some(bit));
    if native {
        store.set_native_target(class, version, bit);
    }
    native as u64
}

///
/// `recv.respond_to?(name, include_all)` as a bool, for a receiver whose
/// class has no answer in *cache* yet (`AsmInst::RespondTo`), or `None` when
/// the class alone does not decide it: it has a `respond_to?` of its own, or
/// a `respond_to_missing?` that has to be run
/// (`crate::builtins::class_responds_to`). An answer is entered in the
/// table, in the place of the target of a generic send.
///
/// Only for a scope with no refinement active, like the code that calls
/// it. Runs no Ruby code.
///
pub(crate) extern "C" fn jit_respond_to(
    globals: &mut Globals,
    recv: Value,
    cache: &mut GenericSendCache,
    name: IdentId,
    include_all: bool,
) -> Option<Value> {
    let version = Globals::class_version();
    let answer = |class| {
        crate::builtins::class_responds_to(&globals.store, class, name, include_all, version)
    };
    // What the compiled probe keys the table with (`get_class`), which does
    // not tell `true` from `false`.
    let key = recv.class_for_ic();
    let res = answer(recv.class())?;
    if key != CachedClass::BOOL || answer(TRUE_CLASS) == answer(FALSE_CLASS) {
        cache.enter(key.u32(), version, Value::bool(res).id() as u32);
    }
    Some(Value::bool(res))
}

///
/// The short way through [`find_method`] for the common miss of a generic
/// send: a named call on a receiver that is neither `true` nor `false`, in
/// a scope with no refinement active, resolving to a method the site may
/// call without a look at the caller. One probe of the global method cache
/// and the PMC record. `None` for everything else, an unresolved name
/// included: [`find_method`] then decides (and reports).
///
fn generic_send_resolve(
    vm: &mut Executor,
    globals: &mut Globals,
    callid: CallSiteId,
    recv: Value,
    key: CachedClass,
    class_version: u32,
) -> Option<FuncId> {
    let site = &globals.store[callid];
    let name = site.name?;
    let is_func_call = site.is_func_call();
    if key == CachedClass::BOOL || !vm.site_refinements(globals).is_empty() {
        return None;
    }
    let entry =
        globals
            .store
            .lookup_method(key.id(), name, RefinementSetId::EMPTY, class_version)?;
    let fid = entry.func_id()?;
    // A private or protected target of a receiver-qualified call is
    // refused, or needs the caller's `self`: `find_method_in`'s business.
    if !is_func_call && entry.visibility() != Visibility::Public {
        return None;
    }
    // The tag `find_method` records: a heap Integer apart from the fixnums.
    let tag = if key == CachedClass::INTEGER && !recv.is_fixnum() {
        CachedClass::from_class(BIGNUM_CLASS)
    } else {
        key
    };
    globals.store[callid].pmc.record(tag, None, Some(fid));
    Some(fid)
}

///
/// Feed a pair-keyed call site's polymorphic method cache from the VM.
///
/// Called by `vm_save_binary_class` (both arches) — which BinOp / Cmp /
/// Index / StoreIndex all share — on cache population and on every
/// polymorphic transition, never on the steady-state path. The new
/// operand classes were just stored into the bytecode inline cache, so
/// they are read back from `pc` (the *executing* instruction);
/// `old_lhs`/`old_rhs` carry the pair this transition displaced (0 =
/// the cache was empty). The displaced pair is recorded too: the fixnum
/// fast path stamps `Integer`/`Integer` into the IC without recording,
/// so the moment it is displaced is that pair's only chance to reach the
/// PMC — without this, classes that pass through the ever-changing IC
/// would be lost to it.
///
pub(super) extern "C" fn pmc_record_binary(
    vm: &mut Executor,
    globals: &mut Globals,
    pc: BytecodePtr,
    old_lhs: u32,
    old_rhs: u32,
) {
    let displaced = match (ClassId::from(old_lhs), ClassId::from(old_rhs)) {
        (Some(l), r @ Some(_)) => Some((
            CachedClass::from_class(l),
            r.map(CachedClass::from_class),
        )),
        _ => None,
    };
    pmc_record_from_pc(vm, globals, pc, true, displaced);
}

/// Unary twin of [`pmc_record_binary`], fed by `vm_save_lhs_class`:
/// records the receiver class only (`old_recv` = the displaced one).
pub(super) extern "C" fn pmc_record_unary(
    vm: &mut Executor,
    globals: &mut Globals,
    pc: BytecodePtr,
    old_recv: u32,
) {
    let displaced = ClassId::from(old_recv).map(|c| (CachedClass::from_class(c), None));
    pmc_record_from_pc(vm, globals, pc, false, displaced);
}

fn pmc_record_from_pc(
    vm: &mut Executor,
    globals: &mut Globals,
    pc: BytecodePtr,
    binary: bool,
    displaced: Option<(CachedClass, Option<CachedClass>)>,
) {
    let iseq_id = globals.store[vm.cfp().lfp().func_id()].as_iseq();
    let bc_pos = globals.store[iseq_id].get_pc_index(Some(pc));
    // Every binop/unop/cmp/Index/StoreIndex records a callsite; the lone
    // exception (RescueTEq) never reaches the recording branches.
    let Some(callid) = globals.store.get_callsite_id(iseq_id, bc_pos) else {
        return;
    };
    if let Some((recv, arg)) = displaced {
        globals.store[callid].pmc.record(recv, arg, None);
    }
    let Some(recv) = pc.classid1() else { return };
    let arg = if binary { pc.classid2() } else { None };
    globals.store[callid].pmc.record(recv, arg, None);
}

///
/// The Rust half of `Codegen::lazy_entry`: compile the body of the method
/// whose frame *lfp* is, and answer its `FuncData`, which now names the
/// body's pc and entry. Null with the error set when the body does not
/// compile.
///
/// The frame was laid out from the header, whose register count covers
/// `self` and the parameters only; it takes the body's count here, as
/// every later frame of the method does from the start.
///
pub(super) extern "C" fn lazy_compile_entry(
    vm: &mut Executor,
    globals: &mut Globals,
    mut lfp: Lfp,
) -> *const FuncData {
    let func_id = lfp.func_id();
    if let Err(err) = crate::bytecodegen::compile_lazy(globals, func_id) {
        vm.set_error(err);
        return std::ptr::null();
    }
    let data = globals.store[func_id].data_ref();
    lfp.set_reg_num(data.meta().reg_num());
    data
}

/// CRuby's Ruby-3.4 "unused block" warning: calling a method with a
/// literal block when the callee's body neither declares a block
/// parameter (named, anonymous, or `...`) nor uses the block (`yield` /
/// `super`; `block_given?` alone does not count). Gated on `$VERBOSE ==
/// true` or the `Warning[:strict_unused_block]` category. Running only
/// on the inline-cache-miss path also gives CRuby's once-per-call-site
/// behavior — subsequent calls hit the cache and skip this.
fn warn_unused_block(vm: &mut Executor, globals: &mut Globals, callid: CallSiteId, fid: FuncId) {
    let site = &globals[callid];
    if site.name.is_none() || site.block_fid.is_none() {
        return;
    }
    let callee = &globals.store[fid];
    if !callee.is_method() {
        return;
    }
    let Some(iseq_id) = callee.is_iseq() else {
        return;
    };
    let iseq = &globals.store[iseq_id];
    if iseq.uses_block || iseq.block_param().is_some() || iseq.args.forwarding() {
        return;
    }
    // CRuby dedup: once per callee method. The method is recorded even
    // when the gate below suppresses the printing — a later gated-on
    // call of an already-seen method stays silent (observable in
    // ruby/spec's strict_unused_block examples).
    if !globals.unused_block_warned.insert(fid.get() as u64) {
        return;
    }
    let verbose = globals
        .get_gvar(IdentId::get_id("$VERBOSE"))
        .is_some_and(|v| v.as_bool());
    if !verbose && !globals.warning_category_enabled(WarningCategory::StrictUnusedBlock) {
        return;
    }
    let iseq = &globals.store[iseq_id];
    let defined_at = format!(
        "{}:{}",
        iseq.sourceinfo.file_name(),
        iseq.sourceinfo.get_line(&iseq.loc)
    );
    let caller = {
        let caller_fid = vm.cfp().lfp().func_id();
        let Some(caller_iseq) = globals.store[caller_fid].is_iseq() else {
            return;
        };
        let caller_iseq = &globals.store[caller_iseq];
        let bc_pos = globals[callid].bc_pos.to_usize();
        let Some(loc) = caller_iseq.sourcemap.get(bc_pos).copied() else {
            return;
        };
        format!(
            "{}:{}",
            caller_iseq.sourceinfo.file_name(),
            caller_iseq.sourceinfo.get_line(&loc)
        )
    };
    // CRuby names the callee in the qualified `Owner#name` form (bare
    // name for a plain object's singleton method) — same rule as
    // backtrace entries, so reuse the label.
    let name = globals.store.func_label(fid);
    let msg = format!(
        "{caller}: warning: the block passed to '{name}' defined at {defined_at} may be ignored\n"
    );
    let stderr = globals
        .get_gvar(IdentId::get_id("$stderr"))
        .unwrap_or_default();
    // A warning must never mask the call's result — ignore errors from
    // a broken/replaced $stderr.
    let _ = vm.invoke_method_inner(
        globals,
        IdentId::get_id("write"),
        stderr,
        &[Value::string(msg)],
        None,
        None,
    );
}

/// Classify the call instruction that created the frame `cfp`: read the
/// frame's cont-frame slot (the caller's suspended call-site pc, written
/// eagerly by both the VM and the JIT), validate it against the caller
/// frame's bytecode span, and decode the send-family opcode there.
///
/// Returns `(is_super, callid)`, or `None` when the slot is absent or
/// garbage (invoker boundary, native caller) or the instruction is not a
/// send/super (e.g. a yield).
pub(crate) fn entered_by(globals: &Globals, cfp: executor::Cfp) -> Option<(bool, CallSiteId)> {
    let slot = cfp.caller_pc_slot();
    if slot == 0 || slot % 8 != 0 {
        return None;
    }
    let caller = cfp.prev()?;
    let iseq = globals.store[caller.lfp().func_id()].is_iseq()?;
    // SAFETY: validated against the bytecode span below.
    let pc = unsafe { crate::bytecode::BytecodePtr::from_raw(slot as *mut _)? };
    if !globals.store[iseq].contains_pc(pc) {
        return None;
    }
    // Method call / super (bytecodegen/encode.rs): op1's low 32 bits
    // carry the CallSiteId.
    match pc.op() {
        Some(op) if op.is_send() => Some((op.is_super(), CallSiteId(pc.op1() as u32))),
        _ => None,
    }
}

/// The method an operator of the calling frame called to create the frame
/// `cfp`: [`entered_by`] for the instructions that are no sends (`a - b`,
/// `-a`, `a[i]`, …), whose pc is in the cont-frame slot as well, whether
/// they were compiled into a call or a generic helper made it
/// (`Executor::at_site`).
///
/// A helper may call another method than the operator's (`coerce`, or `==`
/// for a `!=`), so what the invoker noted goes before this
/// (`Executor::invoked_func`).
fn entered_by_operator(globals: &Globals, cfp: executor::Cfp) -> Option<CallSiteId> {
    let slot = cfp.caller_pc_slot();
    if slot == 0 || slot % 8 != 0 {
        return None;
    }
    let iseq = globals.store[cfp.prev()?.lfp().func_id()].is_iseq()?;
    // SAFETY: validated against the bytecode span below.
    let pc = unsafe { crate::bytecode::BytecodePtr::from_raw(slot as *mut _)? };
    if !globals.store[iseq].contains_pc(pc) || pc.op()?.has_inline_cache() {
        return None;
    }
    let bc_pos = globals.store[iseq].get_pc_index(Some(pc));
    globals.store.get_callsite_id(iseq, bc_pos)
}

/// What the running method was dispatched through, as far as `super` in it
/// goes: CRuby reads both off the frame's method entry.
struct MethodPosition {
    /// The entry's original name, which `super` searches for.
    name: IdentId,
    /// Where the entry is in the receiver's ancestor chain: `super`
    /// searches from there on. `None` if that is not known.
    place: Option<SuperPosition>,
}

/// The method entry the method running in the frame `cfp` was dispatched
/// through ([`MethodPosition`]), told from how the frame was entered. A
/// frame holds only the `FuncId` of the body it runs, and one body can be
/// behind several entries: a block installed under several names by
/// `define_method`, or a `def` that ran more than once and so is in
/// several modules of one chain.
///
/// - Recorded in the method's frame when a Proc or a Binding captured it
///   ([`record_super_position`]): that one. The method may have returned, or
///   run on another thread.
/// - Entered by a `super`: the entry that `super` found, searching from
///   the position of the caller's own entry.
/// - By a call: the entry the name called finds from the receiver's class.
/// - Through an invoker: the function it noted (`Executor::invoked_func`),
///   which for a `define_method` is one entry's own.
///
/// `None` when it cannot be told.
fn method_position(
    vm: &Executor,
    globals: &Globals,
    cfp: executor::Cfp,
) -> Option<MethodPosition> {
    // `super` in a block resolves against the enclosing method: locate
    // the frame executing the method body (the outermost lfp, stopping
    // at a proc-method boundary, mirroring `method_func_id`).
    method_position_of(vm, globals, cfp, cfp.lfp().outermost().0)
}

/// [`method_position`] of the frame *home*, which is *cfp* or further out.
fn method_position_of(
    mut vm: &Executor,
    globals: &Globals,
    mut cfp: executor::Cfp,
    home: Lfp,
) -> Option<MethodPosition> {
    let store = &globals.store;
    let body = home.func_id();
    let self_class = home.self_val().class();
    if let Some(entry) = home.super_entry() {
        let entry = entry.as_array();
        return Some(MethodPosition {
            name: entry[0].try_symbol()?,
            place: SuperPosition::from_values(entry[1], entry[2]),
        });
    }
    let position = |(name, place): (IdentId, SuperPosition)| MethodPosition {
        name,
        place: Some(place),
    };
    while cfp.lfp() != home {
        cfp = match cfp.prev() {
            Some(prev) => prev,
            // The block runs in a fiber: the method may be running in the
            // one that resumed it.
            None if let Some(parent) = vm.parent_fiber() => {
                // SAFETY: the parent is suspended in the `resume` of this
                // fiber, so its executor and its frames are alive.
                vm = unsafe { parent.as_ref() };
                vm.cfp()
            }
            // The method has returned, or runs on another thread.
            None if super_is_static(store, self_class, body) => {
                return store.first_method_position(self_class, body).map(position);
            }
            None => return None,
        };
    }
    // The refinements the code that called this method sees.
    let refinements = |caller: Option<executor::Cfp>| {
        if !store.refinements().is_active() {
            return &[][..];
        }
        let set = Executor::frame_site_refinements(globals, caller);
        store.refinements().entries(set)
    };
    let named = |name: IdentId| {
        let start = (store.method_search_start(self_class), None);
        store
            .find_method_position(start, name, body, refinements(cfp.prev()))
            .map(position)
    };
    let runs_body = |func_id: FuncId| {
        func_id == body
            || matches!(&store[func_id].kind, crate::globals::FuncKind::Proc(p) if p.func_id() == body)
    };
    // Wherever the function `func_id`, which runs this body, is.
    let func = |func_id: FuncId| match store.first_method_position(self_class, func_id) {
        Some(found) => Some(position(found)),
        None => Some(MethodPosition {
            name: store[func_id].name()?,
            place: None,
        }),
    };
    let method_object = |func_id: FuncId, name: IdentId, place: MethodPlace| {
        let found = store.method_position_at(self_class, place, name, body);
        // Where it was found, or, for a `define_method`, wherever its
        // function is now. A `def` may be in the chain twice, and then
        // any place is a guess.
        found
            .map(position)
            .or_else(|| (func_id != body).then(|| func(func_id)).flatten())
    };
    let called = |callid: CallSiteId| {
        let caller = cfp.prev()?.lfp();
        if let Some(method) = called_method_object(store, callid, caller)
            && let method = method.as_method()
            && runs_body(method.func_id())
        {
            return method_object(method.func_id(), method.lookup_name(store), method.place());
        }
        named(called_name(store, callid, caller, home.self_val())?)
    };
    let noted = vm.invoked_func(cfp.prev(), runs_body);
    let by_noted = || {
        let noted = noted?;
        match (noted.name, noted.place) {
            (Some(name), Some(place)) => method_object(noted.func_id, name, place),
            (Some(name), None) => named(name).or_else(|| func(noted.func_id)),
            _ => func(noted.func_id),
        }
    };
    match entered_by(globals, cfp) {
        Some((true, _)) => {
            let caller = cfp.prev()?;
            if caller.lfp().self_val().id() != home.self_val().id() {
                return None;
            }
            let MethodPosition { name, place } = method_position(vm, globals, caller)?;
            store
                .find_method_position(
                    place?.search_start()?,
                    name,
                    body,
                    refinements(Some(caller)),
                )
                .map(position)
        }
        Some((false, callid)) => called(callid).or_else(by_noted),
        None if noted.is_some_and(|n| n.from == cfp.prev()) => by_noted(),
        None => match entered_by_operator(globals, cfp) {
            Some(callid) => called(callid).or_else(by_noted),
            // An invoker that notes nothing called a `def`.
            None => by_noted().or_else(|| func(body)),
        },
    }
}

/// The name `__method__` answers in the frame *cfp*, written in the method
/// whose frame is *home*: the original name of the entry it was dispatched
/// through. `None` when that cannot be told.
pub(crate) fn method_original_name(
    vm: &Executor,
    globals: &Globals,
    cfp: executor::Cfp,
    home: Lfp,
) -> Option<IdentId> {
    method_position_of(vm, globals, cfp, home).map(|position| position.name)
}

/// Record the method entry the method around the frame *lfp* was dispatched
/// through ([`method_position`]) in that method's frame, unless the body and
/// the receiver say it: *lfp* has just been moved to the heap for a Proc or
/// a Binding, and a `super` or a `__method__` may ask for the entry when the
/// frame is no longer on the stack.
///
/// Whether the block has any of the two does not matter: code can be brought
/// into it later (`Proc#binding`, `instance_eval`, an `eval` under another
/// name).
#[inline(always)]
pub(crate) fn record_super_position(vm: &Executor, globals: &Globals, lfp: Lfp) {
    let home = lfp.outermost().0;
    let info = &globals.store[home.func_id()];
    if let Some(iseq) = info.is_iseq() {
        match globals.store[iseq].entries {
            // The body of a script or of a class.
            MethodEntries::None => return,
            MethodEntries::OfClass(_) if !info.has_several_proc_methods() => return,
            _ => {}
        }
    }
    record_super_position_of(vm, globals, home);
}

#[inline(never)]
fn record_super_position_of(vm: &Executor, globals: &Globals, home: Lfp) {
    let store = &globals.store;
    let body = home.func_id();
    if !(store[body].is_method() || home.meta().is_proc_method())
        || entry_is_certain_cached(store, home.self_val().class(), body)
        || home.super_entry().is_some()
    {
        return;
    }
    if let Some(MethodPosition { name, place }) = method_position_of(vm, globals, vm.cfp(), home)
        && let Some(place) = place
    {
        let (module, refinement) = place.to_values();
        home.set_super_entry(Value::array_from_vec(vec![
            Value::symbol(name),
            module,
            refinement,
        ]));
    }
}

/// The method `super` in the method running in the current frame calls.
struct SuperTarget {
    /// The name searched for.
    name: IdentId,
    func_id: Option<FuncId>,
    /// Whether the answer is *frame-independent*: the same for every frame
    /// that runs this body on a receiver of this class.
    cacheable: bool,
}

/// Whether `super` in the method *body* is the same for every frame that
/// runs it on a receiver of *self_class* (see [`super_target`]).
fn super_is_static(store: &Store, self_class: ClassId, body: FuncId) -> bool {
    let info = &store[body];
    !info.is_block_style()
        && !info.is_proc_method_body()
        && entry_is_certain_cached(store, self_class, body)
}

/// Whether *self_class* has only one method entry that can have run *body*.
fn entry_is_certain(store: &Store, self_class: ClassId, body: FuncId) -> bool {
    let info = &store[body];
    !info.has_several_proc_methods()
        && info
            .name()
            .is_some_and(|name| store.super_occurrences(self_class, body, name) <= 1)
}

/// [`entry_is_certain`], remembering the last answer.
#[inline]
fn entry_is_certain_cached(store: &Store, self_class: ClassId, body: FuncId) -> bool {
    match store[body].is_iseq() {
        Some(iseq) => certain_entry(store, self_class, body, iseq).is_certain,
        None => entry_is_certain(store, self_class, body),
    }
}

/// What is remembered of the method entries of *self_class* that have the
/// method *body*, whose code is *iseq*: [`entry_is_certain`] at least.
#[inline]
fn certain_entry(store: &Store, self_class: ClassId, body: FuncId, iseq: ISeqId) -> CertainEntry {
    let version = Globals::class_version();
    let cell = &store[iseq].certain_entry;
    let known = cell.get();
    if known.version == version && known.self_class == Some(self_class) {
        return known;
    }
    let res = CertainEntry {
        version,
        self_class: Some(self_class),
        is_certain: entry_is_certain(store, self_class, body),
        unrefined_super: None,
    };
    cell.set(res);
    res
}

/// The method that `super` in the method *body*, called *name*, calls on a
/// receiver of *self_class* where no refinement is active, for a body whose
/// `super` is static ([`super_is_static`]). Remembers the last answer.
fn unrefined_static_super(
    store: &Store,
    self_class: ClassId,
    body: FuncId,
    name: IdentId,
) -> Option<FuncId> {
    let find = || store.check_super_from_any(self_class, body, name, RefinementSetId::EMPTY);
    let Some(iseq) = store[body].is_iseq() else {
        return find();
    };
    let known = certain_entry(store, self_class, body, iseq);
    known.unrefined_super.unwrap_or_else(|| {
        let func_id = find();
        store[iseq].certain_entry.set(CertainEntry {
            unrefined_super: Some(func_id),
            ..known
        });
        func_id
    })
}

/// Resolve `super` from the current frame.
///
/// For most methods the body and the receiver's class say it all. Two kinds
/// of method need the entry the frame was dispatched through
/// ([`method_position`]):
///
/// - a `define_method` body. The same block can be installed under several
///   names, and `super` searches for the one it was *called* as.
///   `is_block_style` does not catch it — `define_method` turns the body
///   method-style for its strict arity. The JIT leaves these to the VM by
///   the same test (`compile/method_call.rs`'s ambiguous-super guard).
/// - a body that is in the ancestor chain more than once: each occurrence
///   has another `super`.
///
/// *refinements* are those `super` sees: the ones active where it is
/// written, as for a method call.
///
/// `None` where there is no method: in the body of a script or of a class,
/// or a block of either.
fn super_target(
    vm: &Executor,
    globals: &Globals,
    refinements: RefinementSetId,
) -> Option<SuperTarget> {
    let store = &globals.store;
    let lfp = vm.cfp().lfp();
    let (home, name) = lfp.enclosing_method(store)?;
    let func_id = home.func_id();
    let mut self_class = lfp.self_val().class();
    let home_class = home.self_val().class();
    // The `self` of a block may be another object than the method's, and one
    // that does not have the method.
    let foreign = self_class != home_class && !store.inherits_method_body(self_class, func_id);
    if foreign {
        self_class = home_class;
    }
    let is_static = super_is_static(store, self_class, func_id);
    // The same `super` may run in a frame of the method `define_method`
    // made of the block it is written in, on a receiver of the same class.
    let shared = store[lfp.func_id()]
        .is_iseq()
        .is_some_and(|iseq| store.in_proc_method_body(iseq));
    let position = if is_static {
        None
    } else {
        method_position(vm, globals, vm.cfp())
    };
    let name = position.as_ref().map_or(name, |p| p.name);
    let func_id = match position.and_then(|p| p.place) {
        Some(place) => store.super_method_from(place, name, refinements),
        None if is_static && refinements.is_empty() => {
            unrefined_static_super(store, self_class, func_id, name)
        }
        None => store.check_super_from_any(self_class, func_id, name, refinements),
    };
    Some(SuperTarget {
        name,
        func_id,
        cacheable: is_static && !foreign && !shared,
    })
}

/// The Method object whose `call` (`===`, `[]`, or an alias of them) at
/// *callid* of the frame *caller* JIT code turned into a call of its
/// function (`builtins/method.rs`'s `method_object_call`), so that
/// the callee was entered from the call site of the `call`.
///
/// Asked of what the site calls on the receiver, not of the name: a
/// program may alias `call`. The register of a receiver JIT code did not
/// write back can hold a Method of an earlier use, which this rules out as
/// well: that is not what `call` was called on.
pub(crate) fn called_method_object(
    store: &Store,
    callid: CallSiteId,
    caller: Lfp,
) -> Option<Value> {
    let recv = caller.register(store[callid].recv)?;
    recv.is_method()?;
    let name = called_name(store, callid, caller, recv)?;
    let called = store.check_method_for_class(recv.class(), name)?;
    store
        .is_method_object_call(called.func_id()?)
        .then_some(recv)
}

/// The name the frame entered from *callid* (a plain method call on
/// *recv* in the frame *caller*) was called under: the callsite's own
/// name, or — when JIT code turned `send(:name, ...)` / `__send__` into a
/// call of the target itself, so the callee was entered from the `send`
/// callsite — the name sent, which may be `send` again.
///
/// Whether the site is a `send` is asked of what its name is for the
/// receiver: the builtin may be called by an alias, and a class may have
/// a `send` of its own.
///
/// For `send(:lit, ...)` the JIT compiles the call through the site's twin
/// (`send_direct`, the literal bytecodegen read off); otherwise the name is
/// among the arguments, which are written back then (`object_send_inline`
/// looks it up at run time from there; `send(*args)` passes them as one
/// Array). `send` reaches the method only with a Symbol or a String there.
pub(crate) fn called_name(
    store: &Store,
    callid: CallSiteId,
    caller: Lfp,
    recv: Value,
) -> Option<IdentId> {
    let mut callsite = &store[callid];
    let mut name = callsite.name?;
    // How many of the site's arguments were names sent.
    let mut taken = 0;
    loop {
        let direct = callsite.send_direct.filter(|_| taken == 0);
        let sent = match direct {
            Some(direct) => store[direct].name,
            None => sent_argument(callsite, caller, taken),
        };
        // No name to send (most call sites): not a `send`.
        let Some(sent) = sent else {
            return Some(name);
        };
        let called = store.check_method_for_class(recv.class(), name)?;
        if !store.is_object_send(called.func_id()?) {
            return Some(name);
        }
        name = sent;
        match direct {
            Some(direct) => callsite = &store[direct],
            None => taken += 1,
        }
    }
}

/// The *index*-th argument of *callsite* in the frame *caller*, when it is
/// one that names a method.
fn sent_argument(callsite: &CallSiteInfo, caller: Lfp, index: usize) -> Option<IdentId> {
    let arg = match callsite.splat_pos().first() {
        Some(&splat) if splat <= index => *caller
            .register(callsite.args + splat)?
            .try_array_ty()?
            .get(index - splat)?,
        _ if index < callsite.pos_num => caller.register(callsite.args + index)?,
        _ => return None,
    };
    match arg.try_symbol() {
        Some(sym) => Some(sym),
        None => Some(IdentId::get_id(
            arg.is_rstring_inner()?.to_str().ok()?.as_ref(),
        )),
    }
}

/// The error of a `super` at *callid* that is one wherever the method it
/// would call is: no `method_missing` is asked.
fn check_super_site(vm: &Executor, globals: &Globals, callid: CallSiteId) -> Result<()> {
    let store = &globals.store;
    let lfp = vm.cfp().lfp();
    let Some((home, _)) = lfp.enclosing_method(store) else {
        return Err(MonorubyErr::super_outside_of_method());
    };
    let (self_val, home_class) = (lfp.self_val(), home.self_val().class());
    if self_val.class() != home_class
        && let Some(position) = method_place(vm, globals, home)
        && !self_val.is_kind_of(store, position.module_id())
    {
        return Err(MonorubyErr::typeerr(format!(
            "self has wrong type to call super in this context: {} (expected {})",
            self_val.get_real_class_name(store),
            store.get_class_name(store.includer_of(home_class, position)),
        )));
    }
    // zsuper (implicit-argument `super`) forwards the frame's
    // arguments by the *definition-time* parameter layout, which is
    // meaningless for a method created by define_method (the block's
    // captured outer frame is not this call's frame). CRuby raises
    // RuntimeError at call time; `super()` / explicit arguments are
    // fine. zsuper is the only super shape compiled with the
    // `forwarding` flag set on its callsite.
    if store[callid].forwarding && store[home.func_id()].is_block_style() {
        return Err(MonorubyErr::runtimeerr(
            "implicit argument passing of super from method defined by define_method() is not supported. Specify all arguments explicitly.",
        ));
    }
    Ok(())
}

/// Where the method running in the frame *home*, the current one or one
/// further out, is among the ancestors of its receiver. `None` if it is not
/// there (a module's method bound to an object without the module).
fn method_place(vm: &Executor, globals: &Globals, home: Lfp) -> Option<SuperPosition> {
    let store = &globals.store;
    let self_class = home.self_val().class();
    if super_is_static(store, self_class, home.func_id()) {
        let (_, place) = store.first_method_position(self_class, home.func_id())?;
        Some(place)
    } else {
        method_position(vm, globals, vm.cfp())?.place
    }
}

/// Resolve a `super` dispatch from the current frame. The second element
/// of the result is whether the resolution is *frame-independent*
/// ([`SuperTarget::cacheable`]), i.e. safe to stamp into the callsite's
/// inline cache.
fn find_super(
    vm: &mut Executor,
    globals: &mut Globals,
    callid: CallSiteId,
) -> Result<(FuncId, bool)> {
    check_super_site(vm, globals, callid)?;
    let target = super_target(vm, globals, vm.site_refinements(globals))
        .ok_or_else(MonorubyErr::super_outside_of_method)?;
    match target.func_id {
        Some(func_id) => Ok((func_id, target.cacheable)),
        None => {
            let self_val = vm.cfp().lfp().self_val();
            Err(MonorubyErr::super_method_not_found(
                globals,
                target.name,
                self_val,
            ))
        }
    }
}

pub(super) extern "C" fn enter_classdef<'a>(
    vm: &mut Executor,
    globals: &'a mut Globals,
    func_id: FuncId,
    self_value: Module,
) -> Option<&'a FuncData> {
    // The class definition's lexical context inherits from the
    // enclosing Ruby method. Walk past any builtin frames (Module#class_eval
    // string form, mspec, …) to find one — without this, the
    // `iseq(current_func)` lookup below panics when the immediate
    // outer is a builtin. If no Ruby frame is reachable at all (eval
    // body executed at the very top of the cfp stack), start with an
    // empty context.
    let mut lexical_context = {
        let mut frame = Some(vm.cfp());
        let mut found: Option<&[ClassId]> = None;
        while let Some(cfp) = frame {
            let fid = cfp.lfp().outermost().0.func_id();
            if let Some(iseq) = globals.store[fid].is_iseq() {
                found = Some(globals.store[iseq].lexical_context.as_slice());
                break;
            }
            frame = cfp.prev();
        }
        found.map(|s| s.to_vec()).unwrap_or_default()
    };
    lexical_context.push(self_value.id());
    // A class / module body is one of the few scopes where `using` is
    // legal, so it owns a refinement cell. Seed it from the enclosing
    // scope on every entry; each `using` in the body updates it from
    // there (`ISeqInfo::refinements`).
    let outer_refinements = vm.ruby_level_refinements(globals);
    if let Some(info) = globals.store.iseq_mut(func_id) {
        info.set_lexical_context(lexical_context);
        info.refinements = Some(outer_refinements);
        info.late_toggle = None;
    }
    // This body's own iseq is the first place that knows the line of the
    // `class Foo` / `module Foo` keyword itself; `define_class`, running
    // before the frame existed, could only see the enclosing body's line.
    let mut traced = false;
    if let Some(iseq) = globals.store[func_id].is_iseq() {
        let info = &globals.store[iseq];
        // A `class << obj` body raises no `:class` / `:end`, as in CRuby.
        traced = !info.singleton_classdef;
        let location = ConstLoc {
            source: info.sourceinfo.clone(),
            line: info.sourceinfo.get_line(&info.loc),
        };
        vm.record_pending_const_loc(globals, location);
    }
    // `:class`. The body's frame does not exist yet: the event is raised
    // on its behalf, and an exception from a hook leaves the definition
    // as one from the body would (`exit_classdef` still runs).
    vm.classdef_bodies
        .push(traced.then_some((func_id, self_value)));
    if traced
        && globals.trace.events & tracepoint::event::CLASS != 0
        && let Err(err) = tracepoint::class_begin(vm, globals, func_id, self_value.as_val())
    {
        vm.set_error(err);
        return None;
    }
    Some(globals.get_func_data(func_id))
}

///
/// Leave the class or module body `enter_classdef` entered. *result* is
/// what the body answered, `None` if it raised (or was never run, a
/// `:class` hook having raised). Answers the same, or `None` when an
/// `:end` hook raised. `:end` is raised however the body is left.
///
pub(super) extern "C" fn exit_classdef(
    vm: &mut Executor,
    globals: &mut Globals,
    result: Option<Value>,
) -> Option<Value> {
    let body = vm.classdef_bodies.pop().flatten();
    let mut result = result;
    if globals.trace.events & tracepoint::event::END != 0
        && let Some((body, class)) = body
    {
        let class = class.as_val();
        match result {
            Some(val) => {
                let temp = vm.temp_len();
                vm.temp_push(val);
                if let Err(err) = tracepoint::class_end(vm, globals, body, class, false) {
                    vm.set_error(err);
                    result = None;
                }
                vm.temp_clear(temp);
            }
            // The body is left by an exception or a `throw`, which stays
            // the pending one unless a hook raises.
            None => {
                if let Err(err) = tracepoint::class_end(vm, globals, body, class, true) {
                    vm.discard_error();
                    vm.set_error(err);
                }
            }
        }
    }
    result
}

#[derive(Debug, Clone, Default)]
#[repr(C)]
pub(crate) struct ProcData {
    outer: Option<Lfp>,
    func_id: Option<FuncId>,
}

impl ProcData {
    pub(crate) fn new(outer: Lfp, func_id: FuncId) -> Self {
        Self {
            outer: Some(outer),
            func_id: Some(func_id),
        }
    }

    pub(crate) fn func_id(&self) -> Option<FuncId> {
        self.func_id
    }

    /// The `ProcData` `get_yield_data` answers for a `&:sym` block: the
    /// symbol's frame as `outer` (a live heap frame, so the machine code's
    /// "no block" test on `outer` and its `invalidated` probe both pass)
    /// and no `func_id`, which tells the yield to dispatch through
    /// `yield_symbol_proc` instead of building a frame for
    /// `symbol_to_proc_body`.
    pub(crate) fn frameless_symbol(outer: Lfp) -> Self {
        Self {
            outer: Some(outer),
            func_id: None,
        }
    }

    /// The frame this proc closes over — its LEP once resolved with
    /// `Lfp::mfp`. `None` for procs with no captured environment.
    pub(crate) fn outer(&self) -> Option<Lfp> {
        self.outer
    }

    pub(crate) fn from_proc(proc: &ProcInner) -> Self {
        Self {
            outer: proc.outer_lfp(),
            func_id: Some(proc.func_id()),
        }
    }
}

///
/// Get *BlockData* for yield.
///
/// ### in
/// - rdi: &mut Executor
/// - rsi: &mut Globals
///
/// ### out
/// - rax: outer Lfp
/// - rdx: FuncId
///
pub(super) extern "C" fn get_yield_data(vm: &mut Executor, globals: &mut Globals) -> ProcData {
    let bh = match vm.get_block() {
        Some(data) => data,
        None => {
            vm.set_error(MonorubyErr::no_block_given());
            return ProcData::default();
        }
    };
    // A Proc carries its own (heap) outer frame and a Symbol's frame is
    // the shared per-symbol one, so neither needs `get_block_data`: that
    // is for a block literal of a caller (a proxy: FuncId and depth),
    // found by walking the frames at every yield because the caller's
    // frame may have moved to the heap since the last one, and for an
    // object that converts with `to_proc`.
    //
    // `&:sym` pushes no frame of its own, as in CRuby
    // (`vm_yield_with_symbol`): the yield calls the named method directly
    // from the yielding frame — see `yield_symbol_proc`.
    if let Some(proc) = bh.try_proc()
        && let Some(outer) = proc.outer_lfp()
    {
        let fid = proc.func_id();
        return if fid == SYMBOL_TO_PROC_BODY_FUNCID {
            ProcData::frameless_symbol(outer)
        } else {
            ProcData::new(outer, fid)
        };
    }
    if let Some(symbol) = bh.try_symbol() {
        return ProcData::frameless_symbol(globals.symbol_proc_frame(symbol));
    }
    match vm.get_block_data(globals, bh) {
        Ok(data) if data.func_id() == Some(SYMBOL_TO_PROC_BODY_FUNCID) => {
            ProcData::frameless_symbol(data.outer().unwrap())
        }
        Ok(data) => data,
        Err(err) => {
            vm.set_error(err);
            ProcData::default()
        }
    }
}

///
/// `yield` to a `&:sym` block, from the yielding frame: `args[0].sym(*args[1..])`.
///
/// The `Yield` lowerings (VM and JIT, both backends) come here when
/// `get_yield_data` answered `ProcData::frameless_symbol`, instead of
/// building a block frame for `symbol_to_proc_body`. The named method's
/// frame then sits directly on the yielding frame, which is what CRuby's
/// frameless symbol block gives: `Kernel#binding` reached this way sees
/// a Ruby caller, and a backtrace shows no frame for the block. The
/// arguments are read off the call site in `lfp`, splats and keywords
/// included; `outer` is the symbol's frame `get_yield_data` answered.
///
pub(super) extern "C" fn yield_symbol_proc(
    vm: &mut Executor,
    globals: &mut Globals,
    callid: CallSiteId,
    lfp: Lfp,
    outer: Lfp,
) -> Option<Value> {
    let symbol = outer.self_val().as_symbol();
    let cs = &globals.store[callid];
    let res = if cs.splat_pos().is_empty() && cs.kw_len() == 0 {
        // Plain positional arguments — `yield x` is nearly every yield to
        // `&:sym` — straight off the caller's slots, with nothing
        // allocated: the receiver is the first, the rest follow in the
        // slots above it (a slot's address falls as its number rises).
        let (args_slot, pos_num) = (cs.args, cs.pos_num);
        if pos_num == 0 {
            Err(MonorubyErr::argumenterr("no receiver given"))
        } else {
            let recv = lfp.register(args_slot).unwrap();
            if pos_num == 1 {
                // `yield x`: no argument list to build.
                match vm.symbol_proc_method_at(globals, symbol, recv, callid) {
                    Some(func_id) => vm.invoke_func_inner(globals, func_id, recv, &[], None, None),
                    None => vm.dispatch_symbol_proc(globals, symbol, outer, recv, &[], None, None),
                }
            } else {
                let rest: smallvec::SmallVec<[Value; 8]> = (1..pos_num)
                    .map(|i| lfp.register(args_slot + i).unwrap())
                    .collect();
                vm.dispatch_symbol_proc(globals, symbol, outer, recv, &rest, None, None)
            }
        }
    } else {
        vm.callsite_args(globals, lfp, callid, None)
            .and_then(|(args, kw)| match (args.split_first(), kw) {
                (Some((recv, rest)), kw) => {
                    vm.dispatch_symbol_proc(globals, symbol, outer, *recv, rest, None, kw)
                }
                // Keywords alone are the receiver, as for `Proc#call`:
                // `yield(k: 1)` to `&:to_s` is `{k: 1}.to_s`, the body
                // having no keyword parameters to bind them to.
                (None, Some(kw)) => {
                    vm.dispatch_symbol_proc(globals, symbol, outer, kw.as_val(), &[], None, None)
                }
                (None, None) => Err(MonorubyErr::argumenterr("no receiver given")),
            })
    };
    res.map_err(|err| vm.set_error(err)).ok()
}

///
/// `yield x` to a `&:sym` block found in the yielding method's own frame:
/// `x.sym`. What `yield_symbol_proc` does for one plain argument, without
/// the call site to read it from or `get_yield_data` before it. *callid*
/// is the yield's, for the note `Store::note_symbol_yield` keeps.
///
pub(super) extern "C" fn yield_symbol_proc1(
    vm: &mut Executor,
    globals: &mut Globals,
    recv: Value,
    symbol: Value,
    callid: CallSiteId,
) -> Option<Value> {
    let symbol = symbol.as_symbol();
    if let Some(func_id) = vm.symbol_proc_method_at(globals, symbol, recv, callid) {
        // A failed call has already left its error in `vm`.
        return vm.invoke_func(globals, func_id, recv, &[], None, None);
    }
    let outer = globals.symbol_proc_frame(symbol);
    match vm.dispatch_symbol_proc(globals, symbol, outer, recv, &[], None, None) {
        Ok(val) => Some(val),
        Err(err) => {
            vm.set_error(err);
            None
        }
    }
}

///
/// `BlockCode` in the VM: the block the `&expr` value *val* passes from the
/// running frame (CRuby's `vm_caller_setup_arg_block`). While
/// `Symbol#to_proc` is the builtin, a Symbol written where refinements are
/// active becomes the refined symbol proc of that scope
/// (`Globals::refined_symbol_proc`), which carries the scope's refinements
/// to whoever yields to it, and any other Symbol passes as it is. Once
/// `Symbol#to_proc` is redefined, a Symbol passes what its `to_proc`
/// answers, which must be a Proc (#2180). `nil` and a Proc pass as they
/// are, and anything else passes what its `to_proc` answers, here at the
/// call site as in CRuby, whether or not the callee uses the block
/// (#2277). `None` when `to_proc` raised or answered something else.
///
pub(super) extern "C" fn vm_block_code(
    vm: &mut Executor,
    globals: &mut Globals,
    val: Value,
    pc: BytecodePtr,
    // The VM's class version, read by the caller (cheaper there).
    class_version: u32,
) -> Option<Value> {
    let set = vm.site_refinements(globals);
    block_code(vm, globals, val, set, pc, class_version)
}

///
/// [`vm_block_code`] for JIT code, which knows the refinement set of the
/// body it was compiled for (a body inlined into another runs on that
/// one's frame, so the frame cannot tell).
///
pub(super) extern "C" fn jit_block_code(
    vm: &mut Executor,
    globals: &mut Globals,
    val: Value,
    set: RefinementSetId,
    pc: BytecodePtr,
) -> Option<Value> {
    block_code(vm, globals, val, set, pc, Globals::class_version())
}

fn block_code(
    vm: &mut Executor,
    globals: &mut Globals,
    val: Value,
    set: RefinementSetId,
    pc: BytecodePtr,
    class_version: u32,
) -> Option<Value> {
    if let Some(symbol) = val.try_symbol() {
        if globals.store.symbol_to_proc_is_builtin(class_version) {
            return Some(if set.is_empty() {
                val
            } else {
                globals.refined_symbol_proc(symbol, set, pc)
            });
        }
    } else if val.is_nil() || val.is_proc().is_some() {
        return Some(val);
    }
    match vm.block_arg_to_proc_at(globals, val, set, pc) {
        Ok(proc) => Some(proc.into()),
        Err(err) => {
            vm.set_error(err);
            None
        }
    }
}

/// `BlockArg`: the value of the `&block` parameter of the frame `outer`
/// levels up (`pc` carries `outer` and the parameter's slot there). The
/// slot's value once assigned; until then the frame's block handler,
/// materialized into a Proc on first read and cached back into the frame
/// (`Executor::block_param_proc`), so every read answers the same object.
pub(super) extern "C" fn block_arg(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
) -> Option<Value> {
    block_param(vm, globals, lfp, pc, false)
}

/// `BlockArgProxy` with `outer > 0`: the `&block` parameter of the frame
/// `outer` levels up, to be passed on as the block of a call from the
/// current frame (`pc` as for [`block_arg`]). The slot's value once
/// assigned; until then that frame's block handler, a proxy re-encoded for
/// the callee by `Executor::forward_block_param` without materializing it.
pub(super) extern "C" fn block_arg_forward(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
) -> Option<Value> {
    block_param(vm, globals, lfp, pc, true)
}

/// The frame that owns the `&block` parameter an instruction at `pc`
/// names (`outer` levels up from `lfp`), and the parameter's slot there.
fn block_param_owner(mut lfp: Lfp, pc: BytecodePtr) -> (Lfp, SlotId) {
    let op = pc.op1();
    let outer = (op >> 16) as u16;
    let slot = SlotId::new(op as u16);
    for _ in 0..outer {
        lfp = lfp.outer().unwrap();
    }
    (lfp, slot)
}

/// Whether `blk.call(..)` on the `&block` parameter of `lfp` (its slot
/// `slot`) runs as a `yield` of that frame: the parameter has not been
/// assigned, the frame's block is a literal or a `&:sym` that no Proc
/// stands for yet, and `Proc#call` is the builtin. A block that already
/// is a Proc is called as one, so that a `call` of its own (a singleton
/// method, a subclass) is found.
fn block_param_yields(globals: &Globals, lfp: Lfp, slot: SlotId) -> bool {
    if slot.0 != 0 && lfp.register(slot).is_some() {
        return false;
    }
    !globals.store.proc_call_redefined
        && lfp
            .block()
            .is_some_and(|bh| bh.try_proxy().is_some() || bh.try_symbol().is_some())
}

/// `BlockParamTruth`: the `&block` parameter as a condition, which needs
/// no Proc. The parameter's value once assigned; until then `true` when
/// the frame was given a block, `nil` when not.
pub(super) extern "C" fn block_param_truth(
    _: &mut Executor,
    _: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
) -> Option<Value> {
    let (lfp, slot) = block_param_owner(lfp, pc);
    if slot.0 != 0
        && let Some(v) = lfp.register(slot)
    {
        return Some(v);
    }
    Some(if lfp.block().is_some() {
        Value::bool(true)
    } else {
        Value::nil()
    })
}

/// `BlockParamYields`: see [`block_param_yields`].
pub(super) extern "C" fn block_param_yields_op(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
) -> Option<Value> {
    let (lfp, slot) = block_param_owner(lfp, pc);
    Some(Value::bool(block_param_yields(globals, lfp, slot)))
}

/// `BlockParamRecv`: the receiver of `blk.call(..)` when the call is not
/// a `yield` (what [`block_arg`] answers); `true`, a placeholder nothing
/// calls, when it is.
pub(super) extern "C" fn block_param_recv(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
) -> Option<Value> {
    let (owner, slot) = block_param_owner(lfp, pc);
    if block_param_yields(globals, owner, slot) {
        return Some(Value::bool(true));
    }
    block_param(vm, globals, lfp, pc, false)
}

/// `BlockParamRecheck`: after the arguments of a `blk.call(..)` that is a
/// `yield` so far. `nil` while `Proc#call` is the builtin, which leaves it
/// one; when an argument redefined it, the receiver of the call that takes
/// its place: the Proc of the block the frame was given, whatever the
/// arguments assigned to the parameter.
pub(super) extern "C" fn block_param_recheck(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
) -> Option<Value> {
    if !globals.store.proc_call_redefined {
        return Some(Value::nil());
    }
    let (owner, _) = block_param_owner(lfp, pc);
    match vm.block_param_proc(globals, owner, pc) {
        Ok(v) => Some(v),
        Err(err) => {
            vm.set_error(err);
            None
        }
    }
}

/// The out-of-line half of compiled `BlockParamRecv`: the receiver when it
/// is at hand, an assigned parameter, `nil` without a block, or the
/// block's Proc. `None` (no error) when a Proc would have to be made: the
/// compiled code leaves that to the interpreter, since making one captures
/// the caller's frame.
pub(super) extern "C" fn block_param_recv_ready(
    _: &mut Executor,
    _: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
) -> Option<Value> {
    let (lfp, slot) = block_param_owner(lfp, pc);
    if slot.0 != 0
        && let Some(v) = lfp.register(slot)
    {
        return Some(v);
    }
    match lfp.block() {
        None => Some(Value::nil()),
        Some(bh) => bh.try_proc().map(|p| p.into()),
    }
}

fn block_param(
    vm: &mut Executor,
    globals: &mut Globals,
    mut lfp: Lfp,
    pc: BytecodePtr,
    forward: bool,
) -> Option<Value> {
    let op = pc.op1();
    let outer = (op >> 16) as u16;
    let slot = SlotId::new(op as u16);
    for _ in 0..outer {
        lfp = lfp.outer().unwrap();
    }
    if slot.0 != 0
        && let Some(v) = lfp.register(slot)
    {
        return Some(v);
    }
    let res = if forward {
        vm.forward_block_param(globals, lfp, pc)
    } else {
        vm.block_param_proc(globals, lfp, pc)
    };
    match res {
        Ok(v) => Some(v),
        Err(err) => {
            vm.set_error(err);
            None
        }
    }
}

pub(super) extern "C" fn gen_array(
    _vm: &mut Executor,
    globals: &mut Globals,
    callid: CallSiteId,
    ptr: *const Value,
) -> Option<Value> {
    let callsite = &globals.store[callid];
    if callsite.pos_num == 0 {
        Some(Value::array_empty())
    } else {
        let len = callsite.pos_num;
        let src = unsafe { ptr.sub(callsite.args.0 as usize) };
        let iter = unsafe {
            std::slice::from_raw_parts(src.sub(len - 1), len)
                .iter()
                .rev()
                .cloned()
        };
        if callsite.splat_pos().is_empty() {
            Some(Value::array_from_iter(iter))
        } else {
            let mut ary = Array::new_empty();
            for (i, v) in iter.enumerate() {
                if globals.store[callid].splat_pos().contains(&i) {
                    let a = v.try_array_ty().expect("splat arguments must be Array.");
                    ary.extend_from_slice(&a);
                } else {
                    ary.push(v);
                }
            }
            Some(ary.into())
        }
    }
}

pub(super) extern "C" fn array_teq(
    vm: &mut Executor,
    globals: &mut Globals,
    lhs: Value,
    rhs: Value,
) -> Option<Value> {
    array_teq_impl(vm, globals, lhs, rhs, op::cmp_teq_case_values)
}

/// `rescue *list` clause match (`RescueArrayTEq`): like `array_teq`, but each
/// element must be a Class or Module — `cmp_teq_rescue_values` raises
/// CRuby's "class or module required for rescue clause" TypeError
/// otherwise.
pub(super) extern "C" fn rescue_array_teq(
    vm: &mut Executor,
    globals: &mut Globals,
    lhs: Value,
    rhs: Value,
) -> Option<Value> {
    let site_pc = vm.site_pc();
    let res = array_teq_impl(vm, globals, lhs, rhs, op::cmp_teq_rescue_values)?;
    rescue_matched(vm, globals, site_pc, rhs, res)
}

/// A `rescue` clause's match against one class (`RescueTEq`, opcode
/// 157): `lhs === rhs`, *rhs* being the exception.
pub(super) extern "C" fn rescue_teq(
    vm: &mut Executor,
    globals: &mut Globals,
    lhs: Value,
    rhs: Value,
    is_func_call: bool,
) -> Option<Value> {
    let site_pc = vm.site_pc();
    let res = op::cmp_teq_rescue_values(vm, globals, lhs, rhs, is_func_call)?;
    rescue_matched(vm, globals, site_pc, rhs, res)
}

///
/// The answer *res* of a `rescue` clause's match at *site_pc*, raising
/// TracePoint's `:rescue` when the clause has matched *exception*.
///
/// The two instructions that match a clause run in the interpreter
/// only: compiled code has no edge into an exception handler, a frame
/// that catches an exception goes on from `handle_error` interpreted.
/// So this is the one place a clause matches, and a `:rescue` hook asks
/// nothing of compiled code (doc/tracepoint.md §4.8).
///
fn rescue_matched(
    vm: &mut Executor,
    globals: &mut Globals,
    site_pc: usize,
    exception: Value,
    res: Value,
) -> Option<Value> {
    if globals.trace.events & tracepoint::event::RESCUE != 0 && res.as_bool() {
        // SAFETY: the interpreter stored the pc of the instruction it
        // called this helper for.
        let pc = unsafe { BytecodePtr::from_raw(site_pc as *mut _) }?;
        if let Err(err) = tracepoint::rescued(vm, globals, pc, exception) {
            vm.set_error(err);
            return None;
        }
    }
    Some(res)
}

fn array_teq_impl(
    vm: &mut Executor,
    globals: &mut Globals,
    lhs: Value,
    rhs: Value,
    teq: crate::executor::BinaryOpFn,
) -> Option<Value> {
    // case/when and rescue `===` dispatch with funcall semantics; the
    // `cmp_teq_case_values` / `cmp_teq_rescue_values` helpers force it
    // regardless, so the flag passed here is nominal.
    if let Some(lhs_ary) = lhs.try_array_ty() {
        // Each element's `===` is called at this instruction, whatever
        // the previous one ran (`Executor::at_site_pc`).
        let site_pc = vm.site_pc();
        for lhs in lhs_ary.iter().cloned() {
            if vm
                .at_site_pc(site_pc, |vm| teq(vm, globals, lhs, rhs, true))?
                .as_bool()
            {
                return Some(Value::bool(true));
            }
        }
        Some(Value::bool(false))
    } else {
        teq(vm, globals, lhs, rhs, true)
    }
}

/// Subject-less `case`/`when *arr` match: true iff any element of `arr` is
/// truthy. Mirrors CRuby's `checkmatch` with `VM_CHECKMATCH_TYPE_WHEN |
/// VM_CHECKMATCH_ARRAY` — plain truthiness (`RTEST`) of each element, with
/// no `===` and no user-visible method call. `val` is always an Array here
/// (the caller wraps the splat in an array literal); a non-Array is treated
/// as its own truthiness for safety.
pub(super) extern "C" fn array_any(
    _vm: &mut Executor,
    _globals: &mut Globals,
    val: Value,
) -> Value {
    let any = if let Some(ary) = val.try_array_ty() {
        ary.iter().any(|e| e.as_bool())
    } else {
        val.as_bool()
    };
    Value::bool(any)
}

pub(super) extern "C" fn gen_lambda(
    vm: &mut Executor,
    globals: &mut Globals,
    func_id: FuncId,
    pc: BytecodePtr,
) -> Value {
    vm.generate_lambda(globals, func_id, pc).into()
}

/// `[a, b, …].min` / `.max` with the Array allocation elided: compare
/// the literal's elements right in their stack slots (they descend from
/// `src`, like `gen_hash`'s). The compare loop mirrors the builtin
/// `Array#min` / `#max` exactly (`array::min_max_generic`: replace on a
/// strict improvement, ties keep the earlier element, incomparable pairs
/// raise through `compare_values`), so the elided JIT path and the VM
/// builtin are indistinguishable — including the order each pair is handed
/// to `<=>` in, which `newarray` selects: `v <=> best` for a call written
/// on the literal itself (`CallSiteInfo::newarray_recv`), `best <=> v`
/// otherwise. An empty literal reads as nil.
///
/// Inlined into its four entry points, so each is a loop with its
/// direction and operand order folded in.
#[inline(always)]
fn opt_array_minmax(
    vm: &mut Executor,
    globals: &mut Globals,
    src: *const Value,
    len: usize,
    is_min: bool,
    newarray: bool,
) -> Option<Value> {
    if len == 0 {
        return Some(Value::nil());
    }
    let replace_on = if is_min == newarray {
        std::cmp::Ordering::Less
    } else {
        std::cmp::Ordering::Greater
    };
    let mut best = unsafe { *src };
    for i in 1..len {
        let v = unsafe { *src.sub(i) };
        let (lhs, rhs) = if newarray { (v, best) } else { (best, v) };
        let ord = if let (Some(a), Some(b)) = (lhs.try_fixnum(), rhs.try_fixnum()) {
            a.cmp(&b)
        } else {
            match vm.compare_values(globals, lhs, rhs) {
                Ok(ord) => ord,
                Err(err) => {
                    vm.set_error(err);
                    return None;
                }
            }
        };
        if ord == replace_on {
            best = v;
        }
    }
    Some(best)
}

pub(crate) extern "C" fn opt_array_min(
    vm: &mut Executor,
    globals: &mut Globals,
    src: *const Value,
    len: usize,
) -> Option<Value> {
    opt_array_minmax(vm, globals, src, len, true, false)
}

pub(crate) extern "C" fn opt_array_max(
    vm: &mut Executor,
    globals: &mut Globals,
    src: *const Value,
    len: usize,
) -> Option<Value> {
    opt_array_minmax(vm, globals, src, len, false, false)
}

pub(crate) extern "C" fn opt_newarray_min(
    vm: &mut Executor,
    globals: &mut Globals,
    src: *const Value,
    len: usize,
) -> Option<Value> {
    opt_array_minmax(vm, globals, src, len, true, true)
}

pub(crate) extern "C" fn opt_newarray_max(
    vm: &mut Executor,
    globals: &mut Globals,
    src: *const Value,
    len: usize,
) -> Option<Value> {
    opt_array_minmax(vm, globals, src, len, false, true)
}

pub(super) extern "C" fn gen_hash(
    vm: &mut Executor,
    globals: &mut Globals,
    src: *const Value,
    len: usize,
) -> Option<Value> {
    match gen_hash_inner(vm, globals, src, len) {
        Ok(hash) => Some(hash),
        Err(err) => {
            vm.set_error(err);
            None
        }
    }
}

fn gen_hash_inner(
    vm: &mut Executor,
    globals: &mut Globals,
    src: *const Value,
    len: usize,
) -> Result<Value> {
    // Build the HashmapInner directly (not a RubyMap first) so a small
    // literal with packed keys lands in the inline representation without
    // ever touching the heap. A literal past the inline capacity is
    // pre-sized instead: its length is known here, and inserting through
    // the inline→boxed growth ladder costs a representation switch plus
    // a rehash per doubling (an 8-pair literal was ~2.4x CRuby+YJIT).
    let mut map = crate::value::rvalue::HashmapInner::with_capacity(len);
    for i in 0..len {
        // SAFETY: the bytecode compiler guarantees `len * 2` consecutive
        // value slots ending at `src`.
        let (k, v) = unsafe { hash_literal_pair(src, i) };
        // `map` lives on the Rust stack, which the collector does not
        // scan. That is sound only while no Ruby code can run: the
        // literal's own keys and values sit in the frame's slots, but the
        // frozen copy stored for an unfrozen String key is held by `map`
        // alone. Packed keys and plain Strings are stored without a call,
        // so a literal of nothing else is built right here. The first key
        // that would dispatch `#hash` / `#eql?` is declined, and from it
        // on the literal is built as the Hash it is going to be, rooted
        // (#2153).
        if !map.aset_native_key(k, v, vm, globals)? {
            return gen_hash_rooted(vm, globals, map, src, i, len);
        }
    }
    Ok(Value::hash_from_inner(map))
}

/// The `i`-th key and value of a Hash literal whose slots end at `src`:
/// the pairs descend from it, key first.
///
/// # Safety
/// `src` must be the first of at least `(i + 1) * 2` consecutive value
/// slots, descending.
#[inline(always)]
unsafe fn hash_literal_pair(src: *const Value, i: usize) -> (Value, Value) {
    unsafe { (*src.sub(i * 2), *src.sub(i * 2 + 1)) }
}

/// The rest of a Hash literal, from the first pair whose key may run
/// Ruby code (the `from`-th of `len`): `map`, the pairs before it,
/// becomes the Hash right away and stays on the temp stack while the
/// others go in, so that a collection inside a key's `#hash` / `#eql?`
/// finds every pair stored so far — the frozen copies of String keys
/// included, which nothing else holds.
#[inline(never)]
fn gen_hash_rooted(
    vm: &mut Executor,
    globals: &mut Globals,
    map: crate::value::rvalue::HashmapInner,
    src: *const Value,
    from: usize,
    len: usize,
) -> Result<Value> {
    let hash = Value::hash_from_inner(map);
    vm.with_temp_scope(|vm| {
        vm.temp_push(hash);
        // SAFETY: as in `gen_hash_inner`; `from..len` is within the
        // literal's `len` pairs.
        let pairs = (from..len).map(|i| unsafe { hash_literal_pair(src, i) });
        hash.as_hash().aset_pairs(pairs, vm, globals)?;
        Ok(hash)
    })
}

///
/// Insert `len` key/value pairs (the `len * 2` slots ending at `src`) into
/// the Hash `hash`. Used for the 2nd and later chunks of a chunked Hash
/// literal (op 42); duplicate keys overwrite, like `gen_hash`.
///
pub(super) extern "C" fn hash_insert(
    vm: &mut Executor,
    globals: &mut Globals,
    src: *const Value,
    len: usize,
    hash: Value,
) -> Option<Value> {
    let mut h = hash.as_hash();
    if len > 0 {
        // SAFETY: the bytecode compiler guarantees `len * 2` consecutive
        // value slots ending at `src` (same layout as `gen_hash`).
        let mut iter = unsafe { std::slice::from_raw_parts(src.sub(len * 2 - 1), len * 2) }
            .iter()
            .copied()
            .rev();
        while let Ok(chunk) = iter.next_chunk::<2>() {
            if let Err(err) = h.aset(chunk[0], chunk[1], vm, globals) {
                vm.set_error(err);
                return None;
            }
        }
    }
    Some(hash)
}

///
/// Concatenate the Array `src` onto the Array `dst`. Used for the 2nd and
/// later chunks of a chunked Array literal (op 41).
///
pub(super) extern "C" fn array_concat(
    _vm: &mut Executor,
    _globals: &mut Globals,
    dst: Value,
    src: Value,
) -> Option<Value> {
    let mut d = dst.as_array();
    let s = src.as_array();
    d.extend_from_slice(&s);
    Some(dst)
}

/// The `respond_to?(name, true)` gate the runtime conversions use —
/// CRuby's `rb_check_funcall` probe — answered without pushing the
/// `respond_to?` frame when the default machinery is in charge.
///
/// `Some(answer)` when the probe is decidable from (negative-cached)
/// method-table lookups alone: the receiver resolves `respond_to?` to
/// the standard builtin, and a missing `name` is settled by a
/// `respond_to_missing?` whose body carries a constant-return hint —
/// the default `false`, or a user override answering a literal (the
/// same shortcut the builtin itself takes, see `kernel::respond_to`).
/// `None` sends the caller down its existing dynamic path, so an
/// overridden `respond_to?`, a receiver without one (`BasicObject`),
/// or a computing `respond_to_missing?` behave exactly as before.
///
/// `name` is resolved as `rb_check_funcall` resolves it once the
/// `respond_to?` in charge is the builtin one: with no refinement
/// (`rb_search_method_entry`), whatever scope wrote the destructuring
/// or the splat (#1998). On activerecord this removes one builtin frame
/// per non-Array splat/destructure operand (4.7M `to_ary`/`to_a` probes
/// per benchmark run, String and nil sources almost all of them).
///
pub(crate) fn default_responds_to(
    globals: &mut Globals,
    recv: Value,
    name: IdentId,
) -> Option<bool> {
    let rt_fid = globals.check_method(recv, IdentId::RESPOND_TO_)?;
    if Some(rt_fid) != globals.store.respond_to_fid() {
        return None;
    }
    // `include_all = true`: visibility never matters here.
    if globals.check_method(recv, name).is_some() {
        return Some(true);
    }
    // Missing: the dynamic predicate falls to `respond_to_missing?`.
    let rtm_fid = match globals.check_method(recv, IdentId::RESPOND_TO_MISSING_) {
        Some(fid) => fid,
        None => return Some(false),
    };
    let func = &globals.store[rtm_fid];
    if let Some(iseq) = func.is_iseq()
        && func.is_not_block()
        && let ISeqHint::ConstReturn(v) = globals.store[iseq].hint
        && func.no_keyword()
        && func.positional_arity_ok(2)
    {
        Some(Value::from(v).as_bool())
    } else {
        None
    }
}

/// CRuby's `rb_check_funcall(recv, name, 0, 0)` for the conversion
/// probes of destructuring and splat (`to_ary`, `to_a`), with the two
/// common outcomes decided from cached lookups: a method that is there
/// is called, and a receiver that has none — with the default
/// `respond_to?`, a `respond_to_missing?` that answers a constant
/// false and no `method_missing` of its own — does not convert.
/// Everything else (an overridden `respond_to?`, a computing
/// `respond_to_missing?`, a `BasicObject`, a user-defined
/// `method_missing`, which the protocol consults even when
/// `respond_to?` says no) takes the full protocol.
pub(crate) fn check_funcall_cached(
    vm: &mut Executor,
    globals: &mut Globals,
    recv: Value,
    name: IdentId,
) -> Result<Option<Value>> {
    if globals
        .store
        .no_conversion(recv.class(), name, Globals::class_version())
    {
        return Ok(None);
    }
    match default_responds_to(globals, recv, name) {
        Some(true) => vm
            .invoke_method_inner(globals, name, recv, &[], None, None)
            .map(Some),
        Some(false) if !has_user_method_missing(globals, recv) => Ok(None),
        _ => crate::coerce::check_funcall(vm, globals, recv, name),
    }
}

/// Whether `recv` has a `method_missing` other than `BasicObject`'s.
fn has_user_method_missing(globals: &Globals, recv: Value) -> bool {
    let default = globals
        .store
        .check_method_for_class(BASIC_OBJECT_CLASS, IdentId::METHOD_MISSING)
        .and_then(|e| e.func_id());
    globals.check_method(recv, IdentId::METHOD_MISSING) != default
}

pub(super) extern "C" fn empty_hash() -> Value {
    let map = RubyMap::default();
    Value::hash(map)
}

pub(super) extern "C" fn gen_range(
    start: Value,
    end: Value,
    vm: &mut Executor,
    globals: &mut Globals,
    exclude_end: bool,
) -> Option<Value> {
    // `range_init` compares the two endpoints with `<=>` unless one is
    // nil, whatever their classes, and rejects a nil answer. Skipping
    // same-class endpoints meant a user-defined `<=>` never ran (and
    // `Object.new..Object.new` was accepted); `compare_values_inner`
    // answers the immediate classes without a dispatch, so the ordinary
    // `0..n` literal costs nothing extra.
    if !start.is_nil() && !end.is_nil() {
        match vm.compare_values_inner(globals, start, end) {
            Ok(Some(_)) => {}
            Ok(None) => {
                vm.set_error(MonorubyErr::argumenterr("bad value for range"));
                return None;
            }
            Err(err) => {
                vm.set_error(err);
                return None;
            }
        }
    }
    Some(Value::range(start, end, exclude_end))
}

pub(super) extern "C" fn concatenate_string(
    vm: &mut Executor,
    globals: &mut Globals,
    arg: *mut Value,
    len: usize,
) -> Option<Value> {
    concatenate_string_inner(vm, globals, arg, len, None)
        .map_err(|err| vm.set_error(err))
        .ok()
}

/// Concatenates the `len` operands at `arg` (read downward) into a fresh
/// String, converting each non-String operand with `to_s`.
///
/// Without `dregexp` this is CRuby's `rb_str_concat_literals`, the
/// `concatstrings` of a `"…#{}…"` interpolation: on top of the
/// `rb_str_buf_append` negotiation, a result that is still US-ASCII takes
/// the encoding of every later operand that is not (`"#{u}#{b}"` is
/// BINARY for a US-ASCII `u` and a BINARY `b`, although `b` may be all
/// ASCII). With it — the interpolated Regexp source — the operands only
/// negotiate, and each String piece is first shown to `dregexp`, which
/// raises the RegexpErrors CRuby's `rb_reg_preprocess_dregexp` raises
/// before it appends that piece.
fn concatenate_string_inner(
    vm: &mut Executor,
    globals: &mut Globals,
    arg: *mut Value,
    len: usize,
    mut dregexp: Option<&mut DregexpPieces>,
) -> Result<Value> {
    use crate::value::rvalue::{CodeRange, Encoding, RStringInner, StringBuf};
    let literals = dregexp.is_none();
    // Build the result as raw bytes so invalid byte sequences in any
    // operand survive interpolation (going through a Rust `String`
    // would silently rewrite them as U+FFFD via `from_utf8_lossy`).
    // The result seeds its encoding from the FIRST operand — the
    // literal fragment it starts with, the empty source-encoding seed of
    // a lone `"#{a}"`, or else the first interpolated value's `to_s` —
    // and each further operand negotiates under CRuby's
    // `compatible_encoding` rules; an incompatible mix (two non-ASCII
    // operands in different encodings) raises
    // Encoding::CompatibilityError like `<<`.
    //
    // The accumulated side's encoding and code range are tracked
    // incrementally (mirroring `RStringInner::extend`'s fold), so the
    // negotiation never wraps the growing buffer in a temporary — which
    // used to COPY it per operand — nor re-classifies it: N segments
    // cost O(total bytes), not O(N * total). Each operand's own code
    // range is classified once (cached in the operand, so frozen
    // fragment templates pay it once ever), and the fold keeps the
    // result's `cr` precise: two well-formed sides of a successful
    // negotiation concatenate to a well-formed whole, since the
    // non-winning encoding's bytes are 7-bit (`Encoding::compatible`
    // admits nothing else).
    //
    // The bytes go straight into the String's own buffer, sized up
    // front from the operands that are already Strings (the literal
    // fragments and most interpolated values): a short result is
    // assembled inline and never touches the heap, a long one gets
    // its one allocation here and is adopted as-is at the end. An
    // Integer operand is formatted into the buffer directly — it is
    // the most common non-String operand, and going through `to_s`
    // meant allocating a heap String only to copy it out again.
    //
    // Both that and the `to_s` shortcuts of the other immediates hold
    // only while the builtin `to_s` is still in place and no refinement
    // of `to_s` is in scope (`Executor::to_s_shortcut_all`), which is
    // asked once up front — unless every operand is a String, which
    // never has its `to_s` called — and again after any `to_s` that ran.
    let mut estimate = 0;
    let mut others = 0;
    for i in 0..len {
        // SAFETY: `arg` points at operand 0 of `len` operand `Value`s
        // laid out downward.
        let v = unsafe { *arg.sub(i) };
        estimate += match v.is_rstring_inner() {
            Some(s) => s.len(),
            None => {
                others += 1;
                8
            }
        };
    }
    let direct = others != 0 && vm.to_s_shortcut_all(globals);
    let mut bytes = StringBuf::with_capacity(estimate);
    let mut enc: Option<Encoding> = None;
    let mut cr = CodeRange::SevenBit; // classify("") — the fold identity
    let mut digits = [0u8; 20];
    // `Integer#to_s` is US-ASCII. The Regexp source keeps reading it as
    // UTF-8, which is what its own encoding selection was settled on.
    let int_enc = if literals {
        Encoding::UsAscii
    } else {
        Encoding::UTF8
    };
    for i in 0..len {
        let v = unsafe { *arg.sub(i) };
        if direct {
            if let Some(n) = v.try_fixnum() {
                let piece = format_i64(&mut digits, n);
                append_piece(
                    globals,
                    &mut bytes,
                    &mut enc,
                    &mut cr,
                    piece,
                    int_enc,
                    CodeRange::SevenBit,
                    literals,
                )?;
                continue;
            }
        }
        // A String operand is taken as it is, even while `to_s` is
        // refined: CRuby's `objtostring` never calls `to_s` on a String
        // (`rb_obj_as_string` returns a `T_STRING` receiver, a subclass
        // with its own `to_s` included), so neither a refinement nor an
        // override is consulted for the literal pieces or for a String
        // value.
        if let Some(inner) = v.is_rstring_inner() {
            if let Some(d) = dregexp.as_deref_mut() {
                d.check(inner.as_bytes(), inner.encoding(), inner.code_range())?;
            }
            append_piece(
                globals,
                &mut bytes,
                &mut enc,
                &mut cr,
                inner.as_bytes(),
                inner.encoding(),
                inner.code_range(),
                literals,
            )?;
            continue;
        }
        // What is left has a `to_s` of its own. The built-in ones that
        // `direct` licenses are answered here; the first one that has to
        // be called hands the rest of the operands to the loop below,
        // since a method that ran can change what `direct` stands for.
        let Some(s_val) = vm.tos_direct(globals, v, literals, direct) else {
            append_dispatched(
                vm, globals, arg, i, len, direct, dregexp, &mut bytes, &mut enc, &mut cr,
            )?;
            break;
        };
        let inner = s_val.as_rstring_inner();
        if let Some(d) = dregexp.as_deref_mut() {
            d.check(inner.as_bytes(), inner.encoding(), inner.code_range())?;
        }
        append_piece(
            globals,
            &mut bytes,
            &mut enc,
            &mut cr,
            inner.as_bytes(),
            inner.encoding(),
            inner.code_range(),
            literals,
        )?;
    }
    Ok(Value::string_from_inner(RStringInner::from_buf_cr(
        bytes,
        enc.unwrap_or(Encoding::UTF8),
        cr,
    )))
}

/// The tail of `concatenate_string_inner`, from the first operand whose
/// `to_s` has to be called (`from`) on: `direct` is asked again after
/// every call, as that method may have defined another `to_s`.
///
/// Kept out of line so the loop it takes over from — the one every
/// interpolation of Strings and Integers runs — carries nothing that
/// changes under it.
#[inline(never)]
fn append_dispatched(
    vm: &mut Executor,
    globals: &mut Globals,
    arg: *mut Value,
    from: usize,
    len: usize,
    mut direct: bool,
    mut dregexp: Option<&mut DregexpPieces>,
    bytes: &mut crate::value::rvalue::StringBuf,
    enc: &mut Option<crate::value::rvalue::Encoding>,
    cr: &mut crate::value::rvalue::CodeRange,
) -> Result<()> {
    use crate::value::rvalue::Encoding;
    let literals = dregexp.is_none();
    // Each `to_s` is called at the interpolation, whatever the previous
    // one ran (`Executor::at_site_pc`).
    let site_pc = vm.site_pc();
    for i in from..len {
        // SAFETY: as in `concatenate_string_inner`.
        let v = unsafe { *arg.sub(i) };
        let s_val = if v.is_rstring_inner().is_some() {
            v
        } else if let Some(s_val) = vm.tos_direct(globals, v, literals, direct) {
            s_val
        } else {
            let s_val = vm.at_site_pc(site_pc, |vm| vm.tos_dispatch(globals, v))?;
            direct = vm.to_s_shortcut_all(globals);
            s_val
        };
        if let Some(inner) = s_val.is_rstring_inner() {
            if let Some(d) = dregexp.as_deref_mut() {
                d.check(inner.as_bytes(), inner.encoding(), inner.code_range())?;
            }
            append_piece(
                globals,
                bytes,
                enc,
                cr,
                inner.as_bytes(),
                inner.encoding(),
                inner.code_range(),
                literals,
            )?;
        } else {
            // `tos_dispatch` returns the user-defined `to_s` result
            // verbatim, so this branch is only reached when that
            // override returned a non-String.
            // Per CRuby, the bogus result is discarded and the
            // default `Object#to_s` form (`#<ClassName:0xADDR>`) of
            // the original receiver is emitted instead, in the encoding
            // `rb_any_to_s` gives it.
            let s = globals.store.any_to_s(v, ">");
            let piece_enc = match s.encoding() {
                Encoding::Ascii8 if !literals => Encoding::UTF8,
                enc => enc,
            };
            let piece_cr = s.code_range();
            append_piece(
                globals,
                bytes,
                enc,
                cr,
                s.as_bytes(),
                piece_enc,
                piece_cr,
                literals,
            )?;
        }
    }
    Ok(())
}

/// Append one interpolation operand to the growing buffer, negotiating
/// the accumulated `(enc, cr)` with the piece's under CRuby's
/// `compatible_encoding` rules (see `concatenate_string_inner`).
fn append_piece(
    globals: &Globals,
    bytes: &mut crate::value::rvalue::StringBuf,
    enc: &mut Option<crate::value::rvalue::Encoding>,
    cr: &mut crate::value::rvalue::CodeRange,
    piece: &[u8],
    piece_enc: crate::value::rvalue::Encoding,
    piece_cr: crate::value::rvalue::CodeRange,
    us_ascii_upgrade: bool,
) -> Result<()> {
    use crate::value::rvalue::{CodeRange, Encoding};
    *enc = Some(match *enc {
        None => piece_enc,
        Some(prev) if prev == piece_enc => prev,
        Some(prev) => {
            // Replicates `RStringInner::compatible_encoding` with the
            // accumulated side's tracked state.
            let accum_empty = bytes.is_empty();
            let piece_empty = piece.is_empty();
            let negotiated = if accum_empty && piece_empty {
                Some(prev)
            } else if accum_empty {
                if prev.is_ascii_compatible() && piece_cr == CodeRange::SevenBit {
                    Some(prev)
                } else {
                    Some(piece_enc)
                }
            } else if piece_empty {
                Some(prev)
            } else {
                if *cr == CodeRange::Unknown {
                    *cr = prev.classify(bytes);
                }
                Encoding::compatible(prev, *cr, piece_enc, piece_cr)
            };
            negotiated
                .ok_or_else(|| MonorubyErr::incompatible_encoding(&globals.store, prev, piece_enc))?
        }
    });
    *cr = match (*cr, piece_cr) {
        (CodeRange::SevenBit, CodeRange::SevenBit) => CodeRange::SevenBit,
        (
            CodeRange::SevenBit | CodeRange::Valid,
            CodeRange::SevenBit | CodeRange::Valid,
        ) => CodeRange::Valid,
        _ => CodeRange::Unknown,
    };
    crate::value::rvalue::buf_append(bytes, piece);
    // `rb_str_concat_literals`: a US-ASCII result takes the encoding of
    // any operand that is not US-ASCII, whatever its contents. The code
    // range was classified under US-ASCII, so it only carries over as
    // 7-bit into an ASCII-compatible encoding.
    if us_ascii_upgrade && *enc == Some(Encoding::UsAscii) && piece_enc != Encoding::UsAscii {
        *enc = Some(piece_enc);
        if !(*cr == CodeRange::SevenBit && piece_enc.is_ascii_compatible()) {
            *cr = CodeRange::Unknown;
        }
    }
    Ok(())
}

/// The decimal digits of `n` (with a leading `-` when negative) written
/// into the tail of `buf`; the same text as `Integer#to_s`.
fn format_i64(buf: &mut [u8; 20], n: i64) -> &[u8] {
    let mut pos = buf.len();
    let mut m = n.unsigned_abs();
    loop {
        pos -= 1;
        buf[pos] = b'0' + (m % 10) as u8;
        m /= 10;
        if m == 0 {
            break;
        }
    }
    if n < 0 {
        pos -= 1;
        buf[pos] = b'-';
    }
    &buf[pos..]
}

/// The per-piece encoding checks of CRuby's `rb_reg_preprocess_dregexp`,
/// run on each piece of an interpolated Regexp source (after `to_s`)
/// before it is appended.
struct DregexpPieces {
    /// The literal is `/…/n`.
    noencoding: bool,
    /// The literal is `/…/x`: a piece's `# …` comments are not read.
    extended: bool,
    /// The encoding the pieces seen so far pin the pattern to.
    fixed: Option<crate::value::rvalue::Encoding>,
}

impl DregexpPieces {
    fn check(
        &mut self,
        bytes: &[u8],
        enc: crate::value::rvalue::Encoding,
        cr: crate::value::rvalue::CodeRange,
    ) -> Result<()> {
        use crate::value::rvalue::{CodeRange, Encoding};
        let enc = if self.noencoding && enc != Encoding::Ascii8 {
            let seven_bit = match cr {
                CodeRange::SevenBit => true,
                CodeRange::Unknown => enc.classify(bytes) == CodeRange::SevenBit,
                _ => false,
            };
            if !seven_bit {
                return Err(MonorubyErr::regexerr(
                    "/.../n has a non escaped non ASCII character in non ASCII-8BIT script",
                ));
            }
            Encoding::Ascii8
        } else {
            enc
        };
        if let Some(e) = crate::value::rvalue::regexp::dregexp_fixed_encoding(bytes, enc, self.extended) {
            match self.fixed {
                Some(p) if p != e => {
                    return Err(MonorubyErr::regexerr(format!(
                        "encoding mismatch in dynamic regexp : {} and {}",
                        p.name(),
                        e.name()
                    )));
                }
                _ => self.fixed = Some(e),
            }
        }
        Ok(())
    }
}

pub(super) extern "C" fn concatenate_regexp(
    vm: &mut Executor,
    globals: &mut Globals,
    arg: *mut Value,
    len: usize,
) -> Option<Value> {
    // Operand 0 is the literal-syntax option word (Onigmo `i`/`m`/`x` bits
    // plus the `NOENCODING` / `KCODE_*` encoding-selector bits for
    // `n`/`u`/`e`/`s`), emitted by `gen_regexp` as a Fixnum (0 = none).
    // `gen_regexp` is the sole producer of `ConcatRegexp`, so this leading
    // operand is always present. Operands are read *downward* from `arg`
    // (`concatenate_string_inner` walks `arg.sub(i)`), so operand 0 is at
    // `*arg` and the source fragments start one slot below.
    // SAFETY: `arg` points at operand 0 of `len` (>= 1) operand `Value`s.
    // Its upper 32 bits carry the literal's line, for the location of
    // Onigmo's diagnostics.
    let option_word = unsafe { (*arg).try_fixnum().unwrap_or(0) };
    let option = option_word as u32;
    let arg = unsafe { arg.sub(1) };
    let len = len - 1;
    // Build the interpolated source as a String first, so each operand's
    // bytes and encoding combine under the same rules as `"#{}"` — a
    // non-ASCII embedded String (e.g. EUC-JP) then upgrades the regexp's
    // encoding (`/#{euc_str}/.encoding == EUC-JP`).
    let mut pieces = DregexpPieces {
        noencoding: option & RegexpInner::NOENCODING != 0,
        extended: option & naraku_regex::ONIG_OPTION_EXTEND != 0,
        fixed: None,
    };
    let s_val = match concatenate_string_inner(vm, globals, arg, len, Some(&mut pieces)) {
        Ok(v) => v,
        Err(err) => {
            vm.set_error(err);
            return None;
        }
    };
    let inner = s_val.as_rstring_inner();
    let bytes = inner.as_bytes().to_vec();
    let mut enc = inner.encoding();
    let mut option = option;
    // A piece that pins the encoding (non-ASCII text, a `\xHH` / `\u`
    // escape of a non-ASCII character, an ASCII-incompatible encoding)
    // pins the literal to it (CRuby's `rb_reg_preprocess_dregexp`),
    // whatever the String concatenation above decided: `/#{/[\xC2-\xDF]/n}+/`
    // is BINARY and byte-matched, although the fragment's `to_s` is 7-bit
    // text and would compile under UTF-8 as "too short multibyte code
    // string". A Regexp fragment pins nothing by its own fixed encoding
    // alone: `/#{/a/u}/` is a US-ASCII pattern, as on CRuby.
    if !pieces.noencoding
        && let Some(e) = pieces.fixed
    {
        enc = e;
        option |= RegexpInner::FIXEDENCODING;
    }
    // A `u` / `e` / `s` modifier has already re-tagged the literal
    // fragments (`gen_regexp`), and only them: the pattern is fixed to
    // the encoding the pieces settled on, not read again in the
    // modifier's (`/#{euc}/u` is an EUC-JP regexp, `/#{ascii_euc}x/u`
    // too). This is `rb_reg_initialize` under `ARG_ENCODING_FIXED`.
    if option & RegexpInner::KCODE_MASK != 0 {
        option = (option & !RegexpInner::KCODE_MASK) | RegexpInner::FIXEDENCODING;
    }
    // From here the source is read exactly as `Regexp.new` reads a
    // String in `enc`: the engine, the declared encoding and the `\xHH`
    // escapes are all settled by the shared builder.
    let reg_str = String::from_utf8_lossy(&bytes).into_owned();
    let inner = match crate::builtins::regexp_inner_from_parts(
        reg_str,
        Some(enc),
        Some(bytes),
        option,
        None,
    ) {
        Ok(inner) => inner,
        Err(err) => {
            vm.set_error(err);
            return None;
        }
    };
    if RegexpInner::has_pending_warnings() {
        // CRuby reports them at the literal: the running frame's file
        // and the line `gen_regexp` packed into the option word. Flushed
        // before the Regexp is allocated, since `Warning.warn` may GC.
        let line = option_word >> 32;
        let fid = vm.cfp().lfp().func_id();
        let location = globals.store[fid]
            .is_iseq()
            .map(|iseq| format!("{}:{line}", globals.store[iseq].sourceinfo.file_name()));
        let warnings = RegexpInner::drain_pending_warnings(location.as_deref());
        globals.store.compile_warnings.extend(warnings);
        vm.flush_compile_warnings(globals);
    }
    // An interpolated literal is frozen like a plain one (`rb_reg_new_ary`
    // ends in `rb_obj_freeze`).
    let mut regexp = Value::regexp(inner);
    regexp.set_frozen();
    Some(regexp)
}

///
/// *ptr* points at a slot of the current frame, computed from the frame's LFP
/// *before*. Ruby code run since then (a `#to_ary`, a `respond_to?`) may have
/// moved the frame to the heap (`binding` / `eval`), which redirects the cfp's
/// LFP; answer the same slot of the frame where it lives now. A heap frame
/// keeps the stack layout, so the offset from the LFP carries over.
///
fn rebase_slot_ptr(vm: &Executor, before: Lfp, ptr: *mut Value) -> *mut Value {
    let now = vm.cfp().lfp();
    if now.as_ptr() == before.as_ptr() {
        return ptr;
    }
    let offset = before.as_ptr() as isize - ptr as isize;
    // SAFETY: *ptr* was `before - offset` inside the stack frame; the heap
    // copy has the same layout, so `now - offset` is the same slot.
    unsafe { now.as_ptr().offset(-offset) as *mut Value }
}

pub(super) extern "C" fn expand_array(
    vm: &mut Executor,
    globals: &mut Globals,
    src: Value,
    dst: *mut Value,
    len: usize,
    rest: usize,
) -> Option<Value> {
    let lfp = vm.cfp().lfp();
    // Destructuring (multiple assignment and block/proc `|(a, b)|` params)
    // coerces a non-Array `src` once via `#to_ary`: an Array result is
    // expanded, `nil` or a missing `#to_ary` leaves `src` a scalar, and any
    // other result raises `TypeError`. Returns `None` (a null in `rax`) so
    // the VM / JIT error path fires.
    //
    // CRuby gates the `#to_ary` call on `respond_to?(:to_ary, true)` — the
    // *dynamic* predicate, which a user may override — rather than a raw
    // method-table lookup, so honour an overridden `respond_to?` here too.
    let src = if src.is_array_ty() {
        src
    } else {
        match vm.at_site(|vm| check_funcall_cached(vm, globals, src, IdentId::TO_ARY)) {
            Ok(Some(v)) if v.is_array_ty() => v,
            Ok(None) => src,
            Ok(Some(v)) if v.is_nil() => src,
            Ok(Some(v)) => {
                vm.set_error(MonorubyErr::cant_convert_error_ary(globals, src, v));
                return None;
            }
            Err(err) => {
                vm.set_error(err);
                return None;
            }
        }
    };
    let rest_pos: Option<usize> = if rest == 0 { None } else { Some(rest - 1) };
    match src.try_array_ty() {
        Some(ary) => {
            if let Some(rest_pos) = rest_pos {
                if ary.len() >= len - 1 {
                    for i in 0..rest_pos {
                        unsafe { *dst.sub(i) = ary[i] }
                    }
                    unsafe {
                        *dst.sub(rest_pos) = Value::array_from_iter(
                            ary[rest_pos..ary.len() - (len - (rest_pos + 1))]
                                .iter()
                                .cloned(),
                        )
                    }
                    for i in rest_pos + 1..len {
                        unsafe { *dst.sub(i) = ary[ary.len() + i - len] }
                    }
                } else if ary.len() <= rest_pos {
                    for i in 0..ary.len() {
                        unsafe { *dst.sub(i) = ary[i] }
                    }
                    for i in ary.len()..rest_pos {
                        unsafe { *dst.sub(i) = Value::nil() }
                    }
                    unsafe { *dst.sub(rest_pos) = Value::array_empty() }
                    for i in rest_pos + 1..len {
                        unsafe { *dst.sub(i) = Value::nil() }
                    }
                } else {
                    for i in 0..rest_pos {
                        unsafe { *dst.sub(i) = ary[i] }
                    }
                    unsafe { *dst.sub(rest_pos) = Value::array_empty() }
                    for i in rest_pos + 1..ary.len() + 1 {
                        unsafe { *dst.sub(i) = ary[i - 1] }
                    }
                    for i in ary.len() + 1..len {
                        unsafe { *dst.sub(i) = Value::nil() }
                    }
                }
            } else {
                if len <= ary.len() {
                    for i in 0..len {
                        unsafe { *dst.sub(i) = ary[i] }
                    }
                } else {
                    for i in 0..ary.len() {
                        unsafe { *dst.sub(i) = ary[i] }
                    }
                    for i in ary.len()..len {
                        unsafe { *dst.sub(i) = Value::nil() }
                    }
                }
            }
        }
        None => {
            if let Some(rest_pos) = rest_pos {
                if len == 1 {
                    assert_eq!(rest_pos, 0);
                    unsafe { *dst = Value::array1(src) };
                } else if rest_pos == 0 {
                    unsafe { *dst = Value::array_empty() };
                    unsafe { *dst.sub(1) = src }
                    for i in 2..len {
                        unsafe { *dst.sub(i) = Value::nil() }
                    }
                } else {
                    unsafe { *dst = src };
                    for i in 1..len {
                        if i == rest_pos {
                            unsafe { *dst.sub(i) = Value::array_empty() };
                        } else {
                            unsafe { *dst.sub(i) = Value::nil() }
                        }
                    }
                }
            } else {
                unsafe { *dst = src };
                for i in 1..len {
                    unsafe { *dst.sub(i) = Value::nil() }
                }
            }
        }
    }
    // `#to_ary` may have moved this frame to the heap (`binding` / `eval`),
    // where the VM reads the locals from now on. The stack copy keeps the
    // values too, for JIT code that goes on addressing its slots by rbp.
    let moved = rebase_slot_ptr(vm, lfp, dst);
    if moved != dst {
        for i in 0..len {
            unsafe { *moved.sub(i) = *dst.sub(i) }
        }
    }
    Some(Value::nil())
}

///
/// The materialization of an elided Range (`VirtualSrc::Range`,
/// `doc/escape_analysis.md`): its endpoints were proven Fixnum or `nil`
/// when it was elided, so no `<=>` has to run and nothing can fail.
///
pub(crate) extern "C" fn create_range(start: Value, end: Value, exclude_end: bool) -> Value {
    Value::range(start, end, exclude_end)
}

/// The `info` word of the elided-Range helpers: the resolved callee's
/// `FuncId` in the low 32 bits, `exclude_end` in bit 32.
pub(crate) fn range_op_info(fid: FuncId, exclude_end: bool) -> u64 {
    fid.get() as u64 | ((exclude_end as u64) << 32)
}

fn unpack_range_op_info(info: u64) -> (FuncId, bool) {
    (FuncId::new(info as u32), info & (1 << 32) != 0)
}

///
/// `(start..end).include?(arg)` (`member?`, `cover?`, `===`) on an elided
/// Range: the numeric answer in place for a Fixnum / Float argument when
/// `Integer#<=>` and `Float#<=>` are intact (what `__cover_num_q` does for
/// the Ruby-level methods), and the resolved method `fid` on a Range built
/// after all for anything else — exactly the dispatch the call would have
/// made. The JIT's inline fast path (`AsmInst::RangeCover`) answers the
/// Fixnum case before this is reached.
///
pub(super) extern "C" fn range_cover(
    vm: &mut Executor,
    globals: &mut Globals,
    start: Value,
    end: Value,
    arg: Value,
    info: u64,
) -> Option<Value> {
    use crate::executor::op::cmp_redefined;
    let (fid, exclude_end) = unpack_range_op_info(info);
    let fix_or_nil = |v: Value| v.is_nil() || v.is_fixnum();
    if (arg.is_fixnum() || arg.is_float())
        && fix_or_nil(start)
        && fix_or_nil(end)
        && !cmp_redefined(globals, INTEGER_CLASS)
        && !cmp_redefined(globals, FLOAT_CLASS)
    {
        return match crate::builtins::range::range_include_impl(start, end, arg, exclude_end) {
            Ok(b) => Some(Value::bool(b)),
            Err(err) => {
                vm.set_error(err);
                None
            }
        };
    }
    let range = Value::range(start, end, exclude_end);
    vm.invoke_func(globals, fid, range, &[arg], None, None)
}

///
/// The argument-less element ops on an elided Range (`ElementsOp::RangeSize`
/// and friends): [`range_fold`] in place when it applies, else the
/// resolved method `fid` on a Range built after all.
///
fn range_op(
    vm: &mut Executor,
    globals: &mut Globals,
    op: ElementsOp,
    start: Value,
    end: Value,
    info: u64,
) -> Option<Value> {
    let (fid, exclude_end) = unpack_range_op_info(info);
    if !crate::executor::op::cmp_redefined(globals, INTEGER_CLASS)
        && let Some(v) = range_fold(op, start, end, exclude_end)
    {
        return Some(v);
    }
    let range = Value::range(start, end, exclude_end);
    vm.invoke_func(globals, fid, range, &[], None, None)
}

macro_rules! range_op_fn {
    ($name:ident, $op:expr) => {
        pub(super) extern "C" fn $name(
            vm: &mut Executor,
            globals: &mut Globals,
            start: Value,
            end: Value,
            info: u64,
        ) -> Option<Value> {
            range_op(vm, globals, $op, start, end, info)
        }
    };
}
range_op_fn!(range_size, ElementsOp::RangeSize);
range_op_fn!(range_count, ElementsOp::RangeCount);
range_op_fn!(range_sum, ElementsOp::RangeSum);
range_op_fn!(range_min, ElementsOp::Min);
range_op_fn!(range_max, ElementsOp::Max);
range_op_fn!(range_first, ElementsOp::First);
range_op_fn!(range_last, ElementsOp::Last);

/// The helper `AsmInst::RangeOp` calls for *op*.
pub(crate) fn range_op_fn(op: ElementsOp) -> usize {
    let f: extern "C" fn(&mut Executor, &mut Globals, Value, Value, u64) -> Option<Value> = match op
    {
        ElementsOp::RangeSize => range_size,
        ElementsOp::RangeCount => range_count,
        ElementsOp::RangeSum => range_sum,
        ElementsOp::Min => range_min,
        ElementsOp::Max => range_max,
        ElementsOp::First => range_first,
        ElementsOp::Last => range_last,
        _ => unreachable!("{op:?} is not a Range helper op"),
    };
    f as usize
}

///
/// What `(start..end).op` answers without running any Ruby, for Fixnum
/// (or, where the method accepts one, `nil`) endpoints — `None` where the
/// method would dispatch, raise, or need an Integer `<=>` this does not
/// model (a Float or Bignum endpoint). Shared by the JIT's compile-time
/// fold of a literal Range and the runtime helpers, so both agree with
/// `builtins/range.rs` / `builtins/range.rb`.
///
pub(crate) fn range_fold(op: ElementsOp, start: Value, end: Value, exclude_end: bool) -> Option<Value> {
    let (s, e) = (start.try_fixnum(), end.try_fixnum());
    let (s_nil, e_nil) = (start.is_nil(), end.is_nil());
    // The number of elements of a Fixnum range, excl. end folded in (in
    // i128: the span of two Fixnums does not fit an i64).
    let len = |s: i64, e: i64| -> Value {
        let e = if exclude_end { e as i128 } else { e as i128 + 1 };
        let n = (e - s as i128).max(0);
        match i64::try_from(n) {
            Ok(i) => Value::integer(i),
            Err(_) => Value::bigint(num::BigInt::from(n)),
        }
    };
    let empty = |s: i64, e: i64| s > e || (exclude_end && s == e);
    Some(match op {
        // `size`: Integer endpoints only (a nil begin raises, a nil end is
        // infinite).
        ElementsOp::RangeSize => match (s, e) {
            (Some(s), Some(e)) => len(s, e),
            (Some(_), None) if e_nil => Value::float(f64::INFINITY),
            _ => return None,
        },
        // `count` with no argument and no block: a nil endpoint is
        // infinite either way.
        ElementsOp::RangeCount => match (s, e) {
            (Some(s), Some(e)) => len(s, e),
            _ if s_nil || e_nil => Value::float(f64::INFINITY),
            _ => return None,
        },
        // `sum` with `init` 0: the closed form (`Range#__builtin_sum`).
        ElementsOp::RangeSum => {
            let (s, e) = (s?, e?);
            let (s, mut e) = (s as i128, e as i128);
            if exclude_end {
                e -= 1;
            }
            if e < s {
                return Some(Value::integer(0));
            }
            let sum = (s + e) * (e - s + 1) / 2;
            match i64::try_from(sum) {
                Ok(i) => Value::integer(i),
                Err(_) => Value::bigint(num::BigInt::from(sum)),
            }
        }
        ElementsOp::Min => match (s, e) {
            (Some(s), Some(e)) if empty(s, e) => Value::nil(),
            (Some(_), Some(_)) => start,
            (Some(_), None) if e_nil => start,
            _ => return None,
        },
        ElementsOp::Max => match (s, e) {
            (Some(s), Some(e)) if empty(s, e) => Value::nil(),
            (Some(_), Some(e)) if exclude_end => Value::integer(e - 1),
            (Some(_), Some(_)) => end,
            (None, Some(_)) if s_nil && !exclude_end => end,
            _ => return None,
        },
        // `first` / `last` with no argument: the endpoint, which must not
        // be nil (the method raises).
        ElementsOp::First => (!s_nil).then_some(start)?,
        ElementsOp::Last => (!e_nil).then_some(end)?,
        _ => return None,
    })
}

pub(crate) extern "C" fn create_array(src: *mut Value, len: usize) -> Value {
    if len == 0 {
        return Value::array_empty();
    }
    let slice = unsafe { std::slice::from_raw_parts(src.sub(len - 1), len) };
    Value::array_from_iter(slice.iter().rev().copied())
}

/// The rest Array of a splat bound in line: *len* values upward from *src*.
pub(crate) extern "C" fn splat_rest_array(src: *const Value, len: usize) -> Value {
    if len == 0 {
        return Value::array_empty();
    }
    // SAFETY: the caller passes a live window of the splatted Array's buffer.
    Value::array_from_slice(unsafe { std::slice::from_raw_parts(src, len) })
}

#[repr(C)]
pub(super) struct RestKwData {
    name: Option<IdentId>,
    id: u32,
}

pub(super) extern "C" fn correct_rest_kw(mut ptr: *const RestKwData, lfp: Lfp) -> Value {
    let mut map = RubyMap::default();
    unsafe {
        while let RestKwData {
            name: Some(name),
            id,
        } = ptr.read()
        {
            let v = lfp.register(SlotId(id as u16)).unwrap();
            map.insert_sym(RubySymbol::new(name), v);
            ptr = ptr.add(1);
        }
    }
    Value::hash(map)
}

/// Diagnostic for the aarch64 VM bring-up: the unimplemented-opcode
/// dispatch slot calls this (with the opcode in x0) before trapping, so a
/// missing handler reports *which* opcode rather than a bare `brk`.
#[cfg(target_arch = "aarch64")]
pub extern "C" fn report_unimpl_op(op: u64) {
    eprintln!("[aarch64 VM] unimplemented opcode: {}", op);
}

/// Like `vm_get_constant`, but returns `nil` instead of raising when the
/// constant is undefined (the `CheckConst` op, used for conditional const
/// definition such as `X ||= ...`).
pub(crate) extern "C" fn opt_case(
    _vm: &mut Executor,
    globals: &mut Globals,
    callid: OptCaseId,
    idx: Value,
) -> u32 {
    // Once an `===` the dispatch stands on was replaced, the `when` values
    // are compared one by one (the table's fallback, `offsets[0]`).
    if !globals.store.case_dispatch_enabled() {
        return globals.store[callid].offsets[0];
    }
    globals.store[callid].find(idx)
}

///
/// `send` / `__send__` when the inlined resolution found no such method.
///
/// The inlined `send` (`Codegen::object_send_inline`) can only *call* a
/// method that exists: it resolves the name to a `FuncId` and builds the
/// callee frame itself. A missing name is not an error there — CRuby, the
/// `send` builtin, and monoruby's own interpreter all fall back to
/// `method_missing` — so the inline path hands the call here instead of
/// raising, and this rebuilds it from the caller's frame and dispatches
/// it the general way, which has that fallback.
///
/// Reached only for a call site the inline generator accepted: simple
/// positional arguments, or the single-splat `send(*ary)` form.
///
pub(super) extern "C" fn object_send_missing(
    vm: &mut Executor,
    globals: &mut Globals,
    callid: CallSiteId,
    name: IdentId,
    lfp: Lfp,
) -> Option<Value> {
    // The failed lookup left its NoMethodError behind; the dispatch below
    // raises its own if there is no `method_missing` after all.
    vm.discard_error();
    let cs = &globals.store[callid];
    let (recv, args_slot, pos_num, single_splat) =
        (cs.recv, cs.args, cs.pos_num, cs.object_send_single_splat());
    let bh = cs.block_handler(lfp);
    // SAFETY: the slots come from the call site being executed, so they
    // name live registers of this very frame.
    let receiver = lfp.register(recv).unwrap();
    let mut args = unsafe { lfp.args_to_vec(args_slot, pos_num) };
    if single_splat {
        // `recv.send(*x)`: `x` is the whole argument list when it is an
        // Array, and the name by itself otherwise — the two shapes
        // `object_send_splat_arg0` read the name out of.
        args = match args[0].try_array_ty() {
            Some(ary) => ary.to_vec(),
            None => vec![args[0]],
        };
    }
    // Argument 0 is the name, which the caller resolved and handed over.
    let args = args.get(1..).unwrap_or_default().to_vec();
    vm.invoke_method_fcall(globals, name, receiver, &args, bh)
}

///
/// The name an inlined `send` / `__send__` was given when it is not a
/// Symbol: what `to_str` answers, as the method it names.
///
/// A String no Symbol exists for is the NoMethodError here, unless the
/// receiver has its own `method_missing` (`send_method_name`); the
/// arguments it reports are read back from the caller's frame, as
/// [`object_send_missing`] reads them.
///
pub(crate) extern "C" fn object_send_name(
    vm: &mut Executor,
    globals: &mut Globals,
    name: Value,
    callid: CallSiteId,
    mut lfp: Lfp,
) -> Option<IdentId> {
    use crate::builtins::CheckedName;
    // A name that is neither a Symbol nor a String is converted by its own
    // `to_str`: Ruby code, which may rewrite the Array of `send(*ary)`. The
    // arguments are read out of the splat slot after this returns, and
    // they are the Array's elements at the call, so leave a copy there
    // for that read. The slot is the call's own temporary.
    if name.is_rstring_inner().is_none() && name.try_symbol().is_none() {
        let cs = &globals.store[callid];
        if cs.object_send_single_splat()
            && let Some(ary) = lfp.register(cs.args).and_then(|v| v.try_array_ty())
        {
            let copy = Value::array_from_vec(ary.to_vec());
            // SAFETY: the slot is a live register of the calling frame.
            unsafe { lfp.set_register(cs.args, Some(copy)) };
        }
    }
    let name = match crate::builtins::checked_name(vm, globals, name) {
        Ok(CheckedName::Id(id)) => return Some(id),
        Ok(CheckedName::Unknown(name)) => name,
        Err(err) => {
            vm.set_error(err);
            return None;
        }
    };
    // Rare from here on: the call is read back for the error.
    let cs = &globals.store[callid];
    let (recv, args_slot, pos_num, single_splat, fcall) = (
        cs.recv,
        cs.args,
        cs.pos_num,
        cs.object_send_single_splat(),
        cs.is_func_call(),
    );
    // SAFETY: the slots come from the call site being executed, so they
    // name live registers of this very frame.
    let receiver = lfp.register(recv).unwrap();
    let mut args = unsafe { lfp.args_to_vec(args_slot, pos_num) };
    if single_splat {
        args = match args[0].try_array_ty() {
            Some(ary) => ary.to_vec(),
            None => vec![args[0]],
        };
    }
    let args = args.get(1..).unwrap_or_default();
    crate::builtins::send_unknown_name(globals, receiver, name, args, fcall)
        .map_err(|err| vm.set_error(err))
        .ok()
}

///
/// `Method#call` on a Method the inline path cannot call itself.
///
/// The inlined `Method#call` (`Codegen::method_object_call_inline`) reads
/// the bound `FuncId` and receiver straight out of the `MethodInner` and
/// builds the callee frame itself. Two Methods leave that path here:
///
/// - a `method_missing` proxy, whose dispatch it cannot express —
///   `receiver.method_missing(target, *args)` with the target name
///   prepended — so this rebuilds the call from the caller's frame the
///   way the builtin does;
/// - one bound to `Kernel#binding`, which refuses a caller that is not a
///   Ruby frame (#1665) and so must find `Method#call`'s own native
///   frame below it, which the inline path never pushes — or to `send`,
///   which `binding` looks through (`Store::method_call_inline_bails`):
///   this calls the builtin the ordinary way.
///
/// Reached only for a call site the inline generator accepted, so the
/// arguments are simple and positional.
///
pub(super) extern "C" fn method_object_call_proxy(
    vm: &mut Executor,
    globals: &mut Globals,
    callid: CallSiteId,
    lfp: Lfp,
) -> Option<Value> {
    let cs = &globals.store[callid];
    let (recv_slot, args_slot, pos_num) = (cs.recv, cs.args, cs.pos_num);
    let bh = cs.block_handler(lfp);
    // SAFETY: the slots come from the call site being executed, so they
    // name live registers of this very frame.
    let method_val = lfp.register(recv_slot).unwrap();
    let method = method_val.as_method();
    let args = unsafe { lfp.args_to_vec(args_slot, pos_num) };
    let res = match method.method_missing_name() {
        Some(target) => {
            let mut args_with_target = vec![Value::symbol(target)];
            args_with_target.extend(args);
            vm.invoke_method_inner(
                globals,
                IdentId::METHOD_MISSING,
                method.receiver(),
                &args_with_target,
                bh,
                None,
            )
        }
        None => vm.invoke_method_inner(
            globals,
            IdentId::get_id("call"),
            method_val,
            &args,
            bh,
            None,
        ),
    };
    res.map_err(|err| vm.set_error(err)).ok()
}

pub(crate) extern "C" fn invoke_method_missing(
    vm: &mut Executor,
    globals: &mut Globals,
    receiver: Value,
    lfp: Lfp,
    callsite: CallSiteId,
) -> Option<Value> {
    if globals[callsite].name.is_none() {
        // A super call that found no superclass method: like CRuby,
        // fall through to method_missing with the calling method's
        // name (the default method_missing then raises the
        // super-flavored NoMethodError). What `check_super_site` rejects
        // is no missing method. It is asked again here since a site whose
        // inline cache says there is none comes straight to this function.
        if let Err(err) = check_super_site(vm, globals, callsite) {
            vm.discard_error();
            vm.set_error(err);
            return None;
        }
    }
    vm.discard_error();
    globals.store.note_method_missing(callsite);
    vm.invoke_method_missing(globals, receiver, lfp, callsite)
}

pub(crate) extern "C" fn vm_check_constant(
    vm: &mut Executor,
    globals: &mut Globals,
    site_id: ConstSiteId,
    const_version: usize,
) -> Option<Value> {
    let self_key = const_self_key(vm, globals);
    if let Some(cache) = globals.store.const_cache(site_id) {
        let base_class = globals.store[site_id]
            .base
            .map(|base| unsafe { vm.get_slot(base) }.unwrap());
        if cache.version == const_version
            && cache.base_class == base_class
            && cache.self_class == self_key
        {
            return Some(cache.value);
        };
    }
    // The `||=` / `&&=` definedness check must not fire `const_missing`
    // (CRuby checks definedness only), so use the no-missing resolver.
    let missing_count = vm.const_missing_count;
    match vm.find_constant_no_missing(globals, site_id) {
        Ok((value, base_class)) => {
            cache_constant(
                vm,
                globals,
                site_id,
                missing_count,
                ConstCache {
                    version: const_version,
                    base_class,
                    self_class: self_key,
                    value,
                },
            );
            Some(value)
        }
        Err(_) => Some(Value::nil()),
    }
}

/// Fill *site_id*'s inline cache with *cache* — unless a `const_missing`
/// hook answered during the resolution (the count moved from
/// *missing_count*): such an answer is not the constant's value, and
/// CRuby calls the hook again on every evaluation.
fn cache_constant(
    vm: &Executor,
    globals: &mut Globals,
    site_id: ConstSiteId,
    missing_count: u64,
    cache: ConstCache,
) {
    if vm.const_missing_count == missing_count {
        globals.store.set_const_cache(site_id, cache);
    } else {
        globals.store.set_const_site_uncacheable(site_id);
    }
}

/// The self-dependence key for the constant cache — see
/// `Executor::const_lexical_self_key`.
fn const_self_key(vm: &Executor, globals: &Globals) -> Option<ClassId> {
    vm.const_lexical_self_key(globals, vm.method_func_id())
}

pub(crate) extern "C" fn vm_get_constant(
    vm: &mut Executor,
    globals: &mut Globals,
    site_id: ConstSiteId,
    const_version: usize,
) -> Option<Value> {
    let self_key = const_self_key(vm, globals);
    if let Some(cache) = globals.store.const_cache(site_id) {
        let base_class = globals.store[site_id]
            .base
            .map(|base| unsafe { vm.get_slot(base) }.unwrap());
        if cache.version == const_version
            && cache.base_class == base_class
            && cache.self_class == self_key
        {
            return Some(cache.value);
        };
    }
    let missing_count = vm.const_missing_count;
    match vm.find_constant(globals, site_id) {
        Ok((value, base_class)) => {
            cache_constant(
                vm,
                globals,
                site_id,
                missing_count,
                ConstCache {
                    version: const_version,
                    base_class,
                    self_class: self_key,
                    value,
                },
            );
            Some(value)
        }
        Err(err) => {
            vm.set_error(err);
            None
        }
    }
}

pub(super) extern "C" fn vm_handle_arguments(
    vm: &mut Executor,
    globals: &mut Globals,
    caller_lfp: Lfp,
    callee_lfp: Lfp,
    callid: CallSiteId,
) -> Option<Value> {
    // The block goes in first: the binder reads it to report the arity
    // error of a method whose accepted count depends on the block
    // (`BlockArity`).
    set_frame_block(&globals.store[callid], callee_lfp, caller_lfp);
    match set_frame_arguments(vm, globals, callee_lfp, caller_lfp, callid) {
        Ok(_) => Some(Value::nil()),
        Err(mut err) => {
            err.push_callee_trace(&globals.store, callee_lfp.func_id());
            vm.set_error(err);
            None
        }
    }
}

pub(super) extern "C" fn jit_handle_arguments_no_block(
    vm: &mut Executor,
    globals: &mut Globals,
    caller_lfp: Lfp,
    callee_lfp: Lfp,
    callid: CallSiteId,
) -> Option<Value> {
    args::set_frame_block_for_arity(
        globals,
        callid,
        callee_lfp.func_id(),
        callee_lfp,
        caller_lfp,
    );
    match set_frame_arguments(vm, globals, callee_lfp, caller_lfp, callid) {
        Ok(_) => Some(Value::nil()),
        Err(mut err) => {
            err.push_callee_trace(&globals.store, callee_lfp.func_id());
            vm.set_error(err);
            None
        }
    }
}

/// Argument transfer for a *simple* generic `yield` site (no splat, no
/// keywords, no block argument — checked statically at JIT compile
/// time): the positional values sit contiguously at the call site's
/// argument slots, so they go through the direct `positional_simple`
/// copy instead of the generic `CallSiteInfo` re-interpretation. The
/// callee side stays fully dynamic — `positional_simple` /
/// `fill_positional_args` handle block-style loose binding (nil-fill,
/// dropped extras, single-Array auto-splat) and keyword defaults for
/// whatever block turns up at runtime.
pub(super) extern "C" fn jit_handle_arguments_no_block_for_yield(
    vm: &mut Executor,
    globals: &mut Globals,
    caller_lfp: Lfp,
    callee_lfp: Lfp,
    callid: CallSiteId,
) -> Option<Value> {
    let (args_slot, pos_num) = {
        let cs = &globals.store[callid];
        (cs.args, cs.pos_num)
    };
    let src = caller_lfp.register_ptr(args_slot) as *const Value;
    // Exact-arity fixed-parameter callee (the overwhelmingly common
    // `N.times { |i| … }` shape): a straight slot copy. `is_simple`
    // excludes optional/rest/keyword/block params, so nothing needs
    // nil-filling, expanding or dropping; single-Array auto-splat only
    // applies when the block wants more values than it got, which the
    // equality rules out.
    let callee_fid = callee_lfp.func_id();
    let info = &globals.store[callee_fid];
    if info.meta().is_simple() && info.req_num() == pos_num {
        let dst = callee_lfp.register_ptr(SlotId(1)) as *mut Option<Value>;
        for i in 0..pos_num {
            unsafe { *dst.sub(i) = Some(*src.sub(i)) };
        }
        return Some(Value::nil());
    }
    // A variadic native block body taking no keywords — the adapter of
    // `Enumerator#with_index` / `#with_object`, run once per element.
    if info.no_keyword()
        && args::bind_variadic_native(
            callee_lfp.register_ptr(SlotId(1)) as *mut Option<Value>,
            info,
            src,
            pos_num,
            false,
        )
    {
        return Some(Value::nil());
    }
    match set_frame_arguments_simple(vm, globals, callee_lfp, caller_lfp, callid, src, pos_num) {
        Ok(_) => Some(Value::nil()),
        Err(mut err) => {
            err.push_callee_trace(&globals.store, callee_lfp.func_id());
            vm.set_error(err);
            None
        }
    }
}

pub(super) extern "C" fn jit_handle_arguments_no_block_for_send(
    vm: &mut Executor,
    globals: &mut Globals,
    caller_lfp: Lfp,
    callee_lfp: Lfp,
    callid: CallSiteId,
) -> Option<Value> {
    let src = caller_lfp.register_ptr(globals.store[callid].args) as *const Value;
    match set_frame_arguments_simple(
        vm,
        globals,
        callee_lfp,
        caller_lfp,
        callid,
        unsafe { src.sub(1) },
        globals.store[callid].pos_num - 1,
    ) {
        Ok(_) => Some(Value::nil()),
        Err(mut err) => {
            err.push_callee_trace(&globals.store, callee_lfp.func_id());
            vm.set_error(err);
            None
        }
    }
}

/// Argument transfer for an inlined `Method#call`: the call site's
/// positional slots map one to one onto the bound method's parameters,
/// with none of `send`'s leading-name slot to strip.
pub(super) extern "C" fn jit_handle_arguments_no_block_for_method_object(
    vm: &mut Executor,
    globals: &mut Globals,
    caller_lfp: Lfp,
    callee_lfp: Lfp,
    callid: CallSiteId,
) -> Option<Value> {
    let (args_slot, pos_num) = {
        let cs = &globals.store[callid];
        (cs.args, cs.pos_num)
    };
    let src = caller_lfp.register_ptr(args_slot) as *const Value;
    match set_frame_arguments_simple(vm, globals, callee_lfp, caller_lfp, callid, src, pos_num) {
        Ok(_) => Some(Value::nil()),
        Err(mut err) => {
            err.push_callee_trace(&globals.store, callee_lfp.func_id());
            vm.set_error(err);
            None
        }
    }
}

pub(super) extern "C" fn jit_handle_arguments_no_block_for_send_splat(
    vm: &mut Executor,
    globals: &mut Globals,
    caller_lfp: Lfp,
    callee_lfp: Lfp,
    callid: CallSiteId,
) -> Option<Value> {
    assert_eq!(globals.store[callid].pos_num, 1);
    // `send(...)` from a lazy `(...)` trampoline: the splat slot may hold
    // a lazy-forwarding marker — materialize it (allow_direct = false;
    // the send convention strips the leading method-name element, which
    // the direct fast fill does not model).
    if let Err(err) = resolve_lazy_forwarding(
        vm,
        globals,
        callid,
        callee_lfp,
        callee_lfp.func_id(),
        caller_lfp,
        false,
    ) {
        vm.set_error(err);
        return None;
    }
    let src = caller_lfp.register_ptr(globals.store[callid].args) as _;
    args::set_frame_block_for_arity(
        globals,
        callid,
        callee_lfp.func_id(),
        callee_lfp,
        caller_lfp,
    );
    match set_frame_arguments_send_splat(globals, callee_lfp, src) {
        Ok(_) => Some(Value::nil()),
        Err(err) => {
            vm.set_error(err);
            None
        }
    }
}

/// Cached `ClassId` of `Enumerator::ArithmeticSequence`. The
/// class is defined in Ruby (`monoruby/builtins/enumerable.rb`)
/// so its `ClassId` isn't known at compile time, but it's
/// stable across the lifetime of a `Globals` once the startup
/// files have loaded. We pay one constant lookup the first
/// time, then a plain `ClassId` compare from there.
use crate::vm::AS_CLASS_ID_CACHE;

/// Fast check: is `v` an instance of `Enumerator::ArithmeticSequence`?
/// Mirrors the way Array's `[]` dispatch needs to recognise an AS
/// index — without the per-call cost of walking the class chain and
/// joining names into a string.
///
/// Uses `real_class` rather than `Value::class` so a singleton class
/// attached to the AS (e.g. `Range#%` calls `define_singleton_method`
/// to swap in a custom `inspect`) doesn't make the cached `ClassId`
/// compare miss. Without this, `arr[(0..-1).%(2)]` fell through to
/// the `to_int` path and raised `TypeError`.
pub(crate) fn is_arithmetic_sequence(globals: &Globals, v: Value) -> bool {
    let v_class = v.real_class(&globals.store).id();
    AS_CLASS_ID_CACHE.with(|cell| {
        if let Some(cached) = cell.get() {
            return v_class == cached;
        }
        // First-time lookup: resolve `Enumerator::ArithmeticSequence`
        // via the constant table. Cache the resulting `ClassId` so
        // subsequent calls bypass the lookup entirely.
        let Some(enum_const) = globals
            .store
            .get_constant(OBJECT_CLASS, IdentId::get_id("Enumerator"))
        else {
            return false;
        };
        let enum_class_id = match enum_const.loaded_value() {
            Some(val) if val.is_class_or_module().is_some() => val.as_class_id(),
            _ => return false,
        };
        let Some(as_const) = globals
            .store
            .get_constant(enum_class_id, IdentId::get_id("ArithmeticSequence"))
        else {
            return false;
        };
        let as_class_id = match as_const.loaded_value() {
            Some(val) if val.is_class_or_module().is_some() => val.as_class_id(),
            _ => return false,
        };
        cell.set(Some(as_class_id));
        v_class == as_class_id
    })
}

///
/// Generic index operation.
///
/// ### in
///
/// - base: Value
/// - index: Value
/// - is_func_call: non-zero for a literal `self[i]`
///
/// ### out
///
/// Some(Value) if succeeded.
/// None if failed.
///
pub(super) extern "C" fn get_index(
    vm: &mut Executor,
    globals: &mut Globals,
    base: Value,
    index: Value,
    // True when the base operand is slot 0 (a literal `self[i]`), which
    // reaches a private `#[]`; false for any other receiver, which enforces
    // visibility. Only consulted on the user-class fallback below —
    // Array/Hash slice with no visibility gate. The operand classes are
    // recorded into the inline cache (with polymorphic detection) by the
    // VM's `vm_save_binary_class` before this call, not here.
    //
    // The parameter is a `bool` rather than the flag word the VM's call
    // sequence builds so that this helper's type *is* `BinaryOpFn` — that
    // is what lets the JIT emit it through the existing `GenericBinOp`
    // instruction as the residual arm of a polymorphic index dispatch
    // (`compile/index.rs`). Both `vm_index` sequences already materialize
    // the flag as 0/1, so the ABI is unchanged.
    is_func_call: bool,
) -> Option<Value> {
    let base_classid = base.class();
    // `Array#[]` / `Hash#[]` below bypass method lookup, so they are only
    // sound while those are still the builtins. Unlike the dispatch-table
    // ops there is no `_no_opt` twin to swap in here — this helper *is* the
    // implementation — so consult the flag directly. Cheap: the enclosing
    // call is already a C-ABI call, and this is one load off `globals`.
    if globals
        .store
        .basic_op_redefined_for(base_classid, IdentId::_INDEX)
    {
        return vm.invoke_method_at_site(globals, IdentId::_INDEX, is_func_call, base, &[index]);
    }
    match base_classid {
        ARRAY_CLASS => {
            // Non-fixnum, non-range index: ask the index to slice
            // the array itself. `Enumerator::ArithmeticSequence`
            // defines `#__slice_array` for this — the
            // slicing logic lives on the AS, not parasitically in
            // Array's `[]` path. Other types fall through to the
            // existing `to_int` coercion. Mirrors `builtins/
            // array.rs::index`, but `vm_index` / the JIT inline
            // path land here, so both need the dispatch.
            let idx = if index.try_fixnum().is_none() && index.is_range().is_none() {
                if is_arithmetic_sequence(globals, index) {
                    return match vm.invoke_method_inner(
                        globals,
                        IdentId::get_id("__slice_array"),
                        index,
                        &[base],
                        None,
                        None,
                    ) {
                        Ok(val) => Some(val),
                        Err(err) => {
                            vm.set_error(err);
                            None
                        }
                    };
                }
                // `to_int` is called at the `[]`, under `Array#[]` in
                // CRuby (`Executor::at_site`).
                match vm.at_site(|vm| index.num2long(vm, globals)) {
                    Ok(i) => Value::integer(i),
                    Err(err) => {
                        vm.set_error(err);
                        return None;
                    }
                }
            } else {
                index
            };
            return match base.as_array().get_elem1(vm, globals, idx) {
                Ok(val) => Some(val),
                Err(err) => {
                    vm.set_error(err);
                    None
                }
            };
        }
        HASH_CLASS => {
            // So are the key's `hash` / `eql?`, and the default proc.
            return match vm.at_site(|vm| Hashmap::new(base).index(vm, globals, index)) {
                Ok(val) => Some(val),
                Err(err) => {
                    vm.set_error(err);
                    None
                }
            };
        }
        /*INTEGER_CLASS => {
            // Try to_int coercion for non-integer index
            let idx = match index.unpack() {
                RV::Fixnum(_) | RV::BigInt(_) => index,
                _ => {
                    if index.is_range().is_some() {
                        index
                    } else {
                        match index.coerce_to_int(vm, globals) {
                            Ok(i) => i,
                            Err(err) => {
                                vm.set_error(err);
                                return None;
                            }
                        }
                    }
                }
            };
            return match op::integer_index1(vm, globals, base, idx) {
                Ok(val) => Some(val),
                Err(err) => {
                    vm.set_error(err);
                    None
                }
            };
        }*/
        METHOD_CLASS => {
            let method = base.as_method();
            let receiver = method.receiver();
            if let Some(target) = method.method_missing_name() {
                vm.reset_method_missing_vcall();
                return vm.invoke_method(
                    globals,
                    IdentId::METHOD_MISSING,
                    true,
                    receiver,
                    &[Value::symbol(target), index],
                    None,
                    None,
                );
            }
            let func_id = method.func_id();
            return vm.at_site(|vm| vm.invoke_func(globals, func_id, receiver, &[index], None, None));
        }
        _ => {}
    }
    vm.invoke_method_at_site(globals, IdentId::_INDEX, is_func_call, base, &[index])
}

/// `StringFreeze` (`"lit".freeze`, CRuby's `opt_str_freeze`): while
/// `String#freeze` is the builtin the answer is `lit` itself — the interned
/// frozen literal, no copy, no call. Once it has been redefined the literal
/// is copied (chilled, as a plain literal evaluation would produce) and the
/// redefined `freeze` is called on the copy, exactly as the unfolded form
/// would have done.
pub(super) extern "C" fn string_freeze_literal(
    vm: &mut Executor,
    globals: &mut Globals,
    lit: Value,
) -> Option<Value> {
    if !globals
        .store
        .basic_op_redefined_for(STRING_CLASS, IdentId::FREEZE)
    {
        return Some(lit);
    }
    let mut copy = lit.dup();
    copy.set_chilled_literal();
    match vm.invoke_method_inner(globals, IdentId::FREEZE, copy, &[], None, None) {
        Ok(v) => Some(v),
        Err(err) => {
            vm.set_error(err);
            None
        }
    }
}

pub(super) extern "C" fn set_index(
    vm: &mut Executor,
    globals: &mut Globals,
    base: Value,
    index: Value,
    src: Value,
    // Non-zero when the base operand is slot 0 — see `get_index`.
    // `self[i] = v` reaches a private `#[]=`; any other receiver enforces
    // visibility. The operand classes are recorded into the inline cache by
    // the VM's `vm_save_binary_class` before this call, not here.
    is_func_call: usize,
) -> Option<Value> {
    let is_func_call = is_func_call != 0;
    let base_classid = base.class();
    if base_classid == ARRAY_CLASS
        && let Some(idx) = index.try_fixnum()
        // See `get_index`: this branch answers `Array#[]=` without a lookup.
        && !globals
            .store
            .basic_op_redefined_for(base_classid, IdentId::_INDEX_ASSIGN)
    {
        return match Array::store(&globals.store, base, idx, src) {
            Ok(val) => Some(val),
            Err(err) => {
                vm.set_error(err);
                None
            }
        };
    }
    if base_classid == HASH_CLASS
        && !vm.dispatch_redefined_op(globals, HASH_CLASS, IdentId::_INDEX_ASSIGN)
    {
        // `Hash#[]=` without a method lookup: the same steps as the
        // `index_assign` builtin (the fresh-String-key dup/freeze, the
        // frozen-receiver check, the insert). This is the path every
        // interpreted `h[k] = v` on a Hash takes, and the residual arm of
        // the JIT's polymorphic `[]=` dispatch; going through
        // `invoke_method` here meant a global-method-cache probe per store
        // (10M of them in an activerecord run).
        let res = base
            .as_hash_mut(&globals.store)
            .and_then(|mut h| vm.at_site(|vm| h.aset(index, src, vm, globals)));
        return match res {
            Ok(()) => Some(src),
            Err(err) => {
                vm.set_error(err);
                None
            }
        };
    }
    vm.invoke_method_at_site(globals, IdentId::_INDEX_ASSIGN, is_func_call, base, &[index, src])
}

/*///
/// Get Constant.
///
/// rax: Option<Value>
///
pub(super) extern "C" fn get_constant(
    vm: &mut Executor,
    globals: &mut Globals,
    site_id: ConstSiteId,
) -> Option<Value> {
    match vm.find_constant(globals, site_id) {
        Ok(val) => Some(val),
        Err(err) => {
            vm.set_error(err);
            None
        }
    }
}*/

///
/// Set Constant.
///
pub(super) extern "C" fn set_constant(
    vm: &mut Executor,
    globals: &mut Globals,
    id: ConstSiteId,
    val: Value,
) -> Option<Value> {
    match vm.set_constant(globals, id, val) {
        Ok(_) => Some(Value::nil()),
        Err(err) => {
            vm.set_error(err);
            None
        }
    }
}

///
/// Get class variable.
///
/// `cache` is the site's cache word, the instruction's second word
/// (`Executor::find_class_variable_cached`).
///
pub(super) extern "C" fn get_class_var(
    vm: &mut Executor,
    globals: &mut Globals,
    name: IdentId,
    cache: &mut u64,
) -> Option<Value> {
    match vm.find_class_variable_cached(globals, name, cache) {
        Ok(val) => Some(val),
        Err(err) => {
            vm.set_error(err);
            None
        }
    }
}

///
/// Check class variable. `cache` is the site's cache word (see
/// [`get_class_var`]).
///
pub(super) extern "C" fn check_class_var(
    vm: &mut Executor,
    globals: &mut Globals,
    name: IdentId,
    cache: &mut u64,
) -> Value {
    match vm.find_class_variable_cached(globals, name, cache) {
        Ok(val) => val,
        Err(_) => Value::nil(),
    }
}

///
/// Set class variable.
///
/// `cache` is the site's cache word (see [`get_class_var`]).
///
pub(super) extern "C" fn set_class_var(
    vm: &mut Executor,
    globals: &mut Globals,
    name: IdentId,
    src: Value,
    cache: &mut u64,
) -> Option<Value> {
    match vm.set_class_variable_cached(globals, name, src, cache) {
        Ok(_) => Some(Value::nil()),
        Err(err) => {
            vm.set_error(err);
            None
        }
    }
}

///
/// Get Global variable.
///
/// rax: Value
///
/// `cache` is the site's cache word, the instruction's second word
/// (`GvarTable::get_cached`).
///
pub(super) extern "C" fn get_global_var(
    vm: &mut Executor,
    globals: &mut Globals,
    name: IdentId,
    cache: &mut u64,
) -> Value {
    GvarTable::get_cached(vm, globals, name, cache)
}

/// `cache` is the site's cache word (see [`get_global_var`]).
pub(super) extern "C" fn set_global_var(
    vm: &mut Executor,
    globals: &mut Globals,
    name: IdentId,
    val: Value,
    cache: &mut u64,
) -> Option<Value> {
    match GvarTable::set_cached(vm, globals, name, val, cache) {
        Ok(()) => Some(Value::nil()),
        Err(err) => {
            vm.set_error(err);
            None
        }
    }
}

///
/// Alias global variable `new_name` to `old_name`.
///
pub(super) extern "C" fn alias_global_var(
    globals: &mut Globals,
    new_name: IdentId,
    old_name: IdentId,
) {
    globals.alias_global_variable(new_name, old_name);
}

///
/// `body_and_kind` is `func_id << 1 | is_module`: the class body's
/// `FuncId` rides along so `const_added` can report the line of the
/// `class` / `module` keyword (the body's own location).
///
pub(super) extern "C" fn define_class(
    vm: &mut Executor,
    globals: &mut Globals,
    name: IdentId,
    superclass: Option<Value>,
    body_and_kind: u64,
    base: Option<Value>,
) -> Option<Value> {
    let is_module = body_and_kind & 1 == 1;
    let body = u32::try_from(body_and_kind >> 1)
        .ok()
        .filter(|&id| id != 0)
        .map(FuncId::new);
    let site = body
        .and_then(|func_id| globals.store[func_id].is_iseq())
        .map(|iseq| {
            let info = &globals.store[iseq];
            HookSite::Loc(info.sourceinfo.clone(), info.loc)
        });
    match vm.define_class(globals, base, name, superclass, is_module, site) {
        Ok(val) => Some(val),
        Err(err) => {
            vm.set_error(err);
            None
        }
    }
}

pub(super) extern "C" fn define_singleton_class(
    vm: &mut Executor,
    globals: &mut Globals,
    base: Value,
) -> Option<Value> {
    let self_val = match base.get_singleton(&mut globals.store) {
        Ok(val) => val,
        Err(err) => {
            vm.set_error(err);
            return None;
        }
    };
    Some(self_val)
}

pub(super) extern "C" fn define_method(
    vm: &mut Executor,
    globals: &mut Globals,
    name: IdentId,
    func: FuncId,
) -> Option<Value> {
    match vm.define_method(globals, name, func) {
        Ok(v) => Some(v),
        Err(err) => {
            vm.set_error(err);
            None
        }
    }
}

pub(super) extern "C" fn singleton_define_method(
    vm: &mut Executor,
    globals: &mut Globals,
    name: IdentId,
    func: FuncId,
    obj: Value,
) -> Option<Value> {
    let class = obj.class();
    if class == INTEGER_CLASS || class == FLOAT_CLASS || class == SYMBOL_CLASS {
        vm.set_error(MonorubyErr::typeerr("can't define singleton"));
        return None;
    }
    // `def s.m` gives `s` a singleton class, which CRuby counts as a
    // mutation of a chilled String.
    // The `def` line is the new method's own first line: this frame's pc
    // is not readable from here.
    let mut recv = obj;
    if recv.is_rstring().is_some()
        && let Err(err) = {
            let at = globals.store[func].is_iseq().map(|iseq| {
                let info = &globals.store[iseq];
                format!(
                    "{}:{}",
                    info.sourceinfo.file_name(),
                    info.sourceinfo.get_line(&info.loc)
                )
            });
            recv.warn_chilled_mutation_at(vm, globals, at)
        }
    {
        vm.set_error(err);
        return None;
    }
    vm.instance_eval_cref_refresh(globals);
    let current_func = vm.definition_func_id(globals);
    let mut cref = None;
    if let Some(iseq) = globals.store[func].is_iseq() {
        // See `Executor::define_method`: the parent frame may be a
        // builtin (string-form `class_eval` inside an mspec wrapper,
        // for instance). Fall back to an empty lexical context rather
        // than panicking when the parent isn't a Ruby iseq.
        let parent_ctx = match globals.store[current_func].is_iseq() {
            Some(parent) => globals.store[parent].lexical_context.clone(),
            None => Vec::new(),
        };
        globals.store[iseq].set_lexical_context(parent_ctx);
        globals.store[iseq].refinements = Some(vm.definition_refinements(globals));
        // `def expr.m` captures the *surrounding* cref, not the
        // receiver's singleton: a plain nested `def` in its body
        // targets the scope this definition appears in (CRuby:
        // `def T.m; def nested; end; end` in class C defines C#nested).
        let scope = vm.current_def_scope(globals);
        let home = scope.home_func();
        if let Ok(definee) = scope.context.definee(globals) {
            cref = Some((iseq, MethodCref { definee, home }));
        }
    }
    // `def obj.foo` on a frozen object raises FrozenError — except for the
    // special singletons nil / true / false, which accept singleton methods
    // (they are defined on NilClass / TrueClass / FalseClass) despite being
    // frozen.
    // An fstring has no singleton class at all, which is a TypeError
    // (`get_singleton` below), not the FrozenError of a frozen receiver.
    if !obj.is_special_singleton()
        && !globals.store.is_fstring(obj)
        && let Err(err) = obj.ensure_not_frozen(&globals.store)
    {
        vm.set_error(err);
        return None;
    }
    let singleton = match obj.get_singleton(&mut globals.store) {
        Ok(val) => val,
        Err(err) => {
            vm.set_error(err);
            return None;
        }
    };
    // The class actually being modified is the receiver's *singleton
    // class* — it can be frozen independently of the receiver
    // (`c.singleton_class.freeze; def c.foo`). CRuby names the
    // receiver in the message: "can't modify frozen Class: #{obj}".
    if singleton.is_frozen() {
        vm.set_error(MonorubyErr::cant_modify_frozen(&globals.store, obj));
        return None;
    }
    let class_id = singleton.as_class_id();
    if let Some((iseq, cref)) = cref {
        globals.store[iseq].set_cref(class_id, cref);
    }
    match vm.add_public_method(globals, class_id, name, func) {
        Ok(_) => {
            globals.store.coverage.method_defined(func, class_id, name);
            Some(Value::nil())
        }
        Err(err) => {
            vm.set_error(err);
            None
        }
    }
}

pub(super) extern "C" fn undef_method(
    vm: &mut Executor,
    globals: &mut Globals,
    method: IdentId,
) -> Option<Value> {
    // The class a `def` here would define into (CRuby's `cref->klass`).
    let class_id = match vm.plain_def_definee(globals) {
        Ok(class_id) => class_id,
        Err(err) => {
            vm.set_error(err);
            return None;
        }
    };
    let undefined = globals.store.class_modify_check(class_id).and_then(|_| {
        vm.warn_undefining_method(globals, class_id, method);
        globals.undef_method_for_class(class_id, method)
    });
    match undefined {
        Err(err) => {
            vm.set_error(err);
            None
        }
        Ok(_) => match vm.invoke_method_undefined(globals, class_id, method) {
            Ok(_) => Some(Value::nil()),
            Err(err) => {
                vm.set_error(err);
                None
            }
        },
    }
}

pub(super) extern "C" fn alias_method(
    vm: &mut Executor,
    globals: &mut Globals,
    old: Value,
    new: Value,
) -> Option<Value> {
    let new = match new.expect_symbol_or_to_str(vm, globals) {
        Ok(id) => id,
        Err(err) => {
            vm.set_error(err);
            return None;
        }
    };
    let old = match old.expect_symbol_or_to_str(vm, globals) {
        Ok(id) => id,
        Err(err) => {
            vm.set_error(err);
            return None;
        }
    };
    // The class a `def` here would define into (CRuby's `cref->klass`):
    // the singleton class in an `instance_eval` block, a TypeError for a
    // receiver that cannot have one (`1.instance_eval { alias … }`).
    let class_id = match vm.plain_def_definee(globals) {
        Ok(class_id) => class_id,
        Err(err) => {
            vm.set_error(err);
            return None;
        }
    };
    // `Executor::alias_method_for_class` already fires the
    // `method_added` hook, so the alias-keyword path matches
    // `Module#alias_method`'s behaviour for it.
    match vm.alias_method_for_class(globals, class_id, new, old) {
        Ok(_) => Some(Value::nil()),
        Err(err) => {
            vm.set_error(err);
            None
        }
    }
}

pub(super) extern "C" fn defined_const(
    vm: &mut Executor,
    globals: &mut Globals,
    reg: *mut Value,
    site_id: ConstSiteId,
) {
    // CRuby's `defined?` probes the constant table without firing
    // autoload for the final segment (`rb_const_defined` calls
    // `rb_const_defined_0` with `autoload_load = FALSE`). Mirror that
    // via `probe_constant`: intermediate qualifiers are resolved
    // normally so we can walk into the right class, but the leaf
    // does not trigger `require`.
    if !vm.probe_constant(globals, site_id) {
        unsafe { *reg = Value::nil() }
    }
}

///
/// Check if global var `name` exists.
///
/// Set `dst`` to `nil` if not exists.
///
pub(super) extern "C" fn defined_gvar(
    vm: &mut Executor,
    globals: &mut Globals,
    name: IdentId,
) -> Value {
    if GvarTable::defined_runtime(vm, globals, name) {
        globals.store.defined_answer(DefinedAnswer::GlobalVariable)
    } else {
        Value::nil()
    }
}

pub(super) extern "C" fn defined_cvar(
    vm: &mut Executor,
    globals: &mut Globals,
    name: IdentId,
) -> Value {
    if vm.find_class_variable(globals, name).is_ok() {
        globals.store.defined_answer(DefinedAnswer::ClassVariable)
    } else {
        Value::nil()
    }
}

pub(super) extern "C" fn defined_ivar(
    vm: &mut Executor,
    globals: &mut Globals,
    reg: *mut Value,
    name: IdentId,
) {
    let self_val = vm.cfp().lfp().self_val();
    if globals.store.get_ivar(self_val, name).is_none() {
        unsafe { *reg = Value::nil() }
    }
}

pub(super) extern "C" fn defined_method(
    vm: &mut Executor,
    globals: &mut Globals,
    reg: *mut Value,
    recv: Value,
    name: IdentId,
) {
    let lfp = vm.cfp().lfp();
    // The `defined?`'s pc, as the VM or the JIT code left it: the line a
    // one-parameter `respond_to?` warning reports, and the call site of
    // the `respond_to?` / `respond_to_missing?` it asks (#1802).
    let site_pc = vm.site_pc();
    if !is_method_defined(vm, globals, recv, name, site_pc) {
        unsafe { *reg = Value::nil() }
        // `respond_to?` / `respond_to_missing?` may have moved this frame to
        // the heap: write the slot there too (see `expand_array`).
        let moved = rebase_slot_ptr(vm, lfp, reg);
        unsafe { *moved = Value::nil() }
    }
}

/// `defined?(recv.name)`: whether the call would find a method.
fn is_method_defined(
    vm: &mut Executor,
    globals: &mut Globals,
    recv: Value,
    name: IdentId,
    site_pc: usize,
) -> bool {
    use crate::executor::Visibility;
    let is_func_call = vm.cfp().lfp().self_val() == recv;
    // The call `defined?` asks about is one written at this site, so it
    // is looked up as that call would be: under the scope's refinements.
    let set = vm.site_refinements(globals);
    if let Some(entry) = globals
        .store
        .check_method_with_refinements(recv.class(), name, set)
    {
        if entry.func_id().is_some() {
            let visible = match entry.visibility() {
                Visibility::Public => true,
                // A private method counts as defined only through an
                // implicit (function-call) receiver.
                Visibility::Private => is_func_call,
                // A protected method counts as defined when the call
                // would be let through.
                Visibility::Protected => {
                    let caller_self = vm.cfp().lfp().self_val();
                    Executor::protected_callable_from(globals, &entry, caller_self)
                }
                // An explicitly `undef`ined method is not defined.
                Visibility::Undefined => false,
            };
            if visible {
                return true;
            }
        }
    }
    // CRuby reaches `respond_to_missing?` through `rb_check_funcall`,
    // which first asks a user-redefined `respond_to?` whether
    // `respond_to_missing?` itself may be called: a falsy answer (or an
    // exception) makes the method undefined without consulting it.
    if let Some(rt_fid) = globals.check_method(recv, IdentId::RESPOND_TO_)
        && Some(rt_fid) != globals.store.respond_to_fid()
    {
        let rtm = Value::symbol(IdentId::RESPOND_TO_MISSING_);
        // A one-parameter `respond_to?` is the deprecated signature: it
        // is asked without `include_all`, after a warning.
        let one_param = !globals.store[rt_fid].positional_arity_ok(2);
        if one_param {
            let mut warn = |vm: &mut Executor| {
                crate::coerce::warn_one_param_respond_to(
                    vm,
                    globals,
                    recv,
                    rt_fid,
                    IdentId::RESPOND_TO_MISSING_,
                )
            };
            // SAFETY: the VM and the JIT code store the instruction's pc
            // there before calling `defined_method` (a null one is
            // `None`), and it is read only once `Store::location_of_pc`
            // has found it in an ISeq's span.
            let res = match unsafe { BytecodePtr::from_raw(site_pc as *mut _) } {
                Some(pc) => vm.at_protocol_site(pc, warn),
                None => warn(vm),
            };
            if res.is_err() {
                vm.discard_error();
            }
        }
        let args = [rtm, Value::bool(true)];
        let args = if one_param { &args[..1] } else { &args[..] };
        match vm.at_site_pc(site_pc, |vm| {
            vm.invoke_func_inner(globals, rt_fid, recv, args, None, None)
        }) {
            Ok(v) if v.as_bool() => {}
            Ok(_) => return false,
            Err(_) => {
                vm.discard_error();
                return false;
            }
        }
    }
    // CRuby's `defined?(recv.meth)` also consults `respond_to_missing?`
    // (with `include_private` = the func-call form). A truthy result
    // reports the call as "method".
    if let Some(fid) = globals.check_method(recv, IdentId::RESPOND_TO_MISSING_) {
        match vm.at_site_pc(site_pc, |vm| {
            vm.invoke_func_inner(
                globals,
                fid,
                recv,
                &[Value::symbol(name), Value::bool(is_func_call)],
                None,
                None,
            )
        }) {
            Ok(v) if v.as_bool() => return true,
            Ok(_) => {}
            // `defined?` never propagates an exception raised by
            // `respond_to_missing?`; discard it and report nil. The error
            // is carried in the `Err` value (not the executor's slot), so
            // use `discard_error` rather than `take_error` (which would
            // unwrap an empty slot and panic).
            Err(_) => {
                vm.discard_error();
            }
        }
    }
    false
}

///
/// Check if `super` is callable.
///
/// return "super" if callable, `nil` if not. As in CRuby, a method that
/// only a refinement defines does not count.
///
/// The JIT folds the answer where it is the same for every frame of the
/// code (`JitContext::fold_defined_super`).
///
pub(super) extern "C" fn defined_super(vm: &mut Executor, globals: &mut Globals) -> Value {
    if super_target(vm, globals, RefinementSetId::EMPTY).is_some_and(|t| t.func_id.is_some()) {
        globals.store.defined_answer(DefinedAnswer::Super)
    } else {
        Value::nil()
    }
}

///
/// Check if `yield` is callable.
///
/// return "yield" if callable, `nil` if not. The JIT compiles the test in
/// line (`TraceIr::DefinedYield`).
///
pub(super) extern "C" fn defined_yield(vm: &mut Executor, globals: &mut Globals) -> Value {
    if vm.cfp().block_given() {
        globals.store.defined_answer(DefinedAnswer::Yield)
    } else {
        Value::nil()
    }
}

// error handling

#[cfg(target_arch = "x86_64")]
pub(super) extern "C" fn panic(_: &mut Executor, _: &mut Globals) {
    panic!("panic in jit code.");
}

#[cfg(target_arch = "x86_64")]
pub(super) extern "C" fn err_divide_by_zero(vm: &mut Executor) {
    vm.err_divide_by_zero();
}

pub(super) extern "C" fn err_method_return(vm: &mut Executor, globals: &mut Globals, val: Value) {
    match method_return_target(vm, globals) {
        Some(target_lfp) => vm.set_error(MonorubyErr::method_return(val, target_lfp)),
        None => vm.set_error(MonorubyErr::localjumperr_with_val("unexpected return", val)),
    }
}

///
/// `CheckExit` opcode helper (issue #1801): raise the LocalJumpError the
/// `MethodRet` / `BlockBreak` that follows would raise, *before* its
/// replayed `ensure` bodies run, so that the regions around the exit
/// rescue it and run each body once. `None` (error set) when the exit is
/// invalid; otherwise nothing happens and the replay and the exit follow.
///
/// The `break` case checks what `err_block_break` checks: that the
/// block's defining frame is on this stack and still in the call that
/// received the block ([`block_break_outer`]).
///
pub(super) extern "C" fn check_nonlocal_exit(
    vm: &mut Executor,
    globals: &mut Globals,
    kind: u32,
    val: Value,
) -> Option<Value> {
    match NonlocalExitKind::from(kind as u16) {
        NonlocalExitKind::MethodRet => {
            if method_return_target(vm, globals).is_none() {
                vm.set_error(MonorubyErr::localjumperr_with_val("unexpected return", val));
                return None;
            }
        }
        NonlocalExitKind::BlockBreak => {
            if block_break_is_local(globals, vm.cfp().lfp()).is_none()
                && block_break_outer(vm, globals, vm.cfp().lfp()).is_none()
            {
                vm.set_error(MonorubyErr::break_from_proc_closure(val));
                return None;
            }
        }
    }
    Some(Value::nil())
}

///
/// The frame a `return` compiled to `MethodRet` returns from, or `None`
/// when the return is invalid there (LocalJumpError "unexpected return").
///
fn method_return_target(vm: &Executor, globals: &Globals) -> Option<Lfp> {
    // `return` is only compiled to a method-return inside a block (a
    // brace/`do` block — a lambda literal returns locally). At runtime
    // the same block may have been promoted to a lambda by `Kernel#lambda`
    // (`set_method_style`), in which case `return` exits the lambda
    // itself rather than the creation-site method. So the unwind target
    // is decided here from the frame's *current* style: a real block
    // returns non-locally to its home method (`outermost_lfp`), a lambda
    // returns from its own frame.
    let mut cfp = vm.cfp();
    // A `return` written in a singleton-class body (`class << obj`) —
    // the only class-body position bytecodegen compiles to a
    // method-return — exits the method executing the sclass expression.
    // The body runs as a direct call from that frame, so hop to the
    // caller (skipping nested class bodies and native trampolines) and
    // resolve the target as if the return were written there.
    while globals[cfp.lfp().func_id()].is_classdef() {
        let Some(prev) = cfp.prev() else { break };
        cfp = prev;
        while cfp.lfp().meta().is_native() {
            let Some(prev) = cfp.prev() else { break };
            cfp = prev;
        }
    }
    let cfp = cfp;
    let target_lfp = if globals[cfp.lfp().func_id()].is_block_style() {
        // Walk the outer chain to the nearest *method-style* frame: a
        // real method or the toplevel ends the walk (not block-style),
        // and so do a lambda (`->`/`Kernel#lambda` promote the block
        // via `set_method_style`) and a `define_method` body
        // (`is_proc_method`), both of which catch `return` themselves.
        // CRuby: `-> { [1].each { return 5 } }.call` (and `return`
        // eval'ed inside a lambda) returns from the lambda, not from
        // the method that lexically encloses it.
        let target = {
            let mut lfp = cfp.lfp();
            while globals[lfp.func_id()].is_block_style() && !lfp.meta().is_proc_method() {
                match lfp.outer() {
                    Some(outer) => lfp = outer,
                    None => break,
                }
            }
            lfp
        };
        // A synchronous thread-body boundary (see
        // `Executor::break_barriers`) also stops non-local returns: a
        // bare `return` in a thread body raises LocalJumpError at the
        // return site, rescuable inside the body (CRuby).
        if !lfp_reachable_within_barrier(vm, target) {
            return None;
        }
        // A return whose home chain crosses a class/module body is
        // invalid (CRuby: `class A; 1.times { return }; end` raises
        // LocalJumpError at runtime).
        let mut hop = cfp.lfp();
        loop {
            if globals[hop.func_id()].is_classdef() {
                return None;
            }
            if hop == target {
                break;
            }
            match hop.outer() {
                Some(outer) => hop = outer,
                None => break,
            }
        }
        // A `return` eval'ed inside a block may not leave the top level
        // through that block (CRuby `vm_throw_start`: an eval body whose
        // parent is not the top-level iseq clears `toplevel`), although
        // the same `return` written in the block, or eval'ed directly at
        // the top level, ends the script.
        if globals[target.func_id()].is_toplevel() && eval_inside_block(globals, cfp.lfp(), target)
        {
            return None;
        }
        target
    } else {
        cfp.lfp()
    };
    Some(target_lfp)
}

/// Whether the lexical chain from `lfp` up to `target` holds an eval body
/// whose nearest non-eval parent is a block rather than `target` itself.
fn eval_inside_block(globals: &Globals, mut lfp: Lfp, target: Lfp) -> bool {
    let is_eval = |lfp: Lfp| {
        globals[lfp.func_id()]
            .is_iseq()
            .is_some_and(|iseq| globals.store[iseq].is_eval)
    };
    let mut after_eval = false;
    while lfp != target {
        let eval = is_eval(lfp);
        if after_eval && !eval {
            return true;
        }
        after_eval = eval;
        match lfp.outer() {
            Some(outer) => lfp = outer,
            None => return false,
        }
    }
    false
}

/// Whether `target` is on the current stack, without crossing the
/// innermost break barrier (a synchronous thread-body boundary).
fn lfp_reachable_within_barrier(vm: &Executor, target: Lfp) -> bool {
    callee_of_within_barrier(vm, target).is_some()
}

pub(super) extern "C" fn err_block_break(vm: &mut Executor, globals: &mut Globals, val: Value) {
    let err = break_out_of(vm, globals, vm.cfp().lfp(), val)
        .unwrap_or_else(|| MonorubyErr::break_from_proc_closure(val));
    vm.set_error(err);
}

/// The error that does what `break val` in the block frame `lfp`, which is
/// on this stack, does. `None` when there is nothing for it to leave.
fn break_out_of(vm: &Executor, globals: &Globals, lfp: Lfp, val: Value) -> Option<MonorubyErr> {
    if let Some(lfp) = block_break_is_local(globals, lfp) {
        return Some(MonorubyErr::method_return(val, lfp));
    }
    let outer = block_break_outer(vm, globals, lfp)?;
    Some(MonorubyErr::block_break(val, lfp.func_id(), outer))
}

/// `rb_iter_break_value` in a C method: `break val` in the innermost Ruby
/// block that is running, whatever methods it has called since.
pub(crate) fn iter_break(vm: &Executor, globals: &Globals, val: Value) -> MonorubyErr {
    let barrier = vm.break_barrier();
    let mut cfp = Some(vm.cfp());
    while let Some(f) = cfp
        && Some(f) != barrier
    {
        let lfp = f.lfp();
        if lfp.outer().is_some() && globals.store[lfp.func_id()].is_iseq().is_some() {
            if let Some(err) = break_out_of(vm, globals, lfp, val) {
                return err;
            }
            break;
        }
        cfp = f.prev();
    }
    MonorubyErr::unexpected_break(val)
}

/// In a lambda (including a block promoted by Kernel#lambda) and in a
/// `define_method` body (which behaves exactly like a lambda), break is
/// local: it exits the frame itself, like return. `Some(lfp)` then.
fn block_break_is_local(globals: &Globals, lfp: Lfp) -> Option<Lfp> {
    (!globals[lfp.func_id()].is_block_style() || lfp.meta().is_proc_method()).then_some(lfp)
}

/// `break` escapes to the invocation of the call that received this
/// block literal (CRuby's BREAK catch-table semantics): the unwinder
/// stops at the block's *defining* frame and resumes it only when its
/// in-progress call site is the one carrying this block; any other route
/// (a materialized Proc invoked later, a re-yield of a captured proc) is
/// a LocalJumpError. Decide that here, at the `break`, wherever the stack
/// shows it, so the LocalJumpError is raised inside the block, where
/// CRuby raises it (issue #1816): `None` when the defining frame is not
/// on this stack (a proc whose creation scope has returned, or one on
/// another thread/fiber stack), or when it is but has left the call that
/// received this block (`pr = proc { break }; pr.call`).
fn block_break_outer(vm: &Executor, globals: &Globals, lfp: Lfp) -> Option<Lfp> {
    let outer = lfp.outer()?;
    let callee = callee_of_within_barrier(vm, outer)?;
    if let Some(callee) = callee
        && left_receiving_call(globals, callee, lfp.func_id())
    {
        return None;
    }
    Some(outer)
}

/// Finds `target` on the current stack, without crossing the innermost
/// break barrier, and hands back the frame the frame of `target` is
/// calling into: `None` when `target` is not reachable, `Some(None)` when
/// it is the current frame itself.
fn callee_of_within_barrier(vm: &Executor, target: Lfp) -> Option<Option<executor::Cfp>> {
    let barrier = vm.break_barrier();
    let mut callee = None;
    let mut cfp = Some(vm.cfp());
    while let Some(f) = cfp
        && Some(f) != barrier
    {
        if f.lfp() == target {
            return Some(callee);
        }
        callee = Some(f);
        cfp = f.prev();
    }
    None
}

///
/// Whether the defining frame of the block `block_fid` — the caller of
/// `callee` — is known to be stopped somewhere other than the call that
/// received this block literal, which makes a `break` out of the block a
/// LocalJumpError.
///
/// Read off `callee`'s cont-frame slot, the caller's suspended pc
/// ([`executor::Cfp::caller_pc_slot`]). Every send and super that can
/// carry a block literal writes it, in the VM and in the JIT, so a
/// receiving call is always seen as one. A pc that is no such send — a
/// different call, a `yield`, a class body, an operator that called into
/// Ruby, or a stale value left by one of the latter, which do not all
/// write the slot — is not a receiving call either, so it answers `true`
/// too. A slot that does not hold a pc of the caller's bytecode answers
/// `false`, and the unwinder decides at the defining frame as before.
///
fn left_receiving_call(globals: &Globals, callee: executor::Cfp, block_fid: FuncId) -> bool {
    // Method call / super: op1's low 32 bits carry the CallSiteId.
    suspended_pc(globals, callee).is_some_and(|pc| match pc.op() {
        Some(op) if op.is_send() => {
            globals.store[CallSiteId(pc.op1() as u32)].block_fid != Some(block_fid)
        }
        _ => true,
    })
}

/// The pc `callee`'s caller is suspended at, when `callee`'s cont-frame
/// slot holds a pc of the caller's own bytecode.
fn suspended_pc(globals: &Globals, callee: executor::Cfp) -> Option<crate::bytecode::BytecodePtr> {
    let slot = callee.caller_pc_slot();
    (slot != 0 && slot % 8 == 0).then_some(())?;
    let iseq = globals.store[callee.prev()?.lfp().func_id()].is_iseq()?;
    // SAFETY: validated against the caller's bytecode span below.
    let pc = unsafe { crate::bytecode::BytecodePtr::from_raw(slot as *mut _) }?;
    globals.store[iseq].contains_pc(pc).then_some(pc)
}

pub(super) extern "C" fn err_retry(vm: &mut Executor) {
    vm.set_error(MonorubyErr::retry());
}

pub(super) extern "C" fn err_redo(vm: &mut Executor) {
    vm.set_error(MonorubyErr::redo());
}

///
/// `EnsureEnd` opcode helper: the `ensure` body for the current frame has
/// just finished. Restore a deferred `MethodReturn` / `Throw` (suspended
/// in [`Executor::defer_unwind`] while the body ran) unless the body
/// raised its own error, which takes precedence. Returns non-zero when an
/// error is pending and the caller must re-enter `entry_raise`.
///
pub(super) extern "C" fn ensure_end(vm: &mut Executor) -> usize {
    let lfp = vm.cfp().lfp();
    vm.finish_ensure(lfp).into()
}

///
/// `Ret`-path hook (issue #1186): the returning frame owns the parked
/// deferral (the caller compared `Executor::deferred_top_lfp` against the
/// frame's LFP before calling), so discard it — a local exit written
/// inside an `ensure` handler (`next`, `return`-in-`ensure`) overrides
/// the deferred unwind (CRuby semantics), and the entry must not outlive
/// its frame: a stale entry would misfire on whatever frame later
/// recycles the same stack address.
///
pub(super) extern "C" fn discard_deferred_on_ret(vm: &mut Executor) {
    let lfp = vm.cfp().lfp();
    vm.discard_deferred_unwind(lfp);
}

///
/// The two-word result of [`ensure_end_spliced`]: `code` in rax/x0, `val`
/// in rdx/x1 (the same pair-return convention as `handle_error`'s
/// `ErrorReturn`). See [`Executor::finish_ensure_spliced`] for the codes.
///
#[repr(C)]
pub(in crate::codegen) struct EnsureEndDispatch {
    code: u64,
    val: Value,
}

///
/// Compiled-`EnsureEnd` helper for a region with JIT-spliced non-local
/// exits (issue #1185): like [`ensure_end`], but classifies a deferred
/// spliced `break` / `return` so the compiled code can run its specialized
/// teardown instead of re-raising through the generic unwind.
///
///
/// *brk_next* / *ret_next*: for each kind, the host the exit is handed on
/// to when another `ensure` is still owed on the way out, or null when
/// this region's arm delivers it. See [`Executor::finish_ensure_spliced`]
/// for the codes.
///
pub(super) extern "C" fn ensure_end_spliced(
    vm: &mut Executor,
    brk_next: Option<Lfp>,
    ret_next: Option<Lfp>,
) -> EnsureEndDispatch {
    let lfp = vm.cfp().lfp();
    let (code, val) = vm.finish_ensure_spliced(lfp, brk_next, ret_next);
    EnsureEndDispatch { code, val }
}

///
/// JIT splice of a `break` whose `ensure` body sits in an *intermediate*
/// frame of the inlined chain (issue #1185): build the break error exactly
/// as [`err_block_break`] would, then *defer* it keyed on that frame's LFP
/// — `host`, computed at the exit site from the frame chain — rather than
/// on the exiting block's. The error itself is built here, where
/// `vm.cfp()` is the exiting frame and `err_block_break` can resolve the
/// break's target from it; the machine-level teardown down to `host` runs
/// afterwards, on success only, and the host's `EnsureEnd`
/// ([`ensure_end_spliced`]) delivers the break through the specialized
/// teardown.
///
/// Returns 0 on success; non-zero when the error degenerated (e.g.
/// `LocalJumpError` for a proc-escaped block), in which case it is left
/// in-flight and the caller must raise generically from the exit's own pc.
///
/// *expect* is the defining frame the compiled teardown will return into.
/// `err_block_break` resolved the break's target from the frame's current
/// style; unless it is exactly that frame (a block promoted to a lambda
/// breaks locally instead, and comes back as a `MethodReturn`), the
/// splice is refused here, with nothing torn down yet.
///
pub(super) extern "C" fn defer_block_break_at(
    vm: &mut Executor,
    globals: &mut Globals,
    val: Value,
    host: Lfp,
    expect: Lfp,
) -> usize {
    err_block_break(vm, globals, val);
    if host_can_receive_splice(host)
        && matches!(
            vm.exception().map(|e| e.kind()),
            Some(MonorubyErrKind::BlockBreak(_, _, outer)) if *outer == expect
        )
    {
        vm.defer_unwind(host);
        0
    } else {
        1
    }
}

///
/// Whether the host frame of a stage-2 splice may still be entered by
/// compiled code — the runtime half of the JIT's capture guard
/// (`branch_if_captured`: `Meta::kind & 0b1000_1000`).
///
/// The splice lands in the middle of the host's compiled body, which
/// addresses its locals off `rbp`; a frame the callee promoted to the
/// heap (`Proc.new` / `binding` over a passed block) no longer lives
/// there. The landing edge's abstract state asserts the same invariant
/// the call site's `immediate_evict` guard would have re-proved, so this
/// check is what makes that assertion true — a captured host degenerates
/// to the generic unwind, which is correct for every frame layout.
///
fn host_can_receive_splice(host: Lfp) -> bool {
    let meta = host.meta();
    meta.on_stack() && !meta.invalidated()
}

///
/// The non-local-`return` twin of [`defer_block_break_at`]: build the
/// method-return error as [`err_method_return`] would and defer it keyed
/// on the host frame. The degenerate outcomes (`LocalJumpError` across a
/// thread barrier or a class body) stay in-flight and return non-zero for
/// the generic raise.
///
/// *expect* is the home method the compiled teardown will return from;
/// `err_method_return`'s walk stops early at a `define_method` body or a
/// promoted lambda, and such a target — possibly one of the very frames
/// the hop would pop — refuses the splice here instead.
///
pub(super) extern "C" fn defer_method_return_at(
    vm: &mut Executor,
    globals: &mut Globals,
    val: Value,
    host: Lfp,
    expect: Lfp,
) -> usize {
    err_method_return(vm, globals, val);
    if host_can_receive_splice(host)
        && matches!(
            vm.exception().map(|e| e.kind()),
            Some(MonorubyErrKind::MethodReturn(_, target)) if *target == expect
        )
    {
        vm.defer_unwind(host);
        0
    } else {
        1
    }
}

pub(super) extern "C" fn raise_err(vm: &mut Executor, err_val: Value) {
    match err_val.is_exception() {
        Some(ex) => {
            let mut err = MonorubyErr::new_from_exception(ex).with_original(err_val);
            // The raise that brought it here going on, not a new one: no
            // `:raise` of its own.
            err.raise_traced = true;
            vm.set_error(err)
        }
        // The `Raise` opcode only re-raises an in-flight exception object
        // stashed in `err_reg` by the exception dispatcher, so a
        // non-exception value here means an internal invariant was
        // violated (e.g. `err_reg` was clobbered before the re-raise).
        // Surface it as an uncatchable `FatalError` rather than panicking
        // across the `extern "C"` boundary, which would abort the process.
        None => vm.set_error(MonorubyErr::fatal(
            "raise: re-raised value is not an exception object (internal error)",
        )),
    }
}

pub(super) extern "C" fn to_a(
    vm: &mut Executor,
    globals: &mut Globals,
    src: Value,
) -> Option<Value> {
    // A splat of a value that is already an Array (including an Array
    // subclass) uses it directly — `#to_a` is NOT invoked (`a, b = *ary`
    // and `m(*ary)` must not call a user-defined `Array#to_a`). The
    // downstream array build makes the copy / normalizes to a plain Array.
    if src.is_array_ty() {
        return Some(src);
    }
    // A splat of `nil` yields an empty array without invoking any method
    // (`*nil` ⇒ `[]`; CRuby special-cases nil rather than calling `to_a`).
    if src.is_nil() {
        return Some(Value::array_empty());
    }
    // Like `#to_ary` destructuring above, CRuby gates the `#to_a` call on
    // `respond_to?(:to_a, true)` (a user may override it), not a raw
    // method-table lookup. An object without `#respond_to?` (a bare
    // `BasicObject`) falls back to the raw lookup — CRuby's
    // `rb_check_funcall` still calls a `to_a` defined on it.
    match vm.at_site(|vm| check_funcall_cached(vm, globals, src, IdentId::TO_A)) {
        Ok(Some(ary)) if ary.is_array_ty() => Some(ary),
        // `#to_a` returning nil is treated like a missing `#to_a`:
        // the splatted object is wrapped in a one-element array,
        // matching CRuby (`m(*o)` with `o.to_a == nil` -> `[o]`).
        Ok(None) => Some(Value::array1(src)),
        Ok(Some(ary)) if ary.is_nil() => Some(Value::array1(src)),
        Ok(Some(res)) => {
            vm.set_error(MonorubyErr::cant_convert_error_to_a(globals, src, res));
            None
        }
        Err(err) => {
            vm.set_error(err);
            None
        }
    }
}

pub extern "C" fn _dump_reg(reg: u64) {
    eprintln!("{:016x}", reg);
}

pub extern "C" fn _dump_stacktrace(vm: &mut Executor, globals: &mut Globals) {
    let mut cfp = vm.cfp();
    eprintln!("-----begin stacktrace");
    unsafe {
        for i in 0..16 {
            eprintln!("  [{}]: {:?} {:?}", i, cfp, cfp.lfp());
            let prev_cfp = cfp.prev();
            globals.dump_frame_info(cfp.lfp());
            if let Some(prev_cfp) = prev_cfp {
                cfp = prev_cfp;
            } else {
                break;
            }
        }
    }
    eprintln!("-----end stacktrace");
}

pub extern "C" fn _check_stack(vm: &mut Executor, globals: &mut Globals) -> bool {
    let mut invalid = false;
    let mut cfp = vm.cfp();
    unsafe {
        for _ in 0..16 {
            let prev_cfp = cfp.prev();
            if globals.check_frame_info(cfp.lfp()) {
                invalid = true;
            };
            if let Some(prev_cfp) = prev_cfp {
                cfp = prev_cfp;
            } else {
                break;
            }
        }
    }
    invalid
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn format_i64_matches_to_string() {
        let mut buf = [0u8; 20];
        for n in [
            0,
            1,
            -1,
            9,
            10,
            -10,
            42,
            -4611686018427387904,
            4611686018427387903,
            i64::MAX,
            i64::MIN,
        ] {
            assert_eq!(format_i64(&mut buf, n), n.to_string().as_bytes(), "{n}");
        }
    }

    fn send_cache_entry(cache: &GenericSendCache, class: u32) -> Option<GenericSendWay> {
        let way = cache.ways[GenericSendCache::index(cache.multiplier, class)];
        (way.class == class).then_some(way)
    }

    /// Classes that share an entry under the first multiplier are moved
    /// apart, wherever their ids are (#2997).
    #[test]
    fn generic_send_cache_spreads_its_classes() {
        // Ordinary classes, 2 apart; the classes 64 apart of ruby-lsp;
        // built-in classes, numbered consecutively, before ordinary ones.
        let sixteen = |start: u32| (0..16).map(|i| start + i * 2).collect::<Vec<_>>();
        let mut sets = vec![
            vec![3551, 3615, 424, 1301],
            vec![5, 6, 7, 8, 9, 10, 581, 583],
        ];
        sets.extend((0..64).map(|i| sixteen(500 + i)));
        for classes in sets {
            let mut cache = GenericSendCache::new(None);
            for round in 1..=3 {
                for &class in &classes {
                    cache.enter(class, 1, class + 1000);
                    assert_eq!(send_cache_entry(&cache, class).unwrap().hits, round);
                }
            }
            for &class in &classes {
                let way = send_cache_entry(&cache, class).unwrap();
                assert_eq!((way.version, way.fid), (1, class + 1000));
            }
            assert_eq!(cache.failures, 0);
        }
    }

    /// More classes than can be kept apart: the table gives up searching,
    /// and the last class entered always has its entry.
    #[test]
    fn generic_send_cache_gives_up_on_too_many_classes() {
        let mut cache = GenericSendCache::new(None);
        for _ in 0..3 {
            for class in (600..700).step_by(2) {
                cache.enter(class, 1, class);
                assert_eq!(send_cache_entry(&cache, class).unwrap().fid, class);
            }
        }
        assert_eq!(cache.failures, GENERIC_SEND_SPREAD_FAILURES);
        let multiplier = cache.multiplier;
        for class in 1000..1100 {
            cache.enter(class, 1, class);
        }
        assert_eq!(cache.multiplier, multiplier);
    }

    /// Entries of an older class version do not stand in the way of a
    /// multiplier, and take nobody's place in the new layout.
    #[test]
    fn generic_send_cache_spreads_among_stale_entries() {
        let mut cache = GenericSendCache::new(None);
        for class in (600..680).step_by(2) {
            cache.enter(class, 1, class);
        }
        cache.failures = 0;
        let live: Vec<u32> = (700..732).step_by(2).collect();
        for &class in &live {
            cache.enter(class, 2, class);
        }
        for &class in &live {
            let way = send_cache_entry(&cache, class).unwrap();
            assert_eq!((way.version, way.fid), (2, class));
        }
        for (i, way) in cache.ways.iter().enumerate() {
            assert!(way.class == 0 || GenericSendCache::index(cache.multiplier, way.class) == i);
        }
        assert_eq!(cache.failures, 0);
    }
}
