//! The interpreter instance: everything that used to be a
//! per-OS-thread `thread_local!` singleton, gathered into one struct.
//!
//! monoruby's runtime state has always been "one interpreter per OS
//! thread": the allocator, the JIT, the thread scheduler and a
//! handful of caches each lived in their own `thread_local!`, and the
//! test harness relied on that to run one interpreter per test thread.
//! One kernel thread per Ruby `Thread` breaks that
//! identification — several OS threads then share one interpreter — so
//! this module makes the identification explicit and *indirect*: the
//! state lives in a [`Vm`], and each OS thread carries only a pointer to
//! the `Vm` it serves ([`CURRENT`]).
//!
//! Nothing about ownership changes yet. The `Vm` is created lazily on
//! the first access from an OS thread that has none (exactly like the
//! `thread_local!`s it replaces), is owned by that thread, and is torn
//! down when the thread exits. The per-field accessors ([`VmField`])
//! keep the `KEY.with(|cell| ...)` shape of `std::thread::LocalKey`, so
//! the call sites read as they always did.
//!
//! What stays a genuine `thread_local!` is what is per *OS thread*
//! rather than per interpreter: the poll-word address `poll_flag` reads
//! from inside the global allocator, the GVL bookkeeping of the kernel
//! thread, and the recursion guards of `hash` / `inspect`.

use std::cell::{Cell, OnceCell, RefCell};
use std::collections::HashMap;

use crate::alloc::Allocator;
use crate::codegen::Codegen;
use crate::gvl::{Gvl, GvlThread};
use crate::scheduler::Scheduler;
use crate::{ClassId, IdentId, RValue};

/// One interpreter instance.
///
/// Fields whose construction is not `const` (or must run *after* the
/// `Vm` is reachable through [`CURRENT`], as `Codegen::new` does, since
/// it registers the poll word and reads the allocator's addresses) are
/// `OnceCell`s initialised on first use — the same laziness the
/// `thread_local!`s had.
pub(crate) struct Vm {
    /// The Global VM Lock, held by the thread that created this `Vm`
    /// (its handle is `main_thread`) until other kernel threads exist.
    gvl: Gvl,
    main_thread: GvlThread,
    /// The GC heap (`alloc::ALLOC`).
    alloc: OnceCell<RefCell<Allocator<RValue>>>,
    /// `GC.start` asked for a Major collection at the next safepoint.
    gc_force_major: Cell<bool>,
    /// The VM-tier and JIT code generator (`codegen::CODEGEN`). Dropped
    /// first: its `Drop` detaches the poll word from the registries.
    codegen: OnceCell<RefCell<Codegen>>,
    /// The thread registry (`scheduler::SCHEDULER`).
    scheduler: OnceCell<RefCell<Scheduler>>,
    /// The preempt timer's state (`preempt::STATE`).
    preempt: OnceCell<RefCell<crate::preempt::State>>,
    /// Every live `ObjectSpace::WeakMap`, as raw cells (not roots).
    weakmaps: RefCell<Vec<*mut RValue>>,
    /// VM-specific state for process strings (registered receivers and C buffers).
    string_state: RefCell<crate::rvalue::fstring::Local>,
    /// See [`PROBE_MEMOS`].
    probe_memos: RefCell<Vec<Box<[u64; 2]>>>,
    /// `JSON::Ext::Generator::State` / `JSON::Fragment`, once loaded.
    json_state_class: Cell<Option<ClassId>>,
    json_fragment_class: Cell<Option<ClassId>>,
    /// See [`FIDDLE_HANDLE_CLASSES`].
    fiddle_handle_classes: Cell<Option<(ClassId, ClassId)>>,
    /// The constant-epoch tables (`globals::const_epoch`).
    const_epoch_wildcard: Cell<u64>,
    const_epoch_names: OnceCell<RefCell<HashMap<IdentId, u64>>>,
    /// The global `Regexp.timeout`, in nanoseconds (0 = unset).
    regexp_global_timeout: Cell<u64>,
    /// The encoding a regexp source quoted in an error message is
    /// measured against (`rb_enc_reg_error_desc`'s `resenc`): `None`
    /// for UTF-8. A mirror of `Store::inspect_escape`, which the regexp
    /// compiler, handed no `Store`, cannot read.
    regexp_message_resenc: Cell<Option<crate::value::Encoding>>,
    /// File descriptors owned by a live autoclosing `FileDescriptor`
    /// (`rvalue::io::OWNED_FDS`).
    owned_fds: RefCell<crate::HashSet<i32>>,
    /// The per-(class, ivar) type states (`ivar_ty::IVAR_TYS`).
    ivar_tys: RefCell<crate::ivar_ty::IvarTyTable>,
    /// The `is_a?` answers compiled units assumed (`ancestry::ANCESTRY`).
    ancestry: RefCell<crate::ancestry::AncestryTable>,
    /// Where `codegen` keeps the VM's class-version word; null until
    /// `codegen` exists. See [`class_version`].
    class_version_word: Cell<*const u32>,
    /// Whether branch coverage is set up (`coverage::branch_markers`),
    /// for the parser, which is handed no `Store`.
    branch_markers: Cell<bool>,
    /// Whether a Ruby thread other than the running one is alive: what
    /// the registry's list and its current thread say, kept by
    /// `Scheduler::sync_others` at every change of either, so that
    /// asking (every IO operation does) is one load.
    other_threads: Cell<bool>,
}

impl Vm {
    /// Only `const`-constructible state; everything else is lazy. Must
    /// not touch [`CURRENT`]: it is called before the `Vm` is installed.
    fn new() -> Self {
        let (gvl, main_thread) = Gvl::new();
        Self {
            gvl,
            main_thread,
            alloc: OnceCell::new(),
            gc_force_major: Cell::new(false),
            codegen: OnceCell::new(),
            scheduler: OnceCell::new(),
            preempt: OnceCell::new(),
            weakmaps: RefCell::new(Vec::new()),
            string_state: Default::default(),
            probe_memos: RefCell::new(Vec::new()),
            json_state_class: Cell::new(None),
            json_fragment_class: Cell::new(None),
            fiddle_handle_classes: Cell::new(None),
            const_epoch_wildcard: Cell::new(0),
            const_epoch_names: OnceCell::new(),
            regexp_global_timeout: Cell::new(0),
            regexp_message_resenc: Cell::new(None),
            owned_fds: RefCell::new(crate::HashSet::default()),
            ivar_tys: RefCell::new(Default::default()),
            ancestry: RefCell::new(Default::default()),
            class_version_word: Cell::new(std::ptr::null()),
            branch_markers: Cell::new(false),
            other_threads: Cell::new(false),
        }
    }
}

#[cfg(test)]
static DROPPED: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);

impl Vm {
    /// The Global VM Lock and the creating thread's handle on it.
    pub(crate) fn gvl(&self) -> (&Gvl, &GvlThread) {
        (&self.gvl, &self.main_thread)
    }
}

impl Drop for Vm {
    fn drop(&mut self) {
        crate::id_table::remove_vm(self);
        crate::value::rvalue::fstring::remove_vm(self);
        #[cfg(test)]
        DROPPED.fetch_add(1, std::sync::atomic::Ordering::SeqCst);
        // The preempt timer (another OS thread) writes into the poll
        // word inside `codegen`'s JIT memory. `Codegen::drop` detaches
        // it through `preempt::codegen_dropped`, which reaches the timer
        // state through `CURRENT` — already cleared by the time the
        // fields drop — so detach here, with the state in hand, before
        // `codegen` (the first field) is freed.
        if let Some(st) = self.preempt.get() {
            crate::preempt::detach(&st.borrow());
        }
    }
}

thread_local! {
    /// The `Vm` this OS thread serves; null until the first access.
    /// A `const` `Cell` (no destructor, no allocation) so the lookup is
    /// a plain TLS load.
    static CURRENT: Cell<*const Vm> = const { Cell::new(std::ptr::null()) };

    /// Ownership of the `Vm` this thread created. Its destructor tears
    /// the `Vm` down at thread exit — after clearing `CURRENT`, so the
    /// teardown never observes a half-dropped instance through it.
    static OWNER: Cell<Option<VmOwner>> = const { Cell::new(None) };
}

struct VmOwner(*mut Vm);

impl Drop for VmOwner {
    fn drop(&mut self) {
        CURRENT.with(|c| c.set(std::ptr::null()));
        // SAFETY: the pointer came from `Box::into_raw` in `vm()`, is
        // owned by this thread alone, and nothing reaches it any more:
        // `CURRENT` no longer points at it.
        drop(unsafe { Box::from_raw(self.0) });
    }
}

/// This OS thread's interpreter, created on first use.
#[inline]
pub(crate) fn vm() -> &'static Vm {
    let p = CURRENT.with(|c| c.get());
    if p.is_null() {
        return create();
    }
    // SAFETY: non-null only between `create` and `VmOwner::drop`, which
    // clears it before freeing the `Vm`. Handing out `'static` mirrors
    // what `LocalKey::with` gives its closure for the thread's lifetime;
    // no reference escapes a `VmField::with` closure, and the `Vm` is
    // never dropped while this thread runs.
    unsafe { &*p }
}

/// Serve an interpreter another OS thread owns: the kernel thread of a
/// Ruby `Thread`. The thread must have no interpreter
/// of its own, and must call [`unadopt`] before it exits (the owner
/// tears the `Vm` down, and only after every adopter is gone).
pub(crate) fn adopt(vm: &Vm) {
    CURRENT.with(|c| {
        assert!(c.get().is_null(), "this OS thread already serves a Vm");
        c.set(vm as *const Vm);
    });
}

/// Undo [`adopt`].
pub(crate) fn unadopt() {
    let _ = CURRENT.try_with(|c| c.set(std::ptr::null()));
}

/// Like [`vm`], but `None` when this thread has no interpreter yet or
/// is tearing it down (the `try_with` of a `LocalKey`).
#[inline]
pub(crate) fn vm_try() -> Option<&'static Vm> {
    let p = CURRENT.try_with(|c| c.get()).unwrap_or(std::ptr::null());
    // SAFETY: as in `vm`.
    (!p.is_null()).then(|| unsafe { &*p })
}

#[cold]
fn create() -> &'static Vm {
    let p = Box::into_raw(Box::new(Vm::new()));
    CURRENT.with(|c| c.set(p));
    // During TLS teardown `OWNER` may already be gone; the `Vm` then
    // leaks, which is what an unreachable `thread_local!` did too.
    let _ = OWNER.try_with(|o| o.set(Some(VmOwner(p))));
    // SAFETY: freshly allocated, now owned by this thread (see `vm`).
    unsafe { &*p }
}

/// See `Vm::other_threads`.
#[inline]
pub(crate) fn other_threads() -> &'static Cell<bool> {
    &vm().other_threads
}

/// What a [`VmField`] names: a field of [`Vm`], as a *type*.
///
/// The projection is an associated function, not a function pointer kept
/// in the static, so `VmField::with` is monomorphized per field and the
/// projection is an `#[inline(always)]` function that every code unit
/// using the field has its own copy of.
///
/// With a pointer in the static, the projection's body existed in this
/// module's code unit alone. Elsewhere the call through the pointer
/// became a direct one only once ThinLTO had imported the static's
/// initializer, and by then nothing imported the body, because function
/// import follows the call graph and this edge was not in it. Whether a
/// hot caller sat in a unit that had the body depended on how the crate
/// was partitioned, so the getters of `CODEGEN` and `ALLOC` were inlined
/// in one build and calls in the next, with unrelated edits (#3312).
pub(crate) trait Field: 'static {
    type T: 'static;
    fn project(vm: &Vm) -> &Self::T;
}

/// A field of the current thread's [`Vm`], with the `with` / `try_with`
/// surface of a `std::thread::LocalKey` so the former `thread_local!`
/// singletons keep their call sites.
pub(crate) struct VmField<K: Field>(std::marker::PhantomData<fn() -> K>);

impl<K: Field> VmField<K> {
    #[coverage(off)] // runs at compile time only, in the statics `vm_field!` makes
    pub(crate) const fn new() -> Self {
        Self(std::marker::PhantomData)
    }

    #[inline(always)]
    pub(crate) fn with<R>(&'static self, f: impl FnOnce(&K::T) -> R) -> R {
        f(K::project(vm()))
    }

    /// `None` when this thread has no interpreter (or is tearing it
    /// down) — a `LocalKey::try_with` that failed.
    #[inline(always)]
    pub(crate) fn try_with<R>(&'static self, f: impl FnOnce(&K::T) -> R) -> Option<R> {
        vm_try().map(|vm| f(K::project(vm)))
    }
}

impl<T: 'static, K: Field<T = RefCell<T>>> VmField<K> {
    #[inline]
    pub(crate) fn with_borrow<R>(&'static self, f: impl FnOnce(&T) -> R) -> R {
        self.with(|c| f(&c.borrow()))
    }

    #[inline]
    pub(crate) fn with_borrow_mut<R>(&'static self, f: impl FnOnce(&mut T) -> R) -> R {
        self.with(|c| f(&mut c.borrow_mut()))
    }
}

impl<T: Copy + 'static, K: Field<T = Cell<T>>> VmField<K> {
    #[inline]
    pub(crate) fn get(&'static self) -> T {
        self.with(|c| c.get())
    }

    #[inline]
    pub(crate) fn set(&'static self, v: T) {
        self.with(|c| c.set(v))
    }
}

/// Declares a field's static:
///
/// ```ignore
/// vm_field! {
///     static NAME(Key): Type = |vm| projection;
/// }
/// ```
///
/// makes `Key`, the field as a type, and `static NAME: VmField<Key>`.
macro_rules! vm_field {
    ($(#[$attr:meta])* static $name:ident($key:ident): $ty:ty = |$vm:ident| $get:expr;) => {
        pub(crate) struct $key;
        impl $crate::vm::Field for $key {
            type T = $ty;
            #[inline(always)]
            fn project($vm: &$crate::vm::Vm) -> &$ty {
                $get
            }
        }
        $(#[$attr])*
        pub(crate) static $name: $crate::vm::VmField<$key> = $crate::vm::VmField::new();
    };
}
pub(crate) use vm_field;

// The fields, as the statics their modules export. Each getter is a
// plain field projection (or a `get_or_init` for the lazy ones).

vm_field! {
    static ALLOC(AllocField): RefCell<Allocator<RValue>> =
        |vm| vm.alloc.get_or_init(|| RefCell::new(Allocator::new()));
}

vm_field! {
    static GC_FORCE_MAJOR(GcForceMajorField): Cell<bool> = |vm| &vm.gc_force_major;
}

vm_field! {
    static CODEGEN(CodegenField): RefCell<Codegen> = |vm| {
        vm.codegen.get_or_init(|| {
            let codegen = Codegen::new();
            vm.class_version_word.set(codegen.class_version_word());
            RefCell::new(codegen)
        })
    };
}

/// The VM's class version: `Codegen::class_version`, without the
/// `RefCell` borrow.
///
/// The version-stamped memos (`Store::hash_method`,
/// `Store::to_s_all_builtin`, …) read it on every use, and several of
/// them sit on paths that are a few dozen instructions long — a string
/// interpolation, a Hash lookup — where the borrow was most of what the
/// memo cost.
#[inline]
pub(crate) fn class_version() -> u32 {
    let word = vm().class_version_word.get();
    if word.is_null() {
        return CODEGEN.with(|codegen| codegen.borrow().class_version());
    }
    // SAFETY: the word lives in the JIT memory `codegen` owns, at an
    // address that never moves, and `codegen` is dropped only with the
    // `Vm` itself. It is written under the GVL, like every other use of
    // `codegen`.
    unsafe { *word }
}

vm_field! {
    static SCHEDULER(SchedulerField): RefCell<Scheduler> =
        |vm| vm.scheduler.get_or_init(|| RefCell::new(Scheduler::new()));
}

vm_field! {
    static PREEMPT_STATE(PreemptStateField): RefCell<crate::preempt::State> =
        |vm| vm.preempt.get_or_init(|| RefCell::new(crate::preempt::State::new()));
}

vm_field! {
    static WEAKMAPS(WeakmapsField): RefCell<Vec<*mut RValue>> = |vm| &vm.weakmaps;
}

vm_field! {
    static STRING_STATE(StringStateField): RefCell<crate::rvalue::fstring::Local> =
        |vm| &vm.string_state;
}

vm_field! {
    /// The JIT hash-probe key memos (see `gen_hash_probe`): addresses of the
    /// per-site `last_key` words, zeroed at every collection so a dead key's
    /// recycled address can never alias a later hit.
    static PROBE_MEMOS(ProbeMemosField): RefCell<Vec<Box<[u64; 2]>>> = |vm| &vm.probe_memos;
}

/// Allocate one probe-memo word pair `(last_key, last_digest)` and
/// return its address, to be baked into the emitting probe. The Vm owns
/// the box, so the pair lives exactly as long as the code that points
/// at it.
pub(crate) fn alloc_probe_memo() -> usize {
    PROBE_MEMOS.with(|v| {
        let mut v = v.borrow_mut();
        v.push(Box::new([0, 0]));
        v.last().unwrap().as_ptr() as usize
    })
}

/// Zero every registered probe-memo key word — the GC's part of the memo
/// protocol (`Root::clear_weak_refs`): a memo hit is an *identity* match,
/// so a key that did not survive this collection must not leave its
/// address behind for a future String to alias. Zero never matches (a
/// `Value` is `NonZeroU64`), and the digest word needs no clearing — it
/// is unreachable without a key match.
pub(crate) fn zero_probe_memos() {
    PROBE_MEMOS.with(|v| {
        for pair in v.borrow_mut().iter_mut() {
            pair[0] = 0;
        }
    });
}

vm_field! {
    static BRANCH_MARKERS(BranchMarkersField): Cell<bool> = |vm| &vm.branch_markers;
}

vm_field! {
    static JSON_STATE_CLASS(JsonStateClassField): Cell<Option<ClassId>> = |vm| &vm.json_state_class;
}

vm_field! {
    static JSON_FRAGMENT_CLASS(JsonFragmentClassField): Cell<Option<ClassId>> =
        |vm| &vm.json_fragment_class;
}

vm_field! {
    /// `Fiddle::ClosureHandle` and `Fiddle::BlockHandle`, once `fiddle` is
    /// loaded (`Kernel.__fiddle_setup`).
    static FIDDLE_HANDLE_CLASSES(FiddleHandleClassesField): Cell<Option<(ClassId, ClassId)>> =
        |vm| &vm.fiddle_handle_classes;
}

vm_field! {
    static CONST_EPOCH_WILDCARD(ConstEpochWildcardField): Cell<u64> = |vm| &vm.const_epoch_wildcard;
}

vm_field! {
    static CONST_EPOCH_NAMES(ConstEpochNamesField): RefCell<HashMap<IdentId, u64>> =
        |vm| vm.const_epoch_names.get_or_init(|| RefCell::new(HashMap::new()));
}

vm_field! {
    static REGEXP_GLOBAL_TIMEOUT(RegexpGlobalTimeoutField): Cell<u64> =
        |vm| &vm.regexp_global_timeout;
}

vm_field! {
    static REGEXP_MESSAGE_RESENC(RegexpMessageResencField): Cell<Option<crate::value::Encoding>> =
        |vm| &vm.regexp_message_resenc;
}

vm_field! {
    static OWNED_FDS(OwnedFdsField): RefCell<crate::HashSet<i32>> = |vm| &vm.owned_fds;
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Each OS thread gets its own `Vm`, and a field's address is stable
    /// for the thread's lifetime (code generation bakes some of them in).
    #[test]
    fn one_vm_per_os_thread_with_stable_fields() {
        let here = REGEXP_GLOBAL_TIMEOUT.with(|c| c.as_ptr() as usize);
        assert_eq!(here, REGEXP_GLOBAL_TIMEOUT.with(|c| c.as_ptr() as usize));
        let there = std::thread::spawn(|| REGEXP_GLOBAL_TIMEOUT.with(|c| c.as_ptr() as usize))
            .join()
            .unwrap();
        assert_ne!(here, there);
        assert!(vm_try().is_some());
    }

    /// A thread's `Vm` — and with it the heap's 2 GB reservation and the
    /// JIT memory — is torn down when the thread exits, as the
    /// `thread_local!`s it replaced were.
    #[test]
    fn the_vm_is_dropped_when_its_thread_exits() {
        use std::sync::atomic::Ordering;
        let before = DROPPED.load(Ordering::SeqCst);
        std::thread::spawn(|| {
            ALLOC.with(|a| assert!(a.try_borrow().is_ok()));
            CODEGEN.with(|c| assert!(c.try_borrow().is_ok()));
        })
        .join()
        .unwrap();
        // `>`: other tests' threads drop their own `Vm`s concurrently.
        assert!(DROPPED.load(Ordering::SeqCst) > before);
    }
}

/// Field projection for [`crate::ivar_ty::IVAR_TYS`].
#[inline(always)]
pub(crate) fn ivar_tys(vm: &Vm) -> &RefCell<crate::ivar_ty::IvarTyTable> {
    &vm.ivar_tys
}

/// Field projection for [`crate::ancestry::ANCESTRY`].
#[inline(always)]
pub(crate) fn ancestry(vm: &Vm) -> &RefCell<crate::ancestry::AncestryTable> {
    &vm.ancestry
}
