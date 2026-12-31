use crate::ast::{BlockInfo, Loc, Node, ParamKind, SourceInfoRef};
use std::io::Read;
use std::os::unix::ffi::OsStrExt;
use std::path::PathBuf;
use std::sync::atomic::AtomicU8;

use super::*;

mod dump;
mod error;
mod finalizer;
mod gvar;
pub(crate) mod method;
mod object_id;
pub(crate) mod prng;
mod require;
mod store;
#[cfg(any(feature = "deopt", feature = "profile"))]
pub(crate) use dump::log_deoptimize;
pub(crate) use finalizer::FinalizerTable;
pub(crate) use method::{BuiltinSig, builtin, builtin_sig};
use object_id::ObjectIdTable;
pub use error::*;

/// The class-variable resolution state (CRuby's `global_cvar_state`).
///
/// A `LoadCvar` / `StoreCvar` site caches the class its `@@name` resolved
/// to, tagged with this word, and trusts that class while the word stands
/// (`Executor::find_class_variable_cached`). It moves on anything that can
/// change where a name resolves from a given scope: a class variable
/// created or removed in an existing class (`ClassInfo::set_cvar` /
/// `remove_cvar`), a change to an existing ancestry (include / prepend
/// and their propagation), and a body's lexical scope changing
/// (`ISeqInfo::set_lexical_context`), which is what the site's starting
/// class is read from.
///
/// A class that is being made (`Class.new`, `dup` / `clone`, a singleton
/// class, its first superclass) moves nothing: no scope can have resolved
/// a name through a class that did not exist yet.
///
/// One word for the process rather than one per interpreter: a test
/// process runs several, and a move in one only costs the others a slow
/// lookup. Within one interpreter the GVL orders every move before the
/// reads that must see it.
/// `RUBY_RELEASE_DATE` of the CRuby release the vendored stdlib is pinned
/// to (`vendor/ruby-stdlib/.ruby-release-date`, next to `.ruby-version`).
const RUBY_RELEASE_DATE: &str = include_str!("../vendor/ruby-stdlib/.ruby-release-date");

static CVAR_STATE: std::sync::atomic::AtomicU32 = std::sync::atomic::AtomicU32::new(1);

pub(crate) fn cvar_state() -> u32 {
    CVAR_STATE.load(std::sync::atomic::Ordering::Relaxed)
}

pub(crate) fn cvar_state_inc() {
    let prev = CVAR_STATE.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    // 0 is the empty cache word's tag: step over it.
    if prev == u32::MAX {
        CVAR_STATE.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
    }
}
pub use gvar::*;
use prng::*;
pub(crate) use require::{RequireLoad, foreign_extension_error, lexically_normalize, stub_dirs};
pub use require::{load_file, read_source_file};
pub use store::*;

pub static WARNING: std::sync::LazyLock<AtomicU8> = std::sync::LazyLock::new(|| AtomicU8::new(0u8));

/// The `Warning[]` categories (CRuby's `rb_warning_category_t`).
///
/// Each is one bit of [`Globals::warning_categories`]. The runtime reads
/// the bit directly (`rb_warning_category_enabled_p` does the same in
/// CRuby — it never calls the Ruby-level `Warning.[]`), so a
/// deprecation check on a hot path such as chilled-string mutation is a
/// load and a mask, not a method dispatch.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[repr(u8)]
pub enum WarningCategory {
    Deprecated = 1,
    Experimental = 2,
    Performance = 4,
    StrictUnusedBlock = 8,
}

impl WarningCategory {
    /// Every category, in `Warning.categories` order.
    pub const ALL: [WarningCategory; 4] = [
        WarningCategory::Deprecated,
        WarningCategory::Experimental,
        WarningCategory::Performance,
        WarningCategory::StrictUnusedBlock,
    ];

    /// The categories that are on at startup (CRuby: only `experimental`).
    pub const DEFAULT: u8 = WarningCategory::Experimental as u8;

    pub fn name(self) -> &'static str {
        match self {
            WarningCategory::Deprecated => "deprecated",
            WarningCategory::Experimental => "experimental",
            WarningCategory::Performance => "performance",
            WarningCategory::StrictUnusedBlock => "strict_unused_block",
        }
    }

    pub fn from_name(name: &str) -> Option<WarningCategory> {
        WarningCategory::ALL.into_iter().find(|c| c.name() == name)
    }
}

/// `--backtrace-limit=N` (-1 = unlimited). Read by the uncaught-error
/// reporter and `Exception#full_message`.
static BACKTRACE_LIMIT: std::sync::atomic::AtomicI64 = std::sync::atomic::AtomicI64::new(-1);

/// The `--backtrace-limit` value, if one was given on the command line.
pub(crate) fn backtrace_limit() -> Option<usize> {
    match BACKTRACE_LIMIT.load(std::sync::atomic::Ordering::Relaxed) {
        n if n >= 0 => Some(n as usize),
        _ => None,
    }
}

/// Absolute path to this build's installed library tree
/// (`~/.monoruby/v<version>`), baked in by `build.rs` as
/// `MONORUBY_INSTALL_ROOT`. It contains `lib/` (vendored stdlib + stubs),
/// `builtins/` (Ruby files loaded at startup), and `stub/` (the pinned
/// C-extension replacement root). Namespacing by version keeps concurrent
/// builds and multiple checkouts from clobbering one shared tree. The
/// host-derived runtime caches (`library_path` / `gem_path`) live at the
/// top-level `~/.monoruby/` instead, since they are version-independent.
///
/// The baked path embeds the *build* machine's `$HOME`, so a prebuilt
/// binary running under a different home (distributed release binaries,
/// containers) would point at a tree that doesn't exist there. Two things
/// answer that, in order:
///
/// 1. `MONORUBY_INSTALL_ROOT` in the *runtime* environment, which
///    overrides everything: point it at wherever the matching tree was
///    extracted.
/// 2. A tree shipped *with* the binary — `<dir of the executable>/..`
///    when that holds a `builtins/` directory, the layout `bin/dist`
///    writes (`bin/monoruby` beside `builtins/`, `lib/`, `stub/` and
///    `ext/`). A release archive unpacked anywhere therefore works with
///    no environment at all, and since the extensions are looked for in
///    this root's `ext/` (`ext::search_dirs`) they come along with it.
///
/// The `builtins/` marker is what keeps a development build out of this
/// path: there the executable's parent is `target/`, which has no such
/// directory, so the baked root stays in force.
///
/// The answer is **canonical** (symlinks resolved) and computed once per
/// process. A loaded file is known by its canonical directory — `require`
/// resolves the `$LOAD_PATH` entry (`Globals::probe`), `require_relative`
/// the requiring file — and several places ask whether such a path lies
/// under this tree (`is_builtins_path` first of all: it decides which
/// frames are the interpreter's own). With the root left as written, a
/// `MONORUBY_INSTALL_ROOT` naming a symlink, or a root baked under a
/// `$HOME` reached through one (`/tmp` on macOS, a symlinked `/home`),
/// made every one of those answers "no". A root that cannot be resolved
/// (it does not exist) is used as written.
pub(crate) fn install_root() -> &'static std::path::Path {
    &install_tree().root
}

/// `<install root>/builtins`, canonical: the Ruby files loaded at startup.
pub(crate) fn builtins_dir() -> &'static std::path::Path {
    &install_tree().builtins
}

/// `<install root>/lib`, canonical: the vendored stdlib. This is the
/// directory its features are recorded under, which is not
/// `install_root().join("lib")` when `lib` is itself a symlink (as in a
/// tree assembled from links) — `$LOAD_PATH` keeps that spelling.
pub(crate) fn lib_dir() -> &'static std::path::Path {
    &install_tree().lib
}

/// `<install root>/stub`, canonical: the stand-ins pinned ahead of
/// `$LOAD_PATH`.
pub(crate) fn stub_dir() -> &'static std::path::Path {
    &install_tree().stub
}

/// Whether *path* (canonical, as a loaded file's is) is one of monoruby's
/// own Ruby files: anything under the install root, or under the
/// directory one of its three Ruby trees resolves to.
pub(crate) fn is_install_tree_path(path: &std::path::Path) -> bool {
    let tree = install_tree();
    [&tree.root, &tree.builtins, &tree.lib, &tree.stub]
        .into_iter()
        .any(|dir| path.starts_with(dir))
}

/// Whether *path* (canonical) is a file of the Ruby trees that stand in
/// for CRuby's C: `builtins/` (core classes, `RbConfig`, the preludes)
/// and `stub/` (the stand-ins for C extensions, pinned ahead of
/// `$LOAD_PATH`). `--enable-frozen-string-literal` passes these by, as
/// it passes by CRuby's C and its prelude, which is compiled when CRuby
/// is built (#2384). The vendored stdlib under `lib/` is CRuby's own
/// Ruby, which the flag reaches on CRuby too.
pub(crate) fn is_core_stand_in_path(path: &std::path::Path) -> bool {
    let tree = install_tree();
    path.starts_with(&tree.builtins) || path.starts_with(&tree.stub)
}

/// The install root and the three Ruby trees in it, each canonical.
struct InstallTree {
    root: PathBuf,
    builtins: PathBuf,
    lib: PathBuf,
    stub: PathBuf,
}

fn install_tree() -> &'static InstallTree {
    static TREE: std::sync::OnceLock<InstallTree> = std::sync::OnceLock::new();
    TREE.get_or_init(|| {
        let canonical = |path: PathBuf| std::fs::canonicalize(&path).unwrap_or(path);
        let root = canonical(install_root_as_written());
        InstallTree {
            builtins: canonical(root.join("builtins")),
            lib: canonical(root.join("lib")),
            stub: canonical(root.join("stub")),
            root,
        }
    })
}

/// The install root exactly as the environment, the executable's location
/// or the build spelled it.
fn install_root_as_written() -> PathBuf {
    if let Some(root) = std::env::var_os("MONORUBY_INSTALL_ROOT")
        && !root.is_empty()
    {
        return PathBuf::from(root);
    }
    if let Some(root) = shipped_install_root() {
        return root;
    }
    PathBuf::from(env!("MONORUBY_INSTALL_ROOT"))
}

/// The install root shipped alongside the running executable, if any:
/// `<dir of the executable>/..`, and only when it looks like one.
fn shipped_install_root() -> Option<PathBuf> {
    let exe = std::env::current_exe().ok()?;
    let root = exe.parent()?.parent()?;
    root.join("builtins").is_dir().then(|| root.to_path_buf())
}

/// The target platform selected by build.rs for Ruby, the arch-specific
/// load path and the C extension header.
pub(crate) fn ruby_platform() -> &'static str {
    env!("MONORUBY_RUBY_PLATFORM")
}

/// Inline generator for an ordinary builtin.
///
/// # The caller's obligation
///
/// Firing a generator at all asserts that **whatever class the receiver turns
/// out to have at run time, it resolves this call site's name to the method
/// this generator implements**. That is the caller's to guarantee, and it does
/// not depend on the parameter below: a class-set guard admits only classes it
/// re-resolved to this method, and a dispatch arm is entered only by classes
/// grouped under this target.
///
/// # What the parameter adds
///
/// `Some(class)` says the receiver's class is additionally *statically known*
/// to be exactly `class`, so the generator may emit code specialized to it.
///
/// `None` says only that the site could not name it — a dispatch arm covering
/// several classes, or the class-set guard. The resolution guarantee above
/// still holds; what is missing is which class it is. A generator whose
/// emitted code depends on that must decline (`return false`); one that reads
/// only the receiver's Value representation (`nil?`, `frozen?`, `__id__`,
/// `object_id`) ignores the parameter and keeps firing.
///
/// Keeping the receiver and argument classes on the same footing is what lets
/// one generator shape serve both, so there is no separate
/// "class-independent" registration to pick between — and no way to register
/// a generator under the wrong one.
pub(crate) type InlineGen = dyn Fn(
    &mut jitgen::AbstractState,
    &mut jitgen::asmir::AsmIr,
    &crate::jitgen::JitContext,
    &Store,
    CallSiteId,
    Option<CachedClass>,
    Option<CachedClass>,
) -> bool;

/// Binary-operator inline generator: the JIT-inline implementation of a
/// numeric binary operator / comparison (`Integer#+`, `Float#<`, …),
/// registered per method and fired from two contexts:
///
/// - **direct-fire** from the binop/cmp bytecode dispatchers
///   (`fire_binary_inline`), guard-free under the basic-op license
///   (`bop_deps` + eviction on redefinition) — the hot path;
/// - the ordinary `compile_method_call` inline switch for explicit sends
///   (`1.+(2)`), where the class-version and receiver guards were already
///   emitted.
///
/// The generator receives the receiver (lhs) class the site resolved on and
/// the argument (rhs) class when known. It emits operand guards itself only
/// for operands not already proven (`gp_ensure` / float-load discipline), so
/// both firing contexts get exactly the guards they need and no more. A
/// comparison whose result only the following conditional branch reads may
/// leave it in the condition flags (`JitContext::wants_cond_flags`).
pub(crate) type InlineGenBinary = dyn Fn(
    &mut jitgen::AbstractState,
    &mut jitgen::asmir::AsmIr,
    &crate::jitgen::JitContext,
    &Store,
    CallSiteId,
    CachedClass,
    Option<CachedClass>,
) -> jitgen::BinaryInlineOutcome;

/// Unary-operator inline generator: the JIT-inline implementation of a
/// numeric unary operator (`Integer#-@`, `Float#-@`, `Integer#~`,
/// `Numeric#+@`), the unary mirror of [`InlineGenBinary`]. Fired guard-free
/// from the `UnOp` dispatcher (`fire_unary_inline`) under the basic-op
/// license, and from `compile_method_call` for explicit sends (`1.-@`).
///
/// There is no firing mode: a unary op has no fused compare-and-branch
/// form. The receiver class is passed because several of these methods are
/// registered on a shared ancestor (`Numeric#+@` serves Integer, Float,
/// Rational and Complex), so the generator must decline for the receivers
/// its emitted code does not cover.
pub(crate) type InlineGenUnary = dyn Fn(
    &mut jitgen::AbstractState,
    &mut jitgen::asmir::AsmIr,
    &crate::jitgen::JitContext,
    &Store,
    CallSiteId,
    CachedClass,
) -> bool;

/// Universal inline generator that always declines to inline (returns
/// `false`), so the call site falls back to a normal method call. Used on
/// aarch64 for builtins whose hand-written inline asm has not been ported yet:
/// registration goes through the same path on both arches, but un-ported
/// generators register this instead of arch-specific codegen (see the
/// `inline_gen!` macro). x86 never uses it.
#[allow(dead_code)] // aarch64-only; dead on x86.
pub(crate) fn noinline_gen(
    _: &mut jitgen::AbstractState,
    _: &mut jitgen::asmir::AsmIr,
    _: &crate::jitgen::JitContext,
    _: &Store,
    _: CallSiteId,
    _: ClassId,
    _: Option<ClassId>,
) -> bool {
    false
}

pub(crate) const GLOBALS_FUNCINFO: usize =
    std::mem::offset_of!(Globals, store.functions.info) + MONOVEC_PTR;

/// Offset (from `&Globals`) of the data pointer of the class-object mirror
/// (`ClassInfoTable::objects`): `*const Option<Module>` indexed by
/// `ClassId`, read by the JIT's inline `Module#===` superclass walk.
pub(crate) const GLOBALS_CLASS_OBJECTS: usize =
    std::mem::offset_of!(Globals, store.classes.objects) + MONOVEC_PTR;

/// Offset (from `&Globals`) of the data pointer of the class displays
/// (`ClassInfoTable::displays`): one pointer per `ClassId` to `[len, c_0,
/// ..]`, read by the JIT's inline `Module#===` for a class target.
pub(crate) const GLOBALS_CLASS_DISPLAYS: usize =
    std::mem::offset_of!(Globals, store.classes.displays) + MONOVEC_PTR;
/// Offset (from `&Globals`) of the data pointer of the table of
/// [`NativeTargets`] (`ClassInfoTable::native_targets`), one 8-byte word per
/// `ClassId`.
pub(crate) const GLOBALS_NATIVE_TARGETS: usize =
    std::mem::offset_of!(Globals, store.classes.native_targets) + MONOVEC_PTR;
/// Offset of the first class id in a class display (after its length).
pub(crate) const CLASS_DISPLAY_IDS: usize = 4;

/// Offset (from `&Globals`) of `TraceHooks::events`, the union of the
/// `TracePoint` events hooks ask for: compiled code tests the bit of
/// `:fiber_switch` there when an inlined `Fiber.yield` returns.
pub(crate) const GLOBALS_TRACE_EVENTS: usize = std::mem::offset_of!(Globals, trace.events);

/// Offset (from `&Globals`) of `Store::proc_call_redefined`, the byte
/// compiled code tests before it runs `blk.call(..)` as a `yield`.
pub(crate) const GLOBALS_PROC_CALL_REDEFINED: usize =
    std::mem::offset_of!(Globals, store.proc_call_redefined);

/// Internal gvar name used by bytecodegen to save/restore `$!`
/// (`Executor::errinfo`). `$!` itself is read-only from Ruby, so the
/// generated save/restore code writes through this hooked entry instead.
///
/// The name has no `$`, which is what keeps it internal, as it does the
/// parser's per-site state variables (`/end_block_N`,
/// `/regexp_once_N`): everything that takes a global variable's name
/// from a program — the parser, `trace_var` / `untrace_var`
/// (`gvar_trace_name`), the C API's `rb_gv_get` / `rb_gv_set` /
/// `rb_define_*_variable`, the extension ABI (`extension_gvar_name`) —
/// requires or prepends one, and `global_variables` lists only `$` names
/// (`GvarTable::names`). It used to be `$(errinfo)`, which no source
/// could spell but `trace_var` and `rb_gv_set` could reach, and which
/// `global_variables` listed.
pub(crate) const ERRINFO_INTERNAL_GVAR: &str = "/errinfo";

#[derive(Clone, Debug)]
pub(crate) struct ExternalContext {
    scope: Vec<(
        indexmap::IndexMap<IdentId, bytecodegen::BcLocal>,
        Option<IdentId>,
    )>,
    /// Some frame in this chain was defined with `...`. The anonymous
    /// rest and keyword rest leave locals behind (`*` / `**`) and so
    /// can be found in `scope`, but `...` leaves two *unnamed* slots,
    /// so nothing in `scope` records it. `eval` needs it to tell prism
    /// the enclosing method forwards.
    forwarding: bool,
}

impl crate::ast::LocalsContext for ExternalContext {
    fn find_lvar(&self, name: &str) -> Option<usize> {
        let id = IdentId::get_id(name);
        for (outer, scope) in self.scope.iter().enumerate() {
            if scope.0.get(&id).is_some() {
                return Some(outer + 1);
            }
        }
        None
    }
}

impl std::ops::Index<usize> for ExternalContext {
    type Output = (
        indexmap::IndexMap<IdentId, bytecodegen::BcLocal>,
        Option<IdentId>,
    );
    fn index(&self, index: usize) -> &Self::Output {
        &self.scope[index]
    }
}

impl ExternalContext {
    pub fn new() -> Self {
        Self {
            scope: vec![],
            forwarding: false,
        }
    }

    pub(crate) fn len(&self) -> usize {
        self.scope.len()
    }

    /// Whether some frame in the chain was defined with `...`.
    pub(crate) fn is_forwarding(&self) -> bool {
        self.forwarding
    }

    /// Whether the chain declares nothing at all: no local, no block
    /// parameter, no `...`.
    pub(crate) fn is_vacant(&self) -> bool {
        !self.forwarding
            && self
                .scope
                .iter()
                .all(|(locals, block)| locals.is_empty() && block.is_none())
    }

    pub(crate) fn push_scope(
        &mut self,
        locals: indexmap::IndexMap<IdentId, bytecodegen::BcLocal>,
        block_param: Option<IdentId>,
        forwarding: bool,
    ) {
        self.scope.push((locals, block_param));
        self.forwarding |= forwarding;
    }
}

pub(crate) struct Invokers {
    pub method: MethodInvoker,
    /// [`Self::method`] for a call an operator's generic helper makes:
    /// the callee gets the operator's pc as its call site
    /// (`Executor::at_site`).
    pub method_at_site: MethodInvoker,
    pub block: BlockInvoker,
    /// [`Self::block`] for a block a helper runs for its instruction (a
    /// Hash's default proc from `h[k]`): the block gets the instruction's
    /// pc as its call site (`Executor::at_site`).
    pub block_at_site: BlockInvoker,
    pub block_with_self: BlockInvoker,
    pub fiber: FiberInvoker,
    pub fiber_with_self: FiberInvoker,
    /// `Fiber#transfer` first activation (no `parent_fiber` link).
    pub fiber_transfer: FiberInvoker,
    pub binding: BindingInvoker,
}

/// Permanent low IdentIds are dense but process-wide. Only allocate pages touched by this VM.
const SYMBOL_PAGE_SIZE: usize = 128;
type SymbolPage = [Option<Value>; SYMBOL_PAGE_SIZE];

// Low IDs use a two-level cache. Generated code reloads the vector
// header from Globals, never retaining a page or buffer across a GC.
pub(crate) const SYMBOL_PAGE_BITS: u32 = SYMBOL_PAGE_SIZE.ilog2();
pub(crate) const SYMBOL_PAGES_OFFSET: usize = std::mem::offset_of!(Globals, symbol_names.pages);
const _: () = assert!(SYMBOL_PAGE_SIZE.is_power_of_two());

pub(crate) struct SymbolNames {
    pages: MonoVec<Option<Box<SymbolPage>>>,
    // Only pre-frozen receivers of String#-@ live in the VM arena.
    local_roots: Vec<Value>,
}

impl Default for SymbolNames {
    fn default() -> Self {
        Self {
            pages: MonoVec::with_capacity(0),
            local_roots: Vec::new(),
        }
    }
}

impl SymbolNames {
    pub(crate) fn get_or_insert(&mut self, sym: IdentId) -> Value {
        let id = usize::from(sym);
        let page = id / SYMBOL_PAGE_SIZE;
        if page >= self.pages.len() {
            self.pages.resize(page + 1); // zero-filled Option<Box<_>> slots
        }
        let slots = self.pages[page].get_or_insert_with(|| Box::new([None; SYMBOL_PAGE_SIZE]));
        *slots[id % SYMBOL_PAGE_SIZE].get_or_insert_with(|| {
            let name = fstring::symbol_name(sym);
            if !name.is_process_string() {
                self.local_roots.push(name);
            }
            name
        })
    }

    fn values(&self) -> impl Iterator<Item = &Value> {
        self.pages.iter().flatten().flat_map(|p| p.iter().flatten())
    }
}

///
/// Global state.
///
pub struct Globals {
    /// main object (`self`` of toplevel).
    pub main_object: Value,
    /// One `Symbol#to_proc` outer frame per symbol, built on demand.
    ///
    /// A `&:sym` block handler is resolved to `(outer_lfp, func_id)` on
    /// *every* yield (`Executor::resolve_block_target`), and the frame it
    /// needs holds nothing but the symbol as `self` — immutable, and the
    /// same for every resolution of that symbol. Building a fresh one
    /// each time put a heap-frame allocation on every element of
    /// `ary.map(&:to_s)`.
    symbol_proc_frames: HashMap<IdentId, Lfp>,
    /// What the blocks handed to a Ractor or made shareable take from the
    /// scopes around them (`builtins/ractor.rs`).
    pub(crate) outer_variables: HashMap<FuncId, std::rc::Rc<crate::parser::OuterVariables>>,
    /// The entry of `symbol_proc_frames` answered last: a loop yielding to
    /// one `&:sym` block asks for the same frame at every yield.
    last_symbol_proc_frame: Option<(IdentId, Lfp)>,
    /// One `Symbol#to_proc` *Proc* per symbol, over that symbol's frame.
    ///
    /// CRuby caches these too — `:x.to_proc.equal?(:x.to_proc)` is true —
    /// so this is compatibility as much as speed: a `Proc` frozen, or
    /// given an instance variable, through one `to_proc` is the same
    /// object the next one returns.
    symbol_procs: HashMap<IdentId, Value>,
    /// The proc a `&:sym` written in a scope that activated refinements
    /// becomes (CRuby's `refine_sym_proc_call` lambda), one per symbol and
    /// refinement set, as CRuby caches it per scope (`cref->refinements`).
    /// Each sits over a frame of its own — `self` the symbol, as for the
    /// shared one — so the body can tell it apart by its outer frame
    /// ([`Globals::refined_symbol_proc_set`]).
    refined_symbol_procs: HashMap<(IdentId, RefinementSetId), Value>,
    /// The refinement set of each frame in `refined_symbol_procs`, by the
    /// frame's address.
    refined_symbol_frames: HashMap<usize, RefinementSetId>,
    /// The last method a `&:sym` dispatch resolved — a one-entry inline
    /// cache, since that is the shape the dispatch meets: `ary.map(&:to_s)`
    /// asks for the same symbol on the same class for every element, and
    /// looked it up every time. See [`Globals::cached_symbol_method`].
    symbol_proc_cache: Option<SymbolProcCache>,
    /// function and class info.
    pub store: Store,
    /// global variables and special variables.
    pub(crate) gvars: GvarTable,
    /// The separator globals, held as plain fields rather than table
    /// entries. See [`SpecialGvars`].
    special_gvars: SpecialGvars,
    /// suppress jit compilation.
    pub no_jit: bool,
    /// suppress loading gem.
    pub no_gems: bool,
    /// `--disable-error_highlight`: `ErrorHighlight` is not registered
    /// as an autoload at boot (`builtins/gem_prelude.rb`).
    pub no_error_highlight: bool,
    /// `--disable-did_you_mean`: `DidYouMean` is not registered as an
    /// autoload (`builtins/did_you_mean_prelude.rb` is not run).
    pub no_did_you_mean: bool,
    /// `--disable-syntax_suggest`: `SyntaxSuggest` is not registered as
    /// an autoload.
    pub no_syntax_suggest: bool,
    /// The `Warning[]` switches, one [`WarningCategory`] bit each.
    warning_categories: u8,
    /// The `Encoding` each `Encoding::<NAME>` constant object stands
    /// for, keyed by the object. Filled by `init_encoding`. This is
    /// what lets `String#force_encoding(Encoding::UTF_8)` skip the
    /// object → name → parse round trip (CRuby's `rb_to_encoding` is an
    /// index read too).
    encoding_of_object: HashMap<u64, crate::value::rvalue::Encoding>,
    /// The objects that are keys of `encoding_of_object`, as GC roots. A
    /// key is an address, and the constant that held the object can be
    /// reassigned or removed: once the object is collected, whatever is
    /// allocated in its cell next (the String `"US-ASCII"`, say, on its
    /// way into `force_encoding`) would be taken for that encoding.
    encoding_object_roots: Vec<Value>,
    /// The `Encoding::<NAME>` object `String#encoding` answers for each
    /// `Encoding`, memoized on first use — the reverse of the above,
    /// resolved through the constant table once instead of per call.
    encoding_objects: HashMap<crate::value::rvalue::Encoding, Value>,
    /// `Encoding.list`: every encoding object, in CRuby's order, whose
    /// position is the encoding's index (`rb_enc_to_index`). The
    /// encodings an extension defines at run time are appended.
    encoding_list: Vec<Value>,
    /// The aliases an extension added at run time (`rb_enc_alias`), as
    /// `(alias, canonical name)`.
    encoding_aliases: Vec<(String, String)>,
    /// The encoding names a converter request has resolved
    /// (`"abc".encode("UTF-8")`), keyed by the name's bytes exactly as
    /// they were given, so the same spelling is not normalised and
    /// looked up in the name tables on every call (#2642). Only names
    /// that resolved are kept, and never the four that stand for a
    /// setting (`"locale"`, `"external"`, …). Emptied whenever a name is
    /// added to the tables at run time.
    encoding_name_memo: HashMap<Box<[u8]>, crate::value::rvalue::Encoding>,
    /// library directries.
    load_path: Value,
    /// `lib/` directories of the host's installed (non-default) gems,
    /// consulted by `require` only after `$LOAD_PATH` misses. CRuby does
    /// not list them in `$LOAD_PATH` either: rubygems activates a gem on
    /// demand and only then splices its `lib/` in. Keeping them out of
    /// the visible array lets `Bundler.setup` (which prepends the
    /// bundle's paths) win over every other installed version of a gem,
    /// and keeps `$LOAD_PATH` scans (`$LOAD_PATH.detect { … }`) from
    /// landing on an unrelated gem. A hit here is appended to
    /// `$LOAD_PATH`, like an activation.
    gem_lib_dirs: Vec<String>,
    /// standard PRNG
    random: Box<Prng>,
    /// `$LOADED_FEATURES` / `$"` — Array of canonicalised paths
    /// (Strings) that have already been loaded. Stored as a live Ruby
    /// Value so mutations from Ruby code (`$".replace(arr)`,
    /// `$".delete(path)`, `$".clear`) propagate back to the runtime's
    /// dedup tracking. Membership goes through `loaded_features_index`.
    pub(crate) loaded_features: Value,
    /// Membership index over `loaded_features`, because `require` *is*
    /// on a hot path after all: `Module#autoload` asks
    /// `autoload_feature_already_loaded` about every candidate path a
    /// feature could resolve to, and Zeitwerk registers an autoload per
    /// constant. Booting a Rails app that way came to ~320 `autoload`
    /// calls x 332 candidates x 2,950 entries — 313M array walks, a
    /// third of the boot's instructions.
    ///
    /// The array stays the source of truth. This mirrors it, maintained
    /// in step by `add_loaded_feature`, and is rebuilt whenever the
    /// array's length no longer matches what that accounted for — which is how a mutation from Ruby (`$".delete`,
    /// `$".replace`, `$".clear`, `$" << path`) is noticed. A same-length
    /// in-place swap (`$"[0] = other`) is the one shape that slips past,
    /// since nothing about the array changes that an O(1) check can see.
    loaded_features_index: std::cell::RefCell<LoadedFeatureIndex>,
    /// The encoding of the feature String the `require` under way was
    /// given, once expanded (`expanded_path_encoding`): what a
    /// `$LOADED_FEATURES` entry whose bytes are not UTF-8 text is
    /// labelled with (#2235). Set by `Executor::require`.
    pub(crate) feature_path_encoding: Option<crate::value::Encoding>,
    /// Memoized canonical (symlink-resolved) form of a directory,
    /// keyed by the path as it was given. `require` resolves every
    /// `$LOAD_PATH` entry to its canonical form to compare it against
    /// `$LOADED_FEATURES`, and `realpath(3)` is a `readlink` per path
    /// component: at 166 entries of ~11 components each, a Rails boot's
    /// ~3,000 requires came to 5.5M `readlink` calls.
    ///
    /// A failed `canonicalize` (a `$LOAD_PATH` entry naming a directory
    /// that does not exist — common, since rubygems adds a `lib/` per
    /// activated gem whether or not it is there) memoizes its
    /// lexically-normalized fallback just the same. So this does not
    /// follow the filesystem: a directory created, deleted or re-pointed
    /// after it was first resolved keeps the answer given then. CRuby
    /// caches its expanded load path for the same reason, and expands
    /// purely lexically on top of that.
    canonical_dirs: std::cell::RefCell<std::collections::HashMap<PathBuf, PathBuf>>,
    /// Memoized `ext::is_capi_extension` verdicts, keyed by path, each
    /// with the modification time and length it was reached for. The
    /// question is answered by reading the library's symbol table off
    /// the file, and the resolver asks it of every same-named `.so` on
    /// `$LOAD_PATH` whenever a stand-in matches. A file rebuilt in place
    /// (a `gem install` over it) has a new stamp and is asked again.
    capi_extensions:
        std::cell::RefCell<std::collections::HashMap<PathBuf, (std::time::SystemTime, u64, bool)>>,
    /// Where a bare native feature (`etc.so`) was loaded from when the
    /// answer was an extension monoruby ships (`ext::find_extension`:
    /// the install root's `ext/`, which is not on `$LOAD_PATH`). A
    /// repeated `require` looks its candidate up here and asks
    /// `$LOADED_FEATURES` about that one path, instead of searching
    /// again — see `require_lib`.
    shipped_extension_features: std::collections::HashMap<PathBuf, PathBuf>,
    /// Features whose `require` body is currently executing, keyed by
    /// the canonical path registered in `$LOADED_FEATURES`, with the
    /// loading thread's object id. A second thread requiring the
    /// same feature blocks until the entry clears (CRuby's per-feature
    /// load lock); the id is only compared / liveness-checked, never
    /// dereferenced, so the map needs no GC marking.
    pub(crate) loading_features: std::collections::HashMap<std::path::PathBuf, u64>,
    /// Dynamically loaded extensions: their method table, pins and
    /// library handles (`src/ext.rs`).
    pub(crate) ext: crate::ext::ExtState,
    /// The enabled `TracePoint`s (`builtins/tracepoint.rs`).
    pub(crate) trace: crate::builtins::tracepoint::TraceHooks,
    /// The exact Integer the next `srand` reports as the previous seed.
    pub(crate) random_seed_obj: Value,
    /// Every root Fiber object ever materialized (`Fiber.current` at a
    /// thread's root context). A GC triggered while an ordinary fiber runs
    /// marks only the *running* executor, so a root Fiber cached on a
    /// suspended root executor would otherwise be unreachable and swept.
    pub(crate) root_fiber_objs: Vec<Value>,
    /// cache for Symbol#name (frozen strings keyed by IdentId).
    pub(crate) symbol_names: SymbolNames,
    /// Dedup table for the Ruby-3.4 "block may be ignored" warning.
    /// CRuby warns once per callee *method* normally, once per call
    /// site under `Warning[:strict_unused_block]` — the key is the
    /// callee `FuncId` (low 32 bits) with the `CallSiteId` in the high
    /// bits for the strict form. See `runtime::warn_unused_block`.
    pub(crate) unused_block_warned: std::collections::HashSet<u64>,
    /// Whether the first `IO::Buffer` has been made (it says that the
    /// class is experimental; `builtins/io_buffer.rs` `experimental`).
    pub(crate) io_buffer_warned: bool,
    /// address of invokers.
    pub(crate) invokers: Invokers,
    /// Stack of the *user* block arities for the `Enumerator`s
    /// currently being driven via `Enumerator#each`. A predicate-
    /// consuming method (e.g. `Set#divide`) driven through its
    /// no-block enumerator only sees the internal yielder proc as its
    /// block, so it reads the real arity from here instead. A stack
    /// supports nested enumerators.
    pub(crate) enum_block_arity: Vec<i64>,
    /// Per-signal trap disposition, indexed by signo (1..=32; index 0 is
    /// unused). Written by `Signal.trap` / `Kernel#trap` and consulted
    /// at the poll point (`execute_gc`) to decide whether a pending
    /// signal runs a Ruby `Proc`, is ignored, or lowers to the default
    /// exception. See doc/signal.md A7.
    pub(crate) signal_handlers: Vec<crate::codegen::signal_table::SignalDisposition>,
    /// What `Signal.trap(:EXIT, ...)` set, `Default` when nothing. EXIT
    /// is a pseudo-signal: a `Handler` or a `Command` here is not a
    /// signal disposition but an exit hook, run *before* the `at_exit`
    /// handlers (CRuby order); the other kinds do nothing and are kept
    /// only for what the next `trap` answers.
    pub(crate) exit_trap: crate::codegen::signal_table::SignalDisposition,
    /// `Kernel#at_exit` handler Procs, run in LIFO order at program
    /// termination. Held here as GC roots: they are reachable only from
    /// this table yet must survive until the program exits.
    pub(crate) at_exit_handlers: Vec<Value>,
    /// The `ObjectSpace.define_finalizer` finalizers, by object; run with
    /// the object's id once a collection has found it dead, or at program
    /// termination. The callables are GC roots, the objects are held
    /// weakly (see [`FinalizerTable`]).
    pub(crate) finalizers: FinalizerTable,
    /// The ids `#object_id` has issued ([`Globals::object_id`]). Not a GC
    /// root, and nothing the collector maintains.
    object_ids: ObjectIdTable,
    /// The program-argument array: the single object behind the `ARGV`
    /// constant, `$*`, and the file-name queue that `ARGF` and
    /// `Kernel#gets` consume. CRuby keeps it in a C global (`rb_argv`)
    /// rather than reading the constant back, so reassigning `ARGV`
    /// redirects neither; holding it here does the same, and lets `gets`
    /// reach the queue without a constant lookup per stream switch.
    argv: Value,
    /// The ARGF object `Kernel#gets` reads from, resolved from the
    /// `ARGF` constant on first use and then bound for the process's
    /// lifetime. CRuby binds its `argf` object at startup, so
    /// reassigning the `ARGF` constant never redirects `gets` — and
    /// binding it once keeps the constant lookup out of the `gets` hot
    /// loop (`while gets`, `-n`/`-p`).
    pub(crate) argf: Option<Value>,
    /// Memoised answer to "does the ARGF object carry a `gets` that
    /// overrides `ARGFClass#gets`?" — mspec installs such singleton
    /// stubs. Keyed on the global class version, so defining or
    /// redefining any method invalidates it.
    pub(crate) argf_gets: Option<(u32, Option<FuncId>)>,
    /// stats for deoptimization
    #[cfg(feature = "profile")]
    deopt_stats: HashMap<(FuncId, bytecodegen::BcIndex), usize>,
    #[cfg(feature = "profile")]
    jit_class_unmatched_stats: HashMap<(FuncId, ClassId), usize>,
    #[cfg(feature = "profile")]
    jit_recompile_count: HashMap<(FuncId, ClassId, RecompileReason), usize>,
    #[cfg(feature = "emit-bc")]
    dumped_bc: usize,
}

///
/// One resolved `&:sym` dispatch: `symbol` called on an instance of
/// `class_id` resolved to `func_id`, while the class version was
/// `class_version`.
///
struct SymbolProcCache {
    symbol: IdentId,
    class_id: ClassId,
    class_version: u32,
    func_id: FuncId,
    /// The `yield x` site that asked for this entry last and has its
    /// `SymbolTwin` up to date for it (`Globals::cached_symbol_method_at`);
    /// `NO_SITE` until one does.
    site: CallSiteId,
}

impl SymbolProcCache {
    /// No call site: ids are indices into `Store::callsite_info`.
    const NO_SITE: CallSiteId = CallSiteId(u32::MAX);
}

impl std::ops::Deref for Globals {
    type Target = Store;
    fn deref(&self) -> &Self::Target {
        &self.store
    }
}

impl std::ops::DerefMut for Globals {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.store
    }
}


/// Membership mirror of `$LOADED_FEATURES` — see the field's comment on
/// `Globals`. `len` and `last` (the identity of the last element) are
/// what the array looked like when this set was last reconciled with it;
/// a disagreement means Ruby changed the array and the set has to be
/// re-derived. The length alone misses a `replace` back to a saved copy
/// followed by a push of a different path (ruby/spec's `require` specs
/// do exactly that around every example).
#[derive(Default)]
struct LoadedFeatureIndex {
    set: std::collections::HashSet<Box<[u8]>>,
    len: usize,
    last: u64,
}

impl LoadedFeatureIndex {
    fn shape_of(array: &Array) -> (usize, u64) {
        (array.len(), array.last().map_or(0, |v| v.id()))
    }

    fn reconciled(&mut self, array: &Array) {
        (self.len, self.last) = Self::shape_of(array);
    }
}

impl Globals {
    ///
    /// The shared `Symbol#to_proc` outer frame for *symbol* (see
    /// [`Globals::symbol_proc_frames`]), built on first use.
    ///
    #[inline]
    pub(crate) fn symbol_proc_frame(&mut self, symbol: IdentId) -> Lfp {
        if let Some((last, lfp)) = self.last_symbol_proc_frame
            && last == symbol
        {
            return lfp;
        }
        let lfp = self.symbol_proc_frame_slow(symbol);
        self.last_symbol_proc_frame = Some((symbol, lfp));
        lfp
    }

    #[inline(never)]
    fn symbol_proc_frame_slow(&mut self, symbol: IdentId) -> Lfp {
        if let Some(lfp) = self.symbol_proc_frames.get(&symbol) {
            return *lfp;
        }
        let meta = self.store[SYMBOL_TO_PROC_BODY_FUNCID].meta();
        let lfp = Lfp::heap_frame(Value::symbol(symbol), meta);
        self.symbol_proc_frames.insert(symbol, lfp);
        lfp
    }

    ///
    /// The shared `Symbol#to_proc` Proc for *symbol* (see
    /// [`Globals::symbol_procs`]), built on first use over that symbol's
    /// shared frame.
    ///
    /// `pc` is the call site of the `to_proc` that built it. A symbol proc
    /// has no Ruby source — `source_location` is `nil` and `Proc#binding`
    /// raises, as in CRuby — so the one recorded here is never read back
    /// as this proc's own position, and the first caller's is as good as
    /// any later one's.
    ///
    ///
    /// The method `symbol` resolves to on `class_id`, from the one-entry
    /// cache — or `None`, leaving the caller to resolve it.
    ///
    /// The entry is keyed by the class *and* the class version, so a
    /// definition, a removal or a visibility change anywhere retires it
    /// (each of those bumps the version).
    ///
    #[inline]
    pub(crate) fn cached_symbol_method(
        &self,
        symbol: IdentId,
        class_id: ClassId,
        class_version: u32,
    ) -> Option<FuncId> {
        let cache = self.symbol_proc_cache.as_ref()?;
        (cache.symbol == symbol && cache.class_id == class_id && cache.class_version == class_version)
            .then_some(cache.func_id)
    }

    ///
    /// Record a `&:sym` resolution for [`Globals::cached_symbol_method`].
    ///
    pub(crate) fn cache_symbol_method(
        &mut self,
        symbol: IdentId,
        class_id: ClassId,
        class_version: u32,
        func_id: FuncId,
    ) {
        self.symbol_proc_cache = Some(SymbolProcCache {
            symbol,
            class_id,
            class_version,
            func_id,
            site: SymbolProcCache::NO_SITE,
        });
    }

    ///
    /// [`Globals::cached_symbol_method`] for the `yield x` site *callid*,
    /// which also keeps that site's `SymbolTwin` current
    /// (`Store::note_symbol_yield`): once per entry and site rather than
    /// once per yield, the entry remembering the site it last did it for.
    ///
    #[inline(always)]
    pub(crate) fn cached_symbol_method_at(
        &self,
        symbol: IdentId,
        class_id: ClassId,
        class_version: u32,
        callid: CallSiteId,
    ) -> Option<FuncId> {
        let cache = self.symbol_proc_cache.as_ref()?;
        (cache.symbol == symbol
            && cache.class_id == class_id
            && cache.class_version == class_version
            && cache.site == callid)
            .then_some(cache.func_id)
    }

    ///
    /// The other half of [`Globals::cached_symbol_method_at`]: the entry
    /// answers `recv.symbol` but last did so for another yield site, or
    /// does not answer it at all. Either way the site's `SymbolTwin`
    /// learns the receiver's class (`Store::note_symbol_yield`); the
    /// method comes back only in the first case.
    ///
    #[inline(never)]
    pub(crate) fn note_symbol_yield_miss(
        &mut self,
        symbol: IdentId,
        recv: Value,
        callid: CallSiteId,
    ) -> Option<FuncId> {
        let class_id = recv.class();
        self.store.note_symbol_yield(callid, symbol, class_id);
        if self.store.refinements().is_active() {
            return None;
        }
        let cache = self.symbol_proc_cache.as_mut()?;
        if cache.symbol != symbol
            || cache.class_id != class_id
            || cache.class_version != Self::class_version()
        {
            return None;
        }
        cache.site = callid;
        Some(cache.func_id)
    }

    pub(crate) fn symbol_proc(&mut self, symbol: IdentId, pc: BytecodePtr) -> Value {
        if let Some(proc) = self.symbol_procs.get(&symbol) {
            return *proc;
        }
        let outer_lfp = self.symbol_proc_frame(symbol);
        let proc = Proc::from_outer(outer_lfp, SYMBOL_TO_PROC_BODY_FUNCID, pc).into();
        self.symbol_procs.insert(symbol, proc);
        proc
    }

    ///
    /// The block a `&:sym` written in a scope whose refinement set is *set*
    /// passes (`set` not empty): CRuby's `vm_caller_setup_arg_block` makes
    /// it at the call site, a lambda that looks *symbol* up with that
    /// scope's refinements whoever calls it (`refine_sym_proc_call`). One
    /// per symbol and set, over a frame of its own.
    ///
    pub(crate) fn refined_symbol_proc(
        &mut self,
        symbol: IdentId,
        set: RefinementSetId,
        pc: BytecodePtr,
    ) -> Value {
        if let Some(proc) = self.refined_symbol_procs.get(&(symbol, set)) {
            return *proc;
        }
        let meta = self.store[SYMBOL_TO_PROC_BODY_FUNCID].meta();
        let outer_lfp = Lfp::heap_frame(Value::symbol(symbol), meta);
        let proc = Proc::from_outer(outer_lfp, SYMBOL_TO_PROC_BODY_FUNCID, pc).into();
        self.refined_symbol_procs.insert((symbol, set), proc);
        self.refined_symbol_frames
            .insert(outer_lfp.as_ptr() as usize, set);
        proc
    }

    ///
    /// The refinement set a `Symbol#to_proc`-bodied proc over *outer* looks
    /// its method up with: `Some` for one [`Globals::refined_symbol_proc`]
    /// made, `None` for `Symbol#to_proc`'s own (and for `&:sym` passed
    /// bare), which calls with `CALL_PUBLIC` semantics instead.
    ///
    pub(crate) fn refined_symbol_proc_set(&self, outer: Lfp) -> Option<RefinementSetId> {
        if self.refined_symbol_frames.is_empty() {
            return None;
        }
        self.refined_symbol_frames
            .get(&(outer.as_ptr() as usize))
            .copied()
    }
}

impl alloc::GC<RValue> for Globals {
    fn mark(&self, alloc: &mut alloc::Allocator<RValue>) {
        self.main_object.mark(alloc);
        for lfp in self.symbol_proc_frames.values() {
            lfp.mark(alloc);
        }
        for proc in self.symbol_procs.values() {
            proc.mark(alloc);
        }
        for proc in self.refined_symbol_procs.values() {
            proc.mark(alloc);
        }
        self.load_path.mark(alloc);
        self.loaded_features.mark(alloc);
        self.store.mark(alloc);
        self.ext.mark(alloc);
        self.trace.mark(alloc);
        self.mark_gvars(alloc);
        for v in &self.root_fiber_objs {
            v.mark(alloc);
        }
        self.random_seed_obj.mark(alloc);
        for v in self.encoding_objects.values() {
            v.mark(alloc);
        }
        for v in &self.encoding_object_roots {
            v.mark(alloc);
        }
        for v in &self.encoding_list {
            v.mark(alloc);
        }
        // The argv array and the bound ARGF object outlive any
        // reassignment of the `ARGV` / `ARGF` constants, so from then on
        // they are reachable only from here.
        self.argv.mark(alloc);
        if let Some(v) = &self.argf {
            v.mark(alloc);
        }
        if alloc.collecting_references() {
            self.symbol_names.values().for_each(|v| v.mark(alloc));
        } else {
            self.symbol_names
                .local_roots
                .iter()
                .for_each(|v| v.mark(alloc));
        }
        // Trap handler Procs are GC roots: they are reachable only from
        // this table, yet may be invoked at any future poll point.
        for disp in &self.signal_handlers {
            if let Some(v) = disp.held_value() {
                v.mark(alloc);
            }
        }
        // `at_exit` handlers and `ObjectSpace` finalizer callables are GC
        // roots: nothing else references them, yet they must survive until
        // they run.
        for v in &self.at_exit_handlers {
            v.mark(alloc);
        }
        if let Some(v) = self.exit_trap.held_value() {
            v.mark(alloc);
        }
        self.finalizers.mark(alloc);
    }
}

impl Globals {
    /// Mark what the global variables hold.
    pub(crate) fn mark_gvars(&self, alloc: &mut alloc::Allocator<RValue>) {
        use alloc::GC;
        self.gvars.mark_values(|v| v.mark(alloc));
        self.special_gvars.mark(|v| v.mark(alloc));
    }

    /// Record the arity of the user block driving the current
    /// `Enumerator#each`, so a predicate-consuming method invoked
    /// through its no-block enumerator (which only sees the yielder
    /// proc) can recover the real arity.
    pub(crate) fn push_enum_block_arity(&mut self, arity: i64) {
        self.enum_block_arity.push(arity);
    }

    pub(crate) fn pop_enum_block_arity(&mut self) {
        self.enum_block_arity.pop();
    }

    pub(crate) fn current_enum_block_arity(&self) -> Option<i64> {
        self.enum_block_arity.last().copied()
    }

    /// The current trap disposition for `signo`. Out-of-range signos
    /// (defensive) report `Default`.
    pub(crate) fn signal_disposition(
        &self,
        signo: i32,
    ) -> crate::codegen::signal_table::SignalDisposition {
        self.signal_handlers
            .get(signo as usize)
            .copied()
            .unwrap_or(crate::codegen::signal_table::SignalDisposition::Default)
    }

    /// Install a new trap disposition for `signo`, returning the previous
    /// one. Caller is responsible for the matching `sigaction(2)` change.
    pub(crate) fn set_signal_disposition(
        &mut self,
        signo: i32,
        disp: crate::codegen::signal_table::SignalDisposition,
    ) -> crate::codegen::signal_table::SignalDisposition {
        std::mem::replace(&mut self.signal_handlers[signo as usize], disp)
    }
}

impl Globals {
    pub fn new(warning: u8, no_jit: bool, no_gems: bool) -> Self {
        assert_eq!(64, std::mem::size_of::<FuncInfo>());

        WARNING.store(warning, std::sync::atomic::Ordering::Relaxed);

        // Arm the optional hang watchdog (no-op unless
        // MONORUBY_HANG_WATCHDOG_SEC is set). See doc/signal.md B+.
        crate::watchdog::init();
        #[cfg(feature = "prof")]
        crate::prof::init();

        // Propagate the host CRuby's gem-root directories to the vendored
        // rubygems via GEM_PATH so `Gem::Specification.find_by_name` can
        // discover host-installed gems (e.g. those added by `gem install`).
        // The decoupling policy only injects each gem's *require paths*
        // into $LOAD_PATH — that lets `require` succeed but leaves the
        // rubygems specification index empty unless we also point it at
        // the host gem roots. Done here, before `init_builtins`, because
        // monoruby's `ENV` hash is materialized from `std::env::vars()`
        // during builtin init and vendored rubygems reads GEM_PATH at
        // require-time from that snapshot.
        //
        // Resolution chain (first non-empty wins):
        //   1. MONORUBY_GEM_PATH env var  — explicit override
        //   2. GEM_PATH env var           — CRuby convention, untouched
        //   3. ~/.monoruby/gem_path file  — cached from an earlier probe
        //   4. Runtime probe              — invoke `ruby` once, cache to file
        let monoruby_dir = dirs::home_dir().unwrap().join(".monoruby");
        let gem_path_file = monoruby_dir.join("gem_path");
        let library_path_file = monoruby_dir.join("library_path");
        let probed_ruby_file = monoruby_dir.join("probed_ruby");

        if let Some(p) = std::env::var_os("MONORUBY_GEM_PATH") {
            // Through `environ`, as every write of the interpreter's
            // goes: another interpreter of this process (the test
            // harness runs several) may be reading the environment.
            crate::environ::set(b"GEM_PATH", p.as_encoded_bytes());
        } else if std::env::var_os("GEM_PATH").is_none() {
            let cached = std::fs::read_to_string(&gem_path_file)
                .ok()
                .map(|s| s.trim().to_string())
                .filter(|s| !s.is_empty());
            // Probe when there is nothing cached, when the user asks
            // (`MONORUBY_REPROBE=1`), when the cache predates the host's
            // gem index — without that check a `gem install` after the
            // first probe stays invisible to `require` forever, since the
            // cached `$LOAD_PATH` is the only place a non-default gem's
            // `lib/` is listed — or when a host Ruby closer to the
            // version monoruby conforms to has appeared since, which
            // makes the cache describe the wrong interpreter's gems.
            let must_probe = match cached.as_deref() {
                None => true,
                Some(gem_path) => {
                    crate::ruby_probe::reprobe_requested()
                        || crate::ruby_probe::cache_is_stale(&library_path_file, gem_path)
                        || crate::ruby_probe::preferred_ruby_changed(&probed_ruby_file)
                }
            };
            let from_probe = if must_probe {
                crate::ruby_probe::probe().map(|p| {
                    // Cache both files so subsequent runs skip the
                    // ~50ms `ruby` spawn. `library_path` may not have
                    // been baked either (e.g. distributed binary), so
                    // write it unconditionally when we just probed.
                    //
                    // Create the directory first: `~/.monoruby` normally
                    // exists because `build.rs` put the install root in
                    // it, but a relocatable tree (`bin/dist`) was built
                    // on someone else's machine, so on this host nothing
                    // has ever made the directory. Without this the two
                    // writes fail silently and every single start
                    // re-spawns `ruby` and warns about the missing
                    // library path file.
                    let _ = std::fs::create_dir_all(&monoruby_dir);
                    let _ = std::fs::write(&gem_path_file, &p.gem_path);
                    let _ = std::fs::write(&library_path_file, &p.library_path);
                    // Which Ruby the two above describe. Written last and
                    // unconditionally: `preferred_ruby_changed` reads a
                    // missing record as "probe once to establish it", so
                    // failing to write it here would probe on every start.
                    let _ = std::fs::write(&probed_ruby_file, &p.probed_ruby);
                    p.gem_path
                })
            } else {
                None
            };
            if let Some(s) = from_probe.or(cached)
                && !s.is_empty()
            {
                crate::environ::set(b"GEM_PATH", s.as_bytes());
            }
        }

        // The gem path monoruby starts with is kept under a name of its
        // own too: `Gem.default_path` (stdlib/rubygems/defaults/
        // operating_system.rb) appends it, so the host CRuby's gem
        // directories stay readable when a program clears `GEM_PATH`
        // itself. ruby-bench's harness does exactly that before it shells
        // out to the host's `bundle install`, which puts the gems there;
        // with `Gem.default_dir` now monoruby's own gem home, `Bundler.setup`
        // would otherwise find none of them.
        if let Ok(gp) = std::env::var("GEM_PATH")
            && !gp.is_empty()
        {
            crate::environ::set(b"MONORUBY_HOST_GEM_PATH", gp.as_bytes());
        }

        // Derive the host CRuby's `rubylibprefix` / `ruby_api_version`
        // from GEM_PATH and stash them in env vars for `startup.rb` to
        // pick up. Done in Rust (not Ruby) so the substring slicing
        // doesn't run through monoruby's String#[] / String#split,
        // which currently set `$~` as a side effect and would leak
        // `defined?($&)` truthiness into user code (caught by the
        // `defined_hooked_special_vars` unit test).
        //
        // Expected GEM_PATH entry form: `<rubylibprefix>/gems/<X.Y.Z>`
        // (matches a standard system-style install). When no entry
        // matches this shape, the override is silently skipped — the
        // vendored `rbconfig.rb` then keeps its build-time-baked
        // values, which is the pre-existing behaviour.
        if let Ok(gp) = std::env::var("GEM_PATH") {
            for entry in gp.split(':') {
                let entry = entry.trim_end_matches('/');
                let Some(idx) = entry.rfind("/gems/") else {
                    continue;
                };
                let prefix = &entry[..idx];
                let api = &entry[idx + "/gems/".len()..];
                let mut parts = api.split('.');
                let ok = parts.clone().count() == 3
                    && parts.all(|p| !p.is_empty() && p.chars().all(|c| c.is_ascii_digit()));
                if !ok {
                    continue;
                }
                crate::environ::set(b"MONORUBY_HOST_RUBYLIBPREFIX", prefix.as_bytes());
                crate::environ::set(b"MONORUBY_HOST_RUBY_API_VERSION", api.as_bytes());
                break;
            }
        }

        let main_object = Value::object(OBJECT_CLASS);

        // CRuby's built-in features: `require` of any of these answers
        // `false` without a load (`ruby --disable-gems -e 'p $LOADED_FEATURES'`
        // on 4.0.2, minus the encoding tables). `pathname.so` stands for
        // the boot-time `Pathname` (`builtins/pathname_builtins.rb`); a
        // bare `require "pathname"` still loads the vendored
        // `pathname.rb` on top, as CRuby does. `set.rb` and `fiber.rb`
        // in `stdlib/` are no-op stand-ins that this list now answers
        // ahead of.
        let loaded_features = Value::array_from_iter(
            [
                "enumerator.so",
                "thread.rb",
                "fiber.so",
                "rational.so",
                "complex.so",
                "pathname.so",
                "ruby2_keywords.rb",
                "set.rb",
            ]
            .iter()
            .map(|s| Value::string_from_str(s)),
        );

        let invokers = CODEGEN.with(|codegen| {
            let codegen = codegen.borrow();
            Invokers {
                method: codegen.method_invoker,
                method_at_site: codegen.method_invoker_at_site,
                block: codegen.block_invoker,
                block_at_site: codegen.block_invoker_at_site,
                block_with_self: codegen.block_invoker_with_self,
                fiber: codegen.fiber_invoker,
                fiber_with_self: codegen.fiber_invoker_with_self,
                fiber_transfer: codegen.fiber_invoker_transfer,
                binding: codegen.binding_invoker,
            }
        });

        let mut globals = Self {
            main_object,
            symbol_proc_frames: HashMap::default(),
            outer_variables: HashMap::default(),
            last_symbol_proc_frame: None,
            symbol_procs: HashMap::default(),
            refined_symbol_procs: HashMap::default(),
            refined_symbol_frames: HashMap::default(),
            symbol_proc_cache: None,
            store: Store::new(),
            gvars: GvarTable::new(),
            special_gvars: SpecialGvars::default(),
            no_jit,
            no_gems,
            no_error_highlight: false,
            no_did_you_mean: false,
            no_syntax_suggest: false,
            warning_categories: WarningCategory::DEFAULT,
            encoding_of_object: HashMap::default(),
            encoding_object_roots: vec![],
            encoding_objects: HashMap::default(),
            encoding_list: vec![],
            encoding_aliases: vec![],
            encoding_name_memo: HashMap::default(),
            load_path: Value::array_empty(),
            gem_lib_dirs: vec![],
            random: Box::new(Prng::new()),
            loaded_features,
            loaded_features_index: std::cell::RefCell::new(LoadedFeatureIndex::default()),
            feature_path_encoding: None,
            canonical_dirs: std::cell::RefCell::new(std::collections::HashMap::new()),
            capi_extensions: std::cell::RefCell::new(std::collections::HashMap::new()),
            shipped_extension_features: std::collections::HashMap::new(),
            loading_features: std::collections::HashMap::default(),
            ext: crate::ext::ExtState::default(),
            trace: Default::default(),
            random_seed_obj: Value::integer(0),
            root_fiber_objs: vec![],
            symbol_names: SymbolNames::default(),
            unused_block_warned: std::collections::HashSet::default(),
            io_buffer_warned: false,
            // signo runs 1..=32; index by signo directly (slot 0 unused).
            // Every signal starts at its default, which `trap` reports
            // by what it is (`signal_table::initial_disposition`): the
            // interpreter's own conversion (SIGINT raises Interrupt), a
            // handler that does nothing (SIGPIPE: a write surfaces
            // Errno::EPIPE instead of killing the process, as in CRuby),
            // or the kernel's. See A7.
            signal_handlers: {
                use crate::codegen::signal_table::{self, SignalDisposition};
                let mut v: Vec<_> = (0..33).map(signal_table::initial_disposition).collect();
                for &signo in signal_table::TRAPPABLE_SIGNALS {
                    if signal_table::ignored_at_start(signo) {
                        v[signo as usize] = SignalDisposition::Ignore { from_nil: false };
                    }
                }
                v
            },
            invokers,
            enum_block_arity: Vec::new(),
            exit_trap: crate::codegen::signal_table::SignalDisposition::Default,
            at_exit_handlers: Vec::new(),
            finalizers: Default::default(),
            object_ids: Default::default(),
            argv: Value::array_empty(),
            argf: None,
            argf_gets: None,
            #[cfg(feature = "profile")]
            deopt_stats: HashMap::default(),
            #[cfg(feature = "profile")]
            jit_class_unmatched_stats: HashMap::default(),
            #[cfg(feature = "profile")]
            jit_recompile_count: HashMap::default(),
            #[cfg(feature = "emit-bc")]
            dumped_bc: 1,
        };

        let mut object_class =
            globals.define_builtin_class("Object", OBJECT_CLASS, None, OBJECT_CLASS, ObjTy::OBJECT);
        let basic_object = globals.define_builtin_class(
            "BasicObject",
            BASIC_OBJECT_CLASS,
            None,
            OBJECT_CLASS,
            ObjTy::OBJECT,
        );
        object_class.set_superclass(Some(basic_object));
        globals.store.refresh_all_displays();
        // Seed the root of the alloc_func inheritance chain with the default
        // generic allocator. `generate_class_obj` copies this field from the
        // superclass at class-creation time, so every subsequent class picks
        // it up automatically unless a builtin overrides it.
        globals.store[BASIC_OBJECT_CLASS].set_alloc_func(default_alloc_func);
        globals.store[OBJECT_CLASS].set_alloc_func(default_alloc_func);
        globals.set_constant(
            BASIC_OBJECT_CLASS,
            IdentId::get_id("BasicObject"),
            basic_object.get(),
        );
        // The seven bodies below are only ever entered by their
        // FuncId — the Enumerator and Proc machinery hands it over
        // directly — so none of them is a method of Object. They used
        // to be, under the empty name, and `Object.new.send("")`
        // reached the last of them with no arguments: the adapter's
        // `as_array` on the receiver aborted the process (#1621).
        let cap = crate::executor::frame::VARIADIC_CAP;
        assert_eq!(
            ENUM_YIELDER_FUNCID,
            globals.define_anonymous_builtin(enum_yielder, 0, 0, false, &[], false)
        );
        assert_eq!(
            YIELDER_FUNCID,
            globals.define_anonymous_builtin(yielder, 0, 0, true, &[], false)
        );
        assert_eq!(SYMBOL_TO_PROC_BODY_FUNCID, {
            let fid = globals.define_anonymous_builtin(symbol_to_proc_body, 1, cap, true, &[], false);
            globals.store[fid].set_native_variadic();
            fid
        });
        assert_eq!(METHOD_TO_PROC_BODY_FUNCID, {
            // `(*args, **kw, &blk)`: keywords reach the method as keywords.
            let fid = globals.define_anonymous_builtin(method_to_proc_body, 0, cap, true, &[], true);
            globals.store[fid].set_native_variadic();
            fid
        });
        assert_eq!(
            PROC_CURRY_BODY_FUNCID,
            globals.define_anonymous_builtin(
                crate::builtins::proc::proc_curry_body,
                0,
                0,
                true,
                &[],
                false
            )
        );
        // Variadic, not rest: the adapters run once per element, and what
        // a source yields is read out of the frame's fixed slots.
        assert_eq!(WITH_INDEX_ADAPTER_FUNCID, {
            let fid = globals.define_anonymous_builtin(with_index_adapter, 0, cap, true, &[], false);
            globals.store[fid].set_native_variadic();
            fid
        });
        assert_eq!(WITH_OBJECT_ADAPTER_FUNCID, {
            let fid = globals.define_anonymous_builtin(with_object_adapter, 0, cap, true, &[], false);
            globals.store[fid].set_native_variadic();
            fid
        });
        globals.random_init(None);
        gvar::init_builtin_gvars(&mut globals);
        crate::builtins::init_builtins(&mut globals);
        globals.store.init_defined_answers();
        // `Encoding.default_external` follows the locale, as CRuby's
        // does. Derived here, at startup, so the one `newlocale` call
        // behind `Encoding.locale_charmap` happens before any thread or
        // dynamically loaded extension exists.
        crate::builtins::encoding::init_default_external(&mut globals);
        // `ARGV` exists from the start — empty until the CLI fills it
        // in — and names the same array as `$*` and the ARGF queue.
        globals.set_argv(globals.argv());
        globals
            .store
            .set_ivar(main_object, IdentId::_NAME, Value::string_from_str("main"))
            .unwrap();
        // CRuby defines main's `to_s`/`inspect` as *singleton* methods
        // (`method(:to_s).owner == main.singleton_class`), and copies of
        // main (`clone`, `Kernel#load` with `wrap`) keep them through the
        // copied singleton class.
        globals.define_builtin_singleton(
            main_object,
            builtin("to_s", crate::builtins::kernel::main_to_s, 0),
        );
        globals.define_builtin_singleton(
            main_object,
            builtin("inspect", crate::builtins::kernel::main_to_s, 0),
        );

        // Load library path. Resolution chain mirrors the GEM_PATH
        // chain above; the runtime probe that may have just populated
        // `library_path_file` (via the GEM_PATH block) is the same
        // ruby invocation, so by the time we get here the cache file
        // is either already populated or unprobeable.
        let path_list = if let Some(p) = std::env::var_os("MONORUBY_LOAD_PATH") {
            p.to_string_lossy().into_owned()
        } else {
            match std::fs::read_to_string(&library_path_file) {
                Ok(s) => s,
                Err(_) => {
                    eprintln!(
                        "Warning: failed to read library path file: {:?}. Ruby may not be installed.",
                        library_path_file
                    );
                    String::new()
                }
            }
        };
        // Search monoruby's generic and target-specific stdlib directories
        // before the host Ruby's files, including under cross-compilation.
        //
        // The install root's `ext/` follows: the C extensions monoruby
        // builds (`openssl.so`, `etc.so`, ...) live there, as CRuby's live
        // in its archdir on `$LOAD_PATH`. `require` finds them there
        // without it (`ext::find_extension`), but code that resolves a
        // feature by scanning `$LOAD_PATH` itself — bootsnap's load-path
        // cache — would otherwise meet the host CRuby's archdir (from the
        // probe cache, below) first and load its `openssl.so`.
        let monoruby_lib = install_root().join("lib");
        let monoruby_arch_lib = monoruby_lib.join(ruby_platform());
        let monoruby_ext = install_root().join("ext");
        globals.extend_load_path(
            [&monoruby_lib, &monoruby_arch_lib, &monoruby_ext]
                .into_iter()
                .map(|p| p.to_string_lossy().into_owned()),
        );
        // Skip blank lines (the cache file ends with a newline): an
        // empty `$LOAD_PATH` entry would make bare `require`s resolve
        // against the CWD, which CRuby forbids for security.
        //
        // The cached list is the host's `$LOAD_PATH` followed by every
        // installed gem's `lib/` (see `ruby_probe`). Only the former goes
        // into `$LOAD_PATH`; a gem `lib/` — anything under a gem root's
        // `gems/` or `bundler/gems/` — is kept aside as a `require`
        // fallback (`Store::gem_lib_dirs`).
        let gem_roots: Vec<String> = std::env::var("GEM_PATH")
            .map(|s| {
                s.split(':')
                    .filter(|r| !r.is_empty())
                    .map(|r| r.trim_end_matches('/').to_string())
                    .collect()
            })
            .unwrap_or_default();
        let is_gem_lib = |dir: &str| {
            gem_roots.iter().any(|root| {
                dir.starts_with(&format!("{root}/gems/"))
                    || dir.starts_with(&format!("{root}/bundler/gems/"))
            })
        };
        let (gem_libs, list): (Vec<String>, Vec<String>) = path_list
            .split('\n')
            .filter(|s| !s.is_empty())
            .map(|s| s.to_string())
            .partition(|s| is_gem_lib(s));
        globals.extend_load_path(list.iter().cloned());
        globals.gem_lib_dirs = gem_libs;

        // set constants
        let pcg_name = env!("CARGO_PKG_NAME");
        let pcg_version = env!("CARGO_PKG_VERSION");

        // The reported Ruby language level is baked in at compile time by
        // build.rs (env `MONORUBY_RUBY_VERSION`, read from the vendored
        // stdlib snapshot's `.ruby-version` pin so it always matches the
        // stdlib monoruby actually ships, host-independently), with a
        // compiled-in fallback for the rare case the marker is missing at
        // build time. `ruby_probe` owns the constant because it also ranks
        // host Rubies by distance from it; this is the same value.
        let ruby_version = crate::ruby_probe::COMPAT_RUBY_VERSION.trim().to_string();

        // Build all the top-level RUBY_* String constants up-front.
        // CRuby exposes these as frozen Strings; ruby/spec
        // (`core/builtin_constants`) asserts both `is_a?(String)` and
        // `frozen?` for every one of them.
        //
        // RUBY_PLATFORM mirrors CRuby's `<arch>-<os>` convention so Ruby
        // code that branches on it (e.g. fiddle test fixtures picking
        // libc.so.6 vs libSystem.B.dylib) sees the right thing on the
        // host monoruby is actually running on.
        let platform = ruby_platform();
        // The commit build.rs found at HEAD, if the source tree was a git
        // checkout. Like CRuby, `RUBY_DESCRIPTION` carries its first 10 hex
        // digits and `RUBY_REVISION` the full hash.
        //
        // `RUBY_DESCRIPTION` names the Ruby version monoruby conforms to
        // as well as its own (#2402): ruby/spec checks that it contains
        // `RUBY_VERSION`, and other implementations say it the same way
        // (`truffleruby 24.1.0, like ruby 3.2.4, …`, `jruby 9.4.8.0
        // (3.1.4) …`).
        let git_revision = option_env!("MONORUBY_GIT_REVISION");
        let revision = git_revision
            .map(|rev| format!(" (revision {})", &rev[..rev.len().min(10)]))
            .unwrap_or_default();
        let ruby_description =
            format!("{pcg_name} {pcg_version} (like ruby {ruby_version}){revision} [{platform}]");
        // US-ASCII strings, as CRuby's (`rb_usascii_str_new_static`).
        let mut ruby_description = Value::string_usascii(ruby_description);
        let mut ruby_engine = Value::string_usascii_from_str("ruby");
        let mut ruby_version_val = Value::string_usascii_from_str(&ruby_version);
        let mut ruby_engine_version = Value::string_usascii_from_str(&ruby_version);
        let mut ruby_platform = Value::string_usascii_from_str(platform);
        // The release date of the pinned CRuby, written next to its
        // `.ruby-version` by `bin/vendor-ruby-stdlib`, so it moves with
        // `RUBY_VERSION`. CRuby's copyright line ends in the release year.
        let release_date = RUBY_RELEASE_DATE.trim();
        let mut ruby_copyright = Value::string_usascii(format!(
            "ruby - Copyright (C) 1993-{} Yukihiro Matsumoto",
            &release_date[..4]
        ));
        let mut ruby_release_date = Value::string_usascii_from_str(release_date);
        let mut ruby_revision = Value::string_usascii_from_str(git_revision.unwrap_or("monoruby"));
        let ruby_patchlevel = Value::integer(0);

        for v in [
            &mut ruby_description,
            &mut ruby_engine,
            &mut ruby_version_val,
            &mut ruby_engine_version,
            &mut ruby_platform,
            &mut ruby_copyright,
            &mut ruby_release_date,
            &mut ruby_revision,
        ] {
            v.set_frozen();
        }

        globals.set_constant_by_str(OBJECT_CLASS, "RUBY_DESCRIPTION", ruby_description);
        globals.set_constant_by_str(OBJECT_CLASS, "RUBY_ENGINE", ruby_engine);
        globals.set_constant_by_str(OBJECT_CLASS, "RUBY_VERSION", ruby_version_val);
        globals.set_constant_by_str(OBJECT_CLASS, "RUBY_ENGINE_VERSION", ruby_engine_version);
        globals.set_constant_by_str(OBJECT_CLASS, "RUBY_PLATFORM", ruby_platform);
        globals.set_constant_by_str(OBJECT_CLASS, "RUBY_COPYRIGHT", ruby_copyright);
        globals.set_constant_by_str(OBJECT_CLASS, "RUBY_RELEASE_DATE", ruby_release_date);
        globals.set_constant_by_str(OBJECT_CLASS, "RUBY_REVISION", ruby_revision);
        globals.set_constant_by_str(OBJECT_CLASS, "RUBY_PATCHLEVEL", ruby_patchlevel);

        // Ruby 4.0's `Ruby` module, which has every RUBY_* constant
        // under its name without the prefix: `builtins/startup.rb`
        // defines those, as the same objects.
        globals.define_toplevel_module("Ruby");

        globals
    }

    pub fn new_test() -> Self {
        // The integration tests were written against the old thresholds:
        // `run_test` runs a snippet 25 times and expects the methods in it
        // compiled by then. (The crate's own unit tests keep their lower
        // `cfg(test)` values.)
        #[cfg(not(test))]
        crate::codegen::set_jit_thresholds(20, 100);
        Self::pin_test_nss_to_files();
        let mut globals = Globals::new(1, false, true);
        // The reference CRuby is spawned with `-E UTF-8`; pin this side
        // to match, or a test host with no `LANG` would compare a
        // locale-escaped `#inspect` against an unescaped one. See
        // `encoding::set_default_external_utf8`.
        crate::builtins::encoding::set_default_external_utf8(&mut globals);
        globals
    }

    /// On glibc hosts, pin the test process's passwd/group NSS lookups
    /// to the `files` service. The differential tests probe nonexistent
    /// users and groups (`Etc.getpwnam` errors, `~no_such_user`
    /// expansion, `Process.groups=` by unknown name), and any NSS
    /// service listed after `files` turns each such miss into that
    /// service's timeout — WSL2's nss-systemd waits out systemd's
    /// 45-second varlink timeout per miss, which alone put five tests
    /// at 90-136 s. Existing entries resolve from `files` identically;
    /// only the miss path changes, only inside this process (the
    /// host's nsswitch.conf is untouched), and only for test Globals.
    /// Must run before the process's first passwd/group lookup — glibc
    /// parses nsswitch.conf once per database on first use.
    #[cfg(all(target_os = "linux", target_env = "gnu"))]
    fn pin_test_nss_to_files() {
        static ONCE: std::sync::Once = std::sync::Once::new();
        ONCE.call_once(|| {
            unsafe extern "C" {
                fn __nss_configure_lookup(
                    dbname: *const std::ffi::c_char,
                    string: *const std::ffi::c_char,
                ) -> std::ffi::c_int;
            }
            // SAFETY: both arguments are valid NUL-terminated C strings;
            // the glibc extension only records the override.
            unsafe {
                __nss_configure_lookup(c"passwd".as_ptr(), c"files".as_ptr());
                __nss_configure_lookup(c"group".as_ptr(), c"files".as_ptr());
            }
        });
    }

    #[cfg(not(all(target_os = "linux", target_env = "gnu")))]
    fn pin_test_nss_to_files() {}

    pub fn locals_len(&self, func_id: FuncId) -> usize {
        match self.store[func_id].kind {
            FuncKind::ISeq(info) => self.store[info].locals.len(),
            _ => 0,
        }
    }

    pub fn run(&mut self, code: impl Into<Vec<u8>>, path: &std::path::Path) -> Result<Value> {
        self.run_with_requires(&[], code, path)
    }

    ///
    /// Run *code* after `require`-ing each library in *requires* (the
    /// command-line `-r` option).
    ///
    /// The libraries are required inside the same `Executor` that runs
    /// *code*, so any `at_exit` handlers they register are drained exactly
    /// once — after *code* finishes — rather than at the end of a separate
    /// run. *code* itself is left untouched (nothing is prepended), so a
    /// source-encoding magic comment stays on its first line.
    ///
    pub fn run_with_requires(
        &mut self,
        requires: &[String],
        code: impl Into<Vec<u8>>,
        path: &std::path::Path,
    ) -> Result<Value> {
        self.run_program(requires, "", code, path, false)
    }

    /// Write the report of the uncaught `err` through `$stderr` when the
    /// program replaced it, as CRuby's `rb_write_error_str` does (only
    /// the original `STDERR` is written to fd 2 directly, #2253). Answers
    /// whether it did; the caller then reports nothing itself. The causes
    /// in `shown` are left out, and those the report shows join them
    /// ([`MonorubyErr::show_error_message_and_unshown_causes`]).
    pub(crate) fn report_through_replaced_stderr(
        &mut self,
        executor: &mut Executor,
        err: &MonorubyErr,
        shown: &mut Vec<u64>,
    ) -> bool {
        if matches!(
            err.kind(),
            MonorubyErrKind::SystemExit(_)
                | MonorubyErrKind::MethodReturn(..)
                | MonorubyErrKind::BlockBreak(..)
        ) {
            return false;
        }
        let Some(stderr) = self.get_gvar(IdentId::get_id("$stderr")) else {
            return false;
        };
        if stderr
            .try_rvalue()
            .is_some_and(|rv| rv.ty() == ObjTy::IO)
            && matches!(stderr.as_io_inner().kind(), crate::rvalue::io::IoKind::Stderr)
        {
            return false;
        }
        let report = err.render_report(&self.store, shown);
        let report = match String::from_utf8(report) {
            Ok(s) => Value::string(s),
            Err(e) => Value::bytes(e.into_bytes()),
        };
        executor.temp_push(report);
        let _ = executor.invoke_method_inner(
            self,
            IdentId::get_id("write"),
            stderr,
            &[report],
            None,
            None,
        );
        crate::rvalue::io::flush_open_files();
        crate::rvalue::io::flush_std_streams();
        true
    }

    /// Report the uncaught exception `err` the program (or a forked
    /// child's block) ends with, through `$stderr` where the program
    /// replaced it, and answer the signal the process is to die of when
    /// `err` is a signal exception. CRuby's `exiting_split` and
    /// `rb_ec_error_print`: a plain `SignalException` has no report, any
    /// subclass (`Interrupt`) has one.
    fn report_uncaught(&mut self, executor: &mut Executor, err: &MonorubyErr) -> Option<i32> {
        let signal = err.signal_exception_signo(&self.store);
        if signal.is_none_or(|(_, is_interrupt)| is_interrupt)
            && !self.report_through_replaced_stderr(executor, err, &mut vec![])
        {
            err.show_error_message_and_all_loc(&self.store);
        }
        signal.map(|(signo, _)| signo)
    }

    /// The main thread has run to its end with a signal still pending:
    /// its handler ran after the last poll point the program reached (a
    /// native method with none in it, a blocking syscall the signal just
    /// missed). Convert it now, before the exit sequence, as CRuby checks
    /// its interrupts on entering `rb_ec_cleanup`: a trap handler runs,
    /// and a signal with the default disposition becomes the
    /// `SignalException` the process then dies of — instead of an exit
    /// with status 0 that the sender of a `SIGTERM` does not expect
    /// (#2816).
    fn deliver_signals_at_exit(
        &mut self,
        executor: &mut Executor,
        res: Result<Value>,
    ) -> Result<Value> {
        let Ok(v) = res else {
            return res;
        };
        if !crate::codegen::signal_table::has_pending_signals() {
            return Ok(v);
        }
        // A trap handler is Ruby: the result is in a Rust local only.
        let root_len = executor.temp_len();
        executor.temp_push(v);
        let delivered = crate::executor::execute_gc(executor, self);
        executor.temp_clear(root_len);
        match delivered {
            Some(_) => Ok(v),
            None => Err(executor.take_error()),
        }
    }

    /// End a `fork { ... }` child once its block has returned or raised.
    /// The block's end is the end of the child's main thread, so the
    /// child goes through the process exit sequence — the `at_exit`
    /// handlers, the uncaught error's report, the remaining threads, the
    /// `ObjectSpace` finalizers, the stream flush — with the status rules
    /// of [`Globals::run_with_prelude`] and `main::handle_error`: a
    /// `SystemExit` keeps its status, an uncaught error exits with 1
    /// after its report (a signal exception kills the child *as that
    /// signal*, so the parent's `$?` sees a signal death), and a status
    /// the handlers choose overrides the block's.
    pub(crate) fn exit_forked_child(&mut self, executor: &mut Executor, res: Result<Value>) -> ! {
        let res = self.deliver_signals_at_exit(executor, res);
        // Root the error's Values across the handlers (see
        // `run_with_prelude`), and expose the exception as `$!`, the
        // SystemExit of an `exit` included.
        let root_len = executor.temp_len();
        if let Err(err) = &res {
            err.for_each_value(|v| executor.temp_push(v));
            executor.set_error(err.clone());
            let err_val = executor.take_ex_obj(self);
            executor.set_errinfo(err_val);
        }
        let by_handlers = executor.run_at_exit_handlers(self);
        let (mut signal, handler_status) = match by_handlers {
            Some(ExitBy::Signal(signo)) => (Some(signo), None),
            Some(ExitBy::Status(status)) => (None, Some(status)),
            None => (None, None),
        };
        // The threads the block started end before its error is reported.
        crate::scheduler::terminate_all(executor, self);
        let status = match &res {
            Ok(_) => 0,
            Err(err) => match err.kind() {
                MonorubyErrKind::SystemExit(status) => *status as i32,
                _ => {
                    if let Some(obj) = err.original {
                        MonorubyErr::render_report_messages(executor, self, obj);
                    }
                    if let Some(signo) = self.report_uncaught(executor, err) {
                        signal = Some(signo);
                    }
                    1
                }
            },
        };
        executor.run_finalizers(self);
        crate::rvalue::io::flush_open_files();
        executor.temp_clear(root_len);
        if let Some(signo) = signal {
            crate::rvalue::io::flush_std_streams();
            crate::executor::terminate_with_signal(signo);
        }
        crate::rvalue::io::finish_std_streams();
        std::process::exit(handler_status.unwrap_or(status))
    }

    ///
    /// Like [`Globals::run_with_requires`], but first evaluates
    /// *prelude* (Ruby source synthesized from command-line switches:
    /// `Warning[:...]` category overrides, `-E`/`-U`/`-K` encoding
    /// defaults, `-0`/`-l`/`-F` separator globals, …) inside the same
    /// `Executor`, before the `-r` requires and the script itself.
    /// An empty *prelude* is skipped entirely.
    ///
    /// This is the entry of the `monoruby` binary: an uncaught exception
    /// is **reported here**, at the place of the exit sequence CRuby
    /// reports it at, and what comes back is the `SystemExit` the process
    /// then ends with. [`Globals::run`] hands the exception back instead.
    ///
    pub fn run_with_prelude(
        &mut self,
        requires: &[String],
        prelude: &str,
        code: impl Into<Vec<u8>>,
        path: &std::path::Path,
    ) -> Result<Value> {
        self.run_program(requires, prelude, code, path, true)
    }

    /// Run a program and its exit sequence. With `report`, the program's
    /// uncaught exception is reported in the sequence and the answer is a
    /// `SystemExit`; without, the caller gets the exception itself
    /// (reported only where the program replaced `$stderr`, which has to
    /// be written to while Ruby can still run).
    fn run_program(
        &mut self,
        requires: &[String],
        prelude: &str,
        code: impl Into<Vec<u8>>,
        path: &std::path::Path,
        report: bool,
    ) -> Result<Value> {
        let code: Vec<u8> = code.into();
        let program_name = path.to_string_lossy().to_string();
        // Declared first, so dropped after the executor.
        let _forget = crate::builtins::fiddle::ForgetRunning;
        let mut executor = Executor::init(self, &program_name)?;
        executor.init_stack_limit(self);
        #[cfg(feature = "prof")]
        crate::prof::start(&executor);
        let res = (|| {
            if !prelude.is_empty() {
                executor.exec_script(
                    self,
                    prelude.as_bytes().to_vec(),
                    std::path::Path::new("<internal:cli>"),
                )?;
            }
            for lib in requires {
                executor.require(self, std::path::Path::new(lib), false)?;
            }
            executor.exec_main_script(self, code, path)
        })();
        let res = self.deliver_signals_at_exit(&mut executor, res);
        // The compiled program is at its largest here: everything the
        // script's `def`s produced is in the store, and nothing has been
        // released. `Kernel#exit` leaves through `std::process::exit`, so
        // this cannot wait for `main` to return.
        if std::env::var_os("MONORUBY_STORE_STATS").is_some() {
            eprint!("{}", self.store.memory_report());
            eprint!("{}", crate::alloc::malloc_trigger_report());
        }
        // Run `at_exit` handlers and `ObjectSpace` finalizers before the
        // process leaves. This must happen even when `res` is a
        // `SystemExit` (raised by `Kernel#exit`) or an uncaught
        // exception — CRuby runs both on any normal-ish termination.
        // `Kernel#exit!` / `Process.exit!` bypass this by calling
        // `std::process::exit` directly and never returning here.
        //
        // The exception the script ends with is visible to the handlers
        // as `$!` (CRuby: at_exit blocks inspect the dying exception),
        // and that includes the SystemExit of `exit`, `abort` and a
        // killed main thread: `$!.status` in a handler is how a library
        // tells a failing exit from a clean one (#3336). The
        // unwind-time `$!` is restored afterwards — the top-level report
        // re-materializes the exception and derives its implicit cause
        // from it, so the handler-time materialization must not replace it.
        let unwind_errinfo = executor.errinfo();
        // The main script's frame is gone by now, so the only thing that
        // still refers to its result — and, once the block below replaces
        // `$!`, to the unwind-time errinfo — is a Rust local, which the
        // collector does not scan. Everything from here down to the
        // exception materialization runs arbitrary Ruby: `at_exit` blocks,
        // `ObjectSpace` finalizers, and the ensure clauses of the threads
        // `terminate_all` kills. Every allocation in there is a safepoint,
        // so both have to be rooted on the temp stack for that stretch;
        // otherwise a collection sweeps them and the caller is handed a
        // recycled cell.
        //
        // `Tempfile` is the everyday way in: it registers a finalizer, so
        // any script that opens one runs Ruby after its own result has
        // been computed. Found by gc-stress, which collects at every
        // safepoint and so hits this on the first allocation a finalizer
        // makes.
        //
        // An `Err` carries `Value`s of its own — the re-raised exception
        // object, an explicit `cause:`, a kind's payload, a NoMethodError
        // receiver, a KeyError's receiver and key — and they are in the
        // same Rust local, so they need the same rooting. The
        // materialization below happens to cover most of them while the
        // handlers run (it hangs them off the exception object it puts in
        // `$!`), but that lapses at the `set_errinfo` restore, with
        // `terminate_all` still to run Ruby and the report below still to
        // dereference them. Root them outright instead of relying on that.
        let root_len = executor.temp_len();
        if let Ok(v) = &res {
            executor.temp_push(*v);
        }
        executor.temp_push(unwind_errinfo);
        if let Err(err) = &res {
            err.for_each_value(|v| executor.temp_push(v));
            executor.set_error(err.clone());
            let err_val = executor.take_ex_obj(self);
            executor.set_errinfo(err_val);
        }
        let by_handlers = executor.run_at_exit_handlers(self);
        executor.set_errinfo(unwind_errinfo);
        // CRuby kills the remaining threads *after* the `at_exit`
        // handlers and *before* the uncaught-exception report: each
        // runs the ensure clauses of its current fiber chain (never of
        // suspended fibers) on the way out.
        crate::scheduler::terminate_all(&mut executor, self);
        // The report of the program's own error comes here
        // (`rb_ec_cleanup`'s third step): after the handlers' own reports
        // and the threads' ensure clauses, and before the finalizers and
        // the last flush of `$stdout` (#3357).
        //
        // An uncaught exception is materialized into its Ruby object
        // first: this runs the implicit `$!` cause chaining and hangs the
        // object off the error (`original`), so the report can show a
        // custom string backtrace and walk the `#cause` chain. Each
        // exception's `#detailed_message` gives the report's text (the
        // object is rooted across it). A replaced `$stderr` gets the
        // report through its `write` (#2253). Control-flow pseudo-errors
        // and `SystemExit` keep their dedicated handling in
        // `main::handle_error`.
        let mut signal = None;
        let mut unreported = None;
        let res = match res {
            Err(err)
                if !matches!(
                    err.kind(),
                    MonorubyErrKind::SystemExit(_)
                        | MonorubyErrKind::MethodReturn(..)
                        | MonorubyErrKind::BlockBreak(..)
                ) =>
            {
                executor.set_error(err);
                let obj = executor.take_ex_obj(self);
                executor.temp_push(obj);
                MonorubyErr::render_report_messages(&mut executor, self, obj);
                let err =
                    MonorubyErr::new_from_exception(obj.is_exception().unwrap()).with_original(obj);
                if report {
                    signal = self.report_uncaught(&mut executor, &err);
                } else if !self.report_through_replaced_stderr(&mut executor, &err, &mut vec![]) {
                    unreported = Some(err);
                }
                Err(MonorubyErr::new(MonorubyErrKind::SystemExit(1), "exit"))
            }
            other => other,
        };
        // And the `ObjectSpace` finalizers run last, once no other
        // thread can still be using the objects.
        executor.run_finalizers(self);
        crate::rvalue::io::flush_open_files();
        crate::rvalue::io::finish_std_streams();
        #[cfg(any(feature = "profile", feature = "jit-log"))]
        self.show_stats();
        #[cfg(feature = "prof")]
        crate::prof::finish(self);
        #[cfg(feature = "gc-log")]
        {
            alloc::ALLOC.with(|alloc| {
                let alloc = alloc.borrow();
                eprintln!("garbage collector profile:");
                eprintln!("total allocated objects: {}", alloc.total_allocated());
                eprintln!("total gc executed count: {}", alloc.total_gc_counter());
                eprintln!("  minor gc count:        {}", alloc.minor_gc_count());
                eprintln!("  major gc count:        {}", alloc.major_gc_count());
                eprintln!("old-gen objects:         {}", alloc.old_count_popcount());
                eprintln!("live objects (last gc):  {}", alloc.live_count());
                eprintln!("free list (last gc):     {}", alloc.free_count());
                eprintln!("active pages:            {}", alloc.pages_len());
                eprintln!("empty pages (resident):  {}", alloc.empty_page_count() - alloc.released_page_count());
                eprintln!("empty pages (released):  {}", alloc.released_page_count());
                eprintln!("total released pages:    {}", alloc.total_released_pages());
            });
            alloc::malloc_stats::dump();
        }
        // Nothing Ruby-level runs past this point, so the roots taken
        // before the exit handlers can go.
        executor.temp_clear(root_len);
        // How the process ends is chosen by the last error of the exit
        // sequence, where there was one (a `SystemExit` raised there, or
        // status 1 after an uncaught exception), over the script's own
        // end, and a signal exception among the two kills the process,
        // the script's first (`rb_ec_cleanup`).
        let res = match by_handlers {
            Some(ExitBy::Signal(signo)) => {
                signal = signal.or(Some(signo));
                res
            }
            Some(ExitBy::Status(status)) => {
                // What is left unreported is a non-local exit that went
                // astray.
                if let Err(err) = res
                    && !matches!(err.kind(), MonorubyErrKind::SystemExit(_))
                {
                    err.show_error_message_and_all_loc(&self.store);
                }
                Err(MonorubyErr::new(
                    MonorubyErrKind::SystemExit(status as i64),
                    "exit",
                ))
            }
            None => res,
        };
        if let Some(signo) = signal {
            crate::executor::terminate_with_signal(signo);
        }
        // The exception a caller of `run` asked to get back.
        match unreported {
            Some(err) => Err(err),
            None => res,
        }
    }

    pub(crate) fn compile_script_eval(
        &mut self,
        code: Vec<u8>,
        path: impl Into<PathBuf>,
        caller_cfp: Cfp,
        receiver_class: Option<ClassId>,
        lineno: i64,
        src_encoding: Option<String>,
    ) -> Result<FuncId> {
        let line_offset = lineno - 1;
        // Eval'd code compiled against a live frame can reach raw
        // parameter slots anywhere on the caller's outer chain (e.g. a
        // zsuper reading the mother method's rest/kwrest), so no lazy
        // `(...)`-forwarding marker may be left pending in any frame it
        // could observe.
        crate::codegen::runtime::materialize_lazy_forwarding(self, caller_cfp);
        // Walk the CFP chain to find the nearest *iseq* (Ruby) frame.
        // `Module#class_eval` / `instance_eval` / `Kernel#eval` may be
        // invoked indirectly through builtin frames (mspec, helpers
        // written in Rust, …), so the immediate caller often isn't a
        // Ruby method itself. CRuby's `rb_eval_string` likewise looks
        // up the nearest cref/binding rather than failing at the first
        // C frame.
        //
        // Side-effect note: only the *outer scope* (lexical
        // ancestors + visible locals) is taken from this iseq;
        // arguments, self, and the lexical-class override (`class_eval`
        // pushing the receiver as the eval cref) come from the caller
        // we were originally given.
        let outer = {
            let mut frame = Some(caller_cfp);
            loop {
                match frame {
                    Some(cfp) => match self.store[cfp.lfp().func_id()].is_iseq() {
                        Some(iseq) => break Some(iseq),
                        None => frame = cfp.prev(),
                    },
                    None => break None,
                }
            }
        };
        let outer = match outer {
            Some(iseq) => iseq,
            None => {
                return Err(MonorubyErr::runtimeerr(
                    "eval requires a Ruby method context",
                ));
            }
        };
        let external_context = self.store.scoped_locals(outer);

        match crate::parser::parse_program_eval(
            code,
            path,
            Some(&external_context),
            line_offset,
            src_encoding,
        ) {
            Ok(result) => {
                let fid =
                    bytecodegen::bytecode_compile_eval(
                    self,
                    result,
                    outer,
                    Loc::default(),
                    None,
                    crate::coverage::UnitKind::Eval,
                )?;
                if let Some(class_id) = receiver_class {
                    // The receiver is pushed *onto* the eval site's own
                    // nesting, not in place of it: CRuby resolves a
                    // constant in `Mod.module_eval "Lookup"` through the
                    // receiver first and then the caller's lexical
                    // scope. A block carries no nesting of its own, so
                    // take its mother's.
                    let mut ctx = {
                        let mut iseq = outer;
                        if self.store[iseq].lexical_context.is_empty() {
                            iseq = self.store[iseq].mother().0;
                        }
                        self.store[iseq].lexical_context.clone()
                    };
                    ctx.push(class_id);
                    if let Some(info) = self.store.iseq_mut(fid) {
                        info.set_lexical_context(ctx);
                        // A receiver-anchored eval (`class_eval` /
                        // `instance_eval` with a string) defines
                        // methods on its receiver through the runtime
                        // cref, not at the eval site.
                        info.is_eval = false;
                    }
                }
                #[cfg(feature = "emit-bc")]
                self.dump_bc();
                Ok(fid)
            }
            Err(err) => Err(err),
        }
    }

    /// Returns the byte offset of the source's `DATA` content (just past
    /// its `__END__` line) when present — used by the main-script runner;
    /// other callers ignore it.
    pub fn compile_script_binding(
        &mut self,
        code: Vec<u8>,
        path: impl Into<PathBuf>,
        binding: Binding,
        lineno: i64,
        src_encoding: Option<String>,
    ) -> Result<Option<usize>> {
        self.compile_script_binding_inner(code, path, binding, lineno, src_encoding, false)
    }

    /// `compile_script_binding` for the *main script* run inside
    /// TOPLEVEL_BINDING (`Executor::exec_main_script`). The compiled body
    /// gets a method-style, proc-method Meta — like a `define_method`
    /// body — so a toplevel `return` (bare or from a block) unwinds to
    /// the script frame and terminates the script, instead of walking the
    /// binding's outer chain to a frame that is not on the stack and
    /// raising LocalJumpError.
    pub(crate) fn compile_main_script_binding(
        &mut self,
        code: Vec<u8>,
        path: impl Into<PathBuf>,
        binding: Binding,
    ) -> Result<Option<usize>> {
        self.compile_script_binding_inner(code, path, binding, 1, None, true)
    }

    fn compile_script_binding_inner(
        &mut self,
        code: Vec<u8>,
        path: impl Into<PathBuf>,
        binding: Binding,
        lineno: i64,
        src_encoding: Option<String>,
        main_style: bool,
    ) -> Result<Option<usize>> {
        let line_offset = lineno - 1;
        let outer_fid = binding.outer_fid();
        if self.store[outer_fid].is_iseq().is_none() {
            return Err(MonorubyErr::runtimeerr(
                "eval with binding requires a Ruby method context",
            ));
        }
        // The scope this eval body compiles under. A binding that has
        // already hosted an eval carries its own frame; new code compiles
        // as a CHILD of that frame's iseq, so the locals earlier evals
        // introduced resolve through the outer chain (depth >= 1) into the
        // frame they were born in. They must NOT be re-declared as the new
        // fid's own locals: that came with a value copy into a fresh frame,
        // and any other Binding sharing the old frame (`#dup`) kept seeing
        // the stale copy (#1067).
        let outer = match binding.func_id() {
            Some(fid) => self.store[fid].as_iseq(),
            None => self.store[outer_fid].as_iseq(),
        };
        let external_context = self.store.scoped_locals(outer);

        let (fid, data_offset) = match crate::parser::parse_program_binding(
            code,
            path,
            None,
            Some(&external_context),
            line_offset,
            src_encoding,
            main_style,
        ) {
            Ok(res) => {
                let data_offset = res.data_offset;
                // The main script runs as an eval of the top-level binding,
                // but is covered as the file it is.
                let kind = if main_style {
                    crate::coverage::UnitKind::Script
                } else {
                    crate::coverage::UnitKind::Eval
                };
                let res = bytecodegen::bytecode_compile_eval(
                    self,
                    res,
                    outer,
                    Loc::default(),
                    None,
                    kind,
                );
                #[cfg(feature = "emit-bc")]
                self.dump_bc();
                res.map(|fid| (fid, data_offset))
            }
            Err(err) => Err(err),
        }?;
        if main_style {
            self.store[fid].set_method_style();
            self.store[fid].set_proc_method();
            // Backtraces must label the main script `<main>`, not
            // `block in <main>` (see `func_description`).
            self.store[fid].set_name(IdentId::_MAIN);
        }
        self.new_binding_frame(fid, binding.self_val(), binding);
        Ok(data_offset)
    }

    pub(crate) fn get_func_data(&mut self, func_id: FuncId) -> &FuncData {
        let info = &self.store[func_id];
        assert!(info.codeptr().is_some());
        info.data_ref()
    }

    ///
    /// Set GC enable flag.
    ///
    /// ### return
    /// GC enable flag before set.
    ///
    pub fn gc_enable(flag: bool) -> bool {
        alloc::set_gc_enabled(flag);
        alloc::ALLOC.with(|alloc| {
            let old = alloc.borrow().gc_enabled;
            alloc.borrow_mut().gc_enabled = flag;
            old
        })
    }

    /// Push monoruby's own stdout buffer out to the kernel.
    ///
    /// `Kernel#puts` / `#print` and `$stdout.write` share that one buffer,
    /// so their output can never be reordered relative to each other —
    /// which a second, Rust-side writer over the same fd would allow.
    pub fn write_stdout(&mut self, bytes: &[u8]) -> Result<()> {
        crate::rvalue::io::write_stdout(bytes, &self.store)
    }

    pub fn print_value(&mut self, val: Value) -> Result<()> {
        if let Some(s) = val.is_rstring() {
            crate::rvalue::io::write_stdout(&s, &self.store)
        } else {
            let v = val.to_s(&self.store).into_bytes();
            crate::rvalue::io::write_stdout(&v, &self.store)
        }
    }

    // Handling global variables.
    //
    // The plain `set_gvar` / `get_gvar` methods skip hooks and directly touch
    // `Simple` entries. They are used for call sites that assign to pre-known
    // plain globals like `$0`, `$*`, `$!`, where hooking is not involved.
    //
    // The hook-aware entry point is [`GvarTable::get`] / [`GvarTable::set`],
    // which takes `&mut Executor` and is used by the bytecode/JIT runtime
    // trampolines for `LoadGvar` / `StoreGvar`.

    pub fn set_gvar(&mut self, name: IdentId, val: Value) {
        self.gvars.set_simple(name, val);
    }

    /// Reading a simple global needs no interpreter — only the hooked
    /// variables do — so this takes `&self`, which is what lets the
    /// encoding resolvers read `$DEFAULT_EXTERNAL` / `$DEFAULT_INTERNAL`
    /// from a shared `Globals` (#1575).
    pub fn get_gvar(&self, name: IdentId) -> Option<Value> {
        self.gvars.get_simple(name)
    }

    /// Register a getter / setter pair for a global variable name.
    ///
    /// `setter == None` makes the variable read-only.
    pub fn define_hooked_variable(
        &mut self,
        name: IdentId,
        getter: GvarGetter,
        setter: Option<GvarSetter>,
    ) {
        self.gvars.define_hook(name, getter, setter);
    }

    /// Hand a global variable name to a native extension's getter and
    /// setter (`MrApi::gvar_hook`).
    pub fn define_native_gvar(&mut self, name: IdentId, hook: NativeGvar) {
        self.gvars.define_native_hook(name, hook);
    }

    /// Alias `new_name` to `old_name`: both names stand for the variable
    /// `old_name` stands for now. Fails while a `trace_var` hook of the
    /// variable that `new_name` leaves is running.
    pub fn alias_global_variable(&mut self, new_name: IdentId, old_name: IdentId) -> Result<()> {
        self.gvars.define_alias(new_name, old_name)
    }

    ///
    /// Create a new heap frame for *fid* and chain it onto *binding*.
    ///
    /// The frame's outer is the binding's current frame — or the captured
    /// caller frame for a binding that has not hosted an eval yet. Locals
    /// are NOT copied: earlier evals' locals stay in the frame they were
    /// born in and are reached through the outer chain, so every Binding
    /// sharing those frames (`#dup` / `#clone` copies the pointer) reads
    /// and writes the same storage (#1067). Only the locals this fid
    /// itself declares live in the new frame.
    fn new_binding_frame(&mut self, fid: FuncId, self_val: Value, mut binding: Binding) {
        let meta = self.store[fid].meta();
        let mut lfp = Lfp::heap_frame(self_val, meta);
        let outer = match binding.binding() {
            Some(prev) => prev,
            None => binding.outer_lfp(),
        };
        lfp.set_outer(Some(outer));
        binding.set_inner(lfp);
    }

    ///
    /// Create new heap frame with *fid* and *self_val*.
    ///
    /// local variables are copied from *binding_lfp* if any.
    ///
    pub fn new_heap_frame(
        &mut self,
        fid: FuncId,
        self_val: Value,
        binding_lfp: Option<Lfp>,
    ) -> Lfp {
        let meta = self.store[fid].meta();
        let mut lfp = Lfp::heap_frame(self_val, meta);
        if let Some(binding_lfp) = binding_lfp {
            lfp.set_outer(binding_lfp.outer());
            let locals_len = self.locals_len(binding_lfp.func_id());
            for i in SlotId(1)..SlotId(1) + locals_len {
                let v = binding_lfp.register(i);
                // SAFETY: Setting register values during frame initialization.
                // The slot index is within bounds (1..locals_len).
                unsafe { lfp.set_register(i, v) }
            }
        }
        lfp
    }

    // Handling library load path.

    pub fn get_load_path(&self) -> Value {
        self.load_path
    }

    /// Cap the number of backtrace frames printed for uncaught errors
    /// and `Exception#full_message` (`--backtrace-limit=N`).
    pub fn set_backtrace_limit(limit: i64) {
        BACKTRACE_LIMIT.store(limit, std::sync::atomic::Ordering::Relaxed);
    }

    /// The `RUBY_DESCRIPTION` string (e.g.
    /// `monoruby 0.3.0 (like ruby 4.0.9) (revision 9837586a6d) [x86_64-linux]`),
    /// printed by the `-v` / `--version` command-line switches.
    pub fn ruby_description(&self) -> String {
        self.top_string_constant("RUBY_DESCRIPTION")
            .unwrap_or_else(|| format!("{} {}", env!("CARGO_PKG_NAME"), env!("CARGO_PKG_VERSION")))
    }

    /// The `RUBY_COPYRIGHT` string, printed by `--copyright`.
    pub fn ruby_copyright(&self) -> String {
        self.top_string_constant("RUBY_COPYRIGHT")
            .unwrap_or_else(|| format!("{} - Copyright (C) monochrome", env!("CARGO_PKG_NAME")))
    }

    fn top_string_constant(&self, name: &str) -> Option<String> {
        self.store
            .get_constant_noautoload(OBJECT_CLASS, IdentId::get_id(name))
            .and_then(|v| {
                v.is_rstring_inner()
                    .map(|s| String::from_utf8_lossy(s.as_bytes()).into_owned())
            })
    }

    pub fn extend_load_path(&mut self, iter: impl Iterator<Item = String>) {
        self.load_path.as_array().extend(iter.map(Value::string));
    }

    /// Insert directories at the *front* of `$LOAD_PATH` (before the
    /// vendored-stdlib defaults), preserving the iterator's order.
    /// Used for `-I`, `RUBYOPT -I`, and `RUBYLIB`, which CRuby all
    /// places ahead of the built-in paths.
    pub fn prepend_load_path(&mut self, iter: impl Iterator<Item = String>) {
        let dirs: Vec<Value> = iter.map(Value::string).collect();
        self.load_path.as_array().insert_many(0, dirs);
    }

    pub(crate) fn get_loaded_features(&self) -> Value {
        self.loaded_features
    }

    /// Linear scan of `$LOADED_FEATURES` / `$"` for `path`. Used by
    /// `require` / autoload to skip files already loaded. Both the
    /// array entries and `path` are compared via their `OsStr` bytes
    /// so that Ruby-side `$".replace(...)` semantics are honoured.
    pub(crate) fn is_feature_loaded(&self, path: &std::path::Path) -> bool {
        let array = self.loaded_features.as_array();
        let mut index = self.loaded_features_index.borrow_mut();
        if (index.len, index.last) != LoadedFeatureIndex::shape_of(&array) {
            // Ruby moved the array out from under us (or this is the
            // first question asked). Re-derive the whole thing; our own
            // appends keep `len` in step, so this is not the common case.
            index.set.clear();
            for v in array.iter() {
                // `is_rstring_inner`, not `is_str`: this keys on bytes, so
                // running each entry through UTF-8 validation buys nothing
                // — and `is_str` answers `None` for an entry that is not
                // valid UTF-8, which silently dropped a path this was
                // meant to match.
                if let Some(s) = v.is_rstring_inner() {
                    index.set.insert(s.as_bytes().into());
                }
            }
            index.reconciled(&array);
        }
        index.set.contains(path.as_os_str().as_bytes())
    }

    /// Whether `require` finds *path* provided: listed in
    /// `$LOADED_FEATURES`, or a file some thread is in the middle of
    /// `require`ing. As in CRuby, a feature is listed only once its
    /// file has loaded successfully (`rb_provide_feature` after the
    /// load), so a file that is still running is known from the loading
    /// registry instead — which is how a nested or concurrent `require`
    /// of it is answered (`rb_feature_p` consults the loading table too).
    pub(crate) fn is_feature_provided(&self, path: &std::path::Path) -> bool {
        if self.is_feature_loaded(path) {
            return true;
        }
        // A scan by bytes while the map is small, which it nearly always
        // is (one entry per nested `require` under way): hashing a `Path`
        // (component by component, SipHash) for each of the several
        // lookups a `require` makes cost more than the walk.
        if self.loading_features.len() > 16 {
            return self.loading_features.contains_key(path);
        }
        let path = path.as_os_str().as_bytes();
        self.loading_features
            .keys()
            .any(|loading| loading.as_os_str().as_bytes() == path)
    }

    /// See `Kernel#__disable_host_gem_fallback`.
    pub(crate) fn disable_host_gem_fallback(&mut self) {
        self.gem_lib_dirs.clear();
    }

    /// Append `path` to `$LOADED_FEATURES` if it isn't already
    /// present. Returns `true` if the path was newly added.
    pub(crate) fn add_loaded_feature(&mut self, path: &std::path::Path) -> bool {
        if self.is_feature_loaded(path) {
            return false;
        }
        let value = match path.to_str() {
            Some(path) => Value::string_from_str(path),
            // A file found under a name in another encoding: the bytes
            // it has, in the encoding of the feature that named it.
            None => Value::string_from_source_bytes(
                path.as_os_str().as_bytes(),
                self.feature_path_encoding
                    .unwrap_or(crate::value::Encoding::UTF8),
            ),
        };
        let mut array = self.loaded_features.as_array();
        array.push(value);
        // Keep the index in step rather than letting the length change
        // force a rebuild: every `require` lands here, so a rebuild per
        // append would be the quadratic walk this index replaces.
        let mut index = self.loaded_features_index.borrow_mut();
        index.set.insert(path.as_os_str().as_bytes().into());
        index.reconciled(&array);
        true
    }

    /// Whether *path* is a file this thread is in the middle of
    /// `require`ing (directly or for an autoload). A file `load` runs
    /// does not count: it provides no feature, in CRuby either.
    pub(crate) fn is_loading_here(&self, path: &std::path::Path) -> bool {
        self.loading_features
            .get(path)
            .is_some_and(|&loader| loader == crate::scheduler::current_thread_id())
    }

    /// Whether a file named `stem` (extension aside) is among the files
    /// this thread is `require`ing. A cheap pre-check for
    /// `autoload_feature_in_flight`: nearly every autoload is asked
    /// about while no file of its name is running.
    pub(crate) fn is_loading_stem_here(&self, stem: &std::ffi::OsStr) -> bool {
        if self.loading_features.is_empty() {
            return false;
        }
        let me = crate::scheduler::current_thread_id();
        self.loading_features
            .iter()
            .any(|(path, &loader)| loader == me && path.file_stem() == Some(stem))
    }

    /// The encoding of the path String CRuby makes for a file named by
    /// a String in *enc* once it has expanded the name (#2090): *enc*
    /// itself, except that `rb_file_expand_path` gives a US-ASCII or
    /// BINARY name the filesystem encoding, which is
    /// `Encoding.default_external` on Linux and macOS.
    pub(crate) fn expanded_path_encoding(
        &self,
        enc: crate::value::Encoding,
    ) -> crate::value::Encoding {
        use crate::value::Encoding;
        match enc {
            Encoding::UsAscii | Encoding::Ascii8 => self
                .get_gvar(IdentId::GVAR_DEFAULT_EXTERNAL)
                .and_then(|v| self.encoding_of_object(v))
                .unwrap_or_else(crate::builtins::encoding::locale_encoding),
            enc => enc,
        }
    }

    pub(crate) fn current_source_path(&self, executor: &Executor) -> &std::path::Path {
        let source_func_id = executor.cfp().get_source_pos();
        let sourceinfo = &self.store.iseq(source_func_id).sourceinfo;
        // Prefer the load-time canonical path: `require_relative` (and
        // `__dir__`) must keep resolving against the file's real
        // directory even after a `Dir.chdir` invalidates a relative
        // main-script path.
        match &sourceinfo.absolute_path {
            Some(p) => p,
            None => &sourceinfo.path,
        }
    }

    /// ## ABI of JIT-compiled code.
    ///
    /// ### argument registers:
    ///  - rdi: number pf args
    ///
    /// ### global registers:
    ///  - rbx: &mut Interp
    ///  - r12: &mut Globals
    ///  - r13: pc (dummy for JIT-ed code)
    ///
    /// ## stack layout when just after the code is called
    /// ~~~text
    ///       +-------------+
    /// -0x00 | return addr | <- rsp
    ///       +-------------+
    /// -0x08 |  (old rbp)  |
    ///       +-------------+
    /// -0x10 |    meta     |
    ///       +-------------+
    /// -0x18 |     %0      |
    ///       +-------------+
    /// -0x20 | %1(1st arg) |
    ///       +-------------+
    ///       |             |
    /// ~~~~
    ///
    ///  - meta and arguments is set by caller.
    ///  - (old rbp) is to be set by callee.
    ///
    pub(crate) fn gen_wrapper(&mut self, func_id: FuncId) {
        CODEGEN.with(|codegen| self.gen_wrapper_with(&mut codegen.borrow_mut(), func_id));
    }

    ///
    /// [`Self::gen_wrapper`] for a caller that holds the code generator.
    ///
    /// A method whose body is not compiled yet (`Store::is_lazy`) has no
    /// wrapper of its own: its entry is the stub they all share
    /// (`Codegen::lazy_entry`), until the compile of the body comes back
    /// here for the real one.
    ///
    pub(crate) fn gen_wrapper_with(&mut self, codegen: &mut Codegen, func_id: FuncId) {
        if self.store.is_lazy(func_id) {
            let (entry, codeptr) = codegen.lazy_entry();
            self.store[func_id].set_entry(entry, codeptr);
            return;
        }
        #[cfg(feature = "perf")]
        let pair = codegen.get_address_pair();
        let entry = codegen.gen_wrapper(self, func_id);
        let codeptr = codegen.jit.get_label_address(&entry);
        self.store[func_id].set_entry(entry, codeptr);
        // Defined while C calls are traced: entered through the
        // traced stub as well.
        self.store.trace_native(func_id);
        #[cfg(feature = "perf")]
        {
            let info = codegen.get_wrapper_info(pair);
            self.store[func_id].set_wrapper_info(info);
        }
    }

    /// [`Store::duplicate_module`], with an entry for the methods it made.
    pub(crate) fn duplicate_module(&mut self, original: ClassId) -> Result<Module> {
        let (copy, funcs) = self.store.duplicate_module(original);
        for func_id in funcs {
            self.gen_wrapper(func_id);
            // `Coverage` lists a method that is never called as well.
            let iseq = &self.store[self.store[func_id].as_iseq()];
            if let Some(LazyBody::Copy { covered: true }) = iseq.lazy.as_deref() {
                let name = self.store[func_id].name();
                bytecodegen::compile_lazy(self, func_id)?;
                if let Some(name) = name {
                    self.store
                        .coverage
                        .method_defined(func_id, copy.id(), name);
                }
            }
        }
        Ok(copy)
    }

    ///
    /// Move the interpreter to trace mode *level* (`Store::trace_level`;
    /// 0 leaves it). *cfp* is the running frame.
    ///
    /// Entering throws all compiled code away and turns every compiled
    /// frame on a stack into an interpreter frame, as the redefinition of
    /// a basic operation does for the code that inlined it
    /// (doc/tracepoint.md §5, doc/jit_invariants.md I7); leaving only puts
    /// the ordinary handlers back, and what is hot compiles again.
    ///
    pub(crate) fn set_trace_level(&mut self, cfp: Cfp, level: u8) {
        let current = self.store.trace_level;
        if current == level {
            return;
        }
        self.store.trace_level = level;
        CODEGEN.with(|codegen| {
            let mut codegen = codegen.borrow_mut();
            if current == 0 {
                let stale = self.store.evict_all_jit_code();
                // Before the hints go: the revert skips the frameless
                // wrapper of a hinted method by its hint.
                self.store.revert_evicted_entries(&mut codegen, &stale);
                let vm_entry = codegen.vm_entry();
                let vm_entry = codegen.jit.get_label_address(&vm_entry);
                self.store.trace_unhint(vm_entry);
                codegen.evict_compiled_frames(cfp);
            }
            codegen.set_trace_level(level);
            if level == 0 {
                self.store.trace_rehint();
            }
        });
    }

    ///
    /// Raise `:c_call` / `:c_return` (*on*) or stop.
    ///
    /// Every method written in Rust is then entered through the traced
    /// stub (`Store::trace_natives`), and every basic operation counts as
    /// redefined, so that the interpreter calls `Integer#+` or `Array#[]`
    /// rather than computing it, as CRuby does while C calls are traced.
    /// Nothing is compiled meanwhile: the events need trace mode
    /// (`TraceHooks::level`), which the caller has entered.
    ///
    pub(crate) fn set_native_trace(&mut self, on: bool) {
        if self.store.native_traced() == on {
            return;
        }
        CODEGEN.with(|codegen| {
            let mut codegen = codegen.borrow_mut();
            if on {
                let stub = codegen.native_trace_stub();
                self.store.trace_natives(stub);
            } else {
                self.store.untrace_natives();
            }
            codegen.set_bop_flags_traced(on);
        });
        self.store.set_basic_ops_traced(on);
    }

    pub(crate) fn class_version_inc() {
        CODEGEN.with(|codegen| codegen.borrow_mut().class_version_inc());
    }

    /// Move the VM's class-version word only — see
    /// `Codegen::vm_class_version_inc` for the obligation this leaves.
    pub(crate) fn vm_class_version_inc() {
        CODEGEN.with(|codegen| codegen.borrow_mut().vm_class_version_inc());
    }

    pub(crate) fn class_version() -> u32 {
        crate::vm::class_version()
    }

    /// The JIT's class-version word (see `JitModule::jit_class_version`).
    pub(crate) fn jit_class_version() -> u32 {
        CODEGEN.with(|codegen| codegen.borrow().jit_class_version())
    }

    /// Bump the global *constant* version counter, invalidating every
    /// JIT/VM constant lookup cache. Call this whenever the *resolution*
    /// of an existing constant might change without the constant itself
    /// being assigned — for example after `Module#include` /
    /// `Module#prepend` adds a new iclass to a class chain that earlier
    /// callers have already resolved against.
    ///
    /// This entry point has no constant *name* to attribute the change to,
    /// so it also bumps the per-name table's wildcard epoch — every unit's
    /// const salvage fast path is invalidated (see [`const_epoch`]).
    pub(crate) fn const_version_inc() {
        const_epoch::bump_wildcard();
        CODEGEN.with(|codegen| {
            let codegen = codegen.borrow();
            codegen.const_version_inc();
            codegen.jit_const_version_inc();
        });
    }

    pub(crate) fn const_version() -> u64 {
        CODEGEN.with(|codegen| codegen.borrow().const_version())
    }

    /// The version compiled units' const guards compare against (see
    /// `JitModule::jit_const_version`).
    pub(crate) fn jit_const_version() -> u64 {
        CODEGEN.with(|codegen| codegen.borrow().jit_const_version())
    }

    /// Define (or redefine) a constant. `Store::set_constant` invalidates
    /// what depends on *name* (`ClassInfoTable::const_name_changed`).
    pub fn set_constant(&mut self, class_id: ClassId, name: IdentId, val: Value) {
        self.store.set_constant(class_id, name, val);
    }

    pub fn remove_constant(&mut self, class_id: ClassId, name: IdentId) -> Option<Value> {
        self.const_name_changed(name);
        self[class_id].remove_constant(name)
    }
}

/// Per-name epochs for constant-cache salvage.
///
/// The global const version (a single counter read by every compiled
/// `GuardConstVersion`) moves on *any* constant event anywhere, so a guard
/// failure says nothing about whether the constants a unit actually folded
/// changed. This table refines that: every event that bumps the global
/// version also bumps the epoch of the constant *name* it touched (or the
/// wildcard, when the event has no single name — `include`/`prepend`).
/// A salvage attempt can then prove "none of the names this unit folded
/// were touched" without re-resolving anything.
///
/// Per interpreter like `CODEGEN`: each interpreter (one per test thread)
/// has its own table, mirroring the global version counter it refines.
pub(crate) mod const_epoch {
    use crate::IdentId;
    use crate::vm::{CONST_EPOCH_NAMES as NAMES, CONST_EPOCH_WILDCARD as WILDCARD};

    pub(crate) fn bump_name(name: IdentId) {
        NAMES.with_borrow_mut(|m| *m.entry(name).or_insert(0) += 1);
    }

    pub(crate) fn bump_wildcard() {
        WILDCARD.with(|w| w.set(w.get() + 1));
    }

    pub(crate) fn name_epoch(name: IdentId) -> u64 {
        NAMES.with_borrow(|m| m.get(&name).copied().unwrap_or(0))
    }

    pub(crate) fn wildcard() -> u64 {
        WILDCARD.with(|w| w.get())
    }
}

impl Globals {
    #[cfg(feature = "profile")]
    pub fn clear_stats(&mut self) {
        self.deopt_stats.clear();
        self.jit_class_unmatched_stats.clear();
        self.jit_recompile_count.clear();
        self.store.clear_stats();
    }

    #[cfg(feature = "profile")]
    pub fn countup_recompile(
        &mut self,
        func_id: FuncId,
        class_id: ClassId,
        reason: &RecompileReason,
    ) {
        match self
            .jit_recompile_count
            .get_mut(&(func_id, class_id, *reason))
        {
            Some(c) => *c += 1,
            None => {
                self.jit_recompile_count
                    .insert((func_id, class_id, *reason), 1);
            }
        };
    }
}

/// How many names `Globals::encoding_name_memo` keeps.
const ENCODING_NAME_MEMO_CAPA: usize = 256;

// `Encoding` objects ↔ `Encoding` values
impl Globals {
    /// Record that the constant object `obj` (an `Encoding::<NAME>`)
    /// stands for `enc`. Called by `init_encoding`; the object is kept
    /// alive from here on, since the record is keyed by its address.
    pub(crate) fn register_encoding_object(
        &mut self,
        obj: Value,
        enc: crate::value::rvalue::Encoding,
    ) {
        if self.encoding_of_object.insert(obj.id(), enc).is_none() {
            self.encoding_object_roots.push(obj);
        }
    }

    /// Drop the records of the objects `is_constant` does not answer
    /// for: `init_encoding` calls it once the constants are final, for
    /// an object made for a name and then replaced by another name's.
    pub(crate) fn retain_encoding_objects(&mut self, mut is_constant: impl FnMut(Value) -> bool) {
        self.encoding_object_roots.retain(|v| is_constant(*v));
        let roots = &self.encoding_object_roots;
        self.encoding_of_object
            .retain(|id, _| roots.iter().any(|v| v.id() == *id));
    }

    /// The objects with a record, for the test that every one of them
    /// is still an `Encoding` constant.
    #[cfg(test)]
    pub(crate) fn registered_encoding_objects(&self) -> (&[Value], usize) {
        (&self.encoding_object_roots, self.encoding_of_object.len())
    }

    /// The `Encoding` an `Encoding::<NAME>` constant object stands for,
    /// without touching its name.
    #[inline]
    pub(crate) fn encoding_of_object(&self, obj: Value) -> Option<crate::value::rvalue::Encoding> {
        if obj.is_packed_value() {
            return None;
        }
        self.encoding_of_object.get(&obj.id()).copied()
    }

    /// The memoized `Encoding::<NAME>` object for `enc`, if
    /// `String#encoding` has resolved it before.
    #[inline]
    pub(crate) fn cached_encoding_object(&self, enc: crate::value::rvalue::Encoding) -> Option<Value> {
        self.encoding_objects.get(&enc).copied()
    }

    pub(crate) fn cache_encoding_object(&mut self, enc: crate::value::rvalue::Encoding, obj: Value) {
        self.encoding_objects.insert(enc, obj);
    }

    /// `Encoding.list`, in index order.
    pub(crate) fn encoding_list(&self) -> &[Value] {
        &self.encoding_list
    }

    pub(crate) fn push_encoding(&mut self, obj: Value) {
        self.encoding_list.push(obj);
        self.encoding_name_memo.clear();
    }

    /// The encoding the name `name` resolved to before, when it was
    /// spelled exactly this way.
    #[inline]
    pub(crate) fn memoized_encoding_name(
        &self,
        name: &[u8],
    ) -> Option<crate::value::rvalue::Encoding> {
        if self.encoding_name_memo.is_empty() {
            return None;
        }
        self.encoding_name_memo.get(name).copied()
    }

    /// Remember that the name `name` resolved to `enc`.
    pub(crate) fn memoize_encoding_name(
        &mut self,
        name: Box<[u8]>,
        enc: crate::value::rvalue::Encoding,
    ) {
        // The names come from the program, so the table is bounded.
        if self.encoding_name_memo.len() < ENCODING_NAME_MEMO_CAPA {
            self.encoding_name_memo.insert(name, enc);
        }
    }

    /// The aliases added at run time, as `(alias, canonical name)`.
    pub(crate) fn encoding_aliases(&self) -> &[(String, String)] {
        &self.encoding_aliases
    }

    pub(crate) fn add_encoding_alias(&mut self, alias: String, canonical: String) {
        self.encoding_name_memo.clear();
        self.encoding_aliases.push((alias, canonical));
    }
}

// `Warning[]` categories
impl Globals {
    /// `Warning[category]` — CRuby's `rb_warning_category_enabled_p`.
    #[inline]
    pub fn warning_category_enabled(&self, category: WarningCategory) -> bool {
        self.warning_categories & category as u8 != 0
    }

    /// `Warning[category] = flag`.
    pub fn set_warning_category(&mut self, category: WarningCategory, flag: bool) {
        if flag {
            self.warning_categories |= category as u8;
        } else {
            self.warning_categories &= !(category as u8);
        }
    }
}

// Program arguments (`ARGV` / `$*` / the ARGF file queue)
impl Globals {
    /// The program-argument array. Both the `ARGV` constant and `$*`
    /// name this same object, and `ARGF` / `Kernel#gets` shift the file
    /// names to read off its front.
    pub fn argv(&self) -> Value {
        self.argv
    }

    /// Install the program-argument array, re-pointing the `ARGV`
    /// constant at it, `$*` (which reads through a hook), and the
    /// process-wide ARGF object's file queue.
    pub fn set_argv(&mut self, argv: Value) {
        self.argv = argv;
        self.set_constant_by_str(OBJECT_CLASS, "ARGV", argv);
        if let Some(mut argf) = self.argf
            && let Some(inner) = argf.try_argf_inner_mut()
        {
            inner.argv = argv;
        }
    }

    /// The `-i[extension]` switch: put the process-wide ARGF into
    /// in-place-edit mode (`""` = no backup files).
    pub fn set_argf_inplace(&mut self, ext: String) {
        if let Some(mut argf) = self.argf
            && let Some(inner) = argf.try_argf_inner_mut()
        {
            inner.inplace = Some(ext);
        }
    }
}

// Random generator
impl Globals {
    /// The exact Integer `srand` reports as the previous seed: the last
    /// explicitly given seed Value, or the system-initialized one.
    pub(crate) fn random_seed_value(&self) -> Value {
        self.random_seed_obj
    }

    /// Re-seed the global PRNG with an explicit Integer seed. Every word
    /// of the seed feeds the Mersenne Twister (CRuby `rand_init`);
    /// `exact` is also what the next `srand` reports back.
    pub(crate) fn random_init_with(&mut self, exact: Value) {
        self.random.seed_value(exact);
        self.random_seed_obj = exact;
    }

    pub(crate) fn random_init(&mut self, seed: Option<i64>) {
        match seed {
            Some(s) => self.random_init_with(Value::integer(s)),
            None => {
                let used = self.random.seed_entropy();
                self.random_seed_obj = Value::integer(used);
            }
        }
    }

    /// Uniform Float in `[0, 1)` (CRuby `genrand_real`, 53-bit).
    pub(crate) fn random_float(&mut self) -> f64 {
        self.random.next_real()
    }

    /// Uniform Float in `[0, 1]`, both ends included (CRuby
    /// `int_pair_to_real_inclusive` — inclusive float-range `rand`).
    pub(crate) fn random_float_inclusive(&mut self) -> f64 {
        self.random.next_real_inclusive()
    }

    /// Uniform integer in `[0, max]` (CRuby `rb_random_ulong_limited` —
    /// the draw `Array#shuffle` / `#sample` and integer `rand` use).
    pub(crate) fn random_ulong_limited(&mut self, max: u64) -> u64 {
        self.random.ulong_limited(max)
    }

    /// `rand(max)` for a positive integer `max`: uniform in `[0, max)`.
    pub(crate) fn random_rand_int(&mut self, max: &num::BigInt) -> Value {
        self.random.rand_int(max)
    }

    /// Run a draw helper against the global PRNG's generator.
    pub(crate) fn random_with_mt<R>(&mut self, f: impl FnOnce(&mut prng::Mt, &mut u64) -> R) -> R {
        self.random.with_mt(f)
    }

    pub(crate) fn random_fill_bytes(&mut self, dest: &mut [u8]) {
        self.random.fill_bytes(dest)
    }
}

#[cfg(test)]
mod tests {
    use crate::tests::*;

    // Compare to the Rust target, since the oracle Ruby may run on the
    // other side of a cross build.
    #[test]
    fn ruby_platform_matches_target() {
        let cpu = if cfg!(all(target_arch = "aarch64", target_os = "macos")) {
            "arm64"
        } else {
            std::env::consts::ARCH
        };
        assert_eq!(super::ruby_platform().split('-').next(), Some(cpu));
        run_test_no_result_check(
            r#"
            require "rbconfig"
            cpu = RUBY_PLATFORM.split("-").first
            raise unless Ruby::PLATFORM == RUBY_PLATFORM
            raise unless RbConfig::CONFIG["arch"] == RUBY_PLATFORM
            raise unless RbConfig::CONFIG["host_cpu"] == cpu
            raise unless RbConfig::MAKEFILE_CONFIG["target_cpu"] == cpu
            "#,
        );
    }

    #[cfg(all(target_os = "linux", target_arch = "aarch64"))]
    #[test]
    fn rbconfig_sizeof_uses_target_char_signedness() {
        run_test_no_result_check(
            r#"
            require "rbconfig/sizeof"
            raise unless RbConfig::LIMITS.values_at("CHAR_MIN", "CHAR_MAX") == [0, 255]
            raise if RbConfig::SIZEOF.key?("__float80")
            "#,
        );
    }

    #[test]
    fn ruby_constants() {
        // ruby/spec asserts every String-typed RUBY_* constant
        // returns true from `.frozen?`.
        // Ruby 4.0+ exposes a `Ruby` module that mirrors every
        // RUBY_* constant under a non-prefixed name. The mirrors
        // must share *object identity* with the top-level pair, so
        // `equal?` (not just `==`) succeeds.
        run_tests(&[
            r#"RUBY_VERSION.is_a?(String)"#,
            r#"RUBY_DESCRIPTION.is_a?(String)"#,
            r#"RUBY_ENGINE.is_a?(String)"#,
            r#"RUBY_ENGINE_VERSION.is_a?(String)"#,
            r#"RUBY_PLATFORM.is_a?(String)"#,
            r#"RUBY_COPYRIGHT.is_a?(String)"#,
            r#"RUBY_RELEASE_DATE.is_a?(String)"#,
            r#"RUBY_REVISION.is_a?(String)"#,
            r#"RUBY_PATCHLEVEL.is_a?(Integer)"#,
            r#"RUBY_VERSION.frozen?"#,
            r#"RUBY_DESCRIPTION.frozen?"#,
            r#"RUBY_ENGINE.frozen?"#,
            r#"RUBY_ENGINE_VERSION.frozen?"#,
            r#"RUBY_PLATFORM.frozen?"#,
            r#"RUBY_COPYRIGHT.frozen?"#,
            r#"RUBY_RELEASE_DATE.frozen?"#,
            r#"RUBY_REVISION.frozen?"#,
            r#"Ruby.is_a?(Module)"#,
            r#"Ruby::VERSION.equal?(RUBY_VERSION)"#,
            r#"Ruby::DESCRIPTION.equal?(RUBY_DESCRIPTION)"#,
            r#"Ruby::ENGINE.equal?(RUBY_ENGINE)"#,
            r#"Ruby::ENGINE_VERSION.equal?(RUBY_ENGINE_VERSION)"#,
            r#"Ruby::PLATFORM.equal?(RUBY_PLATFORM)"#,
            r#"Ruby::COPYRIGHT.equal?(RUBY_COPYRIGHT)"#,
            r#"Ruby::RELEASE_DATE.equal?(RUBY_RELEASE_DATE)"#,
            r#"Ruby::REVISION.equal?(RUBY_REVISION)"#,
            r#"Ruby::PATCHLEVEL.equal?(RUBY_PATCHLEVEL)"#,
            // The release the vendored stdlib is pinned to (#2331): the
            // date and the copyright year move with the version.
            r#"[RUBY_VERSION, RUBY_RELEASE_DATE, RUBY_PATCHLEVEL]"#,
            r#"RUBY_COPYRIGHT"#,
        ]);
    }

    // A method compiled for one self class, then called on receivers of
    // two others: every call misses a class guard at the method's entry and
    // runs the stub at the end of the guard chain, whose miss exit records
    // the miss against the class of `self`. Once the stub's counter runs
    // out it calls `jit_profile_patch` first and, while the class is not
    // hot yet, takes the same exit afterwards. That exit used to take the
    // failing value from `rdi`, which by then held whatever the call left
    // there: the release binary dereferenced it and crashed, and where it
    // happened to point at mapped memory the miss went missing or was
    // charged to a garbage class (#2309). Every miss must be charged to
    // the receiver's own class.
    #[cfg(all(feature = "profile", target_arch = "x86_64"))]
    #[test]
    fn self_class_guard_misses_are_charged_to_self() {
        let mut globals = super::Globals::new_test();
        // The class ids come back as the program's value: a second `run`
        // would start a new executor, which clears the stats.
        let classes = globals
            .run(
                r#"
                class A
                  def foo = [1, 2].sum
                end
                class B < A; end
                class C < A; end
                a = A.new
                b = B.new
                c = C.new
                50.times { a.foo }
                12.times { b.foo }
                12.times { c.foo }
                [B, C]
                "#,
                std::path::Path::new("."),
            )
            .unwrap();
        let classes = classes.as_array();
        let (b, c) = (classes[0].as_class_id(), classes[1].as_class_id());
        let foo = globals
            .jit_class_unmatched_stats
            .keys()
            .find(|(_, class)| *class == b)
            .expect("a miss charged to B")
            .0;
        let mut misses: Vec<_> = globals
            .jit_class_unmatched_stats
            .iter()
            .filter(|((func, _), _)| *func == foo)
            .map(|((_, class), count)| (*class, *count))
            .collect();
        misses.sort_by_key(|(class, _)| class.u32());
        // Each receiver misses A's guard until the profiler finds its class
        // hot and `foo` is compiled for it, so the count follows from the
        // test build's intervals (`COUNT_RECOMPILE_ARECV_CLASS`,
        // `PROFILE_THRESHOLD`). Reading `rdi`, the miss taken right after
        // `jit_profile_patch` was lost here and each receiver showed 7.
        assert_eq!(misses, vec![(b, 8), (c, 8)]);
    }
}
