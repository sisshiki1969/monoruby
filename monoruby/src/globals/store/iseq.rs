use indexmap::IndexMap;

use super::*;
use crate::{
    basic_block::{BasicBlockId, BasicBlockInfo},
    bytecodegen::BcIndex,
};

mod jit_state;
pub use jit_state::*;

#[derive(Clone, Debug)]
struct ExceptionMapEntry {
    range: std::ops::Range<BcIndex>, // range of capturing exception
    /// Identifies the `begin` region this entry belongs to, unique within
    /// the iseq. Read only by [`ISeqInfo::active_entries`], to tell the
    /// regions a replayed `ensure` body runs *outside* of from the ones it
    /// is still inside.
    region_id: u32,
    rescue_pc: Option<BcIndex>, // rescue destination pc
    ensure_pc: Option<BcIndex>, // ensure destination pc
    error_slot: Option<SlotId>, // a slot where an error object is assigned
    // The region's rescue-clause span (matching code + clause bodies).
    // A frame suspended in it has `$!` set to the caught exception; a
    // non-local exit (block `return` / `break`) unwinding this frame
    // restores `$!` from `errinfo_slot` (the region-entry save).
    rescue_range: Option<std::ops::Range<BcIndex>>,
    // Everything of the region that runs with `$!` set to the exception
    // it took: the clause span and, past it, the exception path's copy of
    // the `ensure` body with its re-raise.
    handled_range: Option<std::ops::Range<BcIndex>>,
    errinfo_slot: Option<SlotId>,
}

impl ExceptionMapEntry {
    fn new(
        range: std::ops::Range<BcIndex>,
        region_id: u32,
        rescue_pc: Option<BcIndex>,
        ensure_pc: Option<BcIndex>,
        error_slot: Option<SlotId>,
        rescue_range: Option<std::ops::Range<BcIndex>>,
        handled_range: Option<std::ops::Range<BcIndex>>,
        errinfo_slot: Option<SlotId>,
    ) -> Self {
        ExceptionMapEntry {
            range,
            region_id,
            rescue_pc,
            ensure_pc,
            error_slot,
            rescue_range,
            handled_range,
            errinfo_slot,
        }
    }
}

///
/// ID of ISEQ.
///
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[repr(transparent)]
pub struct ISeqId(usize);

impl From<ISeqId> for usize {
    fn from(id: ISeqId) -> usize {
        id.0
    }
}

impl ISeqId {
    pub const fn new(id: usize) -> Self {
        Self(id)
    }

    pub fn get(&self) -> usize {
        self.0
    }
}

///
/// What is kept of a `def` whose body is compiled on the first call of the
/// method rather than when the definition is compiled: prism's own node
/// (which keeps the file's parse alive) and the encoding its identifiers
/// are read in.
///
/// Only the methods of monoruby's Ruby-written core (`builtins/*.rb`) are
/// compiled this way (`BytecodeGen::lazy_def`): a start reads ~930 of
/// them and enters ~60 (#2620). The method is defined at once from its
/// parameters alone (`Store::new_lazy_method`); calling it enters the
/// shared stub `Codegen::lazy_entry`, which has the body compiled
/// (`bytecodegen::compile_lazy`) and goes on into it. See
/// `doc/lazy_compile.md`.
///
/// So are the methods of a copied class (`Store::copy_method_bodies`), of
/// whose `def` nothing but its place is kept.
///
pub(crate) enum LazyBody {
    Def {
        deferred: crate::ast::DeferredDef,
        src_enc: crate::value::Encoding,
    },
    /// The `def` at the place the header names in its source, which is
    /// parsed again (`bytecodegen::CopySources`).
    Copy {
        /// Whether the body it is a copy of has `Coverage`'s counters.
        covered: bool,
    },
}

///
/// Which `def`s are compiled on their method's first call
/// (`BytecodeGen::lazy_def`). `MONORUBY_LAZY_COMPILE` chooses: `0` /
/// `off` for none, `all` for every file's.
///
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum LazyScope {
    /// None: every body is compiled where its `def` is.
    Off,
    /// The methods of monoruby's Ruby-written core, `builtins/*.rb`.
    Builtins,
    /// Every method. Not a mode to run programs in — a body's compile
    /// errors and warnings come at its first call instead of at the load
    /// — but the way to put the machinery under all the code there is:
    /// run the test suite with it after changing the machinery.
    All,
}

impl LazyScope {
    /// Off under the `perf` feature, whose symbol map is written from
    /// each method's own wrapper when the method is defined.
    pub(crate) fn from_env() -> Self {
        if cfg!(feature = "perf") {
            return Self::Off;
        }
        match std::env::var("MONORUBY_LAZY_COMPILE").as_deref() {
            Ok("0") | Ok("off") => Self::Off,
            Ok("all") => Self::All,
            _ => Self::Builtins,
        }
    }
}

///
/// Hint for ISeq optimization.
/// When an ISeq is detected as a trivial method during bytecode compilation,
/// the interpreter and JIT can skip method frame creation.
///
#[derive(Debug, Clone, Copy, PartialEq)]
pub enum ISeqHint {
    /// Normal method, no optimization hint.
    Normal,
    /// Always returns the same constant value (e.g. `def nil?; false; end`).
    ConstReturn(Immediate),
    /// Always returns self (e.g. `def to_s; self; end`).
    SelfReturn,
    /// Always returns its n-th positional argument, unchanged (e.g.
    /// `def itself(x) = x`, `define_method(:id) { |v| v }`). `n` indexes
    /// the leading required parameters only, so the argument is in slot
    /// `n` of every call that binds; `ARG_RETURN_MAX` bounds it so the
    /// wrappers' frame loads stay within a short immediate offset.
    ArgReturn(usize),
}

/// The largest `ISeqHint::ArgReturn` index the detector produces.
pub const ARG_RETURN_MAX: usize = 16;

///
/// One iseq's heap footprint, broken down by table.
///
#[derive(Default, Clone, Copy)]
pub(crate) struct ISeqHeapSize {
    pub insts: usize,
    pub bytecode: usize,
    pub sourcemap: usize,
    pub sp: usize,
    pub bb: crate::basic_block::BbHeapSize,
    pub callsite_map: usize,
    pub locals: usize,
    pub jit_entry: usize,
    pub other: usize,
}

impl std::ops::AddAssign for ISeqHeapSize {
    fn add_assign(&mut self, o: Self) {
        self.insts += o.insts;
        self.bytecode += o.bytecode;
        self.sourcemap += o.sourcemap;
        self.sp += o.sp;
        self.bb += o.bb;
        self.callsite_map += o.callsite_map;
        self.locals += o.locals;
        self.jit_entry += o.jit_entry;
        self.other += o.other;
    }
}

///
/// An event trace mode raises in front of the instruction *idx*, with
/// the line it is reported at (`builtins::tracepoint::TraceSites`).
///
#[derive(Debug, Clone, Copy, PartialEq)]
pub(crate) struct TraceSite {
    pub idx: u32,
    pub line: u32,
    pub kind: TraceSiteKind,
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub(crate) enum TraceSiteKind {
    /// `:line`: a statement starts here on a line other than the last
    /// one announced in this body (prism's `PM_NODE_FLAG_NEWLINE`).
    Line,
    /// `:rescue`: where a `rescue` clause goes on once it has matched.
    /// Not raised from here but by the match itself
    /// (`runtime::rescue_matched`), in trace mode or out of it: the
    /// site says which line the clause reports.
    Rescue,
    /// Not an event: the `Ret` of a `return` statement, whose line
    /// `:return` reports.
    Return,
}

///
/// What was found out about the method entries of one class that have a
/// body (`runtime::certain_entry`), good while the class version stands.
///
#[derive(Debug, Clone, Copy, Default)]
pub(crate) struct CertainEntry {
    pub version: u32,
    /// `None`: nothing was asked yet.
    pub self_class: Option<ClassId>,
    /// `runtime::entry_is_certain`.
    pub is_certain: bool,
    /// The method that `super` in the body calls where no refinement is
    /// active, asked for only where that is the same for every frame of the
    /// class. The outer `None`: not asked yet (only `defined?(super)` does).
    pub unrefined_super: Option<Option<FuncId>>,
}

///
/// Information of instruction sequences.
///
///
/// The tables of a body that few bodies have an entry in (one in twenty
/// has an exception handler). Inline they were three empty `Vec`s, 72
/// bytes, in every [`ISeqInfo`]; here they are allocated by the first
/// entry.
///
#[derive(Clone, Default)]
pub(crate) struct ISeqRare {
    ///
    /// Exception handling map.
    ///
    exception_map: Vec<ExceptionMapEntry>,
    ///
    /// Where a `rescue` clause of this body has matched, for
    /// TracePoint's `:rescue`: the instruction the clause goes on with
    /// (its matches are the ones in front of it, back to the clause
    /// before), and where the event is reported. All that compiling a
    /// body records for TracePoint (`doc/tracepoint.md` §4.8); `:line`
    /// sites are worked out from the sourcemap when lines are first
    /// traced.
    ///
    pub(crate) rescue_sites: Vec<(u32, Loc)>,
    ///
    /// The exception-path copies of `ensure` bodies, as instruction
    /// ranges: CRuby compiles each into an iseq of its own, so where its
    /// `:line`s are is worked out apart from the code around it
    /// ([`SourceLines::line_sites`](crate::parser::SourceLines::line_sites)).
    ///
    pub(crate) detached: Vec<(u32, u32)>,
    ///
    /// What the last bare `private` (or the like) of this body said, in
    /// its last run: the default visibility an `eval` in a method that was
    /// defined in the body starts with, which CRuby reads from the cref
    /// the method shares with the body. Forgotten when the body runs again.
    ///
    standing_toggle: Option<ScopeWord>,
    ///
    /// The locals of this iseq that a block written in it assigns, at any
    /// depth of nesting: the targets of the `StoreDynVar`s that address
    /// this frame, noted as each is encoded
    /// (`BytecodeGen::note_block_assigned`).
    ///
    /// A block compiled as a unit of its own stores through the frame
    /// chain where the JIT compiling this iseq cannot see it, so these
    /// are the locals whose class it gives up when such a block leaves
    /// the unit (`AbstractState::unbox_to_S_for_outgoing_block`, #3380).
    /// The blocks of a body are compiled to bytecode with it, so the set
    /// is complete by the time the body can run. Code `eval`ed against a
    /// binding of the frame adds to it later, and does not matter: a
    /// frame a binding was taken of does not run compiled code.
    ///
    /// One body in a few has such a local, so it is here and not in
    /// `ISeqInfo`, which is at its 512 bytes.
    ///
    block_assigned: BlockAssigned,
}

///
/// A set of the slots of one frame ([`ISeqInfo::block_assigned`]), in
/// one word: a bit for each of the slots below 63, and one for all the
/// others, which are in the set together or not at all.
///
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub(crate) struct BlockAssigned(u64);

impl BlockAssigned {
    const REST: u16 = 63;

    fn insert(&mut self, slot: SlotId) {
        self.0 |= 1 << slot.0.min(Self::REST);
    }

    pub(crate) fn contains(self, slot: SlotId) -> bool {
        self.0 & (1 << slot.0.min(Self::REST)) != 0
    }

    pub(crate) fn is_empty(self) -> bool {
        self.0 == 0
    }
}

///
/// The call site of each instruction of a body that has one, sorted by
/// position. Eight bytes an entry and no table: a hash map of the same
/// pairs was 32 bytes inline and nine a bucket.
///
#[derive(Clone, Default)]
pub(crate) struct CallSiteMap(Vec<(BcIndex, CallSiteId)>);

impl CallSiteMap {
    pub(super) fn insert(&mut self, bc_pos: BcIndex, callid: CallSiteId) {
        match self.0.last() {
            // The encoder walks the body in order, so this is the usual case.
            Some(&(last, _)) if last < bc_pos => self.0.push((bc_pos, callid)),
            None => self.0.push((bc_pos, callid)),
            _ => match self.0.binary_search_by_key(&bc_pos, |&(pos, _)| pos) {
                Ok(i) => self.0[i].1 = callid,
                Err(i) => self.0.insert(i, (bc_pos, callid)),
            },
        }
    }

    pub(super) fn get(&self, bc_pos: BcIndex) -> Option<CallSiteId> {
        let i = self.0.binary_search_by_key(&bc_pos, |&(pos, _)| pos).ok()?;
        Some(self.0[i].1)
    }

    fn shrink_to_fit(&mut self) {
        self.0.shrink_to_fit()
    }

    fn heap_size(&self) -> usize {
        self.0.capacity() * size_of::<(BcIndex, CallSiteId)>()
    }
}

macro_rules! impl_empty {
    ($t:ty) => {
        impl Empty for $t {
            fn empty() -> &'static Self {
                // Not a `static`: the type holds `Rc`s and raw pointers, so
                // it is not `Sync`. One leaked empty value per OS thread.
                thread_local! {
                    static EMPTY: &'static $t = Box::leak(Box::default());
                }
                EMPTY.with(|e| *e)
            }
        }
    };
}
impl_empty!(ISeqRare);
impl_empty!(ISeqJitState);

#[derive(Clone)]
pub struct ISeqInfo {
    ///
    /// *FuncId* of this function.
    ///
    func_id: FuncId,
    ///
    /// Mother method.
    ///
    mother: (ISeqId, usize),
    ///
    /// outer ISeqId.
    ///
    pub outer: Option<ISeqId>,
    ///
    /// Whether this ISeq is a `def`-transparent eval frame: a `def`
    /// in `eval`'d (or `binding.eval`'d) source behaves as if written
    /// at the eval site, so the definee search walks out of this
    /// frame. `class_eval` / `instance_eval` string bodies are *not*
    /// transparent — they anchor `def` to their receiver (via the
    /// runtime cref the builtin pushes), and reset this flag in
    /// `compile_script_eval`.
    ///
    pub(crate) is_eval: bool,
    ///
    /// Whether this ISeq is the body of any `eval`-family string
    /// (`Kernel#eval`, `Binding#eval`, `class_eval` / `instance_eval`
    /// with a string). Such a body is a transparent frame in a
    /// backtrace: it is labelled like the frame the eval was written in,
    /// and does not count as a block level. Unlike [`Self::is_eval`],
    /// receiver-anchored evals keep it (#2360).
    ///
    pub(crate) eval_body: bool,
    ///
    /// Whether this ISeq is the block of the `each` arm of a `for` over
    /// a literal Integer Range (`BytecodeGen::gen_for`): the copy of the
    /// loop's body that runs when the counted loop does not stand for
    /// `Range#each`. A `for` written in it, or in a block inside it, is
    /// compiled to `each` alone, which keeps a nest of such loops from
    /// doubling its innermost body at every level.
    ///
    pub(crate) for_each_arm: bool,
    ///
    /// Name of this function.
    ///
    name: Option<IdentId>,
    ///
    /// Bytecode.
    ///
    bytecode: Option<Pin<Box<[Bytecode]>>>,
    ///
    /// Location of the function in a source code.
    ///
    pub loc: Loc,
    ///
    /// Source map.
    ///
    pub sourcemap: Box<[Loc]>,
    ///
    /// Valid temp register information.
    ///
    pub(crate) sp: Box<[SlotId]>,
    ///
    /// Information of parameters.
    ///
    pub(crate) args: std::rc::Rc<ParamsInfo>,
    ///
    /// Name of local variables
    ///
    pub(crate) locals: indexmap::IndexMap<IdentId, bytecodegen::BcLocal>,
    ///
    /// The number of non-temporary registers.
    ///
    pub non_temp_num: u16,
    ///
    /// The number of temporary registers.
    ///
    pub temp_num: u16,
    ///
    /// Lexical module stack of this method.
    ///
    pub lexical_context: Vec<ClassId>,
    ///
    /// Source code information.
    ///
    pub sourceinfo: SourceInfoRef,
    ///
    /// Compiled code of this iseq and what the JIT recorded about it
    /// (`jit_state.rs`).
    ///
    ///
    /// Spans holding an inline copy of an `ensure` body, replayed ahead of
    /// an exit that leaves the region, each with the ids of the regions
    /// that copy runs outside of.
    ///
    /// The copy sits lexically inside the regions it replays, so without
    /// this the table would hand a raise there back to the region whose
    /// body is running — and that body would run a second time. A region
    /// written *inside* the body is a region of its own and stays active,
    /// which is why this names regions rather than counting levels.
    ///
    replay_spans: Box<[(std::ops::Range<BcIndex>, Vec<u32>)]>,
    pub(super) jit: LazyBox<ISeqJitState>,
    /// What few bodies have: handlers, `rescue` sites and detached ranges —
    /// see [`ISeqRare`].
    pub(crate) rare: LazyBox<ISeqRare>,
    ///
    /// Basic block information.
    ///
    pub(crate) bb_info: BasicBlockInfo,
    ///
    /// Def-use and liveness facts of this iseq that its bytecode alone
    /// decides (`jitgen::slot_analysis`, Layer A). Built by the JIT on
    /// first use; never invalidated, since the bytecode is never rewritten
    /// once installed (the inline caches patch operand words only).
    ///
    pub(crate) slot_analysis:
        std::cell::OnceCell<Box<crate::codegen::jitgen::slot_analysis::SlotAnalysis>>,
    ///
    /// Map for BcIndex to CallsiteId.
    ///
    pub(super) callsite_map: CallSiteMap,
    ///
    /// Optimization hint detected during bytecode compilation.
    ///
    pub(crate) hint: ISeqHint,
    ///
    /// The scope captured when this iseq was installed as a method, and
    /// the class it was installed in. `def T.m` captures the surrounding
    /// scope; a `def` inside `instance_eval` captures the receiver's
    /// singleton class. `None` until the iseq is installed.
    ///
    cref: Option<(ClassId, MethodCref)>,
    ///
    /// For a `def` that ran in several scopes, the one of each method it
    /// made since the second scope, by the class that has the method.
    ///
    other_crefs: Option<Box<HashMap<ClassId, MethodCref>>>,
    ///
    /// A bare `private` (or the like) called by a method after this body, a
    /// class body or a block of `class_eval`, was left: the class the
    /// body ran for, and the default visibility from then on, for the
    /// Procs and Bindings made in it. Forgotten when the body runs again.
    ///
    pub(crate) late_toggle: Option<(ClassId, ScopeWord)>,
    ///
    /// How many of the instructions are `Cover`s (`Coverage`'s counters).
    /// The JIT's size limits leave them out ([`Self::code_size`]), so a
    /// body measured for coverage inlines as it would unmeasured.
    ///
    pub(crate) covers: u32,
    ///
    /// The refinement set code written in this body resolves under, or
    /// `None` to inherit the enclosing body's (see
    /// `Store::iseq_refinements`, the only reader).
    ///
    /// Set for the two kinds of body that own one:
    ///
    /// - a **method** body: the snapshot `def` took of the defining
    ///   scope's set. Fixed for every invocation, because `using` is
    ///   illegal inside a method.
    /// - a **scope** that ran `using` — the top level, a class / module
    ///   body, an eval body, or a block whose `self` is a module
    ///   (`Module.new { using R }`). Updated by each `using`.
    ///
    /// `None` everywhere else, so an ordinary block resolves through its
    /// lexical parent and therefore sees a `using` that runs in that
    /// parent *after* the block was created — which is what CRuby does.
    ///
    /// One cell per iseq, which is the known limitation of storing this
    /// here rather than per frame (`doc/refinements.md` §7.2 option C): a
    /// block that runs `using` and is *executed more than once* keeps the
    /// previous execution's set as its base. Re-activating the same
    /// module is idempotent, so this only shows when each execution
    /// activates a *different* refinement — `Module.new { using
    /// make_refinement }` in a loop. A class body does not have the
    /// problem: `enter_classdef` re-seeds its cell on every entry.
    ///
    pub(crate) refinements: Option<RefinementSetId>,

    ///
    /// `true` when this method's body (including nested blocks) uses
    /// its implicit block: a `yield`, or any form of `super` (which
    /// forwards the block). Set during bytecode compilation on the
    /// *mother* method's ISeq. Together with a declared block
    /// parameter / `...`, this suppresses the "block passed to ... may
    /// be ignored" warning (`block_given?` alone does NOT count as a
    /// use — CRuby still warns).
    ///
    pub(crate) uses_block: bool,
    ///
    /// Whether this body, or a block written in it, has a `super` or a
    /// `defined?(super)`: machine code of it is of no use once
    /// `define_method` makes a method of the body
    /// (`Store::set_proc_method_body`).
    ///
    pub(crate) has_super: bool,
    ///
    /// What was last found out about the method entries that have this
    /// body.
    ///
    pub(crate) certain_entry: std::cell::Cell<CertainEntry>,
    ///
    /// The methods this body is or was the body of. Where this names one
    /// class, a frame of the body says by itself which method entry it was
    /// called through, whatever its receiver
    /// (`runtime::record_super_position`).
    ///
    pub(crate) entries: MethodEntries,
    ///
    /// Whether this body is or was a method under another name than its own
    /// ([`FuncInfo::name`]): `alias`, or a block given to `define_method`
    /// twice. The name a frame of it was called by is then not known from
    /// the body (`runtime::record_callee_name`).
    ///
    pub(crate) has_other_name: bool,
    ///
    /// `true` when this iseq is a singleton-class body (`class << obj`).
    /// A `return` written in such a body exits the *enclosing method*
    /// (CRuby), so bytecodegen emits a method-return there — unlike a
    /// plain class/module body, where `return` is invalid.
    ///
    pub(crate) singleton_classdef: bool,
    /// `true` when this iseq is a `module` body (vs a `class` body) —
    /// only meaningful when the owning `FuncInfo` is a ClassDef.
    /// Backtrace labels render `<module:M>` vs `<class:C>` on it.
    pub(crate) module_classdef: bool,
    ///
    /// `true` when this iseq's *lexical* chain passes through a
    /// singleton-class body (`class << obj`) — the iseq itself, or a
    /// def/classdef/block nested (at any depth) inside one. Only such
    /// code can observe a stale statically-stamped `lexical_context`
    /// (each execution of `class << obj` yields a distinct class while
    /// the shared iseq's stamp is last-write-wins), so the runtime
    /// cref recovery in constant lookup is gated on this flag.
    ///
    pub(crate) in_singleton_lexical: bool,
    ///
    /// `true` when this iseq's instruction stream contains nothing that
    /// can observe its own parameter slots beyond ordinary forwarding
    /// consumes: no `super` (zsuper reads every param slot, including
    /// from `eval`'d nested code), no `yield`, and no block literal
    /// (whose body could contain a zsuper reading this frame's params
    /// through the outer chain). Set during bytecode encoding; one of
    /// the gates for the lazy `(...)`-forwarding calling convention
    /// (see `Store::lazy_forwarding_rest`).
    ///
    pub(crate) forwarding_no_escape: bool,
    ///
    /// As [`Self::forwarding_no_escape`] with `yield` allowed: no `super`,
    /// no block or lambda literal. The gate for handing a block its
    /// `*rest` as an elided object at a specialized `yield`
    /// (`JitContext::caller_slots_ok_yield`).
    ///
    pub(crate) rest_no_capture: bool,
    ///
    /// `true` for a method of the core's own Ruby code whose blocks
    /// stand in for the block it was given (`Module#__given_block_arity`):
    /// a Proc made of one reports that block's arity, as the C function
    /// block CRuby's `enum_collect` hands to `#each` reports the user
    /// block's (#1556). Set on the method's ISeq.
    ///
    pub(crate) given_block_arity: bool,
    ///
    /// Set by `Module#__unpacked_block_args`: the blocks written in this
    /// method are handed a pair's key and value as two values by
    /// `Hash#each`, `Struct#each_pair` and `ENV.each`, as the C block
    /// CRuby's `Enumerable#find` passes with `RB_BLOCK_NO_USE_PACKED_ARGS`
    /// is (#2836). Set on the method's ISeq.
    ///
    pub(crate) unpacked_block_args: bool,
    ///
    /// Set by `Module#__block_as_proc`: the blocks written in this
    /// method stand for the block the method was given, made a Proc
    /// (`rb_block_proc` in `Enumerator::Chain#each`), which the pair
    /// yielders ask another question than they ask a block (#2836). Set
    /// on the method's ISeq.
    ///
    pub(crate) block_as_proc: bool,
    ///
    /// Precomputed result of the lazy `(...)`-forwarding gate for this
    /// iseq (`Store::lazy_forwarding_rest`): the rest-parameter slot
    /// when this is a pure forwarding trampoline with no param-slot
    /// escape. Computed once when the bytecode is installed
    /// (`set_func_data`) — the gate is consulted on every generic-path
    /// call, so it must be a single load.
    ///
    pub(crate) lazy_forwarding_rest: Option<SlotId>,
    ///
    /// The body of a method that is compiled on its first call
    /// ([`LazyBody`]). While this is `Some` the iseq is a *header*: its
    /// name, location, parameters and lexical flags are final, and it has
    /// no bytecode, no locals beyond the parameters and no hint.
    ///
    pub(crate) lazy: Option<std::rc::Rc<LazyBody>>,
    ///
    /// `Some(receiver.class)` for an `instance_eval("...")` body.
    /// CRuby resolves unqualified constants there in a blended order:
    /// receiver singleton class → **receiver class** → caller lexical
    /// scopes → receiver ancestors. The middle step exists only for
    /// string instance_eval (a plain `class << obj` body skips it), so
    /// it is carried here rather than in `lexical_context`, which
    /// keeps it invisible to class-variable resolution as well.
    ///
    pub(crate) instance_eval_class: Option<ClassId>,
}

impl std::fmt::Debug for ISeqInfo {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "RubyFuncInfo {{ id:{} name:{} method:{:?} args: {} non_temp: {} temp: {}}}",
            self.func_id().get(),
            self.name(),
            self.mother,
            self.args.args_names.len(),
            self.non_temp_num,
            self.temp_num
        )
    }
}

impl alloc::GC<RValue> for ISeqInfo {
    fn mark(&self, alloc: &mut alloc::Allocator<RValue>) {
        // The salvage records snapshot folded constant Values; they must stay
        // alive as long as the compiled code that baked them in. Only reached
        // for an ISeq on `Store::jit_iseqs` — an ISeq that has never been
        // compiled holds no Value at all, and the overwhelming majority never
        // are (23k ISeqs, 1.6k compiled units on activerecord).
        self.jit.mark(alloc);
    }
}

/// The method entries of a body (`ISeqInfo::entries`).
#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) enum MethodEntries {
    None,
    /// All of one class, which is no module: at one place of any ancestor
    /// chain.
    OfClass(ClassId),
    Several,
}

///
/// The scope a `def` ran in, as far as the body of the method it made goes
/// (CRuby's method entry has the cref).
///
#[derive(Clone, Copy, Debug, PartialEq)]
pub(crate) struct MethodCref {
    /// Where a plain `def` in the body defines.
    pub(crate) definee: ClassId,
    /// The body whose default visibility a bare `private` in the method
    /// sets: a class body, a block of `class_eval`, a toplevel, …
    pub(crate) home: Option<FuncId>,
}

/// Where a method body is and what it is written in
/// ([`ISeqInfo::method_scope`]).
pub(crate) struct MethodScope {
    sourceinfo: SourceInfoRef,
    loc: Loc,
    in_singleton_lexical: bool,
    lexical_context: Vec<ClassId>,
    cref: Option<(ClassId, MethodCref)>,
    other_crefs: Option<Box<HashMap<ClassId, MethodCref>>>,
}

impl MethodScope {
    /// Keep the place only: no constant scopes, no definee.
    pub(crate) fn forget_scopes(&mut self) {
        self.in_singleton_lexical = false;
        self.lexical_context.clear();
        self.cref = None;
        self.other_crefs = None;
    }
}

impl ISeqInfo {
    /// The default visibility this body, a class body or a toplevel, was
    /// last set to by a bare `private` (or the like) since it was entered
    /// ([`ISeqRare`]'s `standing_toggle`).
    pub(crate) fn standing_toggle(&self) -> Option<ScopeWord> {
        self.rare.standing_toggle
    }

    pub(crate) fn set_standing_toggle(&mut self, word: Option<ScopeWord>) {
        // A write allocates the record, which few bodies have.
        if self.rare.standing_toggle != word {
            self.rare.standing_toggle = word;
        }
    }

    /// The scope of the first `def` of this method.
    pub(crate) fn cref(&self) -> Option<MethodCref> {
        self.cref.map(|(_, cref)| cref)
    }

    /// Did every `def` of this method run in the same scope?
    pub(crate) fn cref_is_unique(&self) -> bool {
        self.other_crefs.is_none()
    }

    /// The scope of the `def` that made the method *owner* has. `None` if
    /// none did, as far as is known: *owner* has it from another class
    /// (`alias_method`, a re-declared visibility).
    pub(crate) fn cref_of(&self, owner: ClassId) -> Option<MethodCref> {
        self.other_crefs
            .as_ref()
            .and_then(|crefs| crefs.get(&owner).copied())
            .or_else(|| {
                self.cref
                    .and_then(|(first, cref)| (first == owner).then_some(cref))
            })
    }

    ///
    /// Make this empty toplevel body the scope that stands for the body
    /// *method* in the binding of a `Method#to_proc` proc
    /// (`builtins::proc::method_binding_scope`): it is where the method
    /// is, has the method's constant scopes, and a `def` under it goes
    /// where one in the method goes. It is never run.
    ///
    pub(crate) fn stand_for_method(&mut self, method: &MethodScope) {
        self.sourceinfo = method.sourceinfo.clone();
        self.loc = method.loc;
        self.in_singleton_lexical = method.in_singleton_lexical;
        self.set_lexical_context(method.lexical_context.clone());
        self.cref = method.cref;
        self.other_crefs = method.other_crefs.clone();
    }

    /// What [`Self::stand_for_method`] takes over of this method body.
    pub(crate) fn method_scope(&self) -> MethodScope {
        MethodScope {
            sourceinfo: self.sourceinfo.clone(),
            loc: self.loc,
            in_singleton_lexical: self.in_singleton_lexical,
            lexical_context: self.lexical_context.clone(),
            cref: self.cref,
            other_crefs: self.other_crefs.clone(),
        }
    }

    /// Name this body *name*: the label of its frames.
    pub(crate) fn set_name(&mut self, name: IdentId) {
        self.name = Some(name);
    }

    /// The `def` of this method ran in the scope *cref*, and made a method
    /// of *owner*.
    pub(crate) fn set_cref(&mut self, owner: ClassId, cref: MethodCref) {
        match (self.cref, &mut self.other_crefs) {
            (None, _) => self.cref = Some((owner, cref)),
            (Some((_, first)), None) if first == cref => {}
            (_, crefs) => {
                crefs.get_or_insert_default().insert(owner, cref);
            }
        }
    }

    ///
    /// Replace the lexical module stack. A class-variable access reads its
    /// starting class off this stack, and its site cache trusts the class
    /// it resolved to (`Executor::find_class_variable_cached`), so a stack
    /// that really changes moves the class-variable state.
    ///
    pub(crate) fn set_lexical_context(&mut self, ctx: Vec<ClassId>) {
        if self.lexical_context != ctx {
            self.lexical_context = ctx;
            crate::globals::cvar_state_inc();
        }
    }

    ///
    /// Bytes this iseq owns outside its own struct, split into the
    /// tables that scale with the bytecode and everything else.
    /// Consumed by `Store::memory_report`.
    ///
    pub(crate) fn heap_size(&self) -> ISeqHeapSize {
        let insts = self.bytecode.as_ref().map_or(0, |b| b.len());
        ISeqHeapSize {
            insts,
            bytecode: insts * size_of::<Bytecode>(),
            sourcemap: self.sourcemap.len() * size_of::<Loc>(),
            sp: self.sp.len() * size_of::<SlotId>(),
            bb: self.bb_info.heap_size(),
            callsite_map: self.callsite_map.heap_size(),
            locals: self.locals.capacity()
                * (size_of::<IdentId>() + size_of::<bytecodegen::BcLocal>() + 1),
            jit_entry: self.jit.entry.capacity()
                * (size_of::<ClassId>() + size_of::<JitInfo>() + 1),
            other: self.rare.exception_map.capacity() * size_of::<ExceptionMapEntry>()
                + self.replay_spans.len() * size_of::<(std::ops::Range<BcIndex>, Vec<u32>)>()
                + self.lexical_context.capacity() * size_of::<ClassId>()
                + self
                    .other_crefs
                    .as_ref()
                    .map_or(0, |m| m.capacity() * size_of::<(ClassId, MethodCref)>())
                + self.jit.class_profile.capacity() * size_of::<(ClassId, u32)>()
                + self.jit.bop_deps.capacity() * size_of::<(ClassId, IdentId)>()
                + self.args.args_names.capacity() * size_of::<Option<IdentId>>()
                + self.args.kw_names.capacity() * size_of::<IdentId>()
                + self.args.kw_required.capacity(),
        }
    }

    fn new(
        id: FuncId,
        mother: (ISeqId, usize),
        outer: Option<ISeqId>,
        name: Option<IdentId>,
        args: std::rc::Rc<ParamsInfo>,
        loc: Loc,
        sourceinfo: SourceInfoRef,
    ) -> Self {
        ISeqInfo {
            func_id: id,
            mother,
            outer,
            is_eval: false,
            eval_body: false,
            for_each_arm: false,
            name,
            bytecode: None,
            loc,
            sourcemap: Box::default(),
            sp: Box::default(),
            args,
            locals: Default::default(),
            non_temp_num: 0,
            temp_num: 0,
            lexical_context: vec![],
            sourceinfo,
            replay_spans: Box::default(),
            jit: LazyBox::new(),
            rare: LazyBox::new(),
            bb_info: BasicBlockInfo::default(),
            slot_analysis: Default::default(),
            callsite_map: CallSiteMap::default(),
            hint: ISeqHint::Normal,
            uses_block: false,
            has_super: false,
            certain_entry: Default::default(),
            entries: MethodEntries::None,
            has_other_name: false,
            cref: None,
            other_crefs: None,
            late_toggle: None,
            covers: 0,
            refinements: None,
            singleton_classdef: false,
            module_classdef: false,
            in_singleton_lexical: false,
            forwarding_no_escape: false,
            rest_no_capture: false,
            given_block_arity: false,
            unpacked_block_args: false,
            block_as_proc: false,
            lazy_forwarding_rest: None,
            lazy: None,
            instance_eval_class: None,
        }
    }

    pub(super) fn new_block(
        id: FuncId,
        mother: (ISeqId, usize),
        outer: ISeqId,
        args: std::rc::Rc<ParamsInfo>,
        loc: Loc,
        sourceinfo: SourceInfoRef,
    ) -> Self {
        Self::new(id, mother, Some(outer), None, args, loc, sourceinfo)
    }

    pub(super) fn new_method(
        id: FuncId,
        iseq_id: ISeqId,
        name: Option<IdentId>,
        args: std::rc::Rc<ParamsInfo>,
        loc: Loc,
        sourceinfo: SourceInfoRef,
    ) -> Self {
        Self::new(id, (iseq_id, 0), None, name, args, loc, sourceinfo)
    }

    pub(crate) fn func_id(&self) -> FuncId {
        self.func_id
    }

    /// Whether this iseq has compiled code that a call or a loop can
    /// still enter.
    pub(crate) fn has_jit_code(&self) -> bool {
        !self.jit.entry.is_empty() || !self.jit.loop_info.is_empty() || self.jit.chain_head != 0
    }

    pub(crate) fn mother(&self) -> (ISeqId, usize) {
        self.mother
    }

    /// Whether the body is still to be compiled — see [`LazyBody`].
    pub(crate) fn is_lazy(&self) -> bool {
        self.lazy.is_some()
    }

    ///
    /// Set bytecode to the *ISeqInfo*.
    ///
    pub(crate) fn set_bytecode(&mut self, bc: Vec<Bytecode>) {
        self.bytecode = Some(Box::into_pin(bc.into_boxed_slice()));
    }

    /// True if this ISeq contains a `BlockArg` bytecode —
    /// the `&block` forwarding / materialisation operation. Methods
    /// with BlockArg must not be JIT-specialised (inlined) into their
    /// callers because BlockArg triggers `move_frame_to_heap` on an
    /// outer frame; an inlined context has no `pop_frame` to refresh
    /// r14 to the heap copy, so locals/outer access in the caller
    /// after the capture point would silently diverge between stack
    /// tombstone and heap.
    ///
    /// A `BlockArgProxy` with `outer > 0` counts too: it
    /// forwards a proxy, but falls back to materializing the Proc when
    /// the frame depth does not fit one (`Executor::forward_block_param`).
    pub(crate) fn has_block_arg(&self) -> bool {
        let Some(bc) = self.bytecode.as_ref() else {
            return false;
        };
        bc.iter().any(|b| {
            let op1 = b.op1();
            match b.op() {
                Some(Opcode::BlockArg) => true,
                Some(Opcode::BlockArgProxy) => (op1 >> 16) as u16 != 0,
                _ => false,
            }
        })
    }

    ///
    /// Whether this iseq contains a `Redo` op: a `redo` of a loop
    /// (`while` / `until` / `for` over an Integer range) or of a block.
    ///
    /// Compiled code leaves through a side exit there and the interpreter
    /// resumes at the `redo` target, which is not a successor of the
    /// instruction in the basic blocks, so the liveness tables count
    /// every local of such an iseq as live (`SlotAnalysis::all_live`).
    ///
    pub(crate) fn contains_redo(&self) -> bool {
        self.bytecode
            .as_ref()
            .is_some_and(|bc| bc.iter().any(|b| b.op() == Some(Opcode::Redo)))
    }

    ///
    /// Get a number of registers.
    ///
    pub(crate) fn total_reg_num(&self) -> usize {
        1 + (self.non_temp_num + self.temp_num) as usize
    }

    ///
    /// Get a number of non-temp registers. (not includes `self`)
    ///
    pub(crate) fn local_num(&self) -> usize {
        self.non_temp_num as usize
    }

    pub(crate) fn stack_offset(&self) -> usize {
        let reg_num = self.total_reg_num() - 1;
        (reg_num * 8 + (RSP_LOCAL_FRAME + LFP_ARG0) as usize + 31) / 16 * 16 + 16
    }

    ///
    /// A block written in this iseq assigns the local *slot*. See
    /// [`Self::block_assigned`].
    ///
    pub(crate) fn note_block_assigned(&mut self, slot: SlotId) {
        if !self.rare.block_assigned.contains(slot) {
            self.rare.block_assigned.insert(slot);
        }
    }

    ///
    /// The locals of this iseq that a block written in it assigns.
    ///
    pub(crate) fn block_assigned(&self) -> BlockAssigned {
        self.rare.block_assigned
    }

    ///
    /// Get a block argument name.
    ///
    pub(crate) fn block_param(&self) -> Option<IdentId> {
        self.args.block_param
    }

    /// The local slot of the named `&block` parameter, if this iseq has
    /// one (an anonymous `&` / `...` has none). The prologue clears it
    /// to 0 (`None`: not assigned); `BlockArg` / `BlockArgProxy` read it
    /// and an assignment to the parameter is a plain store. See
    /// `doc/block_param.md`.
    pub(crate) fn block_param_slot(&self) -> Option<SlotId> {
        let name = self.args.block_param?;
        let local = self.locals.get(&name)?;
        Some(SlotId(1 + local.0))
    }

    /// Give the body another name: what its frames are labelled with.
    /// For the block form of a native method, which is that method to
    /// everything a program can see (`Store::record_block_forms`).
    pub(crate) fn rename(&mut self, name: IdentId) {
        self.name = Some(name);
    }

    ///
    /// Get the name of iseq.
    ///
    pub(crate) fn name(&self) -> String {
        match &self.name {
            Some(name) => name.to_string(),
            None => "<unnamed>".to_string(),
        }
    }

    ///
    /// Get a reference of bytecode.
    ///
    pub(crate) fn bytecode(&self) -> &[Bytecode] {
        self.bytecode.as_ref().unwrap()
    }

    ///
    /// The number of instructions, `Cover`s left out: the size the JIT's
    /// inlining limits measure.
    ///
    pub(crate) fn code_size(&self) -> usize {
        self.bytecode().len() - self.covers as usize
    }

    ///
    /// Get length of bytecode.
    ///
    #[cfg(feature = "emit-bc")]
    pub(crate) fn bytecode_len(&self) -> usize {
        self.bytecode.as_ref().unwrap().len()
    }

    ///
    /// Get pc(*BytecodePtr*) for instruction index(*idx*).
    ///
    pub(crate) fn get_pc(&self, idx: BcIndex) -> BytecodePtr {
        BytecodePtr::from_bc(&self.bytecode()[idx.to_usize()])
    }

    ///
    /// Get pc(*BytecodePtr*) for the beginning of the basic block(*idx*).
    ///
    pub(crate) fn get_bb_pc(&self, idx: BasicBlockId) -> BytecodePtr {
        self.get_pc(self.bb_info[idx].begin)
    }

    ///
    /// Get pc(*BytecodePtr*) for instruction index(*idx*).
    ///
    pub(crate) fn get_top_pc(&self) -> BytecodePtrBase {
        BytecodePtrBase::from_bc(&self.bytecode()[0])
    }

    ///
    /// Returns `true` if *pc* points to an instruction within this ISeq's bytecode.
    ///
    pub(crate) fn contains_pc(&self, pc: BytecodePtr) -> bool {
        let Some(bc) = self.bytecode.as_ref() else {
            return false;
        };
        let top = bc.as_ptr() as usize;
        let end = top + bc.len() * std::mem::size_of::<Bytecode>();
        let addr = pc.as_ptr() as usize;
        addr >= top && addr < end
    }

    ///
    /// Get an instruction index(*usize*) corresponding to pc(*BytecodePtr*).
    ///
    pub(crate) fn get_pc_index(&self, pc: Option<BytecodePtr>) -> BcIndex {
        if let Some(pos) = pc {
            pos - self.get_top_pc()
        } else {
            BcIndex::default()
        }
    }

    pub(crate) fn get_sp(&self, i: BcIndex) -> SlotId {
        self.sp[i.to_usize()]
    }

    /// Number of instructions, via the per-instruction sp table (available
    /// in every build, unlike `bytecode_len`).
    pub(crate) fn sp_table_len(&self) -> usize {
        self.sp.len()
    }

    pub(crate) fn get_bb(&self, bc_pos: BcIndex) -> BasicBlockId {
        self.bb_info.is_bb_head(bc_pos).unwrap()
    }

    pub(crate) fn get_location(&self) -> String {
        let loc = self.loc;
        format!(
            "{}:{}",
            self.sourceinfo.short_file_name(),
            self.sourceinfo.get_line(&loc)
        )
    }

    ///
    /// Explore exception table for pc(*BcPc*) and return error handler's pc(*BcPc*) and the slot where an error object is to be stored.
    ///
    /// The `rescue` sites and detached ranges of the body just compiled.
    pub(crate) fn set_rescue_sites(&mut self, sites: Vec<(u32, Loc)>, detached: Vec<(u32, u32)>) {
        if !sites.is_empty() || !detached.is_empty() || self.rare.is_allocated() {
            self.rare.rescue_sites = sites;
            self.rare.detached = detached;
        }
    }

    /// Has anything been written to the body's JIT state? (For the memory
    /// report.)
    pub(crate) fn has_jit_state(&self) -> bool {
        self.jit.is_allocated()
    }

    /// The body is compiled: give back what its tables allocated ahead.
    pub(crate) fn shrink_tables(&mut self) {
        self.callsite_map.shrink_to_fit();
    }

    pub(crate) fn set_replay_spans(&mut self, v: Vec<(std::ops::Range<BcIndex>, Vec<u32>)>) {
        self.replay_spans = v.into_boxed_slice();
    }

    ///
    /// The exception-table entries covering *pc*, innermost first, minus
    /// the ones a replayed `ensure` body at *pc* runs outside of.
    ///
    /// An exit that leaves a region replays the body inline ahead of
    /// itself, and that copy sits lexically inside the very regions it is
    /// replaying. Handing a raise there back to the region whose body is
    /// running would run the body a second time — which is exactly what
    /// `begin; begin; return; ensure; raise; end; ensure; end` used to do,
    /// logging the inner body twice where CRuby logs it once.
    ///
    /// Every lookup that asks "which regions are in force at *pc*" goes
    /// through here, so the raise path and the non-local-exit path agree.
    ///
    fn active_entries(&self, pc: BcIndex) -> impl Iterator<Item = &ExceptionMapEntry> {
        self.rare.exception_map.iter().filter(move |entry| {
            entry.range.contains(&pc)
                // An `ensure` body may itself hold an exit that replays
                // further bodies, so spans nest; every span covering *pc*
                // switches its own regions off.
                && !self.is_replayed_at(pc, entry.region_id)
        })
    }

    pub(crate) fn get_exception_dest(
        &self,
        pc: BcIndex,
    ) -> Option<(Option<BcIndex>, Option<BcIndex>, Option<SlotId>)> {
        self.active_entries(pc)
            .map(|entry| (entry.rescue_pc, entry.ensure_pc, entry.error_slot))
            .nth(0)
    }

    ///
    /// The exception destination for a `break` / non-local `return` at
    /// *pc* that turned out to be invalid — a LocalJumpError raised by
    /// the exit instruction itself (a proc whose home frame is gone or on
    /// another thread).
    ///
    /// Bytecodegen replays the frame's regions ahead of an exit and the
    /// replay spans switch them all off at the exit instruction, so
    /// [`Self::get_exception_dest`] finds nothing there. CRuby raises at
    /// the exit, *inside* those regions, so a `rescue LocalJumpError`
    /// around it catches the error. Answer as if the replay had not
    /// happened, for the innermost region with a `rescue` clause — but
    /// only while neither it nor any region around it had an `ensure`
    /// body replayed: resuming inside such a region would run that body
    /// a second time when control leaves it, so then `None`. Ensure
    /// bodies *inside* the rescuing region have run already, which is
    /// what CRuby's unwind to the rescue does too.
    ///
    /// An exit that replays an `ensure` body is preceded by a `CheckExit`
    /// (issue #1801), which raises the same LocalJumpError before the
    /// replay, where [`Self::get_exception_dest`] handles it; so the exit
    /// itself only raises here when it replays no `ensure`.
    ///
    pub(crate) fn invalid_exit_dest(
        &self,
        pc: BcIndex,
    ) -> Option<(Option<BcIndex>, Option<BcIndex>, Option<SlotId>)> {
        // Innermost first, as `active_entries` sees them.
        let covering: Vec<_> = self
            .rare
            .exception_map
            .iter()
            .filter(|entry| entry.range.contains(&pc))
            .collect();
        // A region with `rescue` clauses (an ensure-only region's
        // `rescue_pc` is just the trampoline that runs its body).
        let idx = covering
            .iter()
            .position(|entry| entry.rescue_range.is_some())?;
        if covering[idx..]
            .iter()
            .any(|entry| entry.ensure_pc.is_some() && self.is_replayed_at(pc, entry.region_id))
        {
            return None;
        }
        let entry = covering[idx];
        Some((entry.rescue_pc, entry.ensure_pc, entry.error_slot))
    }

    ///
    /// The `ensure` a non-local exit (`break` / non-local `return`, and the
    /// `Throw` family) must run when it leaves a frame stopped at *pc*:
    /// the **innermost** covering entry that *has* one.
    ///
    /// Not `get_exception_dest`'s entry. That returns the innermost covering
    /// entry whatever it is, so a nested rescue-only region hid an outer
    /// `ensure` from the unwind and the body was silently skipped:
    ///
    /// ```ruby
    /// [1].each do
    ///   begin
    ///     begin
    ///       return 1          # or `break`
    ///     rescue TypeError    # never matches — but it is the innermost entry
    ///     end
    ///   ensure
    ///     puts "skipped"      # CRuby runs this
    ///   end
    /// end
    /// ```
    ///
    /// Running the innermost *ensure-bearing* region is enough to chain the
    /// rest: its `EnsureEnd` re-delivers the exit from a pc outside that
    /// region, where this lookup finds the next one out. The rescue-only
    /// entries in between need nothing — a `rescue` does not intercept a
    /// non-local exit — beyond the `$!` restore
    /// ([`Self::errinfo_restore_slots`]), which is keyed on the rescue
    /// *clause* spans and so covers them all independently.
    ///
    pub(crate) fn covering_ensure(&self, pc: BcIndex) -> Option<BcIndex> {
        self.active_entries(pc).find_map(|entry| entry.ensure_pc)
    }

    ///
    /// The `ensure` destination for a JIT-spliced non-local exit at *pc*
    /// (issue #1185): `Some(ensure_pc)` iff exactly **one** covering
    /// exception-table entry has an `ensure`. Rescue-only entries may
    /// nest around it freely — they contribute no unwind work — but two
    /// ensure-bearing regions would need the exit chained through both
    /// bodies, which the splice does not do (the generic unwind handles
    /// it).
    ///
    pub(crate) fn single_covering_ensure(&self, pc: BcIndex) -> Option<BcIndex> {
        let mut covering = self.active_entries(pc).filter_map(|entry| entry.ensure_pc);
        let first = covering.next()?;
        if covering.next().is_some() {
            return None;
        }
        Some(first)
    }

    ///
    /// Whether any exception-table entry's protected range or handler
    /// destination falls strictly inside `range`. Used by the splice to
    /// require a nested-region-free `ensure` body: a nested `begin` inside
    /// the shared `ensure` copy would put its own `EnsureEnd` between the
    /// body entry and the region's `EnsureEnd`, breaking the forward scan
    /// that pairs the two.
    ///
    pub(crate) fn any_handler_intersects(&self, range: std::ops::Range<BcIndex>) -> bool {
        self.rare.exception_map.iter().any(|entry| {
            range.contains(&entry.range.start)
                || entry.rescue_pc.is_some_and(|p| range.contains(&p))
                || entry
                    .ensure_pc
                    .is_some_and(|p| range.contains(&p) && p != range.start)
        })
    }

    pub(crate) fn exception_push(
        &mut self,
        range: std::ops::Range<BcIndex>,
        region_id: u32,
        rescue: Option<BcIndex>,
        ensure: Option<BcIndex>,
        err_reg: Option<SlotId>,
        rescue_range: Option<std::ops::Range<BcIndex>>,
        handled_range: Option<std::ops::Range<BcIndex>>,
        errinfo_slot: Option<SlotId>,
    ) {
        self.rare.exception_map.push(ExceptionMapEntry::new(
            range,
            region_id,
            rescue,
            ensure,
            err_reg,
            rescue_range,
            handled_range,
            errinfo_slot,
        ));
    }

    ///
    /// Whether a non-local exit leaving a frame stopped at *pc* needs the
    /// generic (`handle_error`) unwind rather than the JIT's specialized
    /// teardown, which is a pure machine-level frame pop.
    ///
    /// Two things only the generic unwind does: run an `ensure` the exit
    /// crosses, and restore `$!` when the frame stopped inside a `rescue`
    /// clause. A covering region that is neither — a plain
    /// `begin`..`rescue` the exit merely passes through — asks for
    /// nothing, because a `rescue` does not intercept a non-local exit
    /// (#1185).
    ///
    /// A non-local exit whose frame's regions bytecodegen already replayed
    /// inline answers `false` on its own: the replay spans cover the exit
    /// instruction, so both halves see the regions as already run.
    pub(crate) fn nonlocal_exit_needs_vm_unwind(&self, pc: BcIndex) -> bool {
        self.covering_ensure(pc).is_some() || !self.errinfo_restore_slots(pc).is_empty()
    }

    /// `$!` save slots of every region that has taken an exception and
    /// is still handling it at *pc* (its rescue clauses, or the exception
    /// path's copy of its `ensure` body), innermost first (entries are
    /// pushed inner regions first). A non-local exit or an exception
    /// unwinding a frame suspended at *pc* restores them in order — the
    /// last (outermost) save wins.
    ///
    /// Keyed on those spans rather than the region spans, so
    /// it cannot go through [`Self::active_entries`] — but it takes the
    /// same replay-span cut, and for the same reason: a replayed body is
    /// preceded by its region's `$!` restore, so restoring again on the
    /// way out would undo whatever the body did to `$!`.
    pub(crate) fn errinfo_restore_slots(&self, pc: BcIndex) -> Vec<SlotId> {
        self.errinfo_slots_at(pc).collect()
    }

    /// The same slots, outermost first and without the Vec: what the
    /// unwind of an exception asks of every frame it leaves.
    pub(crate) fn errinfo_slots_outermost_first(
        &self,
        pc: BcIndex,
    ) -> impl Iterator<Item = SlotId> + '_ {
        self.errinfo_slots_at(pc).rev()
    }

    fn errinfo_slots_at(&self, pc: BcIndex) -> impl DoubleEndedIterator<Item = SlotId> + '_ {
        self.rare.exception_map.iter().filter_map(move |e| {
            if e.handled_range.as_ref().is_some_and(|r| r.contains(&pc))
                && !self.is_replayed_at(pc, e.region_id)
            {
                e.errinfo_slot
            } else {
                None
            }
        })
    }

    /// Whether *pc* sits in a replayed copy of an `ensure` body that runs
    /// outside the region *region_id* — i.e. that region's body has
    /// already run for the exit in progress.
    fn is_replayed_at(&self, pc: BcIndex, region_id: u32) -> bool {
        self.replay_spans
            .iter()
            .any(|(range, off)| range.contains(&pc) && off.contains(&region_id))
    }

    pub(crate) fn has_exception_handler(&self) -> bool {
        !self.rare.exception_map.is_empty()
    }

    #[cfg(feature = "emit-bc")]
    pub(crate) fn get_exception_map(
        &self,
    ) -> Vec<(
        std::ops::Range<BcIndex>,
        Option<BcIndex>,
        Option<BcIndex>,
        Option<SlotId>,
    )> {
        self.rare
            .exception_map
            .iter()
            .map(|entry| {
                let start = entry.range.start;
                let end = entry.range.end;
                let rescue = entry.rescue_pc;
                let ensure = entry.ensure_pc;
                (start..end, rescue, ensure, entry.error_slot)
            })
            .collect::<Vec<_>>()
    }
}

impl Store {
    ///
    /// Whether running the block *fid* (a block literal) can hand the
    /// enclosing method's block to code the compiler does not see: the
    /// body, or a block literal nested anywhere inside it, contains a
    /// `yield`, a `super` (which passes the method's block on
    /// implicitly), or a `BlockArg` / `BlockArgProxy` (an `&b` forward
    /// of it).
    ///
    /// The JIT asks this about a block literal it hands to a call it
    /// could not inline: the callee runs out of the unit, and if it (or
    /// anything it calls) reaches the enclosing method's block through
    /// this literal, that block — possibly compiled *into* the unit at
    /// the method's own `yield` sites, with the compiler keeping claims
    /// about the locals it writes — runs behind the compiler's back and
    /// stores where no claim can see. A `yield` inside a block literal
    /// addresses the enclosing method's block, which is why the walk
    /// descends through nested literals, and why opcodes it meets at
    /// any depth count the same.
    ///
    /// A block whose bytecode is not available answers `true`.
    ///
    pub(crate) fn block_reaches_given_block(&self, fid: FuncId) -> bool {
        let Some(iseq) = self[fid].is_iseq() else {
            return true;
        };
        let Some(bc) = self[iseq].bytecode.as_ref() else {
            return true;
        };
        bc.iter().any(|b| {
            let op1 = b.op1();
            match b.op() {
                Some(
                    Opcode::BlockArgProxy
                    | Opcode::BlockArg
                    | Opcode::BlockParamRecv
                    | Opcode::BlockParamRecheck
                    | Opcode::SuperSimple
                    | Opcode::Super
                    | Opcode::YieldSimple
                    | Opcode::Yield,
                ) => true,
                // Method call: look into the literal it passes, if any.
                Some(Opcode::SendSimple | Opcode::Send) => {
                    let callid = CallSiteId::from(op1 as u32);
                    self[callid]
                        .block_fid
                        .is_some_and(|fid| self.block_reaches_given_block(fid))
                }
                _ => false,
            }
        })
    }

    pub(crate) fn outer_locals(&self, iseq: ISeqId) -> ExternalContext {
        if let Some(iseq) = self[iseq].outer {
            self.scoped_locals(iseq)
        } else {
            ExternalContext::new()
        }
    }

    pub(crate) fn outer_locals_in(
        &self,
        mut iseq: ISeqId,
        mut outer: usize,
    ) -> Option<(IndexMap<IdentId, bytecodegen::BcLocal>, Option<IdentId>)> {
        loop {
            let info = &self[iseq];
            if outer == 0 {
                return Some((info.locals.clone(), info.block_param()));
            }
            if let Some(outer_iseq) = info.outer {
                iseq = outer_iseq;
                outer -= 1;
            } else {
                return None;
            }
        }
    }

    pub(crate) fn scoped_locals(&self, iseq: ISeqId) -> ExternalContext {
        let mut context = ExternalContext::new();
        let mut current_iseq = iseq;
        loop {
            let info = &self[current_iseq];
            context.push_scope(
                info.locals.clone(),
                info.block_param(),
                self[info.func_id()].params().forwarding(),
            );
            if let Some(outer) = info.outer {
                current_iseq = outer;
            } else {
                break;
            }
        }
        context
    }

    ///
    /// Get names of local variables.
    ///
    pub(crate) fn local_variables(&self, mut iseq: ISeqId) -> Vec<Value> {
        let mut map = indexmap::IndexSet::<IdentId>::default();
        loop {
            // The implicit `it` block parameter (Ruby 3.4) is not a reportable
            // local variable, while an explicit `it = ...` local is — so only
            // skip `it` in the iseq that actually takes the implicit parameter.
            let it_param = self[iseq].args.it_param();
            self[iseq].locals.keys().for_each(|id| {
                if it_param && id.get_name() == "it" {
                    return;
                }
                map.insert(*id);
            });
            if let Some(id) = self[iseq].block_param() {
                map.insert(id);
            }
            match self[iseq].outer {
                Some(outer) => iseq = outer,
                None => break,
            }
        }
        // Drop reserved, unspellable slots (anonymous `*` / `**` / `&`, the
        // hidden `for`-loop index, the numbered block parameters `_1`..`_9`, …)
        // that are not real local variables.
        map.into_iter()
            .filter(|id| is_local_variable_name(id.get_ident_name_clone().as_bytes()))
            .map(Value::symbol)
            .collect()
    }
}

/// Whether `name` is spellable as a Ruby local variable — i.e. begins with a
/// lowercase letter or `_` and consists only of word characters, and is not a
/// numbered block parameter (`_1`..`_9`, which Ruby reserves and never reports
/// as a local variable). Filters out the compiler's reserved slots (`*`, `**`,
/// `&`'s empty name, `(for)`, …).
///
/// The reserved slots are all ASCII, and a name with a non-ASCII
/// character is a local the source spelled — in whatever encoding: a
/// Windows-31J `x\x87]` has an ASCII `]` as the second byte of its
/// character, so it is not read byte by byte.
fn is_local_variable_name(name: &[u8]) -> bool {
    if !name.is_ascii() {
        return true;
    }
    // `**nil` (a keyword-forbidding definition) is modeled internally as a
    // kwrest slot literally named `nil` so `#parameters` can report it as
    // `[:nokey]`. `nil` is a reserved word and can never be a real local
    // variable, so it must not surface in `local_variables`.
    if name == b"nil" {
        return false;
    }
    // Numbered block parameters `_1`..`_9`.
    if let [b'_', b'1'..=b'9'] = name {
        return false;
    }
    match name.first() {
        Some(&c) if c == b'_' || c.is_ascii_lowercase() => {}
        _ => return false,
    }
    name[1..]
        .iter()
        .all(|&c| c == b'_' || c.is_ascii_alphanumeric())
}

///
/// Parameters information in *ISeqInfo*.
///
#[derive(Debug, Clone, Default, PartialEq)]
pub(crate) struct ParamsInfo {
    /// required
    required_num: usize,
    /// optional
    optional_num: usize,
    /// rest
    rest: Option<usize>,
    /// True when `rest` was introduced by a trailing comma (Prism's
    /// `ImplicitRestNode`, e.g. `|a,|`) rather than an explicit
    /// `*name` / `*`. An implicit rest behaves like a normal rest at
    /// block dispatch (extras absorbed, total positional bumped so
    /// `single_arg_expand` still triggers single-Array auto-splat),
    /// but does *not* count toward `arity` / strict-arity checks —
    /// `define_method(:m) { |a,| }; m.arity` is `1`, `m(1, 2)` raises
    /// `ArgumentError`, matching CRuby.
    rest_is_implicit: bool,
    /// post
    post_num: usize,
    // for param, req(incl. destruct slot), opt, rest, keyword, kw_rest, destructed local, block
    pub args_names: Vec<Option<IdentId>>,
    pub kw_names: Vec<IdentId>,
    /// Parallel to `kw_names`: `true` for a required keyword (`a:` with
    /// no default), `false` for an optional one (`a: default`). May be
    /// shorter than `kw_names` (e.g. native methods) — treat a missing
    /// entry as optional via `kw_is_required`.
    pub kw_required: Vec<bool>,
    pub kw_rest: Option<SlotId>,
    pub block_param: Option<IdentId>,
    forwarding: bool,
    /// `def f(*a, **k, &b) = g(*a, **k, &b)`: a method that only passes
    /// its rest, keyword rest and block on, compiled as `def f(...) =
    /// g(...)` is (`ast::BlockInfo::delegator`). The parameters keep
    /// their names; see [`Self::forwards`].
    delegator: bool,
    /// `true` when the sole parameter is the implicit `it` (Ruby 3.4).
    /// `#parameters` then reports it without a name.
    it_param: bool,
    /// `true` for `**nil` — the definition explicitly accepts no keywords,
    /// so passing any keyword raises `ArgumentError("no keywords accepted")`.
    forbid_keyword: bool,
    /// A variadic native (`BuiltinDef::variadic`): its rest slot
    /// is left `None` when nothing overflows the `VARIADIC_CAP` fixed
    /// slots, instead of an empty Array — see `Lfp::variadic_args`.
    native_rest_optional: bool,
    /// The positional ranges of a method whose accepted argument count
    /// depends on whether a block is given (`Array#fill`, `String#sub`,
    /// `Array#inject`). See `BlockArity`.
    block_arity: Option<BlockArity>,
}

///
/// The positional arity of a method that, like CRuby's
/// `rb_check_arity(argc, rb_block_given_p() ? m : n, …)`, accepts a
/// different number of arguments with and without a block.
///
/// The method is registered with the union of the two ranges, so the
/// argument binder lets every count either form accepts reach the body,
/// which checks the block-dependent bounds itself. A count outside the
/// union never gets there: the binder raises, and it takes the range it
/// reports from here, by whether the call passed a block, so that the
/// message reads as CRuby's (`[1].fill(1, 2, 3, 4)` "expected 1..3",
/// with a block "expected 0..2"). Only that error path reads it.
///
#[derive(Debug, Clone, Copy, PartialEq)]
pub(crate) struct BlockArity {
    with_block: (u16, u16),
    without_block: (u16, u16),
}

impl BlockArity {
    pub(crate) fn new(
        with_block: std::ops::RangeInclusive<usize>,
        without_block: std::ops::RangeInclusive<usize>,
    ) -> Self {
        Self {
            with_block: (*with_block.start() as u16, *with_block.end() as u16),
            without_block: (*without_block.start() as u16, *without_block.end() as u16),
        }
    }

    /// The smallest and largest counts either form accepts.
    pub(crate) fn union(&self) -> (usize, usize) {
        (
            self.with_block.0.min(self.without_block.0) as usize,
            self.with_block.1.max(self.without_block.1) as usize,
        )
    }

    /// The range a call with (`block_given`) or without a block accepts.
    pub(crate) fn range(&self, block_given: bool) -> std::ops::RangeInclusive<usize> {
        let (min, max) = if block_given {
            self.with_block
        } else {
            self.without_block
        };
        min as usize..=max as usize
    }
}

impl ParamsInfo {
    pub fn new(
        required_num: usize,
        optional_num: usize,
        rest: Option<usize>,
        rest_is_implicit: bool,
        post_num: usize,
        args_names: Vec<Option<IdentId>>,
        keyword_names: Vec<IdentId>,
        kw_required: Vec<bool>,
        kw_rest: Option<SlotId>,
        block_param: Option<IdentId>,
        forwarding: bool,
        it_param: bool,
        forbid_keyword: bool,
    ) -> Self {
        ParamsInfo {
            native_rest_optional: false,
            block_arity: None,
            required_num,
            optional_num,
            rest,
            rest_is_implicit,
            post_num,
            args_names,
            kw_names: keyword_names,
            kw_required,
            kw_rest,
            block_param,
            forwarding,
            delegator: false,
            it_param,
            forbid_keyword,
        }
    }

    pub(crate) fn set_delegator(&mut self) {
        self.delegator = true;
    }

    /// `**nil` — the definition explicitly forbids keyword arguments.
    pub(crate) fn forbid_keyword(&self) -> bool {
        self.forbid_keyword
    }

    /// Whether the sole parameter is the implicit `it` (reported
    /// anonymously by `#parameters`).
    pub(crate) fn it_param(&self) -> bool {
        self.it_param
    }

    pub fn new_attr_reader() -> Self {
        ParamsInfo::default()
    }

    pub fn new_attr_writer() -> Self {
        ParamsInfo {
            native_rest_optional: false,
            block_arity: None,
            required_num: 1,
            optional_num: 0,
            rest: None,
            rest_is_implicit: false,
            post_num: 0,
            args_names: vec![],
            kw_names: vec![],
            kw_required: vec![],
            kw_rest: None,
            block_param: None,
            forwarding: false,
            delegator: false,
            it_param: false,
            forbid_keyword: false,
        }
    }

    pub fn new_native(
        min: usize,
        max: usize,
        rest: bool,
        kw_names: Vec<IdentId>,
        kw_rest: bool,
    ) -> Self {
        let mut p = max;
        let kw_num = kw_names.len();
        ParamsInfo {
            native_rest_optional: false,
            block_arity: None,
            required_num: min,
            optional_num: max - min,
            rest: if rest {
                p += 1;
                Some(max)
            } else {
                None
            },
            rest_is_implicit: false,
            post_num: 0,
            args_names: vec![],
            kw_required: vec![false; kw_num],
            kw_names,
            kw_rest: if kw_rest {
                Some(SlotId::new((1 + p + kw_num) as u16))
            } else {
                None
            },
            block_param: None,
            forwarding: false,
            delegator: false,
            it_param: false,
            forbid_keyword: false,
        }
    }

    ///
    /// The number of required arguments.
    ///
    pub(crate) fn req_num(&self) -> usize {
        self.required_num
    }

    ///
    /// The number of required arguments.
    ///
    pub(crate) fn opt_num(&self) -> usize {
        self.optional_num
    }

    ///
    /// The number of required + optional arguments.
    ///
    pub(crate) fn reqopt_num(&self) -> usize {
        self.required_num + self.optional_num
    }

    ///
    /// The number of post arguments.
    ///
    pub(crate) fn post_num(&self) -> usize {
        self.post_num
    }

    ///
    /// The number of required (no-default) keyword arguments.
    ///
    pub(crate) fn required_kw_num(&self) -> usize {
        self.kw_required.iter().filter(|b| **b).count()
    }

    ///
    /// Whether the keyword at `idx` in `kw_names` is required.
    ///
    pub(crate) fn kw_is_required(&self, idx: usize) -> bool {
        self.kw_required.get(idx).copied().unwrap_or(false)
    }

    ///
    /// Whether this function accepts any keyword argument or `**kwrest`.
    ///
    pub(crate) fn has_keyword(&self) -> bool {
        !self.kw_names.is_empty() || self.kw_rest.is_some()
    }

    ///
    /// The name of the `**kwrest` parameter, if it has one. Anonymous
    /// `**` (and the synthetic kwrest of `...`) return `None`.
    ///
    pub(crate) fn kw_rest_name(&self) -> Option<IdentId> {
        let slot = self.kw_rest?;
        self.args_names.get(slot.0 as usize - 1).copied().flatten()
    }

    ///
    pub fn is_rest(&self) -> Option<u16> {
        self.rest.map(|i| i as u16)
    }

    /// See the `native_rest_optional` field.
    pub(crate) fn native_rest_optional(&self) -> bool {
        self.native_rest_optional
    }

    pub(crate) fn set_native_rest_optional(&mut self) {
        self.native_rest_optional = true;
    }

    /// See the `block_arity` field.
    pub(crate) fn block_arity(&self) -> Option<BlockArity> {
        self.block_arity
    }

    pub(crate) fn set_block_arity(&mut self, arity: BlockArity) {
        self.block_arity = Some(arity);
    }

    /// Like `is_rest`, but only returns the position when `rest` is
    /// an explicit `*name` / `*`. The trailing-comma `|a,|` form is
    /// not counted — used by arity reporting and the method-style
    /// strict-arity check so `|a,|` reports `arity = 1` and rejects
    /// extras at `define_method` call time, while still letting block
    /// dispatch absorb extras (via the regular `is_rest` path).
    pub fn is_explicit_rest(&self) -> Option<u16> {
        if self.rest_is_implicit {
            None
        } else {
            self.is_rest()
        }
    }

    pub fn rest_is_implicit(&self) -> bool {
        self.rest_is_implicit
    }

    /// Written `(...)`. What the method *is* for the compiler is
    /// [`Self::forwards`]; this is how it reads (`parameters`, `inspect`,
    /// whether `...` may be written in code eval'd in its scope).
    pub fn forwarding(&self) -> bool {
        self.forwarding
    }

    ///
    /// The method passes its rest, its keyword rest and perhaps its block
    /// on, and does nothing else with them: `(...)`, or a delegator
    /// written out (`*a, **k, &b`).
    ///
    /// Its keyword rest is `nil`, not an empty Hash, when it is given no
    /// keyword (no `CheckKwRest`), and its rest may be the marker of the
    /// lazy calling convention (`Store::lazy_forwarding_rest`): only the
    /// forwarding calls read the two, and they know. Whatever could read
    /// them by name puts the objects there first
    /// (`runtime::materialize_lazy_forwarding`).
    ///
    pub fn forwards(&self) -> bool {
        self.forwarding || self.delegator
    }

    /// See [`Self::forwards`]: the keyword rest of a delegator written
    /// out, which has a name to be read by.
    pub(crate) fn delegator_kw_rest(&self) -> Option<SlotId> {
        self.delegator.then_some(self.kw_rest).flatten()
    }

    ///
    /// The number of required + post arguments.
    ///
    pub fn min_positional_args(&self) -> usize {
        self.required_num + self.post_num
    }

    ///
    /// The number of required + optional + post arguments.
    ///
    pub fn max_positional_args(&self) -> usize {
        self.required_num + self.optional_num + self.post_num
    }

    ///
    /// The number of required + optional + rest + post arguments.
    ///
    pub fn total_positional_args(&self) -> usize {
        self.max_positional_args() + self.is_rest().is_some() as usize
    }

    /// The posiiton of keyword arguments.
    pub(crate) fn kw_reg_pos(&self) -> SlotId {
        // 1 is for self.
        SlotId(self.total_positional_args() as u16 + 1)
    }

    pub fn total_args(&self) -> usize {
        self.required_num
            + self.optional_num
            + self.post_num
            + self.rest.is_some() as usize
            + self.kw_names.len()
            + self.kw_rest.is_some() as usize
            + self.block_param.is_some() as usize
    }

    ///
    /// If `self` is "simple", return true.
    ///
    /// "simple" means that the function has no optional, post, rest, keyword, keywoed rest, and block parameters.
    ///
    pub fn is_simple(&self) -> bool {
        self.optional_num == 0
            && self.post_num == 0
            && self.is_rest().is_none()
            && self.kw_names.is_empty()
            && self.kw_rest.is_none()
            && self.block_param.is_none()
    }
}
