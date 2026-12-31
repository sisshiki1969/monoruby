use inline::InlineTable;
use monoasm::DestLabel;

use crate::ast::{DestructEntry, ParseResult};
use crate::bytecodegen::{BcLocal, CompileInfo, DestructureInfo, ForParamInfo, OptionalInfo};

use super::*;
use std::{cell::RefCell, pin::Pin};

mod basic_op;
mod chunked;
mod class;
mod class_dispatch;
mod function;
mod iseq;
mod jit_deps;
mod lazy_box;
mod method_cache;
mod refinement;
mod sites;
mod well_known;
pub use class::*;
pub(crate) use class_dispatch::*;
pub use function::*;
pub(crate) use iseq::*;
pub(crate) use lazy_box::{Empty, LazyBox};
use method_cache::GlobalMethodCache;
pub use refinement::RefinementSetId;
pub(crate) use refinement::RefinementTable;
pub use sites::*;
pub(crate) use well_known::DefinedAnswer;

/// The builtin methods of Array and Hash that walk their elements and
/// ask each the same question: `==`, `<=>`, `inspect`.
///
/// CRuby asks a nested Array / Hash with `rb_funcall`, one C frame per
/// nesting level. Here a call of a builtin is an invoker frame, the
/// native frame and the Rust frames around them, about 2 KiB per level,
/// which made data nested a thousand deep a SystemStackError (#2930). So
/// a walker that finds an Array / Hash whose method still resolves to
/// the builtin walks it itself: a Rust call per level, stopped by
/// `machine_stack::check`. Nothing of that is seen from Ruby, except by
/// a `TracePoint` on `:c_call`, under which the method is called.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum Walker {
    ArrayEq,
    HashEq,
    ArrayCmp,
    ArrayInspect,
    HashInspect,
}

impl Walker {
    pub(crate) const COUNT: usize = 5;
}

/// A class's `==` as C code calls it (`Store::funcall_eq_entry`).
#[derive(Clone, Copy)]
pub(crate) struct FuncallEq {
    pub(crate) func_id: FuncId,
    /// Its entry point and frame `Meta` when it is a native method of one
    /// argument: what `BasicObject#!=`, whose own frame already holds the
    /// receiver and that argument, needs to run it there instead of
    /// pushing a second frame through the invoker.
    pub(crate) native: Option<(Meta, BuiltinFn)>,
    /// Whether it is public: callable by the `==` operator written at any
    /// site, where the two above are for a caller that does not ask
    /// (`Executor::plain_eq`).
    pub(crate) public: bool,
}

impl std::fmt::Debug for FuncallEq {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "FuncallEq({:?}, native: {})",
            self.func_id,
            self.native.is_some()
        )
    }
}

#[derive(Debug, Clone, PartialEq)]
pub(crate) struct MethodTableEntry {
    owner: ClassId,
    func_id: Option<FuncId>,
    visibility: Visibility,
    /// The method's *original* definition name, tracked through
    /// `alias_method` and `define_method`-from-(Unbound)Method so that
    /// `Method#original_name` and the `#name(original)` form of
    /// `Method#inspect` can recover it. For a plainly-defined method
    /// (`def`, `attr_*`, builtin) this equals the entry's own name.
    original_name: IdentId,
    /// This entry only re-declares an *inherited* method's visibility
    /// (`public :inherited_method` in a subclass): it shares the
    /// inherited `func_id` so visibility introspection works, but it is
    /// not a definition — `super` resolution must not treat the class
    /// as a position of the method body (`Store::body_entry`).
    visibility_shadow: bool,
    /// Created by `alias_method` / the `alias` keyword. `original_name`
    /// cannot stand in for this: `define_method(name, method_obj)` also
    /// records the source's name there, yet CRuby treats it as an
    /// ordinary ISEQ definition while an alias entry is its own method
    /// type (`VM_METHOD_TYPE_ALIAS`) — which `Refinement#import_methods`
    /// refuses even when the aliased body is written in Ruby.
    ///
    /// The value is the class whose own table holds the definition the
    /// alias was made from (CRuby's `defined_class` of the original
    /// entry): `super` in the body starts there, not at the class the
    /// alias was written in, when the two differ (`alias_method :m, :m`
    /// in a subclass).
    alias_of: Option<ClassId>,
}

impl MethodTableEntry {
    pub fn func_id(&self) -> Option<FuncId> {
        self.func_id
    }

    pub fn owner(&self) -> ClassId {
        self.owner
    }

    pub fn original_name(&self) -> IdentId {
        self.original_name
    }

    pub fn visibility(&self) -> Visibility {
        self.visibility
    }

    pub fn is_visibility_shadow(&self) -> bool {
        self.visibility_shadow
    }

    /// This method as the visibility shadow *shadow* in front of it presents
    /// it: the shadow's owner and visibility, this method's body.
    fn redeclared_by(self, shadow: &Self) -> Self {
        MethodTableEntry {
            owner: shadow.owner,
            visibility: shadow.visibility,
            ..self
        }
    }

    pub fn is_alias(&self) -> bool {
        self.alias_of.is_some()
    }

    /// For an alias, the class whose own table holds the definition it
    /// was made from.
    pub fn alias_of(&self) -> Option<ClassId> {
        self.alias_of
    }

    pub fn is_public(&self) -> bool {
        self.func_id.is_some() && self.visibility == Visibility::Public
    }

    pub fn is_private(&self) -> bool {
        self.func_id.is_some() && self.visibility == Visibility::Private
    }

    pub fn is_public_protected(&self) -> bool {
        self.func_id.is_some()
            && matches!(self.visibility, Visibility::Protected | Visibility::Public)
    }
}

/// How many [`ISeqInfo`]s / [`CallSiteInfo`]s one chunk of their tables
/// holds (`chunked.rs`): what the tables can have allocated without using.
const ISEQ_CHUNK: usize = 64;
const CALLSITE_CHUNK: usize = 512;

pub struct Store {
    /// Facts about builtin methods the fast paths test for (`well_known.rs`).
    well_known: well_known::WellKnown,
    /// The JIT dependency index (`jit_deps.rs`).
    jit_deps: jit_deps::JitDeps,
    /// function info.
    pub(crate) functions: function::Funcs,
    /// `(class, method)` pairs the VM / JIT fast paths assume — see
    /// `basic_op::BasicOpTable` and `doc/bop_redefinition.md`.
    basic_ops: basic_op::BasicOpTable,
    /// The builtin `Proc#call` and its name, recorded once the builtins
    /// have finished defining themselves (`Store::record_builtin_to_s`);
    /// `None` until then.
    proc_call: Option<(IdentId, FuncId)>,
    /// Set for good once `Proc#call` has stopped resolving to that builtin
    /// (redefined, removed, refined, or shadowed by a prepended module):
    /// from then on `blk.call(..)` on a `&block` parameter is an ordinary
    /// call again, not a `yield` (`Opcode::BlockParamYields`). Compiled
    /// code tests the byte in place (`GLOBALS_PROC_CALL_REDEFINED`).
    pub(crate) proc_call_redefined: bool,
    /// ISeq info.
    pub(crate) iseqs: chunked::ChunkedVec<ISeqInfo, ISEQ_CHUNK>,
    /// The program's name, `$0` as it is now: its bytes and its encoding.
    /// A frame with no Ruby frame below it on its stack is shown at it
    /// ([`Store::root_frame_line`]).
    program_name: (Vec<u8>, crate::value::Encoding),
    /// The interpreter's trace mode (`doc/tracepoint.md` §5): 0 while no
    /// enabled `TracePoint` asks for an event of the ordinary execution
    /// path, 1 for the frame events (`:call`, `:return`, `:b_call`,
    /// `:b_return`), 2 when an instruction-level one (`:line`, `:rescue`)
    /// is asked for too; `TRACE_ALLOC` is set in it while allocations are
    /// recorded (`alloc_trace`). Non-zero means nothing is compiled and nothing
    /// compiled is entered.
    pub(crate) trace_level: u8,
    /// What `Coverage` counts (`crate::coverage`).
    pub(crate) coverage: crate::coverage::Coverage,
    /// Whether any object has had an instance-variable order recorded
    /// (`Store::ordered_ivars`): until one has, no listing looks for one.
    pub(crate) ivar_order_used: bool,
    /// Whether some method entry holds the definition name of its
    /// function over another original name: `alias map collect` where
    /// `collect` is a core twin of `map` (`Module#__define_twin`), whose
    /// original name is its own. Until one does, a frame dispatched by
    /// its definition name went through an entry of that original name
    /// (`builtins::kernel::calling_method_name`).
    definition_name_aliased: bool,
    /// The trivial-body hints taken off their iseqs while in trace mode
    /// (a hinted method is answered without a frame, so it would raise no
    /// event), with the entry of each such method's frameless wrapper.
    trace_saved_hints: Vec<(ISeqId, ISeqHint)>,
    trace_saved_entries: Vec<(FuncId, monoasm::CodePtr)>,
    /// While `:c_call` / `:c_return` are traced, the traced stub every
    /// native method is entered through (`Globals::set_native_trace`)...
    native_trace_stub: Option<monoasm::CodePtr>,
    /// ... and each such method's own entry, by `FuncId`.
    native_trace_entries: Vec<Option<monoasm::CodePtr>>,
    ///
    /// Every literal `Value` any bytecode holds, in one flat pool.
    ///
    /// These exist to keep the literals alive (only the heap walk of
    /// `ObjectSpace` reads them, to leave them out — the bytecode carries
    /// the `Value` in its operand), and they are immortal once bytecodegen has emitted them. Pooling them here rather
    /// than in a `Vec` per `ISeqInfo` is what makes the GC's cost
    /// proportional to the number of literals instead of the number of
    /// ISeqs: activerecord has 8.7k literals spread over 23k ISeqs, so the
    /// per-ISeq form chased 23k cold `Vec` headers per collection to reach
    /// them.
    ///
    literals: Vec<Value>,
    /// class table.
    pub(in crate::globals) classes: ClassInfoTable,
    /// call site info.
    callsite_info: chunked::ChunkedVec<CallSiteInfo, CALLSITE_CHUNK>,
    /// const access site info.
    constsite_info: Vec<ConstSiteInfo>,
    ///
    /// The const sites whose inline cache is populated — the only ones
    /// holding a `Value`. Appended by `set_const_cache` on the first
    /// `None` → `Some` transition (`ConstSiteInfo::indexed`), which is the
    /// only way a cache appears; a cache is never cleared, only overwritten
    /// or marked stale (`ClassInfoTable::const_name_changed`).
    ///
    cached_constsites: Vec<ConstSiteId>,
    /// opt case branch info.
    optcase_info: Vec<OptCaseInfo>,
    /// inline info.
    pub(crate) inline_info: InlineTable,
    /// Global method cache: memoizes `name` × `class` → method-table
    /// entry lookups, cleared as a whole when class_version moves on.
    /// In a `RefCell` because lookups happen behind `&Store` (including
    /// during JIT compilation); the borrow never outlives a single
    /// cache probe/fill.
    method_cache: RefCell<GlobalMethodCache>,
    /// What the JIT keeps about a megamorphic call site from one
    /// compilation to the next (`sites.rs`, [`MegamorphicSite`]). Behind a
    /// `RefCell` for the reason `method_cache` is: the compiler holds
    /// `&Store`.
    megamorphic_sites: RefCell<HashMap<CallSiteId, MegamorphicSite>>,
    /// Warnings produced during parsing / bytecode compilation (e.g. a
    /// hash literal with a duplicated literal key, or prism parse
    /// warnings forwarded via `ParseResult::warnings`). Bytecodegen has
    /// no `Executor`, so it can't route a warning through the
    /// redirectable `$stderr`; the messages are buffered here and
    /// flushed by `Executor::flush_compile_warnings` right after
    /// compilation, before the compiled code runs. The `bool` marks
    /// verbose-level warnings, printed only when `$VERBOSE` is `true`.
    pub(crate) compile_warnings: Vec<(String, bool)>,
    /// Which `def`s are compiled on their method's first call
    /// ([`LazyBody`], [`LazyScope`]).
    pub(crate) lazy_scope: LazyScope,
    /// The source a method of a copied class was last compiled from
    /// ([`LazyBody::Copy`]): the others of the class are likely in it.
    pub(crate) copy_source: bytecodegen::CopySources,
    /// Interned refinement sets, the union of refined method names, and
    /// the "any refinement exists" gate. See `globals/store/refinement.rs`
    /// and `doc/refinements.md` §6.
    refinements: RefinementTable,
    /// `FuncId` of the *main script*'s toplevel body, once compiled.
    /// Distinguishes it from a `require`d file's toplevel (both are
    /// `new_main` bodies stamped `IdentId::_MAIN`): backtraces label
    /// this one `<main>` rather than `<top (required)>`, and a first
    /// read of `TOPLEVEL_BINDING` looks for this frame to build the
    /// binding over (`Executor::materialize_toplevel_binding`).
    main_script_fid: Option<FuncId>,
    /// `FuncId` of an empty toplevel body, compiled once at startup.
    /// Supplies the `Meta` for the outer-less heap frame a
    /// `TOPLEVEL_BINDING` gets when it is read while no main script
    /// frame is running (during a `-r` require, or from a thread).
    empty_toplevel_fid: Option<FuncId>,
    /// The empty Ruby scopes the bindings of `Method#to_proc` procs are
    /// made of (`builtins::proc::method_binding_scope`), by the body of
    /// the method; `None` is the one of every method without a body.
    /// Only bytecode is shared, never the receiver or the local variables.
    pub(crate) method_binding_fids: HashMap<Option<ISeqId>, FuncId>,
    /// The encoding `#inspect` renders into when that is not UTF-8 —
    /// CRuby's `rb_str_inspect` `resenc`, which is
    /// `Encoding.default_internal` if one is set and `default_external`
    /// otherwise (US-ASCII in its place when it is not
    /// ASCII-compatible). `None` means UTF-8, where monoruby's own
    /// strings already live and nothing needs escaping.
    ///
    /// A cache of those two gvars, refreshed whenever either moves
    /// (`encoding::refresh_inspect_escape`). It lives here, rather than
    /// being read from the gvars where it is defined, because the
    /// renderers that need it — `Value::debug`, `inspect_symbol` — are
    /// handed a `Store` and nothing more.
    inspect_escape: Option<crate::value::Encoding>,
}

impl Store {
    /// See the field.
    pub(crate) fn definition_name_aliased(&self) -> bool {
        self.definition_name_aliased
    }
}

impl Store {
    /// Does `#inspect` escape non-ASCII to `\uXXXX` in this process?
    /// See the [`inspect_escape`](Store::inspect_escape) field.
    pub(crate) fn inspect_escape(&self) -> bool {
        self.inspect_escape.is_some()
    }

    /// The encoding an escaped `#inspect` rendering carries. Only
    /// meaningful where [`inspect_escape`](Store::inspect_escape) holds.
    pub(crate) fn inspect_escape_encoding(&self) -> crate::value::Encoding {
        self.inspect_escape
            .unwrap_or(crate::value::Encoding::UsAscii)
    }

    pub(crate) fn set_inspect_escape(&mut self, enc: Option<crate::value::Encoding>) {
        self.inspect_escape = enc;
        crate::vm::REGEXP_MESSAGE_RESENC.with(|c| c.set(enc));
    }
}

impl std::ops::Deref for Store {
    type Target = ClassInfoTable;
    fn deref(&self) -> &Self::Target {
        &self.classes
    }
}

impl std::ops::DerefMut for Store {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.classes
    }
}

impl std::ops::Index<FuncId> for Store {
    type Output = FuncInfo;
    fn index(&self, index: FuncId) -> &FuncInfo {
        &self.functions[index]
    }
}

impl std::ops::IndexMut<FuncId> for Store {
    fn index_mut(&mut self, index: FuncId) -> &mut FuncInfo {
        &mut self.functions[index]
    }
}

impl std::ops::Index<ISeqId> for Store {
    type Output = ISeqInfo;
    fn index(&self, index: ISeqId) -> &ISeqInfo {
        &self.iseqs[index.get()]
    }
}

impl std::ops::IndexMut<ISeqId> for Store {
    fn index_mut(&mut self, index: ISeqId) -> &mut ISeqInfo {
        &mut self.iseqs[index.get()]
    }
}

impl std::ops::Index<ClassId> for Store {
    type Output = ClassInfo;
    fn index(&self, index: ClassId) -> &ClassInfo {
        &self.classes[index]
    }
}

impl std::ops::IndexMut<ClassId> for Store {
    fn index_mut(&mut self, index: ClassId) -> &mut ClassInfo {
        &mut self.classes[index]
    }
}

impl std::ops::Index<ConstSiteId> for Store {
    type Output = ConstSiteInfo;
    fn index(&self, index: ConstSiteId) -> &ConstSiteInfo {
        &self.constsite_info[index.0 as usize]
    }
}

// NOTE: deliberately no `IndexMut<ConstSiteId>`. The only mutable field is
// the inline cache, and writing it must go through `set_const_cache` so the
// GC's `cached_constsites` index stays in step.

impl std::ops::Index<CallSiteId> for Store {
    type Output = CallSiteInfo;
    fn index(&self, index: CallSiteId) -> &CallSiteInfo {
        &self.callsite_info[index.0 as usize]
    }
}

impl std::ops::IndexMut<CallSiteId> for Store {
    fn index_mut(&mut self, index: CallSiteId) -> &mut CallSiteInfo {
        &mut self.callsite_info[index.0 as usize]
    }
}

//impl std::ops::IndexMut<CallSiteId> for Store {
//    fn index_mut(&mut self, index: CallSiteId) -> &mut CallSiteInfo {
//        &mut self.callsite_info[index.0 as usize]
//    }
//}

impl std::ops::Index<OptCaseId> for Store {
    type Output = OptCaseInfo;
    fn index(&self, index: OptCaseId) -> &Self::Output {
        &self.optcase_info[index.0 as usize]
    }
}

impl alloc::GC<RValue> for Store {
    ///
    /// Scan the interpreter's own tables for `Value`s.
    ///
    /// This is the bulk of every collection — the object graph reachable
    /// from frames and globals is comparatively tiny — so each table is
    /// walked through a side index of exactly the entries that can hold a
    /// `Value`, never the table itself. On activerecord that is the
    /// difference between visiting ~52k `FuncInfo`/`ISeqInfo`/`ConstSiteInfo`
    /// entries and visiting the ~13k that actually carry one.
    ///
    fn mark(&self, alloc: &mut alloc::Allocator<RValue>) {
        self.functions.mark(alloc);
        self.literals.iter().for_each(|v| v.mark(alloc));
        self.jit_deps
            .jit_iseqs
            .iter()
            .for_each(|&id| self[id].mark(alloc));
        self.cached_constsites
            .iter()
            .for_each(|&id| self[id].mark(alloc));
        // Constants and class variables mutate, so a side index cannot
        // shrink this one: nearly every class holds a `Value`. `ClassInfo`
        // instead carries a dirty flag and skips its own tables when a minor
        // collection cannot free anything in them — see `ClassInfo::mark`.
        #[cfg(feature = "gc-debug")]
        if !alloc.is_full_mark() {
            for info in self.classes.table.iter() {
                if !info.is_dirty() {
                    info.assert_all_values_old(alloc);
                }
            }
        }
        self.classes.table.iter().for_each(|info| info.mark(alloc));
    }
}

impl Store {
    /// Mark the Procs that are bodies of methods of the class itself
    /// (`define_method` with a block).
    pub(crate) fn mark_method_bodies(
        &self,
        class_id: ClassId,
        alloc: &mut alloc::Allocator<RValue>,
    ) {
        use alloc::GC;
        for func_id in self[class_id].own_func_ids() {
            self[func_id].mark(alloc);
        }
    }

    /// `"file:line"` of the instruction at `pc`: looked for in the iseq
    /// `cfp` runs, then (a JIT-inlined callee's instruction runs in its
    /// caller's frame) among every iseq.
    pub(crate) fn location_of_pc(&self, cfp: Cfp, pc: BytecodePtr) -> Option<String> {
        let own = self[cfp.lfp().func_id()].is_iseq().map(|id| &self[id]);
        let info = own
            .filter(|info| info.contains_pc(pc))
            .or_else(|| self.iseqs.iter().find(|info| info.contains_pc(pc)))?;
        let loc = info.sourcemap[info.get_pc_index(Some(pc)).to_usize()];
        Some(format!(
            "{}:{}",
            info.sourceinfo.file_name(),
            info.sourceinfo.get_line(&loc)
        ))
    }

    ///
    /// A tally of what the compiled program costs in memory, printed at
    /// exit when `MONORUBY_STORE_STATS` is set.
    ///
    /// Peak RSS says a file's compiled form is the largest thing monoruby
    /// builds from it — several times prism's tree and an order of
    /// magnitude more than the intermediate AST. This says which table.
    ///
    pub fn memory_report(&self) -> String {
        use std::fmt::Write;
        let mut iseq = iseq::ISeqHeapSize::default();
        for info in self.iseqs.iter() {
            iseq += info.heap_size();
        }
        let headers = self.iseqs.capacity() * size_of::<ISeqInfo>();
        let mut out = String::new();
        writeln!(
            out,
            "iseqs: {} ({} bytecode instructions), size_of::<ISeqInfo>() = {}\n\
             callsites: {}, size_of::<CallSiteInfo>() = {}",
            self.iseqs.len(),
            iseq.insts,
            size_of::<ISeqInfo>(),
            self.callsite_info.len(),
            size_of::<CallSiteInfo>(),
        )
        .unwrap();
        writeln!(
            out,
            "basic blocks: {}, edges: {}",
            iseq.bb.blocks, iseq.bb.edges
        )
        .unwrap();
        let with_extras = self
            .callsite_info
            .iter()
            .filter(|c| {
                !c.splat_pos().is_empty()
                    || !c.kw_args().is_empty()
                    || !c.hash_splat_pos().is_empty()
            })
            .count();
        writeln!(
            out,
            "  of which with splat/kw/hash-splat: {with_extras} ({:.1}%)",
            100.0 * with_extras as f64 / self.callsite_info.len().max(1) as f64,
        )
        .unwrap();
        let with_cold = self.callsite_info.iter().filter(|c| c.has_cold()).count();
        let with_pmc = self
            .callsite_info
            .iter()
            .filter(|c| !c.pmc.entries().is_empty())
            .count();
        writeln!(
            out,
            "  of which with twins/profiles: {with_cold} ({:.1}%), with a recorded PMC: {with_pmc} ({:.1}%)\n\
             table slack: iseqs {} of {} slots unused, callsites {} of {}",
            100.0 * with_cold as f64 / self.callsite_info.len().max(1) as f64,
            100.0 * with_pmc as f64 / self.callsite_info.len().max(1) as f64,
            self.iseqs.capacity() - self.iseqs.len(),
            self.iseqs.capacity(),
            self.callsite_info.capacity() - self.callsite_info.len(),
            self.callsite_info.capacity(),
        )
        .unwrap();
        let with_jit = self.iseqs.iter().filter(|i| i.has_jit_state()).count();
        let with_rare = self.iseqs.iter().filter(|i| i.rare.is_allocated()).count();
        writeln!(
            out,
            "iseqs with JIT state: {with_jit} ({:.1}%), with handlers / rescue sites: {with_rare} ({:.1}%)",
            100.0 * with_jit as f64 / self.iseqs.len().max(1) as f64,
            100.0 * with_rare as f64 / self.iseqs.len().max(1) as f64,
        )
        .unwrap();
        let mut row = |name: &str, bytes: usize| {
            writeln!(
                out,
                "  {name:<22} {:>9.2} MB",
                bytes as f64 / (1 << 20) as f64
            )
            .unwrap()
        };
        row("ISeqInfo headers", headers);
        row("bytecode", iseq.bytecode);
        row("sourcemap", iseq.sourcemap);
        row("sp", iseq.sp);
        row("bb entries", iseq.bb.entries);
        row("bb pred/succ vecs", iseq.bb.edge_vecs);
        row("bb_map", iseq.bb.bb_map);
        row("bb_head", iseq.bb.bb_head);
        row("bb loops", iseq.bb.loops);
        row("callsite_map", iseq.callsite_map);
        row("locals", iseq.locals);
        row("jit_entry", iseq.jit_entry);
        row("iseq other", iseq.other);
        row(
            "callsite_info",
            self.callsite_info.capacity() * size_of::<CallSiteInfo>(),
        );
        row(
            "constsite_info",
            self.constsite_info.capacity() * size_of::<ConstSiteInfo>(),
        );
        row("literals", self.literals.capacity() * size_of::<Value>());
        let total = headers
            + iseq.bytecode
            + iseq.sourcemap
            + iseq.sp
            + iseq.bb.entries
            + iseq.bb.edge_vecs
            + iseq.bb.bb_map
            + iseq.bb.bb_head
            + iseq.bb.loops
            + iseq.callsite_map
            + iseq.locals
            + iseq.jit_entry
            + iseq.other
            + self.callsite_info.capacity() * size_of::<CallSiteInfo>()
            + self.constsite_info.capacity() * size_of::<ConstSiteInfo>()
            + self.literals.capacity() * size_of::<Value>();
        row("TOTAL", total);
        out
    }

    ///
    /// Root a bytecode literal. Called once per literal, from bytecodegen.
    ///
    pub(crate) fn push_literal(&mut self, v: Value) {
        self.literals.push(v);
    }

    /// Every literal a bytecode holds, for the heap walk of `ObjectSpace`.
    pub(crate) fn literals(&self) -> &[Value] {
        &self.literals
    }

    pub(super) fn new() -> Self {
        Self {
            well_known: well_known::WellKnown::new(),
            jit_deps: jit_deps::JitDeps::default(),
            functions: function::Funcs::default(),
            basic_ops: basic_op::BasicOpTable::new(),
            proc_call: None,
            proc_call_redefined: false,
            iseqs: chunked::ChunkedVec::new(),
            program_name: (vec![], crate::value::Encoding::UsAscii),
            trace_level: 0,
            coverage: crate::coverage::Coverage::default(),
            ivar_order_used: false,
            definition_name_aliased: false,
            trace_saved_hints: vec![],
            trace_saved_entries: vec![],
            native_trace_stub: None,
            native_trace_entries: vec![],
            literals: vec![],
            constsite_info: vec![],
            cached_constsites: vec![],
            callsite_info: chunked::ChunkedVec::new(),
            optcase_info: vec![],
            classes: ClassInfoTable::new(),
            inline_info: InlineTable::default(),
            method_cache: RefCell::new(GlobalMethodCache::default()),
            megamorphic_sites: RefCell::new(HashMap::default()),
            compile_warnings: vec![],
            lazy_scope: LazyScope::from_env(),
            copy_source: Default::default(),
            refinements: RefinementTable::new(),
            main_script_fid: None,
            empty_toplevel_fid: None,
            method_binding_fids: HashMap::default(),
            inspect_escape: None,
        }
    }

    ///
    /// Record the *main script*'s toplevel body (see the field docs).
    ///
    pub(crate) fn set_main_script_fid(&mut self, fid: FuncId) {
        self.main_script_fid = Some(fid);
    }

    pub(crate) fn main_script_fid(&self) -> Option<FuncId> {
        self.main_script_fid
    }

    ///
    /// Number of constant sites recorded so far. Paired with
    /// [`Self::names_constant_since`] to ask what a just-finished
    /// compilation referenced.
    ///
    pub(crate) fn const_site_len(&self) -> usize {
        self.constsite_info.len()
    }

    ///
    /// Does any constant site recorded since *start* name *name*
    /// (as the constant itself or as a qualifier)?
    ///
    pub(crate) fn names_constant_since(&self, start: usize, name: IdentId) -> bool {
        self.constsite_info[start.min(self.constsite_info.len())..]
            .iter()
            .any(|site| site.name == name || site.prefix.contains(&name))
    }

    pub(crate) fn set_empty_toplevel_fid(&mut self, fid: FuncId) {
        self.empty_toplevel_fid = Some(fid);
    }

    pub(crate) fn empty_toplevel_fid(&self) -> Option<FuncId> {
        self.empty_toplevel_fid
    }

    ///
    /// *obj* is an fstring (CRuby's `RSTRING_FSTR`): the one String of
    /// its content (`rvalue::fstring`) — a frozen string literal, `-str`,
    /// a `"lit".freeze`, a Hash's copy of a String key, a `Symbol#name`,
    /// a `Module#name`. Such a String is shared by everything that names
    /// the same content, so it cannot be given a singleton class: `rb_singleton_class` raises
    /// TypeError for it, where any other frozen String gets a (frozen)
    /// one. The answer is a header bit (`Header::is_fstr`).
    ///
    pub(crate) fn is_fstring(&self, obj: Value) -> bool {
        obj.try_rvalue().is_some_and(|rv| rv.is_fstr())
    }

    pub fn iseq(&self, func_id: FuncId) -> &ISeqInfo {
        let iseq = self[func_id].as_iseq();
        &self[iseq]
    }

    pub fn iseq_mut(&mut self, func_id: FuncId) -> Option<&mut ISeqInfo> {
        let iseq = self[func_id].is_iseq()?;
        Some(&mut self[iseq])
    }

    pub fn ancestors(&self, class_id: ClassId) -> Vec<Module> {
        // CRuby's `Module#ancestors` returns just the module itself
        // (plus iclasses for any included/prepended modules) when called
        // on a plain Module — `Module.new.ancestors == [#<Module>]` and
        // `module M; end; M.ancestors == [M]`. monoruby's class store
        // sets every Module's superclass to `Object` for method-lookup
        // purposes, so the naive walk would include
        // `[M, Object, Kernel, BasicObject]`. Stop the walk when leaving
        // the iclass-included region under a non-class receiver.
        //
        // For prepend support we follow CRuby's rule: a class/module that
        // has an `origin` pointer (i.e. has been the target of a
        // `prepend`) is *not* rendered at its head position; instead it
        // shows up where its origin iclass sits in the chain. Iclass
        // entries are rendered as the underlying module/class that they
        // wrap so `[Klass, Module, Klass]` becomes `[Module, Klass]` —
        // matching CRuby's `[m, c, Object, ...]` output.
        let start = self[class_id].get_module();
        let receiver_is_class = start.as_val().ty() == Some(ObjTy::CLASS);
        let mut class = start;
        let mut v = Vec::new();
        // Decide whether to push the head node: skip if it has an
        // origin (its content surfaces via the origin iclass later).
        if !class.has_origin() {
            v.push(class);
        }
        while let Some(super_class) = class.superclass() {
            // For a Module receiver, stop walking once we leave the
            // mixed-in iclass chain — i.e. once the next ancestor is the
            // first real Class (`Object`). The mixed-in modules are
            // wrapped in iclass entries that still report themselves with
            // `is_iclass()`, so the walk stays correct for things like
            // `m.include otherm; m.ancestors == [m, otherm]`.
            if !receiver_is_class
                && super_class.as_val().ty() == Some(ObjTy::CLASS)
                && !super_class.is_iclass()
            {
                break;
            }
            // Render this node. For an iclass, render the wrapped
            // module/class (look up by class_id) so a prepended class
            // doesn't surface as a `Module` value. For a real
            // class/module, push it directly — but if it has an origin
            // it's already shadowed by its origin iclass and should be
            // skipped (matching CRuby's `p == RCLASS_ORIGIN(p)` test).
            if super_class.is_iclass() {
                let underlying = self[super_class.id()].get_module();
                v.push(underlying);
            } else if !super_class.has_origin() {
                v.push(super_class);
            }
            class = super_class;
        }
        v
    }

    pub fn show_ancestors(&self, class_id: ClassId) {
        let mut class = self[class_id].get_module();
        eprint!(
            "ancestors of {:?}<{}>: ",
            class.id(),
            class.id().get_name(self),
        );
        while let Some(class_) = class.superclass() {
            eprint!("{:?}<{}> ", class_.id(), class_.id().get_name(self),);
            class = class_;
        }
        eprintln!("");
    }
}

impl Store {
    /// Start reporting basic-op redefinitions. Called once, after the Rust
    /// builtins, `builtins/*.rb` and the gems have finished defining
    /// themselves — their own definitions are exactly the ones the table
    /// names, so arming any earlier reports the interpreter monkey-patching
    /// itself. See `basic_op::BasicOpTable`.
    /// See `BasicOpTable::set_traced`.
    pub(crate) fn set_basic_ops_traced(&mut self, traced: bool) {
        self.basic_ops.set_traced(traced);
    }

    /// From here on a builtin a program replaces or removes is
    /// remembered, for [`Self::builtin_method`].
    pub(crate) fn arm_original_builtins(&mut self) {
        self.classes.original_builtins_armed = true;
    }

    pub(crate) fn arm_basic_ops(&mut self) {
        // Snapshot what every pair resolves to right now. The mixin
        // checks compare against this baseline, so that including a
        // module a basic-op class already carries — `Comparable`, say —
        // is recognised as changing nothing.
        let resolved = self
            .basic_ops
            .pairs()
            .into_iter()
            .map(|(class_id, name)| ((class_id, name), self.resolve_basic_op(class_id, name)))
            .collect();
        self.basic_ops.arm(resolved);
    }

    /// Whether any basic op has been redefined. Read by the fast paths that
    /// live in Rust rather than in the swappable dispatch table — currently
    /// `runtime::{get_index, set_index}`.
    pub(crate) fn basic_op_redefined(&self) -> bool {
        self.basic_ops.redefined()
    }

    /// The basic ops replaced since the last call, for CRuby's
    /// `:performance` warning. See
    /// [`Executor::warn_redefined_basic_ops`].
    pub(crate) fn take_basic_op_warnings(&mut self) -> Vec<(ClassId, IdentId)> {
        self.basic_ops.take_pending_warnings()
    }

    /// Whether `class_id#name` is one of the [`BASIC_OP_DEFS`] pairs — i.e.
    /// whether redefining it is *tracked*, so a body that inlined it
    /// guard-free gets evicted. A pair outside the table is never marked
    /// redefined, so a guard-free inline of it would survive a redefinition
    /// forever; the JIT's direct-fire paths check this before recording a
    /// dependency on one.
    pub(crate) fn is_basic_op_pair(&self, class_id: ClassId, name: IdentId) -> bool {
        self.basic_ops.contains(class_id, name)
    }

    /// Whether `class_id#name` — a pair in `BASIC_OP_DEFS` — has been
    /// replaced, so the fast path that assumed it must dispatch instead.
    /// Gated on the cheap global bool, so a program that redefines nothing
    /// never reaches the set probe.
    pub(crate) fn basic_op_redefined_for(&self, class_id: ClassId, name: IdentId) -> bool {
        self.basic_ops.redefined_pair(class_id, name)
    }

    /// Whether `class_id#name` has been replaced by a definition or by
    /// a refinement of any scope: [`Self::basic_op_redefined_for`]
    /// without the tracing that turns every operator into a call.
    pub(crate) fn basic_op_replaced(&self, class_id: ClassId, name: IdentId) -> bool {
        self.basic_ops.globally_redefined_pair(class_id, name)
            || self.basic_ops.refined_pair(class_id, name)
    }

    /// What `class_id#name` resolved to when the basic-op table was armed
    /// (after the builtins finished defining themselves, before user code
    /// ran) — the definition monoruby's own Ruby-written core is bound to,
    /// whatever the live method table says now. `None` for a pair the table
    /// does not track, or before it is armed.
    /// Whether a `case` whose `when` values are all literals compares by
    /// value still (CRuby's `opt_case_dispatch`): no `===` of a class it
    /// dispatches on was ever replaced.
    pub(crate) fn case_dispatch_enabled(&self) -> bool {
        self.basic_ops.case_dispatch_enabled()
    }

    pub(crate) fn basic_op_armed_func(&self, class_id: ClassId, name: IdentId) -> Option<FuncId> {
        self.basic_ops.armed_func(class_id, name).flatten()
    }

    /// Whether `class_id#name` was replaced by something no lexical scope
    /// escapes — an ordinary redefinition rather than a refinement. The JIT
    /// must never inline one of these; see
    /// [`Self::basic_op_refined_in_scope`] for the other half.
    pub(crate) fn basic_op_globally_redefined_for(&self, class_id: ClassId, name: IdentId) -> bool {
        self.basic_ops.globally_redefined_pair(class_id, name)
    }

    ///
    /// Whether resolving `class_id#name` under *set* gives a different method
    /// than resolving it with no refinements at all.
    ///
    /// This is the question a body being compiled has to ask before inlining
    /// an operator that *some* refinement replaces: a refinement binds
    /// lexically, so a scope that never activated it still gets the builtin
    /// and may still inline.
    ///
    /// Answered by walking *set*'s own entries rather than by resolving the
    /// method twice and comparing. Resolving the unrefined side would go
    /// through the method cache, which reads the class version out of the
    /// thread-local `CODEGEN` — already mutably borrowed while the JIT is
    /// compiling, so it panics there. Walking the entries touches nothing
    /// but the class table.
    ///
    /// Deliberately inclusive: a refinement module's ancestors count too
    /// (CRuby activates them), and an entry found anywhere in that chain
    /// means "do not inline". Erring towards a real call is always sound;
    /// erring the other way would emit arithmetic the refinement was
    /// supposed to replace.
    ///
    pub(crate) fn basic_op_refined_in_scope(
        &self,
        class_id: ClassId,
        name: IdentId,
        set: RefinementSetId,
    ) -> bool {
        if set.is_empty() || !self.basic_ops.refined_pair(class_id, name) {
            return false;
        }
        self.refinements
            .entries(set)
            .iter()
            .filter(|(refined, _)| *refined == class_id)
            .any(|(_, module)| {
                self.ancestors(*module)
                    .iter()
                    .any(|m| self[m.id()].own_method_table().any(|(n, _)| *n == name))
            })
    }

    #[cfg(feature = "emit-bc")]
    pub(super) fn functions(&self) -> &[FuncInfo] {
        self.functions.functions()
    }

    pub(crate) fn func_len(&self) -> usize {
        self.functions.function_len()
    }

    /// Get class name of *ClassId*.
    pub(crate) fn get_class_name(&self, class: ClassId) -> String {
        // A refinement is identified by what it refines and where, never
        // by a constant it got bound to (`rb_mod_to_s`): as a method's
        // owner and as the receiver in a NameError message alike.
        if let (Some(refined), Some(owner)) = (
            self.classes[class].refined_class(),
            self.classes[class].refinement_owner(),
        ) {
            return format!(
                "#<refinement:{}@{}>",
                self.get_class_name(refined),
                self.get_class_name(owner)
            );
        }
        self.get_class_path(class)
    }

    /// How a NameError message shows a class or module (`name_err_mesg_to_str`):
    /// its `name` when it has one — a refinement bound to a constant is
    /// that constant here — and its `inspect` otherwise.
    pub(crate) fn nameerr_class_name(&self, class: ClassId) -> String {
        if self.classes[class].get_name().is_some() && !self.classes.is_name_erased(class) {
            self.get_class_path(class)
        } else {
            self.get_class_name(class)
        }
    }

    /// [`Self::get_class_path`] as bytes, when a name on the path has
    /// bytes or an encoding of its own (`ClassInfo::name_raw`); `None`
    /// otherwise, and for an anonymous class.
    #[inline]
    pub(crate) fn get_class_path_raw(
        &self,
        class: ClassId,
    ) -> Option<(Vec<u8>, crate::value::Encoding)> {
        if !class::any_raw_class_name() {
            return None;
        }
        self.get_class_path_raw_named(class)
    }

    #[cold]
    fn get_class_path_raw_named(
        &self,
        class: ClassId,
    ) -> Option<(Vec<u8>, crate::value::Encoding)> {
        if self.classes[class].get_name().is_none() || self.classes.is_name_erased(class) {
            return None;
        }
        self.classes.get_class_path_raw(class)
    }

    /// The name of *ClassId* as `Module#name` gives it (`rb_class_path`):
    /// [`Self::get_class_name`] without the refinement form.
    pub(crate) fn get_class_path(&self, class: ClassId) -> String {
        let class_obj = self.classes[class].get_module();
        match self.classes[class].get_name().filter(|_| {
            // An ancestor erased by `set_temporary_name(nil)` makes the
            // whole subtree anonymous again, so fall through to the
            // `#<Module:0x..>` rendering below.
            !self.classes.is_name_erased(class)
        }) {
            Some(name) => {
                // A name set explicitly via `Module#set_temporary_name`
                // overrides parent-chain rendering — CRuby returns the
                // bare leaf string, not `#<Module:0x..>::leaf`.
                if self.classes[class].is_name_explicit_temporary() {
                    return name.to_string();
                }
                let v: Vec<_> = self.classes.get_parents(class).into_iter().rev().collect();
                v.join("::")
            }
            None => match class_obj.is_singleton() {
                None => {
                    // Differentiate Module from Class for anonymous values.
                    let kind = if class_obj.as_val().ty() == Some(ObjTy::MODULE) {
                        "Module"
                    } else {
                        "Class"
                    };
                    format!("#<{kind}:0x{:016x}>", class_obj.as_val().id())
                }
                Some(base) => format!("#<Class:{}>", self.attached_object_name(base)),
            },
        }
    }

    /// The name of *class* when it is a plain one that the constant of
    /// that name in `Object` leads back to, which settles what
    /// `rb_path_to_class` finds for most classes. `None` says nothing:
    /// the path has to be looked up.
    pub(crate) fn toplevel_constant_name(&self, class: ClassId) -> Option<IdentId> {
        let info = &self.classes[class];
        if info.name_raw().is_some()
            || info.is_name_explicit_temporary()
            || info
                .parent_id()
                .is_some_and(|parent| parent != OBJECT_CLASS)
            || self.classes.is_name_erased(class)
        {
            return None;
        }
        let name = IdentId::try_get_id(info.get_name()?)?;
        let state = self.get_constant(OBJECT_CLASS, name)?;
        match state.kind {
            ConstStateKind::Loaded(v)
                if !state.is_deprecated() && v == info.get_module().as_val() =>
            {
                Some(name)
            }
            _ => None,
        }
    }

    /// `rb_any_to_s`: `#<ClassName:0x…` and then *end* (`>`, for the whole
    /// text). The class name is in its own encoding, which the text takes
    /// when the name is not ASCII; an ASCII one is BINARY, as `rb_sprintf`
    /// makes it (#1494).
    pub(crate) fn any_to_s(&self, v: Value, end: &str) -> RStringInner {
        use crate::value::Encoding;
        let class = v.real_class(self).id();
        let (name, enc) = match self.get_class_path_raw(class) {
            // (Text in UTF-16 could not be mixed with the rest.)
            Some((name, enc)) if enc.is_ascii_compatible() => (name, enc),
            _ => (self.get_class_name(class).into_bytes(), Encoding::UTF8),
        };
        let enc = if name.is_ascii() {
            Encoding::Ascii8
        } else {
            enc
        };
        let mut s = Vec::with_capacity(name.len() + end.len() + 21);
        s.extend_from_slice(b"#<");
        s.extend_from_slice(&name);
        s.extend_from_slice(b":0x");
        let id = v.id();
        s.extend((0..16).map(|i| b"0123456789abcdef"[(id >> (60 - i * 4)) as usize & 15]));
        s.extend_from_slice(end.as_bytes());
        RStringInner::from_vec_cr(s, enc, CodeRange::Unknown)
    }

    /// How a singleton class names the object it is attached to
    /// (`rb_mod_to_s`): a class or module by its own name, anything else
    /// as `rb_any_to_s` renders it — `#<String:0x…>`, never the object's
    /// `to_s` or `inspect`, so the class of the String `"xyz"` is
    /// `#<Class:#<String:0x…>>` and that of `main`
    /// `#<Class:#<Object:0x…>>`.
    pub(crate) fn attached_object_name(&self, attached: Value) -> String {
        if attached.is_class_or_module().is_some() {
            attached.to_s(self)
        } else {
            format!(
                "#<{}:0x{:016x}>",
                attached.get_real_class_name(self),
                attached.id()
            )
        }
    }

    ///
    /// Get the description of the function *func_id*, for the JIT logs,
    /// the dumps and the profiler.
    ///
    /// If the function is a method, the description is "*class_name*#*method_name*".
    /// if the function is a block, the description is "block in *method_name*".
    ///
    /// This is [`Self::func_label`] except that a method of a class with
    /// no permanent name keeps its owner (`#<Class:0x…>#foo`): the label
    /// CRuby prints drops it, which is what a backtrace wants and not
    /// what a profile of anonymous classes does.
    ///
    pub(crate) fn func_description(&self, func_id: FuncId) -> String {
        self.describe_func(func_id, None, LabelStyle::Description)
    }

    /// The label of the function *func_id* as CRuby prints it in a
    /// backtrace (`rb_gen_method_name`), without a frame to take a hint
    /// from.
    pub(crate) fn func_label(&self, func_id: FuncId) -> String {
        self.describe_func(func_id, None, LabelStyle::Label)
    }

    /// Like [`Self::func_label`], but with the executing frame's
    /// `self` as a hint: a method owned by several classes (e.g. the
    /// instance and singleton copies `module_function` creates) is
    /// labeled by the owner that actually dispatched — `Q.f` when
    /// called on the module, `Q#f` from an instance (CRuby).
    pub(crate) fn func_description_for(
        &self,
        func_id: FuncId,
        frame_self: Option<Value>,
    ) -> String {
        self.func_description_hinted(func_id, Self::label_hint(frame_self))
    }

    /// The part of a frame's `self` that [`Self::func_description_for`]
    /// labels by: the class or module it is, if it is one. A backtrace
    /// keeps this rather than `self`, so it holds no `Value`.
    pub(crate) fn label_hint(frame_self: Option<Value>) -> Option<ClassId> {
        frame_self
            .and_then(|sv| sv.is_class_or_module())
            .map(|module| module.id())
    }

    /// [`Self::func_description_for`] with the frame's `self` reduced to
    /// [`Self::label_hint`].
    pub(crate) fn func_description_hinted(&self, func_id: FuncId, hint: Option<ClassId>) -> String {
        self.describe_func(func_id, hint, LabelStyle::Label)
    }

    /// The label of the function *func_id* with no owner in it: `require`,
    /// `go`, `block in go` (CRuby's `location.label` of an iseq and the
    /// method id of a C function), which CRuby's old-style backtrace
    /// printer (`rb_backtrace_each`) shows.
    pub(crate) fn func_base_label(&self, func_id: FuncId) -> String {
        self.describe_func(func_id, None, LabelStyle::Base)
    }

    fn describe_func(&self, func_id: FuncId, hint: Option<ClassId>, label: LabelStyle) -> String {
        let info = &self[func_id];
        let name = if let Some(iseq_id) = info.is_iseq() {
            let iseq = &self[iseq_id];
            let mother = iseq.mother().0;
            if mother != iseq_id {
                // The main script executes inside TOPLEVEL_BINDING, so its
                // body is technically a block of the empty toplevel frame —
                // but it *is* the program's top level. It is the only block
                // fid stamped `_MAIN` (`compile_main_script_binding`).
                if info.name() == Some(IdentId::_MAIN) {
                    return "<main>".to_string();
                }
                // An eval body is a transparent frame: CRuby labels it
                // exactly like the frame the eval was written in.
                if iseq.eval_body
                    && let Some(outer) = iseq.outer
                {
                    return self.describe_func(self[outer].func_id(), hint, label);
                }
                // Block nesting depth: hops up the lexical chain to the
                // first non-block scope — or the `_MAIN`-stamped main
                // script body, which counts as the base — skipping
                // transparent eval frames.
                let mut depth = 1usize;
                let mut base = iseq.outer;
                while let Some(o) = base {
                    let outer_iseq = &self[o];
                    if outer_iseq.outer.is_none()
                        || self[outer_iseq.func_id()].name() == Some(IdentId::_MAIN)
                    {
                        break;
                    }
                    if !outer_iseq.eval_body {
                        depth += 1;
                    }
                    base = outer_iseq.outer;
                }
                let base_desc = match base {
                    Some(o) => self.describe_func(self[o].func_id(), hint, label),
                    None => self.describe_func(self[mother].func_id(), hint, label),
                };
                return if depth == 1 {
                    format!("block in {base_desc}")
                } else {
                    format!("block ({depth} levels) in {base_desc}")
                };
            } else if info.is_classdef() {
                // Class/module body frames: CRuby renders `<class:A>` /
                // `<module:M>` / `singleton class` (for `class << obj`).
                return if iseq.singleton_classdef {
                    "singleton class".to_string()
                } else {
                    let kind = if iseq.module_classdef {
                        "module"
                    } else {
                        "class"
                    };
                    format!("<{kind}:{}>", iseq.name())
                };
            } else {
                // The toplevel frame's internal name is `/main`
                // (`IdentId::_MAIN`). The main script renders through the
                // `_MAIN`-stamped block above; a non-block `/main` is a
                // required/loaded file's toplevel — CRuby's
                // `<top (required)>` — unless it is the main script's
                // own body, which CRuby labels `<main>` (the main
                // script no longer runs inside TOPLEVEL_BINDING, so it
                // is a plain toplevel like any required file and only
                // the recorded fid tells them apart).
                let name = iseq.name();
                if name == "/main" {
                    if self.main_script_fid() == Some(func_id) {
                        "<main>".to_string()
                    } else {
                        "<top (required)>".to_string()
                    }
                } else {
                    name
                }
            }
        } else {
            // The native half of a method builtins/*.rb defines is that
            // method to a reader of a backtrace (`Self::native_serves`).
            let served = match label {
                LabelStyle::Description => None,
                LabelStyle::Label | LabelStyle::Base => self.native_serves(func_id),
            };
            if let Some(name) = served.or(info.name()) {
                format!("{:?}", name)
            } else {
                String::new()
            }
        };
        // CRuby (`gen_method_name`, Ruby 3.4+) renders the owner with its
        // *fully-qualified* name (`ExceptionSpecs::Backtrace.foo`, not
        // `Backtrace.foo`) — and only when that name is *permanent*, i.e.
        // reachable from a top-level constant. A method of an anonymous
        // class or module, of one nested under an anonymous module
        // (`#<Class:0x…>::Inner`), or of one that only has a
        // `set_temporary_name`, is labelled with the bare method name
        // (#1983). `qualified_name` returns "" for Object, where the
        // display is the bare "Object", so special-case it.
        let qual = |this: &Self, id: ClassId| {
            if label == LabelStyle::Base {
                None
            } else if id == OBJECT_CLASS {
                Some("Object".to_string())
            } else if label == LabelStyle::Description
                || (label == LabelStyle::Label && this[id].is_name_permanent())
            {
                Some(this.qualified_name(id))
            } else {
                None
            }
        };
        // With a frame-self hint and several owners, prefer the owner
        // whose singleton class is attached to that self (the entry
        // `module_function` dispatched), falling back to the first.
        let owner = match hint {
            Some(module) if info.owner_class().len() > 1 => info
                .owner_class()
                .iter()
                .find(|o| {
                    self[**o]
                        .get_module()
                        .is_singleton()
                        .and_then(|obj| obj.is_class_or_module())
                        .is_some_and(|attached| attached.id() == module)
                })
                .or_else(|| info.owner_class().first()),
            _ => info.owner_class().first(),
        };
        let Some(owner) = owner else {
            return name;
        };
        match self[*owner].get_module().is_singleton() {
            // CRuby names a plain object's singleton method by the bare
            // method name (only class/module singletons get the
            // `Owner.name` form).
            Some(obj) => match obj
                .is_class_or_module()
                .and_then(|class| qual(self, class.id()))
            {
                Some(owner) => format!("{owner}.{name}"),
                None => name,
            },
            None => match qual(self, *owner) {
                Some(owner) => format!("{owner}#{name}"),
                None => name,
            },
        }
    }

    /// One backtrace entry as CRuby prints it: `file:line:in 'label'`,
    /// `file:line` for a frame with no function, `$0:in 'label'` for a
    /// native frame with no Ruby frame below it.
    /// [`Self::trace_entry_location`] as the String a backtrace holds,
    /// in the encoding CRuby gives it (see [`backtrace_line`]).
    pub(crate) fn trace_entry_value(&self, entry: &TraceEntry) -> Value {
        let enc = match &entry.0 {
            Some((_, source)) => path_encoding(source),
            None => crate::value::Encoding::UsAscii,
        };
        if let (Some((loc, source)), func_id, hint) = entry
            && let Some(path) = non_utf8_path(source)
        {
            // The line starts with the file's name as the bytes it is.
            let line = match source.get_line(loc) {
                0 => String::new(),
                line => format!(":{line}"),
            };
            let rest = match func_id {
                Some(func_id) => format!(
                    "{line}:in '{}'",
                    self.func_description_hinted(*func_id, *hint)
                ),
                None => format!(":{}", source.get_line(loc)),
            };
            return Value::string_from_source_bytes(&[path, rest.as_bytes()].concat(), enc);
        }
        if let (None, Some(func_id), hint) = entry {
            return self.root_frame_line(&self.func_description_hinted(*func_id, *hint));
        }
        backtrace_line(self.trace_entry_location(entry), enc)
    }

    /// `$0` was set to *name*.
    pub(crate) fn set_program_name(&mut self, name: &[u8], enc: crate::value::Encoding) {
        self.program_name = (name.to_vec(), enc);
    }

    /// The line of a frame that has no Ruby frame below it on its stack
    /// (a C function at the root of a Fiber's or a Thread's stack, which
    /// is otherwise shown at the line of the Ruby code that called it):
    /// `-e:in 'Enumerator#each'`, at the program's name as it is now and
    /// at no line (CRuby's `location_to_str`: `GET_VM()->progname`), in
    /// the encoding of that name.
    pub(crate) fn root_frame_line(&self, label: &str) -> Value {
        self.at_program_name(|name| format!("{name}:in '{label}'"))
    }

    /// [`Self::root_frame_line`] in the form *line* gives it around the
    /// program's name.
    pub(crate) fn at_program_name(&self, line: impl Fn(&str) -> String) -> Value {
        let (name, enc) = &self.program_name;
        match std::str::from_utf8(name) {
            Ok(name) if name.is_ascii() || *enc == crate::value::Encoding::UTF8 => {
                backtrace_line(line(name), *enc)
            }
            // A name that is not UTF-8 text is in the line as the bytes
            // it is.
            _ => {
                let text = line("\0");
                let (head, tail) = text.split_once('\0').unwrap_or((&text, ""));
                Value::string_from_source_bytes(
                    &[head.as_bytes(), name, tail.as_bytes()].concat(),
                    *enc,
                )
            }
        }
    }

    pub(crate) fn trace_entry_location(&self, entry: &TraceEntry) -> String {
        let (source_loc, func_id, hint) = entry;
        match (source_loc, func_id) {
            (Some((loc, source)), Some(func_id)) => format!(
                "{}:in '{}'",
                located(source, loc),
                self.func_description_hinted(*func_id, *hint)
            ),
            (Some((loc, source)), None) => {
                format!("{}:{}", display_path(source), source.get_line(loc))
            }
            // No Ruby frame below it: at the program's name
            // (`Self::root_frame_line`).
            (None, Some(func_id)) => format!(
                "{}:in '{}'",
                String::from_utf8_lossy(&self.program_name.0),
                self.func_description_hinted(*func_id, *hint)
            ),
            (None, None) => "<internal>".to_string(),
        }
    }

    /// Get the caller's source and line from a CFP, or `None` for a caller
    /// not written in Ruby.
    ///
    /// If `pc` is provided, uses the sourcemap to resolve the actual call-site
    /// line number instead of the function definition location.
    pub fn get_caller_loc(
        &self,
        cfp: Cfp,
        pc: Option<BytecodePtr>,
    ) -> Option<(&SourceInfoRef, i64)> {
        let func_id = cfp.lfp().func_id();
        let iseq = &self[self[func_id].is_iseq()?];
        // The pc is only meaningful if it actually points into this
        // frame's bytecode. It may not: when the call was reached
        // through a JIT-inlined dispatch (`send`), the frame we land
        // on is the inliner's, not the one whose pc we were handed.
        // Fall back to the function's own location there rather than
        // indexing the sourcemap out of range.
        let loc = match pc.filter(|pc| iseq.contains_pc(*pc)) {
            Some(pc) => iseq.sourcemap[iseq.get_pc_index(Some(pc)).to_usize()],
            None => iseq.loc,
        };
        Some((&iseq.sourceinfo, iseq.sourceinfo.get_line(&loc)))
    }
}

/// True for sources shipped in the interpreter's own `builtins/`
/// bootstrap tree — the core methods monoruby implements in Ruby but
/// CRuby implements in C. Their frames stand in for C frames
/// (see `Meta::set_internal_builtin`).
pub(crate) fn is_internal_source(source: &SourceInfoRef) -> bool {
    is_builtins_path(&source.path)
}

/// Whether *path* is a file of the `builtins/` bootstrap tree.
///
/// Both sides are canonical: a builtin is loaded from
/// `globals::builtins_dir()` (startup.rb) or by `require_relative` from a
/// file that was, and the install root may be reached through a symlink.
///
/// So this is a comparison of bytes, up to the end of a component.
/// `Path::starts_with` walks the components of both (some 250
/// instructions), and every frame a backtrace gets is asked.
pub(crate) fn is_builtins_path(path: &std::path::Path) -> bool {
    let dir = crate::globals::builtins_dir()
        .as_os_str()
        .as_encoded_bytes();
    let path = path.as_os_str().as_encoded_bytes();
    path.starts_with(dir) && matches!(path.get(dir.len()), None | Some(b'/'))
}

/// Whether *path* names a source as CRuby names its own: `<internal:...>`.
///
/// CRuby goes by the name alone (`is_internal_location`), so a program can
/// have it too: rubygems evaluates `rubygems/core_ext/kernel_require.rb`
/// under `<internal:...>` to keep its `require` out of the backtraces. Such
/// a frame is shown at the line of the Ruby code that called in, and what
/// it calls that is internal or native as well is not shown at all.
pub(crate) fn is_internal_named_path(path: &std::path::Path) -> bool {
    path.as_os_str()
        .as_encoded_bytes()
        .starts_with(b"<internal:")
}

/// Where a frame is, as a backtrace shows it: `path:line`, and the path
/// alone for line 0 (CRuby's `location_format`). Line 0 is where an
/// `eval` given that line starts, and where a trap command of the exit
/// sequence is.
pub(crate) fn located(source: &SourceInfoRef, loc: &Loc) -> String {
    let path = display_path(source);
    match source.get_line(loc) {
        0 => path.into_owned(),
        line => format!("{path}:{line}"),
    }
}

/// CRuby-style display path for backtrace strings: sources shipped in
/// the interpreter's own `builtins/` bootstrap tree render as
/// `<internal:NAME>` (CRuby's prelude-style frames — `Kernel#tap`
/// reports `<internal:kernel>`, not an installation path); everything
/// else renders as loaded. `Location#absolute_path` is nil for the
/// internal form.
pub(crate) fn display_path(source: &SourceInfoRef) -> std::borrow::Cow<'_, str> {
    let internal = source
        .path
        .strip_prefix(crate::globals::builtins_dir())
        .ok()
        .map(|rest| {
            format!(
                "<internal:{}>",
                rest.file_stem().unwrap_or_default().to_string_lossy()
            )
        });
    match internal {
        Some(s) => std::borrow::Cow::Owned(s),
        None => source.file_name(),
    }
}

/// The bytes of *source*'s path when they are not UTF-8 text — a file
/// `require` / `load` found under a name in another encoding (#2235).
///
/// [`display_path`] and every `String` made of it can only show such a
/// name lossily, so what hands a path to the program (`__FILE__`, a
/// backtrace line, `Location#path`, `source_location`) asks this first
/// and builds its String from these bytes, in [`path_encoding`].
pub(crate) fn non_utf8_path(source: &SourceInfoRef) -> Option<&[u8]> {
    use std::os::unix::ffi::OsStrExt;
    let bytes = source.path.as_os_str().as_bytes();
    (std::str::from_utf8(bytes).is_err() && !is_internal_source(source)).then_some(bytes)
}

/// *source*'s path as a String of its own: [`display_path`] for a name
/// that is UTF-8 text, the name's bytes in the source's path encoding
/// for one that is not ([`non_utf8_path`]).
pub(crate) fn source_path_value(source: &SourceInfoRef) -> Value {
    match non_utf8_path(source) {
        Some(bytes) => Value::string_from_source_bytes(bytes, path_encoding(source)),
        None => Value::string(display_path(source).into_owned()),
    }
}

/// *source*'s path as the String `SyntaxError#path` answers: the name
/// the parse was given, in the encoding that name has before a parsed
/// source gives it one. So the name made up for an `eval` that was given
/// none is BINARY (`rb_sprintf` with no encoding) unless the file in it
/// is not ASCII, and a name an `eval` was given is in that String's
/// encoding, whatever its bytes (#3331).
pub(crate) fn syntax_error_path_value(source: &SourceInfoRef) -> Value {
    use std::os::unix::ffi::OsStrExt;
    Value::string_from_source_bytes(source.path.as_os_str().as_bytes(), path_encoding(source))
}

/// *source*'s path as the String `ObjectSpace.allocation_sourcefile`
/// answers: the bytes of the name, BINARY whatever they are (CRuby keeps
/// a C string and answers `rb_str_new2` of it, #3331).
pub(crate) fn source_path_binary_value(source: &SourceInfoRef) -> Value {
    let name = match non_utf8_path(source) {
        Some(bytes) => bytes.to_vec(),
        None => display_path(source).into_owned().into_bytes(),
    };
    Value::bytes(name)
}

/// *source*'s path as the String CRuby's iseq holds (`pathobj`, an
/// fstring): frozen, and the same object for whoever asks while one of
/// them still has it — `source_location` of a Method, a Proc or a Binding,
/// `const_source_location`, `TracePoint#path`, `Location#path` (#3328).
/// Its encoding is the one a backtrace line of the source starts in
/// ([`backtrace_line`]): an ASCII name is in the path's own encoding.
pub(crate) fn source_path_fstring(source: &SourceInfoRef) -> Value {
    use crate::value::{Encoding, rvalue::fstring};
    let enc = path_encoding(source);
    match non_utf8_path(source) {
        Some(bytes) => fstring::fstr(bytes, enc),
        None => {
            let path = display_path(source);
            let enc = if enc != Encoding::UTF8 && path.is_ascii() {
                enc
            } else {
                Encoding::UTF8
            };
            fstring::fstr(path.as_bytes(), enc)
        }
    }
}

/// Where a constant was assigned, or its `autoload` was registered: what
/// `Module#const_source_location` answers.
#[derive(Clone, Debug)]
pub struct ConstLoc {
    pub(crate) source: SourceInfoRef,
    pub(crate) line: i64,
}

impl PartialEq for ConstLoc {
    fn eq(&self, other: &Self) -> bool {
        std::rc::Rc::ptr_eq(&self.source, &other.source) && self.line == other.line
    }
}

impl std::fmt::Display for ConstLoc {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}:{}", self.source.file_name(), self.line)
    }
}

/// The encoding of the path String a backtrace line read from *source*
/// starts with: the source's own (`SourceInfo::path_encoding`), fixed
/// when it was parsed (`parser::source_path_encoding`).
pub(crate) fn path_encoding(source: &SourceInfoRef) -> crate::value::Encoding {
    source.path_encoding()
}

/// How [`Store::describe_func`] names a function's owner.
#[derive(Clone, Copy, PartialEq, Eq)]
enum LabelStyle {
    /// By whatever `Module#inspect` prints, for the logs and the profiler.
    Description,
    /// By its permanent name only, as a backtrace label does.
    Label,
    /// Not at all ([`Store::func_base_label`]).
    Base,
}

/// A backtrace line as the String CRuby makes it (`location_format`, in
/// `rb_enc_compatible(path, label)`): in the encoding of its path,
/// *path_enc*, while it is all ASCII, and in the label's, UTF-8, when a
/// method name is not (#2090).
#[inline]
pub(crate) fn backtrace_line(line: String, path_enc: crate::value::Encoding) -> Value {
    let ascii = path_enc != crate::value::Encoding::UTF8 && line.is_ascii();
    backtrace_string(line, path_enc, ascii)
}

/// [`backtrace_line`] for a caller that already knows whether *line* is
/// all ASCII (`ascii`, only consulted for a *path_enc* other than UTF-8).
#[inline]
pub(crate) fn backtrace_string(
    line: String,
    path_enc: crate::value::Encoding,
    ascii: bool,
) -> Value {
    if ascii && path_enc != crate::value::Encoding::UTF8 {
        Value::string_from_inner(crate::value::RStringInner::from_vec_cr(
            line.into_bytes(),
            path_enc,
            crate::value::CodeRange::SevenBit,
        ))
    } else {
        Value::string(line)
    }
}

impl Store {
    fn new_iseq(&mut self, info: ISeqInfo) -> ISeqId {
        let id = self.iseqs.len();
        self.iseqs.push(info);
        ISeqId::new(id)
    }

    fn next_iseq_id(&mut self) -> ISeqId {
        let id = self.iseqs.len();
        ISeqId::new(id)
    }

    /// Whether *fid* is one of the empty scopes the bindings of
    /// `Method#to_proc` procs are made of.
    pub(crate) fn is_method_binding_scope(&self, fid: FuncId) -> bool {
        self.method_binding_fids.values().any(|scope| *scope == fid)
    }

    pub(crate) fn new_main(&mut self, result: ParseResult) -> Result<(FuncId, CompileInfo)> {
        let info = BlockInfo {
            params: vec![],
            body: Box::new(result.node),
            lvar: result.lvar,
            loc: Loc::default(),
            is_lambda: false,
            delegator: false,
        };
        let compile_info = Store::handle_args(info, vec![], crate::value::Encoding::UTF8)?;
        self.new_iseq_method(
            Some(IdentId::_MAIN),
            compile_info,
            Loc::default(),
            result.source_info,
            true,
        )
    }

    pub(crate) fn new_classdef(
        &mut self,
        name: Option<IdentId>,
        compile_info: CompileInfo,
        loc: Loc,
        sourceinfo: SourceInfoRef,
        is_singleton: bool,
        is_module: bool,
    ) -> Result<(FuncId, CompileInfo)> {
        let func_id = self.functions.next_func_id();
        let internal = is_internal_source(&sourceinfo);
        let mut info = ISeqInfo::new_method(
            func_id,
            self.next_iseq_id(),
            name,
            Default::default(),
            loc,
            sourceinfo,
        );
        info.singleton_classdef = is_singleton;
        info.module_classdef = is_module;
        // The body itself resolves constants through a per-execution
        // singleton class, so it needs the self-keyed constant cache
        // just like defs nested inside it (bytecodegen additionally
        // propagates the flag onto those).
        info.in_singleton_lexical = is_singleton;
        let iseq = self.new_iseq(info);
        let mut info = FuncInfo::new_classdef_iseq(name, func_id, iseq);
        if internal {
            info.set_internal_builtin();
        }
        self.functions.info.push(info);
        Ok((func_id, compile_info))
    }

    pub(crate) fn new_iseq_method(
        &mut self,
        name: Option<IdentId>,
        compile_info: CompileInfo,
        loc: Loc,
        sourceinfo: SourceInfoRef,
        top_level: bool,
    ) -> Result<(FuncId, CompileInfo)> {
        let func_id = self.functions.next_func_id();
        let params_info = std::rc::Rc::new(compile_info.params.clone());
        let internal = is_internal_source(&sourceinfo);
        let info = ISeqInfo::new_method(
            func_id,
            self.next_iseq_id(),
            name,
            params_info.clone(),
            loc,
            sourceinfo,
        );
        let iseq = self.new_iseq(info);
        let mut info = FuncInfo::new_method_iseq(name, func_id, iseq, params_info, top_level);
        if internal {
            info.set_internal_builtin();
        }
        self.functions.info.push(info);
        Ok((func_id, compile_info))
    }

    ///
    /// Define a method from its parameters alone, to be compiled on its
    /// first call — see [`LazyBody`]. *compile_info* is the parameters
    /// over an empty body.
    ///
    pub(crate) fn new_lazy_method(
        &mut self,
        name: Option<IdentId>,
        compile_info: CompileInfo,
        loc: Loc,
        sourceinfo: SourceInfoRef,
        lazy: LazyBody,
    ) -> Result<FuncId> {
        let (func_id, _) = self.new_iseq_method(name, compile_info, loc, sourceinfo, false)?;
        self.set_lazy_body(func_id, std::rc::Rc::new(lazy));
        Ok(func_id)
    }

    /// Make the new method *func_id* a header, whose body is *lazy*.
    fn set_lazy_body(&mut self, func_id: FuncId, lazy: std::rc::Rc<LazyBody>) {
        let iseq = self[func_id].as_iseq();
        // What a caller binds before the method is entered: `self` and
        // the parameter slots. The frame reservation callers make around
        // the argument binder (`FuncData::ofs`) is derived from it; the
        // compile sets the real register count.
        let header_regs = 1 + self[iseq].args.total_args();
        self[func_id].set_header_reg_num(u16::try_from(header_regs).unwrap());
        self[iseq].lazy = Some(lazy);
    }

    ///
    /// Give the class *to*, a fresh copy of *from*, bodies of its own for the
    /// methods written in *from*: a constant, a class variable or a `def` in
    /// them is looked up from *to* (CRuby's `rb_vm_rewrite_cref`, which
    /// gives the method entry another cref; here the scope belongs to the
    /// iseq). They are compiled on their first call ([`LazyBody::Copy`]).
    ///
    /// Answers the new functions, which have no entry yet
    /// (`Globals::gen_wrapper`).
    ///
    pub(crate) fn copy_method_bodies(&mut self, from: ClassId, to: ClassId) -> Vec<FuncId> {
        let mut copies: HashMap<FuncId, Option<FuncId>> = HashMap::default();
        let mut verbatim: Option<(SourceInfoRef, bool)> = None;
        for (name, func_id) in self.classes[to].own_methods() {
            let copy = match copies.get(&func_id) {
                Some(copy) => *copy,
                None => {
                    let copy = self.copy_method_body(func_id, from, to, &mut verbatim);
                    copies.insert(func_id, copy);
                    copy
                }
            };
            if let Some(copy) = copy {
                self.classes[to].set_method_func(name, copy);
            }
        }
        copies.into_values().flatten().collect()
    }

    /// The method *func_id* of the class *from* for *to*. `None` when its
    /// body does not see *from*, so that the two can share it. *verbatim*:
    /// what `SourceInfo::is_verbatim`, which reads the whole source, said of
    /// the last one.
    fn copy_method_body(
        &mut self,
        func_id: FuncId,
        from: ClassId,
        to: ClassId,
        verbatim: &mut Option<(SourceInfoRef, bool)>,
    ) -> Option<FuncId> {
        let func = &self[func_id];
        let iseq = func.is_iseq()?;
        // Those of the core are C functions in CRuby, and are told by their
        // `FuncId`.
        if func.meta().is_internal_builtin() {
            return None;
        }
        let info = &self[iseq];
        if !info.lexical_context.contains(&from) || info.hint != ISeqHint::Normal {
            return None;
        }
        let found_again = match verbatim {
            Some((source, res)) if std::rc::Rc::ptr_eq(source, &info.sourceinfo) => *res,
            _ => {
                let res = info.sourceinfo.is_verbatim();
                *verbatim = Some((info.sourceinfo.clone(), res));
                res
            }
        };
        if !found_again {
            return None;
        }
        let name = func.name();
        let mut lexical_context = info.lexical_context.clone();
        for class in &mut lexical_context {
            if *class == from {
                *class = to;
            }
        }
        let cref = info.cref_of(from).or(info.cref()).map(|mut cref| {
            if cref.definee == from {
                cref.definee = to;
            }
            cref
        });
        let in_singleton_lexical = info.in_singleton_lexical;
        let refinements = info.refinements;
        let (args, loc, sourceinfo) = (info.args.clone(), info.loc, info.sourceinfo.clone());
        let lazy = info.lazy.clone().unwrap_or_else(|| {
            std::rc::Rc::new(LazyBody::Copy {
                covered: info.covers != 0,
            })
        });

        let copy = self.functions.next_func_id();
        let info = ISeqInfo::new_method(
            copy,
            self.next_iseq_id(),
            name,
            args.clone(),
            loc,
            sourceinfo,
        );
        let iseq = self.new_iseq(info);
        let mut func = FuncInfo::new_method_iseq(name, copy, iseq, args, false);
        func.copy_method_flags(&self[func_id]);
        func.set_owner_class(to);
        self.functions.info.push(func);
        let info = &mut self[iseq];
        info.in_singleton_lexical = in_singleton_lexical;
        info.refinements = refinements;
        info.set_lexical_context(lexical_context);
        if let Some(cref) = cref {
            info.set_cref(to, cref);
        }
        self.set_lazy_body(copy, lazy);
        Some(copy)
    }

    /// Whether *func_id* is a method whose body is not compiled yet — see
    /// [`LazyBody`].
    pub(crate) fn is_lazy(&self, func_id: FuncId) -> bool {
        self[func_id]
            .is_iseq()
            .is_some_and(|iseq| self[iseq].is_lazy())
    }

    pub(crate) fn new_block(
        &mut self,
        outer: ISeqId,
        compile_info: CompileInfo,
        is_block_style: bool,
        loc: Loc,
        sourceinfo: SourceInfoRef,
    ) -> Result<(FuncId, CompileInfo)> {
        let outer_mother = self[outer].mother();
        let mother = (outer_mother.0, outer_mother.1 + 1);
        let func_id = self.functions.next_func_id();
        let params_info = std::rc::Rc::new(compile_info.params.clone());
        let internal = is_internal_source(&sourceinfo);
        let info =
            ISeqInfo::new_block(func_id, mother, outer, params_info.clone(), loc, sourceinfo);
        let iseq = self.new_iseq(info);
        let mut info = FuncInfo::new_block_iseq(func_id, iseq, params_info, is_block_style);
        if internal {
            info.set_internal_builtin();
        }
        self.functions.info.push(info);
        Ok((func_id, compile_info))
    }

    pub(crate) fn new_eval(
        &mut self,
        outer: ISeqId,
        result: ParseResult,
        loc: Loc,
    ) -> Result<(FuncId, CompileInfo)> {
        let info = BlockInfo {
            params: vec![],
            body: Box::new(result.node),
            lvar: result.lvar,
            loc,
            is_lambda: false,
            delegator: false,
        };
        let compile_info = Store::handle_args(info, vec![], crate::value::Encoding::UTF8)?;
        // eval'd code is block-style: a `return` / `break` in the string
        // escapes to the enclosing method, like a block (not locally like
        // a lambda). eval bodies and lambdas are otherwise both
        // method-style (no own params), so this flag is what keeps their
        // non-local-vs-local `return` semantics apart.
        let (fid, compile_info) =
            self.new_block(outer, compile_info, true, loc, result.source_info)?;
        let iseq = self[fid].is_iseq().unwrap();
        self[iseq].is_eval = true;
        self[iseq].eval_body = true;
        Ok((fid, compile_info))
    }

    pub(crate) fn new_builtin_func(
        &mut self,
        name: &str,
        address: BuiltinFn,
        min: usize,
        max: usize,
        rest: bool,
        kw: &[&str],
        kw_rest: bool,
    ) -> FuncId {
        self.functions
            .new_native_func(name.to_string(), address, min, max, rest, kw, kw_rest)
    }

    pub(super) fn new_basic_op(
        &mut self,
        name: String,
        address: BuiltinFn,
        min: usize,
        max: usize,
        rest: bool,
    ) -> FuncId {
        self.functions
            .new_native_basic_op(name, address, min, max, rest)
    }

    pub(super) fn new_builtin_func_with_effect(
        &mut self,
        name: String,
        address: BuiltinFn,
        min: usize,
        max: usize,
        rest: bool,
        kw: &[&str],
        kw_rest: bool,
        effect: Effect,
    ) -> FuncId {
        self.functions
            .new_native_func_with_effect(name, address, min, max, rest, kw, kw_rest, effect)
    }

    pub(super) fn new_proc_method(&mut self, proc: Proc) -> FuncId {
        self.functions.new_proc_method(proc)
    }

    pub(super) fn new_attr_reader(&mut self, name: IdentId, ivar_name: IdentId) -> FuncId {
        self.functions.new_attr_reader(name, ivar_name)
    }

    pub(super) fn new_attr_writer(&mut self, name: IdentId, ivar_name: IdentId) -> FuncId {
        self.functions.new_attr_writer(name, ivar_name)
    }

    pub(super) fn new_struct_reader(
        &mut self,
        name: IdentId,
        slot_index: u16,
        inline: bool,
    ) -> FuncId {
        self.functions.new_struct_reader(name, slot_index, inline)
    }

    pub(super) fn new_struct_writer(
        &mut self,
        name: IdentId,
        slot_index: u16,
        inline: bool,
    ) -> FuncId {
        self.functions.new_struct_writer(name, slot_index, inline)
    }

    pub(crate) fn set_func_data(&mut self, func_id: FuncId) {
        let info = self.iseq(func_id);
        let regs = info.total_reg_num();
        let locals = info.local_num();
        let pc = info.get_top_pc();
        self[func_id].set_pc_regnum(pc, u16::try_from(regs).unwrap(), locals);
    }

    ///
    /// Check whether a method *name* of class *class_id* exists.
    ///
    /// This fn does not consider visibility.
    ///
    pub(crate) fn check_method_for_class(
        &self,
        class_id: ClassId,
        name: IdentId,
    ) -> Option<MethodTableEntry> {
        self.lookup_cached(class_id, name, Globals::class_version())
    }

    ///
    /// The function whose `lexical_context` governs unqualified constant
    /// lookup from `fid`.
    ///
    /// A block carries no lexical context of its own (it is written inside
    /// an enclosing body and inherits that scope), and `Lfp::outermost`
    /// stops at a `define_method` body because that frame *is* the method
    /// boundary — so a bmethod's `method_func_id` is the block itself.
    /// Climb to the nearest enclosing iseq that owns a lexical context, so
    /// `K` inside `define_method(:m) { K }` resolves through the enclosing
    /// `module`/`class` nesting exactly as in a plain block.
    ///
    /// The climb is by `outer`, one enclosing body at a time, not straight
    /// to the mother: a receiver-anchored string eval body
    /// (`K.class_eval "[1].each { C }"`) carries a lexical context of its
    /// own between a block written in it and the method that called the
    /// eval.
    pub(crate) fn lexical_owner(&self, fid: FuncId) -> FuncId {
        let mut fid = fid;
        while let Some(iseq) = self[fid].is_iseq()
            && self[iseq].lexical_context.is_empty()
        {
            let enclosing = self[iseq].outer.unwrap_or(self[iseq].mother().0);
            let enclosing = self[enclosing].func_id();
            if enclosing == fid {
                break;
            }
            fid = enclosing;
        }
        fid
    }

    ///
    /// Resolve *name* for a receiver of class *class_id* as seen from a
    /// scope whose activated refinements are *set*. The one entry that
    /// answers from the global method cache: [`Self::check_method_for_class`],
    /// [`Self::check_method_with_refinements`] and the `find_method_*`
    /// wrappers all come here.
    ///
    /// The `set.is_empty()` case — every call site in a program that
    /// never refines anything, and every call site outside a `using` in
    /// one that does — is the cached path. Only a non-empty set walks the
    /// chain uncached (`ClassInfoTable::search_method_from`).
    ///
    /// *class_version* must be the current class version (the cache key).
    ///
    #[inline]
    pub(crate) fn lookup_method(
        &self,
        class_id: ClassId,
        name: IdentId,
        set: RefinementSetId,
        class_version: u32,
    ) -> Option<MethodTableEntry> {
        // The Bignum tag (a method call site's inline cache records heap
        // Integers under it) has no module: resolve, refined or not, on
        // `Integer`.
        let class_id = method_class(class_id);
        // `BOOL_CLASS` is an internal lookup key with no module object of
        // its own; the unrefined path knows how to unify `TrueClass` and
        // `FalseClass` for it, and `Executor::find_method` retries with
        // the receiver's real class — which does walk the refined chain.
        if !set.is_empty()
            && let Some(module) = self[class_id].try_get_module()
        {
            return self.classes.search_method_from(
                module,
                None,
                name,
                self.refinements.entries(set),
                false,
            );
        }
        self.lookup_cached(class_id, name, class_version)
    }

    /// The unrefined lookup through the global method cache.
    fn lookup_cached(
        &self,
        class_id: ClassId,
        name: IdentId,
        class_version: u32,
    ) -> Option<MethodTableEntry> {
        if class_id == BOOL_CLASS {
            return self.check_bool_method_with_version(name, class_version);
        }
        // The Bignum tag is a representation, not a method namespace: every
        // heap Integer resolves methods exactly as a fixnum does.
        let class_id = method_class(class_id);
        let mut cache = self.method_cache.borrow_mut();
        if let Some(entry) = cache.get(class_id, name, class_version) {
            return entry.cloned();
        };
        let entry = self.classes.search_method_by_class_id(class_id, name);
        cache.insert((name, class_id), class_version, entry.clone());
        entry
    }

    /// Resolve `name` against `BOOL_CLASS` by looking up on both
    /// `TRUE_CLASS` and `FALSE_CLASS` and returning the entry only when
    /// they yield the **same** `FuncId`. The IC tag `BOOL_CLASS` is only
    /// safe under that invariant — if the two classes diverge (e.g. user
    /// code defines a method on only one of them), callers fall back to
    /// the per-class lookup.
    fn check_bool_method_with_version(
        &self,
        name: IdentId,
        class_version: u32,
    ) -> Option<MethodTableEntry> {
        let mut cache = self.method_cache.borrow_mut();
        if let Some(entry) = cache.get(BOOL_CLASS, name, class_version) {
            return entry.cloned();
        }
        let true_entry = self.classes.search_method_by_class_id(TRUE_CLASS, name);
        let false_entry = self.classes.search_method_by_class_id(FALSE_CLASS, name);
        let entry = match (true_entry, false_entry) {
            (Some(t), Some(f)) if t.func_id() == f.func_id() => Some(t),
            _ => None,
        };
        cache.insert((name, BOOL_CLASS), class_version, entry.clone());
        entry
    }

    ///
    /// Throw away the compiled bodies that inlined `class#name` without a
    /// runtime guard — and only those.
    ///
    /// Everything else keeps its JIT code: a method that inlines `Integer#+`
    /// is untouched when `Integer#~` is replaced, and any use of an operator
    /// that went out as a real method call is already covered by the
    /// class-version guard that every redefinition bumps. Returns the evicted
    /// ids so the caller can revert their entry jumps and decide whether any
    /// stale OSR loop body can still exist.
    ///
    pub(super) fn evict_jit_code_for_bop(
        &mut self,
        class: ClassId,
        name: IdentId,
    ) -> HashSet<ISeqId> {
        let mut stale = HashSet::default();
        for (i, info) in self.iseqs.iter_mut().enumerate() {
            if info.depends_on_bop(class, name) {
                info.evict_jit_code();
                stale.insert(ISeqId::new(i));
            }
        }
        for iseq_id in &stale {
            self.jit_forget_iseq(*iseq_id);
        }
        stale
    }
}

impl Store {
    /// Get class name of *ClassId*.
    pub(crate) fn debug_class_name(&self, class: impl Into<Option<ClassId>>) -> String {
        if let Some(class) = class.into() {
            let info = &self.classes[class];
            match info.get_name() {
                Some(_) => {
                    let v: Vec<_> = self.classes.get_parents(class).into_iter().rev().collect();
                    v.join("::")
                }
                None => match info.try_get_module() {
                    Some(class_obj) => match class_obj.is_singleton() {
                        None => format!("#<Class:0x{:016x}>", class_obj.as_val().id()),
                        Some(base) => format!("#<Class:{}>", base.debug_tos(self)),
                    },
                    // Virtual classes (e.g. BOOL_CLASS) have no Ruby-visible
                    // Module — fall back to the ClassId's Debug repr.
                    None => format!("{:?}", class),
                },
            }
        } else {
            "<INVALID>".to_string()
        }
    }

    #[cfg(feature = "emit-bc")]
    pub fn dump_iseq(&self, iseq_id: ISeqId) {
        use bytecodegen::BcIndex;

        let iseq = &self[iseq_id];
        eprintln!("------------------------------------");
        let loc = iseq.loc;
        let line = iseq.sourceinfo.get_line(&loc);
        let file_name = iseq.sourceinfo.file_name();
        eprintln!(
            "<{}> {file_name}:{line}",
            self.func_description(iseq.func_id()),
        );
        for (class, info) in &iseq.jit.entry {
            eprintln!("  JitEntry: {}", class.get_name(self));
            eprintln!("{:?}", &info.inline_cache_map);
        }
        eprintln!(
            "{:?} owner:{:?} local_vars:{} temp:{}",
            self[iseq.func_id()].meta(),
            self[iseq.func_id()].owner_class(),
            iseq.local_num(),
            iseq.temp_num
        );
        eprintln!("{:?}", self[iseq.func_id()].params());
        eprintln!("{:?}", iseq.get_exception_map());
        for i in 0..iseq.bytecode_len() {
            let bc_pos = BcIndex::from(i);
            if let Some(bbid) = iseq.bb_info.is_bb_head(bc_pos) {
                eprintln!("  {:?}", bbid);
            };
            let pc = iseq.get_pc(bc_pos);
            if let Some(fmt) = jitgen::trace_ir::TraceIr::format(self, iseq_id, pc) {
                eprintln!("    {bc_pos} [{:02}] {fmt}", iseq.sp[i].0);
            };
        }
        eprintln!("------------------------------------");
    }

    #[cfg(feature = "profile")]
    pub fn clear_stats(&mut self) {
        self.method_cache.get_mut().clear_stats();
    }

    #[cfg(feature = "profile")]
    pub(crate) fn show_stats(&self) {
        eprintln!("global method cache stats (top 20)");
        eprintln!("{:30} {:30} {:10}", "func name", "class", "count");
        eprintln!("------------------------------------------------------------------------");
        {
            let cache = self.method_cache.borrow();
            let mut v = cache.global_method_cache_stats();
            v.sort_unstable_by(|(_, a), (_, b)| b.cmp(a));
            for ((class_id, name), count) in v.into_iter().take(20) {
                eprintln!(
                    "{:30} {:30} {:10}",
                    name.to_string(),
                    self.debug_class_name(*class_id),
                    count
                );
            }
        }

        eprintln!();
        eprintln!("full method exploration stats (top 20)");
        eprintln!("{:25} {:45} {:10}", "func name", "class", "count");
        eprintln!(
            "----------------------------------------------------------------------------------"
        );
        {
            let cache = self.method_cache.borrow();
            let mut v = cache.method_exprolation_stats();
            v.sort_unstable_by(|(_, a), (_, b)| b.cmp(a));
            for ((class_id, name), count) in v.into_iter().take(20) {
                eprintln!(
                    "{:25} {:45} {:10}",
                    name.to_string(),
                    self.debug_class_name(*class_id),
                    count
                );
            }
        }

        eprintln!();
        let recorded = self
            .callsite_info
            .iter()
            .filter(|cs| !cs.pmc.entries().is_empty())
            .count();
        // A site's id is its index in the table.
        let poly: Vec<_> = self
            .callsite_info
            .iter()
            .enumerate()
            .filter(|(_, cs)| cs.pmc.is_polymorphic())
            .collect();
        let mega = poly
            .iter()
            .filter(|(_, cs)| cs.pmc.overflow() != 0)
            .count();
        eprintln!(
            "polymorphic method cache: {} sites recorded, {} polymorphic, {} megamorphic",
            recorded,
            poly.len(),
            mega
        );
        eprintln!("polymorphic sites (top 40 by slow-path observations)");
        eprintln!(
            " CallId  {:20} {:10} ways [class(/arg-class)(=func) xobservations]",
            "name", "overflow"
        );
        eprintln!(
            "------------------------------------------------------------------------------------------------------------------------"
        );
        let mut poly = poly;
        poly.sort_unstable_by_key(|(_, cs)| {
            std::cmp::Reverse(cs.pmc.entries().iter().map(|e| e.count as u64).sum::<u64>())
        });
        for (id, cs) in poly.into_iter().take(40) {
            let name = cs
                .name
                .map_or_else(|| "<super>".to_string(), |n| n.to_string());
            let ways = cs
                .pmc
                .entries()
                .iter()
                .map(|e| {
                    let mut s = self.debug_class_name(e.recv.id());
                    if let Some(arg) = e.arg {
                        s += &format!("/{}", self.debug_class_name(arg.id()));
                    }
                    if let Some(fid) = e.fid {
                        s += &format!("={}", self.func_description(fid));
                    }
                    format!("{s} x{}", e.count)
                })
                .collect::<Vec<_>>()
                .join(" | ");
            eprintln!(
                "({:6}) {:20} {:10} {}",
                id,
                name,
                cs.pmc.overflow(),
                ways
            );
        }
    }
}

/// Where the source array of an `ExpandArray` lives while `handle_args`
/// is still building the parameter layout. `Surface` slots are already
/// absolute (allocated among the visible params); `Destruct` slots are
/// offsets into the yet-to-be-appended `destruct_args` region and are
/// rebased once its start is known.
enum ExpandSrc {
    Surface(usize),
    Destruct(usize),
}

/// Recursively flattens a destructuring parameter (`|(a, *b, (c, d))|`)
/// into a sequence of `ExpandArray` descriptors. `src` names the slot
/// holding the array to split; each direct child gets a consecutive slot
/// in `destruct_args`, and every `Nested` child recurses with its own
/// slot as the source (a chained `ExpandArray` fills it in). Parent
/// descriptors are pushed before their children so the prologue emits
/// them in dependency order.
fn flatten_destruct(
    entries: &[DestructEntry],
    src: ExpandSrc,
    expand: &mut Vec<(ExpandSrc, usize, usize, Option<usize>)>,
    destruct_args: &mut Vec<Option<IdentId>>,
    src_enc: crate::value::Encoding,
) {
    let len = entries.len();
    let dst_start = destruct_args.len();
    let mut rest_pos = None;
    let mut child_slots = Vec::with_capacity(len);
    for (i, entry) in entries.iter().enumerate() {
        child_slots.push(destruct_args.len());
        match entry {
            DestructEntry::Param(name, _) => {
                destruct_args.push(Some(IdentId::get_id_from_source(name, src_enc)));
            }
            DestructEntry::Rest(name, _) => {
                rest_pos = Some(i);
                destruct_args.push(
                    name.as_ref()
                        .map(|n| IdentId::get_id_from_source(n, src_enc)),
                );
            }
            DestructEntry::Nested(_, _) => {
                // Temp slot: the parent `ExpandArray` writes the sub-array
                // here, then the recursive descriptor splits it further.
                destruct_args.push(None);
            }
        }
    }
    expand.push((src, dst_start, len, rest_pos));
    for (i, entry) in entries.iter().enumerate() {
        if let DestructEntry::Nested(sub, _) = entry {
            flatten_destruct(
                sub,
                ExpandSrc::Destruct(child_slots[i]),
                expand,
                destruct_args,
                src_enc,
            );
        }
    }
}

impl Store {
    /// `src_enc` is the encoding of the source the parameters were
    /// written in, under which a non-ASCII name is interned
    /// ([`IdentId::get_id_from_source`]).
    pub(crate) fn handle_args(
        info: BlockInfo,
        for_params: Vec<(usize, BcLocal, IdentId)>,
        src_enc: crate::value::Encoding,
    ) -> Result<CompileInfo> {
        let BlockInfo {
            params,
            body: deref!(body),
            loc,
            lvar,
            delegator,
            ..
        } = info;
        let mut args_names = vec![];
        let mut keyword_names = vec![];
        let mut keyword_initializers = vec![];
        let mut destruct_args = vec![];
        let mut expand = vec![];
        let mut optional_info = vec![];
        let mut required_num = 0;
        let mut optional_num = 0;
        let mut post_num = 0;
        let mut rest = None;
        let mut rest_is_implicit = false;
        let mut kw_rest_param = None;
        let mut block_param = None;
        let mut for_param_info = vec![];
        let mut forwarding = false;
        let mut it_param = false;
        let mut forbid_keyword = false;
        for (dst_outer, dst_reg, _name) in for_params {
            for_param_info.push(ForParamInfo::new(dst_outer, dst_reg, args_names.len()));
            args_names.push(None);
            required_num += 1;
        }
        for param in params {
            match param.kind {
                ParamKind::Param(name) => {
                    args_names.push(Some(IdentId::get_id_from_source(&name, src_enc)));
                    required_num += 1;
                }
                ParamKind::ItParam => {
                    // Implicit `it`: bind a required local named `it` (so
                    // the body's `it` reads resolve), but flag it so
                    // `#parameters` omits the name.
                    args_names.push(Some(IdentId::get_id("it")));
                    required_num += 1;
                    it_param = true;
                }
                ParamKind::Destruct(entries) => {
                    // The whole destructured argument is bound to an
                    // anonymous surface slot; `flatten_destruct` records
                    // the `ExpandArray` that splits it into `destruct_args`
                    // slots, recursing into nested groups (chained
                    // `ExpandArray`s) and honoring an optional splat.
                    let src = args_names.len();
                    args_names.push(None);
                    required_num += 1;
                    flatten_destruct(
                        &entries,
                        ExpandSrc::Surface(src),
                        &mut expand,
                        &mut destruct_args,
                        src_enc,
                    );
                }
                ParamKind::PostDestruct(entries) => {
                    // Same as `Destruct`, but the surface slot lives in the
                    // post region (after the rest), so it counts toward
                    // `post_num` rather than `required_num`.
                    let src = args_names.len();
                    args_names.push(None);
                    post_num += 1;
                    flatten_destruct(
                        &entries,
                        ExpandSrc::Surface(src),
                        &mut expand,
                        &mut destruct_args,
                        src_enc,
                    );
                }
                ParamKind::Optional(name, deref!(initializer)) => {
                    let local = BcLocal(args_names.len() as u16);
                    args_names.push(Some(IdentId::get_id_from_source(&name, src_enc)));
                    optional_num += 1;
                    optional_info.push(OptionalInfo::new(local, initializer));
                }
                ParamKind::Rest(name) => {
                    assert_eq!(rest, None);
                    rest = Some(args_names.len());
                    args_names.push(name.map(|n| IdentId::get_id_from_source(&n, src_enc)));
                }
                ParamKind::ImplicitRest => {
                    // `|a,|` — synthetic anonymous rest emitted for a
                    // block-param trailing comma. Allocates a slot
                    // (so block dispatch can use it as a regular rest)
                    // but flags `rest_is_implicit` so arity / strict
                    // checks treat it as absent. Semantically it's
                    // equivalent to `|a, *|` for proc/block but to
                    // `|a|` for `define_method` / lambda. See
                    // `ParamsInfo::is_explicit_rest`.
                    assert_eq!(rest, None);
                    rest = Some(args_names.len());
                    rest_is_implicit = true;
                    args_names.push(None);
                }
                ParamKind::Post(name) => {
                    args_names.push(name.map(|n| IdentId::get_id_from_source(&n, src_enc)));
                    post_num += 1;
                }
                ParamKind::Forwarding => {
                    assert_eq!(rest, None);
                    rest = Some(args_names.len());
                    args_names.push(None);
                    assert!(kw_rest_param.is_none());
                    kw_rest_param = Some(SlotId(1 + args_names.len() as u16));
                    args_names.push(None);
                    block_param = Some(IdentId::get_id(""));
                    forwarding = true;
                }
                ParamKind::Keyword(name, init) => {
                    let name = IdentId::get_id_from_source(&name, src_enc);
                    args_names.push(Some(name));
                    keyword_names.push(name);
                    keyword_initializers.push(init);
                }
                ParamKind::KWRest(name) => {
                    // `**nil` is lowered to a kwrest literally named `nil`
                    // (an impossible real variable name), which flags a
                    // keyword-forbidding definition.
                    if name.as_deref() == Some("nil") {
                        forbid_keyword = true;
                    }
                    let name = name.map(|n| IdentId::get_id_from_source(&n, src_enc));
                    assert!(kw_rest_param.is_none());
                    kw_rest_param = Some(SlotId(1 + args_names.len() as u16));
                    args_names.push(name);
                }
                ParamKind::Block(name) => {
                    block_param = Some(match name {
                        Some(name) => IdentId::get_id_from_source(&name, src_enc),
                        None => IdentId::get_id(""),
                    });
                }
            }
        }

        // `destruct_args` is appended after all surface params, so the
        // destruct region begins at the current `args_names.len()`.
        // Surface srcs are already absolute; destruct-relative srcs and
        // all dsts are rebased onto that region here.
        let base = args_names.len();
        let expand_info: Vec<_> = expand
            .into_iter()
            .map(|(src, dst, len, rest_pos)| {
                let src = match src {
                    ExpandSrc::Surface(i) => i,
                    ExpandSrc::Destruct(o) => base + o,
                };
                DestructureInfo::new(src, base + dst, len, rest_pos)
            })
            .collect();
        args_names.append(&mut destruct_args);
        let kw_required: Vec<bool> = keyword_initializers
            .iter()
            .map(|init| init.is_none())
            .collect();
        let params_info = ParamsInfo::new(
            required_num,
            optional_num,
            rest,
            rest_is_implicit,
            post_num,
            args_names,
            keyword_names,
            kw_required,
            kw_rest_param,
            block_param,
            forwarding,
            it_param,
            forbid_keyword,
        );
        let mut params_info = params_info;
        if delegator {
            params_info.set_delegator();
        }
        let compile_info = CompileInfo::new(
            body,
            params_info,
            keyword_initializers,
            expand_info,
            optional_info,
            for_param_info,
            loc,
            lvar.table.0,
        );
        Ok(compile_info)
    }
}

/// The deepest class `AsmInst::KindOfConst` tests through the class
/// displays (its depth is an immediate of the compare and a load offset);
/// a deeper one keeps the superclass walk.
const CLASS_DISPLAY_MAX_DEPTH: usize = 500;

/// A class's display for machine code: `[len, c_0, .., c_{len-1}]`, see
/// `ClassInfoTable::displays`.
#[derive(Clone, Copy)]
#[repr(transparent)]
pub(in crate::globals) struct ClassDisplayPtr(*const u32);

impl ClassDisplayPtr {
    const EMPTY: Self = Self(&0u32 as *const u32);
}

/// Whether *module* is an entry of the class displays: a class, not a
/// module, an ICLASS or a singleton(-like) class.
fn is_display_class(module: Module) -> bool {
    !module.is_module() && !module.is_iclass() && !module.is_singleton_like()
}

///
/// Which of the builtins that answer for any receiver
/// (`BuiltinDef::any_receiver`: `nil?`, `is_a?`, `class`, ..) the instances
/// of a class are known to call, for machine code
/// (`AsmInst::GuardNativeTarget`): bit *i* of `bits` says that the class
/// resolves name *i* (`InlineTable::native_target_name`) to the public
/// builtin of that name, as of the class version `version`. A clear bit, or
/// another version, says nothing: `runtime::jit_native_target` finds out
/// and fills the word in.
///
#[repr(C)]
#[derive(Debug, Clone, Copy, Default)]
pub(crate) struct NativeTargets {
    version: u32,
    bits: u32,
}

impl NativeTargets {
    /// How many names there is room for: the machine code tests a bit as a
    /// positive 32-bit immediate.
    pub(crate) const BITS: usize = 31;

    /// Machine code loads the two halves as one 64-bit word.
    pub(crate) const BITS_SHIFT: u32 = 8 * std::mem::offset_of!(Self, bits) as u32;

    fn set(&mut self, version: u32, bit: u32) {
        if self.version != version {
            *self = Self { version, bits: 0 };
        }
        self.bits |= 1 << bit;
    }
}

const _: () = assert!(std::mem::size_of::<NativeTargets>() == 8);
const _: () = assert!(NativeTargets::BITS_SHIFT == 32);

pub struct ClassInfoTable {
    table: Vec<ClassInfo>,
    /// `ClassInfo::object` mirrored into a flat, machine-code-readable
    /// table indexed by `ClassId` (8-byte stride, `None` reads as 0), so
    /// JIT code can go from a value's class id to its class object without
    /// a call: the inline `Module#===` (`AsmInst::KindOfConst`) walks the
    /// superclass chain from here through `GLOBALS_CLASS_OBJECTS`. Kept in
    /// step by `set_object` and the growth paths below.
    pub(in crate::globals) objects: MonoVec<Option<Module>>,
    /// The *class display* of each class, for machine code: `displays[id]`
    /// points at `[len, c_0, .., c_{len-1}]` (`u32`s), the ids of the real
    /// classes on *id*'s superclass chain, root first — `[4, BasicObject,
    /// Object, Numeric, Integer]` for Integer. Included modules and
    /// singleton classes are not in it (a singleton class has the display
    /// of the class it specializes), and a class's own depth never
    /// changes, so "is an instance of class *id* a `K`", for a real class
    /// `K` at depth *d*, is `len > d && c_d == K`: the one compare
    /// `AsmInst::KindOfConst` makes of it, where the superclass walk reads
    /// every link up to the root on a miss (CRuby's
    /// `class_search_class_ancestor`). Never null: a class id without a
    /// class object has the empty display. Kept in step by `set_object`
    /// and `refresh_display`.
    pub(in crate::globals) displays: MonoVec<ClassDisplayPtr>,
    /// What `displays` points into; a singleton class shares the display
    /// of its class.
    display_store: Vec<Option<std::rc::Rc<[u32]>>>,
    /// The any-receiver builtins the instances of each class call, indexed
    /// by `ClassId`: see [`NativeTargets`].
    pub(in crate::globals) native_targets: MonoVec<NativeTargets>,
    /// The functions monoruby itself defines — natives and the
    /// `builtins/*.rb` bootstrap bodies — as they are installed as
    /// methods; `is_internal_helper` finds its own helpers among them.
    pub(in crate::globals) builtin_funcs: HashSet<FuncId>,
    /// `Class#__builtin_allocate__`, the allocator the Ruby `Class#new`
    /// calls: an internal helper as the `__name` ones are, whatever its
    /// name looks like (`is_internal_helper`).
    pub(in crate::globals) builtin_allocate: Option<FuncId>,
    /// The builtins a program replaced or removed: `(class, name)` ->
    /// the function monoruby had installed there when its own builtins
    /// had finished defining themselves (`original_builtins_armed`). What
    /// the C API layer runs for a CRuby function that does its work
    /// without a method call (`rb_ary_clear`, `rb_hash_delete`, …), so
    /// that a monkey patch of `Array#clear` does not reach it, as it
    /// cannot reach CRuby's C. See `Store::builtin_method`.
    pub(in crate::globals) original_builtins: HashMap<(ClassId, IdentId), FuncId>,
    /// Set once the builtins are defined (`Store::arm_original_builtins`):
    /// from then on a builtin that is displaced is remembered in
    /// `original_builtins`.
    pub(in crate::globals) original_builtins_armed: bool,
    /// `Store::builtin_call_target`'s answers, `(receiver's class, owner,
    /// owner is the receiver, name)` -> builtin, valid for the class
    /// version in `builtin_call_version` (emptied when it moves).
    pub(in crate::globals) builtin_call_cache:
        HashMap<(ClassId, ClassId, bool, IdentId), Option<FuncId>>,
    pub(in crate::globals) builtin_call_version: u32,
    /// Classes whose `ClassInfo::instance_singleton` was just set, waiting
    /// for `Store::note_instance_singletons` to poison the compiled units
    /// that assumed otherwise (the unit index lives on `Store`).
    pub(in crate::globals) new_instance_singletons: Vec<ClassId>,
    /// The index behind `Class#subclasses` — see `SubclassIndex`.
    pub(in crate::globals) subclass_index: std::cell::RefCell<SubclassIndex>,
    /// The constants an autoload was registered for, by the name of the
    /// file its feature names (`autoload_index_key`). Entries are only
    /// ever added: a reader checks that the constant is still an
    /// autoload. See `find_respelled_autoload_entries`.
    pub(in crate::globals) autoload_index: HashMap<Vec<u8>, Vec<(ClassId, IdentId)>>,
    /// `(class, module) -> shared extension class`: where `extend` moves
    /// an object of `class` that is given `module` — see
    /// `ClassInfoTable::shared_extension`.
    pub(in crate::globals) extension_transitions: HashMap<(ClassId, ClassId), ClassId>,
    /// Constant name -> the const sites (that have had a cache) whose
    /// resolution involves the name: its own name and every segment of its
    /// prefix. See `const_name_changed`.
    const_name_sites: HashMap<IdentId, Vec<ConstSiteId>>,
    /// Per const site: its cache was filled before a constant it involves
    /// changed, so it must not be used (`Store::const_cache`). Indexed by
    /// `ConstSiteId`; a site past the end is not stale.
    stale_const_sites: Vec<bool>,
}

/// Direct subclasses by superclass, built lazily from the class table.
///
/// The table only grows and a class's real superclass is fixed once it
/// has one, so the index is extended over the entries added since the
/// last query rather than rebuilt: `Class#subclasses` then costs the
/// number of answers, not the number of classes (singleton classes and
/// iclasses included) the process ever created.
#[derive(Default)]
pub struct SubclassIndex {
    /// Table entries below this are indexed (or parked in `pending`).
    upto: usize,
    /// Real superclass -> its direct subclasses, in creation order.
    children: HashMap<ClassId, Vec<ClassId>>,
    /// Entries that could not be filed yet: no class object, or a class
    /// without a superclass (`Class.allocate` before `initialize`).
    pending: Vec<ClassId>,
}

impl std::ops::Index<ClassId> for ClassInfoTable {
    type Output = ClassInfo;
    fn index(&self, index: ClassId) -> &Self::Output {
        &self.table[index.u32() as usize]
    }
}

impl std::ops::IndexMut<ClassId> for ClassInfoTable {
    fn index_mut(&mut self, index: ClassId) -> &mut Self::Output {
        &mut self.table[index.u32() as usize]
    }
}

impl ClassInfoTable {
    fn new() -> Self {
        let mut objects = MonoVec::with_capacity(256);
        let mut displays = MonoVec::with_capacity(256);
        let mut native_targets = MonoVec::with_capacity(256);
        for _ in 0..100 {
            objects.push(None);
            displays.push(ClassDisplayPtr::EMPTY);
            native_targets.push(NativeTargets::default());
        }
        Self {
            table: vec![ClassInfo::new(); 100],
            objects,
            displays,
            display_store: vec![None; 100],
            native_targets,
            builtin_funcs: HashSet::default(),
            builtin_allocate: None,
            original_builtins: HashMap::default(),
            original_builtins_armed: false,
            builtin_call_cache: HashMap::default(),
            builtin_call_version: 0,
            new_instance_singletons: vec![],
            subclass_index: Default::default(),
            autoload_index: HashMap::default(),
            extension_transitions: HashMap::default(),
            const_name_sites: HashMap::default(),
            stale_const_sites: vec![],
        }
    }

    pub(in crate::globals) fn register_const_site<'a>(
        &mut self,
        site_id: ConstSiteId,
        names: impl Iterator<Item = &'a IdentId>,
    ) {
        for name in names {
            let sites = self.const_name_sites.entry(*name).or_default();
            if sites.last() != Some(&site_id) {
                sites.push(site_id);
            }
        }
    }

    pub(in crate::globals) fn const_site_stale(&self, site_id: ConstSiteId) -> bool {
        self.stale_const_sites
            .get(site_id.0 as usize)
            .copied()
            .unwrap_or(false)
    }

    pub(in crate::globals) fn clear_const_site_stale(&mut self, site_id: ConstSiteId) {
        if let Some(stale) = self.stale_const_sites.get_mut(site_id.0 as usize) {
            *stale = false;
        }
    }

    /// The constant *name* changed (defined — by an assignment or a
    /// `class` / `module` body —, removed, made private / public,
    /// deprecated or given an autoload): mark stale the VM inline caches
    /// of the const sites whose resolution involves *name*, move the name's
    /// epoch, and fail the const guards of the compiled units that folded a
    /// constant involving *name* — and leave every other cache and unit
    /// alone. (The VM's `const_version` and the JIT's `jit_const_version`
    /// only move for changes no name describes, `Globals::const_version_inc`.)
    pub(crate) fn const_name_changed(&mut self, name: IdentId) {
        crate::globals::const_epoch::bump_name(name);
        if let Some(sites) = self.const_name_sites.get(&name) {
            for id in sites {
                let i = id.0 as usize;
                if i >= self.stale_const_sites.len() {
                    self.stale_const_sites.resize(i + 1, false);
                }
                self.stale_const_sites[i] = true;
            }
        }
        CODEGEN.with(|codegen| codegen.borrow_mut().invalidate_const_name(name));
    }

    /// Attach the class object of *id*, in both the table and its
    /// machine-code mirror.
    pub(in crate::globals) fn set_object(&mut self, id: ClassId, obj: Module) {
        self.table[id.u32() as usize].object = Some(obj);
        self.objects[id.u32() as usize] = Some(obj);
        self.refresh_display(id);
    }

    /// Rebuild the class display of *id* (see `displays`): the display of
    /// the nearest class above it on its superclass chain, with *id*
    /// itself added when it is an entry. A class that is not — a
    /// singleton class, above all — shares that display as it is: no
    /// allocation for `def obj.m` or `extend`.
    ///
    /// Called when the class object is attached, which is when a class
    /// gets its superclass; the two places that give a class a superclass
    /// later (`Object` at start-up and `Class#initialize` on an allocated
    /// class) rebuild them all. `include` / `prepend` only put ICLASSes on
    /// the chain, which the display leaves out.
    pub(crate) fn refresh_display(&mut self, id: ClassId) {
        let i = id.u32() as usize;
        let display = self.table[i].object.and_then(|module| {
            let mut cur = module.superclass();
            while let Some(m) = cur
                && !is_display_class(m)
            {
                cur = m.superclass();
            }
            let above = cur.and_then(|m| self.display_store[m.id().u32() as usize].clone());
            if !is_display_class(module) {
                return above;
            }
            let above = above.as_deref().map_or(&[][..], |d| &d[1..]);
            // Length first, then the classes from the root down.
            let display: std::rc::Rc<[u32]> = std::iter::once(above.len() as u32 + 1)
                .chain(above.iter().copied())
                .chain(std::iter::once(id.u32()))
                .collect();
            Some(display)
        });
        self.displays[i] = display
            .as_ref()
            .map_or(ClassDisplayPtr::EMPTY, |d| ClassDisplayPtr(d.as_ptr()));
        self.display_store[i] = display;
    }

    /// [`refresh_display`](Self::refresh_display) for every class: a
    /// class that may already have subclasses was given its superclass.
    /// In the order the classes were made, which puts a class before the
    /// classes made from it.
    pub(crate) fn refresh_all_displays(&mut self) {
        for i in 0..self.table.len() {
            if self.table[i].object.is_some() {
                self.refresh_display(ClassId::new(i as u32));
            }
        }
    }

    /// Note that the instances of *class* call the any-receiver builtin of
    /// name *bit*, as of the class version *version*.
    pub(crate) fn set_native_target(&mut self, class: ClassId, version: u32, bit: u32) {
        self.native_targets[class.u32() as usize].set(version, bit);
    }

    fn display(&self, id: ClassId) -> &[u32] {
        match &self.display_store[id.u32() as usize] {
            Some(display) => &display[1..],
            None => &[],
        }
    }

    /// The depth of *target* in the class displays, when `is_a?(target)`
    /// can be answered from them: *target* is a real class (not a module,
    /// not a singleton class) whose chain reaches `BasicObject`, so its
    /// depth is final and the display of every class below it holds it
    /// there. (A class made by `Class.allocate` has no superclass until
    /// its `initialize` runs, and so no final depth.)
    pub(crate) fn display_depth(&self, target: ClassId) -> Option<u32> {
        if !is_display_class(self[target].object?) {
            return None;
        }
        let display = self.display(target);
        let depth = display.len().checked_sub(1)?;
        (display[0] == BASIC_OBJECT_CLASS.u32()
            && display[depth] == target.u32()
            && depth <= CLASS_DISPLAY_MAX_DEPTH)
            .then_some(depth as u32)
    }

    /// What the machine code reads: is an instance of *class* a *target*,
    /// a class at *depth* (`display_depth`)?
    #[cfg(debug_assertions)]
    pub(crate) fn display_is_a(&self, class: ClassId, target: ClassId, depth: u32) -> bool {
        self.display(class).get(depth as usize) == Some(&target.u32())
    }

    /// Number of slots in the class table, including the unused
    /// `ClassId(0)` slot at index 0. Used by sweep-style operations
    /// that need to iterate every live class (e.g. propagating a
    /// rebind across descendants for `Module#name`).
    pub(crate) fn classinfo_len(&self) -> usize {
        self.table.len()
    }

    fn add_class(&mut self) -> ClassId {
        let id = self.table.len();
        self.table.push(ClassInfo::new());
        self.objects.push(None);
        self.displays.push(ClassDisplayPtr::EMPTY);
        self.display_store.push(None);
        self.native_targets.push(NativeTargets::default());
        ClassId::new(id as u32)
    }

    fn copy_class(&mut self, original_class: ClassId) -> ClassId {
        let id = self.table.len();
        let info = self[original_class].copy();
        self.objects.push(info.object);
        self.table.push(info);
        self.displays.push(ClassDisplayPtr::EMPTY);
        self.display_store.push(None);
        self.native_targets.push(NativeTargets::default());
        ClassId::new(id as u32)
    }

    fn def_builtin_class(&mut self, class: ClassId) {
        self[class] = ClassInfo::new();
        self.objects[class.u32() as usize] = None;
        self.displays[class.u32() as usize] = ClassDisplayPtr::EMPTY;
        self.display_store[class.u32() as usize] = None;
        self.native_targets[class.u32() as usize] = NativeTargets::default();
    }

    pub(crate) fn search_method_by_class_id(
        &self,
        class_id: ClassId,
        name: IdentId,
    ) -> Option<MethodTableEntry> {
        let module = self[class_id].get_module();
        self.search_method(module, name)
    }

    /// The original definition name of `name` as resolved from
    /// `class_id`'s ancestor chain (following `alias` /
    /// `define_method`), falling back to `name` itself when the
    /// method is not found. Seeds `Method#original_name` for
    /// `Object#method`, `Module#instance_method`, … .
    pub(crate) fn original_name_by_class_id(&self, class_id: ClassId, name: IdentId) -> IdentId {
        self.search_method_by_class_id(class_id, name)
            .map(|e| e.original_name())
            .unwrap_or(name)
    }
}

#[cfg(test)]
mod tests {
    use crate::Globals;

    #[test]
    fn the_per_body_and_per_site_records_stay_small() {
        // One of each for every body and every call site of the program:
        // 46,000 and 165,000 on a Rails application. A field added inline
        // costs that many times its size; one few of them use belongs in
        // `ISeqRare` / `ISeqJitState` / `CallSiteCold`.
        assert!(size_of::<super::CallSiteInfo>() <= 64);
        assert!(size_of::<super::ISeqInfo>() <= 512);
    }

    #[test]
    fn a_body_that_never_ran_has_no_jit_state_and_no_handlers() {
        let mut globals = Globals::new_test();
        globals
            .run(
                "def never_called(x) = x + 1\n\
                 def rescuing = (yield rescue nil)\n\
                 rescuing { 1 }\n",
                std::path::Path::new("test.rb"),
            )
            .expect("run");
        let store = &globals.store;
        let by_name = |name: &str| store.iseqs.iter().find(|i| i.name() == name).unwrap();
        let plain = by_name("never_called");
        assert!(!plain.has_jit_state());
        assert!(!plain.rare.is_allocated());
        assert!(!plain.has_jit_code());
        assert!(!plain.depends_on_bop(crate::INTEGER_CLASS, crate::IdentId::_ADD));
        // A body with a handler has the table for it.
        assert!(by_name("rescuing").rare.is_allocated());
        // The twins and the PMC of a call site are allocated on demand too.
        assert!(store.callsite_info.iter().any(|c| !c.has_cold()));
    }

    ///
    /// The report is only printed behind `MONORUBY_STORE_STATS`, so
    /// nothing else would notice it panicking or going stale — and it is
    /// the evidence a layout change is measured against.
    ///
    #[test]
    fn memory_report_tallies_the_loaded_program() {
        let mut globals = Globals::new_test();
        globals
            .run(
                "def a(x, k: 1) = x + k\na(1, k: 2)\n",
                std::path::Path::new("test.rb"),
            )
            .expect("run");
        let report = globals.store.memory_report();

        // Every table has a row, and the header carries the two counts
        // and the struct size a shrink is judged by.
        for row in [
            "iseqs:",
            "callsites:",
            "basic blocks:",
            "ISeqInfo headers",
            "bytecode",
            "sourcemap",
            "bb entries",
            "bb pred/succ vecs",
            "bb_map",
            "callsite_info",
            "TOTAL",
        ] {
            assert!(report.contains(row), "no {row:?} row in:\n{report}");
        }

        // The script defines and calls a method, so the store is not empty.
        assert!(!globals.store.iseqs.is_empty());
        assert!(!globals.store.callsite_info.is_empty());
        assert!(
            globals.store.iseqs.iter().any(|i| i.heap_size().insts > 0),
            "no iseq carries bytecode"
        );
    }
}

///
/// A builtin that is a *leaf* of the Ruby call graph: one that runs no
/// Ruby code (no method dispatch, no block, no coercion callout), never
/// reaches a safepoint (no GC / preempt poll, no GVL release), and looks
/// at no frame but its own (`binding`, `caller`, `block_given?`, `$~`).
/// Such a call may be made from a frameless callee's body: its window is
/// invisible to the collector and to the frame walk, and a leaf starts
/// neither. An error it raises is taken by a materializing exit.
///
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum LeafCall {
    /// In every positional argument form.
    Always,
    /// When every argument is proven an Integer at the call site (the
    /// builtin would otherwise call `to_int`).
    IntArgs,
}
