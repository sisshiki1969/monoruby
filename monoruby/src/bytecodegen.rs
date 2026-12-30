use super::*;
use crate::ast::{
    ConstInfo, DeferredDef,
    ArgList, BinOp, BlockInfo, CaseBranch, CmpKind, Loc, LvarCollector, Node, NodeKind,
    ParseResult, RescueEntry, SourceInfoRef, UnOp,
};
use crate::coverage::UnitKind;
use num::{BigInt, ToPrimitive};

thread_local! {
    /// The expressions whose compile was refused because the machine
    /// stack was about to run out ([`BytecodeGen::gen_expr`]), kept from
    /// being dropped there: dropping a tree recurses as deep as the tree
    /// is, and what is left of the stack at that point is the reserve.
    /// They go once the compile has unwound ([`drop_buried`]), from where
    /// the tree was lowered and so fits.
    static BURIED: std::cell::RefCell<Vec<Node>> = const { std::cell::RefCell::new(Vec::new()) };
}

/// Keep *node* until the compile has unwound; see [`BURIED`].
#[cold]
#[inline(never)]
fn bury(node: Node) {
    BURIED.with(|buried| buried.borrow_mut().push(node));
}

/// Drop what [`bury`] kept. Called where a compile ends.
fn drop_buried() {
    let buried = BURIED.with(|buried| std::mem::take(&mut *buried.borrow_mut()));
    drop(buried);
}

mod binary;
mod coverage;
mod defined;
pub(crate) use defined::defined_answer;
mod encode;
mod expression;
pub mod inst;
mod method_call;
mod statement;
pub(crate) use super::bytecode::BcIndex;
use inst::*;

pub fn bytecode_compile_script(globals: &mut Globals, mut result: ParseResult) -> Result<FuncId> {
    let _metadata = crate::alloc::MetadataScope::new();
    crate::alloc::add_metadata(result.metadata);
    globals.store.compile_warnings.append(&mut result.warnings);
    let (main_fid, info) = globals.store.new_main(result)?;
    bytecode_compile(globals, main_fid, info, None, UnitKind::Script)?;
    Ok(main_fid)
}

///
/// Compile an `eval`'s source. *kind* is [`UnitKind::Script`] for the
/// main script, which runs as an eval of the top-level binding but is
/// covered as the file it is.
///
pub(crate) fn bytecode_compile_eval(
    globals: &mut Globals,
    mut result: ParseResult,
    outer: ISeqId,
    loc: Loc,
    binding: Option<LvarCollector>,
    kind: UnitKind,
) -> Result<FuncId> {
    let _metadata = crate::alloc::MetadataScope::new();
    crate::alloc::add_metadata(result.metadata);
    globals.store.compile_warnings.append(&mut result.warnings);
    let (main_fid, info) = globals.store.new_eval(outer, result, loc)?;
    bytecode_compile(globals, main_fid, info, binding, kind)?;
    Ok(main_fid)
}

///
/// Compile `main_fid`, and with it every function its body defines.
///
/// A nested `def` / `class` / block is compiled by [`compile_iseq`] at the
/// point its definition is reached, so the whole unit is one depth-first
/// walk and a body's AST is dropped as soon as its bytecode exists. The
/// native wrappers are generated afterwards, in one pass over the FuncIds
/// this call created: `BytecodeGen` holds only a `&mut Store`, while
/// `gen_wrapper` needs the whole `Globals`.
///
fn bytecode_compile(
    globals: &mut Globals,
    main_fid: FuncId,
    info: CompileInfo,
    binding: Option<LvarCollector>,
    kind: UnitKind,
) -> Result<()> {
    assert!(globals.store.func_len() > main_fid.get() as usize);
    #[cfg(feature = "prof")]
    let _phase = crate::prof::phase(crate::prof::Phase::Parse);
    if globals.store.coverage.wants_unit() {
        let source = globals.store[globals.store[main_fid].as_iseq()].sourceinfo.clone();
        globals.store.coverage.begin_unit(
            kind,
            &source.file_name(),
            &source.code,
            source.newline_added,
            source.line_offset + 1,
            source.untraced,
        );
    }
    let res = compile_iseq(&mut globals.store, main_fid, info, binding);
    globals.store.coverage.end_unit();
    if res.is_err() {
        drop_buried();
    }
    res?;
    let mut fid = main_fid;
    while globals.store.func_len() > fid.get() as usize {
        globals.gen_wrapper(fid);
        fid = FuncId::new(fid.get() + 1);
    }
    Ok(())
}

///
/// Compile the body of a method that was defined from its parameters
/// alone ([`LazyBody`]): lower prism's node of the `def`, compile it into
/// the function *func_id* already names, and give the function — and
/// every block and method its body defines — its entry.
///
/// Nothing happens when the body is compiled already. On an error the
/// function is left as it was (no method of `builtins/` has one: the
/// crate's `every_lazy_builtin_compiles` test compiles them all).
///
pub(crate) fn compile_lazy(globals: &mut Globals, func_id: FuncId) -> Result<()> {
    if !globals.store.is_lazy(func_id) {
        return Ok(());
    }
    crate::codegen::CODEGEN
        .with(|codegen| compile_lazy_with(&mut codegen.borrow_mut(), globals, func_id))
}

///
/// [`compile_lazy`] for a caller that holds the code generator: the JIT,
/// which compiles the lazy callees it met before it starts again
/// (`Codegen::compile`).
///
pub(crate) fn compile_lazy_with(
    codegen: &mut crate::codegen::Codegen,
    globals: &mut Globals,
    func_id: FuncId,
) -> Result<()> {
    let _metadata = crate::alloc::MetadataScope::new();
    let Some(iseq) = globals.store[func_id].is_iseq() else {
        return Ok(());
    };
    let Some(lazy) = globals.store[iseq].lazy.take() else {
        return Ok(());
    };
    #[cfg(feature = "prof")]
    let _phase = crate::prof::phase(crate::prof::Phase::Parse);
    let first_new = globals.store.func_len();
    // The compile fills the header in as it goes (the locals first), so
    // one that fails half-way is undone from this copy: the next call
    // compiles again, and raises again.
    let header = globals.store[iseq].clone();
    let res = match &*lazy {
        LazyBody::Def { deferred, src_enc } => crate::parser::lower_deferred_def(deferred)
            .and_then(|(block, warnings)| {
                globals.store.compile_warnings.extend(warnings);
                let info = Store::handle_args(block, vec![], *src_enc)?;
                compile_iseq(&mut globals.store, func_id, info, None)
            }),
        LazyBody::Copy { covered } => {
            let mut sources = std::mem::take(&mut globals.store.copy_source);
            sources.keep_only(&header.sourceinfo);
            let info = sources.lower_def(&header.sourceinfo, header.loc);
            globals.store.copy_source = sources;
            info.and_then(|info| match info {
                Some(info) => compile_copy(&mut globals.store, func_id, info, *covered),
                None => Err(MonorubyErr::runtimeerr(format!(
                    "the definition of `{}' is not found again",
                    header.name()
                ))),
            })
        }
    };
    if let Err(err) = res {
        drop_buried();
        globals.store[iseq] = header;
        globals.store[iseq].lazy = Some(lazy);
        return Err(err);
    }
    // Its turn in `Globals::dump_bc` came while it had no bytecode; what
    // it defines is dumped there.
    #[cfg(feature = "emit-bc")]
    if codegen.startup_flag {
        globals.store.dump_iseq(iseq);
    }
    globals.gen_wrapper_with(codegen, func_id);
    let mut fid = FuncId::new(first_new as u32);
    while globals.store.func_len() > fid.get() as usize {
        globals.gen_wrapper_with(codegen, fid);
        fid = FuncId::new(fid.get() + 1);
    }
    Ok(())
}

///
/// The sources that were parsed again for copies of their methods
/// ([`copy_method`], [`LazyBody::Copy`]), and the `def`s in each.
///
#[derive(Default)]
pub(crate) struct CopySources(Vec<(SourceInfoRef, HashMap<Loc, crate::ast::DeferredDef>)>);

impl CopySources {
    /// The `def` at *loc* of *source*.
    fn find_def(&mut self, source: &SourceInfoRef, loc: Loc) -> Option<&crate::ast::DeferredDef> {
        let i = match self.0.iter().position(|(s, _)| std::rc::Rc::ptr_eq(s, source)) {
            Some(i) => i,
            None => {
                let ctx = std::rc::Rc::new(crate::ast::DeferCtx {
                    tree: crate::ast::PrismTree::parse(source.code.clone().into_bytes(), None),
                    path: source.file_name().to_string(),
                    file_encoding: source.path_encoding(),
                    source_info: source.clone(),
                    line_offset: source.line_offset,
                    eval_parse: false,
                    anon_forwarding: Default::default(),
                    branch_markers: crate::coverage::branch_markers(),
                });
                self.0.push((source.clone(), crate::parser::all_defs(&ctx)));
                self.0.len() - 1
            }
        };
        self.0[i].1.get(&loc)
    }

    /// Forget the sources other than *source*.
    fn keep_only(&mut self, source: &SourceInfoRef) {
        self.0.retain(|(s, _)| std::rc::Rc::ptr_eq(s, source));
    }

    /// The `def` at *loc* of *source*, to be compiled once more. `None` when
    /// it is not found again: a source that is not UTF-8 is not kept byte
    /// for byte (`SourceInfo::is_verbatim`).
    fn lower_def(&mut self, source: &SourceInfoRef, loc: Loc) -> Result<Option<CompileInfo>> {
        let Some(def) = self.find_def(source, loc) else {
            return Ok(None);
        };
        let src_enc = source
            .source_encoding
            .as_deref()
            .and_then(|name| crate::value::Encoding::try_from_str(name).ok())
            .unwrap_or(crate::value::Encoding::UTF8);
        // The warnings of the body were given when its source was loaded.
        let (block, _) = crate::parser::lower_deferred_def(def)?;
        Store::handle_args(block, vec![], src_enc).map(Some)
    }
}

///
/// Compile *info* into *func_id*, a copy of a method. *covered*: the method
/// has `Coverage`'s counters, and the copy counts on the same.
///
fn compile_copy(
    store: &mut Store,
    func_id: FuncId,
    info: CompileInfo,
    covered: bool,
) -> Result<()> {
    if covered {
        let source = store[store[func_id].as_iseq()].sourceinfo.clone();
        store.coverage.rejoin_unit(
            &source.file_name(),
            &source.code,
            source.line_offset + 1,
            source.absolute_path.is_none(),
        );
    }
    let res = compile_iseq(store, func_id, info, None);
    store.coverage.end_unit();
    res
}

///
/// Compile the `def` of the method *func_id* once more, into a function of
/// its own: what `Refinement#import_methods` puts into a refinement. The
/// refinements a body sees belong to its iseq, and the module's own method
/// must not see those of the copy.
///
/// `None` when the `def` is not found again: a source that is not UTF-8 is
/// not kept byte for byte (`SourceInfo::code`).
///
pub(crate) fn copy_method(
    globals: &mut Globals,
    func_id: FuncId,
    sources: &mut CopySources,
) -> Result<Option<FuncId>> {
    let name = globals.store[func_id].name();
    let info = &globals.store[globals.store[func_id].as_iseq()];
    let (loc, source) = (info.loc, info.sourceinfo.clone());
    let in_singleton_lexical = info.in_singleton_lexical;
    let lexical_context = info.lexical_context.clone();
    let cref = info.cref();
    let covered = info.covers != 0;
    let Some(block) = sources.lower_def(&source, loc)? else {
        return Ok(None);
    };
    let first_new = globals.store.func_len();
    let (copy, block) = globals
        .store
        .new_iseq_method(name, block, loc, source.clone(), false)?;
    let iseq = globals.store[copy].as_iseq();
    let info = &mut globals.store[iseq];
    info.in_singleton_lexical = in_singleton_lexical;
    info.set_lexical_context(lexical_context);
    if let Some(cref) = cref {
        info.set_cref(cref.definee, cref);
    }
    let res = compile_copy(&mut globals.store, copy, block, covered);
    if res.is_err() {
        drop_buried();
    }
    res?;
    let mut fid = FuncId::new(first_new as u32);
    while globals.store.func_len() > fid.get() as usize {
        globals.gen_wrapper(fid);
        fid = FuncId::new(fid.get() + 1);
    }
    Ok(Some(copy))
}

///
/// Compile every body that is still waiting for its method's first call,
/// those the compiled bodies define in turn included, and answer how many
/// that was.
///
#[cfg(test)]
pub(crate) fn compile_all_lazy(globals: &mut Globals) -> Result<usize> {
    let mut compiled = 0;
    let mut fid = FuncId::new(1);
    while globals.store.func_len() > fid.get() as usize {
        if globals.store.is_lazy(fid) {
            compile_lazy(globals, fid)?;
            compiled += 1;
        }
        fid = FuncId::new(fid.get() + 1);
    }
    Ok(compiled)
}

///
/// Compile one already-registered function from its [`CompileInfo`].
///
fn compile_iseq(
    store: &mut Store,
    func_id: FuncId,
    info: CompileInfo,
    binding: Option<LvarCollector>,
) -> Result<()> {
    let iseq = store[func_id].as_iseq();
    let r#gen = BytecodeGen::new(store, iseq, &info.params, binding);
    r#gen.compile(info)
}

///
/// ID of register.
///
#[derive(Clone, Copy, PartialEq, Eq)]
enum BcReg {
    Self_,
    Local(BcLocal),
    Temp(BcTemp),
}

impl std::fmt::Debug for BcReg {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Self_ => write!(f, "S"),
            Self::Local(local) => write!(f, "{local:?}"),
            Self::Temp(temp) => write!(f, "{temp:?}"),
        }
    }
}

impl std::convert::From<BcLocal> for BcReg {
    fn from(local: BcLocal) -> Self {
        BcReg::Local(local)
    }
}

impl std::convert::From<BcTemp> for BcReg {
    fn from(temp: BcTemp) -> Self {
        BcReg::Temp(temp)
    }
}

///
/// ID of temporary register.
///
#[derive(Clone, Copy, PartialEq, Eq, Hash, Default)]
struct BcTemp(pub u16);

impl std::fmt::Debug for BcTemp {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "#{}", self.0)
    }
}

impl std::ops::AddAssign<usize> for BcTemp {
    fn add_assign(&mut self, rhs: usize) {
        self.0 = self.0 + rhs as u16;
    }
}

impl std::ops::Add<usize> for BcTemp {
    type Output = Self;
    fn add(self, rhs: usize) -> Self {
        Self(self.0 + rhs as u16)
    }
}

///
/// ID of local variable.
///
#[derive(Clone, Copy, PartialEq, Eq, Hash, Default)]
pub(crate) struct BcLocal(pub u16);

impl std::fmt::Debug for BcLocal {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "L{}", self.0)
    }
}

///
/// Label for jump destination.
///
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, Default)]
struct Label(usize);

///
/// Where a `retry` in a rescue clause jumps, and what it owes on the way.
///
/// Re-entering the begin body *leaves the rescue clause*, so a `retry` has
/// the same two obligations as completing the clause normally: run the
/// `ensure` bodies of the regions opened inside it, and put `$!` back to
/// the value this region saved on entry (issue #1357). The region's own
/// `ensure` is not one of them — `retry` stays inside it.
///
#[derive(Debug, Clone, Copy)]
struct RetryTarget {
    /// Start of the begin body.
    dest: Label,
    /// The region's `$!` entry save (`gen_begin`'s `errinfo_save`).
    errinfo_save: Option<BcReg>,
    /// `self.ensure.len()` with this region's own entry already pushed, so
    /// only regions opened inside the clause are unwound.
    ensure_depth: usize,
}

#[derive(Debug, Clone, PartialEq)]
enum LvalueKind {
    Const {
        toplevel: bool,
        parent: Option<BcReg>,
        prefix: Vec<IdentId>,
        name: IdentId,
    },
    InstanceVar(IdentId),
    ClassVar(IdentId),
    GlobalVar(IdentId),
    DynamicVar {
        outer: usize,
        dst: BcReg,
    },
    /// base[index] = src
    /// src = index + 1
    Index {
        base: BcReg,
        index: BcTemp,
    },
    /// base[index1, index2] = src
    /// src = index2 + 1
    Index2 {
        base: BcReg,
        index1: BcTemp,
        // the number of indices
        num: usize,
    },
    /// base[index1, ..., *splat, ...] = src   (index list contains a splat)
    /// The index args occupy `num` registers starting at `index1` (some of
    /// them splatted per `splat_pos`); `src` is the trailing register at
    /// `index1 + num`, and the whole thing lowers to a `[]=` call.
    IndexSplat {
        base: BcReg,
        index1: BcTemp,
        num: usize,
        splat_pos: Vec<usize>,
    },
    Send {
        recv: BcReg,
        method: IdentId,
    },
    LocalVar {
        dst: BcReg,
    },
    Discard,
}

#[derive(Debug, Clone, Copy, PartialEq)]
enum UseMode2 {
    Ret,
    Push,
    Store(BcReg),
    NotUse,
}

/*impl From<UseMode> for UseMode2 {
    fn from(value: UseMode) -> Self {
        match value {
            UseMode::Ret => Self::Ret,
            UseMode::Push => Self::Push,
            UseMode::NotUse => Self::NotUse,
        }
    }
}*/

impl UseMode2 {
    fn use_val(&self) -> bool {
        self != &Self::NotUse
    }

    fn is_ret(&self) -> bool {
        self == &UseMode2::Ret
    }
}

/// Infomation for a call site.
#[derive(Debug, Clone)]
struct CallSite {
    /// Name of the method. (None for *super*)
    name: Option<IdentId>,
    /// Number of positional arguments.
    pos_num: usize,
    /// Keyword arguments information.
    kw: Option<KeywordArgs>,
    /// Positions of splat arguments.
    splat_pos: Vec<usize>,
    /// *FuncId* of passed block.
    block_fid: Option<FuncId>,
    block_arg: Option<BcReg>,
    /// *BcReg* of the first arguments.
    args: BcReg,
    /// *BcReg* of the receiver.
    recv: BcReg,
    /// *BcReg* of the return value. If None, the return value is discarded.
    dst: Option<BcReg>,
    forwarding: bool,
    /// Bypass `private` visibility. Set for the privileged
    /// `recv.__builtin_initialize__(...)` intrinsic spelling.
    bypass_visibility: bool,
    /// A "variable call" (bare identifier, no receiver / args /
    /// parens): a failed lookup raises NameError instead of
    /// NoMethodError.
    vcall: bool,
    /// `recv.send(:foo, ...)` / `recv.__send__(:foo, ...)` written with a
    /// literal Symbol: the name it spells. `encode_call` turns it into the
    /// direct-call twin the JIT compiles in place of the runtime name
    /// lookup — see `CallSiteInfo::send_direct`.
    send_direct_name: Option<IdentId>,
    /// `recv.new(args)` with plain positional arguments and no block:
    /// `encode_call` gives it a twin describing `obj.initialize(args)`
    /// on the object the site produces — see
    /// `CallSiteInfo::class_new_init`.
    class_new_init: bool,
    /// `yield [e1, .., en]` (n >= 2, no splat): the number of elements.
    /// `encode_call` gives the site a twin describing `yield e1, .., en`
    /// — see `CallSiteInfo::yield_expanded`.
    yield_expanded: Option<usize>,
    /// `[e1, .., en].min` / `.max` written on the Array literal itself —
    /// see `CallSiteInfo::newarray_recv`.
    newarray_recv: bool,
}

impl CallSite {
    fn new(
        name: impl Into<Option<IdentId>>,
        pos_num: usize,
        kw: Option<KeywordArgs>,
        splat_pos: Vec<usize>,
        block_fid: Option<FuncId>,
        block_arg: Option<BcReg>,
        args: BcReg,
        recv: BcReg,
        dst: Option<BcReg>,
        forwarding: bool,
    ) -> Self {
        let name = name.into();
        CallSite {
            name,
            pos_num,
            kw,
            splat_pos,
            block_fid,
            block_arg,
            args,
            recv,
            dst,
            forwarding,
            bypass_visibility: false,
            vcall: false,
            send_direct_name: None,
            class_new_init: false,
            yield_expanded: None,
            newarray_recv: false,
        }
    }

    fn simple(
        name: impl Into<Option<IdentId>>,
        len: usize,
        args: BcReg,
        recv: BcReg,
        dst: Option<BcReg>,
    ) -> CallSite {
        CallSite::new(name, len, None, vec![], None, None, args, recv, dst, false)
    }

    fn unary(name: impl Into<Option<IdentId>>, recv: BcReg, dst: Option<BcReg>) -> CallSite {
        CallSite::simple(name, 0, recv, recv, dst)
    }

    fn binary(
        name: impl Into<Option<IdentId>>,
        lhs: BcReg,
        rhs: BcReg,
        dst: Option<BcReg>,
    ) -> CallSite {
        CallSite::simple(name, 1, rhs, lhs, dst)
    }

    fn ternary(
        name: impl Into<Option<IdentId>>,
        recv: BcReg,
        idx: BcReg,
        dst: Option<BcReg>,
    ) -> CallSite {
        CallSite::simple(name, 2, idx, recv, dst)
    }

    fn has_splat(&self) -> bool {
        !self.splat_pos.is_empty()
    }

    ///
    /// This call site has no keyword arguments, no splat arguments, no hash splat arguments, and no block argument.
    ///
    fn is_simple(&self) -> bool {
        self.kw.is_none()
            && !self.has_splat()
            && self.block_fid.is_none()
            && self.block_arg.is_none()
    }
}

///
/// keyword arguments information of *Callsite*.
///
#[derive(Debug, Clone)]
struct KeywordArgs {
    /// Position of the first keyword argument.
    kw_start: BcReg,
    /// Names and positions of keyword arguments.
    kw_args: indexmap::IndexMap<IdentId, usize>,
    /// Positions of splat keyword arguments.
    hash_splat_pos: Vec<BcReg>,
    /// What each register of the keyword window holds, in source order:
    /// `kw_order[i]` describes `kw_start + i`. This is the only record
    /// of how literal `k: v` pairs and `**hash` splats interleaved, and
    /// the interleaving decides which value wins for a key that appears
    /// on both sides (#1407). Built in step with the pushes below, so
    /// the one-register-per-element invariant holds by construction.
    kw_order: Vec<KwElem>,
}

///
/// One register of a call site's keyword window, in source order — the
/// bytecodegen twin of [`crate::globals::store::KwElem`], which the
/// encoder produces from it.
///
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum KwElem {
    /// A literal `k: v` pair, by key.
    Kw(IdentId),
    /// A `**hash` splat.
    Splat,
}

#[derive(Debug, Clone)]
struct LoopInfo {
    break_dest: Label,
    next_dest: Label,
    redo_dest: Label,
    ret: Option<BcReg>,
    /// Stack depth at `break_dest`. A loop that produces a value has that
    /// value pushed by the time the label is applied, while a `break` writes
    /// the value slot (`ret`) without pushing anything, so a break exits one
    /// slot short of the merge. It is emitted at this depth instead, which
    /// keeps the value it just stored on the stack as far as the JIT's
    /// per-instruction sp is concerned.
    break_sp: BcTemp,
    /// Depth of the `ensure` stack when the loop was entered. A `break` /
    /// `next` that jumps out of `begin/ensure` blocks nested inside the
    /// loop body must run those `ensure` clauses (the ones at indices
    /// `>= ensure_depth`) before branching.
    ensure_depth: usize,
}

#[derive(Debug)]
struct ExceptionEntry {
    range: std::ops::Range<Label>,
    /// Identifies the `begin` region these entries belong to, unique
    /// within the iseq. A replayed `ensure` body runs with the regions it
    /// replays switched off (see [`ReplaySpan`]), which is stated as a
    /// list of these ids.
    region_id: u32,
    rescue: Option<Label>,
    ensure: Option<Label>,
    err_reg: Option<BcReg>,
    /// The code range of this region's rescue clauses (matching code +
    /// clause bodies). A non-local exit (`return` from a block /
    /// `break`) whose frame is suspended inside this range must restore
    /// `$!` from `errinfo_save` at runtime — the bytecodegen inline
    /// restore only covers local exits.
    rescue_range: Option<std::ops::Range<Label>>,
    /// Everything of this region that runs with `$!` set to the
    /// exception it took: the rescue clauses and, past them, the
    /// exception path's copy of the `ensure` body with its re-raise (all
    /// there is of an `ensure`-only region). An exception that leaves the
    /// frame from inside it puts `$!` back from `errinfo_save`, as a
    /// non-local exit does.
    handled_range: Option<std::ops::Range<Label>>,
    /// The hidden local holding `$!` as of region entry.
    errinfo_save: Option<BcReg>,
}

///
/// A span of code holding an inline copy of an `ensure` body, replayed
/// ahead of an exit that leaves the region (`gen_all_pending_ensures` /
/// `gen_loop_pending_ensures`).
///
/// The copy sits lexically *inside* the very regions it is replaying, so
/// without this the exception table would hand a raise there back to the
/// region whose body is running — which runs that body a second time.
/// `off` lists the regions switched off for the span: the one whose body
/// this is, and the inner ones this exit already ran. Regions further out
/// stay active — they have not run yet — and so does a region written
/// *inside* the body, which is a region of its own and never appears in
/// the list.
///
/// It is the table-side statement of the same rule the generator already
/// follows for exits written inside a replayed body, where
/// `gen_all_pending_ensures` truncates its own `ensure` stack.
///
#[derive(Debug, Clone)]
struct ReplaySpan {
    range: std::ops::Range<BcIndex>,
    off: Vec<u32>,
}

///
/// Information for bytecode compiler.
///
/// this includes AST and information for initialization of optional, keyword, destructuring parameters.
///
#[derive(Debug, Clone)]
pub(crate) struct CompileInfo {
    /// AST.
    ast: Node,
    /// parameter information.
    pub(crate) params: ParamsInfo,
    /// keyword params initializers.
    keyword_initializers: Vec<Option<Box<Node>>>,
    /// param expansion info
    destruct_info: Vec<DestructureInfo>,
    /// optional parameters initializers.
    optional_info: Vec<OptionalInfo>,
    /// *for* statement parameters info.
    for_param_info: Vec<ForParamInfo>,
    /// Location in a source code.
    loc: Loc,
    /// Every local of the scope, in the parser's (first appearance)
    /// order. See [`BytecodeGen::declare_scope_locals`].
    scope_locals: Vec<String>,
}

impl CompileInfo {
    pub fn new(
        ast: Node,
        params_info: ParamsInfo,
        keyword_initializers: Vec<Option<Box<Node>>>,
        expand_info: Vec<DestructureInfo>,
        optional_info: Vec<OptionalInfo>,
        for_param_info: Vec<ForParamInfo>,
        loc: Loc,
        scope_locals: Vec<String>,
    ) -> Self {
        Self {
            ast,
            params: params_info,
            keyword_initializers,
            destruct_info: expand_info,
            optional_info,
            for_param_info,
            loc,
            scope_locals,
        }
    }
}

///
/// Information for destructuring parameters.
///
#[derive(Debug, Clone, Default, PartialEq)]
pub(crate) struct DestructureInfo {
    src: usize,
    dst: usize,
    len: usize,
    rest_pos: Option<usize>,
}

impl DestructureInfo {
    pub fn new(src: usize, dst: usize, len: usize, rest_pos: Option<usize>) -> Self {
        Self {
            src,
            dst,
            len,
            rest_pos,
        }
    }
}

#[derive(Debug, Clone, Default, PartialEq)]
pub(crate) struct OptionalInfo {
    local: BcLocal,
    initializer: Node,
}

/// Whether a parameter-default expression is a scalar literal, i.e. its
/// evaluation can have no observable effect beyond writing the parameter's
/// local slot. Anything else is treated as effectful for the
/// trivial-method hint: constant lookups can raise `NameError`,
/// interpolation and composite literals can run arbitrary user code.
fn default_expr_is_pure(node: &Node) -> bool {
    matches!(
        node.kind,
        NodeKind::Nil
            | NodeKind::Bool(_)
            | NodeKind::Integer(_)
            | NodeKind::Bignum(_)
            | NodeKind::Float(_)
            | NodeKind::Imaginary(_)
            | NodeKind::Rational(..)
            | NodeKind::RImaginary(..)
            | NodeKind::String(_)
            | NodeKind::Bytes(_)
            | NodeKind::EncodedString(..)
            | NodeKind::Symbol(_)
    )
}

impl OptionalInfo {
    pub fn new(local: BcLocal, initializer: Node) -> Self {
        Self { local, initializer }
    }
}

#[derive(Debug, Clone, Default, PartialEq)]
pub(crate) struct ForParamInfo {
    dst_outer: usize,
    dst_reg: BcLocal,
    src_reg: usize,
}

impl ForParamInfo {
    pub fn new(dst_outer: usize, dst_reg: BcLocal, src_reg: usize) -> Self {
        Self {
            dst_outer,
            dst_reg,
            src_reg,
        }
    }
}

#[derive(Debug, Clone)]
struct MergeSourceInfo {
    /// Label of the merge source.
    idx: BcIndex,
    /// Stack pointer of the merge source.
    sp: BcTemp,
}

#[derive(Clone, Default)]
struct BytecodeLabels {
    labels: Vec<Option<BcIndex>>,
    /// The number of non-temporary registers.
    non_temp_num: u16,
}

impl std::ops::Index<Label> for BytecodeLabels {
    type Output = BcIndex;
    fn index(&self, index: Label) -> &Self::Output {
        self.labels[index.0].as_ref().unwrap()
    }
}

impl BytecodeLabels {
    fn new() -> Self {
        Self {
            labels: vec![None],
            non_temp_num: 0,
        }
    }

    fn len(&self) -> usize {
        self.labels.len()
    }

    fn push(&mut self, bc: Option<BcIndex>) -> Label {
        let label = Label(self.labels.len());
        self.labels.push(bc);
        label
    }

    fn slot_id(&self, reg: &BcReg) -> SlotId {
        let id = match reg {
            BcReg::Self_ => 0,
            BcReg::Temp(i) => 1 + self.non_temp_num + i.0,
            BcReg::Local(i) => 1 + i.0,
        };
        SlotId(id)
    }
}

struct BytecodeGen<'a> {
    store: &'a mut Store,
    /// ID of the iseq.
    iseq_id: ISeqId,
    /// ID of this function.
    func_id: FuncId,
    /// ID of the mother method.
    mother: (ISeqId, ParamsInfo, usize),
    /// ID of the outer iseq.
    outer: Option<ISeqId>,
    /// Whether this iseq is a *block* (block-style) rather than a lambda
    /// or method. A block's `return`/`break` escape to the enclosing
    /// method (non-local); a lambda's are local. Both have an `outer`,
    /// so this is what distinguishes them.
    block_style: bool,
    /// Whether this iseq is a singleton-class body (`class << obj`),
    /// whose `return` exits the enclosing method like a block's.
    singleton_classdef: bool,
    /// bytecode IR.
    ir: Vec<(BytecodeInst, Loc)>,
    /// the temp stack pointer for each bytecode instruction.
    sp: Vec<BcTemp>,
    /// destination labels.
    labels: BytecodeLabels,
    /// loop information.
    loops: Vec<LoopInfo>, // (kind, label for exit, return register)
    /// ensure clause information.
    /// Lexical nesting depth of rescue clauses currently being
    /// compiled: non-local exits restore `$!` only when they leave a
    /// rescue clause (`$!` cannot have changed elsewhere).
    rescue_depth: usize,
    /// Where a matched `rescue` clause starts: the index of its first
    /// instruction, and the clause. They become the iseq's
    /// `rescue_sites` (TracePoint's `:rescue`).
    rescue_sites: Vec<(usize, Loc)>,
    /// `ISeqInfo::detached`, as instruction indices.
    detached: Vec<(usize, usize)>,
    /// The labels at a `LoopStart`, which the loop's own back edges (and
    /// `next`) jump to: a jump there does not count the loop's line again
    /// (`Coverage`). Another label at the same place (the end of the
    /// statement before the loop) does.
    loop_heads: Vec<Label>,
    /// Where a method's body starts, past its parameter defaults: its
    /// call is counted there (`Coverage`), as CRuby's `:call` is raised
    /// there.
    body_start: usize,
    /// The node being compiled: what an instruction emitted with no
    /// location of its own (a `Mov`, a literal, `Ret`) is recorded
    /// under, so that every instruction of a statement lies inside it in
    /// the sourcemap. TracePoint's `:line` sites are derived from that.
    cur_loc: Loc,
    /// Set by a walk over the tree that gave up because the machine
    /// stack was about to run out (`level_down`, which has no `Result`
    /// to say so): the caller raises `SystemStackError` for it.
    walk_overflowed: bool,
    /// The `return` statement being compiled: its `Ret` is recorded
    /// under it rather than under the returned expression, which is how
    /// `:return` tells it from a body running off its end.
    ret_loc: Option<Loc>,
    /// One entry per enclosing `begin` region (innermost last): the
    /// region's `ensure` body (if any) and its `$!`-on-entry save slot
    /// (present when the region has rescue clauses). Non-local exits
    /// (`return`, `break`, `next`) crossing a region restore `$!` from
    /// the slot and run the ensure body, innermost first — mirroring
    /// CRuby's per-frame errinfo restore during unwinding.
    ensure: Vec<(Option<Node>, Option<BcReg>, u32)>,
    /// The scope's locals as the parser collected them, taken by
    /// [`Self::declare_scope_locals`] the first time it is needed (empty
    /// afterwards).
    scope_locals: Vec<String>,
    /// The name of the block param.
    block_param: Option<IdentId>,
    /// The label for redo.
    redo_label: Label,
    /// The labels for retry (stack of begin body_start labels).
    retry_labels: Vec<RetryTarget>,
    /// The current register id.
    temp: u16,
    /// The number of temporary registers.
    temp_num: u16,

    /// Source info.
    sourceinfo: SourceInfoRef,
    /// Nesting depth of rescue blocks (for clearing $! on return).

    /// Exception jump table.
    exception_table: Vec<ExceptionEntry>,
    ///
    /// Spans holding a *replayed* copy of an `ensure` body, with the
    /// regions that copy runs outside of.
    ///
    replay_spans: Vec<ReplaySpan>,
    /// Source of the region ids handed out by [`Self::new_region_id`].
    next_region_id: u32,
    /// Merge info.
    merge_info: HashMap<Label, (Option<BcTemp>, Vec<MergeSourceInfo>)>,
    /// Slot range (arg-area indices) of destructured-parameter locals
    /// (`|(a, b)|`). These sit in the argument area, but no caller ever
    /// writes them — the prologue `expand` instructions do, *after* the
    /// callee-entry GC poll — so `init_method` must nil-fill them or the
    /// poll's root scan reads stack garbage. Computed from the actual
    /// `DestructureInfo` targets in `compile()`.
    destructed_args: std::ops::Range<usize>,
}

impl<'a> std::ops::Index<Label> for BytecodeGen<'a> {
    type Output = BcIndex;
    fn index(&self, index: Label) -> &Self::Output {
        &self.labels[index]
    }
}

impl<'a> BytecodeGen<'a> {
    fn new(
        store: &'a mut Store,
        iseq_id: ISeqId,
        params: &ParamsInfo,
        binding: Option<LvarCollector>,
    ) -> Self {
        let info = &store[iseq_id];
        let (mother, mother_outer) = info.mother();
        let mother_params = store[store[mother].func_id()].params().clone();
        let block_param = info.block_param();
        let func_id = info.func_id();
        let sourceinfo = info.sourceinfo.clone();
        let outer = info.outer;
        let singleton_classdef = info.singleton_classdef;
        let block_style = store[func_id].is_block_style();
        let mut codegen = Self {
            store,
            iseq_id,
            func_id,
            mother: (mother, mother_params, mother_outer),
            outer,
            block_style,
            singleton_classdef,
            ir: vec![],
            sp: vec![],
            labels: BytecodeLabels::new(), // The first label is for redo.
            loops: vec![],
            ensure: vec![],
            scope_locals: vec![],
            rescue_depth: 0,
            rescue_sites: vec![],
            detached: vec![],
            loop_heads: vec![],
            body_start: 1,
            cur_loc: Loc::default(),
            walk_overflowed: false,
            ret_loc: None,
            block_param,
            redo_label: Label(0),
            retry_labels: vec![],
            temp: 0,
            temp_num: 0,
            sourceinfo,

            exception_table: vec![],
            replay_spans: vec![],
            next_region_id: 0,
            merge_info: HashMap::default(),
            destructed_args: 0..0,
        };
        if let Some(lvc) = binding {
            assert!(params.args_names.is_empty());
            lvc.table.0.iter().for_each(|name| {
                let id = codegen.ident(name);
                codegen.add_local(id);
            });
        } else {
            params.args_names.iter().for_each(|name| {
                codegen.add_local(*name);
            });
            // A named `&block` parameter owns a local slot right after the
            // parameters: the prologue clears it to 0 (`None`), an
            // assignment is a plain store, and every read goes through
            // `BlockArg` / `BlockArgProxy`, which take the slot's value
            // unless it is still empty (then the frame's block handler is
            // the value). An anonymous `&` / `...` (name "") cannot be
            // assigned and has no slot.
            if let Some(name) = block_param
                && !name.get_name().is_empty()
            {
                codegen.add_local(name);
            }
        }

        codegen
    }

    /// The `&block` parameter's local slot in the frame `outer` levels up,
    /// or `SlotId(0)` when that frame's parameter is anonymous (no slot).
    fn block_param_slot_of(&self, outer: usize) -> SlotId {
        let slot = if outer == 0 {
            self.block_param
                .and_then(|name| self.iseq().locals.get(&name).copied())
        } else {
            self.store
                .outer_locals_in(self.iseq_id, outer)
                .and_then(|(locals, name)| locals.get(&name?).copied())
        };
        slot.map_or(SlotId(0), |local| SlotId(1 + local.0))
    }

    fn iseq(&self) -> &ISeqInfo {
        &self.store[self.iseq_id]
    }

    fn iseq_mut(&mut self) -> &mut ISeqInfo {
        &mut self.store[self.iseq_id]
    }

    fn compile(mut self, mut info: CompileInfo) -> Result<()> {
        self.scope_locals = std::mem::take(&mut info.scope_locals);
        self.gen_dummy_init();
        // arguments preparation
        for ForParamInfo {
            dst_outer,
            dst_reg,
            src_reg,
        } in info.for_param_info
        {
            self.emit(
                BytecodeInst::StoreDynVar {
                    dst: (dst_reg).into(),
                    outer: dst_outer,
                    src: BcLocal(src_reg as u16).into(),
                },
                Loc::default(),
            );
        }
        for DestructureInfo {
            src,
            dst,
            len,
            rest_pos,
        } in info.destruct_info
        {
            // Record the union of the expand targets so `replace_init`
            // can have `init_method` nil-fill them (see `destructed_args`).
            let start = self.destructed_args.start.min(dst);
            let end = self.destructed_args.end.max(dst + len);
            self.destructed_args = if self.destructed_args.is_empty() {
                dst..dst + len
            } else {
                start..end
            };
            self.gen_expand_array(src, dst, len, rest_pos);
        }
        // A trivial-method hint (`ConstReturn` / `SelfReturn`) makes the
        // native wrapper return immediately, skipping the whole parameter
        // prologue below. That is only sound when the prologue has no
        // observable side effects. Optional- and keyword-parameter default
        // expressions can run arbitrary user code (e.g.
        // `def f(a = ($x = 1)); 1; end` — calling `f` must still assign
        // `$x`), so a default that isn't a scalar literal disqualifies the
        // method from the hint. Literal defaults (the overwhelmingly common
        // `arg = false` / `arg = nil` shape — e.g. the default
        // `respond_to_missing?(name, include_all = false)`, whose
        // `ConstReturn` hint the JIT folds `respond_to?` misses through)
        // only write a local slot no trivial body can observe, so they keep
        // the hint.
        let prologue_has_side_effects = info
            .optional_info
            .iter()
            .any(|o| !default_expr_is_pure(&o.initializer))
            || info
                .keyword_initializers
                .iter()
                .flatten()
                .any(|i| !default_expr_is_pure(i));
        for OptionalInfo { local, initializer } in info.optional_info {
            let local = local.into();
            let next = self.new_label();
            self.emit_check_local(local, next);
            // The parameter is in scope (as `nil`) while its own
            // default expression runs: CRuby `-> (a = a) { a }` is
            // `nil`, `-> (a = a + 1) {}` raises NoMethodError. The opt
            // slot is `None` ("not given") for `CheckLocal`; once we
            // fall through (not given) initialize it to `nil` so a
            // self-reference reads `nil` instead of the uninitialized
            // sentinel (which made the proc invoker return an
            // error-less `None` and abort).
            self.emit_nil(local);
            self.gen_store_expr(local, initializer)?;
            self.apply_label(next);
        }
        // keyword args preparation
        let kw_reg = info.params.total_positional_args();
        for (id, initializer) in info.keyword_initializers.into_iter().enumerate() {
            let local = BcLocal((kw_reg + id) as u16).into();
            let next = self.new_label();
            self.emit_check_local(local, next);
            if let Some(deref!(init)) = initializer {
                self.gen_store_expr(local, init)?;
            } else {
                self.emit_nil(local);
            }
            self.apply_label(next);
        }

        // check keyword rest param. if nil, substitute with empty hash.
        // A `...` forwarding `**kwrest` is unnamed and only ever consumed
        // as a forwarding hash-splat, and every hash-splat consumer treats
        // nil as "no keyword arguments" (see `hash_splat_and_kw_rest` /
        // the JIT `CheckKwRest` D1 note), so skip the per-call empty-Hash
        // materialization for it. So is the `**k` of a delegator written
        // out (`ParamsInfo::forwards`).
        if let Some(kw_rest) = info.params.kw_rest
            && !info.params.forwards()
        {
            let local = BcLocal(kw_rest.0 - 1).into();
            self.emit_check_kw_rest(local);
        }

        let ast = info.ast;
        // A hinted method is answered without a frame, so it would raise no
        // `:call` in trace mode (`Store::trace_unhint`): a body compiled
        // there simply goes without the hint.
        // Nor does a body that counts its calls or its lines.
        if !prologue_has_side_effects
            && self.store.trace_level == 0
            && !self.store.coverage.covering()
            && let Some(hint) = self.hint(&ast, info.params.req_num())
        {
            self.store[self.iseq_id].hint = hint;
        }
        self.body_start = self.ir.len();
        self.apply_label(self.redo_label);
        self.gen_expr(ast, UseMode2::Ret)?;
        self.replace_init(&info.params);
        self.iseq_mut().loc = info.loc;
        self.into_bytecode()
    }

    fn hint(&self, ast: &Node, req_num: usize) -> Option<ISeqHint> {
        // Detect trivial bodies: single trivial expression. In a METHOD a
        // top-level `return expr` is the same trivial body; anywhere
        // `return` escapes the frame (a block, a `class << obj` body —
        // see `return_escapes`) it is a non-local method return and must
        // never fold, so the unwrap below is gated on it. Block bodies
        // also arrive without the `Begin` wrapper when they carry no
        // rescue/ensure, so match the bare shapes too — this is what lets
        // a `define_method(:m) { :sym }` proc-method fold at its call
        // sites just like `def m = :sym` does.
        let return_escapes = self.return_escapes();
        let kind = if let NodeKind::Begin {
            body,
            rescue,
            else_: None,
            ensure: None,
        } = &ast.kind
            && rescue.is_empty()
        {
            match &body.kind {
                NodeKind::CompStmt(nodes) if nodes.len() == 0 => {
                    // def foo; end
                    return Some(ISeqHint::ConstReturn(Immediate::nil()));
                }
                NodeKind::Return(deref!(ret)) if !return_escapes => {
                    // def foo; return expr; end
                    &ret.kind
                }
                kind => kind,
            }
        } else {
            match &ast.kind {
                NodeKind::CompStmt(nodes) if nodes.len() == 0 => {
                    return Some(ISeqHint::ConstReturn(Immediate::nil()));
                }
                NodeKind::CompStmt(nodes) if nodes.len() == 1 => &nodes[0].kind,
                kind => kind,
            }
        };
        {
            match kind {
                NodeKind::Nil => Some(ISeqHint::ConstReturn(Immediate::nil())),
                NodeKind::Bool(b) => Some(ISeqHint::ConstReturn(Immediate::bool(*b))),
                NodeKind::Integer(i) => Immediate::check_fixnum(*i).map(ISeqHint::ConstReturn),
                NodeKind::Symbol(name) => Some(ISeqHint::ConstReturn(Immediate::symbol(
                    self.symbol_id(name),
                ))),
                NodeKind::Float(f) => Immediate::flonum(*f).map(ISeqHint::ConstReturn),
                NodeKind::SelfValue => Some(ISeqHint::SelfReturn),
                // `def m(x) = x`: a body that is one of the leading
                // required parameters, read from this frame. Those occupy
                // the first `req_num` locals in declaration order, so the
                // local's index is the argument's position at every call
                // that binds (optional, rest and post parameters only move
                // what comes after them). A destructured parameter's
                // elements and a named `&block` live in later slots, so
                // neither can match.
                NodeKind::LocalVar(0, name) => {
                    let id = self.ident(name);
                    if Some(id) == self.block_param {
                        return None;
                    }
                    match self.iseq().locals.get(&id) {
                        Some(local) if (local.0 as usize) < req_num.min(ARG_RETURN_MAX) => {
                            Some(ISeqHint::ArgReturn(local.0 as usize))
                        }
                        _ => None,
                    }
                }
                _ => None,
            }
        }
    }

    fn is_block(&self) -> bool {
        self.outer.is_some()
    }

    /// A *real* block (not a lambda or method): its `return` / `break`
    /// transfer control non-locally to the enclosing method. A lambda
    /// has an `outer` too but returns/breaks locally, like a method.
    fn is_escaping_block(&self) -> bool {
        self.outer.is_some() && self.block_style
    }

    /// `return` transfers control out of the enclosing method rather
    /// than this frame: true in a real block and in a singleton-class
    /// body (`class << obj; return; end` returns from the method
    /// executing the sclass expression — CRuby).
    fn return_escapes(&self) -> bool {
        self.is_escaping_block() || self.singleton_classdef
    }

    /// The lexical chain of the iseq currently being compiled passes
    /// through a `class << obj` body. Propagated onto every nested
    /// def/classdef/block so runtime constant lookup knows when the
    /// statically stamped cref can be stale.
    fn in_singleton_lexical(&self) -> bool {
        self.singleton_classdef || self.iseq().in_singleton_lexical
    }

    fn propagate_singleton_lexical(&mut self, fid: FuncId) {
        if self.in_singleton_lexical() {
            if let Some(iseq) = self.store[fid].is_iseq() {
                self.store[iseq].in_singleton_lexical = true;
            }
        }
    }

    fn add_method(
        &mut self,
        name: Option<IdentId>,
        compile_info: CompileInfo,
        loc: Loc,
    ) -> Result<FuncId> {
        let sourceinfo = self.sourceinfo.clone();
        let (fid, info) = self
            .store
            .new_iseq_method(name, compile_info, loc, sourceinfo, false)?;
        // Before the body is compiled: the nested compile reads the flag.
        self.propagate_singleton_lexical(fid);
        compile_iseq(self.store, fid, info, None)?;
        Ok(fid)
    }

    ///
    /// Whether a `def` compiled now is only *declared* — its parameters
    /// read, its body left to the method's first call ([`LazyBody`]).
    ///
    /// So far that is the methods of monoruby's own Ruby-written core:
    /// they are a fixed set, compiled without an error or a warning
    /// (which a lazy body would report at the call instead of at the
    /// load), and what a start pays for. A unit `Coverage` counts is
    /// compiled whole, since its counters are laid out as it is compiled.
    ///
    /// A trivial body (`def respond_to_missing?(*) = false`) is compiled
    /// at once: its hint is what a caller answers from *instead of*
    /// calling it (`Executor::invoke_func_inner`, the frameless wrapper,
    /// `respond_to?`), and a header has no hint.
    ///
    fn lazy_def(&self, deferred: &DeferredDef) -> bool {
        let in_scope = match self.store.lazy_scope {
            LazyScope::Off => false,
            LazyScope::Builtins => self.store[self.func_id].meta().is_internal_builtin(),
            LazyScope::All => true,
        };
        in_scope && !self.store.coverage.covering() && !deferred.has_trivial_body()
    }

    ///
    /// Register the method of a `def`: compiled now, or declared and
    /// compiled on its first call ([`Self::lazy_def`]).
    ///
    fn def_method(&mut self, name: IdentId, deferred: DeferredDef, loc: Loc) -> Result<FuncId> {
        if self.lazy_def(&deferred) {
            let src_enc = self.source_encoding();
            let block = crate::parser::lower_deferred_def_params(&deferred)?;
            let compile_info = Store::handle_args(block, vec![], src_enc)?;
            let sourceinfo = self.sourceinfo.clone();
            let fid = self.store.new_lazy_method(
                Some(name),
                compile_info,
                loc,
                sourceinfo,
                LazyBody::Def { deferred, src_enc },
            )?;
            // Read by the body's compile, whenever that is.
            self.propagate_singleton_lexical(fid);
            return Ok(fid);
        }
        let block = self.lower_def_body(&deferred)?;
        let compile_info = Store::handle_args(block, vec![], self.source_encoding())?;
        self.add_method(Some(name), compile_info, loc)
    }

    fn add_classdef(
        &mut self,
        name: Option<IdentId>,
        compile_info: CompileInfo,
        loc: Loc,
        is_singleton: bool,
        is_module: bool,
    ) -> Result<FuncId> {
        let sourceinfo = self.sourceinfo.clone();
        let (fid, info) = self.store.new_classdef(
            name,
            compile_info,
            loc,
            sourceinfo,
            is_singleton,
            is_module,
        )?;
        self.propagate_singleton_lexical(fid);
        compile_iseq(self.store, fid, info, None)?;
        Ok(fid)
    }

    fn add_block(&mut self, outer: ISeqId, compile_info: CompileInfo, loc: Loc) -> Result<FuncId> {
        let sourceinfo = self.sourceinfo.clone();
        let (fid, info) = self
            .store
            .new_block(outer, compile_info, true, loc, sourceinfo)?;
        self.propagate_singleton_lexical(fid);
        compile_iseq(self.store, fid, info, None)?;
        Ok(fid)
    }

    fn add_lambda(&mut self, outer: ISeqId, compile_info: CompileInfo, loc: Loc) -> Result<FuncId> {
        let sourceinfo = self.sourceinfo.clone();
        let (fid, info) = self
            .store
            .new_block(outer, compile_info, false, loc, sourceinfo)?;
        self.propagate_singleton_lexical(fid);
        compile_iseq(self.store, fid, info, None)?;
        Ok(fid)
    }

    fn loop_push(
        &mut self,
        break_dest: Label,
        next_dest: Label,
        redo_dest: Label,
        ret: Option<BcReg>,
    ) {
        // The depth at `break_dest`: a loop that produces a value has that
        // value in `ret`, and every construct applies the label with `ret`
        // pushed (the prefix `while` pushes it before the loop, the postfix
        // form and `for` push it just before the label). A `break` writes
        // `ret` without pushing, so its own depth is one short of the merge's.
        let break_sp = match ret {
            Some(BcReg::Temp(BcTemp(slot))) => BcTemp(slot + 1),
            _ => BcTemp(self.temp),
        };
        self.loops.push(LoopInfo {
            break_dest,
            next_dest,
            redo_dest,
            ret,
            ensure_depth: self.ensure.len(),
            break_sp,
        });
    }

    /// Emit the `ensure` clauses currently active *inside* the innermost
    /// loop (those pushed after the loop was entered), innermost first.
    /// Used by `break` / `next` so exiting the loop iteration still runs
    /// the `ensure` blocks it jumps out of.
    fn gen_loop_pending_ensures(&mut self, ensure_depth: usize) -> Result<()> {
        if self.ensure[ensure_depth..].iter().any(|e| e.0.is_some()) {
            self.declare_scope_locals();
        }
        let in_rescue = self.rescue_depth > 0;
        let ensures: Vec<_> = std::mem::take(&mut self.ensure);
        for idx in (ensure_depth..ensures.len()).rev() {
            let span_start = BcIndex::from(self.ir.len());
            let (ensure, errinfo_save, _) = ensures[idx].clone();
            // Regions outside the body being generated stay active —
            // same truncation protocol as `gen_all_pending_ensures`.
            self.ensure = ensures[..idx].to_vec();
            // Same unwinding protocol as `emit_ret`: restore the
            // region's `$!` before running its ensure body.
            if let Some(save) = errinfo_save
                && in_rescue
            {
                self.emit(
                    BytecodeInst::StoreGvar {
                        val: save,
                        name: IdentId::get_id(crate::globals::ERRINFO_INTERNAL_GVAR),
                    },
                    Loc::default(),
                );
            }
            if let Some(ensure) = ensure {
                self.gen_expr(ensure, UseMode2::NotUse)?;
            }
            self.record_replay_span(span_start, &ensures[idx..]);
        }
        self.ensure = ensures;
        Ok(())
    }

    fn loop_pop(&mut self) {
        self.loops.pop().unwrap();
    }
}

//
// temporary registers handling.
//
impl<'a> BytecodeGen<'a> {
    /// get a number of registers.
    fn total_reg_num(&self) -> usize {
        1 + (self.labels.non_temp_num + self.temp_num) as usize
    }

    /// get the next register id.
    fn sp(&mut self) -> BcTemp {
        self.push();
        self.pop()
    }

    fn pc(&self) -> BcIndex {
        BcIndex::from(self.ir.len())
    }

    fn add_merge(&mut self, dest: Label) {
        let idx = self.pc();
        let sp = self.sp();
        let new_entry = MergeSourceInfo { idx, sp };
        if let Some((_, info)) = self.merge_info.get_mut(&dest) {
            info.push(new_entry);
        } else {
            self.merge_info.insert(dest, (None, vec![new_entry]));
        }
    }

    fn push(&mut self) -> BcTemp {
        let reg = BcTemp(self.temp);
        self.temp += 1;
        if self.temp > self.temp_num {
            self.temp_num = self.temp;
        }
        reg
    }

    fn pop(&mut self) -> BcTemp {
        self.temp -= 1;
        BcTemp(self.temp)
    }

    /// The temp on top of the stack, without popping it — for an exit that
    /// must keep its value live across generated code (a replayed `ensure`
    /// body) before consuming it.
    fn peek(&self) -> BcTemp {
        BcTemp(self.temp - 1)
    }

    fn popn(&mut self, len: usize) {
        self.temp -= len as u16;
    }

    fn get_reg(&mut self, reg: Option<BcReg>) -> BcReg {
        match reg {
            Some(local) => local,
            None => self.push().into(),
        }
    }

    fn slot_id(&self, reg: &BcReg) -> SlotId {
        self.labels.slot_id(reg)
    }
}

//
// local variables handling.
//
impl<'a> BytecodeGen<'a> {
    fn outer_locals(&self) -> ExternalContext {
        self.store.outer_locals(self.iseq_id)
    }

    /// get the outer block argument name.
    fn outer_block_param_name(&self, outer: usize) -> Option<IdentId> {
        self.store.outer_locals_in(self.iseq_id, outer)?.1
    }

    fn assign_local(&mut self, name: IdentId) -> BcLocal {
        match self.iseq().locals.get(&name) {
            Some(local) => *local,
            None => self.add_local(name),
        }
    }

    /// Give every local of the scope its slot now: ahead of a replayed
    /// `ensure` body, and where an arm of an `if` is dropped for its
    /// literal condition (#3164: a local assigned only there is still one
    /// that a block or `binding` can name).
    ///
    /// A slot is otherwise allocated when the local is first seen, in
    /// emission order. An `ensure` body is also emitted at each exit that
    /// leaves its region early (`return`, `break`, `next`), which can come
    /// before a local the body reads is first assigned:
    ///
    /// ```ruby
    /// def m(list)
    ///   return if list.empty?
    ///   status = 200
    /// ensure
    ///   list.each { |o| o.call(status) }
    /// end
    /// ```
    ///
    /// A plain read there would get a fresh slot of its own, but a block
    /// compiled inside the replayed copy finds no `status` in this frame
    /// and cannot be compiled (Puma's `Response#handle_request`). Every
    /// slot is nil-filled at entry, so allocating them early changes no
    /// value; the parser's order is the order of first appearance, so the
    /// frame's local order stays the same.
    fn declare_scope_locals(&mut self) {
        for name in std::mem::take(&mut self.scope_locals) {
            // Only named locals: the parser also records `...` and the
            // `**nil` marker in the same table.
            if !name.starts_with(|c: char| c == '_' || c.is_lowercase() || !c.is_ascii()) {
                continue;
            }
            if name == "nil" {
                continue;
            }
            let name = self.ident(&name);
            if Some(name) == self.block_param {
                continue;
            }
            self.assign_local(name);
        }
    }

    /// The slot to *read* the local `ident` from. `None` for the `&block`
    /// parameter: its slot may still be empty (never assigned), so a read
    /// is a `BlockArg` / `BlockArgProxy` instruction (which also consults
    /// the frame's block handler), never a plain slot read.
    /// Writes go through `assign_local`, which does use the slot.
    fn refer_local(&mut self, ident: &str) -> Option<BcReg> {
        let name = self.ident(ident);
        if Some(name) == self.block_param {
            return None;
        }
        match self.iseq().locals.get(&name) {
            Some(r) => Some((*r).into()),
            None => {
                // The parser only emits `LocalVar` for identifiers it has
                // already decided are locals (via `LvarCollector`). That
                // includes forward references like `x = 1 until x`, where the
                // condition is evaluated before the body on the first
                // iteration. Since `fill_nil` in `vm_init_func` pre-initialises
                // every non-argument slot to `nil` at method entry, we can
                // safely materialise a fresh slot here — the initial read
                // returns `nil`, matching CRuby semantics.
                let local = self.add_local(name);
                Some(local.into())
            }
        }
    }

    /// `refer_dynamic_local` for a *read*: `None` for the `&block`
    /// parameter of that frame, which is read with `BlockArg`
    /// (see `refer_local`).
    fn refer_dynamic_local_read(&self, outer: usize, name: IdentId) -> Option<BcLocal> {
        if self.outer_block_param_name(outer) == Some(name) {
            return None;
        }
        self.refer_dynamic_local(outer, name)
    }

    fn refer_dynamic_local(&self, outer: usize, name: IdentId) -> Option<BcLocal> {
        self.store
            .outer_locals_in(self.iseq_id, outer)?
            .0
            .get(&name)
            .cloned()
    }

    /// Add a variable identifier.
    ///
    /// In Ruby, identifiers starting with `_` (most commonly the bare `_`)
    /// are allowed to appear multiple times in the same parameter list
    /// (e.g. `|(a, _, b, _)|`).  When a duplicate `_`-prefixed name is
    /// encountered we still allocate a fresh register slot so that the
    /// corresponding argument value is consumed, but we leave the name → slot
    /// mapping unchanged (pointing at the first occurrence).
    fn add_local(&mut self, ident: impl Into<Option<IdentId>>) -> BcLocal {
        let local = BcLocal(self.labels.non_temp_num);
        if let Some(ident) = ident.into() {
            let existing = self.iseq_mut().locals.insert(ident, local);
            if existing.is_some() {
                // Duplicate — only tolerate `_`-prefixed names.
                let name = ident.get_name();
                assert!(
                    name.starts_with('_'),
                    "duplicate local variable: {:?} in {:?}",
                    ident,
                    self.sourceinfo.path
                );
                // Restore the original mapping so that references to `_`
                // resolve to the first slot (matching CRuby behaviour).
                self.iseq_mut().locals.insert(ident, existing.unwrap());
            }
        };
        self.labels.non_temp_num += 1;
        local
    }

    fn is_assign_local(&mut self, node: &Node) -> Option<BcLocal> {
        if let NodeKind::LocalVar(0, name) = &node.kind {
            let name = self.ident(name);
            Some(self.assign_local(name))
        } else {
            None
        }
    }

    fn is_refer_local(&mut self, node: &Node) -> Option<BcReg> {
        if node.kind == NodeKind::SelfValue {
            Some(BcReg::Self_)
        } else if let NodeKind::LocalVar(0, name) = &node.kind {
            self.refer_local(name)
        } else {
            None
        }
    }

    /// Is `node` a read of the `&block` parameter of this frame or an
    /// enclosing one?
    fn is_refer_block_arg(&mut self, node: &Node) -> bool {
        if let NodeKind::LocalVar(outer, name) = &node.kind {
            let lvar = self.ident(name);
            if *outer == 0 {
                return self.block_param == Some(lvar);
            } else {
                return self.outer_block_param_name(*outer) == Some(lvar);
            }
        }
        false
    }

    /// [`Self::is_refer_block_arg`], answering the frame depth of the
    /// parameter's frame.
    fn block_param_ref(&mut self, node: &Node) -> Option<usize> {
        if self.is_refer_block_arg(node)
            && let NodeKind::LocalVar(outer, _) = &node.kind
        {
            Some(*outer)
        } else {
            None
        }
    }

    /// Whether the frame `outer` levels up is the enclosing method's: the
    /// frame a `yield` written here yields the block of.
    fn is_mother_method(&self, outer: usize) -> bool {
        let mother_fid = self.store[self.mother.0].func_id();
        outer == self.mother.2 && self.store[mother_fid].is_method()
    }

    fn handle_block(
        &mut self,
        optional_params: Vec<(usize, BcLocal, IdentId)>,
        block: BlockInfo,
    ) -> Result<FuncId> {
        let loc = block.loc;
        let compile_info = Store::handle_args(block, optional_params, self.source_encoding())?;
        self.add_block(self.iseq_id, compile_info, loc)
    }

    /// [`Self::handle_block`] for the `each` arm of a `for` over a
    /// literal Integer Range (`ISeqInfo::for_each_arm`).
    fn handle_for_each_arm_block(
        &mut self,
        optional_params: Vec<(usize, BcLocal, IdentId)>,
        block: BlockInfo,
    ) -> Result<FuncId> {
        let loc = block.loc;
        let compile_info = Store::handle_args(block, optional_params, self.source_encoding())?;
        let sourceinfo = self.sourceinfo.clone();
        let (fid, info) =
            self.store
                .new_block(self.iseq_id, compile_info, true, loc, sourceinfo)?;
        let iseq = self.store[fid].as_iseq();
        self.store[iseq].for_each_arm = true;
        self.propagate_singleton_lexical(fid);
        compile_iseq(self.store, fid, info, None)?;
        Ok(fid)
    }

    /// Whether this code is, or is in a block of, the `each` arm of a
    /// `for` (`ISeqInfo::for_each_arm`).
    fn in_for_each_arm(&self) -> bool {
        let mut iseq = Some(self.iseq_id);
        while let Some(id) = iseq {
            let info = &self.store[id];
            if info.for_each_arm {
                return true;
            }
            iseq = info.outer;
        }
        false
    }

    fn handle_lambda(&mut self, block: BlockInfo) -> Result<FuncId> {
        let loc = block.loc;
        let compile_info = Store::handle_args(block, vec![], self.source_encoding())?;
        self.add_lambda(self.iseq_id, compile_info, loc)
    }
}

//
// emit bytecode ir.
//
impl<'a> BytecodeGen<'a> {
    /// get new destination label.
    fn new_label(&mut self) -> Label {
        let label = self.labels.len();
        self.labels.push(None);
        Label(label)
    }

    /// The head of a loop: *label* (where its back edges go) and the
    /// `LoopStart` there.
    fn apply_loop_head(&mut self, label: Label, loc: Loc) {
        self.apply_label(label);
        self.loop_heads.push(label);
        self.emit(BytecodeInst::LoopStart, loc);
    }

    /// apply current instruction pointer to the destination label.
    fn apply_label(&mut self, label: Label) {
        let pos = self.pc();
        let dest_sp = self.sp();
        if let Some((sp, _)) = self.merge_info.get_mut(&label) {
            assert_eq!(*sp, None);
            *sp = Some(dest_sp);
        } else {
            self.merge_info.insert(label, (Some(dest_sp), vec![]));
        }
        self.labels.labels[label.0] = Some(pos);
    }

    /// Emit *op* under no location at all: bookkeeping that belongs to
    /// no node, which the `:line` sites must not take for the first
    /// instruction of a statement.
    fn emit_unplaced(&mut self, op: BytecodeInst) {
        self.ir.push((op, Loc::default()));
        self.sp.push(BcTemp(self.temp));
    }

    fn emit(&mut self, op: BytecodeInst, loc: Loc) {
        let loc = if loc == Loc::default() {
            self.cur_loc
        } else {
            loc
        };
        self.ir.push((op, loc));
        self.sp.push(BcTemp(self.temp));
    }

    ///
    /// Replay this frame's open `ensure` bodies ahead of a non-local exit,
    /// returning the mark [`Self::emit_nonlocal_exit`] needs to close the
    /// spans over the exit instruction.
    ///
    /// A `break` out of a block and a non-local `return` leave this frame
    /// for good, so every region it has open must run — the same set, in
    /// the same order, that a local `return` replays through
    /// [`Self::emit_ret`]. Doing it here rather than leaving it to
    /// `handle_error` means the exit crosses no protected region as far as
    /// the unwinder and the JIT are concerned: the JIT lowers it to the
    /// plain specialized teardown, and nothing is deferred.
    ///
    fn replay_ensures_for_nonlocal_exit(&mut self) -> Result<usize> {
        let mark = self.replay_spans.len();
        self.gen_all_pending_ensures()?;
        Ok(mark)
    }

    ///
    /// Validate a non-local exit before its `ensure` bodies are replayed
    /// (issue #1801).
    ///
    /// Whether a `break` / non-local `return` is valid — its target frame
    /// still on this stack — is only known at run time, and the exit
    /// instruction finds out after the replay has run the bodies and
    /// switched their regions off. A LocalJumpError raised there can no
    /// longer be rescued by a region whose `ensure` already ran, so
    /// `ISeqInfo::invalid_exit_dest` gives up on it. `CheckExit` raises
    /// the same error *here*, inside every region, where the ordinary
    /// exception table rescues it and runs each `ensure` exactly once.
    ///
    /// Emitted only when there is an `ensure` body to replay: without one
    /// the exit's own LocalJumpError is rescued in place by
    /// `invalid_exit_dest`, and the exit stays a single instruction.
    ///
    fn emit_exit_check(&mut self, kind: NonlocalExitKind, val: BcReg, loc: Loc) {
        if self.ensure.iter().any(|(body, _, _)| body.is_some()) {
            self.emit(BytecodeInst::CheckExit(kind, val), loc);
        }
    }

    ///
    /// Emit a non-local exit, extending the replay spans
    /// [`Self::replay_ensures_for_nonlocal_exit`] just recorded (those
    /// from *mark* on) over the instruction itself.
    ///
    /// The unwinder is handed *this* pc when the exit reaches
    /// `handle_error`, and asks the same "which regions are in force
    /// here?" question the raise path asks. Covering the instruction
    /// answers it with the truth — those bodies have already run — so
    /// `covering_ensure` and `errinfo_restore_slots` both fall silent for
    /// them and the exit needs no VM unwind at all. Without it the
    /// unwinder would run every body a second time.
    ///
    /// The instruction is emitted at the same temp depth as before the
    /// replay existed: the recorded `sp` decides which slots the JIT
    /// keeps live at this point, and raising it by the exit value's own
    /// slot changed code generation for exits that replay nothing.
    ///
    fn emit_nonlocal_exit(&mut self, mark: usize, op: BytecodeInst, loc: Loc) {
        self.emit(op, loc);
        let end = BcIndex::from(self.ir.len());
        for span in &mut self.replay_spans[mark..] {
            span.range.end = end;
        }
    }

    ///
    /// Emit a `Redo` / `Retry`, extending the replay spans recorded for it
    /// (those from *mark* on) over the instruction itself.
    ///
    /// The instruction is a safepoint (`handle_error`), so an exception can
    /// be raised at it: the regions whose `ensure` bodies were just
    /// replayed must neither run them again nor rescue it.
    ///
    fn emit_replayed_back_edge(&mut self, mark: usize, op: BytecodeInst, loc: Loc) {
        self.emit_nonlocal_exit(mark, op, loc);
    }

    /// Emit every currently-open `ensure` body (innermost first) with
    /// the `$!` restore protocol — for exits that leave all of this
    /// frame's begin regions at once (`return`, block-level `redo`).
    ///
    /// While the body of the region at stack index `idx` is being
    /// generated, `self.ensure` is truncated to the regions *outside*
    /// it: a `return` written inside that ensure body must not re-run
    /// the body itself (unbounded regeneration), but it still runs the
    /// outer ensure bodies — and thereby supersedes this exit, so
    /// `begin return 1 ensure return 2 end` returns 2 (CRuby).
    fn gen_all_pending_ensures(&mut self) -> Result<()> {
        if self.ensure.iter().any(|e| e.0.is_some()) {
            self.declare_scope_locals();
        }
        let in_rescue = self.rescue_depth > 0;
        let ensures: Vec<_> = std::mem::take(&mut self.ensure);
        for idx in (0..ensures.len()).rev() {
            let span_start = BcIndex::from(self.ir.len());
            let (ensure, errinfo_save, _) = ensures[idx].clone();
            self.ensure = ensures[..idx].to_vec();
            // When leaving a rescue clause, restore `$!` to the
            // region's entry value *before* its ensure body runs (a
            // nested region's ensure must see the outer exception, not
            // the one just rescued), and emit it even without an
            // ensure body so the value is right after this method
            // returns. Exits from elsewhere can't have changed `$!`.
            if let Some(save) = errinfo_save
                && in_rescue
            {
                self.emit(
                    BytecodeInst::StoreGvar {
                        val: save,
                        name: IdentId::get_id(crate::globals::ERRINFO_INTERNAL_GVAR),
                    },
                    Loc::default(),
                );
            }
            if let Some(ensure) = ensure {
                self.gen_expr(ensure, UseMode2::NotUse)?;
            }
            self.record_replay_span(span_start, &ensures[idx..]);
        }
        self.ensure = ensures;
        Ok(())
    }

    /// A fresh region id. Every `begin` region gets one, including the
    /// separate copies an `ensure` body is generated into, so a region
    /// written inside a replayed body is never mistaken for one of the
    /// regions being replayed.
    fn new_region_id(&mut self) -> u32 {
        let id = self.next_region_id;
        self.next_region_id += 1;
        id
    }

    /// Note that `[start, here)` holds a replayed copy of an `ensure`
    /// body, run outside the regions *replayed* (the one whose body it is,
    /// innermost first, plus the inner ones this exit already ran).
    ///
    /// Recorded even when the body generated no code — an `ensure nil end`
    /// still has a region, and a span left empty here is inert until
    /// [`Self::emit_nonlocal_exit`] extends it over the exit instruction,
    /// which is precisely where that region has to be seen as already run.
    fn record_replay_span(
        &mut self,
        start: BcIndex,
        replayed: &[(Option<Node>, Option<BcReg>, u32)],
    ) {
        let end = BcIndex::from(self.ir.len());
        self.replay_spans.push(ReplaySpan {
            range: start..end,
            off: replayed.iter().map(|(_, _, id)| *id).collect(),
        });
    }

    fn emit_ret(&mut self, src: Option<BcReg>) -> Result<()> {
        self.gen_all_pending_ensures()?;

        let ret = match src {
            Some(ret) => ret,
            None => self.pop().into(),
        };
        let loc = self.ret_loc.unwrap_or_default();
        self.emit(BytecodeInst::Ret(ret), loc);
        Ok(())
    }

    fn emit_mov(&mut self, dst: BcReg, src: BcReg) {
        if dst != src {
            self.emit(BytecodeInst::Mov(dst, src), Loc::default());
        }
    }

    fn emit_toa(&mut self, dst: BcReg, src: BcReg, loc: Loc) {
        self.emit(BytecodeInst::ToA { dst, src }, loc);
    }

    fn emit_br(&mut self, jmp_pos: Label) {
        self.add_merge(jmp_pos);
        self.emit(BytecodeInst::Br(jmp_pos), Loc::default());
    }

    fn emit_condbr(&mut self, cond: BcReg, jmp_pos: Label, jmp_if_true: bool, optimizable: bool) {
        self.add_merge(jmp_pos);
        self.emit(
            BytecodeInst::CondBr(
                cond,
                jmp_pos,
                optimizable,
                if jmp_if_true {
                    BrKind::BrIf
                } else {
                    BrKind::BrIfNot
                },
            ),
            Loc::default(),
        );
    }

    fn emit_nilbr(&mut self, cond: BcReg, jmp_pos: Label, merge_sp: u16) {
        let saved_temp = self.temp;
        self.temp = merge_sp;
        self.add_merge(jmp_pos);
        self.temp = saved_temp;
        self.emit(BytecodeInst::NilBr(cond, jmp_pos), Loc::default());
    }

    fn emit_check_local(&mut self, local: BcReg, else_pos: Label) {
        self.add_merge(else_pos);
        self.emit(BytecodeInst::CheckLocal(local, else_pos), Loc::default());
    }

    fn emit_check_kw_rest(&mut self, local: BcReg) {
        self.emit(BytecodeInst::CheckKwRest(local), Loc::default());
    }

    fn emit_imm(&mut self, dst: BcReg, imm: Immediate) {
        self.emit(BytecodeInst::FrozenLiteral(dst, imm.into()), Loc::default());
    }

    fn emit_literal(&mut self, dst: BcReg, v: Value) {
        self.store.push_literal(v);
        if v.class().is_always_frozen() {
            self.emit(BytecodeInst::FrozenLiteral(dst, v), Loc::default());
        } else {
            self.emit(BytecodeInst::Literal(dst, v), Loc::default());
        }
    }

    fn emit_nil(&mut self, dst: BcReg) {
        self.emit_imm(dst, Immediate::nil());
    }

    fn emit_symbol(&mut self, dst: BcReg, sym: IdentId) {
        self.emit_imm(dst, Immediate::symbol(sym));
    }

    fn emit_integer(&mut self, dst: BcReg, i: i64) {
        if let Some(imm) = Immediate::check_fixnum(i) {
            self.emit_imm(dst, imm);
        } else {
            self.emit_literal(dst, Value::integer(i));
        }
    }

    fn emit_bigint(&mut self, dst: BcReg, bigint: BigInt) {
        self.emit_literal(dst, Value::bigint(bigint));
    }

    fn emit_float(&mut self, dst: BcReg, f: f64) {
        if let Some(v) = Immediate::flonum(f) {
            self.emit_imm(dst, v);
        } else {
            self.emit_literal(dst, Value::float(f));
        }
    }

    fn emit_imaginary(&mut self, dst: BcReg, r: Real) {
        self.emit_literal(dst, Value::complex(0, r));
    }

    fn emit_rational(&mut self, dst: BcReg, n: BigInt, d: BigInt) {
        let val = Value::rational(n, d);
        self.emit_literal(dst, val);
    }

    fn emit_rimaginary(&mut self, dst: BcReg, n: &BigInt, d: &BigInt) {
        // ri literal: rational imaginary, e.g. 42ri = Complex(0, Rational(42, 1))
        // In CRuby, 42ri creates Complex(0, Rational(42, 1))
        // For now, convert to float complex since our Complex uses Real (not Rational)
        let f = n.to_f64().unwrap_or(f64::INFINITY) / d.to_f64().unwrap_or(f64::INFINITY);
        self.emit_literal(dst, Value::complex(0, f));
    }

    /// Resolve the file's `# encoding: NAME` magic comment to an
    /// `Encoding`. Falls back to UTF-8 — Ruby 2.0+'s default source
    /// encoding — when the source has no magic comment or the name
    /// isn't recognised. Used by `emit_string` / `emit_bytes` and the
    /// const-AST literal builder so every literal in this file gets
    /// the right tag at bytecode-emission time.
    pub(crate) fn source_encoding(&self) -> crate::value::Encoding {
        match self.sourceinfo.source_encoding.as_deref() {
            Some(name) => {
                crate::value::Encoding::try_from_str(name).unwrap_or(crate::value::Encoding::UTF8)
            }
            None => crate::value::Encoding::UTF8,
        }
    }

    /// The symbol a literal `name` in this file denotes: interned under
    /// the source encoding, so a non-ASCII symbol of a non-UTF-8 source
    /// keeps its bytes and its encoding (CRuby).
    /// The *IdentId* an identifier of this file names: interned under
    /// the source encoding when it is a non-ASCII name of a non-UTF-8
    /// source, which the lowerer hands over in
    /// [`carry_source_ident`](crate::id_table::carry_source_ident)'s
    /// form (CRuby interns `m\x87]` of a Windows-31J source as a
    /// Windows-31J symbol).
    pub(crate) fn ident(&self, name: &str) -> IdentId {
        // No magic comment (the common case) is a UTF-8 source, whose
        // names the lowerer hands over as they are.
        if self.sourceinfo.source_encoding.is_none() || name.is_ascii() {
            IdentId::get_id(name)
        } else {
            IdentId::get_id_from_source(name, self.source_encoding())
        }
    }

    /// The *IdentId* of the instance variable this file spells `name`.
    /// In a file with the `# monoruby-hidden-ivars: true` magic comment
    /// `@__name` is the hidden variable `/__name`: a slot like any other
    /// to the VM and the JIT, but with a name no Ruby source can write,
    /// so `instance_variables`, `inspect`, `Marshal` and
    /// `instance_variable_get` do not see it, a subclass cannot collide
    /// with it, and a store into it is not a modification `freeze`
    /// forbids — what a field of the object's C struct is in CRuby.
    pub(crate) fn ivar_ident(&self, name: &str) -> IdentId {
        if self.sourceinfo.hidden_ivars
            && let Some(rest) = name.strip_prefix("@__")
        {
            return IdentId::get_id(&format!("/__{rest}"));
        }
        self.ident(name)
    }

    pub(crate) fn symbol_id(&self, name: &IdentName) -> IdentId {
        Value::symbol_from_source_name(name, self.source_encoding()).as_symbol()
    }

    /// Whether this file declared `# frozen_string_literal: true`, in which
    /// case every string literal is emitted as a shared, frozen, interned
    /// object rather than a per-execution mutable copy.
    fn frozen_string_literal(&self) -> bool {
        self.sourceinfo.frozen_string_literal == Some(true)
    }

    /// Emit a shared, frozen, deduplicated string literal for a
    /// `# frozen_string_literal: true` file. Literals with identical
    /// `(bytes, encoding)` resolve to the same object program-wide.
    fn emit_frozen_interned(
        &mut self,
        dst: BcReg,
        bytes: &[u8],
        enc: crate::value::Encoding,
        loc: Loc,
    ) {
        let v = fstring::fstr(bytes, enc);
        self.record_literal_origin(v, loc);
        self.emit_fstring(dst, v, Loc::default());
    }

    /// Emit the fstring `v` as a literal. The table it comes from
    /// (`rvalue::fstring`) does not keep it alive; the bytecode that names
    /// it does, through `Store::push_literal`.
    fn emit_fstring(&mut self, dst: BcReg, v: Value, loc: Loc) {
        self.store.push_literal(v);
        self.emit(BytecodeInst::FrozenLiteral(dst, v), loc);
    }

    /// Under `--debug-frozen-string-literal`, remember where a
    /// frozen/chilled string literal appears in the source so mutation
    /// errors/warnings can point at it ("created at file:line").
    fn record_literal_origin(&self, v: Value, loc: Loc) {
        if crate::value::debug_frozen_string_log() {
            let origin = format!(
                "{}:{}",
                self.sourceinfo.file_name(),
                self.sourceinfo.get_line(&loc)
            );
            crate::value::record_string_origin(v.id(), origin);
        }
    }

    /// Mark a pragma-less file's string-literal template as "chilled":
    /// every runtime copy warns on first mutation (CRuby 3.4's
    /// migration path towards frozen-by-default literals). monoruby's
    /// own runtime Ruby (builtins / stdlib stubs under the install
    /// root) is exempt — CRuby's counterparts all carry explicit
    /// pragmas, and a user enabling `Warning[:deprecated]` must not
    /// see warnings pointing into interpreter internals.
    fn chill_literal_template(&self, mut v: Value, loc: Loc) -> Value {
        if self.sourceinfo.frozen_string_literal.is_none()
            && !crate::globals::is_install_tree_path(&self.sourceinfo.path)
        {
            v.set_chilled_literal();
            self.record_literal_origin(v, loc);
        }
        v
    }

    fn emit_string(&mut self, dst: BcReg, s: String, loc: Loc) {
        let enc = self.source_encoding();
        if self.frozen_string_literal() {
            self.emit_frozen_interned(dst, s.as_bytes(), enc, loc);
            return;
        }
        // String literals become long-lived templates: `Literal`
        // dispatch `deep_copy`s the template into a fresh RValue on
        // every execution, and the clone preserves the template's
        // `cr`. Pre-classify here so each clone gets `cr` for free
        // instead of re-running classify on first use.
        let v = self.chill_literal_template(Value::string_from_source_str(&s, enc), loc);
        self.emit_literal(dst, v);
    }

    /// Emit a shared, frozen string literal (e.g. the result of
    /// `defined?`, which CRuby returns as a frozen String). Unlike
    /// `emit_string` this does not deep-copy on each execution.
    pub(crate) fn emit_frozen_string(&mut self, dst: BcReg, s: &str) {
        let enc = self.source_encoding();
        let mut v = Value::string_from_source_str(s, enc);
        v.set_frozen();
        self.store.push_literal(v);
        self.emit(BytecodeInst::FrozenLiteral(dst, v), Loc::default());
    }

    fn emit_bytes(&mut self, dst: BcReg, b: Vec<u8>, loc: Loc) {
        // `NodeKind::Bytes` comes from source literals containing `\xNN`
        // escapes. Tag with the file's `# encoding:` magic-comment value
        // (defaulting to UTF-8 — Ruby's default source encoding since
        // 2.0). The bytes are passed through verbatim; if they're
        // invalid under the declared encoding `valid_encoding?` returns
        // false but byte-level operations still work, matching CRuby.
        let enc = self.source_encoding();
        if self.frozen_string_literal() {
            self.emit_frozen_interned(dst, &b, enc, loc);
            return;
        }
        let v = self.chill_literal_template(Value::string_from_source_bytes(&b, enc), loc);
        self.emit_literal(dst, v);
    }

    /// Emit a string literal whose encoding was *forced* by prism —
    /// e.g. a `\u` escape inside a `# encoding: binary` source forces
    /// the literal to UTF-8 in CRuby. `enc_name` is the static
    /// override the lowerer extracted from prism's flags
    /// (`"UTF-8"` / `"ASCII-8BIT"`); falls back to UTF-8 if monoruby
    /// doesn't recognise the alias (shouldn't happen for these two).
    fn emit_encoded_string(&mut self, dst: BcReg, b: Vec<u8>, enc_name: &'static str, loc: Loc) {
        let enc =
            crate::value::Encoding::try_from_str(enc_name).unwrap_or(crate::value::Encoding::UTF8);
        if self.frozen_string_literal() {
            self.emit_frozen_interned(dst, &b, enc, loc);
            return;
        }
        let v = self.chill_literal_template(Value::string_from_source_bytes(&b, enc), loc);
        self.emit_literal(dst, v);
    }

    fn emit_array(&mut self, dst: BcReg, src: BcReg, len: usize, splat: Vec<usize>, loc: Loc) {
        let calsite = CallSite::new(
            None,
            len,
            None,
            splat,
            None,
            None,
            src,
            BcReg::Self_,
            Some(dst),
            false,
        );
        self.emit(BytecodeInst::Array(dst, Box::new(calsite)), loc);
    }

    fn emit_hash(&mut self, ret: BcReg, args: BcReg, len: usize, loc: Loc) {
        self.emit(
            BytecodeInst::Hash {
                ret,
                args,
                len: len as u16,
            },
            loc,
        );
    }

    fn emit_load_const(
        &mut self,
        dst: Option<BcReg>,
        base: Option<BcReg>,
        toplevel: bool,
        name: String,
        prefix: Vec<String>,
        loc: Loc,
    ) {
        let name = self.ident(&name);
        let prefix = prefix
            .into_iter()
            .map(|n| self.ident(&n))
            .collect();
        let dst = self.get_reg(dst);
        self.emit(
            BytecodeInst::LoadConst {
                dst,
                base,
                toplevel,
                prefix,
                name,
            },
            loc,
        );
    }

    fn emit_check_const(
        &mut self,
        dst: Option<BcReg>,
        base: Option<BcReg>,
        toplevel: bool,
        name: String,
        prefix: Vec<String>,
        loc: Loc,
    ) {
        let name = self.ident(&name);
        let prefix = prefix
            .into_iter()
            .map(|n| self.ident(&n))
            .collect();
        let dst = self.get_reg(dst);
        self.emit(
            BytecodeInst::CheckConst {
                dst,
                base,
                toplevel,
                prefix,
                name,
            },
            loc,
        );
    }

    fn emit_load_ivar(&mut self, dst: Option<BcReg>, name: IdentId, loc: Loc) {
        let reg = self.get_reg(dst);
        self.emit(BytecodeInst::LoadIvar(reg, name), loc);
    }

    fn emit_load_gvar(&mut self, dst: Option<BcReg>, name: IdentId, loc: Loc) {
        let ret = self.get_reg(dst);
        self.emit(BytecodeInst::LoadGvar { dst: ret, name }, loc);
    }

    fn emit_load_cvar(&mut self, dst: Option<BcReg>, name: IdentId, loc: Loc) {
        let ret = self.get_reg(dst);
        self.emit(BytecodeInst::LoadCvar { dst: ret, name }, loc);
    }

    fn emit_check_cvar(&mut self, dst: Option<BcReg>, name: IdentId, loc: Loc) {
        let ret = self.get_reg(dst);
        self.emit(BytecodeInst::CheckCvar { dst: ret, name }, loc);
    }

    fn emit_unary_op(&mut self, kind: UnOpK, dst: BcReg, recv: Node, loc: Loc) -> Result<()> {
        if let Some(recv) = self.is_refer_local(&recv) {
            self.emit(BytecodeInst::UnOp { kind, dst, recv }, loc);
        } else {
            self.gen_store_expr(dst, recv)?;
            self.emit(
                BytecodeInst::UnOp {
                    kind,
                    dst,
                    recv: dst,
                },
                loc,
            );
        }
        Ok(())
    }

    fn push_nil(&mut self) -> BcReg {
        let reg = self.push().into();
        self.emit_nil(reg);
        reg
    }

    fn push_symbol(&mut self, sym: IdentId) -> BcReg {
        let reg = self.push().into();
        self.emit_symbol(reg, sym);
        reg
    }

    ///
    /// Evaluate *lhs* as a lvalue.
    ///
    /// ### Constant (e.g. C::D = 1)
    ///
    /// ```text
    ///
    /// +-----------------+
    /// |                 | <= sp
    /// +-----------------+
    /// | parent (e.g. C) |
    /// +-----------------+
    /// |                 |
    ///
    /// ```
    ///
    /// ### Instance variable (e.g. @a = 1)
    ///
    /// ### Class variable (e.g. @@a = 1)
    ///
    /// ### Global variable (e.g. $a = 1)
    ///
    /// ### Local variable (e.g. a = 1)
    ///
    /// ### Dynamic variable (e.g. a = 1)
    ///
    /// ### Index assign (e.g. base[idx] = 1)
    ///
    /// ```text
    ///
    /// +-----------------+
    /// |                 | <= sp
    /// +-----------------+
    /// |       idx       |
    /// +-----------------+
    /// |       base      |
    /// +-----------------+
    /// |                 |
    ///
    /// ```
    ///
    /// ### Index assign2 (e.g. base[idx0, idx1] = 1)
    ///
    /// ```text
    ///
    /// +-----------------+
    /// |                 | <= sp
    /// +-----------------+
    /// |      (src)      |
    /// +-----------------+
    /// |      idx1       |
    /// +-----------------+
    /// |      idx0       |
    /// +-----------------+
    /// |      base       |
    /// +-----------------+
    /// |                 |
    ///
    /// ```
    ///
    /// ### Method call (e.g. recv.method = 1)
    ///
    /// ```text
    ///
    /// +-----------------+
    /// |                 | <= sp
    /// +-----------------+
    /// |      recv       |
    /// +-----------------+
    ///
    /// ```
    /// Evaluate the receiver of an index target `base[..]`.
    ///
    /// A literal `self` base is returned as `BcReg::Self_` (occupying no
    /// temp) so the emitted `#[]` / `#[]=` call site is recognised as a
    /// self-call and may reach a *private* `#[]` / `#[]=` — matching
    /// CRuby's rule that an explicit-`self` receiver ignores method
    /// visibility. Any other base is evaluated onto a fresh temp.
    fn eval_index_base(&mut self, base: &Node) -> Result<BcReg> {
        if base.kind == NodeKind::SelfValue {
            Ok(BcReg::Self_)
        } else {
            Ok(self.push_expr(base.clone())?.into())
        }
    }

    fn eval_lvalue(&mut self, lhs: &Node) -> Result<(LvalueKind, bool)> {
        let lhs = match &lhs.kind {
            NodeKind::Const(ConstInfo {
                toplevel,
                name,
                parent,
                prefix,
            }) => {
                let name = self.ident(name);
                let prefix = prefix.iter().map(|s| self.ident(s)).collect();
                let parent = if let Some(deref!(parent)) = parent {
                    Some(self.push_expr(parent.clone())?.into())
                } else {
                    None
                };
                LvalueKind::Const {
                    toplevel: *toplevel,
                    parent,
                    prefix,
                    name,
                }
            }
            NodeKind::InstanceVar(name) => {
                let name = self.ivar_ident(name);
                LvalueKind::InstanceVar(name)
            }
            NodeKind::ClassVar(name) => {
                let name = self.ident(name);
                LvalueKind::ClassVar(name)
            }
            NodeKind::GlobalVar(name) => {
                let name = self.ident(name);
                LvalueKind::GlobalVar(name)
            }
            NodeKind::LocalVar(0, name) | NodeKind::Ident(name) => {
                let name = self.ident(name);
                let dst = self.assign_local(name).into();
                LvalueKind::LocalVar { dst }
            }
            NodeKind::LocalVar(outer, ident) => {
                let outer = *outer;
                let name = self.ident(ident);
                let dst = match self.refer_dynamic_local(outer, name) {
                    Some(dst) => dst,
                    None => {
                        self.sourceinfo.show_loc(&lhs.loc);
                        return Err(MonorubyErr::runtimeerr(format!(
                            "[FATAL] Bytecodegen: dynamic var {name} not found. {lhs:?} {:?}",
                            self.outer_locals()
                        )));
                    }
                }
                .into();
                LvalueKind::DynamicVar { outer, dst }
            }
            NodeKind::Index { base: deref!(base), index } => {
                if index.iter().any(|i| i.is_splat()) {
                    // `a[*idx] = v` / `a[i, *idx, j] = v`: the index list
                    // expands at runtime, so lower it like a `[]=` call whose
                    // trailing argument is the assigned value.
                    let base = self.eval_index_base(base)?;
                    let index1 = self.sp();
                    let (_, num, splat_pos) = self.ordinary_args(index.clone())?;
                    self.push(); // register for src.
                    LvalueKind::IndexSplat {
                        base,
                        index1,
                        num,
                        splat_pos,
                    }
                } else if index.len() == 1 {
                    // `self[i] = v` uses the fast `StoreIndex` opcode like any
                    // other single-index assign; a literal `self` base stays
                    // `BcReg::Self_` (slot 0) so the VM records the receiver as
                    // self and lets `set_index` reach a private `#[]=` (see
                    // `runtime::set_index`). `x = self; x[i] = v` keeps a temp
                    // base, so it still enforces visibility.
                    let base = self.eval_index_base(base)?;
                    let index = self.push_expr(index[0].clone())?;
                    self.push(); // register for src.
                    LvalueKind::Index { base, index }
                } else {
                    // Everything else — two or more indices, *and* the empty
                    // index list `a[] = v` — lowers to an ordinary `[]=` call
                    // of `num` indices followed by the assigned value. `num`
                    // counts only the indices, so `a[] = v` is a one-argument
                    // `[]=` (which `Array`/`Hash` reject at run time with
                    // ArgumentError, and a user-defined `def []=(*a)` accepts).
                    let base = self.eval_index_base(base)?;
                    // Take the argument base *before* pushing, so it is right
                    // even when there are no index expressions to push.
                    let index1 = self.sp();
                    let num = index.len();
                    for i in index {
                        self.push_expr(i.clone())?;
                    }
                    self.push(); // register for src.
                    LvalueKind::Index2 { base, index1, num }
                }
            }
            NodeKind::MethodCall {
                receiver: deref!(receiver),
                method,
                arglist,
                safe_nav,
            } if arglist.args.is_empty()
                && arglist.block.is_none()
                && arglist.kw_args.is_empty()
                && !safe_nav =>
            {
                let recv = self.gen_expr_reg(receiver.clone())?;
                let method = self.ident(&format!("{method}="));
                LvalueKind::Send { recv, method }
            }
            NodeKind::DiscardLhs => LvalueKind::Discard,
            NodeKind::Splat(node) => {
                let (lvalue_kind, rest) = self.eval_lvalue(&node)?;
                assert!(!rest);
                return Ok((lvalue_kind, true));
            }
            _ => return Err(self.unsupported_lhs(lhs)),
        };
        Ok((lhs, false))
    }

    fn emit_assign(&mut self, src: BcReg, lhs: LvalueKind, old_temp: Option<u16>, loc: Loc) {
        match lhs {
            LvalueKind::Const {
                toplevel,
                name,
                parent,
                prefix,
            } => {
                self.set_temp(old_temp);
                self.emit(
                    BytecodeInst::StoreConst {
                        src,
                        toplevel,
                        base: parent,
                        prefix,
                        name,
                    },
                    loc,
                );
            }
            LvalueKind::InstanceVar(name) => {
                self.set_temp(old_temp);
                self.emit(BytecodeInst::StoreIvar(src, name), loc);
            }
            LvalueKind::ClassVar(name) => {
                self.set_temp(old_temp);
                self.emit(BytecodeInst::StoreCvar { val: src, name }, loc);
            }
            LvalueKind::GlobalVar(name) => {
                self.set_temp(old_temp);
                self.emit(BytecodeInst::StoreGvar { val: src, name }, loc);
            }
            LvalueKind::DynamicVar { outer, dst } => {
                self.set_temp(old_temp);
                self.emit(BytecodeInst::StoreDynVar { dst, outer, src }, loc);
            }
            LvalueKind::Index { base, index } => {
                self.emit_mov((index + 1).into(), src);
                self.set_temp(old_temp);
                let src = (index + 1).into();
                let index = index.into();
                self.emit(BytecodeInst::StoreIndex { base, index, src }, loc);
            }
            LvalueKind::Index2 { base, index1, num } => {
                let callsite =
                    CallSite::simple(IdentId::_INDEX_ASSIGN, num + 1, index1.into(), base, None);
                self.emit_mov((index1 + num).into(), src);
                self.set_temp(old_temp);
                self.emit_call(callsite, loc);
            }
            LvalueKind::IndexSplat {
                base,
                index1,
                num,
                splat_pos,
            } => {
                // `[]=` with `num` (possibly splatted) index args plus the
                // trailing assigned value at `index1 + num`.
                let callsite = CallSite::new(
                    IdentId::_INDEX_ASSIGN,
                    num + 1,
                    None,
                    splat_pos,
                    None,
                    None,
                    index1.into(),
                    base,
                    None,
                    false,
                );
                self.emit_mov((index1 + num).into(), src);
                self.set_temp(old_temp);
                self.emit_call(callsite, loc);
            }
            LvalueKind::Send { recv, method } => {
                let callsite = CallSite::simple(method, 1, src, recv, None);
                self.set_temp(old_temp);
                self.emit_method_assign(callsite, loc);
            }
            LvalueKind::LocalVar { dst } => {
                self.set_temp(old_temp);
                self.emit_mov(dst, src);
            }
            LvalueKind::Discard => {
                self.set_temp(old_temp);
            }
        }
    }

    fn set_temp(&mut self, old_temp: Option<u16>) {
        if let Some(old_temp) = old_temp {
            self.temp = old_temp;
        }
    }

    ///
    /// Evaluate *expr* and return the register which the result is stored.
    ///
    /// if *expr* is `self` or a local variable, return it. `temp` is not moved.
    ///
    /// otherwise, push the result and return the register. `temp` moves to  +1.
    ///
    fn gen_expr_reg(&mut self, expr: Node) -> Result<BcReg> {
        Ok(match self.is_refer_local(&expr) {
            Some(lhs) => lhs,
            None => self.push_expr(expr)?.into(),
        })
    }

    ///
    /// Evaluate *expr* and
    ///
    /// if *expr* is a local variable, return it.
    /// otherwise, push the result and return the register.
    ///
    /// `temp` is not moved.
    ///
    fn gen_temp_expr(&mut self, expr: Node) -> Result<BcReg> {
        Ok(match self.is_refer_local(&expr) {
            Some(lhs) => lhs,
            None => {
                self.push_expr(expr)?;
                self.pop().into()
            }
        })
    }

    ///
    /// Handle ordinary arguments with/without splat operator.
    ///
    /// ### return
    /// (start of reg: BcTemp, reg length: usize, splat position:Vec<usize>)
    ///
    fn ordinary_args(&mut self, args: Vec<Node>) -> Result<(BcReg, usize, Vec<usize>)> {
        let arg = self.sp().into();
        let mut splat_pos = vec![];
        let len = args.len();
        for (i, arg) in args.into_iter().enumerate() {
            if let NodeKind::Splat(deref!(expr)) = arg.kind {
                let loc = arg.loc;
                if matches!(expr.kind, NodeKind::Array(..)) {
                    self.push_expr(expr)?;
                } else {
                    let temp = self.push_expr(expr)?;
                    self.emit_toa(temp.into(), temp.into(), loc);
                }
                splat_pos.push(i);
            } else {
                self.push_expr(arg)?;
            }
        }
        Ok((arg, len, splat_pos))
    }

    fn gen_dummy_init(&mut self) {
        self.emit(
            BytecodeInst::InitMethod(FnInitInfo::default()),
            Loc::default(),
        );
    }

    fn gen_expand_array(&mut self, src: usize, dst: usize, len: usize, rest_pos: Option<usize>) {
        self.emit(
            BytecodeInst::ExpandArray(
                BcLocal(src as u16).into(),
                BcLocal(dst as u16).into(),
                len as u16,
                rest_pos.map(|p| p as u16),
            ),
            Loc::default(),
        );
    }

    fn replace_init(&mut self, params: &ParamsInfo) {
        let block_param_slot = match self.block_param_slot_of(0) {
            SlotId(0) => None,
            slot => Some(slot),
        };
        let fninfo = FnInitInfo::new(
            self.total_reg_num(),
            params,
            self.destructed_args.clone(),
            block_param_slot,
        );
        self.ir[0] = (BytecodeInst::InitMethod(fninfo), Loc::default());
    }
}

//
// Error handling.
//
impl<'a> BytecodeGen<'a> {
    fn syntax_error(&self, msg: &str, loc: Loc) -> MonorubyErr {
        MonorubyErr::compile_error(msg, loc, self.sourceinfo.clone())
    }

    fn regexp_literal_error(&self, msg: &str, loc: Loc) -> MonorubyErr {
        MonorubyErr::regexp_literal(msg, loc, self.sourceinfo.clone())
    }

    fn unsupported_lhs(&self, lhs: &Node) -> MonorubyErr {
        MonorubyErr::unsupported_lhs(lhs, self.sourceinfo.clone(), self.func_id)
    }

    fn escape_from_eval(&self, msg: &str, loc: Loc) -> MonorubyErr {
        MonorubyErr::escape_from_eval(msg, loc, self.sourceinfo.clone(), self.func_id)
    }
}

enum RecvKind {
    SelfValue,
    Local(BcReg),
    Temp,
}

///
/// kinds of binary operation.
///
#[derive(Debug, Clone, Copy, PartialEq)]
pub(crate) enum BinOpK {
    Add = 0,
    Sub = 1,
    Mul = 2,
    Div = 3,
    BitOr = 4,
    BitAnd = 5,
    BitXor = 6,
    Rem = 7,
    Exp = 8,
    Shl = 9,
    Shr = 10,
}

impl std::fmt::Display for BinOpK {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        let s = match *self {
            BinOpK::Add => "+",
            BinOpK::Sub => "-",
            BinOpK::Mul => "*",
            BinOpK::Div => "/",
            BinOpK::BitOr => "|",
            BinOpK::BitAnd => "&",
            BinOpK::BitXor => "^",
            BinOpK::Rem => "%",
            BinOpK::Exp => "**",
            BinOpK::Shl => "<<",
            BinOpK::Shr => ">>",
        };
        write!(f, "{}", s)
    }
}

impl BinOpK {
    pub fn from(i: u8) -> Self {
        match i {
            0 => BinOpK::Add,
            1 => BinOpK::Sub,
            2 => BinOpK::Mul,
            3 => BinOpK::Div,
            4 => BinOpK::BitOr,
            5 => BinOpK::BitAnd,
            6 => BinOpK::BitXor,
            7 => BinOpK::Rem,
            8 => BinOpK::Exp,
            9 => BinOpK::Shl,
            10 => BinOpK::Shr,
            _ => unreachable!(),
        }
    }
}

///
/// kinds of unary operation.
///
#[derive(Debug, Clone, Copy, PartialEq)]
pub(crate) enum UnOpK {
    Pos = 0,
    Neg = 1,
    BitNot = 2,
    Not = 3,
}

impl std::fmt::Display for UnOpK {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        let s = match *self {
            UnOpK::Pos => "+",
            UnOpK::Neg => "-",
            UnOpK::BitNot => "~",
            UnOpK::Not => "!",
        };
        write!(f, "{}", s)
    }
}

impl UnOpK {
    pub(crate) fn from(i: u8) -> Self {
        match i {
            0 => UnOpK::Pos,
            1 => UnOpK::Neg,
            2 => UnOpK::BitNot,
            3 => UnOpK::Not,
            _ => unreachable!(),
        }
    }
}

#[cfg(test)]
mod tests {
    use crate::tests::*;
    use crate::*;

    fn lazy_count(globals: &Globals) -> usize {
        (1..globals.store.func_len())
            .filter(|i| globals.store.is_lazy(FuncId::new(*i as u32)))
            .count()
    }

    #[test]
    fn a_compile_that_runs_out_of_stack_raises() {
        // The tree is lowered with the whole stack at hand and compiled
        // with what a deep caller would have left, at every amount from
        // none to plenty: each compile either succeeds or answers
        // SystemStackError, whichever of the recursions (`gen_expr`,
        // `gen_store_expr`, the `level_down` walk of a `for` body) the
        // stack ends in, and what was refused is dropped afterwards.
        let nested = format!("{}1{}", "[".repeat(30), "]".repeat(30));
        let sources = [
            nested.clone(),
            format!("x = {nested}"),
            format!("a = b = c = d = {nested}"),
            format!("x = 0; for i in [1]; x = {nested}; end"),
            format!("x = 0; for i in 0..3; x = [i, {nested}]; end"),
        ];
        let mut globals = Globals::new_test();
        for source in sources {
            let (mut compiled, mut refused) = (0, 0);
            for limit in (0..256 * 1024).step_by(128) {
                let result = crate::parser::parse_program(source.clone(), "stack_test.rb")
                    .unwrap_or_else(|err| panic!("{err:?}"));
                let mut result = Some(result);
                let mut res = None;
                crate::machine_stack::with_at_most(limit, &mut || {
                    res = Some(bytecode_compile_script(
                        &mut globals,
                        result.take().unwrap(),
                    ));
                });
                match res.unwrap() {
                    Ok(_) => compiled += 1,
                    Err(err) => {
                        assert_eq!(
                            &MonorubyErrKind::Other(SYSTEM_STACK_ERROR_CLASS),
                            err.kind(),
                            "{err:?}"
                        );
                        refused += 1;
                    }
                }
                super::BURIED.with(|buried| assert!(buried.borrow().is_empty()));
            }
            assert!(compiled > 0 && refused > 0, "{compiled} {refused} {source}");
        }
    }

    #[test]
    fn every_lazy_builtin_compiles() {
        // A method of `builtins/*.rb` is compiled by its first call, so a
        // body nothing calls is no longer compiled by a start, and one
        // that does not compile would raise where it is first called.
        // Compile them all — the files loaded on first reference too.
        let mut globals = Globals::new_test();
        globals.store.lazy_scope = LazyScope::Builtins;
        globals
            .run(
                "[Ractor, Monitor, MonitorMixin, Enumerator::Lazy, Pathname, TracePoint, RbConfig].size",
                std::path::Path::new("."),
            )
            .unwrap_or_else(|err| panic!("{err:?}"));
        let lazy = lazy_count(&globals);
        // Most of them: a start calls few.
        assert!(lazy > 800, "only {lazy} lazy bodies");
        let warnings = globals.store.compile_warnings.len();
        let compiled =
            super::compile_all_lazy(&mut globals).unwrap_or_else(|err| panic!("{err:?}"));
        assert!(compiled >= lazy);
        assert_eq!(lazy_count(&globals), 0);
        // A warning of such a body would be reported at some later
        // compile's flush: there is none to report.
        assert_eq!(globals.store.compile_warnings.len(), warnings);
        // And the interpreter runs on them.
        let res = globals
            .run(
                "[[3, 1, 2].each_slice(2).to_a, (1..4).each_cons(2).map(&:sum), 5.clamp(1, 3)]",
                std::path::Path::new("."),
            )
            .unwrap_or_else(|err| panic!("{err:?}"));
        assert_eq!(res.inspect(&globals.store), "[[[3, 1], [2]], [3, 5, 7], 3]");
    }

    #[test]
    fn jit_starts_again_for_a_lazy_callee() {
        // The JIT resolves a call to a method nothing has called: after
        // the `include`, the compiled `lz_f` fails its class-version
        // guard and is compiled again on the spot, and its call site now
        // resolves to `Comparable#between?`, a header. The front end is
        // told "unresolved", the body is compiled, and the front end
        // runs again (`Codegen::compile`).
        let mut globals = Globals::new_test();
        let restarts = || crate::codegen::CODEGEN.with(|c| c.borrow().lazy_restarts);
        assert_eq!(restarts(), 0);
        let res = globals
            .run(
                r#"
                class LzBase; def between?(a, b) = [a, b]; end
                class LzFoo < LzBase; def <=>(o) = 0; end
                def lz_f(x) = x.between?(1, 2)
                o = LzFoo.new
                r = 40.times.map { lz_f(o) }.uniq
                class LzFoo; include Comparable; end
                r + 40.times.map { lz_f(o) }.uniq
                "#,
                std::path::Path::new("."),
            )
            .unwrap_or_else(|err| panic!("{err:?}"));
        assert_eq!(res.inspect(&globals.store), "[[1, 2], true]");
        assert_eq!(restarts(), 1);
    }

    #[test]
    fn a_body_that_does_not_compile_raises_at_its_call() {
        // With every `def` lazy (`LazyScope::All`), a body bytecodegen
        // rejects is found by the method's first call: that call raises
        // — through the entry stub's error exit when it is not a call
        // site's — the method stays what it was, and so does everything
        // around it.
        let mut globals = Globals::new_test();
        globals.store.lazy_scope = LazyScope::All;
        let res = globals
            .run(
                r#"
                def lz_ok(a, b = 2) = [a, b]
                def lz_bad(x) = [x, /\p{NoSuchProperty}/]
                try = ->(&b) { begin; b.call; rescue SyntaxError, RegexpError => e; e.class; end }
                r = [try.() { lz_bad(1) }, try.() { send(:lz_bad, 1) }, try.() { method(:lz_bad).call(1) },
                     try.() { [1].each { |x| lz_bad(x) } }]
                [r.uniq.size, r[0].nil?, lz_ok(1), method(:lz_bad).arity, try.() { lz_bad(1) } == r[0]]
                "#,
                std::path::Path::new("."),
            )
            .unwrap_or_else(|err| panic!("{err:?}"));
        assert_eq!(res.inspect(&globals.store), "[1, false, [1, 2], 1, true]");
    }

    #[test]
    fn eager_compile_switch() {
        // `MONORUBY_LAZY_COMPILE=off` (read when the store is made):
        // every body is compiled where its `def` is.
        let mut globals = Globals::new_test();
        globals.store.lazy_scope = LazyScope::Off;
        globals
            .run("Enumerator::Lazy", std::path::Path::new("."))
            .unwrap_or_else(|err| panic!("{err:?}"));
        assert_eq!(lazy_count(&globals), 0);
    }

    #[test]
    fn optional_param_self_reference() {
        // An optional parameter is in scope (as `nil`) while its own
        // default expression is evaluated. `->(a = a) { a }` yields
        // `nil`; `->(a = a + 1) {}` raises NoMethodError on nil.
        // Previously the slot held the "not given" sentinel, so a
        // self-reference made the proc invoker return an error-less
        // `None` and abort the process.
        run_test(r#"->(a = a) { a }.call"#);
        run_test(r#"->(x, y = x) { [x, y] }.call(5)"#);
        run_test(r#"->(a = 1, b = a) { [a, b] }.call"#);
        run_test_error(r#"->(a = a + 1) { a }.call"#);
        run_test(r#"def m(a = a); a; end; m"#);
        run_test(r#"def f(x, y = x, z = y + 1); [x, y, z]; end; f(3)"#);
    }

    /// Issue #1047: the empty index list `a[] = v` shares the l-value arm
    /// written for two-or-more indices, which indexed `index[0]`
    /// unconditionally and panicked in bytecodegen — taking the whole file
    /// down before it ran, even for an `a[] = v` under `if false`.
    ///
    /// `a[] = v` is a one-argument `[]=` call: `Array` / `Hash` reject it at
    /// run time, a `def []=(*a)` accepts it.
    #[test]
    fn empty_index_assign() {
        run_test_error(r#"a = [1, 2]; a[] = 9"#);
        run_test_error(r#"h = {}; h[] = 9"#);
        run_test_error(r#"a = [1, 2]; a[] += 1"#);
        // Compiles even when never executed.
        run_test(r#"res = :ok; if false; a = [1, 2]; a[] = 9; end; res"#);
        run_test_with_prelude(
            r#"c = C.new; c[] = 9; c.log"#,
            r#"class C
                 def initialize; @log = []; end
                 def []=(*a); @log << a; end
                 def [](*a); @log << [:get, a]; @log.size; end
                 attr_reader :log
               end"#,
        );
        // `[]` getter + `[]=` setter, and the index list still being empty
        // after the op-assign rewrite.
        run_test_with_prelude(
            r#"c = C.new; c[] += 1; c.log"#,
            r#"class C
                 def initialize; @log = []; end
                 def []=(*a); @log << a; end
                 def [](*a); @log << [:get, a]; @log.size; end
                 attr_reader :log
               end"#,
        );
        // Multiple assignment, and a mix with a non-empty index.
        run_test_with_prelude(
            r#"c = C.new; c[], c[1] = :x, :y; c.log"#,
            r#"class C
                 def initialize; @log = []; end
                 def []=(*a); @log << a; end
                 attr_reader :log
               end"#,
        );
        // A private `#[]=` reached through a literal `self` base.
        run_test_with_prelude(
            r#"E.new.go"#,
            r#"class E
                 def []=(*a); @v = a; end
                 def go; self[] = 42; @v; end
               end"#,
        );
    }
}
