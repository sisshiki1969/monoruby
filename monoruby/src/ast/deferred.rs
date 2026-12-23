//! `def` bodies the lowerer has not visited yet.
//!
//! monoruby builds its own AST from prism's tree, so a file that is
//! mostly method definitions materializes two complete trees at once and
//! keeps the second one until the last function is compiled. Method
//! bodies are nearly all of that mass — a converted-wasm source is tens
//! of thousands of lines of `def`, almost none of it ever executed.
//!
//! So a `def` is lowered where its bytecode is generated, not where the
//! file is parsed: [`Lowerer::lower_def`] emits a [`DeferredDef`] — a
//! handle on prism's own `def` node — and bytecodegen lowers it, compiles
//! it and drops it, one body at a time.
//!
//! [`Lowerer::lower_def`]: crate::parser
//!
//! Keeping the handle means keeping prism's tree alive past the parse,
//! which [`PrismTree`] does.

use std::rc::Rc;

use ruby_prism::{self as prism, DefNode};

use super::SourceInfoRef;

///
/// A parsed prism tree, owned together with the source it borrows.
///
pub struct PrismTree {
    /// Dropped first — it points into `source` and frees prism's arena.
    ///
    /// The `'static` is a lie told to the borrow checker: the real
    /// lifetime is `&'self.source`. Nothing hands a `ParseResult<'static>`
    /// out; [`PrismTree::root`] re-borrows it for no longer than the
    /// tree itself.
    result: prism::ParseResult<'static>,
    /// prism >= 2.0 ties a `ParseResult` to the options it was parsed
    /// with as well; dropped after `result`, boxed for a stable address.
    _options: Box<prism::ParseOptions>,
    /// Boxed, so the bytes keep their address when the `PrismTree` moves.
    source: Box<[u8]>,
}

impl PrismTree {
    pub fn parse(source: Vec<u8>, options: Option<prism::Options>) -> Self {
        let source: Box<[u8]> = source.into_boxed_slice();
        // SAFETY: `source` is boxed and this struct never exposes a way to
        // mutate or reallocate it, so the bytes stay at this address for
        // as long as the `PrismTree` lives. `result` is declared before
        // `source`, so it is dropped — freeing prism's parser and node
        // arena — while those bytes are still valid.
        let borrowed: &'static [u8] = unsafe { std::mem::transmute(&*source) };
        // Pin the syntax to the Ruby monoruby conforms to: an unset
        // version is prism's *latest* (4.1 in prism 2.x).
        let options = Box::new(
            options
                .unwrap_or_default()
                .version(prism::Version::CRuby4_0)
                .build(),
        );
        // SAFETY: as for `source`: boxed, never mutated, dropped after
        // `result`.
        let opts: &'static prism::ParseOptions = unsafe { std::mem::transmute(&*options) };
        let result = crate::parser::with_prism_stack(borrowed.len(), || {
            prism::parse_with_options(borrowed, opts)
        });
        Self {
            result,
            _options: options,
            source,
        }
    }

    pub fn source(&self) -> &[u8] {
        &self.source
    }

    pub fn result(&self) -> &prism::ParseResult<'_> {
        &self.result
    }

    pub fn root(&self) -> prism::Node<'_> {
        self.result.node()
    }
}

///
/// Everything a deferred body needs to be lowered later: the tree the
/// node lives in, plus the per-file lowering context that produced it.
///
/// One per parsed file, shared by every [`DeferredDef`] in it.
///
pub struct DeferCtx {
    pub tree: PrismTree,
    /// The path, for `__FILE__`.
    pub path: String,
    /// The encoding of the String `__FILE__` is.
    pub file_encoding: crate::value::Encoding,
    pub source_info: SourceInfoRef,
    pub line_offset: i64,
    pub eval_parse: bool,
    /// The anonymous parameters the frames around an `eval` declared.
    pub anon_forwarding: AnonForwarding,
    /// Whether branch coverage was set up at the parse: the lowerer
    /// then marks where each branch of a conditional starts
    /// (`NodeKind::CoverBranch`).
    pub branch_markers: bool,
}

///
/// What the frames enclosing an `eval` declared, for the anonymous
/// parameters (`*` / `**` / `&` / `...`) its source may forward.
///
/// The lowerer only ever sees the eval body's own scopes, so it cannot
/// find these itself: `anon_rest_levels` records a `def m(*)` that
/// *this* parse walked, and an eval walked none. Resolved once, where
/// the parse options are built and the enclosing frames are still in
/// hand.
///
/// Every field is empty for an ordinary file parse, where a forwarding
/// use has its binder in the same parse.
///
#[derive(Clone, Copy, Debug, Default)]
pub struct AnonForwarding {
    /// Depth of the enclosing anonymous `*` local as seen from the eval
    /// body's own top scope — 0 when it is the binding's own frame, 1
    /// for the frame that called `eval`, and so on. `None` when no
    /// enclosing scope declares one.
    pub rest: Option<usize>,
    /// As [`Self::rest`], for `**`.
    pub kwrest: Option<usize>,
    /// An enclosing scope declares an anonymous `&`.
    pub block: bool,
    /// An enclosing method was defined with `...`.
    pub all: bool,
}

impl AnonForwarding {
    /// The `PM_OPTIONS_SCOPE_FORWARDING_*` bits prism wants, so that
    /// `*` / `**` / `&` / `...` parse as forwarding rather than as the
    /// syntax errors they are outside a method that declared them.
    pub fn prism_flags(&self) -> Vec<prism::ScopeForwardingFlag> {
        use prism::ScopeForwardingFlag as F;
        let mut flags = vec![];
        if self.rest.is_some() {
            flags.push(F::Positionals);
        }
        if self.kwrest.is_some() {
            flags.push(F::Keywords);
        }
        if self.block {
            flags.push(F::Block);
        }
        if self.all {
            flags.push(F::All);
        }
        flags
    }
}

///
/// A `def` whose parameters and body prism has parsed and the lowerer has
/// not looked at.
///
/// Bytecodegen turns it into a [`crate::ast::BlockInfo`] the moment it
/// reaches the definition — see `BytecodeGen::lower_deferred`.
///
pub struct DeferredDef {
    /// Keeps the prism arena `node` points into alive.
    ctx: Rc<DeferCtx>,
    /// The `def` node, with its lifetime erased.
    ///
    /// A prism node handle is a parser pointer plus a node pointer; the
    /// lifetime is only a marker. The real lifetime is `&ctx.tree`,
    /// restored by [`DeferredDef::node`].
    node: DefNode<'static>,
    /// `Lowerer::prism_scope_level` at the definition site. A method body
    /// resolves no local outside itself, so this is all the enclosing
    /// scope state the deferred lowering needs.
    scope_level: u32,
    /// `Lowerer::pm_temp` at the definition site, so the hidden locals the
    /// pattern-match desugar synthesizes cannot collide with an enclosing
    /// scope's.
    pm_temp: usize,
}

impl DeferredDef {
    ///
    /// # Safety
    ///
    /// `node` must belong to `ctx.tree`.
    ///
    pub unsafe fn new(
        ctx: Rc<DeferCtx>,
        node: &DefNode<'_>,
        scope_level: u32,
        pm_temp: usize,
    ) -> Self {
        // SAFETY: the caller guarantees `node` points into `ctx.tree`,
        // which this struct holds, so the erased lifetime is bounded by
        // `ctx` — see the field's doc comment. `DefNode` is a parser
        // pointer, a node pointer and a `PhantomData`, so reading it out
        // duplicates a handle rather than an owner, and the transmute
        // only rewrites the marker.
        let node = unsafe { std::ptr::read(node) };
        let node = unsafe { std::mem::transmute::<DefNode<'_>, DefNode<'static>>(node) };
        Self {
            ctx,
            node,
            scope_level,
            pm_temp,
        }
    }

    pub fn ctx(&self) -> &Rc<DeferCtx> {
        &self.ctx
    }

    /// The `def` node, re-borrowed for no longer than this handle.
    pub fn node(&self) -> &DefNode<'_> {
        // SAFETY: shrinking `'static` back to `&self`, which `self.ctx`
        // outlives by construction.
        unsafe { std::mem::transmute::<&DefNode<'static>, &DefNode<'_>>(&self.node) }
    }

    ///
    /// Whether the body is empty or a single literal, `self`, local
    /// variable or `return` — what bytecodegen may give a trivial-body
    /// hint (`ISeqHint`). Read off prism's node, without lowering it; a
    /// shape more than the hint takes is fine, one less is not asked for
    /// (see `BytecodeGen::lazy_def`).
    ///
    pub fn has_trivial_body(&self) -> bool {
        let Some(body) = self.node().body() else {
            return true;
        };
        let Some(stmts) = body.as_statements_node() else {
            return false;
        };
        let mut stmts = stmts.body().iter();
        match (stmts.next(), stmts.next()) {
            (None, _) => true,
            (Some(stmt), None) => matches!(
                stmt,
                prism::Node::NilNode { .. }
                    | prism::Node::TrueNode { .. }
                    | prism::Node::FalseNode { .. }
                    | prism::Node::IntegerNode { .. }
                    | prism::Node::FloatNode { .. }
                    | prism::Node::SymbolNode { .. }
                    | prism::Node::SourceLineNode { .. }
                    | prism::Node::SelfNode { .. }
                    | prism::Node::LocalVariableReadNode { .. }
                    | prism::Node::ReturnNode { .. }
                    | prism::Node::ParenthesesNode { .. }
            ),
            _ => false,
        }
    }

    pub fn scope_level(&self) -> u32 {
        self.scope_level
    }

    pub fn pm_temp(&self) -> usize {
        self.pm_temp
    }
}

impl Clone for DeferredDef {
    fn clone(&self) -> Self {
        Self {
            ctx: self.ctx.clone(),
            // SAFETY: `DefNode` is a parser pointer, a node pointer and a
            // `PhantomData` — no ownership, so a bitwise copy is another
            // handle on the same node, valid as long as the cloned `ctx`.
            node: unsafe { std::ptr::read(&self.node) },
            scope_level: self.scope_level,
            pm_temp: self.pm_temp,
        }
    }
}

impl PartialEq for DeferredDef {
    fn eq(&self, other: &Self) -> bool {
        Rc::ptr_eq(&self.ctx, &other.ctx)
            && self.node().location().start() == other.node().location().start()
    }
}

impl std::fmt::Debug for DeferredDef {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "DeferredDef(@{})", self.node().location().start())
    }
}
