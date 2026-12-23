//!
//! Lowering a prism tree into monoruby's AST. The `Lowerer` and its
//! scope bookkeeping live here; the lowering of each kind of node is in
//! the submodules.
//!

use super::*;

mod call;
mod control;
mod def;
mod literal;
mod node;
mod node_arms;
mod pattern;
mod variable;

use pattern::*;

pub(super) struct Lowerer<'pr> {
    source: &'pr [u8],
    /// The path of the file we're lowering. Inlined for `__FILE__`.
    path: String,
    /// Shared source-info handle used to seed the location frame on
    /// any `MonorubyErr` we raise from the lowerer (so users get a
    /// `<path>:<line>` prefix and a code-pointing arrow). The
    /// caller in `try_prism_inner` builds this once and stores it
    /// here as well as on the `ParseResult`.
    source_info: SourceInfoRef,
    /// 0 for ordinary file parses; for `eval(_, _, _, lineno)` and
    /// `binding.eval` this is `lineno - 1`. Added to every
    /// `__LINE__` literal so the inlined value matches the host
    /// frame instead of starting back at 1 inside the eval body.
    line_offset: i64,
    pub(super) lvars: LvarCollector,
    /// Number of prism scopes (program → def/class/block/lambda
    /// nesting) currently entered. Maintained by
    /// `enter_prism_scope` / `exit_prism_scope` and consumed by
    /// `adjust_lvar_depth`.
    prism_scope_level: u32,
    /// Prism scope levels whose parameter list bound the anonymous rest
    /// (`*`) / keyword rest (`**`) local, innermost last (popped on
    /// scope exit). A forwarding `foo(*)` / `foo(**)` written inside a
    /// block or lambda of that scope reads the local through the outer
    /// chain, so its depth is the number of scopes between the use and
    /// the binder — hardcoding 0 read the block's own (absent) slot, and
    /// ActionView's `capture(*, **) { yield(*, **) }` yielded nothing.
    anon_rest_levels: Vec<u32>,
    anon_kwrest_levels: Vec<u32>,
    /// The passing calls of the delegators lowered so far, by the extent
    /// of their node (`delegator::sites`): each is lowered as the
    /// forwarding call `g(...)` would be (`Self::pass_on`).
    delegate_sites: std::collections::HashSet<super::delegator::Site>,
    /// Prism scope levels at which the lowerer synthesized a closure
    /// scope prism doesn't know about (currently only the hidden
    /// `at_exit` block wrapping an `END { ... }` body). A local
    /// variable reference whose target scope lies at or outside such
    /// a level must hop one extra scope per crossed wrap; the crossed
    /// names are collected so the wrap site can anchor them in their
    /// home scope.
    scope_wraps: Vec<ScopeWrap>,
    /// Parse warnings raised by the lowerer itself (in addition to
    /// prism's own diagnostics), merged into `ParseResult::warnings`
    /// by `try_prism_inner`. Same shape: (formatted message,
    /// verbose-only flag).
    pub(super) warnings: Vec<(String, bool)>,
    /// `true` for `eval` / `binding.eval` parses. Suppresses warnings
    /// that only apply to a script file's top level (e.g. "argument of
    /// top-level return is ignored" — a return in an eval belongs to
    /// the surrounding frame, not the script's top level).
    eval_parse: bool,
    /// Monotonic counter for hidden locals synthesized by the pattern
    /// matching desugar (`%pm<n>` — `%` is not spellable, so they never
    /// surface in `local_variables`).
    pm_temp: usize,
    /// While lowering the pattern of a *single-pattern* match (`expr =>
    /// pat`, or a `case/in` with one `in` and no `else`), the hidden
    /// local a hash pattern records `[hash, key]` in when a key is
    /// missing, so the exhaustion raise can be CRuby's
    /// `NoMatchingPatternKeyError` instead of the plain error.
    pm_key_error: Option<String>,
    /// The frames that own flip-flop state, innermost last: the program,
    /// and every `def` / `class` / `module` / `class << obj` body being
    /// lowered (blocks and lambdas are not among them). Each records its
    /// prism scope level and the hidden locals its flip-flops were given,
    /// which [`Self::pop_flip_flop_home`] anchors in the frame. See
    /// [`Self::lower_flip_flop`].
    flip_flop_homes: Vec<FlipFlopHome>,
    /// `-n` / `-p` command-line switches: wrap the program body in an
    /// implicit `while gets ... end` (see `lower_program`).
    pub(super) cli_loop_wrap: Option<crate::parser::CliLoopWrap>,
    /// The prism tree being walked, plus the per-file context a deferred
    /// body needs to be lowered later. Cloned into every [`DeferredDef`],
    /// which is what keeps the tree alive past the parse.
    ctx: Rc<DeferCtx>,
    /// Whether a `def` body is handed on as a [`DeferredDef`] (the normal
    /// path) or lowered right away. Eager is for `-c`, which never
    /// compiles and so is the one caller that would otherwise miss an
    /// `unsupported_node` inside a method body.
    pub(super) defer_bodies: bool,
    /// Whether the source is in an encoding other than UTF-8, whose
    /// non-ASCII identifiers travel through the AST as
    /// [`carry_source_ident`](crate::id_table::carry_source_ident) text
    /// (see [`Lowerer::ident_name`]).
    carry_idents: bool,
}

/// See [`Lowerer::flip_flop_homes`].
pub(super) struct FlipFlopHome {
    /// Prism scope level of the frame's own body.
    level: u32,
    /// The hidden locals holding the state of the flip-flops written in
    /// the frame or in a block nested in it.
    names: Vec<String>,
}

/// See [`Lowerer::scope_wraps`].
pub(super) struct ScopeWrap {
    /// Prism scope level the wrap was inserted at.
    level: u32,
    /// Names of locals referenced across this wrap.
    escaped: Vec<String>,
}

impl<'pr> Lowerer<'pr> {
    ///
    /// *body*, branch *arm* of the conditional of *kind* at *location*,
    /// with the marker `Coverage` counts the branch at in front of it,
    /// while branch coverage is set up (`parser::branch_bases`).
    ///
    pub(super) fn mark_branch(
        &self,
        body: Node,
        kind: u8,
        location: &prism::Location<'_>,
        arm: u8,
    ) -> Node {
        if !self.ctx.branch_markers {
            return body;
        }
        let loc = body.loc;
        let marker = Node {
            kind: NodeKind::CoverBranch(crate::parser::BranchKey::new(kind, location), arm),
            loc,
        };
        match body.kind {
            NodeKind::CompStmt(mut nodes) => {
                nodes.insert(0, marker);
                Node {
                    kind: NodeKind::CompStmt(nodes),
                    loc,
                }
            }
            kind => Node {
                kind: NodeKind::CompStmt(vec![marker, Node { kind, loc }]),
                loc,
            },
        }
    }

    pub(super) fn new(ctx: &'pr Rc<DeferCtx>) -> Self {
        Self {
            source: ctx.tree.source(),
            path: ctx.path.clone(),
            source_info: ctx.source_info.clone(),
            line_offset: ctx.line_offset,
            lvars: LvarCollector::new(),
            prism_scope_level: 0,
            anon_rest_levels: Vec::new(),
            anon_kwrest_levels: Vec::new(),
            delegate_sites: Default::default(),
            scope_wraps: Vec::new(),
            warnings: Vec::new(),
            eval_parse: ctx.eval_parse,
            pm_temp: 0,
            pm_key_error: None,
            flip_flop_homes: Vec::new(),
            cli_loop_wrap: None,
            ctx: ctx.clone(),
            defer_bodies: true,
            carry_idents: ctx
                .source_info
                .source_encoding
                .as_deref()
                .and_then(|name| crate::value::Encoding::try_from_str(name).ok())
                .is_some_and(|enc| !matches!(enc, crate::value::Encoding::Utf8(_))),
        }
    }

    /// An identifier (a constant, method, variable or parameter name)
    /// as the AST carries it: the text of a UTF-8 source, and for any
    /// other source encoding the bytes in
    /// [`carry_source_ident`](crate::id_table::carry_source_ident)'s
    /// form, which bytecodegen interns under the source encoding
    /// ([`IdentId::get_id_from_source`]) — so `V\xCF\x80x` of a BINARY
    /// source names a BINARY constant and `m\x87]` of a Windows-31J one
    /// a Windows-31J method, as in CRuby.
    pub(super) fn ident_name(&self, bytes: &[u8]) -> String {
        if self.carry_idents && !bytes.is_ascii() {
            return crate::id_table::carry_source_ident(bytes);
        }
        match std::str::from_utf8(bytes) {
            Ok(s) => s.to_owned(),
            // prism has rejected an identifier that is not UTF-8 in a
            // UTF-8 source, so this is not reached.
            Err(_) => String::from_utf8_lossy(bytes).into_owned(),
        }
    }

    /// [`ident_name`](Self::ident_name) of a prism constant (an
    /// identifier the parser interned).
    pub(super) fn constant_name(&self, id: &ConstantId<'_>) -> Result<String, MonorubyErr> {
        Ok(self.ident_name(id.as_slice()))
    }

    /// A symbol literal the lowerer makes of an identifier
    /// ([`ident_name`](Self::ident_name)'s text): the source bytes of a
    /// carried name, which bytecodegen interns under the source
    /// encoding, as it does a written symbol literal's.
    pub(super) fn ident_symbol(&self, name: String) -> IdentName {
        match crate::id_table::uncarry_source_ident(&name) {
            Some(bytes) if self.carry_idents => IdentName::Bytes(bytes),
            _ => IdentName::Utf8(name),
        }
    }

    ///
    /// A lowerer positioned to continue inside a [`DeferredDef`].
    ///
    /// A method body resolves no local outside itself, so the scope level
    /// and the hidden-local counter are the whole of the enclosing state
    /// it needs: `anon_rest_levels` / `anon_kwrest_levels` can only name
    /// this `def`'s own `*` / `**`, and `scope_wraps` only ever matches a
    /// target *outside* the body, which no reference in it can have.
    ///
    pub(super) fn new_deferred(ctx: &'pr Rc<DeferCtx>, scope_level: u32, pm_temp: usize) -> Self {
        let mut this = Self::new(ctx);
        this.prism_scope_level = scope_level;
        this.pm_temp = pm_temp;
        this
    }

    /// A fresh hidden local name for the pattern-matching desugar.
    pub(super) fn pm_temp_name(&mut self) -> String {
        self.pm_temp += 1;
        format!("%pm{}", self.pm_temp)
    }

    /// Start lowering the body of a frame that owns flip-flop state (see
    /// [`Self::flip_flop_homes`]). Called right after the frame's scope
    /// is entered, so its level is the one a depth-0 local resolves to.
    pub(super) fn push_flip_flop_home(&mut self) {
        self.flip_flop_homes.push(FlipFlopHome {
            level: self.prism_scope_level,
            names: vec![],
        });
    }

    /// Finish the frame [`Self::push_flip_flop_home`] started: prefix
    /// `body` with a void read of each flip-flop state local, so that the
    /// frame owns the slot even when only a nested block's flip-flop
    /// touches it (bytecodegen allocates a slot at the first same-scope
    /// reference, and compiles a block at the point it is reached; see
    /// [`Self::declare_block_locals`]). The read compiles to nothing; the
    /// frame's nil-fill starts every activation with the flip-flop off.
    pub(super) fn pop_flip_flop_home(&mut self, body: Node, loc: Loc) -> Node {
        let home = self.flip_flop_homes.pop().unwrap();
        Self::declare_block_locals(home.names, body, loc)
    }

    /// Enter a prism scope (def/class/block/lambda body): bumps the
    /// scope level and hands out a fresh `LvarCollector`, returning
    /// the outer one for `exit_prism_scope` to restore.
    pub(super) fn enter_prism_scope(&mut self) -> LvarCollector {
        self.prism_scope_level += 1;
        std::mem::take(&mut self.lvars)
    }

    /// Leave a prism scope: restores the outer `LvarCollector` and
    /// returns the scope's own collector (used by block/def lowering
    /// to attach it to the produced `BlockInfo`).
    pub(super) fn exit_prism_scope(&mut self, saved: LvarCollector) -> LvarCollector {
        let leaving = self.prism_scope_level;
        while self.anon_rest_levels.last() == Some(&leaving) {
            self.anon_rest_levels.pop();
        }
        while self.anon_kwrest_levels.last() == Some(&leaving) {
            self.anon_kwrest_levels.pop();
        }
        self.prism_scope_level -= 1;
        std::mem::replace(&mut self.lvars, saved)
    }

    /// Depth of the anonymous `*` / `**` local bound at `binder_level`
    /// as seen from the current scope (0 in the binding scope itself).
    ///
    /// With no binder this parse saw, the use is in an `eval` body
    /// forwarding the frame that called it, and the depth was resolved
    /// when the parse options were built — measured from the eval
    /// body's own top scope, so the scopes entered since have to be
    /// added back. Hardcoding 0 here is what made `eval("foo(*)")`
    /// read the eval body's own absent slot and call `foo` with
    /// nothing.
    pub(super) fn anon_param_depth(&mut self, binder_level: Option<u32>, name: &str) -> usize {
        let depth = match binder_level {
            Some(level) => (self.prism_scope_level - level) as usize,
            None => {
                let outer = if name == ANON_REST_NAME {
                    self.ctx.anon_forwarding.rest
                } else {
                    self.ctx.anon_forwarding.kwrest
                };
                // Still 0 when nothing declared one: prism has already
                // rejected that source, so this is unreachable rather
                // than a fallback worth inventing a depth for.
                outer.map_or(0, |d| self.prism_scope_level as usize + d)
            }
        };
        self.adjust_lvar_depth(depth, name)
    }

    /// Translate a prism-reported local variable depth into a
    /// monoruby-AST depth, adding one hop for every synthesized
    /// closure scope (`scope_wraps`) between the reference and its
    /// target scope. Every crossing is also recorded on the crossed
    /// wraps so `lower_post_execution` can anchor the variable in its
    /// home scope (bytecodegen materializes local slots lazily on
    /// first depth-0 reference, which a variable only ever referenced
    /// from inside the synthesized block would otherwise never get).
    pub(super) fn adjust_lvar_depth(&mut self, depth: usize, name: &str) -> usize {
        if self.scope_wraps.is_empty() {
            return depth;
        }
        let target = self.prism_scope_level - depth as u32;
        let mut hops = 0;
        for wrap in self.scope_wraps.iter_mut() {
            if target <= wrap.level {
                hops += 1;
                if !wrap.escaped.iter().any(|n| n == name) {
                    wrap.escaped.push(name.to_string());
                }
            }
        }
        depth + hops
    }

    /// Build the canonical "prism lowerer hit an unsupported node"
    /// error for a given node-kind tag and source location. Emitted
    /// as a recoverable `SyntaxError` (Prism parsed the file fine,
    /// but the construct is not accepted by this implementation), so
    /// one unsupported construct only fails its own example instead
    /// of aborting the whole process. Carries the lowerer's
    /// `SourceInfoRef` so the host's error formatter can print the
    /// usual `<path>:<line>` prefix and an arrow under the span.
    pub(super) fn unsupported_node(&self, kind: &str, loc: Loc) -> MonorubyErr {
        MonorubyErr::syntax_with_loc(
            format!(
                "prism lowerer hit an unsupported node `{kind}` while parsing {} \
                 — add a handler in monoruby/src/parser/prism_backend.rs",
                self.source_info.path.display(),
            ),
            loc,
            self.source_info.clone(),
        )
    }

    /// Convenience wrapper around `unsupported_node` that takes a
    /// raw Prism node and pulls its `node_kind_name` + location for
    /// you. Use this from the catch-all arms of every
    /// dispatch-style match.
    pub(super) fn unsupported(&self, context: &'static str, node: &prism::Node<'_>) -> MonorubyErr {
        let kind = node_kind_name(node);
        let location = location_to_loc(&node.location());
        self.unsupported_node(&format!("{}:{}", context, kind), location)
    }

    /// Top-level entry: lowers a `ProgramNode` to a `CompStmt`.
    pub(super) fn lower_top(&mut self, node: &prism::Node<'pr>) -> Result<Node, MonorubyErr> {
        match node {
            prism::Node::ProgramNode { .. } => {
                let program: ProgramNode<'_> = node.as_program_node().unwrap();
                self.lower_program(&program)
            }
            other => Err(self.unsupported("top", other)),
        }
    }

    pub(super) fn lower_program(&mut self, node: &ProgramNode<'pr>) -> Result<Node, MonorubyErr> {
        let loc = location_to_loc(&node.location());
        // Pre-populate the local variable table from Prism's per-scope
        // locals list so the resulting AST matches what ruruby-parse
        // would have produced (bytecodegen reads `LvarCollector` to
        // assign register slots before walking the tree).
        self.collect_locals(&node.locals())?;
        self.push_flip_flop_home();
        let result = self.lower_program_body(node, loc);
        let home = self.flip_flop_homes.pop().unwrap();
        let mut stmts = result?;
        // Anchor the state locals, as `pop_flip_flop_home` does.
        let anchors = home
            .names
            .into_iter()
            .map(|name| Node::new_lvar(name, 0, loc));
        stmts.splice(0..0, anchors);
        Ok(Node {
            kind: NodeKind::CompStmt(stmts),
            loc,
        })
    }

    pub(super) fn lower_program_body(
        &mut self,
        node: &ProgramNode<'pr>,
        loc: Loc,
    ) -> Result<Vec<Node>, MonorubyErr> {
        // `BEGIN { ... }` blocks run before the rest of the code
        // unit, in source order: CRuby hoists them to the top of the
        // program, and their bodies share the toplevel scope, so
        // simply lowering the hoisted statements first is enough.
        let body = node.statements();
        let mut stmts = Vec::new();
        for n in body.body().iter() {
            if n.as_pre_execution_node().is_some() {
                stmts.push(self.lower_node(&n)?);
            }
        }
        let mut main_stmts = Vec::new();
        for n in body.body().iter() {
            if n.as_pre_execution_node().is_none() {
                main_stmts.push(self.lower_node(&n)?);
            }
        }
        if let Some(wrap) = self.cli_loop_wrap {
            // `-n` / `-p`: run the (non-BEGIN) program body inside an
            // implicit `while gets ... end` — CRuby wraps at the AST
            // level too, which is why BEGIN blocks still parse and run
            // once, before the loop.
            stmts.push(Self::build_cli_loop(wrap, main_stmts, loc));
        } else {
            stmts.append(&mut main_stmts);
        }
        Ok(stmts)
    }

    /// Build the `-n` / `-p` implicit loop:
    ///
    /// ```text
    /// while gets
    ///   $_ = $_.chomp($/)   # -l
    ///   $F = $_.split       # -a
    ///   <program body>
    ///   print $_            # -p
    /// end
    /// ```
    pub(super) fn build_cli_loop(wrap: crate::parser::CliLoopWrap, body_stmts: Vec<Node>, loc: Loc) -> Node {
        let gvar = |name: &str| Node {
            kind: NodeKind::GlobalVar(name.to_string()),
            loc,
        };
        let assign = |target: Node, value: Node| Node {
            kind: NodeKind::MulAssign(vec![target], vec![value]),
            loc,
        };
        let mut stmts = Vec::new();
        if wrap.chomp {
            let chomp = Node::new_mcall(
                gvar("$_"),
                "chomp".to_string(),
                ArgList::from_args(vec![gvar("$/")]),
                false,
                loc,
            );
            stmts.push(assign(gvar("$_"), chomp));
        }
        if wrap.auto_split {
            let split = Node::new_mcall_noarg(gvar("$_"), "split".to_string(), false, loc);
            stmts.push(assign(gvar("$F"), split));
        }
        stmts.extend(body_stmts);
        if wrap.print_last {
            stmts.push(Node::new_fcall(
                "print".to_string(),
                ArgList::from_args(vec![gvar("$_")]),
                false,
                loc,
            ));
        }
        let cond = Node::new_fcall_noarg("gets".to_string(), false, loc);
        let body = Node {
            kind: NodeKind::CompStmt(stmts),
            loc,
        };
        Node::new_while(cond, body, true, loc)
    }

    pub(super) fn collect_locals(&mut self, locals: &ConstantList<'pr>) -> Result<(), MonorubyErr> {
        for id in locals.iter() {
            let name = self.constant_name(&id)?;
            self.lvars.insert(&name);
        }
        Ok(())
    }

    /// Register block-local shadow variables (`{ |x; a, b| ... }`).
    /// They are fresh locals scoped to the block body, so adding them
    /// to the block's (already fresh) lvar table gives the correct
    /// shadowing behaviour. Returns the names, so the caller can make
    /// the block's frame own their slots up front
    /// ([`Self::declare_block_locals`]).
    pub(super) fn collect_block_local_shadows(
        &mut self,
        locals: &prism::NodeList<'pr>,
    ) -> Result<Vec<String>, MonorubyErr> {
        let mut names = vec![];
        for n in locals.iter() {
            if let Some(blv) = n.as_block_local_variable_node() {
                let name = self.constant_name(&blv.name())?;
                self.lvars.insert(&name);
                names.push(name.to_string());
            }
        }
        Ok(names)
    }

    /// Prefix a block body with a void read of each block-local variable.
    ///
    /// Bytecodegen allocates a local's slot lazily, at the first
    /// reference it compiles, and a nested block is compiled at the point
    /// it is reached. A block-local that the block itself never touches
    /// before a nested block assigns it (`{|;g| [1].each { g = 1 }; g }`)
    /// would therefore have no slot in the outer frame when the nested
    /// block resolves `g`. A read in void context compiles to no
    /// instruction but claims the slot, and the frame's nil-fill gives
    /// the variable its initial `nil`.
    pub(super) fn declare_block_locals(names: Vec<String>, body: Node, loc: Loc) -> Node {
        if names.is_empty() {
            return body;
        }
        let mut stmts: Vec<Node> = names
            .into_iter()
            .map(|name| Node {
                kind: NodeKind::LocalVar(0, name),
                loc,
            })
            .collect();
        stmts.push(body);
        Node {
            kind: NodeKind::CompStmt(stmts),
            loc,
        }
    }

    pub(super) fn lower_statements_into_vec(
        &mut self,
        node: &StatementsNode<'pr>,
    ) -> Result<Vec<Node>, MonorubyErr> {
        node.body().iter().map(|n| self.lower_node(&n)).collect()
    }
}
