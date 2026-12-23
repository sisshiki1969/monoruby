//!
//! Definitions: classes, modules, methods, blocks, lambdas and their
//! parameters.
//!

use super::*;

impl<'pr> Lowerer<'pr> {
    /// Lower a `StatementsNode`-shaped body to ruruby-parse's compact
    /// shape:
    ///
    ///   - empty body  -> `CompStmt([])`
    ///   - 1 statement -> bare expression (NO `CompStmt` wrapper)
    ///   - N>=2        -> `CompStmt([s1, s2, ...])`
    ///
    /// Plain `lower_node(StatementsNode)` always wraps in `CompStmt`,
    /// which (a) throws off class-body register arithmetic in
    /// bytecodegen and (b) hides the inner kind from
    /// `bytecodegen::hint()`, suppressing trivial-method
    /// `ConstReturn` annotation. Both class-body and method-body
    /// lowering route through here so the shape stays uniform with
    /// ruruby-parse.
    pub(super) fn lower_compact_body(
        &mut self,
        body: Option<prism::Node<'pr>>,
        fallback_loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        match body {
            Some(b) => match b {
                prism::Node::StatementsNode { .. } => {
                    let stmts_node = b.as_statements_node().unwrap();
                    let stmts_loc = location_to_loc(&stmts_node.location());
                    let mut stmts = self.lower_statements_into_vec(&stmts_node)?;
                    Ok(match stmts.len() {
                        0 => Node {
                            kind: NodeKind::CompStmt(vec![]),
                            loc: stmts_loc,
                        },
                        1 => stmts.pop().unwrap(),
                        _ => Node {
                            kind: NodeKind::CompStmt(stmts),
                            loc: stmts_loc,
                        },
                    })
                }
                _ => self.lower_node(&b),
            },
            None => Ok(Node {
                kind: NodeKind::CompStmt(vec![]),
                loc: fallback_loc,
            }),
        }
    }

    /// Lower the body of a class / module / class-shovel definition,
    /// returning a fully-built `BlockInfo` with the body wrapped in
    /// the implicit `Begin { rescue: [], else_: None, ensure: None }`
    /// envelope ruruby-parse produces.
    pub(super) fn lower_class_body(
        &mut self,
        body: Option<prism::Node<'pr>>,
        loc: Loc,
    ) -> Result<BlockInfo, MonorubyErr> {
        let saved = self.enter_prism_scope();
        let home_depth = self.flip_flop_homes.len();
        self.push_flip_flop_home();
        let body_res = self
            .lower_compact_body(body, loc)
            .map(|body| self.pop_flip_flop_home(body, loc));
        // Popped on success only.
        self.flip_flop_homes.truncate(home_depth);
        match body_res {
            Ok(body_inner) => {
                let body = Node {
                    kind: NodeKind::Begin {
                        body: Box::new(body_inner),
                        rescue: vec![],
                        else_: None,
                        ensure: None,
                    },
                    loc,
                };
                let class_lvars = self.exit_prism_scope(saved);
                Ok(BlockInfo {
                    params: vec![],
                    body: Box::new(body),
                    lvar: class_lvars,
                    loc,
                    is_lambda: false,
                    delegator: false,
                })
            }
            Err(e) => {
                self.exit_prism_scope(saved);
                Err(e)
            }
        }
    }

    pub(super) fn lower_class(&mut self, node: &ClassNode<'pr>) -> Result<Node, MonorubyErr> {
        let loc = location_to_loc(&node.location());
        let (base, name) = self.split_class_path(&node.constant_path())?;
        let superclass = match node.superclass() {
            Some(s) => Some(Box::new(self.lower_node(&s)?)),
            None => None,
        };
        // The class body's `locals` list lives on the ClassNode itself
        // (Prism scopes it to the class definition). Seed the lowerer
        // with those before lowering the body.
        let saved = self.enter_prism_scope();
        if let Err(e) = self.collect_locals(&node.locals()) {
            self.exit_prism_scope(saved);
            return Err(e);
        }
        let info_res = self.lower_class_body(node.body(), loc);
        // `lower_class_body` already swapped lvars back — restore the
        // outer scope from `saved` here regardless of outcome.
        self.exit_prism_scope(saved);
        let info = info_res?;
        Ok(Node {
            kind: NodeKind::ClassDef {
                base,
                name,
                superclass,
                info: Box::new(info),
                is_module: false,
            },
            loc,
        })
    }

    pub(super) fn lower_module(&mut self, node: &ModuleNode<'pr>) -> Result<Node, MonorubyErr> {
        let loc = location_to_loc(&node.location());
        let (base, name) = self.split_class_path(&node.constant_path())?;
        let saved = self.enter_prism_scope();
        if let Err(e) = self.collect_locals(&node.locals()) {
            self.exit_prism_scope(saved);
            return Err(e);
        }
        let info_res = self.lower_class_body(node.body(), loc);
        self.exit_prism_scope(saved);
        let info = info_res?;
        Ok(Node {
            kind: NodeKind::ClassDef {
                base,
                name,
                superclass: None,
                info: Box::new(info),
                is_module: true,
            },
            loc,
        })
    }

    /// Splits the class/module's `constant_path` into ruruby's
    /// `(base: Option<Box<Node>>, name: String)` form.
    /// `class A; end` => `(None, "A")`. `class M::N::A; end` =>
    /// `(Some(Const{prefix:["M"], name:"N"}), "A")`.
    pub(super) fn split_class_path(
        &mut self,
        path: &prism::Node<'pr>,
    ) -> Result<(Option<Box<Node>>, String), MonorubyErr> {
        match path {
            prism::Node::ConstantReadNode { .. } => {
                let n = path.as_constant_read_node().unwrap();
                Ok((None, self.constant_name(&n.name())?))
            }
            prism::Node::ConstantPathNode { .. } => {
                let n = path.as_constant_path_node().unwrap();
                let name = match n.name() {
                    Some(id) => self.constant_name(&id)?,
                    None => {
                        return Err(self.unsupported_node(
                            "class path missing name",
                            location_to_loc(&path.location()),
                        ));
                    }
                };
                let base = match n.parent() {
                    Some(parent) => {
                        // `class A::B::C` — pure constant chain, hand
                        // off to the const-chain flattener. For
                        // dynamic prefixes (`class expr::C`,
                        // including `class parent::C` where `parent`
                        // is a local variable, or `class self::C`),
                        // fall back to a regular value lowering;
                        // bytecodegen accepts any expression as the
                        // class's base scope.
                        let parent_loc = location_to_loc(&parent.location());
                        match self.collect_const_chain(&parent)? {
                            Some(chain) => Some(Box::new(Node {
                                kind: NodeKind::Const(Box::new(ConstInfo {
                                    toplevel: chain.toplevel,
                                    parent: chain.parent,
                                    prefix: chain.prefix,
                                    name: chain.name,
                                })),
                                loc: parent_loc,
                            })),
                            None => Some(Box::new(self.lower_node(&parent)?)),
                        }
                    }
                    // `class ::Foo; end`: the leading `::` binds `Foo` at
                    // the top level (on Object) regardless of the enclosing
                    // lexical scope, so give it an explicit `Object` base.
                    // Without this, `module M; class ::Foo; end; end` would
                    // wrongly create `M::Foo`.
                    None => {
                        let path_loc = location_to_loc(&path.location());
                        Some(Box::new(Node {
                            kind: NodeKind::Const(Box::new(ConstInfo {
                                toplevel: true,
                                parent: None,
                                prefix: vec![],
                                name: "Object".to_string(),
                            })),
                            loc: path_loc,
                        }))
                    }
                };
                Ok((base, name))
            }
            other => Err(self.unsupported("class path", other)),
        }
    }

    /// Lowers a top-level `def name(params) ... end` into ruruby's
    /// `MethodDef(name, BlockInfo)` shape. The method body is wrapped
    /// in an implicit `Begin { rescue: [], else_: None, ensure: None }`
    /// to mirror what ruruby-parse produces — bytecodegen relies on
    /// every method body being a `Begin` so `return` / `rescue` /
    /// `ensure` see a uniform structure.
    pub(super) fn lower_def(&mut self, node: &DefNode<'pr>) -> Result<Node, MonorubyErr> {
        let loc = location_to_loc(&node.location());
        let name = self.constant_name(&node.name())?;

        // `def self.foo`, `def obj.foo` — Prism puts the receiver in
        // `node.receiver()`. It is evaluated in the *enclosing* scope
        // (`def obj.foo` reads the local `obj`), so unlike the body it is
        // lowered here whatever the mode.
        let singleton_receiver = match node.receiver() {
            Some(recv) => Some(self.lower_node(&recv)?),
            None => None,
        };

        let pm_temp = self.pm_temp;
        if !self.defer_bodies {
            // `-c` consumes the tree and never compiles, so nothing would
            // ever lower this body and an `unsupported_node` in it would
            // go unreported. Lower it here for the error and drop it.
            self.lower_def_body(node)?;
        }

        // Hand the parameters and the body to bytecodegen as prism's own
        // node, so the file's `def`s don't all sit in memory as monoruby
        // AST at once. See `crate::ast::deferred`.
        //
        // SAFETY: `node` is part of the tree this lowerer is walking,
        // which is `self.ctx.tree`.
        let body = Box::new(unsafe {
            DeferredDef::new(self.ctx.clone(), node, self.prism_scope_level, pm_temp)
        });
        let kind = match singleton_receiver {
            Some(recv) => NodeKind::SingletonMethodDef(Box::new(recv), name, body),
            None => NodeKind::MethodDef(name, body),
        };
        Ok(Node { kind, loc })
    }

    ///
    /// Lower a `def`'s parameters and body into the [`BlockInfo`] that
    /// `Store::handle_args` consumes.
    ///
    /// Called either from [`Self::lower_def`] (eager mode) or, for a
    /// [`DeferredDef`], from bytecodegen by way of
    /// [`super::lower_deferred_def`].
    ///
    pub(in crate::parser::prism_backend) fn lower_def_body(&mut self, node: &DefNode<'pr>) -> Result<BlockInfo, MonorubyErr> {
        self.lower_def_inner(node, true)
    }

    /// [`Self::lower_def_body`] without the body: the parameters only,
    /// over an empty body. What a method compiled on its first call
    /// (`ISeqInfo::lazy`) needs when it is defined — its arity, its
    /// `parameters` and the slots the caller binds the arguments to.
    pub(in crate::parser::prism_backend) fn lower_def_params(
        &mut self,
        node: &DefNode<'pr>,
    ) -> Result<BlockInfo, MonorubyErr> {
        self.lower_def_inner(node, false)
    }

    fn lower_def_inner(
        &mut self,
        node: &DefNode<'pr>,
        with_body: bool,
    ) -> Result<BlockInfo, MonorubyErr> {
        let loc = location_to_loc(&node.location());
        // `def f(*a, **k, &b) = g(*a, **k, &b)`: compiled as `def f(...) =
        // g(...)` is. Decided from the parameters and the body alike, so
        // a method defined from its parameters alone gets the same answer.
        let delegator = match super::super::delegator::sites(node) {
            Some(sites) => {
                self.delegate_sites.extend(sites);
                true
            }
            None => false,
        };
        let saved = self.enter_prism_scope();
        let home_depth = self.flip_flop_homes.len();
        self.push_flip_flop_home();
        let result =
            (|this: &mut Self| -> Result<(Vec<crate::ast::FormalParam>, Node), MonorubyErr> {
                // Parameters first so the LvarCollector's special
                // fields (kw / kwrest / block / forwarding_param) get
                // populated through the proper insert helpers; then
                // sweep the rest of `node.locals()` to add body-only
                // locals. `insert` is idempotent, so previously-seen
                // names from the param pass are no-ops.
                let params = match node.parameters() {
                    Some(p) => this.lower_parameters(&p)?,
                    None => Vec::new(),
                };
                this.collect_locals(&node.locals())?;
                // Match ruruby-parse's method-body shape (also assumed by
                // bytecodegen's `hint()`): a single-statement body is the
                // bare expression, not a `CompStmt([expr])`. Plain
                // `lower_node(StatementsNode)` always wraps in CompStmt,
                // which makes `def foo; false; end` fall through `hint()`
                // and miss the `ConstReturn(false)` annotation; without
                // it the JIT can't fold trivial helpers like the default
                // `Object#respond_to_missing?`.
                let body_inner = if with_body {
                    this.lower_compact_body(node.body(), loc)?
                } else {
                    Node {
                        kind: NodeKind::CompStmt(vec![]),
                        loc,
                    }
                };
                let body_inner = this.pop_flip_flop_home(body_inner, loc);
                let body = Node {
                    kind: NodeKind::Begin {
                        body: Box::new(body_inner),
                        rescue: vec![],
                        else_: None,
                        ensure: None,
                    },
                    loc,
                };
                Ok((params, body))
            })(self);
        // Popped by the closure on success only.
        self.flip_flop_homes.truncate(home_depth);

        match result {
            Ok((params, body)) => {
                let method_lvars = self.exit_prism_scope(saved);
                Ok(BlockInfo {
                    params,
                    body: Box::new(body),
                    lvar: method_lvars,
                    loc,
                    is_lambda: false,
                    delegator,
                })
            }
            Err(e) => {
                self.exit_prism_scope(saved);
                Err(e)
            }
        }
    }

    /// Lowers `BlockNode` (the literal `{ ... }` / `do ... end` attached
    /// to a method call) into the `Lambda(BlockInfo)` shape ruruby uses
    /// for `arglist.block`.
    /// `-> (params) { body }` standalone lambda literal. Has the same
    /// scope shape as a `BlockNode`, just produced without an outer
    /// CallNode. Lowers to `Lambda(BlockInfo)` — bytecodegen treats
    /// the same Lambda node as either a method-call block or a free
    /// proc depending on how it's used.
    pub(super) fn lower_lambda(&mut self, node: &LambdaNode<'pr>) -> Result<Node, MonorubyErr> {
        let loc = location_to_loc(&node.location());
        let saved = self.enter_prism_scope();
        let result =
            (|this: &mut Self| -> Result<(Vec<crate::ast::FormalParam>, Node), MonorubyErr> {
                let mut block_locals = vec![];
                let params = match node.parameters() {
                    None => Vec::new(),
                    Some(p) => match p {
                        prism::Node::BlockParametersNode { .. } => {
                            let bp = p.as_block_parameters_node().unwrap();
                            let params = match bp.parameters() {
                                Some(pn) => this.lower_parameters(&pn)?,
                                None => Vec::new(),
                            };
                            block_locals = this.collect_block_local_shadows(&bp.locals())?;
                            params
                        }
                        // `->(a, b) { ... }` with full ParametersNode
                        // (no BlockParametersNode wrapper) is allowed
                        // in Prism for `->(...)` form; handle it the
                        // same way.
                        prism::Node::ParametersNode { .. } => {
                            let pn = p.as_parameters_node().unwrap();
                            this.lower_parameters(&pn)?
                        }
                        prism::Node::ItParametersNode { .. } => {
                            // Ruby 3.4 `it` in a `-> { it }` lambda —
                            // same single-anonymous-param shape as the
                            // block-form `ItParametersNode` arm.
                            let ip = p.as_it_parameters_node().unwrap();
                            let ip_loc = location_to_loc(&ip.location());
                            this.lvars.insert("it");
                            vec![crate::ast::FormalParam {
                                kind: ParamKind::ItParam,
                                loc: ip_loc,
                            }]
                        }
                        prism::Node::NumberedParametersNode { .. } => {
                            // `-> { _1 + _2 }` — numbered params in a
                            // lambda behave exactly like in a block; mirror
                            // the block-form arm.
                            let np = p.as_numbered_parameters_node().unwrap();
                            let max = np.maximum() as usize;
                            let np_loc = location_to_loc(&np.location());
                            let mut out = Vec::with_capacity(max);
                            for i in 1..=max {
                                let name = format!("_{i}");
                                this.lvars.insert(&name);
                                out.push(crate::ast::FormalParam {
                                    kind: ParamKind::Param(name),
                                    loc: np_loc,
                                });
                            }
                            if max > 0 {
                                this.lvars.numbered_param = Some(np_loc);
                                this.lvars.numbered_param_max = max as u8;
                            }
                            out
                        }
                        other => return Err(this.unsupported("lambda parameters", &other)),
                    },
                };
                this.collect_locals(&node.locals())?;
                let body = match node.body() {
                    Some(b) => this.lower_node(&b)?,
                    None => Node {
                        kind: NodeKind::Nil,
                        loc,
                    },
                };
                Ok((params, Self::declare_block_locals(block_locals, body, loc)))
            })(self);

        match result {
            Ok((params, body)) => {
                let lambda_lvars = self.exit_prism_scope(saved);
                Ok(Node {
                    kind: NodeKind::Lambda(Box::new(BlockInfo {
                        params,
                        body: Box::new(body),
                        lvar: lambda_lvars,
                        loc,
                        is_lambda: true,
                        delegator: false,
                    })),
                    loc,
                })
            }
            Err(e) => {
                self.exit_prism_scope(saved);
                Err(e)
            }
        }
    }

    pub(super) fn lower_block(&mut self, node: &BlockNode<'pr>) -> Result<Node, MonorubyErr> {
        let loc = location_to_loc(&node.location());
        // Block scope owns its own LvarCollector. Save the outer one
        // and install a fresh table for the block body. The body
        // lowering is wrapped so an error inside it doesn't leak the
        // partially-built block scope into the outer lowerer.
        let saved = self.enter_prism_scope();
        let result =
            (|this: &mut Self| -> Result<(Vec<crate::ast::FormalParam>, Node), MonorubyErr> {
                // Parameters first (see comment on the def-node lowerer for
                // why), then top up the rest from `node.locals()`.
                let mut block_locals = vec![];
                let params = match node.parameters() {
                    None => Vec::new(),
                    Some(p) => match p {
                        prism::Node::BlockParametersNode { .. } => {
                            let bp = p.as_block_parameters_node().unwrap();
                            let params = match bp.parameters() {
                                Some(pn) => this.lower_parameters(&pn)?,
                                None => Vec::new(),
                            };
                            block_locals = this.collect_block_local_shadows(&bp.locals())?;
                            params
                        }
                        prism::Node::NumberedParametersNode { .. } => {
                            // `_1`, `_2`, … — Prism reports the max
                            // index actually referenced (`.maximum()`)
                            // and we synthesize one `Param("_N")` per
                            // index. ruruby tracks the same shape plus
                            // a `numbered_param: Some(loc)` flag on
                            // `LvarCollector`; we mirror that flag too
                            // so bytecodegen's `_1`-vs-explicit-block-arg
                            // checks behave identically.
                            let np = p.as_numbered_parameters_node().unwrap();
                            let max = np.maximum() as usize;
                            let np_loc = location_to_loc(&np.location());
                            let mut out = Vec::with_capacity(max);
                            for i in 1..=max {
                                let name = format!("_{i}");
                                this.lvars.insert(&name);
                                out.push(crate::ast::FormalParam {
                                    kind: ParamKind::Param(name),
                                    loc: np_loc,
                                });
                            }
                            if max > 0 {
                                this.lvars.numbered_param = Some(np_loc);
                                this.lvars.numbered_param_max = max as u8;
                            }
                            out
                        }
                        prism::Node::ItParametersNode { .. } => {
                            // Ruby 3.4 `it`: an anonymous single block
                            // parameter. Prism emits `ItParametersNode`
                            // on the block and every reference as an
                            // `ItLocalVariableReadNode`. It behaves
                            // exactly like an explicit `|it|` (one
                            // required param, no auto-splat), so we
                            // synthesize a single `Param("it")` and
                            // bind the local; the read side lowers to
                            // `LocalVar(0, "it")`.
                            let ip = p.as_it_parameters_node().unwrap();
                            let ip_loc = location_to_loc(&ip.location());
                            this.lvars.insert("it");
                            vec![crate::ast::FormalParam {
                                kind: ParamKind::ItParam,
                                loc: ip_loc,
                            }]
                        }
                        other => return Err(this.unsupported("block parameters", &other)),
                    },
                };
                this.collect_locals(&node.locals())?;
                let body = match node.body() {
                    Some(b) => this.lower_node(&b)?,
                    None => Node {
                        kind: NodeKind::Nil,
                        loc,
                    },
                };
                Ok((params, Self::declare_block_locals(block_locals, body, loc)))
            })(self);

        match result {
            Ok((params, body)) => {
                let block_lvars = self.exit_prism_scope(saved);
                Ok(Node {
                    kind: NodeKind::Lambda(Box::new(BlockInfo {
                        params,
                        body: Box::new(body),
                        lvar: block_lvars,
                        loc,
                        is_lambda: false,
                        delegator: false,
                    })),
                    loc,
                })
            }
            Err(e) => {
                self.exit_prism_scope(saved);
                Err(e)
            }
        }
    }

    /// Recursively lowers a destructuring block/lambda parameter
    /// (`MultiTargetNode`) into a `Vec<DestructEntry>`. Leaves are
    /// `RequiredParameterNode` (`Param`), the optional `rest` is a
    /// `SplatNode` (`Rest`, named or anonymous), and nested groups are
    /// `MultiTargetNode` (`Nested`). Entries are emitted in source
    /// order: `lefts`, then `rest`, then `rights`.
    pub(super) fn lower_destruct_el(
        &mut self,
        entries: &mut Vec<DestructEntry>,
        el: &prism::Node<'pr>,
    ) -> Result<(), MonorubyErr> {
        // `|(a, (b, (c, …)))|` nests without passing through `lower_node`.
        crate::machine_stack::check()?;
        match el {
            prism::Node::RequiredParameterNode { .. } => {
                let inner = el.as_required_parameter_node().unwrap();
                let name = self.constant_name(&inner.name())?;
                self.lvars.insert(&name);
                entries.push(DestructEntry::Param(name, location_to_loc(&inner.location())));
            }
            prism::Node::MultiTargetNode { .. } => {
                let nested = el.as_multi_target_node().unwrap();
                let nested_loc = location_to_loc(&el.location());
                let sub = self.lower_destruct(&nested)?;
                entries.push(DestructEntry::Nested(sub, nested_loc));
            }
            other => {
                return Err(self.unsupported("destructure param leaf", other));
            }
        }
        Ok(())
    }

    pub(super) fn lower_destruct(
        &mut self,
        mt: &prism::MultiTargetNode<'pr>,
    ) -> Result<Vec<DestructEntry>, MonorubyErr> {
        let mut entries: Vec<DestructEntry> = Vec::new();
        for el in mt.lefts().iter() {
            self.lower_destruct_el(&mut entries, &el)?;
        }
        if let Some(rest) = mt.rest() {
            match rest {
                prism::Node::SplatNode { .. } => {
                    let inner = rest.as_splat_node().unwrap();
                    let rest_loc = location_to_loc(&inner.location());
                    let name = match inner.expression() {
                        Some(e) => match e {
                            prism::Node::RequiredParameterNode { .. } => {
                                let rp = e.as_required_parameter_node().unwrap();
                                let name = self.constant_name(&rp.name())?;
                                self.lvars.insert(&name);
                                Some(name)
                            }
                            other => {
                                return Err(self.unsupported("destructure splat target", &other));
                            }
                        },
                        None => None,
                    };
                    entries.push(DestructEntry::Rest(name, rest_loc));
                }
                other => return Err(self.unsupported("destructure rest", &other)),
            }
        }
        for el in mt.rights().iter() {
            self.lower_destruct_el(&mut entries, &el)?;
        }
        Ok(entries)
    }

    /// Lowers a `ParametersNode` (the typed parameter cluster shared by
    /// method definitions and block parameters) into ruruby's flat
    /// `Vec<FormalParam>` AND threads each parameter into the current
    /// `LvarCollector` using the same special-field rules ruruby's
    /// parser applies (`kw.push` for keyword params,
    /// `insert_kwrest_param` for `**kw`, `insert_block_param` for
    /// `&blk`, `insert_delegate_param` for `...`). Callers must
    /// invoke this BEFORE seeding the rest of `node.locals()` so that
    /// the table order matches ruruby's.
    pub(super) fn lower_parameters(
        &mut self,
        params: &ParametersNode<'pr>,
    ) -> Result<Vec<crate::ast::FormalParam>, MonorubyErr> {
        let mut out: Vec<crate::ast::FormalParam> = Vec::new();

        // Required positional: `def f(a, b)` -> Param("a"), Param("b")
        for n in params.requireds().iter() {
            match n {
                prism::Node::RequiredParameterNode { .. } => {
                    let inner = n.as_required_parameter_node().unwrap();
                    let name = self.constant_name(&inner.name())?;
                    self.lvars.insert(&name);
                    out.push(crate::ast::FormalParam {
                        kind: ParamKind::Param(name),
                        loc: location_to_loc(&inner.location()),
                    });
                }
                // `|(a, *b, (c, d))|` block-destructure: Prism wraps it
                // in a `MultiTargetNode` whose `lefts`/`rest`/`rights`
                // lists hold the individual leaves (`RequiredParameterNode`),
                // an optional splat (`SplatNode`), and nested destructures
                // (`MultiTargetNode`). We lower this recursively into a
                // `Vec<DestructEntry>` supporting splat + nesting.
                prism::Node::MultiTargetNode { .. } => {
                    let mt = n.as_multi_target_node().unwrap();
                    let mt_loc = location_to_loc(&n.location());
                    let entries = self.lower_destruct(&mt)?;
                    if entries.is_empty() {
                        return Err(self.unsupported_node("empty destructure param", mt_loc));
                    }
                    out.push(crate::ast::FormalParam {
                        kind: ParamKind::Destruct(entries),
                        loc: mt_loc,
                    });
                }
                other => return Err(self.unsupported("required param", &other)),
            }
        }

        // Optional: `b = expr` -> Optional("b", default)
        for n in params.optionals().iter() {
            match n {
                prism::Node::OptionalParameterNode { .. } => {
                    let inner = n.as_optional_parameter_node().unwrap();
                    let name = self.constant_name(&inner.name())?;
                    self.lvars.insert(&name);
                    let default = self.lower_node(&inner.value())?;
                    out.push(crate::ast::FormalParam {
                        kind: ParamKind::Optional(name, Box::new(default)),
                        loc: location_to_loc(&inner.location()),
                    });
                }
                other => return Err(self.unsupported("optional param", &other)),
            }
        }

        // Rest: `*rest` or `*` (anonymous)
        if let Some(rest) = params.rest() {
            match rest {
                prism::Node::RestParameterNode { .. } => {
                    let inner = rest.as_rest_parameter_node().unwrap();
                    let name = match inner.name() {
                        Some(id) => Some(self.constant_name(&id)?),
                        // Anonymous `*`: bind a reserved, unspellable local
                        // so `foo(*)` forwarding can splat it.
                        None => {
                            self.anon_rest_levels.push(self.prism_scope_level);
                            Some(ANON_REST_NAME.to_owned())
                        }
                    };
                    if let Some(n) = &name {
                        self.lvars.insert(n);
                    }
                    out.push(crate::ast::FormalParam {
                        kind: ParamKind::Rest(name),
                        loc: location_to_loc(&inner.location()),
                    });
                }
                prism::Node::ImplicitRestNode { .. } => {
                    // `|a,|` — trailing comma in block params. Acts
                    // like an anonymous rest *only* under block
                    // dispatch (extras absorbed, single Array
                    // auto-splat fires); under method-style dispatch
                    // (`define_method`) it's invisible — `arity` is
                    // unchanged and extras raise `ArgumentError`.
                    // `ParamKind::ImplicitRest` carries that two-faced
                    // semantic; it lowers to a `rest`-slot in
                    // `ParamsInfo` with `rest_is_implicit = true`.
                    out.push(crate::ast::FormalParam {
                        kind: ParamKind::ImplicitRest,
                        loc: location_to_loc(&rest.location()),
                    });
                }
                other => return Err(self.unsupported("rest param", &other)),
            }
        }

        // Post (after `*rest`): `def f(*rest, c, d)` -> Post("c"), Post("d")
        for n in params.posts().iter() {
            match n {
                prism::Node::RequiredParameterNode { .. } => {
                    let inner = n.as_required_parameter_node().unwrap();
                    let name = self.constant_name(&inner.name())?;
                    self.lvars.insert(&name);
                    out.push(crate::ast::FormalParam {
                        kind: ParamKind::Post(Some(name)),
                        loc: location_to_loc(&inner.location()),
                    });
                }
                // `|*c, (*d, e)|` — a destructure in post position.
                prism::Node::MultiTargetNode { .. } => {
                    let mt = n.as_multi_target_node().unwrap();
                    let mt_loc = location_to_loc(&n.location());
                    let entries = self.lower_destruct(&mt)?;
                    if entries.is_empty() {
                        return Err(self.unsupported_node("empty destructure param", mt_loc));
                    }
                    out.push(crate::ast::FormalParam {
                        kind: ParamKind::PostDestruct(entries),
                        loc: mt_loc,
                    });
                }
                other => return Err(self.unsupported("post param", &other)),
            }
        }

        // Keywords (required and optional, intermingled in source order)
        for n in params.keywords().iter() {
            match n {
                prism::Node::RequiredKeywordParameterNode { .. } => {
                    let inner = n.as_required_keyword_parameter_node().unwrap();
                    let name = self.constant_name(&inner.name())?;
                    let lid = self.lvars.insert(&name);
                    self.lvars.kw.push(lid);
                    out.push(crate::ast::FormalParam {
                        kind: ParamKind::Keyword(name, None),
                        loc: location_to_loc(&inner.location()),
                    });
                }
                prism::Node::OptionalKeywordParameterNode { .. } => {
                    let inner = n.as_optional_keyword_parameter_node().unwrap();
                    let name = self.constant_name(&inner.name())?;
                    let lid = self.lvars.insert(&name);
                    self.lvars.kw.push(lid);
                    let default = self.lower_node(&inner.value())?;
                    out.push(crate::ast::FormalParam {
                        kind: ParamKind::Keyword(name, Some(Box::new(default))),
                        loc: location_to_loc(&inner.location()),
                    });
                }
                other => return Err(self.unsupported("keyword param", &other)),
            }
        }

        // Keyword rest (`**kw` / `**` / `...` forwarding lands here too)
        if let Some(kr) = params.keyword_rest() {
            match kr {
                prism::Node::KeywordRestParameterNode { .. } => {
                    let inner = kr.as_keyword_rest_parameter_node().unwrap();
                    let loc = location_to_loc(&inner.location());
                    let name_opt = match inner.name() {
                        Some(id) => Some(self.constant_name(&id)?),
                        // Anonymous `**`: bind a reserved, unspellable local
                        // so `foo(**)` forwarding can splat it.
                        None => {
                            self.anon_kwrest_levels.push(self.prism_scope_level);
                            Some(ANON_KWREST_NAME.to_owned())
                        }
                    };
                    if let Some(n) = &name_opt {
                        self.lvars.insert_kwrest_param(n.clone());
                    }
                    out.push(crate::ast::FormalParam {
                        kind: ParamKind::KWRest(name_opt),
                        loc,
                    });
                }
                prism::Node::ForwardingParameterNode { .. } => {
                    let loc = location_to_loc(&kr.location());
                    self.lvars.insert_delegate_param();
                    out.push(crate::ast::FormalParam {
                        kind: ParamKind::Forwarding,
                        loc,
                    });
                }
                prism::Node::NoKeywordsParameterNode { .. } => {
                    // `**nil` — explicitly declines kwargs. ruruby
                    // models it as a kwrest param literally named
                    // "nil" (`KWRest(Some("nil"))` + an `lvars`
                    // entry); bytecodegen reads that shape and
                    // emits the "kwargs forbidden" runtime check.
                    // No safer name is available without ruruby
                    // AST extensions, so we replicate that exact
                    // shape.
                    let loc = location_to_loc(&kr.location());
                    self.lvars.insert_kwrest_param("nil".to_owned());
                    out.push(crate::ast::FormalParam {
                        kind: ParamKind::KWRest(Some("nil".to_owned())),
                        loc,
                    });
                }
                other => return Err(self.unsupported("keyword rest param", &other)),
            }
        }

        // Block param (`&blk` / `&`)
        // prism >= 2.0: `block` is a `BlockParameterNode` or (Ruby 4.1's
        // `&nil`) a `NoBlockParameterNode`, which 4.0 syntax rejects.
        if let Some(bp) = params.block().and_then(|n| n.as_block_parameter_node()) {
            let loc = location_to_loc(&bp.location());
            let name = match bp.name() {
                Some(id) => Some(self.constant_name(&id)?),
                None => None,
            };
            if let Some(n) = &name {
                self.lvars.insert_block_param(n.clone());
            }
            out.push(crate::ast::FormalParam {
                kind: ParamKind::Block(name),
                loc,
            });
        }

        Ok(out)
    }
}
