//!
//! The arms of [`Lowerer::lower_node`] that are more than a call, one
//! function each.
//!
//! They are kept out of line on purpose. `lower_node` is what every
//! level of nesting in the source goes through, and as arms of its one
//! `match` their temporaries each had a slot of their own in its frame:
//! 24 KiB per activation in a release build, so that source nested 40
//! levels deep overflowed a fiber's stack and 300 levels the main
//! thread's (#2741).
//!

use super::*;

impl<'pr> Lowerer<'pr> {
    #[inline(never)]
    pub(super) fn lower_statements_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let inner: StatementsNode<'_> = node.as_statements_node().unwrap();
            Node {
                kind: NodeKind::CompStmt(self.lower_statements_into_vec(&inner)?),
                loc,
            }
        })
    }

    #[inline(never)]
    pub(super) fn lower_it_local_variable_read_node(
        &mut self,
        node: &prism::Node<'pr>,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            // Ruby 3.4 `it` reference. Bound by the enclosing
            // block's synthesized `Param("it")` (see the
            // `ItParametersNode` arm), always at depth 0.
            let n = node.as_it_local_variable_read_node().unwrap();
            Node {
                kind: NodeKind::LocalVar(0, "it".to_string()),
                loc: location_to_loc(&n.location()),
            }
        })
    }

    #[inline(never)]
    pub(super) fn lower_parentheses_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let inner = node.as_parentheses_node().unwrap();
            match inner.body() {
                Some(body) => self.lower_node(&body)?,
                None => Node {
                    kind: NodeKind::Nil,
                    loc,
                },
            }
        })
    }

    #[inline(never)]
    pub(super) fn lower_splat_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let inner = node.as_splat_node().unwrap();
            let expr = match inner.expression() {
                Some(e) => self.lower_node(&e)?,
                // Anonymous `*` (forwarding `foo(*)`): splat the reserved
                // anonymous-rest local bound by the enclosing `def m(*)`,
                // however many blocks / lambdas down the use sits.
                None => {
                    let binder = self.anon_rest_levels.last().copied();
                    let depth = self.anon_param_depth(binder, ANON_REST_NAME);
                    Node {
                        kind: NodeKind::LocalVar(depth, ANON_REST_NAME.to_owned()),
                        loc,
                    }
                }
            };
            Node {
                kind: NodeKind::Splat(Box::new(expr)),
                loc,
            }
        })
    }

    #[inline(never)]
    pub(super) fn lower_singleton_class_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_singleton_class_node().unwrap();
            let singleton = self.lower_node(&n.expression())?;
            let saved = self.enter_prism_scope();
            if let Err(e) = self.collect_locals(&n.locals()) {
                self.exit_prism_scope(saved);
                return Err(e);
            }
            let info_res = self.lower_class_body(n.body(), loc);
            self.exit_prism_scope(saved);
            let info = info_res?;
            Node {
                kind: NodeKind::SingletonClassDef {
                    singleton: Box::new(singleton),
                    info: Box::new(info),
                },
                loc,
            }
        })
    }

    #[inline(never)]
    pub(super) fn lower_x_string_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            // `` `cmd` `` — ruruby wraps the static string in
            // `Command(...)`. The wrapped node is whichever
            // string shape ruruby would have produced for the
            // body, here a plain `NodeKind::String`.
            let n = node.as_x_string_node().unwrap();
            let body_loc = location_to_loc(&n.content_loc());
            let bytes = n.unescaped();
            let body_kind = match std::str::from_utf8(bytes) {
                Ok(s) => NodeKind::String(s.to_owned()),
                Err(_) => NodeKind::Bytes(bytes.to_vec()),
            };
            let body = Node {
                kind: body_kind,
                loc: body_loc,
            };
            Node {
                kind: NodeKind::Command(Box::new(body)),
                loc,
            }
        })
    }

    #[inline(never)]
    pub(super) fn lower_interpolated_x_string_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            // `` `echo #{x}` `` — same `Command(...)` wrapper as
            // the static form, but the inner node is an
            // `InterpolatedString`.
            let n = node.as_interpolated_x_string_node().unwrap();
            let parts = self.lower_interp_parts(n.parts())?;
            let inner = Node {
                kind: NodeKind::InterpolatedString(parts),
                loc,
            };
            Node {
                kind: NodeKind::Command(Box::new(inner)),
                loc,
            }
        })
    }

    #[inline(never)]
    pub(super) fn lower_rational_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_rational_node().unwrap();
            Node {
                kind: NodeKind::Rational(Box::new((
                    prism_integer_to_bigint(&n.numerator()),
                    prism_integer_to_bigint(&n.denominator()),
                ))),
                loc,
            }
        })
    }

    #[inline(never)]
    pub(super) fn lower_imaginary_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_imaginary_node().unwrap();
            self.lower_imaginary(&n.numeric(), loc)?
        })
    }

    #[inline(never)]
    pub(super) fn lower_interpolated_symbol_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            // ruruby has no dedicated InterpolatedSymbol variant —
            // it desugars `:"foo#{x}"` to `(InterpolatedString
            // ["foo", x]).to_sym`. Match that.
            let n = node.as_interpolated_symbol_node().unwrap();
            let parts = self.lower_interp_parts(n.parts())?;
            let inner = Node {
                kind: NodeKind::InterpolatedString(parts),
                loc,
            };
            Node {
                kind: NodeKind::MethodCall {
                    receiver: Box::new(inner),
                    method: "to_sym".to_owned(),
                    arglist: Box::new(crate::ast::ArgList::default()),
                    safe_nav: false,
                },
                loc,
            }
        })
    }

    #[inline(never)]
    pub(super) fn lower_match_last_line_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            // `if /pat/` — a regexp literal in a conditional matches
            // the last read line implicitly. Desugar to
            // `/pat/ =~ $_` (nil / position result gives the
            // conditional its truthiness, and `$~` is set).
            let n = node.as_match_last_line_node().unwrap();
            let part = Node {
                kind: regex_body_to_string(n.unescaped(), location_to_loc(&n.location()))?,
                loc: location_to_loc(&n.location()),
            };
            let flags = regex_flags_from_closing(&n.closing_loc());
            let regex = Node {
                kind: NodeKind::RegExp(vec![part], flags, true),
                loc,
            };
            match_last_line(regex, loc)
        })
    }

    #[inline(never)]
    pub(super) fn lower_interpolated_match_last_line_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_interpolated_match_last_line_node().unwrap();
            let parts = self.lower_interp_parts(n.parts())?;
            let flags = regex_flags_from_closing(&n.closing_loc());
            let regex = Node {
                kind: NodeKind::RegExp(parts, flags, false),
                loc,
            };
            // No `regex_once` here: CRuby re-interpolates a
            // `/#{...}/o` conditional on every evaluation.
            match_last_line(regex, loc)
        })
    }

    #[inline(never)]
    pub(super) fn lower_match_write_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            // `/(?<name>...)/ =~ value` — Prism wraps the `=~`
            // CallNode with a list of `LocalVariableTargetNode`
            // targets that should receive each named capture.
            // Prism only produces a `MatchWriteNode` for the exact
            // syntactic form of a *regexp literal* with named
            // captures on the *left* of `=~`; every other shape
            // (`str =~ /re/`, a regexp *variable*, an explicit
            // `.=~` / `.send` call) is a plain `CallNode` and binds
            // nothing. Prism has also already declared each target
            // on its owning scope's `locals` list (at the right
            // depth), so `local_variables` reports them and outer
            // scopes are reused rather than shadowed.
            //
            // Desugar to:
            //   %match = (/re/ =~ value)                # run the match, set `$~`
            //   name1  = Regexp.last_match(:name1)       # capture or nil
            //   name2  = Regexp.last_match(:name2)
            //   %match                                   # value == `=~` result
            //
            // The trailing `%match` read preserves the expression's
            // value (the match position, or `nil`) so uses like
            // `if /re/ =~ s` keep the correct truthiness even when a
            // capture is `nil`. `%match` starts with `%`, which is
            // not a spellable local-variable name, so it never
            // surfaces in `local_variables`. `Regexp.last_match`
            // returns `nil` when the match failed, giving every
            // capture the `nil` no-match value for free.
            let n = node.as_match_write_node().unwrap();
            let call = n.call();
            let call_node = self.lower_call(&call, location_to_loc(&call.location()))?;
            let temp_name = "%match".to_string();
            let mut stmts = vec![Node::new_mul_assign(
                vec![Node {
                    kind: NodeKind::LocalVar(0, temp_name.clone()),
                    loc,
                }],
                vec![call_node],
            )];
            for target in n.targets().iter() {
                let tgt = self.lower_assign_target(&target)?;
                let cap_name = match &tgt.kind {
                    NodeKind::LocalVar(_, name) => name.clone(),
                    _ => unreachable!("MatchWriteNode target is not a local variable"),
                };
                let regexp = Node::new_const("Regexp".to_string(), false, None, vec![], loc);
                let arglist = crate::ast::ArgList::from_args(vec![Node::new_symbol_name(
                    self.ident_symbol(cap_name),
                    loc,
                )]);
                let last_match =
                    Node::new_mcall(regexp, "last_match".to_string(), arglist, false, loc);
                stmts.push(Node::new_mul_assign(vec![tgt], vec![last_match]));
            }
            stmts.push(Node {
                kind: NodeKind::LocalVar(0, temp_name),
                loc,
            });
            Node {
                kind: NodeKind::CompStmt(stmts),
                loc,
            }
        })
    }

    #[inline(never)]
    pub(super) fn lower_pre_execution_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_pre_execution_node().unwrap();
            match n.statements() {
                Some(stmts) => self.lower_statements_compact(&stmts, loc)?,
                None => Node {
                    kind: NodeKind::Nil,
                    loc,
                },
            }
        })
    }

    #[inline(never)]
    pub(super) fn lower_post_execution_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_post_execution_node().unwrap();
            self.lower_post_execution(&n, loc)?
        })
    }

    #[inline(never)]
    pub(super) fn lower_local_variable_operator_write_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_local_variable_operator_write_node().unwrap();
            let target = Node {
                kind: {
                    let name = self.constant_name(&n.name())?;
                    let depth = self.adjust_lvar_depth(n.depth() as usize, &name);
                    NodeKind::LocalVar(depth, name)
                },
                loc: location_to_loc(&n.name_loc()),
            };
            self.build_op_assign(target, &n.binary_operator(), &n.value(), loc)?
        })
    }

    #[inline(never)]
    pub(super) fn lower_local_variable_or_write_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_local_variable_or_write_node().unwrap();
            let target = Node {
                kind: {
                    let name = self.constant_name(&n.name())?;
                    let depth = self.adjust_lvar_depth(n.depth() as usize, &name);
                    NodeKind::LocalVar(depth, name)
                },
                loc: location_to_loc(&n.name_loc()),
            };
            self.build_short_circuit_assign(BinOp::LOr, target, &n.value(), loc)?
        })
    }

    #[inline(never)]
    pub(super) fn lower_local_variable_and_write_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_local_variable_and_write_node().unwrap();
            let target = Node {
                kind: {
                    let name = self.constant_name(&n.name())?;
                    let depth = self.adjust_lvar_depth(n.depth() as usize, &name);
                    NodeKind::LocalVar(depth, name)
                },
                loc: location_to_loc(&n.name_loc()),
            };
            self.build_short_circuit_assign(BinOp::LAnd, target, &n.value(), loc)?
        })
    }

    #[inline(never)]
    pub(super) fn lower_instance_variable_operator_write_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_instance_variable_operator_write_node().unwrap();
            let target = Node {
                kind: NodeKind::InstanceVar(self.constant_name(&n.name())?),
                loc: location_to_loc(&n.name_loc()),
            };
            self.build_op_assign(target, &n.binary_operator(), &n.value(), loc)?
        })
    }

    #[inline(never)]
    pub(super) fn lower_instance_variable_or_write_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_instance_variable_or_write_node().unwrap();
            let target = Node {
                kind: NodeKind::InstanceVar(self.constant_name(&n.name())?),
                loc: location_to_loc(&n.name_loc()),
            };
            self.build_short_circuit_assign(BinOp::LOr, target, &n.value(), loc)?
        })
    }

    #[inline(never)]
    pub(super) fn lower_instance_variable_and_write_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_instance_variable_and_write_node().unwrap();
            let target = Node {
                kind: NodeKind::InstanceVar(self.constant_name(&n.name())?),
                loc: location_to_loc(&n.name_loc()),
            };
            self.build_short_circuit_assign(BinOp::LAnd, target, &n.value(), loc)?
        })
    }

    #[inline(never)]
    pub(super) fn lower_global_variable_operator_write_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_global_variable_operator_write_node().unwrap();
            let target = Node {
                kind: NodeKind::GlobalVar(self.constant_name(&n.name())?),
                loc: location_to_loc(&n.name_loc()),
            };
            self.build_op_assign(target, &n.binary_operator(), &n.value(), loc)?
        })
    }

    #[inline(never)]
    pub(super) fn lower_global_variable_or_write_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_global_variable_or_write_node().unwrap();
            let target = Node {
                kind: NodeKind::GlobalVar(self.constant_name(&n.name())?),
                loc: location_to_loc(&n.name_loc()),
            };
            // `$x ||= v` must not fire the verbose-mode
            // "uninitialized global" warning for its read (CRuby
            // treats lazy initialization as fine), so guard the
            // short-circuit read behind a definedness check:
            // if defined?($x) then $x ||= v else $x = v end
            let assign =
                Node::new_mul_assign(vec![target.clone()], vec![self.lower_node(&n.value())?]);
            let or_assign =
                self.build_short_circuit_assign(BinOp::LOr, target.clone(), &n.value(), loc)?;
            Node::new_if(
                Node::new(NodeKind::Defined(Box::new(target)), loc),
                or_assign,
                assign,
                loc,
            )
        })
    }

    #[inline(never)]
    pub(super) fn lower_global_variable_and_write_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_global_variable_and_write_node().unwrap();
            let target = Node {
                kind: NodeKind::GlobalVar(self.constant_name(&n.name())?),
                loc: location_to_loc(&n.name_loc()),
            };
            self.build_short_circuit_assign(BinOp::LAnd, target, &n.value(), loc)?
        })
    }

    #[inline(never)]
    pub(super) fn lower_class_variable_operator_write_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_class_variable_operator_write_node().unwrap();
            let target = Node {
                kind: NodeKind::ClassVar(self.constant_name(&n.name())?),
                loc: location_to_loc(&n.name_loc()),
            };
            self.build_op_assign(target, &n.binary_operator(), &n.value(), loc)?
        })
    }

    #[inline(never)]
    pub(super) fn lower_class_variable_or_write_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_class_variable_or_write_node().unwrap();
            let target = Node {
                kind: NodeKind::ClassVar(self.constant_name(&n.name())?),
                loc: location_to_loc(&n.name_loc()),
            };
            self.build_short_circuit_assign(BinOp::LOr, target, &n.value(), loc)?
        })
    }

    #[inline(never)]
    pub(super) fn lower_class_variable_and_write_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_class_variable_and_write_node().unwrap();
            let target = Node {
                kind: NodeKind::ClassVar(self.constant_name(&n.name())?),
                loc: location_to_loc(&n.name_loc()),
            };
            self.build_short_circuit_assign(BinOp::LAnd, target, &n.value(), loc)?
        })
    }

    #[inline(never)]
    pub(super) fn lower_constant_operator_write_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_constant_operator_write_node().unwrap();
            let target = Node {
                kind: NodeKind::Const(Box::new(ConstInfo {
                    toplevel: false,
                    parent: None,
                    prefix: vec![],
                    name: self.constant_name(&n.name())?,
                })),
                loc: location_to_loc(&n.name_loc()),
            };
            self.build_op_assign(target, &n.binary_operator(), &n.value(), loc)?
        })
    }

    #[inline(never)]
    pub(super) fn lower_constant_or_write_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_constant_or_write_node().unwrap();
            let target = Node {
                kind: NodeKind::Const(Box::new(ConstInfo {
                    toplevel: false,
                    parent: None,
                    prefix: vec![],
                    name: self.constant_name(&n.name())?,
                })),
                loc: location_to_loc(&n.name_loc()),
            };
            self.build_short_circuit_assign(BinOp::LOr, target, &n.value(), loc)?
        })
    }

    #[inline(never)]
    pub(super) fn lower_constant_and_write_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_constant_and_write_node().unwrap();
            let target = Node {
                kind: NodeKind::Const(Box::new(ConstInfo {
                    toplevel: false,
                    parent: None,
                    prefix: vec![],
                    name: self.constant_name(&n.name())?,
                })),
                loc: location_to_loc(&n.name_loc()),
            };
            self.build_short_circuit_assign(BinOp::LAnd, target, &n.value(), loc)?
        })
    }

    #[inline(never)]
    pub(super) fn lower_index_operator_write_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_index_operator_write_node().unwrap();
            if n.block().is_some() {
                return Err(self.unsupported_node("indexed op-assign with block argument", loc));
            }
            let target = self.build_index_target(
                n.receiver().as_ref(),
                n.arguments().as_ref(),
                location_to_loc(&n.location()),
            )?;
            self.build_op_assign(target, &n.binary_operator(), &n.value(), loc)?
        })
    }

    #[inline(never)]
    pub(super) fn lower_index_or_write_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_index_or_write_node().unwrap();
            if n.block().is_some() {
                return Err(self.unsupported_node("indexed ||= with block argument", loc));
            }
            let target = self.build_index_target(
                n.receiver().as_ref(),
                n.arguments().as_ref(),
                location_to_loc(&n.location()),
            )?;
            self.build_short_circuit_assign(BinOp::LOr, target, &n.value(), loc)?
        })
    }

    #[inline(never)]
    pub(super) fn lower_index_and_write_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_index_and_write_node().unwrap();
            if n.block().is_some() {
                return Err(self.unsupported_node("indexed &&= with block argument", loc));
            }
            let target = self.build_index_target(
                n.receiver().as_ref(),
                n.arguments().as_ref(),
                location_to_loc(&n.location()),
            )?;
            self.build_short_circuit_assign(BinOp::LAnd, target, &n.value(), loc)?
        })
    }

    #[inline(never)]
    pub(super) fn lower_call_operator_write_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_call_operator_write_node().unwrap();
            let target = self.build_attr_target(
                n.receiver().as_ref(),
                &n.read_name(),
                n.is_safe_navigation(),
                location_to_loc(&n.location()),
            )?;
            self.build_op_assign(target, &n.binary_operator(), &n.value(), loc)?
        })
    }

    #[inline(never)]
    pub(super) fn lower_call_or_write_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_call_or_write_node().unwrap();
            let target = self.build_attr_target(
                n.receiver().as_ref(),
                &n.read_name(),
                n.is_safe_navigation(),
                location_to_loc(&n.location()),
            )?;
            self.build_short_circuit_assign(BinOp::LOr, target, &n.value(), loc)?
        })
    }

    #[inline(never)]
    pub(super) fn lower_call_and_write_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_call_and_write_node().unwrap();
            let target = self.build_attr_target(
                n.receiver().as_ref(),
                &n.read_name(),
                n.is_safe_navigation(),
                location_to_loc(&n.location()),
            )?;
            self.build_short_circuit_assign(BinOp::LAnd, target, &n.value(), loc)?
        })
    }

    #[inline(never)]
    pub(super) fn lower_constant_path_write_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_constant_path_write_node().unwrap();
            let target_path = n.target();
            let target = self.lower_const_chain(&target_path.as_node())?;
            let value = self.lower_node(&n.value())?;
            Node {
                kind: NodeKind::MulAssign(vec![target], vec![value]),
                loc,
            }
        })
    }

    #[inline(never)]
    pub(super) fn lower_constant_path_operator_write_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_constant_path_operator_write_node().unwrap();
            let target = self.lower_const_chain(&n.target().as_node())?;
            self.build_op_assign(target, &n.binary_operator(), &n.value(), loc)?
        })
    }

    #[inline(never)]
    pub(super) fn lower_constant_path_or_write_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_constant_path_or_write_node().unwrap();
            let target = self.lower_const_chain(&n.target().as_node())?;
            self.build_short_circuit_assign(BinOp::LOr, target, &n.value(), loc)?
        })
    }

    #[inline(never)]
    pub(super) fn lower_constant_path_and_write_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_constant_path_and_write_node().unwrap();
            let target = self.lower_const_chain(&n.target().as_node())?;
            self.build_short_circuit_assign(BinOp::LAnd, target, &n.value(), loc)?
        })
    }

    #[inline(never)]
    pub(super) fn lower_super_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_super_node().unwrap();
            let mut args: Vec<Node> = vec![];
            let mut kw_args: Vec<(String, Node)> = vec![];
            let mut hash_splat: Vec<Node> = vec![];
            let mut hash_splat_after: Vec<usize> = vec![];
            let mut forwarding = false;
            if let Some(prism_args) = n.arguments() {
                for arg in prism_args.arguments().iter() {
                    self.collect_call_arg(
                        &arg,
                        &mut args,
                        &mut kw_args,
                        &mut hash_splat,
                        &mut hash_splat_after,
                        &mut forwarding,
                    )?;
                }
            }
            let has_splat = args.iter().any(|a| matches!(a.kind, NodeKind::Splat(_)));
            let mut arglist = crate::ast::ArgList::default();
            arglist.args = args;
            arglist.kw_args = kw_args;
            arglist.hash_splat = hash_splat;
            arglist.hash_splat_after = hash_splat_after;
            arglist.forwarding = forwarding;
            arglist.splat = has_splat;
            if let Some(block_node) = n.block() {
                match self.lower_call_block(&block_node)? {
                    CallBlock::Block(b) => arglist.block = Some(Box::new(b)),
                    CallBlock::Delegate => arglist.delegate_block = true,
                }
            }
            self.pass_on(&node.location(), &mut arglist, true);
            Node {
                kind: NodeKind::Super(Some(Box::new(arglist))),
                loc,
            }
        })
    }

    #[inline(never)]
    pub(super) fn lower_forwarding_super_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            // `super` (no parens) — forwards the enclosing
            // method's arguments. Modeled as `Super(None)`.
            // A literal block can still be attached
            // (`super { ... }`): that becomes an ArgList holding
            // only the block, with `zsuper` set so bytecodegen
            // keeps the implicit argument forwarding and only
            // overrides the block — without the marker it would
            // be indistinguishable from `super() { ... }`, which
            // passes *no* arguments.
            let n = node.as_forwarding_super_node().unwrap();
            let kind = match n.block() {
                None => NodeKind::Super(None),
                Some(block_node) => {
                    // ForwardingSuperNode.block() is the
                    // typed `BlockNode` (literal `{ ... }` /
                    // `do ... end`); a `BlockArgumentNode`
                    // (`super(&blk)`) goes through the regular
                    // SuperNode path. So we can hand it
                    // straight to `lower_block`.
                    let body = self.lower_block(&block_node)?;
                    let mut arglist = crate::ast::ArgList::default();
                    arglist.block = Some(Box::new(body));
                    arglist.zsuper = true;
                    NodeKind::Super(Some(Box::new(arglist)))
                }
            };
            Node { kind, loc }
        })
    }

    #[inline(never)]
    pub(super) fn lower_yield_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_yield_node().unwrap();
            let mut arglist = crate::ast::ArgList::default();
            let mut args: Vec<Node> = vec![];
            let mut kw_args: Vec<(String, Node)> = vec![];
            let mut hash_splat: Vec<Node> = vec![];
            let mut hash_splat_after: Vec<usize> = vec![];
            let mut forwarding = false;
            if let Some(prism_args) = n.arguments() {
                for arg in prism_args.arguments().iter() {
                    self.collect_call_arg(
                        &arg,
                        &mut args,
                        &mut kw_args,
                        &mut hash_splat,
                        &mut hash_splat_after,
                        &mut forwarding,
                    )?;
                }
            }
            let has_splat = args.iter().any(|a| matches!(a.kind, NodeKind::Splat(_)));
            arglist.args = args;
            arglist.kw_args = kw_args;
            arglist.hash_splat = hash_splat;
            arglist.hash_splat_after = hash_splat_after;
            arglist.forwarding = forwarding;
            arglist.splat = has_splat;
            Node {
                kind: NodeKind::Yield(Box::new(arglist)),
                loc,
            }
        })
    }

    #[inline(never)]
    pub(super) fn lower_for_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_for_node().unwrap();
            let index = n.index();
            // `prepend` is a destructuring assignment to run at the top
            // of the body when the index can't be expressed as a flat
            // list of leaked loop variables (splat / post / nested /
            // non-local targets).
            let (param, prepend): (Vec<(usize, String)>, Option<Node>) = match index {
                prism::Node::LocalVariableTargetNode { .. } => {
                    let inner = index.as_local_variable_target_node().unwrap();
                    (
                        {
                            let name = self.constant_name(&inner.name())?;
                            let depth = self.adjust_lvar_depth(inner.depth() as usize, &name);
                            vec![(depth, name)]
                        },
                        None,
                    )
                }
                // `for a, b in ...` / `for (a, b) in ...` lands
                // as MultiTargetNode. ruruby flattens this into
                // a multi-element `param: Vec<(depth, name)>`.
                prism::Node::MultiTargetNode { .. } => {
                    let mt = index.as_multi_target_node().unwrap();
                    let mt_loc = location_to_loc(&index.location());
                    // Fast path: a flat list of plain locals maps directly
                    // to leaked loop variables.
                    let flat = mt.rest().is_none()
                        && mt.rights().iter().next().is_none()
                        && mt
                            .lefts()
                            .iter()
                            .all(|t| matches!(t, prism::Node::LocalVariableTargetNode { .. }));
                    if flat {
                        let mut out: Vec<(usize, String)> = Vec::new();
                        for tgt in mt.lefts().iter() {
                            let inner = tgt.as_local_variable_target_node().unwrap();
                            out.push({
                                let name = self.constant_name(&inner.name())?;
                                let depth = self.adjust_lvar_depth(inner.depth() as usize, &name);
                                (depth, name)
                            });
                        }
                        (out, None)
                    } else {
                        // Desugar to a single hidden loop variable plus a
                        // destructuring assignment; the ordinary MulAssign
                        // machinery handles rest / post / nested targets.
                        let lefts: Vec<_> = mt.lefts().iter().collect();
                        let rights: Vec<_> = mt.rights().iter().collect();
                        let mlhs = self.lower_target_list(&lefts, mt.rest(), &rights)?;
                        let read = Node {
                            kind: NodeKind::LocalVar(0, FOR_INDEX_NAME.to_owned()),
                            loc: mt_loc,
                        };
                        let assign = Node {
                            kind: NodeKind::MulAssign(mlhs, vec![read]),
                            loc: mt_loc,
                        };
                        (vec![(0, FOR_INDEX_NAME.to_owned())], Some(assign))
                    }
                }
                // A lone splat (`for *a in ...`, `for * in ...`): the
                // multiple assignment `*a = <element>` on the hidden
                // loop variable.
                prism::Node::SplatNode { .. } => {
                    let t_loc = location_to_loc(&index.location());
                    let mlhs = self.lower_target_list(&[], Some(index), &[])?;
                    let read = Node {
                        kind: NodeKind::LocalVar(0, FOR_INDEX_NAME.to_owned()),
                        loc: t_loc,
                    };
                    let assign = Node {
                        kind: NodeKind::MulAssign(mlhs, vec![read]),
                        loc: t_loc,
                    };
                    (vec![(0, FOR_INDEX_NAME.to_owned())], Some(assign))
                }
                // A single non-local target (`for @x in ...`,
                // `for CONST in ...`, `for a[i] in ...`): desugar to the
                // hidden loop variable plus a plain assignment.
                other => {
                    let tgt = self.lower_assign_target(&other)?;
                    let t_loc = tgt.loc;
                    let read = Node {
                        kind: NodeKind::LocalVar(0, FOR_INDEX_NAME.to_owned()),
                        loc: t_loc,
                    };
                    let assign = Node {
                        kind: NodeKind::MulAssign(vec![tgt], vec![read]),
                        loc: t_loc,
                    };
                    (vec![(0, FOR_INDEX_NAME.to_owned())], Some(assign))
                }
            };
            let iter = self.lower_node(&n.collection())?;
            let body_loc = match n.statements() {
                Some(s) => location_to_loc(&s.location()),
                None => loc,
            };
            let body = match n.statements() {
                Some(s) => self.lower_statements_compact(&s, body_loc)?,
                None => Node {
                    kind: NodeKind::Nil,
                    loc: body_loc,
                },
            };
            let body = match prepend {
                Some(assign) => Node {
                    kind: NodeKind::CompStmt(vec![assign, body]),
                    loc: body_loc,
                },
                None => body,
            };
            // ruruby's `for` body lives in a `BlockInfo` whose
            // own LvarCollector is empty — the loop variable is
            // visible to the surrounding scope, not introduced
            // here. Build a fresh empty collector to match.
            Node {
                kind: NodeKind::For {
                    param,
                    iter: Box::new(iter),
                    body: Box::new(BlockInfo {
                        params: vec![],
                        body: Box::new(body),
                        lvar: LvarCollector::new(),
                        loc: body_loc,
                        is_lambda: false,
                        delegator: false,
                    }),
                },
                loc,
            }
        })
    }

    #[inline(never)]
    pub(super) fn lower_break_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_break_node().unwrap();
            Node {
                kind: NodeKind::Break(Box::new(self.lower_jump_value(n.arguments(), loc)?)),
                loc,
            }
        })
    }

    #[inline(never)]
    pub(super) fn lower_next_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_next_node().unwrap();
            Node {
                kind: NodeKind::Next(Box::new(self.lower_jump_value(n.arguments(), loc)?)),
                loc,
            }
        })
    }

    #[inline(never)]
    pub(super) fn lower_defined_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_defined_node().unwrap();
            let value = n.value();
            // `defined?($x ||= v)` must classify as "assignment", so
            // lower the or-write directly (without the definedness
            // guard used for evaluation, which would make it an If
            // node and classify as "expression"). defined? never
            // evaluates assignments, so the uninitialized-global
            // warning the guard suppresses cannot fire here.
            let inner = if let Some(gw) = value.as_global_variable_or_write_node() {
                let target = Node {
                    kind: NodeKind::GlobalVar(self.constant_name(&gw.name())?),
                    loc: location_to_loc(&gw.name_loc()),
                };
                let inner_loc = location_to_loc(&value.location());
                self.build_short_circuit_assign(BinOp::LOr, target, &gw.value(), inner_loc)?
            } else {
                self.lower_node(&value)?
            };
            Node {
                kind: NodeKind::Defined(Box::new(inner)),
                loc,
            }
        })
    }

    #[inline(never)]
    pub(super) fn lower_alias_method_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_alias_method_node().unwrap();
            let new_name = self.lower_node(&n.new_name())?;
            let old_name = self.lower_node(&n.old_name())?;
            Node {
                kind: NodeKind::AliasMethod(Box::new(new_name), Box::new(old_name)),
                loc,
            }
        })
    }

    #[inline(never)]
    pub(super) fn lower_alias_global_variable_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            // `alias $foo $bar` — its own node, so that a method alias
            // whose symbols merely start with `$` (`alias :$a :$b`)
            // stays a method alias.
            let n = node.as_alias_global_variable_node().unwrap();
            let new_name = global_var_alias_name(&n.new_name())?;
            let old_name = global_var_alias_name(&n.old_name())?;
            Node {
                kind: NodeKind::AliasGlobalVar(new_name, old_name),
                loc,
            }
        })
    }

    #[inline(never)]
    pub(super) fn lower_undef_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_undef_node().unwrap();
            let names = n
                .names()
                .iter()
                .map(|name| self.lower_node(&name))
                .collect::<Result<Vec<_>, _>>()?;
            Node {
                kind: NodeKind::UndefMethod(names),
                loc,
            }
        })
    }

    #[inline(never)]
    pub(super) fn lower_case_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_case_node().unwrap();
            let cond = match n.predicate() {
                Some(p) => Some(Box::new(self.lower_node(&p)?)),
                None => None,
            };
            let mut when_branches: Vec<crate::ast::CaseBranch> = Vec::new();
            for w in n.conditions().iter() {
                match w {
                    prism::Node::WhenNode { .. } => {
                        let wn = w.as_when_node().unwrap();
                        let mut conds: Vec<Node> = Vec::new();
                        for c in wn.conditions().iter() {
                            conds.push(self.lower_node(&c)?);
                        }
                        let body_loc = match wn.statements() {
                            Some(s) => location_to_loc(&s.location()),
                            None => location_to_loc(&wn.location()),
                        };
                        let body = match wn.statements() {
                            Some(s) => self.lower_statements_compact(&s, body_loc)?,
                            None => Node {
                                kind: NodeKind::Nil,
                                loc: body_loc,
                            },
                        };
                        let arm = when_branches.len() as u8;
                        let body = self.mark_branch(
                            body,
                            crate::parser::branch_kind::CASE,
                            &n.location(),
                            arm,
                        );
                        when_branches.push(crate::ast::CaseBranch {
                            when: conds,
                            body: Box::new(body),
                        });
                    }
                    // `case ... in pattern` arms (CaseMatchNode)
                    // produce `InNode`s instead; not supported here.
                    other => return Err(self.unsupported("case branch", &other)),
                }
            }
            let else_branch = match n.else_clause() {
                Some(e) => {
                    let stmts = e.statements();
                    Box::new(self.lower_optional_statements(
                        stmts.as_ref(),
                        location_to_loc(&e.location()),
                    )?)
                }
                None => Box::new(Node {
                    kind: NodeKind::Nil,
                    loc,
                }),
            };
            let else_branch = Box::new(self.mark_branch(
                *else_branch,
                crate::parser::branch_kind::CASE,
                &n.location(),
                when_branches.len() as u8,
            ));
            Node {
                kind: NodeKind::Case {
                    cond,
                    when_: when_branches,
                    else_: else_branch,
                },
                loc,
            }
        })
    }

    #[inline(never)]
    pub(super) fn lower_case_match_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_case_match_node().unwrap();
            self.lower_case_match(&n, loc)?
        })
    }

    #[inline(never)]
    pub(super) fn lower_match_predicate_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            // `expr in pattern` — strict boolean result.
            let n = node.as_match_predicate_node().unwrap();
            let subj_name = self.pm_temp_name();
            let subj_assign = pm_assign(pm_lvar(&subj_name, loc), self.lower_node(&n.value())?);
            let subject = pm_lvar(&subj_name, loc);
            let matched = self.lower_pattern(&n.pattern(), &subject, None)?;
            Node::new_comp_stmt(
                vec![
                    subj_assign,
                    Node::new_if(
                        matched,
                        Node::new_bool(true, loc),
                        Node::new_bool(false, loc),
                        loc,
                    ),
                ],
                loc,
            )
        })
    }

    #[inline(never)]
    pub(super) fn lower_match_required_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            // `expr => pattern` — raises NoMatchingPatternError on
            // mismatch, evaluates to nil.
            let n = node.as_match_required_node().unwrap();
            let subj_name = self.pm_temp_name();
            let subj_assign = pm_assign(pm_lvar(&subj_name, loc), self.lower_node(&n.value())?);
            let subject = pm_lvar(&subj_name, loc);
            let key_error = self.pm_temp_name();
            let saved_key_error =
                std::mem::replace(&mut self.pm_key_error, Some(key_error.clone()));
            let matched = self.lower_pattern(&n.pattern(), &subject, None);
            self.pm_key_error = saved_key_error;
            let matched = matched?;
            Node::new_comp_stmt(
                vec![
                    subj_assign,
                    pm_assign(pm_lvar(&key_error, loc), Node::new_nil(loc)),
                    Node::new_if(
                        matched,
                        Node::new_nil(loc),
                        pm_raise_no_matching_pattern(&subject, Some(&key_error), loc),
                        loc,
                    ),
                    Node::new_nil(loc),
                ],
                loc,
            )
        })
    }

    #[inline(never)]
    pub(super) fn lower_instance_variable_read_node(
        &mut self,
        node: &prism::Node<'pr>,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_instance_variable_read_node().unwrap();
            self.lower_named_var_read(NodeKind::InstanceVar, &n.name(), &n.location())?
        })
    }

    #[inline(never)]
    pub(super) fn lower_instance_variable_write_node(
        &mut self,
        node: &prism::Node<'pr>,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_instance_variable_write_node().unwrap();
            self.lower_named_var_write(
                NodeKind::InstanceVar,
                &n.name(),
                &n.name_loc(),
                &n.value(),
                &n.location(),
            )?
        })
    }

    #[inline(never)]
    pub(super) fn lower_global_variable_read_node(
        &mut self,
        node: &prism::Node<'pr>,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_global_variable_read_node().unwrap();
            self.lower_named_var_read(NodeKind::GlobalVar, &n.name(), &n.location())?
        })
    }

    #[inline(never)]
    pub(super) fn lower_global_variable_write_node(
        &mut self,
        node: &prism::Node<'pr>,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_global_variable_write_node().unwrap();
            self.lower_named_var_write(
                NodeKind::GlobalVar,
                &n.name(),
                &n.name_loc(),
                &n.value(),
                &n.location(),
            )?
        })
    }

    #[inline(never)]
    pub(super) fn lower_class_variable_read_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_class_variable_read_node().unwrap();
            Node {
                kind: NodeKind::ClassVar(self.constant_name(&n.name())?),
                loc,
            }
        })
    }

    #[inline(never)]
    pub(super) fn lower_class_variable_write_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let n = node.as_class_variable_write_node().unwrap();
            let target = Node {
                kind: NodeKind::ClassVar(self.constant_name(&n.name())?),
                loc: location_to_loc(&n.name_loc()),
            };
            let value = self.lower_node(&n.value())?;
            Node {
                kind: NodeKind::MulAssign(vec![target], vec![value]),
                loc,
            }
        })
    }

    #[inline(never)]
    pub(super) fn lower_numbered_reference_read_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            // `$1` / `$2` etc.
            let n = node.as_numbered_reference_read_node().unwrap();
            // `number()` is a `u32`, so a too-big reference like
            // `$4294967296` wraps to 0. A real `$0` is never a
            // *numbered* reference, so `number() == 0` can only be
            // that overflow: such a reference always reads `nil`.
            // prism has already emitted the "too big for a number
            // variable" warning.
            let number = if n.number() == 0 {
                let raw = node.location().as_slice();
                let name = String::from_utf8_lossy(raw).into_owned();
                // CRuby's parser warns (default level) that the
                // reference is unusable and always nil.
                let line = source_line_for_offset(self.source, node.location().start() as usize)
                    as i64
                    + self.line_offset;
                self.warnings.push((
                    format!(
                        "{}:{}: warning: '{}' is too big for a number variable, always nil",
                        self.path, line, name
                    ),
                    false,
                ));
                None
            } else {
                Some(n.number())
            };
            Node {
                kind: NodeKind::NthRef(number),
                loc,
            }
        })
    }

    #[inline(never)]
    pub(super) fn lower_back_reference_read_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            // `$&`, `` $` ``, `$'`, `$+`.
            let n = node.as_back_reference_read_node().unwrap();
            // prism names one as `$` and a single character.
            let name = self.constant_name(&n.name())?;
            let c = name.chars().nth(1).unwrap();
            Node {
                kind: NodeKind::BackRef(c),
                loc,
            }
        })
    }

    #[inline(never)]
    pub(super) fn lower_source_file_node(&mut self, loc: Loc) -> Result<Node, MonorubyErr> {
        Ok({
            // `__FILE__` — the source path inlined as a String
            // literal (its encoding: `DeferCtx::file_encoding`).
            let enc = self.ctx.file_encoding;
            // A name that is not UTF-8 text as the bytes it is;
            // `self.path` can only show it lossily (#2235).
            let path = match crate::globals::non_utf8_path(&self.ctx.source_info) {
                Some(raw) => raw.to_vec(),
                None => self.path.clone().into_bytes(),
            };
            Node {
                kind: NodeKind::EncodedString(path, enc.name()),
                loc,
            }
        })
    }

    #[inline(never)]
    pub(super) fn lower_source_line_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            // `__LINE__` — likewise inlined as the (1-based) line
            // number computed by counting newlines up to the
            // start offset, then adding the eval line offset
            // (0 for ordinary file parses, `lineno - 1` for
            // `eval(_, _, _, lineno)`).
            let off = node.location().start() as usize;
            let line = source_line_for_offset(self.source, off) as i64 + self.line_offset;
            Node {
                kind: NodeKind::Integer(line),
                loc,
            }
        })
    }

    #[inline(never)]
    pub(super) fn lower_source_encoding_node(&mut self, loc: Loc) -> Result<Node, MonorubyErr> {
        Ok({
            // `__ENCODING__` — unlike its `__FILE__` / `__LINE__`
            // siblings above it cannot be folded to a literal (the
            // `Encoding` object has identity), so it keeps its own
            // node kind and bytecodegen loads the corresponding
            // `::Encoding::<NAME>` constant.
            Node {
                kind: NodeKind::SourceEncoding,
                loc,
            }
        })
    }

    #[inline(never)]
    pub(super) fn lower_rescue_modifier_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            // `expr rescue value` — desugar to a `Begin` with a
            // single bare-rescue clause that catches the default
            // `StandardError` family. ruruby uses the same
            // shape (empty exception_list, no assign).
            let n = node.as_rescue_modifier_node().unwrap();
            let body = self.lower_node(&n.expression())?;
            let rescue_body = self.lower_node(&n.rescue_expression())?;
            let entry = crate::ast::RescueEntry {
                exception_list: vec![],
                assign: None,
                body: Box::new(rescue_body),
            };
            Node {
                kind: NodeKind::Begin {
                    body: Box::new(body),
                    rescue: vec![entry],
                    else_: None,
                    ensure: None,
                },
                loc,
            }
        })
    }

    #[inline(never)]
    pub(super) fn lower_and_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let inner = node.as_and_node().unwrap();
            let lhs = self.lower_node(&inner.left())?;
            let rhs = self.lower_node(&inner.right())?;
            Node {
                kind: NodeKind::BinOp(BinOp::LAnd, Box::new(lhs), Box::new(rhs)),
                loc,
            }
        })
    }

    #[inline(never)]
    pub(super) fn lower_or_node(
        &mut self,
        node: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        Ok({
            let inner = node.as_or_node().unwrap();
            let lhs = self.lower_node(&inner.left())?;
            let rhs = self.lower_node(&inner.right())?;
            Node {
                kind: NodeKind::BinOp(BinOp::LOr, Box::new(lhs), Box::new(rhs)),
                loc,
            }
        })
    }
}
