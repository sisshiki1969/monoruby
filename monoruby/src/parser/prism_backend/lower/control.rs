//!
//! Control flow: conditionals, loops, flip-flops, `begin` / `rescue`,
//! `return`, `break` / `next`.
//!

use super::*;
use crate::parser::branch_kind;

impl<'pr> Lowerer<'pr> {
    pub(super) fn lower_optional_statements(
        &mut self,
        stmts: Option<&StatementsNode<'pr>>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        match stmts {
            Some(s) => Ok(Node {
                kind: NodeKind::CompStmt(self.lower_statements_into_vec(s)?),
                loc,
            }),
            None => Ok(Node {
                kind: NodeKind::Nil,
                loc,
            }),
        }
    }

    pub(super) fn lower_if(&mut self, node: &IfNode<'pr>) -> Result<Node, MonorubyErr> {
        let loc = location_to_loc(&node.location());
        let cond = self.lower_node(&node.predicate())?;
        let stmts = node.statements();
        let then_ = self.lower_optional_statements(stmts.as_ref(), loc)?;
        let else_ = match node.subsequent() {
            Some(sub) => match sub {
                prism::Node::IfNode { .. } => self.lower_if(&sub.as_if_node().unwrap())?,
                prism::Node::ElseNode { .. } => {
                    let else_node = sub.as_else_node().unwrap();
                    let inner = else_node.statements();
                    self.lower_optional_statements(
                        inner.as_ref(),
                        location_to_loc(&else_node.location()),
                    )?
                }
                other => return Err(self.unsupported("if subsequent", &other)),
            },
            None => Node {
                kind: NodeKind::Nil,
                loc,
            },
        };
        let location = node.location();
        let then_ = self.mark_branch(then_, branch_kind::IF, &location, 0);
        let else_ = self.mark_branch(else_, branch_kind::IF, &location, 1);
        Ok(Node {
            kind: NodeKind::If {
                cond: Box::new(cond),
                then_: Box::new(then_),
                else_: Box::new(else_),
            },
            loc,
        })
    }

    pub(super) fn lower_unless(&mut self, node: &UnlessNode<'pr>) -> Result<Node, MonorubyErr> {
        let loc = location_to_loc(&node.location());
        let cond = self.lower_node(&node.predicate())?;
        let stmts = node.statements();
        let then_for_unless = self.lower_optional_statements(stmts.as_ref(), loc)?;
        let else_for_unless = match node.else_clause() {
            Some(e) => {
                let inner = e.statements();
                self.lower_optional_statements(inner.as_ref(), location_to_loc(&e.location()))?
            }
            None => Node {
                kind: NodeKind::Nil,
                loc,
            },
        };
        let location = node.location();
        // Branch 0 is the side a true condition takes (the `else`
        // clause), as in CRuby.
        let then_for_unless = self.mark_branch(then_for_unless, branch_kind::UNLESS, &location, 1);
        let else_for_unless = self.mark_branch(else_for_unless, branch_kind::UNLESS, &location, 0);
        // ruruby has no separate `Unless` variant; it represents
        // `unless cond ; A ; else ; B ; end` as
        // `If { cond, then_: B, else_: A }` with the branches swapped.
        Ok(Node {
            kind: NodeKind::If {
                cond: Box::new(cond),
                then_: Box::new(else_for_unless),
                else_: Box::new(then_for_unless),
            },
            loc,
        })
    }

    pub(super) fn lower_while(&mut self, node: &WhileNode<'pr>) -> Result<Node, MonorubyErr> {
        let loc = location_to_loc(&node.location());
        let cond = self.lower_node(&node.predicate())?;
        let stmts = node.statements();
        let body = self.lower_optional_statements(stmts.as_ref(), loc)?;
        let body = self.mark_branch(body, branch_kind::WHILE, &node.location(), 0);
        // bytecodegen's `gen_while_begin_postfix` (do-while semantics —
        // run body once before testing the condition) is only selected
        // when the body is `NodeKind::Begin { .. }`. Prism's
        // `is_begin_modifier()` already tells us we're in
        // `begin...end while cond` form, so wrap the body to match
        // ruruby's shape and unblock that path.
        let body = if node.is_begin_modifier() {
            Node {
                kind: NodeKind::Begin {
                    body: Box::new(body),
                    rescue: vec![],
                    else_: None,
                    ensure: None,
                },
                loc,
            }
        } else {
            body
        };
        Ok(Node {
            kind: NodeKind::While {
                cond: Box::new(cond),
                body: Box::new(body),
                cond_op: true,
                postfix: node.is_begin_modifier(),
            },
            loc,
        })
    }

    pub(super) fn lower_until(&mut self, node: &UntilNode<'pr>) -> Result<Node, MonorubyErr> {
        let loc = location_to_loc(&node.location());
        let cond = self.lower_node(&node.predicate())?;
        let stmts = node.statements();
        let body = self.lower_optional_statements(stmts.as_ref(), loc)?;
        let body = self.mark_branch(body, branch_kind::UNTIL, &node.location(), 0);
        let body = if node.is_begin_modifier() {
            Node {
                kind: NodeKind::Begin {
                    body: Box::new(body),
                    rescue: vec![],
                    else_: None,
                    ensure: None,
                },
                loc,
            }
        } else {
            body
        };
        Ok(Node {
            kind: NodeKind::While {
                cond: Box::new(cond),
                body: Box::new(body),
                cond_op: false,
                postfix: node.is_begin_modifier(),
            },
            loc,
        })
    }

    /// Lower a flip-flop (`(a)..(b)` in a conditional) by desugaring
    /// it into an `if` chain over a hidden local that carries the
    /// on/off state (hidden by its name, which has a `%`: see
    /// `is_local_variable_name`):
    ///
    /// ```text
    /// if <state>                 # currently on (the local `%ff<N>`)
    ///   <state> = false if (b)
    ///   true
    /// elsif (a)                  # currently off, begin-condition hit
    ///   <state> = <`..`: !(b), `...`: true>
    ///   true
    /// else
    ///   false
    /// end
    /// ```
    ///
    /// The local belongs to the nearest method, class body or program
    /// (`flip_flop_homes`), and a flip-flop in a block reaches it
    /// through the outer chain: that is where CRuby keeps the state too
    /// (the special variables of the local `ep`). So every activation
    /// of a method starts with its flip-flops off (an unset local reads
    /// as nil), a recursive call or another thread has its own, and a
    /// block shares its method's. Each lowered flip-flop draws its name
    /// from a process-global counter, so distinct sites never share a
    /// slot, re-`eval`s of the same source included.
    pub(super) fn lower_flip_flop(
        &mut self,
        node: &prism::FlipFlopNode<'pr>,
    ) -> Result<Node, MonorubyErr> {
        use std::sync::atomic::{AtomicUsize, Ordering};
        static NEXT_FLIP_FLOP_ID: AtomicUsize = AtomicUsize::new(0);
        let loc = location_to_loc(&node.location());
        let state = format!("%ff{}", NEXT_FLIP_FLOP_ID.fetch_add(1, Ordering::Relaxed));
        // Every lowering starts in a home: `lower_program`, or
        // `lower_def_body` for a deferred body.
        let home = self.flip_flop_homes.last_mut().unwrap();
        home.names.push(state.clone());
        let depth = (self.prism_scope_level - home.level) as usize;
        let depth = self.adjust_lvar_depth(depth, &state);
        let left = self.lower_flip_flop_operand(node.left(), loc)?;
        let right = self.lower_flip_flop_operand(node.right(), loc)?;
        let state_var = || Node::new_lvar(state.clone(), depth, loc);
        let set_state = |value: Node| Node::new_mul_assign(vec![state_var()], vec![value]);
        // On: evaluate the end condition; a hit turns the flip-flop
        // off after this (still truthy) evaluation.
        let on_arm = Node::new_comp_stmt(
            vec![
                Node::new_if(
                    right.clone(),
                    set_state(Node::new_bool(false, loc)),
                    Node::new_nil(loc),
                    loc,
                ),
                Node::new_bool(true, loc),
            ],
            loc,
        );
        // Off + begin-condition hit: `..` also evaluates the end
        // condition immediately (a simultaneous hit keeps it off),
        // `...` defers it to the next evaluation.
        let turn_on = if node.is_exclude_end() {
            Node::new_bool(true, loc)
        } else {
            Node::new_unop(UnOp::Not, right, loc)
        };
        let off_arm = Node::new_if(
            left,
            Node::new_comp_stmt(vec![set_state(turn_on), Node::new_bool(true, loc)], loc),
            Node::new_bool(false, loc),
            loc,
        );
        Ok(Node::new_if(state_var(), on_arm, off_arm, loc))
    }

    /// A bare Integer literal as a flip-flop operand compares against
    /// `$.` (the last input line number) in CRuby, not its own
    /// truthiness. A missing operand can never hit (nil).
    pub(super) fn lower_flip_flop_operand(
        &mut self,
        node: Option<prism::Node<'pr>>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        let Some(node) = node else {
            return Ok(Node::new_nil(loc));
        };
        let lowered = self.lower_node(&node)?;
        Ok(
            if matches!(lowered.kind, NodeKind::Integer(_) | NodeKind::Bignum(_)) {
                Node::new_binop(
                    BinOp::Cmp(CmpKind::Eq),
                    lowered,
                    Node::new_global_var("$.".to_string(), loc),
                )
            } else {
                lowered
            },
        )
    }

    /// Lower `END { body }`: register the body to run at process
    /// exit, once per site even if the END statement is executed
    /// repeatedly:
    ///
    /// ```text
    /// unless <gate>           # once-only gate, fresh id per site
    ///   <gate> = true         # (the global `/end_block_N`)
    ///   at_exit { <body> }
    /// end
    /// ```
    ///
    /// CRuby compiles the body as a block sharing the enclosing
    /// scope; the hidden `at_exit` block does the same, with the
    /// `scope_wraps` bookkeeping re-aiming local variable references
    /// across the synthesized closure scope (prism reports depths
    /// that don't know about it).
    pub(super) fn lower_post_execution(
        &mut self,
        node: &prism::PostExecutionNode<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        use std::sync::atomic::{AtomicUsize, Ordering};
        static NEXT_END_BLOCK_ID: AtomicUsize = AtomicUsize::new(0);
        let gate = format!(
            "/end_block_{}",
            NEXT_END_BLOCK_ID.fetch_add(1, Ordering::Relaxed)
        );
        self.scope_wraps.push(ScopeWrap {
            level: self.prism_scope_level,
            escaped: Vec::new(),
        });
        let body = match node.statements() {
            Some(stmts) => self.lower_statements_compact(&stmts, loc),
            None => Ok(Node::new_nil(loc)),
        };
        let escaped = self.scope_wraps.pop().unwrap().escaped;
        let body = body?;
        let block = Node::new(
            NodeKind::Lambda(Box::new(BlockInfo::new(
                Vec::new(),
                body,
                LvarCollector::new(),
                loc,
            ))),
            loc,
        );
        let arglist = crate::ast::ArgList {
            block: Some(Box::new(block)),
            ..Default::default()
        };
        let register = Node::new_comp_stmt(
            vec![
                Node::new_mul_assign(
                    vec![Node::new_global_var(gate.clone(), loc)],
                    vec![Node::new_bool(true, loc)],
                ),
                Node::new_fcall("at_exit".to_string(), arglist, false, loc),
                Node::new_nil(loc),
            ],
            loc,
        );
        let gated = Node::new_if(
            Node::new_global_var(gate, loc),
            Node::new_nil(loc),
            register,
            loc,
        );
        if escaped.is_empty() {
            return Ok(gated);
        }
        // Anchor every local the body referenced across the wrap with
        // a bare read at the END statement's position: bytecodegen
        // materializes local slots lazily on first same-scope
        // reference, and these variables' home scope is out here, not
        // inside the hidden block. The reads evaluate to nil and are
        // discarded. Re-adjusting the depth (0 = home scope in
        // prism's model) also re-records the names on any still-open
        // outer wrap, propagating anchors for nested END bodies.
        let mut stmts: Vec<Node> = escaped
            .into_iter()
            .map(|name| {
                let depth = self.adjust_lvar_depth(0, &name);
                Node::new_lvar(name, depth, loc)
            })
            .collect();
        stmts.push(gated);
        Ok(Node::new_comp_stmt(stmts, loc))
    }

    pub(super) fn lower_begin(&mut self, node: &BeginNode<'pr>) -> Result<Node, MonorubyErr> {
        let loc = location_to_loc(&node.location());
        let body_loc = match node.statements() {
            Some(s) => location_to_loc(&s.location()),
            None => loc,
        };
        let body = match node.statements() {
            Some(s) => self.lower_statements_compact(&s, body_loc)?,
            None => Node {
                kind: NodeKind::Nil,
                loc: body_loc,
            },
        };

        let mut rescue_entries: Vec<crate::ast::RescueEntry> = Vec::new();
        if let Some(first) = node.rescue_clause() {
            let mut current = first;
            loop {
                rescue_entries.push(self.lower_rescue_entry(&current)?);
                match current.subsequent() {
                    Some(next) => current = next,
                    None => break,
                }
            }
        }

        let else_ = match node.else_clause() {
            Some(e) => {
                let inner = e.statements();
                Some(Box::new(self.lower_optional_statements(
                    inner.as_ref(),
                    location_to_loc(&e.location()),
                )?))
            }
            None => None,
        };
        let ensure = match node.ensure_clause() {
            Some(e) => {
                let inner = e.statements();
                Some(Box::new(self.lower_optional_statements(
                    inner.as_ref(),
                    location_to_loc(&e.location()),
                )?))
            }
            None => None,
        };

        Ok(Node {
            kind: NodeKind::Begin {
                body: Box::new(body),
                rescue: rescue_entries,
                else_,
                ensure,
            },
            loc,
        })
    }

    pub(super) fn lower_rescue_entry(
        &mut self,
        node: &RescueNode<'pr>,
    ) -> Result<crate::ast::RescueEntry, MonorubyErr> {
        let mut exception_list: Vec<Node> = Vec::new();
        for ex in node.exceptions().iter() {
            exception_list.push(self.lower_node(&ex)?);
        }
        let assign = match node.reference() {
            Some(ref_node) => Some(Box::new(self.lower_assign_target(&ref_node)?)),
            None => None,
        };
        let body_loc = match node.statements() {
            Some(s) => location_to_loc(&s.location()),
            None => location_to_loc(&node.location()),
        };
        let body = match node.statements() {
            Some(s) => self.lower_statements_compact(&s, body_loc)?,
            None => Node {
                kind: NodeKind::Nil,
                loc: body_loc,
            },
        };
        Ok(crate::ast::RescueEntry {
            exception_list,
            assign,
            body: Box::new(body),
        })
    }

    /// Lower a `StatementsNode` body so that single-statement bodies
    /// inline as the bare expression (matching ruruby's convention)
    /// and multi-statement bodies become a `CompStmt`.
    pub(super) fn lower_statements_compact(
        &mut self,
        node: &StatementsNode<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        let mut stmts = self.lower_statements_into_vec(node)?;
        Ok(match stmts.len() {
            0 => Node {
                kind: NodeKind::Nil,
                loc,
            },
            1 => stmts.pop().unwrap(),
            _ => Node {
                kind: NodeKind::CompStmt(stmts),
                loc,
            },
        })
    }

    /// Build the value carried by a `return` / `break` / `next`.
    /// ruruby's shape is:
    ///   - 0 args         -> `Nil`
    ///   - 1 non-splat    -> bare expr
    ///   - 1 splat        -> `Array([Splat(...)])` (wrapped, NOT bare)
    ///   - n>=2           -> `Array([...])`
    /// Wrapping the lone-splat case keeps bytecodegen from feeding a
    /// raw `Splat(...)` into the value-producing path (which it
    /// rejects as `unsupported lhs Splat(...)`); the array shape is
    /// flattened at runtime. Ruby semantics: `return *x` returns
    /// `[*x]`, which matches.
    pub(super) fn lower_jump_value(
        &mut self,
        args: Option<prism::ArgumentsNode<'pr>>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        let mut values: Vec<Node> = Vec::new();
        if let Some(arglist) = args {
            for arg in arglist.arguments().iter() {
                values.push(self.lower_node(&arg)?);
            }
        }
        Ok(jump_value_node(values, loc))
    }

    pub(super) fn lower_return(&mut self, node: &ReturnNode<'pr>) -> Result<Node, MonorubyErr> {
        let loc = location_to_loc(&node.location());
        let has_args = node.arguments().is_some();
        let mut values: Vec<Node> = Vec::new();
        if let Some(arglist) = node.arguments() {
            for arg in arglist.arguments().iter() {
                values.push(self.lower_node(&arg)?);
            }
        }
        let inner = jump_value_node(values, loc);
        let ret = Node {
            kind: NodeKind::Return(Box::new(inner)),
            loc,
        };
        // `return <arg>` directly at a script file's top level (not
        // inside a def/block/class; if/begin are fine): CRuby warns —
        // the value is discarded — at *runtime*, only when the return
        // actually executes, with a path-only (no line) prefix, at
        // the default warning level (silenced by -W0). Desugar to
        //   (__warn_toplevel_return("<path>"); return <arg>)
        // so the enclosing control flow gates the warning naturally.
        if self.prism_scope_level == 0 && !self.eval_parse && has_args {
            let warn_call = Node::new_fcall(
                "__warn_toplevel_return".to_string(),
                crate::ast::ArgList {
                    args: vec![Node {
                        kind: NodeKind::String(self.path.clone()),
                        loc,
                    }],
                    ..Default::default()
                },
                false,
                loc,
            );
            return Ok(Node::new_comp_stmt(vec![warn_call, ret], loc));
        }
        Ok(ret)
    }
}
