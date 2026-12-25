//!
//! Pattern matching (`case` / `in`).
//!

use super::*;

impl<'pr> Lowerer<'pr> {
    // ----------------------------------------------------------------
    // Pattern matching (`case/in`, `expr => pat`, `expr in pat`)
    //
    // Desugared entirely into the core AST: `===` dispatch for value
    // patterns, `deconstruct` / `deconstruct_keys` calls for array and
    // hash patterns, local assignments for bindings, and
    // `raise NoMatchingPatternError` for exhaustion. Each pattern
    // compiles to a boolean expression (side-effecting bindings on the
    // way), so the whole construct becomes an if/elsif chain and JITs
    // like ordinary code — no VM support needed.
    // ----------------------------------------------------------------

    pub(super) fn lower_case_match(
        &mut self,
        n: &prism::CaseMatchNode<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        let subj_name = self.pm_temp_name();
        let cache_name = self.pm_temp_name();
        let subject = pm_lvar(&subj_name, loc);
        // `case/in` always has a predicate (a case-less `case` cannot
        // have `in` branches).
        let predicate = n.predicate().unwrap();
        let subj_assign = pm_assign(pm_lvar(&subj_name, loc), self.lower_node(&predicate)?);
        // Reset the per-case `deconstruct` cache: the hidden local
        // survives across executions of an enclosing loop.
        let cache_reset = pm_assign(pm_lvar(&cache_name, loc), Node::new_nil(loc));
        let conditions: Vec<_> = n.conditions().iter().collect();
        // A single `in` with no `else` is a single-pattern match: CRuby
        // says why it failed.
        let failure =
            (conditions.len() == 1 && n.else_clause().is_none()).then(|| self.pm_temp_name());
        let chain = match n.else_clause() {
            Some(e) => {
                let stmts = e.statements();
                self.lower_optional_statements(stmts.as_ref(), location_to_loc(&e.location()))?
            }
            None => pm_raise_no_matching_pattern(&subject, failure.as_deref(), loc),
        };
        let location = n.location();
        let mut chain = self.mark_branch(
            chain,
            crate::parser::branch_kind::CASE_MATCH,
            &location,
            conditions.len() as u8,
        );
        chain = self.with_pm_failure(failure.clone(), |this| {
            this.lower_case_match_branches(conditions, &subject, &cache_name, chain, &location)
        })?;
        let mut stmts = vec![subj_assign, cache_reset];
        stmts.push(chain);
        Ok(Node::new_comp_stmt(stmts, loc))
    }

    /// Runs *f* with [`Lowerer::pm_failure`] set to *failure*.
    pub(super) fn with_pm_failure<T>(
        &mut self,
        failure: Option<String>,
        f: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let saved = std::mem::replace(&mut self.pm_failure, failure);
        let result = f(self);
        self.pm_failure = saved;
        result
    }

    /// *check*, which in a single-pattern match leaves in
    /// [`Lowerer::pm_failure`] what failed: `check || (%f = [:kind,
    /// *values]; false)`. `Array#__pattern_error` (builtins/exception.rb)
    /// makes the message of it. That is out of line because these bodies
    /// are inlined by their size, whether or not the match ever fails.
    fn pm_check(&self, check: Node, kind: &str, values: Vec<Node>, loc: Loc) -> Node {
        let Some(name) = &self.pm_failure else {
            return check;
        };
        let mut failure = vec![Node::new_symbol(kind.to_string(), loc)];
        failure.extend(values);
        let record = pm_assign(pm_lvar(name, loc), Node::new_array(failure, loc));
        pm_or(
            check,
            Node::new_comp_stmt(vec![record, Node::new_bool(false, loc)], loc),
        )
    }

    /// `pattern === subject` for a pattern that is an expression.
    fn pm_value_check(
        &mut self,
        pattern: &prism::Node<'pr>,
        subject: &Node,
    ) -> Result<Node, MonorubyErr> {
        let loc = location_to_loc(&pattern.location());
        let value = self.lower_node(pattern)?;
        if self.pm_failure.is_none() {
            return Ok(pm_teq(value, subject.clone()));
        }
        // The message shows the pattern's value: read again where that is
        // the same, and kept in a hidden local where it is evaluated.
        let (test, shown) = if is_plain_value(pattern) {
            let shown = self.lower_node(pattern)?;
            (pm_teq(value, subject.clone()), shown)
        } else {
            let name = self.pm_temp_name();
            let keep = pm_assign(pm_lvar(&name, loc), value);
            let test = pm_teq(pm_lvar(&name, loc), subject.clone());
            (
                Node::new_comp_stmt(vec![keep, test], loc),
                pm_lvar(&name, loc),
            )
        };
        Ok(self.pm_check(test, "===", vec![shown, subject.clone()], loc))
    }

    /// `subject.respond_to?(method)`.
    fn pm_respond_to_check(&self, subject: &Node, method: &str, loc: Loc) -> Node {
        let check = pm_respond_to(subject, method, loc);
        self.pm_check(check, method, vec![subject.clone()], loc)
    }

    /// The length of the deconstructed Array *d* against that of the
    /// pattern, *expected* or (*at_least*) more.
    fn pm_length_check(&self, d: &Node, expected: i64, at_least: bool, loc: Loc) -> Node {
        let size = Node::new_mcall_noarg(d.clone(), "size".to_string(), false, loc);
        let (cmp, kind) = if at_least {
            (CmpKind::Ge, "size+")
        } else {
            (CmpKind::Eq, "size")
        };
        let expected = Node::new_integer(expected, loc);
        let check = Node::new_binop(BinOp::Cmp(cmp), size, expected.clone());
        self.pm_check(check, kind, vec![d.clone(), expected], loc)
    }

    pub(super) fn lower_case_match_branches(
        &mut self,
        conditions: Vec<prism::Node<'pr>>,
        subject: &Node,
        cache_name: &str,
        mut chain: Node,
        location: &prism::Location<'_>,
    ) -> Result<Node, MonorubyErr> {
        let subject = subject.clone();
        let cache_name = cache_name.to_string();
        for (arm, c) in conditions.into_iter().enumerate().rev() {
            let in_node = match &c {
                prism::Node::InNode { .. } => c.as_in_node().unwrap(),
                other => return Err(self.unsupported("case/in branch", other)),
            };
            let branch_loc = location_to_loc(&c.location());
            let pattern = in_node.pattern();
            let mut cond = self.lower_in_pattern(&pattern, &subject, Some(&cache_name))?;
            if let Some((guard, positive)) = split_pattern_guard(&pattern) {
                let mut g = self.lower_node(&guard)?;
                if !positive {
                    g = Node::new_unop(UnOp::Not, g, location_to_loc(&guard.location()));
                }
                let g = self.pm_check(g, "guard", vec![], branch_loc);
                cond = pm_and(cond, g);
            }
            let body = match in_node.statements() {
                Some(s) => {
                    let body_loc = location_to_loc(&s.location());
                    self.lower_statements_compact(&s, body_loc)?
                }
                None => Node::new_nil(branch_loc),
            };
            let body = self.mark_branch(
                body,
                crate::parser::branch_kind::CASE_MATCH,
                location,
                arm as u8,
            );
            chain = Node::new_if(cond, body, chain, branch_loc);
        }
        Ok(chain)
    }

    /// Lower an `in` clause's pattern, skipping over a guard wrapper
    /// (handled separately by the caller).
    pub(super) fn lower_in_pattern(
        &mut self,
        pattern: &prism::Node<'pr>,
        subject: &Node,
        cache: Option<&str>,
    ) -> Result<Node, MonorubyErr> {
        match pattern_guard_body(pattern) {
            Some(inner) => self.lower_pattern(&inner, subject, cache),
            None => self.lower_pattern(pattern, subject, cache),
        }
    }

    /// Compile one pattern against `subject` (a re-readable expression:
    /// a hidden local or an element access) into a boolean expression.
    /// `cache` names the per-case hidden local memoizing the top-level
    /// subject's `deconstruct` result across branches (CRuby calls
    /// `#deconstruct` once per case subject but `#deconstruct_keys`
    /// per pattern).
    pub(super) fn lower_pattern(
        &mut self,
        pat: &prism::Node<'pr>,
        subject: &Node,
        cache: Option<&str>,
    ) -> Result<Node, MonorubyErr> {
        // A pattern nests without passing through `lower_node`.
        crate::machine_stack::check()?;
        let loc = location_to_loc(&pat.location());
        Ok(match pat {
            prism::Node::ArrayPatternNode { .. } => {
                let n = pat.as_array_pattern_node().unwrap();
                self.lower_array_pattern(&n, subject, cache, loc)?
            }
            prism::Node::FindPatternNode { .. } => {
                let n = pat.as_find_pattern_node().unwrap();
                self.lower_find_pattern(&n, subject, cache, loc)?
            }
            prism::Node::HashPatternNode { .. } => {
                let n = pat.as_hash_pattern_node().unwrap();
                self.lower_hash_pattern(&n, subject, loc)?
            }
            prism::Node::CapturePatternNode { .. } => {
                // `pat => name` — match, then bind.
                let n = pat.as_capture_pattern_node().unwrap();
                let matched = self.lower_pattern(&n.value(), subject, cache)?;
                let target = self.lower_assign_target(&n.target().as_node())?;
                pm_and(matched, pm_bind(target, subject.clone(), loc))
            }
            prism::Node::AlternationPatternNode { .. } => {
                let n = pat.as_alternation_pattern_node().unwrap();
                // Where the left side fails, the right one has the last word.
                let left = n.left();
                let l =
                    self.with_pm_failure(None, |this| this.lower_pattern(&left, subject, cache))?;
                let r = self.lower_pattern(&n.right(), subject, cache)?;
                pm_or(l, r)
            }
            prism::Node::PinnedVariableNode { .. } => {
                let n = pat.as_pinned_variable_node().unwrap();
                self.pm_value_check(&n.variable(), subject)?
            }
            prism::Node::PinnedExpressionNode { .. } => {
                let n = pat.as_pinned_expression_node().unwrap();
                self.pm_value_check(&n.expression(), subject)?
            }
            prism::Node::LocalVariableTargetNode { .. } => {
                // `in name` — binds unconditionally.
                let target = self.lower_assign_target(pat)?;
                pm_bind(target, subject.clone(), loc)
            }
            prism::Node::ImplicitNode { .. } => {
                let n = pat.as_implicit_node().unwrap();
                self.lower_pattern(&n.value(), subject, cache)?
            }
            // `in (1 | 2)`: a group. prism has the pattern itself for its
            // body, not statements.
            prism::Node::ParenthesesNode { .. } => {
                let n = pat.as_parentheses_node().unwrap();
                match n.body() {
                    Some(body) => self.lower_pattern(&body, subject, cache)?,
                    None => return Err(self.unsupported("pattern", pat)),
                }
            }
            // Value pattern: any literal/const/range/regexp/pin —
            // `pattern === subject`.
            _ => self.pm_value_check(pat, subject)?,
        })
    }

    /// `subject.deconstruct` with the TypeError contract, optionally
    /// memoized in the per-case cache local. Produces a check node
    /// that assigns the hidden local `d_name` and evaluates truthy
    /// (or raises TypeError).
    pub(super) fn pm_deconstructed(
        &mut self,
        subject: &Node,
        d_name: &str,
        cache: Option<&str>,
        loc: Loc,
    ) -> Node {
        let decon = Node::new_mcall_noarg(subject.clone(), "deconstruct".to_string(), false, loc);
        let type_check = |d: Node| {
            Node::new_if(
                pm_teq(pm_const("Array", loc), d),
                Node::new_bool(true, loc),
                pm_raise_type_error("deconstruct must return Array", loc),
                loc,
            )
        };
        match cache {
            Some(c) => {
                // if %cache.nil?
                //   %d = subject.deconstruct
                //   (TypeError check)
                //   %cache = %d
                // else
                //   %d = %cache
                // end
                // true
                let fill = Node::new_comp_stmt(
                    vec![
                        pm_assign(pm_lvar(d_name, loc), decon),
                        type_check(pm_lvar(d_name, loc)),
                        pm_assign(pm_lvar(c, loc), pm_lvar(d_name, loc)),
                    ],
                    loc,
                );
                let reuse = pm_assign(pm_lvar(d_name, loc), pm_lvar(c, loc));
                Node::new_comp_stmt(
                    vec![
                        Node::new_if(
                            Node::new_mcall_noarg(pm_lvar(c, loc), "nil?".to_string(), false, loc),
                            fill,
                            reuse,
                            loc,
                        ),
                        Node::new_bool(true, loc),
                    ],
                    loc,
                )
            }
            None => Node::new_comp_stmt(
                vec![
                    pm_assign(pm_lvar(d_name, loc), decon),
                    type_check(pm_lvar(d_name, loc)),
                ],
                loc,
            ),
        }
    }

    pub(super) fn lower_array_pattern(
        &mut self,
        n: &prism::ArrayPatternNode<'pr>,
        subject: &Node,
        cache: Option<&str>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        let mut checks: Vec<Node> = vec![];
        if let Some(c) = n.constant() {
            checks.push(self.pm_value_check(&c, subject)?);
        }
        checks.push(self.pm_respond_to_check(subject, "deconstruct", loc));
        let d_name = self.pm_temp_name();
        checks.push(self.pm_deconstructed(subject, &d_name, cache, loc));
        let d = |loc| pm_lvar(&d_name, loc);
        let req_len = n.requireds().iter().count();
        let posts_len = n.posts().iter().count();
        let fixed = (req_len + posts_len) as i64;
        let has_rest = n.rest().is_some();
        checks.push(self.pm_length_check(&d(loc), fixed, has_rest, loc));
        for (i, p) in n.requireds().iter().enumerate() {
            let elem = Node::new_array_member(d(loc), vec![Node::new_integer(i as i64, loc)], loc);
            checks.push(self.lower_pattern(&p, &elem, None)?);
        }
        if let Some(rest) = n.rest() {
            // `*name` binds the middle slice; a bare `*` and the
            // trailing-comma `ImplicitRestNode` just allow extra
            // elements.
            if let prism::Node::SplatNode { .. } = &rest {
                let sp = rest.as_splat_node().unwrap();
                if let Some(expr) = sp.expression() {
                    let target = self.lower_assign_target(&expr)?;
                    let size =
                        Node::new_mcall_noarg(d(loc), "size".to_string(), false, loc);
                    let slice_len = Node::new_binop(
                        BinOp::Sub,
                        size,
                        Node::new_integer(fixed, loc),
                    );
                    let slice = Node::new_array_member(
                        d(loc),
                        vec![Node::new_integer(req_len as i64, loc), slice_len],
                        loc,
                    );
                    checks.push(pm_bind(target, slice, loc));
                }
            }
        }
        for (j, p) in n.posts().iter().enumerate() {
            let size = Node::new_mcall_noarg(d(loc), "size".to_string(), false, loc);
            let idx = Node::new_binop(
                BinOp::Sub,
                size,
                Node::new_integer((posts_len - j) as i64, loc),
            );
            let elem = Node::new_array_member(d(loc), vec![idx], loc);
            checks.push(self.lower_pattern(&p, &elem, None)?);
        }
        Ok(pm_and_all(checks, loc))
    }

    pub(super) fn lower_find_pattern(
        &mut self,
        n: &prism::FindPatternNode<'pr>,
        subject: &Node,
        cache: Option<&str>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        let mut checks: Vec<Node> = vec![];
        if let Some(c) = n.constant() {
            checks.push(self.pm_value_check(&c, subject)?);
        }
        checks.push(self.pm_respond_to_check(subject, "deconstruct", loc));
        let d_name = self.pm_temp_name();
        checks.push(self.pm_deconstructed(subject, &d_name, cache, loc));
        let d = |loc| pm_lvar(&d_name, loc);
        let k = n.requireds().iter().count() as i64;
        if self.pm_failure.is_some() {
            // The loop below asks the same; this is for the reason.
            checks.push(self.pm_length_check(&d(loc), k, true, loc));
        }
        // %i = 0
        // %found = false
        // while %i <= %d.size - K
        //   if (required matches at offset %i)
        //     pre = %d[0, %i]; post = %d[%i + K, %d.size]
        //     %found = true
        //     break
        //   end
        //   %i = %i + 1
        // end
        // %found
        let i_name = self.pm_temp_name();
        let found_name = self.pm_temp_name();
        let i = |loc| pm_lvar(&i_name, loc);
        let found = |loc| pm_lvar(&found_name, loc);
        let mut arm: Vec<Node> = vec![];
        let mut elem_checks: Vec<Node> = vec![];
        for (j, p) in n.requireds().iter().enumerate() {
            let idx = if j == 0 {
                i(loc)
            } else {
                Node::new_binop(BinOp::Add, i(loc), Node::new_integer(j as i64, loc))
            };
            let elem = Node::new_array_member(d(loc), vec![idx], loc);
            // Why an element failed at one offset is not what is reported.
            let check = self.with_pm_failure(None, |this| this.lower_pattern(&p, &elem, None))?;
            elem_checks.push(check);
        }
        if let Some(expr) = n.left().expression() {
            let target = self.lower_assign_target(&expr)?;
            let slice =
                Node::new_array_member(d(loc), vec![Node::new_integer(0, loc), i(loc)], loc);
            arm.push(pm_assign(target, slice));
        }
        {
            // prism >= 2.0 types the trailing splat as a `SplatNode`.
            let sp = n.right();
            if let Some(expr) = sp.expression() {
                let target = self.lower_assign_target(&expr)?;
                let from = Node::new_binop(BinOp::Add, i(loc), Node::new_integer(k, loc));
                let size = Node::new_mcall_noarg(d(loc), "size".to_string(), false, loc);
                let slice = Node::new_array_member(d(loc), vec![from, size], loc);
                arm.push(pm_assign(target, slice));
            }
        }
        arm.push(pm_assign(found(loc), Node::new_bool(true, loc)));
        arm.push(Node {
            kind: NodeKind::Break(Box::new(Node::new_nil(loc))),
            loc,
        });
        let size = Node::new_mcall_noarg(d(loc), "size".to_string(), false, loc);
        let while_cond = Node::new_binop(
            BinOp::Cmp(CmpKind::Le),
            i(loc),
            Node::new_binop(BinOp::Sub, size, Node::new_integer(k, loc)),
        );
        let body = Node::new_comp_stmt(
            vec![
                Node::new_if(
                    pm_and_all(elem_checks, loc),
                    Node::new_comp_stmt(arm, loc),
                    Node::new_nil(loc),
                    loc,
                ),
                pm_assign(
                    i(loc),
                    Node::new_binop(BinOp::Add, i(loc), Node::new_integer(1, loc)),
                ),
            ],
            loc,
        );
        let search = Node::new_comp_stmt(
            vec![
                pm_assign(i(loc), Node::new_integer(0, loc)),
                pm_assign(found(loc), Node::new_bool(false, loc)),
                Node::new_while(while_cond, body, true, loc),
                found(loc),
            ],
            loc,
        );
        checks.push(self.pm_check(search, "find", vec![d(loc)], loc));
        Ok(pm_and_all(checks, loc))
    }

    pub(super) fn lower_hash_pattern(
        &mut self,
        n: &prism::HashPatternNode<'pr>,
        subject: &Node,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        // Collect (symbol-name, value-pattern) pairs first — the keys
        // double as the `deconstruct_keys` argument.
        let mut pairs: Vec<(IdentName, Option<prism::Node<'pr>>)> = vec![];
        for e in n.elements().iter() {
            let assoc = match &e {
                prism::Node::AssocNode { .. } => e.as_assoc_node().unwrap(),
                other => return Err(self.unsupported("hash pattern element", other)),
            };
            let key = assoc.key();
            let name = match &key {
                prism::Node::SymbolNode { .. } => {
                    symbol_name(key.as_symbol_node().unwrap().unescaped())
                }
                other => return Err(self.unsupported("hash pattern key", other)),
            };
            // `a:` alone wraps its implicit binding in ImplicitNode.
            pairs.push((name, Some(assoc.value())));
        }
        // rest: None | AssocSplatNode (`**` / `**rest`) |
        // NoKeywordsParameterNode (`**nil`).
        let mut no_extra_keys = false;
        let mut rest_target: Option<prism::Node<'pr>> = None;
        let mut pass_nil = pairs.is_empty();
        if let Some(rest) = n.rest() {
            match &rest {
                prism::Node::AssocSplatNode { .. } => {
                    let sp = rest.as_assoc_splat_node().unwrap();
                    if let Some(v) = sp.value() {
                        // `**rest` — deconstruct_keys receives nil.
                        rest_target = Some(v);
                        pass_nil = true;
                    }
                    // bare `**` — keys are still passed (CRuby).
                }
                prism::Node::NoKeywordsParameterNode { .. } => {
                    no_extra_keys = true;
                    pass_nil = true;
                }
                other => return Err(self.unsupported("hash pattern rest", other)),
            }
        } else if pairs.is_empty() {
            // `in {}` matches only an empty hash.
            no_extra_keys = true;
        }
        let mut checks: Vec<Node> = vec![];
        if let Some(c) = n.constant() {
            checks.push(self.pm_value_check(&c, subject)?);
        }
        checks.push(self.pm_respond_to_check(subject, "deconstruct_keys", loc));
        let h_name = self.pm_temp_name();
        let h = |loc| pm_lvar(&h_name, loc);
        let keys_arg = if pass_nil {
            Node::new_nil(loc)
        } else {
            Node::new_array(
                pairs
                    .iter()
                    .map(|(name, _)| Node::new_symbol_name(name.clone(), loc))
                    .collect(),
                loc,
            )
        };
        let decon = Node::new_mcall(
            subject.clone(),
            "deconstruct_keys".to_string(),
            crate::ast::ArgList::from_args(vec![keys_arg]),
            false,
            loc,
        );
        checks.push(Node::new_comp_stmt(
            vec![
                pm_assign(h(loc), decon),
                Node::new_if(
                    pm_teq(pm_const("Hash", loc), h(loc)),
                    Node::new_bool(true, loc),
                    pm_raise_type_error("deconstruct_keys must return Hash", loc),
                    loc,
                ),
            ],
            loc,
        ));
        for (name, value) in &pairs {
            let has_key = Node::new_mcall(
                h(loc),
                "key?".to_string(),
                crate::ast::ArgList::from_args(vec![Node::new_symbol_name(name.clone(), loc)]),
                false,
                loc,
            );
            let key = Node::new_symbol_name(name.clone(), loc);
            let has_key = self.pm_check(has_key, "key", vec![h(loc), key], loc);
            checks.push(has_key);
            if let Some(v) = value {
                let elem = Node::new_array_member(
                    h(loc),
                    vec![Node::new_symbol_name(name.clone(), loc)],
                    loc,
                );
                checks.push(self.lower_pattern(v, &elem, None)?);
            }
        }
        if no_extra_keys {
            let check = Node::new_binop(
                BinOp::Cmp(CmpKind::Eq),
                Node::new_mcall_noarg(h(loc), "size".to_string(), false, loc),
                Node::new_integer(pairs.len() as i64, loc),
            );
            let mut values = vec![h(loc)];
            values.extend(
                pairs
                    .iter()
                    .map(|(name, _)| Node::new_symbol_name(name.clone(), loc)),
            );
            checks.push(self.pm_check(check, "rest", values, loc));
        }
        if let Some(target) = rest_target {
            // rest = %h.dup minus the matched keys.
            let target = self.lower_assign_target(&target)?;
            let rest_read = target.clone();
            let mut stmts = vec![pm_assign(
                target,
                Node::new_mcall_noarg(h(loc), "dup".to_string(), false, loc),
            )];
            for (name, _) in &pairs {
                stmts.push(Node::new_mcall(
                    rest_read.clone(),
                    "delete".to_string(),
                    crate::ast::ArgList::from_args(vec![Node::new_symbol_name(name.clone(), loc)]),
                    false,
                    loc,
                ));
            }
            stmts.push(Node::new_bool(true, loc));
            checks.push(Node::new_comp_stmt(stmts, loc));
        }
        Ok(pm_and_all(checks, loc))
    }
}

pub(super) fn pm_lvar(name: &str, loc: Loc) -> Node {
    Node::new_lvar(name.to_string(), 0, loc)
}

pub(super) fn pm_assign(target: Node, value: Node) -> Node {
    Node::new_mul_assign(vec![target], vec![value])
}

/// An unconditional binding as a truthy check: `(target = value; true)`.
pub(super) fn pm_bind(target: Node, value: Node, loc: Loc) -> Node {
    Node::new_comp_stmt(vec![pm_assign(target, value), Node::new_bool(true, loc)], loc)
}

pub(super) fn pm_and(l: Node, r: Node) -> Node {
    Node::new_binop(BinOp::LAnd, l, r)
}

pub(super) fn pm_or(l: Node, r: Node) -> Node {
    Node::new_binop(BinOp::LOr, l, r)
}

pub(super) fn pm_and_all(checks: Vec<Node>, loc: Loc) -> Node {
    let mut it = checks.into_iter();
    match it.next() {
        Some(first) => it.fold(first, pm_and),
        None => Node::new_bool(true, loc),
    }
}

/// `pattern === subject`.
pub(super) fn pm_teq(pattern: Node, subject: Node) -> Node {
    Node::new_binop(BinOp::Cmp(CmpKind::TEq), pattern, subject)
}

/// `::name`: the program may have a constant of that name where the pattern
/// is written.
pub(super) fn pm_const(name: &str, loc: Loc) -> Node {
    Node::new_const(name.to_string(), true, None, vec![], loc)
}

/// `::Kernel.raise(*args)`: `self` may be a BasicObject, or have a `raise`
/// of its own.
fn pm_raise(args: Vec<Node>, loc: Loc) -> Node {
    Node::new_mcall(
        pm_const("Kernel", loc),
        "raise".to_string(),
        crate::ast::ArgList::from_args(args),
        false,
        loc,
    )
}

pub(super) fn pm_respond_to(subject: &Node, method: &str, loc: Loc) -> Node {
    Node::new_mcall(
        subject.clone(),
        "respond_to?".to_string(),
        crate::ast::ArgList::from_args(vec![Node::new_symbol(method.to_string(), loc)]),
        false,
        loc,
    )
}

/// Whether evaluating *pattern* a second time gives the same value and has
/// no effect: a literal, a constant or a variable.
fn is_plain_value(pattern: &prism::Node<'_>) -> bool {
    match pattern {
        prism::Node::RangeNode { .. } => {
            let n = pattern.as_range_node().unwrap();
            [n.left(), n.right()].iter().flatten().all(is_plain_value)
        }
        prism::Node::ConstantPathNode { .. } => pattern
            .as_constant_path_node()
            .unwrap()
            .parent()
            .is_none_or(|parent| is_plain_value(&parent)),
        prism::Node::NilNode { .. }
        | prism::Node::TrueNode { .. }
        | prism::Node::FalseNode { .. }
        | prism::Node::SelfNode { .. }
        | prism::Node::IntegerNode { .. }
        | prism::Node::FloatNode { .. }
        | prism::Node::RationalNode { .. }
        | prism::Node::ImaginaryNode { .. }
        | prism::Node::StringNode { .. }
        | prism::Node::SymbolNode { .. }
        | prism::Node::RegularExpressionNode { .. }
        | prism::Node::ConstantReadNode { .. }
        | prism::Node::LocalVariableReadNode { .. }
        | prism::Node::InstanceVariableReadNode { .. }
        | prism::Node::ClassVariableReadNode { .. }
        | prism::Node::GlobalVariableReadNode { .. } => true,
        _ => false,
    }
}

/// The exhaustion raise. With *failure* (a single-pattern match), the
/// local where the check that failed left what `Array#__pattern_error`
/// makes the exception of.
pub(super) fn pm_raise_no_matching_pattern(
    subject: &Node,
    failure: Option<&str>,
    loc: Loc,
) -> Node {
    let args = match failure {
        Some(failure) => vec![Node::new_mcall(
            pm_lvar(failure, loc),
            "__pattern_error".to_string(),
            crate::ast::ArgList::from_args(vec![subject.clone()]),
            false,
            loc,
        )],
        None => vec![
            pm_const("NoMatchingPatternError", loc),
            Node::new_mcall_noarg(subject.clone(), "inspect".to_string(), false, loc),
        ],
    };
    pm_raise(args, loc)
}

pub(super) fn pm_raise_type_error(msg: &str, loc: Loc) -> Node {
    pm_raise(
        vec![
            pm_const("TypeError", loc),
            Node {
                kind: NodeKind::String(msg.to_string()),
                loc,
            },
        ],
        loc,
    )
}

/// A guard on an `in` clause reaches us as an `IfNode` / `UnlessNode`
/// wrapping the pattern (patterns proper cannot contain conditionals,
/// so the wrapper is unambiguous). Returns the guard predicate and its
/// polarity, if present.
pub(super) fn split_pattern_guard<'pr>(pattern: &prism::Node<'pr>) -> Option<(prism::Node<'pr>, bool)> {
    match pattern {
        prism::Node::IfNode { .. } => {
            let n = pattern.as_if_node().unwrap();
            Some((n.predicate(), true))
        }
        prism::Node::UnlessNode { .. } => {
            let n = pattern.as_unless_node().unwrap();
            Some((n.predicate(), false))
        }
        _ => None,
    }
}

/// The actual pattern inside a guard wrapper (see
/// [`split_pattern_guard`]); `None` when the node is not a guard.
pub(super) fn pattern_guard_body<'pr>(pattern: &prism::Node<'pr>) -> Option<prism::Node<'pr>> {
    let statements = match pattern {
        prism::Node::IfNode { .. } => pattern.as_if_node().unwrap().statements(),
        prism::Node::UnlessNode { .. } => pattern.as_unless_node().unwrap().statements(),
        _ => return None,
    };
    statements.and_then(|s| s.body().iter().next())
}
