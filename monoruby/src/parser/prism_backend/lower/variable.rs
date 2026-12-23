//!
//! Variables and constants: reads, writes, operator assignments and
//! multiple assignment.
//!

use super::*;

impl<'pr> Lowerer<'pr> {
    pub(super) fn lower_local_var_read(&mut self, node: &LocalVariableReadNode<'pr>) -> Result<Node, MonorubyErr> {
        let name = self.constant_name(&node.name())?;
        Ok(Node {
            kind: NodeKind::LocalVar(self.adjust_lvar_depth(node.depth() as usize, &name), name),
            loc: location_to_loc(&node.location()),
        })
    }

    pub(super) fn lower_local_var_write(
        &mut self,
        node: &LocalVariableWriteNode<'pr>,
    ) -> Result<Node, MonorubyErr> {
        let name = self.constant_name(&node.name())?;
        let depth = self.adjust_lvar_depth(node.depth() as usize, &name);
        let target = Node {
            kind: NodeKind::LocalVar(depth, name),
            loc: location_to_loc(&node.name_loc()),
        };
        let value = self.lower_node(&node.value())?;
        Ok(Node {
            kind: NodeKind::MulAssign(vec![target], vec![value]),
            loc: location_to_loc(&node.location()),
        })
    }

    pub(super) fn lower_constant_read(&self, node: &ConstantReadNode<'pr>) -> Result<Node, MonorubyErr> {
        Ok(Node {
            kind: NodeKind::Const(Box::new(ConstInfo {
                toplevel: false,
                parent: None,
                prefix: vec![],
                name: self.constant_name(&node.name())?,
            })),
            loc: location_to_loc(&node.location()),
        })
    }

    pub(super) fn lower_constant_path(&mut self, node: &ConstantPathNode<'pr>) -> Result<Node, MonorubyErr> {
        self.lower_const_chain(&node.as_node())
    }

    /// Flatten a `ConstantPathNode` chain (or the leaf `ConstantReadNode`
    /// it terminates on) into ruruby's `Const { toplevel, parent,
    /// prefix, name }` representation. Pure constant-only chains like
    /// `A::B::C` flatten into `prefix: ["A", "B"], name: "C"`. Chains
    /// rooted at `::` flatten with `toplevel: true`. Chains rooted at
    /// a non-constant expression (e.g. `expr::C`) become
    /// `parent: Some(<lowered expr>)`.
    /// Lower a `ConstantReadNode` / `ConstantPathNode` into the
    /// `Const { toplevel, parent, prefix, name }` shape ruruby uses
    /// for constant references. The Prism grammar guarantees every
    /// caller that types this signature receives a constant path
    /// node, so a non-constant root would be a parser bug — we
    /// surface that as a `SyntaxError` rather than silently returning
    /// a non-Const node.
    pub(super) fn lower_const_chain(&mut self, node: &prism::Node<'pr>) -> Result<Node, MonorubyErr> {
        let loc = location_to_loc(&node.location());
        let chain = self
            .collect_const_chain(node)?
            .ok_or_else(|| self.unsupported_node("non-constant constant path prefix", loc))?;
        Ok(Node {
            kind: NodeKind::Const(Box::new(ConstInfo {
                toplevel: chain.toplevel,
                parent: chain.parent,
                prefix: chain.prefix,
                name: chain.name,
            })),
            loc,
        })
    }

    /// `Ok(Some(_))` — chain successfully assembled (purely
    /// constant, or rooted in a value expression that we lowered
    /// into `parent`). `Ok(None)` — the input itself isn't a
    /// constant node, so a caller in a place that *also* accepts
    /// arbitrary expressions (e.g. `class expr::C` base, or `m::Foo`
    /// in a write target) should fall back to a regular value
    /// lowering.
    pub(super) fn collect_const_chain(
        &mut self,
        node: &prism::Node<'pr>,
    ) -> Result<Option<ConstChain>, MonorubyErr> {
        // `A::B::C::…` nests to the left, one activation per `::`.
        crate::machine_stack::check()?;
        match node {
            prism::Node::ConstantReadNode { .. } => {
                let n = node.as_constant_read_node().unwrap();
                Ok(Some(ConstChain {
                    toplevel: false,
                    parent: None,
                    prefix: vec![],
                    name: self.constant_name(&n.name())?,
                }))
            }
            prism::Node::ConstantPathNode { .. } => {
                let n = node.as_constant_path_node().unwrap();
                let name = match n.name() {
                    Some(id) => self.constant_name(&id)?,
                    None => {
                        return Err(self.unsupported_node(
                            "constant path missing name",
                            location_to_loc(&node.location()),
                        ));
                    }
                };
                match n.parent() {
                    None => Ok(Some(ConstChain {
                        toplevel: true,
                        parent: None,
                        prefix: vec![],
                        name,
                    })),
                    Some(p) => match self.collect_const_chain(&p)? {
                        Some(mut inner) => {
                            // Slide the inner leaf into `prefix`,
                            // replace with `name`. Same mutation in
                            // both the pure-constant case and the
                            // already-non-const-rooted case.
                            inner.prefix.push(std::mem::take(&mut inner.name));
                            inner.name = name;
                            Ok(Some(inner))
                        }
                        // Non-constant parent: lower it as a value
                        // expression and root the chain on it.
                        None => {
                            let parent_node = self.lower_node(&p)?;
                            Ok(Some(ConstChain {
                                toplevel: false,
                                parent: Some(Box::new(parent_node)),
                                prefix: vec![],
                                name,
                            }))
                        }
                    },
                }
            }
            // Anything else: signal "not a constant chain" so the
            // caller falls back to a value lowering.
            _ => Ok(None),
        }
    }

    /// `return` (no value) -> `Return(Nil)`.
    /// `return x` -> `Return(<x>)`.
    /// `return x, y` -> `Return(Array([x, y], is_const))` (matching the
    /// shape ruruby-parse produces — it always wraps the multi-value
    /// case in an Array).
    /// Generic helper for `InstanceVariableReadNode` / `GlobalVariableReadNode`,
    /// both of which carry an interned `name` (already including the
    /// `@`/`$` sigil) plus a location. The same `Const` / `Param` /
    /// `Splat` shape is built by passing the appropriate `NodeKind`
    /// variant constructor.
    pub(super) fn lower_named_var_read(
        &self,
        kind: fn(String) -> NodeKind,
        name: &ConstantId<'pr>,
        loc: &Location<'pr>,
    ) -> Result<Node, MonorubyErr> {
        Ok(Node {
            kind: kind(self.constant_name(name)?),
            loc: location_to_loc(loc),
        })
    }

    pub(super) fn lower_named_var_write(
        &mut self,
        kind: fn(String) -> NodeKind,
        name: &ConstantId<'pr>,
        name_loc: &Location<'pr>,
        value: &prism::Node<'pr>,
        full_loc: &Location<'pr>,
    ) -> Result<Node, MonorubyErr> {
        let target = Node {
            kind: kind(self.constant_name(name)?),
            loc: location_to_loc(name_loc),
        };
        let value = self.lower_node(value)?;
        Ok(Node {
            kind: NodeKind::MulAssign(vec![target], vec![value]),
            loc: location_to_loc(full_loc),
        })
    }

    /// shape used as the target of `obj.attr += ...` / `obj.attr ||=
    /// ...`. This mirrors what ruruby's parser does for the LHS of an
    /// attribute op-assign — bytecodegen later rewrites the call into
    /// the corresponding setter (`attr=`) when it emits the
    /// assignment.
    pub(super) fn build_attr_target(
        &mut self,
        receiver: Option<&prism::Node<'pr>>,
        read_name: &ConstantId<'pr>,
        safe_nav: bool,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        let recv = receiver.ok_or(self.unsupported_node("attr op-assign without receiver", loc))?;
        let receiver_node = self.lower_node(recv)?;
        let method = self.constant_name(read_name)?;
        Ok(Node {
            kind: NodeKind::MethodCall {
                receiver: Box::new(receiver_node),
                method,
                arglist: Box::new(crate::ast::ArgList::default()),
                safe_nav,
            },
            loc,
        })
    }

    /// Build the `Index { base, index }` shape used as the target of
    /// `a[i] += ...` / `a[i] ||= ...` / `a[i, j] = ...`. Shared
    /// between the operator-write nodes, the multi-assign LHS path
    /// (via `IndexTargetNode`), and the `[]` / `[]=` short-form
    /// detected inside `lower_call`.
    pub(super) fn build_index_target(
        &mut self,
        receiver: Option<&prism::Node<'pr>>,
        args: Option<&prism::ArgumentsNode<'pr>>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        let recv = receiver.ok_or(self.unsupported_node("index target without receiver", loc))?;
        let base = self.lower_node(recv)?;
        let mut index: Vec<Node> = Vec::new();
        if let Some(a) = args {
            for arg in a.arguments().iter() {
                index.push(self.lower_node(&arg)?);
            }
        }
        Ok(Node {
            kind: NodeKind::Index {
                base: Box::new(base),
                index,
            },
            loc,
        })
    }

    /// `target OP= value` -> `AssignOp(BinOp, target, value)`.
    /// Used for the `*OperatorWriteNode` family (the `+=`, `-=`, ...
    /// shapes). The operator name comes back from Prism as the bare
    /// op (`"+"`, `"-"`, ...); we route it through the existing
    /// `binop_from_name` table.
    pub(super) fn build_op_assign(
        &mut self,
        target: Node,
        op_id: &ConstantId<'pr>,
        value: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        let op_name = self.constant_name(op_id)?;
        let op = binop_from_name(&op_name)
            .ok_or(self.unsupported_node("unknown op-assign operator", loc))?;
        let value = self.lower_node(value)?;
        Ok(Node {
            kind: NodeKind::AssignOp(op, Box::new(target), Box::new(value)),
            loc,
        })
    }

    /// `target ||= value` -> `AssignOp(LOr, target, value)` and likewise
    /// for `&&=` -> `LAnd`. Prism reports these via `*OrWriteNode` /
    /// `*AndWriteNode`. Routing them through `AssignOp` (rather than a
    /// `BinOp(LOr, target, MulAssign([target], [value]))` wrapper) lets
    /// bytecodegen evaluate an attribute/index receiver exactly once for
    /// both the read and the conditional write — the wrapper form
    /// re-evaluated the receiver, so `a[side_effect] ||= v` ran the index
    /// twice. Bytecodegen still short-circuits: the setter fires only when
    /// the current value is falsy (`||=`) / truthy (`&&=`).
    pub(super) fn build_short_circuit_assign(
        &mut self,
        op: BinOp,
        target: Node,
        value: &prism::Node<'pr>,
        loc: Loc,
    ) -> Result<Node, MonorubyErr> {
        let value = self.lower_node(value)?;
        Ok(Node {
            kind: NodeKind::AssignOp(op, Box::new(target), Box::new(value)),
            loc,
        })
    }

    /// `a, b = 1, 2` and friends. Prism's MultiWriteNode keeps three
    /// piece-wise lists (`lefts`, optional `rest`, `rights`); we
    /// concatenate them in source order, wrapping the rest target in
    /// `Splat(...)` to match ruruby's flat shape. The RHS shape is
    /// determined by the ArrayNode wrapper Prism inserts:
    /// `a, b = 1, 2` -> implicit (no `[`) -> unpack into the
    /// multi-RHS form `[1, 2]`. `a, b = [1, 2]` -> explicit -> single-
    /// element RHS `[Array([1,2])]`. Any non-array RHS (`a, b = c`)
    /// goes in unwrapped as a single-element RHS.
    /// Builds a flat `Vec<Node>` of assign targets from a
    /// `lefts` / optional `rest` / `rights` triple, the shared shape of
    /// both `MultiWriteNode` (top-level `a, b = ...`) and a nested
    /// `MultiTargetNode` (`(b, c)` inside a larger LHS). The rest is
    /// lowered to `Splat(target)` (`*a` / `*` → `Splat(DiscardLhs)`) or
    /// a bare `DiscardLhs` for a trailing-comma `ImplicitRestNode`.
    pub(super) fn lower_target_list(
        &mut self,
        lefts: &[prism::Node<'pr>],
        rest: Option<prism::Node<'pr>>,
        rights: &[prism::Node<'pr>],
    ) -> Result<Vec<Node>, MonorubyErr> {
        let mut lhs: Vec<Node> = Vec::new();
        for n in lefts {
            lhs.push(self.lower_assign_target(n)?);
        }
        if let Some(rest) = rest {
            match rest {
                prism::Node::SplatNode { .. } => {
                    let inner = rest.as_splat_node().unwrap();
                    let rest_loc = location_to_loc(&inner.location());
                    let target = match inner.expression() {
                        Some(e) => self.lower_assign_target(&e)?,
                        // Anonymous splat target `*` swallows the rest
                        // without binding; ruruby uses `DiscardLhs` for
                        // this slot.
                        None => Node {
                            kind: NodeKind::DiscardLhs,
                            loc: rest_loc,
                        },
                    };
                    lhs.push(Node {
                        kind: NodeKind::Splat(Box::new(target)),
                        loc: rest_loc,
                    });
                }
                prism::Node::ImplicitRestNode { .. } => {
                    // `a, b, = arr` — ruruby produces a bare
                    // `DiscardLhs` for the trailing slot, NOT
                    // `Splat(DiscardLhs)`. Wrapping it in `Splat`
                    // turns the slot into a rest-position with no
                    // matching register, which corrupts
                    // `ExpandArray`'s output (e.g. `len=1, rest_pos=1`
                    // for `os, = arch`).
                    let rest_loc = location_to_loc(&rest.location());
                    lhs.push(Node {
                        kind: NodeKind::DiscardLhs,
                        loc: rest_loc,
                    });
                }
                other => return Err(self.unsupported("multi-write rest", &other)),
            }
        }
        for n in rights {
            lhs.push(self.lower_assign_target(n)?);
        }
        Ok(lhs)
    }

    pub(super) fn lower_multi_write(&mut self, node: &MultiWriteNode<'pr>) -> Result<Node, MonorubyErr> {
        let loc = location_to_loc(&node.location());
        let lefts: Vec<_> = node.lefts().iter().collect();
        let rights: Vec<_> = node.rights().iter().collect();
        let lhs = self.lower_target_list(&lefts, node.rest(), &rights)?;

        let value = node.value();
        let rhs: Vec<Node> = match value {
            prism::Node::ArrayNode { .. } => {
                let arr = value.as_array_node().unwrap();
                let elements = arr.elements();
                let has_splat = elements
                    .iter()
                    .any(|e| matches!(e, prism::Node::SplatNode { .. }));
                if arr.opening_loc().is_none() && !has_splat {
                    // Implicit array (no `[...]`) with no splat: the
                    // source wrote `a, b = 1, 2` and Prism wrapped the
                    // RHS into an ArrayNode for the assignment. Unpack
                    // so each element becomes its own RHS slot,
                    // matching ruruby's `MulAssign(lhs, [v1, v2, ...])`
                    // form.
                    let mut out = Vec::new();
                    for elem in elements.iter() {
                        out.push(self.lower_node(&elem)?);
                    }
                    out
                } else {
                    // Explicit `a, b = [1, 2]` *or* implicit-with-splat
                    // (`a, b = *arg`, `a, b = 1, *rest`): keep the
                    // array as a single RHS so it gets splatted at
                    // runtime. ruruby's parser uses the same single-
                    // `Array` shape for both, with the splat element
                    // preserved inside.
                    let mut elems = Vec::new();
                    for elem in elements.iter() {
                        elems.push(self.lower_node(&elem)?);
                    }
                    let arr_loc = location_to_loc(&arr.location());
                    let is_const = elems.iter().all(|n| is_constant_literal(&n.kind));
                    vec![Node {
                        kind: NodeKind::Array(elems, is_const),
                        loc: arr_loc,
                    }]
                }
            }
            _ => vec![self.lower_node(&value)?],
        };

        Ok(Node {
            kind: NodeKind::MulAssign(lhs, rhs),
            loc,
        })
    }

    /// Lowers a `*TargetNode` (the assignment-LHS variants Prism uses
    /// inside `MultiWriteNode`/`MultiTargetNode`/etc.) onto the same
    /// `Local/Instance/Global/ClassVar/Const` shapes ruruby's parser
    /// would have produced for the LHS. Used by both `MultiWriteNode`
    /// and the rescue-target lowerer.
    pub(super) fn lower_assign_target(&mut self, node: &prism::Node<'pr>) -> Result<Node, MonorubyErr> {
        // `((a, b), c), d = …` nests without passing through `lower_node`.
        crate::machine_stack::check()?;
        let loc = location_to_loc(&node.location());
        Ok(match node {
            prism::Node::LocalVariableTargetNode { .. } => {
                let n = node.as_local_variable_target_node().unwrap();
                Node {
                    kind: {
                        let name = self.constant_name(&n.name())?;
                        let depth = self.adjust_lvar_depth(n.depth() as usize, &name);
                        NodeKind::LocalVar(depth, name)
                    },
                    loc,
                }
            }
            prism::Node::InstanceVariableTargetNode { .. } => {
                let n = node.as_instance_variable_target_node().unwrap();
                Node {
                    kind: NodeKind::InstanceVar(self.constant_name(&n.name())?),
                    loc,
                }
            }
            prism::Node::GlobalVariableTargetNode { .. } => {
                let n = node.as_global_variable_target_node().unwrap();
                Node {
                    kind: NodeKind::GlobalVar(self.constant_name(&n.name())?),
                    loc,
                }
            }
            prism::Node::ClassVariableTargetNode { .. } => {
                let n = node.as_class_variable_target_node().unwrap();
                Node {
                    kind: NodeKind::ClassVar(self.constant_name(&n.name())?),
                    loc,
                }
            }
            prism::Node::ConstantTargetNode { .. } => {
                let n = node.as_constant_target_node().unwrap();
                Node {
                    kind: NodeKind::Const(Box::new(ConstInfo {
                        toplevel: false,
                        parent: None,
                        prefix: vec![],
                        name: self.constant_name(&n.name())?,
                    })),
                    loc,
                }
            }
            prism::Node::IndexTargetNode { .. } => {
                let n = node.as_index_target_node().unwrap();
                if n.block().is_some() {
                    return Err(self.unsupported_node("index target with block argument", loc));
                }
                let recv = n.receiver();
                self.build_index_target(Some(&recv), n.arguments().as_ref(), loc)?
            }
            prism::Node::ConstantPathTargetNode { .. } => {
                // Same logical shape as ConstantPathNode used in a
                // read context — flatten through `collect_const_chain`
                // by reading the parent chain plus this target's name.
                let n = node.as_constant_path_target_node().unwrap();
                let name = match n.name() {
                    Some(id) => self.constant_name(&id)?,
                    None => {
                        return Err(self.unsupported_node("constant path target missing name", loc));
                    }
                };
                let chain = match n.parent() {
                    None => ConstChain {
                        toplevel: true,
                        parent: None,
                        prefix: vec![],
                        name,
                    },
                    Some(p) => match self.collect_const_chain(&p)? {
                        // A constant chain, possibly already rooted on a
                        // non-constant base (`(expr)::A::B`): slide the inner
                        // leaf into `prefix` and take this target's name,
                        // exactly as the read-side `collect_const_chain` does.
                        Some(mut inner) => {
                            inner.prefix.push(std::mem::take(&mut inner.name));
                            inner.name = name;
                            inner
                        }
                        // `(expr)::A = value` — a non-constant prefix. Lower
                        // it as an ordinary expression and use it as the
                        // constant's base scope (bytecodegen evaluates it),
                        // mirroring the read-side `ConstantPathNode` path.
                        None => ConstChain {
                            toplevel: false,
                            parent: Some(Box::new(self.lower_node(&p)?)),
                            prefix: vec![],
                            name,
                        },
                    },
                };
                Node {
                    kind: NodeKind::Const(Box::new(ConstInfo {
                        toplevel: chain.toplevel,
                        parent: chain.parent,
                        prefix: chain.prefix,
                        name: chain.name,
                    })),
                    loc,
                }
            }
            prism::Node::CallTargetNode { .. } => {
                // `recv.attr = value` form embedded in a multi-write
                // (`obj.x, obj.y = 1, 2`). Prism normalises this to
                // a `CallTargetNode { receiver, name }` whose `name`
                // is the *setter* identifier (`x=`); ruruby instead
                // produces a getter-shaped `MethodCall { receiver,
                // method, arglist: empty, safe_nav }` carrying just
                // the reader (`x`). Bytecodegen pattern-matches that
                // exact shape in `eval_lvalue` and emits the
                // corresponding `attr=` setter call when the
                // assignment runs — so we strip the trailing `=`
                // here.
                let n = node.as_call_target_node().unwrap();
                let receiver = self.lower_node(&n.receiver())?;
                let raw = self.constant_name(&n.name())?;
                let method = raw.strip_suffix('=').unwrap_or(&raw).to_owned();
                Node {
                    kind: NodeKind::MethodCall {
                        receiver: Box::new(receiver),
                        method,
                        arglist: Box::new(crate::ast::ArgList::default()),
                        safe_nav: n.is_safe_navigation(),
                    },
                    loc,
                }
            }
            // Nested destructure (`(a, (b, c)) = ...`): Prism nests a
            // `MultiTargetNode` inside the LHS. Lower its own
            // lefts/rest/rights recursively and wrap in
            // `MulAssignNested`, which bytecodegen expands with a
            // chained `ExpandArray`.
            prism::Node::MultiTargetNode { .. } => {
                let mt = node.as_multi_target_node().unwrap();
                let lefts: Vec<_> = mt.lefts().iter().collect();
                let rights: Vec<_> = mt.rights().iter().collect();
                let targets = self.lower_target_list(&lefts, mt.rest(), &rights)?;
                Node {
                    kind: NodeKind::MulAssignNested(targets),
                    loc,
                }
            }
            other => return Err(self.unsupported("assign target", &other)),
        })
    }

    pub(super) fn lower_constant_write(&mut self, node: &ConstantWriteNode<'pr>) -> Result<Node, MonorubyErr> {
        let loc = location_to_loc(&node.location());
        let name = self.constant_name(&node.name())?;
        let target = Node {
            kind: NodeKind::Const(Box::new(ConstInfo {
                toplevel: false,
                parent: None,
                prefix: vec![],
                name,
            })),
            loc: location_to_loc(&node.name_loc()),
        };
        let value = self.lower_node(&node.value())?;
        Ok(Node {
            kind: NodeKind::MulAssign(vec![target], vec![value]),
            loc,
        })
    }
}
