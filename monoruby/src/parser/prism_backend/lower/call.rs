//!
//! Method calls, their arguments and blocks.
//!

use super::*;

impl<'pr> Lowerer<'pr> {
    /// `"foo #{expr} bar #@x"` -> `InterpolatedString([String("foo "),
    /// <expr>, String(" bar "), InstanceVar("@x")])`. ruruby drops
    /// embed wrappers entirely: a single-statement `#{...}` inlines
    /// the expression directly, multi-statement `#{a; b}` collapses
    /// into a `CompStmt`. `#@x` / `#$x` / `#@@x` short-form embeds
    /// arrive as `EmbeddedVariableNode`s that we forward to
    /// `lower_node` (which already knows how to lower the variable).
    /// Lowers `begin ... rescue ... else ... ensure ... end` to
    /// ruruby's `Begin { body, rescue, else_, ensure }`. Prism stores
    /// the `rescue` chain as a singly-linked list via
    /// `RescueNode::subsequent`; we walk it and collect each clause
    /// into a `RescueEntry`.
    /// Lowers the `block` slot of a `CallNode` / `SuperNode` — Prism
    /// stores either a literal `BlockNode` (`{ ... }`) or a
    /// `BlockArgumentNode` (`&proc`) there, and ruruby plugs both
    /// into `arglist.block` differentiated by NodeKind. The
    /// anonymous-& form (`foo(&)`) is reported separately via
    /// [`CallBlock::Delegate`] so the caller can flip
    /// `arglist.delegate_block`.
    pub(super) fn lower_call_block(
        &mut self,
        block_node: &prism::Node<'pr>,
    ) -> Result<CallBlock, MonorubyErr> {
        match block_node {
            prism::Node::BlockNode { .. } => {
                let bn = block_node.as_block_node().unwrap();
                Ok(CallBlock::Block(self.lower_block(&bn)?))
            }
            prism::Node::BlockArgumentNode { .. } => {
                let ba = block_node.as_block_argument_node().unwrap();
                match ba.expression() {
                    Some(e) => Ok(CallBlock::Block(self.lower_node(&e)?)),
                    // `foo(&)` — anonymous forward of the outer
                    // method's block.
                    None => Ok(CallBlock::Delegate),
                }
            }
            other => Err(self.unsupported("call block", other)),
        }
    }

    /// Build the `MethodCall { receiver, method, arglist: empty }`
    /// Lower one call-site argument. Routes regular expressions into
    /// `args`, `KeywordHashNode` elements into `kw_args` /
    /// `hash_splat`, and `ForwardingArgumentsNode` (`g(...)`) into the
    /// `forwarding` flag — mirroring the way ruruby's parser flattens
    /// these onto an `ArgList`.
    pub(super) fn collect_call_arg(
        &mut self,
        n: &prism::Node<'pr>,
        args: &mut Vec<Node>,
        kw_args: &mut Vec<(String, Node)>,
        hash_splat: &mut Vec<Node>,
        // Written in step with `hash_splat`: the number of `kw_args`
        // pairs collected before each splat, which is the only record of
        // how the two interleaved in the source (#1407).
        hash_splat_after: &mut Vec<usize>,
        forwarding: &mut bool,
    ) -> Result<(), MonorubyErr> {
        match n {
            // `g(...)` — forward the enclosing method's args.
            prism::Node::ForwardingArgumentsNode { .. } => {
                *forwarding = true;
            }
            // `g(a: 1, **opts)` — Prism gathers trailing keyword
            // pairs into a `KeywordHashNode`. ruruby instead splits
            // them onto `arglist.kw_args` (static-keyed) and
            // `arglist.hash_splat` (`**` splats).
            prism::Node::KeywordHashNode { .. } => {
                let kh = n.as_keyword_hash_node().unwrap();
                let kh_loc = location_to_loc(&kh.location());
                // ruruby splits trailing keyword pairs into
                // `arglist.kw_args` (static-symbol keys) and
                // `arglist.hash_splat` (`**` splats); a key that
                // isn't a static symbol literal — string keys
                // (`f("a" => 1)`), interpolated keys, dynamic keys,
                // etc. — doesn't fit that shape, so we fall back
                // to the same shape ruruby produces in that case:
                // build a single `Hash(...)` value and pass it as a
                // regular positional arg.
                let mut all_static_symbol = true;
                for elem in kh.elements().iter() {
                    if let prism::Node::AssocNode { .. } = elem {
                        let assoc = elem.as_assoc_node().unwrap();
                        // A key `kw_args`'s `String` cannot name — an
                        // empty one, or the raw bytes of a non-UTF-8
                        // source (`f(\x87]: 1)` in Windows-31J) — takes
                        // the `**{...}` shape below too, so its symbol is
                        // interned under the source encoding.
                        let static_utf8 = assoc.key().as_symbol_node().is_some_and(|s| {
                            !s.unescaped().is_empty() && std::str::from_utf8(s.unescaped()).is_ok()
                        });
                        if !static_utf8 {
                            all_static_symbol = false;
                            break;
                        }
                    }
                }
                if !all_static_symbol {
                    // Mixed-key trailing hash (`a: 1, 100 => 100`).
                    // ruruby pushes a single `Hash(pairs, splats)`
                    // node onto `arglist.hash_splat` (NOT `args`,
                    // and NOT `kw_args` — the non-symbol key
                    // doesn't fit kwargs's `(String, Node)` shape).
                    // bytecodegen treats a `hash_splat` entry as a
                    // `**hash` argument; CRuby semantics for
                    // `foo(a: 1, 100 => 100)` are equivalent to
                    // `foo(**{a: 1, 100 => 100})` so the runtime
                    // passes the whole hash to the method's
                    // `**kw` slot (or, if there is none, falls
                    // back to a trailing positional hash).
                    let mut pairs: Vec<(Node, Node)> = Vec::new();
                    let mut inner_splat: Vec<(usize, Node)> = Vec::new();
                    for elem in kh.elements().iter() {
                        match elem {
                            prism::Node::AssocNode { .. } => {
                                let assoc = elem.as_assoc_node().unwrap();
                                let k = self.lower_node(&assoc.key())?;
                                let v = self.lower_node(&assoc.value())?;
                                pairs.push((k, v));
                            }
                            prism::Node::AssocSplatNode { .. } => {
                                let s = elem.as_assoc_splat_node().unwrap();
                                let inner = match s.value() {
                                    Some(v) => self.lower_node(&v)?,
                                    None => Node {
                                        kind: NodeKind::Nil,
                                        loc: location_to_loc(&s.location()),
                                    },
                                };
                                inner_splat.push((pairs.len(), inner));
                            }
                            other => return Err(self.unsupported("kwarg element", &other)),
                        }
                    }
                    hash_splat_after.push(kw_args.len());
                    hash_splat.push(Node {
                        kind: NodeKind::Hash(pairs, inner_splat),
                        loc: kh_loc,
                    });
                    return Ok(());
                }
                for elem in kh.elements().iter() {
                    match elem {
                        prism::Node::AssocNode { .. } => {
                            let assoc = elem.as_assoc_node().unwrap();
                            let key = assoc.key();
                            let s = key.as_symbol_node().unwrap();
                            // Non-empty UTF-8, checked above.
                            let name = std::str::from_utf8(s.unescaped()).unwrap().to_owned();
                            let value = self.lower_node(&assoc.value())?;
                            kw_args.push((name, value));
                        }
                        prism::Node::AssocSplatNode { .. } => {
                            let s = elem.as_assoc_splat_node().unwrap();
                            let inner = match s.value() {
                                Some(v) => self.lower_node(&v)?,
                                // Anonymous `**` (forwarding `foo(**)`): splat
                                // the reserved anonymous-kwrest local bound by
                                // the enclosing `def m(**)`, at its depth from
                                // here.
                                None => {
                                    let binder = self.anon_kwrest_levels.last().copied();
                                    let depth =
                                        self.anon_param_depth(binder, ANON_KWREST_NAME);
                                    Node {
                                        kind: NodeKind::LocalVar(depth, ANON_KWREST_NAME.to_owned()),
                                        loc: location_to_loc(&s.location()),
                                    }
                                }
                            };
                            hash_splat_after.push(kw_args.len());
                            hash_splat.push(inner);
                        }
                        other => return Err(self.unsupported("kwarg element", &other)),
                    }
                }
            }
            // Splat (`*expr`) is already handled in `lower_node` and
            // ends up as `Splat(...)` in args; the `arglist.splat`
            // flag is set later by detecting it.
            _ => args.push(self.lower_node(n)?),
        }
        Ok(())
    }

    ///
    /// Make the call at *loc* a forwarding one when it is a delegator's
    /// passing call (`delegator::sites`): `g(x, *a, **k, &b)` becomes what
    /// `g(x, ...)` is, the `*a` and the `**k` left to bytecodegen's
    /// `handle_forward`, which reads the method's own rest and keyword
    /// rest. The block is passed where the call wrote `&b`; a `super(..)`
    /// passes the method's block whether it says so or not.
    ///
    pub(super) fn pass_on(
        &mut self,
        loc: &prism::Location<'pr>,
        arglist: &mut crate::ast::ArgList,
        is_super: bool,
    ) {
        if !self.delegate_sites.contains(&super::super::delegator::site(loc)) {
            return;
        }
        let splat = arglist.args.pop();
        debug_assert!(matches!(splat.map(|n| n.kind), Some(NodeKind::Splat(_))));
        debug_assert!(arglist.kw_args.is_empty() && arglist.hash_splat.len() == 1);
        arglist.hash_splat.clear();
        arglist.hash_splat_after.clear();
        arglist.forward_no_block =
            !is_super && arglist.block.is_none() && !arglist.delegate_block;
        arglist.block = None;
        arglist.delegate_block = false;
        arglist.forwarding = true;
        arglist.splat = arglist
            .args
            .iter()
            .any(|a| matches!(a.kind, NodeKind::Splat(_)));
    }

    pub(super) fn lower_call(&mut self, node: &prism::CallNode<'pr>, loc: Loc) -> Result<Node, MonorubyErr> {
        let receiver_opt = node.receiver();
        if receiver_opt.is_some()
            && let Some(message) = node.message_loc()
        {
            self.source_info
                .set_message_position(loc, location_to_loc(&message).0);
        }
        // What runs between reading the receiver and the call: see
        // `lower_operand_before`. A block literal runs inside the call,
        // after the receiver is in hand.
        let later: Vec<prism::Node<'pr>> = if receiver_opt.as_ref().is_some_and(is_frame_local) {
            node.arguments()
                .map(|a| a.as_node())
                .into_iter()
                .chain(node.block().filter(|b| b.as_block_node().is_none()))
                .collect()
        } else {
            Vec::new()
        };
        let method = self.ident_name(node.name().as_slice());

        let mut args: Vec<Node> = vec![];
        let mut kw_args: Vec<(String, Node)> = vec![];
        let mut hash_splat: Vec<Node> = vec![];
        let mut hash_splat_after: Vec<usize> = vec![];
        let mut forwarding = false;
        if let Some(arglist) = node.arguments() {
            for n in arglist.arguments().iter() {
                self.collect_call_arg(
                    &n,
                    &mut args,
                    &mut kw_args,
                    &mut hash_splat,
                    &mut hash_splat_after,
                    &mut forwarding,
                )?;
            }
        }
        // Detect splat presence in the freshly-lowered args list and
        // mirror ruruby's `arglist.splat` flag so the calling
        // convention agrees with what bytecodegen expects.
        let has_splat = args.iter().any(|a| matches!(a.kind, NodeKind::Splat(_)));
        // ruruby stores both block-literal (`{ ... }`) and
        // block-argument (`&proc`) forms in the same `arglist.block`
        // slot — bytecodegen disambiguates by NodeKind.
        // `foo(&)` (anonymous & forward) instead sets the
        // `delegate_block` flag with no block node.
        let mut delegate_block = false;
        let block = match node.block() {
            None => None,
            Some(block_node) => match self.lower_call_block(&block_node)? {
                CallBlock::Block(b) => Some(Box::new(b)),
                CallBlock::Delegate => {
                    delegate_block = true;
                    None
                }
            },
        };

        // `a[i]` / `a[i, j]` come through as `CallNode` with method
        // `[]`. ruruby treats indexing as a first-class `Index` node
        // rather than a method call, so collapse it here. An explicit
        // safe-navigation spelling (`h&.[](k)`) stays a method call: the
        // `Index` node has no nil-receiver short circuit, and the
        // `MethodCall` below would drop the flag too.
        if block.is_none()
            && let Some(recv) = receiver_opt.as_ref()
            && method == "[]"
            && !node.is_safe_navigation()
        {
            let base = self.lower_operand_before(recv, &later)?;
            // `recv[k => v]` / `recv[**h]`: the `NodeKind::Index`
            // fast path is positional-only and would drop the
            // keyword/`**` portion. Keep it as a real `[]` method
            // call so the *callee* decides what to do with the
            // keywords (e.g. `Hash.[]` folds them into a trailing
            // Hash; `Proc#[]` forwards them to the block).
            // A forwarded (`a.[](...)`) or `&`-delegating call must also
            // stay a real method call: the `Index` node carries neither
            // the runtime-arity forward nor a block slot.
            if kw_args.is_empty() && hash_splat.is_empty() && !forwarding && !delegate_block {
                return Ok(Node {
                    kind: NodeKind::Index {
                        base: Box::new(base),
                        index: args,
                    },
                    loc,
                });
            }
            let mut arglist = crate::ast::ArgList::default();
            arglist.args = args;
            arglist.kw_args = kw_args;
            arglist.hash_splat = hash_splat;
            arglist.hash_splat_after = hash_splat_after;
            arglist.splat = has_splat;
            arglist.forwarding = forwarding;
            arglist.delegate_block = delegate_block;
            return Ok(Node {
                kind: NodeKind::MethodCall {
                    receiver: Box::new(base),
                    method: "[]".to_string(),
                    arglist: Box::new(arglist),
                    safe_nav: false,
                },
                loc,
            });
        }

        // Setter calls (`a[i] = v`, `c.x = v`) come back as a
        // `CallNode` whose method name ends in `=` and whose
        // `is_attribute_write` flag is set. The last arg is always
        // the value being written; the rest (if any) are index
        // arguments. ruruby's parser desugars all of these to
        // `MulAssign([target], [value])` where the target is built
        // from the read form (method name without the trailing `=`)
        // — bytecodegen later rewrites the call into the setter when
        // it emits the assignment.
        if block.is_none()
            && let Some(recv) = receiver_opt.as_ref()
            && node.is_attribute_write()
            && !args.is_empty()
        {
            let value = args.pop().unwrap();
            let base = self.lower_operand_before(recv, &later)?;
            let read_name = method.strip_suffix('=').unwrap_or(&method).to_string();
            let target = if read_name == "[]" {
                Node {
                    kind: NodeKind::Index {
                        base: Box::new(base),
                        index: args,
                    },
                    loc,
                }
            } else {
                let mut arglist = crate::ast::ArgList::default();
                arglist.args = args;
                Node {
                    kind: NodeKind::MethodCall {
                        receiver: Box::new(base),
                        method: read_name,
                        arglist: Box::new(arglist),
                        safe_nav: node.is_safe_navigation(),
                    },
                    loc,
                }
            };
            return Ok(Node {
                kind: NodeKind::MulAssign(vec![target], vec![value]),
                loc,
            });
        }

        // 0-arg "method" calls of the form `-x`, `+x`, `~x`, `!x` are
        // really unary operators in our IR. Detect them before the
        // binop fast path so they don't get mistaken for a 1-arg
        // arithmetic call. (UnOp / BinOp shapes never carry a block.)
        // An explicit dot call that forwards arguments (`recv.+(...)`,
        // as generated by ActiveSupport's `delegate`) has an empty
        // static arg list but is NOT unary — its arity is only known at
        // runtime, so it must stay a generic method call. So must a
        // safe-navigation call (`x&.!`, `x&.-@`): the UnOp node has no
        // nil-receiver short circuit.
        if block.is_none()
            && !delegate_block
            && !node.is_safe_navigation()
            && let Some(recv) = receiver_opt.as_ref()
            && args.is_empty()
            && kw_args.is_empty()
            && hash_splat.is_empty()
            && !forwarding
            && let Some(op) = unop_from_name(&method)
        {
            let inner = self.lower_operand_before(recv, &later)?;
            return Ok(Node {
                kind: NodeKind::UnOp(op, Box::new(inner)),
                loc,
            });
        }

        // Binary operators come back from Prism as a `CallNode` with a
        // one-element arg list and the operator as the method name.
        // An explicit `recv.<<(*args)` call also arrives as a one-element
        // arg list, but that element is a `Splat` whose arity is only
        // known at runtime — it is not a binary operand. Leave those on
        // the generic call path (bytecodegen has no value-producing
        // lowering for a bare `Splat`, and would reject it). A
        // safe-navigation call (`x&.< y`, Puma's `limit&.< len`) stays a
        // method call too, for the same reason as the unary case.
        if block.is_none()
            && !delegate_block
            && !node.is_safe_navigation()
            && let Some(recv) = receiver_opt.as_ref()
            && args.len() == 1
            && !matches!(args[0].kind, NodeKind::Splat(_))
            && kw_args.is_empty()
            && hash_splat.is_empty()
            && !forwarding
            && let Some(op) = binop_from_name(&method)
        {
            let lhs = self.lower_operand_before(recv, &later)?;
            let rhs = args.into_iter().next().unwrap();
            return Ok(Node {
                kind: NodeKind::BinOp(op, Box::new(lhs), Box::new(rhs)),
                loc,
            });
        }

        // A "variable call" — a bare identifier with no receiver,
        // arguments, or parentheses (`foo` as opposed to `foo()` /
        // `self.foo`). Lowered to its own node kind because a failed
        // lookup must raise NameError ("undefined local variable or
        // method ...") instead of NoMethodError.
        if node.is_variable_call() {
            return Ok(Node::new_identifier(method, loc));
        }

        let mut arglist = crate::ast::ArgList::default();
        arglist.args = args;
        arglist.kw_args = kw_args;
        arglist.hash_splat = hash_splat;
        arglist.hash_splat_after = hash_splat_after;
        arglist.block = block;
        arglist.forwarding = forwarding;
        arglist.splat = has_splat;
        arglist.delegate_block = delegate_block;
        self.pass_on(&node.location(), &mut arglist, false);

        Ok(match receiver_opt {
            Some(recv) => {
                let receiver_node = self.lower_operand_before(&recv, &later)?;
                Node {
                    kind: NodeKind::MethodCall {
                        receiver: Box::new(receiver_node),
                        method,
                        arglist: Box::new(arglist),
                        safe_nav: node.is_safe_navigation(),
                    },
                    loc,
                }
            }
            None => Node {
                kind: NodeKind::FuncCall {
                    method,
                    arglist: Box::new(arglist),
                    safe_nav: false,
                },
                loc,
            },
        })
    }

    ///
    /// `recv` (an operand evaluated before `later`) as lowered, wrapped so
    /// bytecodegen evaluates it into a temp when `later` might reassign the
    /// local it reads.
    ///
    /// Bytecodegen uses a local's own register as a receiver or left
    /// operand (`gen_expr_reg`), and the instruction reads it only after
    /// the later operands ran. CRuby has the value in hand already, so
    /// `x + (x = 2.5)` and `x.to_s(x = 2)` must see the old `x`. Besides
    /// a direct assignment, any code `later` runs (a call, a yield, an
    /// interpolation, ...) can write `x` through a closure, `binding` or
    /// `eval`, so either one makes the copy.
    ///
    pub(super) fn lower_operand_before(
        &mut self,
        recv: &prism::Node<'pr>,
        later: &[prism::Node<'pr>],
    ) -> Result<Node, MonorubyErr> {
        let node = self.lower_node(recv)?;
        if !is_frame_local(recv) || !later.iter().any(may_write_locals) {
            return Ok(node);
        }
        let loc = node.loc;
        Ok(Node {
            kind: NodeKind::CompStmt(vec![node]),
            loc,
        })
    }
}
