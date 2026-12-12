//!
//! Literals: numbers, strings, symbols, arrays, hashes, ranges, regexps.
//!

use super::*;

impl<'pr> Lowerer<'pr> {
    pub(super) fn lower_integer(&self, node: &IntegerNode<'pr>) -> Node {
        let value = node.value();
        let (negative, digits) = value.to_u32_digits();
        let loc = location_to_loc(&node.location());
        if digits.is_empty() {
            return Node {
                kind: NodeKind::Integer(0),
                loc,
            };
        }
        if digits.len() == 1 {
            let v = digits[0] as i64;
            let signed = if negative { -v } else { v };
            return Node {
                kind: NodeKind::Integer(signed),
                loc,
            };
        }
        if digits.len() == 2 {
            let lo = digits[0] as u64;
            let hi = digits[1] as u64;
            let combined = (hi << 32) | lo;
            if combined <= i64::MAX as u64 {
                let signed = if negative {
                    -(combined as i64)
                } else {
                    combined as i64
                };
                return Node {
                    kind: NodeKind::Integer(signed),
                    loc,
                };
            }
            if negative && combined == (1u64 << 63) {
                return Node {
                    kind: NodeKind::Integer(i64::MIN),
                    loc,
                };
            }
        }
        let mut bytes: Vec<u8> = Vec::with_capacity(digits.len() * 4);
        for &d in digits {
            bytes.extend_from_slice(&d.to_le_bytes());
        }
        let mag = num::BigInt::from_bytes_le(num::bigint::Sign::Plus, &bytes);
        let bi = if negative { -mag } else { mag };
        Node {
            kind: NodeKind::Bignum(bi),
            loc,
        }
    }

    pub(super) fn lower_float(&self, node: &FloatNode<'pr>) -> Node {
        Node {
            kind: NodeKind::Float(node.value()),
            loc: location_to_loc(&node.location()),
        }
    }

    pub(super) fn lower_string(&self, node: &StringNode<'pr>) -> Node {
        let bytes: &[u8] = node.unescaped();
        let loc = location_to_loc(&node.location());
        // CRuby upgrades a non-UTF-8 source's literal to UTF-8 the
        // moment it contains a `\u` escape (the bytes the escape
        // produces are valid UTF-8, so they no longer fit the source
        // encoding). Prism flags this via
        // `PM_STRING_FLAGS_FORCED_UTF8_ENCODING`; surface it as the
        // dedicated `EncodedString` variant so bytecodegen tags the
        // literal UTF-8 regardless of the file's `# encoding:`.
        // Likewise `forced_binary` (rare) overrides to ASCII-8BIT.
        if node.is_forced_utf8_encoding() {
            return Node {
                kind: NodeKind::EncodedString(bytes.to_vec(), "UTF-8"),
                loc,
            };
        }
        if node.is_forced_binary_encoding() {
            return Node {
                kind: NodeKind::EncodedString(bytes.to_vec(), "ASCII-8BIT"),
                loc,
            };
        }
        match std::str::from_utf8(bytes) {
            Ok(s) => Node {
                kind: NodeKind::String(s.to_owned()),
                loc,
            },
            Err(_) => Node {
                kind: NodeKind::Bytes(bytes.to_vec()),
                loc,
            },
        }
    }

    pub(super) fn lower_symbol(&self, node: &SymbolNode<'pr>) -> Node {
        Node {
            kind: NodeKind::Symbol(symbol_name(node.unescaped())),
            loc: location_to_loc(&node.location()),
        }
    }

    pub(super) fn lower_array(&mut self, node: &ArrayNode<'pr>) -> Result<Node, MonorubyErr> {
        let loc = location_to_loc(&node.location());
        let mut elements: Vec<Node> = Vec::new();
        let mut all_const = true;
        for n in node.elements().iter() {
            // `[1, foo: 2, bar: 3]` — Prism gathers the trailing bare
            // keyword pairs into a `KeywordHashNode`; in an array
            // context they collapse into a single trailing Hash
            // element (`[1, {foo: 2, bar: 3}]`).
            let lowered = if let prism::Node::KeywordHashNode { .. } = n {
                let kh = n.as_keyword_hash_node().unwrap();
                let kh_loc = location_to_loc(&kh.location());
                let mut pairs: Vec<(Node, Node)> = Vec::new();
                let mut splat: Vec<(usize, Node)> = Vec::new();
                for elem in kh.elements().iter() {
                    match elem {
                        prism::Node::AssocNode { .. } => {
                            let assoc = elem.as_assoc_node().unwrap();
                            let key = self.lower_node(&assoc.key())?;
                            let value = self.lower_node(&assoc.value())?;
                            pairs.push((key, value));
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
                            splat.push((pairs.len(), inner));
                        }
                        other => return Err(self.unsupported("array kwarg element", &other)),
                    }
                }
                Node {
                    kind: NodeKind::Hash(pairs, splat),
                    loc: kh_loc,
                }
            } else {
                self.lower_node(&n)?
            };
            if !is_constant_literal(&lowered.kind) {
                all_const = false;
            }
            elements.push(lowered);
        }
        Ok(Node {
            kind: NodeKind::Array(elements, all_const),
            loc,
        })
    }

    pub(super) fn lower_hash(&mut self, node: &HashNode<'pr>) -> Result<Node, MonorubyErr> {
        let loc = location_to_loc(&node.location());
        let mut pairs: Vec<(Node, Node)> = Vec::new();
        // Each `**` operand records how many ordinary `k: v` pairs precede
        // it, so `gen_hash` can replay the elements strictly left-to-right
        // (later entries overwrite earlier ones — `{a: 1, **h, c: 4}`).
        let mut splat: Vec<(usize, Node)> = Vec::new();
        for elem in node.elements().iter() {
            match elem {
                prism::Node::AssocNode { .. } => {
                    let assoc = elem.as_assoc_node().unwrap();
                    let key = self.lower_node(&assoc.key())?;
                    let value = self.lower_node(&assoc.value())?;
                    pairs.push((key, value));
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
                    splat.push((pairs.len(), inner));
                }
                other => return Err(self.unsupported("hash element", &other)),
            }
        }
        Ok(Node {
            kind: NodeKind::Hash(pairs, splat),
            loc,
        })
    }

    pub(super) fn lower_range(&mut self, node: &RangeNode<'pr>) -> Result<Node, MonorubyErr> {
        let loc = location_to_loc(&node.location());
        let later: Vec<prism::Node<'pr>> = if node.left().as_ref().is_some_and(is_frame_local) {
            node.right().into_iter().collect()
        } else {
            Vec::new()
        };
        let start = match node.left() {
            Some(n) => Some(self.lower_operand_before(&n, &later)?),
            None => None,
        };
        let end = match node.right() {
            Some(n) => Some(self.lower_node(&n)?),
            None => None,
        };
        // Match ruruby's narrower constness check (`is_integer &&
        // is_integer`, where `is_integer` covers Integer + Bignum).
        // Pre-folding heterogeneous-type ranges like `9155.."s"` would
        // silently swallow the runtime ArgumentError CRuby raises.
        let is_const = matches!(
            (
                start.as_ref().map(|n| &n.kind),
                end.as_ref().map(|n| &n.kind)
            ),
            (
                Some(NodeKind::Integer(_) | NodeKind::Bignum(_)),
                Some(NodeKind::Integer(_) | NodeKind::Bignum(_)),
            ),
        );
        Ok(Node {
            kind: NodeKind::Range {
                start: Box::new(start),
                end: Box::new(end),
                exclude_end: node.is_exclude_end(),
                is_const,
            },
            loc,
        })
    }

    pub(super) fn lower_interpolated_string(
        &mut self,
        node: &InterpolatedStringNode<'pr>,
    ) -> Result<Node, MonorubyErr> {
        let loc = location_to_loc(&node.location());
        let parts = self.lower_interp_parts(node.parts())?;
        // Adjacent string literals (`"a" "b"`) reach us as a dstr whose
        // parts are all static chunks. CRuby folds those into one
        // string literal at parse time, and that matters beyond the
        // allocation: the result is a *literal*, so it is chilled and
        // warns on first mutation.
        if !parts.is_empty()
            && parts
                .iter()
                .all(|n| matches!(n.kind, NodeKind::String(_)))
        {
            let mut joined = String::new();
            for part in &parts {
                if let NodeKind::String(chunk) = &part.kind {
                    joined.push_str(chunk);
                }
            }
            return Ok(Node {
                kind: NodeKind::String(joined),
                loc,
            });
        }
        Ok(Node {
            kind: NodeKind::InterpolatedString(parts),
            loc,
        })
    }

    /// Shared lowering for the `parts` lists of
    /// `InterpolatedStringNode`, `InterpolatedRegularExpressionNode`,
    /// and `InterpolatedMatchLastLineNode`. Each part is one of:
    /// - `StringNode` — a static chunk; pass through `lower_string`
    /// - `EmbeddedStatementsNode` (`#{...}`) — unwrap to bare expr,
    ///   `Nil`, or `CompStmt` depending on statement count
    /// - `EmbeddedVariableNode` (`#@x`, `#$x`) — forward the inner
    ///   variable read directly
    pub(super) fn lower_interp_parts(
        &mut self,
        parts: prism::NodeList<'pr>,
    ) -> Result<Vec<Node>, MonorubyErr> {
        let mut out: Vec<Node> = Vec::new();
        for part in parts.iter() {
            match part {
                prism::Node::StringNode { .. } => {
                    out.push(self.lower_string(&part.as_string_node().unwrap()));
                }
                prism::Node::EmbeddedStatementsNode { .. } => {
                    let inner = part.as_embedded_statements_node().unwrap();
                    let part_loc = location_to_loc(&inner.location());
                    let lowered = match inner.statements() {
                        None => Node {
                            kind: NodeKind::Nil,
                            loc: part_loc,
                        },
                        Some(s) => {
                            let mut stmts = self.lower_statements_into_vec(&s)?;
                            match stmts.len() {
                                0 => Node {
                                    kind: NodeKind::Nil,
                                    loc: part_loc,
                                },
                                1 => stmts.pop().unwrap(),
                                _ => Node {
                                    kind: NodeKind::CompStmt(stmts),
                                    loc: part_loc,
                                },
                            }
                        }
                    };
                    out.push(lowered);
                }
                prism::Node::EmbeddedVariableNode { .. } => {
                    let inner = part.as_embedded_variable_node().unwrap();
                    out.push(self.lower_node(&inner.variable())?);
                }
                // Heredoc-and-friends: Prism may emit a nested
                // InterpolatedStringNode as one part — common when a
                // squiggly heredoc body or adjacent-string concat is
                // parsed inside another interpolated string. Lower it
                // as a regular value-producing string and let it sit
                // alongside the static chunks.
                prism::Node::InterpolatedStringNode { .. } => {
                    out.push(self.lower_node(&part)?);
                }
                other => return Err(self.unsupported("interpolation part", &other)),
            }
        }
        Ok(out)
    }

    /// `42i` / `1.5i` / `1ri` — Prism nests an `IntegerNode` /
    /// `FloatNode` / `RationalNode` inside `ImaginaryNode::numeric`.
    /// ruruby uses `Imaginary(NReal)` for the integer / float cases
    /// and a separate `RImaginary(BigInt, BigInt)` when the inner
    /// part is a rational.
    pub(super) fn lower_imaginary(&self, numeric: &prism::Node<'pr>, loc: Loc) -> Result<Node, MonorubyErr> {
        match numeric {
            prism::Node::IntegerNode { .. } => {
                let inner = numeric.as_integer_node().unwrap();
                let value = inner.value();
                let (negative, digits) = value.to_u32_digits();
                if digits.len() <= 1 {
                    let n = digits.first().copied().unwrap_or(0) as i64;
                    let signed = if negative { -n } else { n };
                    Ok(Node {
                        kind: NodeKind::Imaginary(NReal::Integer(signed)),
                        loc,
                    })
                } else {
                    let bi = prism_integer_to_bigint(&value);
                    Ok(Node {
                        kind: NodeKind::Imaginary(NReal::Bignum(bi)),
                        loc,
                    })
                }
            }
            prism::Node::FloatNode { .. } => {
                let inner = numeric.as_float_node().unwrap();
                Ok(Node {
                    kind: NodeKind::Imaginary(NReal::Float(inner.value())),
                    loc,
                })
            }
            prism::Node::RationalNode { .. } => {
                let inner = numeric.as_rational_node().unwrap();
                Ok(Node {
                    kind: NodeKind::RImaginary(Box::new((
                        prism_integer_to_bigint(&inner.numerator()),
                        prism_integer_to_bigint(&inner.denominator()),
                    ))),
                    loc,
                })
            }
            other => Err(self.unsupported("imaginary numeric", other)),
        }
    }

    pub(super) fn lower_regex(&self, node: &RegularExpressionNode<'pr>) -> Result<Node, MonorubyErr> {
        let loc = location_to_loc(&node.location());
        let part = Node {
            kind: regex_body_to_string(node.unescaped(), loc)?,
            loc,
        };
        let flags = regex_flags_from_closing(&node.closing_loc());
        Ok(Node {
            kind: NodeKind::RegExp(vec![part], flags, true),
            loc,
        })
    }

    pub(super) fn lower_interpolated_regex(
        &mut self,
        node: &InterpolatedRegularExpressionNode<'pr>,
    ) -> Result<Node, MonorubyErr> {
        let loc = location_to_loc(&node.location());
        let parts = self.lower_interp_parts(node.parts())?;
        let flags = regex_flags_from_closing(&node.closing_loc());
        let regex = Node {
            kind: NodeKind::RegExp(parts, flags, false),
            loc,
        };
        Ok(regex_once(regex, &node.closing_loc(), loc))
    }
}
