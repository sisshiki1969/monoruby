//! Where TracePoint's `:line` is raised in a source.
//!
//! CRuby raises `:line` in front of the first instruction of a node that
//! prism gave the newline flag, unless the node before it started on the
//! same line. Nothing of that is kept when a program is compiled: a
//! program that never traces lines pays nothing for them. When `:line`
//! is first traced in a source, the source is parsed once more and the
//! flagged nodes are collected here; `builtins::tracepoint` then finds
//! the first instruction of each in the sourcemap of an iseq.

use crate::ast::Loc;
use ruby_prism::{self as prism, Visit};

const NONE: u32 = u32::MAX;

///
/// A node `:line` is about: one with the newline flag, or a loop (whose
/// event is raised once, however often its first instruction runs).
///
#[derive(Debug, Clone, PartialEq)]
pub(crate) struct LineNode {
    /// The extent of the node, as the lowerer's `Loc` has it.
    pub start: u32,
    pub end: u32,
    /// The offset whose line the event reports: where the first
    /// instruction CRuby compiles the node to comes from, which is not
    /// the first line of `x =\n  foo`.
    pub report: u32,
    /// The innermost node around this one.
    parent: u32,
    /// Whether prism gave it the newline flag.
    pub flagged: bool,
    /// `while` / `until` / `for`.
    pub is_loop: bool,
}

///
/// What an instruction is to [`SourceLines::line_sites`].
///
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum SiteOp {
    Plain,
    /// `LoopStart`: the first instruction of its loop.
    LoopStart,
    /// The `case` jump table and `LoopEnd`, which are no instruction of
    /// CRuby's at their place.
    Skip,
}

///
/// The nodes of one source, outer before inner and in source order.
///
#[derive(Debug, Default)]
pub(crate) struct SourceLines {
    nodes: Vec<LineNode>,
    /// The extents of the `return` (and `break`) statements, sorted.
    returns: Vec<(u32, u32)>,
}

impl SourceLines {
    pub(crate) fn new(code: &[u8]) -> Self {
        let options = prism::Options::default()
            .version(prism::Version::CRuby4_0)
            .build();
        let result =
            super::with_prism_stack(code.len(), || prism::parse_with_options(code, &options));
        let mut collector = Collector::default();
        collector.visit(&result.node());
        let Collector {
            mut nodes,
            mut returns,
            ..
        } = collector;
        // The visit is not in source order everywhere (`a if b` visits
        // `b` first): outer before inner, then by position.
        nodes.sort_by(|a, b| a.start.cmp(&b.start).then(b.end.cmp(&a.end)));
        // A statement that is itself an `if` or a loop was seen twice.
        nodes.dedup_by(|b, a| {
            let same = a.start == b.start && a.end == b.end;
            if same {
                a.flagged |= b.flagged;
                a.is_loop |= b.is_loop;
            }
            same
        });
        let mut open: Vec<u32> = vec![];
        for i in 0..nodes.len() {
            while let Some(&top) = open.last()
                && nodes[top as usize].end < nodes[i].start
            {
                open.pop();
            }
            nodes[i].parent = open.last().copied().unwrap_or(NONE);
            open.push(i as u32);
        }
        returns.sort_unstable();
        SourceLines { nodes, returns }
    }

    pub(crate) fn node(&self, i: usize) -> &LineNode {
        &self.nodes[i]
    }

    pub(crate) fn parent(&self, i: usize) -> Option<usize> {
        match self.nodes[i].parent {
            NONE => None,
            parent => Some(parent as usize),
        }
    }

    /// The innermost node around *loc*.
    pub(crate) fn innermost(&self, loc: Loc) -> Option<usize> {
        // The last node that starts at or before `loc` is the innermost
        // one around it, or is inside that one.
        let opened = self.nodes.partition_point(|n| n.start as usize <= loc.0);
        let mut node = opened.checked_sub(1);
        while let Some(i) = node
            && (self.nodes[i].end as usize) < loc.1
        {
            node = self.parent(i);
        }
        node
    }

    ///
    /// The `:line` sites of one body: the instructions that raise the
    /// event, as `(index, line)`, in instruction order.
    ///
    /// This replays what CRuby's compiler does (`pm_compile_node`): a
    /// flagged node that starts on another line than the last flagged
    /// node leaves a `:line` for the next instruction emitted, and the
    /// event reports the line of that instruction. The sourcemap says
    /// which node every instruction was emitted for, so the nodes an
    /// instruction is the first of are those around it that the
    /// instruction before it was not in. A statement that compiles to
    /// nothing (a literal or a variable nothing reads) is never entered
    /// and raises nothing, as on CRuby. CRuby's line coverage
    /// (`RUBY_EVENT_COVERAGE_LINE`) is put on exactly these places, so
    /// `Coverage` counts them too.
    ///
    /// *ops* is every instruction of the body with its sourcemap entry.
    /// *extent* is the first and the last byte of the body. *defined* is
    /// whether the body is one a statement of the enclosing body defines
    /// (`def`, `class`): that statement has the same extent as the body
    /// and is not part of it. *detached* are the instruction ranges that
    /// CRuby compiles as iseqs of their own (the exception-path copy of
    /// an `ensure` body): one starts afresh, and the code after it goes
    /// on from where the code before it was. *line* turns an offset into
    /// a line number.
    ///
    pub(crate) fn line_sites(
        &self,
        ops: impl Iterator<Item = (SiteOp, Loc)>,
        extent: (usize, usize),
        defined: bool,
        detached: &[(usize, usize)],
        line: impl Fn(usize) -> u32,
    ) -> Vec<(u32, u32)> {
        let mut sites = vec![];
        // The nodes the last instruction was in, outermost first.
        let mut open: Vec<usize> = vec![];
        let mut chain: Vec<usize> = vec![];
        let mut last_line = None;
        // The detached ranges entered, innermost last, with what to go
        // on from after each.
        let mut saved: Vec<(usize, Vec<usize>, Option<u32>)> = vec![];
        for (idx, (op, loc)) in ops.enumerate() {
            while let Some((end, ..)) = saved.last()
                && *end <= idx
            {
                let (_, o, l) = saved.pop().unwrap();
                open = o;
                last_line = l;
            }
            for &(start, end) in detached {
                if start == idx && start < end {
                    saved.push((end, open.clone(), last_line));
                    last_line = None;
                }
            }
            // A jump is no instruction of CRuby's at this place, and the
            // loop markers are recorded under the body of their loop.
            if loc == Loc::default() || op == SiteOp::Skip {
                continue;
            }
            let mut node = self.innermost(loc);
            if op == SiteOp::LoopStart {
                // The first instruction of its loop, and of nothing
                // inside it.
                while let Some(i) = node
                    && !self.node(i).is_loop
                {
                    node = self.parent(i);
                }
                if node.is_none() {
                    continue;
                }
            }
            chain.clear();
            while let Some(i) = node {
                let n = self.node(i);
                let (start, end) = (n.start as usize, n.end as usize);
                // A node around this body belongs to the enclosing one.
                let around = start <= extent.0 && extent.1 <= end;
                if around && (defined || (start, end) != extent) {
                    break;
                }
                chain.push(i);
                node = self.parent(i);
            }
            chain.reverse();
            let common = open
                .iter()
                .zip(chain.iter())
                .take_while(|(a, b)| a == b)
                .count();
            open.truncate(common);
            let mut event = None;
            for &i in &chain[common..] {
                open.push(i);
                let n = self.node(i);
                if n.flagged {
                    let started = line(n.start as usize);
                    if last_line != Some(started) {
                        last_line = Some(started);
                        event = Some(line(n.report as usize));
                    }
                }
            }
            if let Some(line) = event {
                sites.push((idx as u32, line));
            }
        }
        sites
    }

    /// Whether *loc* is the extent of a `return` statement.
    pub(crate) fn is_return(&self, loc: Loc) -> bool {
        self.returns
            .binary_search(&(loc.0 as u32, loc.1 as u32))
            .is_ok()
    }
}

fn extent(node: &prism::Node<'_>) -> (u32, u32) {
    let loc = node.location();
    let start = loc.start() as u32;
    let end = loc.end() as u32;
    (start, end.saturating_sub(1).max(start))
}

/// A literal CRuby keeps in the instruction itself: an Array or a Hash
/// of nothing else is one `duparray` / `duphash`, on the line it opens.
fn is_static(node: &prism::Node<'_>) -> bool {
    use prism::Node::*;
    matches!(
        node,
        IntegerNode { .. }
            | FloatNode { .. }
            | RationalNode { .. }
            | ImaginaryNode { .. }
            | SymbolNode { .. }
            | NilNode { .. }
            | TrueNode { .. }
            | FalseNode { .. }
    )
}

/// An `if` / `unless` on a literal: CRuby compiles the branch taken and
/// nothing for the test, so the node itself has no first instruction.
fn is_folded(node: &prism::Node<'_>) -> bool {
    match node {
        prism::Node::IfNode { .. } => is_static(&node.as_if_node().unwrap().predicate()),
        prism::Node::UnlessNode { .. } => is_static(&node.as_unless_node().unwrap().predicate()),
        _ => false,
    }
}

///
/// The offset of what *node* evaluates first: the line of the first
/// instruction CRuby compiles it to, which is the line `:line` reports.
///
fn report(node: &prism::Node<'_>) -> u32 {
    use prism::Node::*;
    let first = |node: Option<prism::Node<'_>>| node.as_ref().map(report);
    let inner = match node {
        LocalVariableWriteNode { .. } => {
            first(Some(node.as_local_variable_write_node().unwrap().value()))
        }
        InstanceVariableWriteNode { .. } => first(Some(
            node.as_instance_variable_write_node().unwrap().value(),
        )),
        GlobalVariableWriteNode { .. } => {
            first(Some(node.as_global_variable_write_node().unwrap().value()))
        }
        ClassVariableWriteNode { .. } => {
            first(Some(node.as_class_variable_write_node().unwrap().value()))
        }
        ConstantWriteNode { .. } => first(Some(node.as_constant_write_node().unwrap().value())),
        MultiWriteNode { .. } => first(Some(node.as_multi_write_node().unwrap().value())),
        ParenthesesNode { .. } => first(node.as_parentheses_node().unwrap().body()),
        StatementsNode { .. } => first(node.as_statements_node().unwrap().body().iter().next()),
        BeginNode { .. } => first(
            node.as_begin_node()
                .unwrap()
                .statements()
                .map(|s| s.as_node()),
        ),
        ArrayNode { .. } => {
            let elements = node.as_array_node().unwrap().elements();
            if elements.iter().all(|e| is_static(&e)) {
                None
            } else {
                first(elements.iter().next())
            }
        }
        HashNode { .. } => {
            let elements = node.as_hash_node().unwrap().elements();
            let is_static = elements.iter().all(|e| {
                e.as_assoc_node()
                    .is_some_and(|a| is_static(&a.key()) && is_static(&a.value()))
            });
            if is_static {
                None
            } else {
                first(elements.iter().next())
            }
        }
        AssocNode { .. } => first(Some(node.as_assoc_node().unwrap().key())),
        IfNode { .. } => first(Some(node.as_if_node().unwrap().predicate())),
        UnlessNode { .. } => first(Some(node.as_unless_node().unwrap().predicate())),
        CallNode { .. } => first(node.as_call_node().unwrap().receiver()),
        AndNode { .. } => first(Some(node.as_and_node().unwrap().left())),
        OrNode { .. } => first(Some(node.as_or_node().unwrap().left())),
        CaseNode { .. } => {
            let case = node.as_case_node().unwrap();
            first(case.predicate().or_else(|| {
                let when = case.conditions().iter().next()?;
                when.as_when_node()?.conditions().iter().next()
            }))
        }
        ReturnNode { .. } => first(
            node.as_return_node()
                .unwrap()
                .arguments()
                .and_then(|args| args.arguments().iter().next()),
        ),
        _ => None,
    };
    inner.unwrap_or_else(|| extent(node).0)
}

/// Whether CRuby matches *pattern* by compiling it as an expression and
/// calling `===` (the simple patterns of `pm_compile_pattern`).
fn is_value_pattern(pattern: &prism::Node<'_>) -> bool {
    use prism::Node::*;
    matches!(
        pattern,
        ParenthesesNode { .. }
            | PinnedExpressionNode { .. }
            | ArrayNode { .. }
            | ClassVariableReadNode { .. }
            | ConstantPathNode { .. }
            | ConstantReadNode { .. }
            | FalseNode { .. }
            | FloatNode { .. }
            | GlobalVariableReadNode { .. }
            | ImaginaryNode { .. }
            | InstanceVariableReadNode { .. }
            | ItLocalVariableReadNode { .. }
            | IntegerNode { .. }
            | InterpolatedRegularExpressionNode { .. }
            | InterpolatedStringNode { .. }
            | InterpolatedSymbolNode { .. }
            | InterpolatedXStringNode { .. }
            | LambdaNode { .. }
            | LocalVariableReadNode { .. }
            | NilNode { .. }
            | SourceEncodingNode { .. }
            | SourceFileNode { .. }
            | SourceLineNode { .. }
            | RangeNode { .. }
            | RationalNode { .. }
            | RegularExpressionNode { .. }
            | SelfNode { .. }
            | StringNode { .. }
            | SymbolNode { .. }
            | TrueNode { .. }
            | XStringNode { .. }
    )
}

#[derive(Default)]
struct Collector {
    nodes: Vec<LineNode>,
    returns: Vec<(u32, u32)>,
    /// The statements about to be visited do not have the flag.
    plain: bool,
}

impl Collector {
    fn push(&mut self, node: &prism::Node<'_>, flagged: bool, is_loop: bool) {
        let (start, end) = extent(node);
        self.nodes.push(LineNode {
            start,
            end,
            report: report(node),
            parent: NONE,
            flagged,
            is_loop,
        });
    }
}

impl<'pr> Visit<'pr> for Collector {
    // prism flags every statement of a list, and every `if` / `unless`
    // (a ternary and a modifier included) wherever it stands.
    fn visit_statements_node(&mut self, node: &prism::StatementsNode<'pr>) {
        let plain = std::mem::take(&mut self.plain);
        for stmt in node.body().iter() {
            if !plain {
                self.push(&stmt, !is_folded(&stmt), false);
            }
            self.visit(&stmt);
        }
    }

    fn visit_if_node(&mut self, node: &prism::IfNode<'pr>) {
        self.push(&node.as_node(), !is_static(&node.predicate()), false);
        prism::visit_if_node(self, node);
    }

    fn visit_unless_node(&mut self, node: &prism::UnlessNode<'pr>) {
        self.push(&node.as_node(), !is_static(&node.predicate()), false);
        prism::visit_unless_node(self, node);
    }

    // A guard (`in pat if cond`) is part of the pattern: CRuby compiles
    // it with the pattern (`pm_compile_pattern`), so the `if` raises no
    // `:line`. prism still flags the pattern as the one statement of the
    // `if`, and a pattern CRuby compiles as an expression (a value
    // pattern, matched with `===`) raises the event for it.
    fn visit_in_node(&mut self, node: &prism::InNode<'pr>) {
        let pattern = node.pattern();
        let guard = match &pattern {
            prism::Node::IfNode { .. } => {
                let g = pattern.as_if_node().unwrap();
                Some((g.statements(), g.predicate()))
            }
            prism::Node::UnlessNode { .. } => {
                let g = pattern.as_unless_node().unwrap();
                Some((g.statements(), g.predicate()))
            }
            _ => None,
        };
        match guard {
            Some((statements, predicate)) => {
                for p in statements.iter().flat_map(|s| s.body().iter()) {
                    if is_value_pattern(&p) {
                        self.push(&p, true, false);
                    }
                    self.visit(&p);
                }
                self.visit(&predicate);
            }
            None => self.visit(&pattern),
        }
        if let Some(statements) = node.statements() {
            self.visit_statements_node(&statements);
        }
    }

    // The one statement of `"#{x}"` is not flagged.
    fn visit_embedded_statements_node(&mut self, node: &prism::EmbeddedStatementsNode<'pr>) {
        if let Some(statements) = node.statements() {
            self.plain = statements.body().iter().count() == 1;
            self.visit_statements_node(&statements);
        }
    }

    // Neither is the body of `def f = x`.
    fn visit_def_node(&mut self, node: &prism::DefNode<'pr>) {
        if let Some(receiver) = node.receiver() {
            self.visit(&receiver);
        }
        if let Some(parameters) = node.parameters() {
            self.visit_parameters_node(&parameters);
        }
        if let Some(body) = node.body() {
            self.plain = node.equal_loc().is_some();
            self.visit(&body);
            self.plain = false;
        }
    }

    fn visit_while_node(&mut self, node: &prism::WhileNode<'pr>) {
        self.push(&node.as_node(), false, true);
        prism::visit_while_node(self, node);
    }

    fn visit_until_node(&mut self, node: &prism::UntilNode<'pr>) {
        self.push(&node.as_node(), false, true);
        prism::visit_until_node(self, node);
    }

    fn visit_for_node(&mut self, node: &prism::ForNode<'pr>) {
        self.push(&node.as_node(), false, true);
        prism::visit_for_node(self, node);
    }

    fn visit_return_node(&mut self, node: &prism::ReturnNode<'pr>) {
        self.returns.push(extent(&node.as_node()));
        prism::visit_return_node(self, node);
    }

    // A `break` out of a lambda returns from it.
    fn visit_break_node(&mut self, node: &prism::BreakNode<'pr>) {
        self.returns.push(extent(&node.as_node()));
        prism::visit_break_node(self, node);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn lines(code: &str) -> Vec<(usize, usize, bool, bool)> {
        let line = |off: u32| code[..off as usize].matches('\n').count() + 1;
        let src = SourceLines::new(code.as_bytes());
        src.nodes
            .iter()
            .map(|n| (line(n.start), line(n.report), n.flagged, n.is_loop))
            .collect()
    }

    #[test]
    fn flagged_nodes() {
        // A statement, a modifier `if` (reported at its predicate) and
        // the statement it guards.
        assert_eq!(
            lines("x =\n  foo\nbar if\n  baz\n"),
            vec![
                (1, 2, true, false),
                (3, 4, true, false),
                (3, 3, true, false)
            ]
        );
        // An interpolation of one statement and an endless body are not.
        assert_eq!(
            lines("\"#{a}\"\ndef f = b\n"),
            vec![(1, 1, true, false), (2, 2, true, false)]
        );
        // A loop is found whether or not it is a statement.
        assert_eq!(
            lines("x = while a\n  b\nend\n"),
            vec![
                (1, 1, true, false),
                (1, 1, false, true),
                (2, 2, true, false)
            ]
        );
        assert_eq!(
            lines("while a\n  b\nend\n"),
            vec![(1, 1, true, true), (2, 2, true, false)]
        );
    }

    #[test]
    fn innermost_and_returns() {
        let code = "if a\n  return b\nend\nc\n";
        let src = SourceLines::new(code.as_bytes());
        let ret = code.find("return").unwrap();
        let inner = src.innermost(Loc(ret + 7, ret + 7)).unwrap();
        assert_eq!(src.node(inner).start as usize, ret);
        let outer = src.parent(inner).unwrap();
        assert_eq!(src.node(outer).start, 0);
        assert_eq!(src.parent(outer), None);
        assert!(src.is_return(Loc(ret, ret + 7)));
        assert!(!src.is_return(Loc(ret, ret + 5)));
        let c = code.rfind('c').unwrap();
        assert_eq!(
            src.node(src.innermost(Loc(c, c)).unwrap()).start as usize,
            c
        );
    }
}
