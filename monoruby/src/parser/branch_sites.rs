//!
//! The conditionals `Coverage`'s branch coverage counts in a source, as
//! CRuby's compiler declares them (`decl_branch_base` /
//! `add_trace_branch_coverage` in `prism_compile.c`).
//!
//! CRuby numbers the conditionals of a file, and the branches of each,
//! in the order its compiler first reaches them, and gives each the
//! position of a node it picks. That order is not the source order
//! everywhere (an `if` is declared after its condition, the `ensure`
//! body of a `begin` before its body), and nothing of it is kept when
//! a program is compiled here, so the source is parsed once more and
//! walked in CRuby's order. The lowerer puts a marker
//! (`NodeKind::CoverBranch`) at the start of each branch it lowers,
//! named by the same [`BranchKey`]; bytecodegen turns a marker into a
//! `Cover` of the branch's counter.
//!

use ruby_prism::{self as prism, Visit};

/// What kind of node a [`BranchKey`] names.
pub(crate) mod kind {
    pub const IF: u8 = 0;
    pub const UNLESS: u8 = 1;
    pub const WHILE: u8 = 2;
    pub const UNTIL: u8 = 3;
    pub const CASE: u8 = 4;
    pub const CASE_MATCH: u8 = 5;
    pub const SAFE_NAV: u8 = 6;
}

///
/// Names a conditional by its node: the kind, and the node's extent as
/// the lowerer's `Loc` has it (first byte, last byte).
///
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct BranchKey {
    pub kind: u8,
    pub start: u32,
    pub end: u32,
}

impl BranchKey {
    /// The key of the node of *kind* at *location*.
    pub(crate) fn new(kind: u8, location: &prism::Location<'_>) -> Self {
        let start = location.start() as u32;
        let end = (location.end() as u32).saturating_sub(1).max(start);
        Self { kind, start, end }
    }
}

/// First line, first column, last line, last column (columns in bytes,
/// the last one past the node), as CRuby's `rb_code_location_t`.
pub(crate) type CodePos = (i64, usize, i64, usize);

///
/// One conditional: its label in the result (`:if`, `:while`, ...), its
/// position, and its branches, by branch id.
///
#[derive(Debug, Clone)]
pub(crate) struct BranchBase {
    pub key: BranchKey,
    pub label: &'static str,
    pub pos: CodePos,
    pub arms: Vec<(&'static str, CodePos)>,
}

///
/// Every conditional of a source, in the order CRuby declares them.
///
pub(crate) fn branch_bases(code: &[u8], first_lineno: i64) -> Vec<BranchBase> {
    let options = prism::Options::default()
        .version(prism::Version::CRuby4_0)
        .build();
    let result = super::with_prism_stack(code.len(), || prism::parse_with_options(code, &options));
    let mut line_tops = vec![0usize];
    for (i, b) in code.iter().enumerate() {
        if *b == b'\n' {
            line_tops.push(i + 1);
        }
    }
    let mut walker = Walker {
        line_tops,
        first_lineno,
        bases: vec![],
    };
    walker.visit(&result.node());
    // CRuby ignores a conditional that starts on line 0 or before (an
    // `eval` given such a line number).
    walker.bases.retain(|b| b.pos.0 > 0);
    walker.bases
}

struct Walker {
    line_tops: Vec<usize>,
    first_lineno: i64,
    bases: Vec<BranchBase>,
}

impl Walker {
    fn line_column(&self, offset: usize) -> (i64, usize) {
        let line = self.line_tops.partition_point(|&t| t <= offset);
        let top = self.line_tops[line - 1];
        (line as i64 - 1 + self.first_lineno, offset - top)
    }

    fn pos(&self, location: &prism::Location<'_>) -> CodePos {
        self.span(location.start() as usize, location.end() as usize)
    }

    fn span(&self, start: usize, end: usize) -> CodePos {
        let (l1, c1) = self.line_column(start);
        let (l2, c2) = self.line_column(end);
        (l1, c1, l2, c2)
    }

    fn declare(
        &mut self,
        key: BranchKey,
        label: &'static str,
        pos: CodePos,
        arms: Vec<(&'static str, CodePos)>,
    ) {
        self.bases.push(BranchBase {
            key,
            label,
            pos,
            arms,
        });
    }

    fn visit_opt_statements<'pr>(&mut self, stmts: Option<prism::StatementsNode<'pr>>) {
        if let Some(s) = stmts {
            self.visit_statements_node(&s);
        }
    }

    fn visit_else<'pr>(&mut self, else_: Option<prism::ElseNode<'pr>>) {
        if let Some(e) = else_ {
            self.visit_opt_statements(e.statements());
        }
    }

    /// The position of an `else` clause's branch: its statements, or
    /// the clause when it has none.
    fn else_pos(&self, else_: &prism::ElseNode<'_>) -> CodePos {
        match else_.statements() {
            Some(s) => self.pos(&s.location()),
            None => self.pos(&else_.location()),
        }
    }

    ///
    /// `if` / `unless` (`pm_compile_conditional`): declared after the
    /// condition, and only when both of its sides can be reached.
    ///
    fn conditional<'pr>(
        &mut self,
        is_if: bool,
        node: &prism::Node<'pr>,
        predicate: prism::Node<'pr>,
        statements: Option<prism::StatementsNode<'pr>>,
        subsequent: Option<prism::Node<'pr>>,
    ) {
        self.visit(&predicate);
        let (then_ref, else_ref) = cond_refs(&predicate);
        if then_ref && else_ref {
            let location = node.location();
            let pos = self.pos(&location);
            let then_pos = match &statements {
                Some(s) => self.pos(&s.location()),
                None if is_if => {
                    let end = predicate.location().end() as usize;
                    self.span(end, end)
                }
                None => pos,
            };
            let else_pos = match &subsequent {
                None => pos,
                Some(prism::Node::ElseNode { .. }) => {
                    self.else_pos(&subsequent.as_ref().unwrap().as_else_node().unwrap())
                }
                Some(sub) => self.pos(&sub.location()),
            };
            let arms = if is_if {
                vec![("then", then_pos), ("else", else_pos)]
            } else {
                vec![("else", then_pos), ("then", else_pos)]
            };
            let (k, label) = if is_if {
                (kind::IF, "if")
            } else {
                (kind::UNLESS, "unless")
            };
            self.declare(BranchKey::new(k, &location), label, pos, arms);
        }
        // A side the condition never takes is not compiled at all.
        if then_ref {
            self.visit_opt_statements(statements);
        }
        if else_ref && let Some(sub) = subsequent {
            self.visit(&sub);
        }
    }

    /// `while` / `until` (`pm_compile_loop`): declared before the body,
    /// which is compiled before the condition.
    fn r#loop<'pr>(
        &mut self,
        is_while: bool,
        node: &prism::Node<'pr>,
        predicate: prism::Node<'pr>,
        statements: Option<prism::StatementsNode<'pr>>,
    ) {
        let location = node.location();
        let pos = self.pos(&location);
        let body = match &statements {
            Some(s) => self.pos(&s.location()),
            None => pos,
        };
        let (k, label) = if is_while {
            (kind::WHILE, "while")
        } else {
            (kind::UNTIL, "until")
        };
        self.declare(
            BranchKey::new(k, &location),
            label,
            pos,
            vec![("body", body)],
        );
        self.visit_opt_statements(statements);
        self.visit(&predicate);
    }
}

///
/// Whether CRuby's `pm_compile_branch_condition` makes the code of a
/// condition jump to its true side and to its false side: a literal
/// condition reaches only one of them, and the conditional is then not
/// declared.
///
fn cond_refs(cond: &prism::Node<'_>) -> (bool, bool) {
    match cond {
        // The left side of `a && b` can only jump to the false side,
        // the left side of `a || b` only to the true side.
        prism::Node::AndNode { .. } => {
            let n = cond.as_and_node().unwrap();
            let left = cond_refs(&n.left()).1;
            let (t, e) = cond_refs(&n.right());
            (t, e || left)
        }
        prism::Node::OrNode { .. } => {
            let n = cond.as_or_node().unwrap();
            let left = cond_refs(&n.left()).0;
            let (t, e) = cond_refs(&n.right());
            (t || left, e)
        }
        prism::Node::FalseNode { .. } | prism::Node::NilNode { .. } => (false, true),
        prism::Node::FloatNode { .. }
        | prism::Node::ImaginaryNode { .. }
        | prism::Node::IntegerNode { .. }
        | prism::Node::LambdaNode { .. }
        | prism::Node::RationalNode { .. }
        | prism::Node::RegularExpressionNode { .. }
        | prism::Node::StringNode { .. }
        | prism::Node::SymbolNode { .. }
        | prism::Node::TrueNode { .. } => (true, false),
        _ => match putobject(cond) {
            Some(true) => (true, false),
            Some(false) => (false, true),
            None => (true, true),
        },
    }
}

///
/// When CRuby compiles *node* to one `putobject`: whether the object is
/// truthy.
///
fn putobject(node: &prism::Node<'_>) -> Option<bool> {
    match node {
        prism::Node::TrueNode { .. }
        | prism::Node::IntegerNode { .. }
        | prism::Node::FloatNode { .. }
        | prism::Node::RationalNode { .. }
        | prism::Node::ImaginaryNode { .. }
        | prism::Node::SymbolNode { .. }
        | prism::Node::RegularExpressionNode { .. }
        | prism::Node::SourceLineNode { .. }
        | prism::Node::SourceEncodingNode { .. } => Some(true),
        prism::Node::FalseNode { .. } => Some(false),
        prism::Node::RangeNode { .. } => {
            let n = node.as_range_node().unwrap();
            let literal = |e: Option<prism::Node<'_>>| match e {
                None => true,
                Some(prism::Node::IntegerNode { .. }) | Some(prism::Node::NilNode { .. }) => true,
                _ => false,
            };
            (literal(n.left()) && literal(n.right())).then_some(true)
        }
        prism::Node::ParenthesesNode { .. } => {
            let body = node.as_parentheses_node().unwrap().body()?;
            let stmts = body.as_statements_node()?;
            let body = stmts.body();
            if body.len() != 1 {
                return None;
            }
            putobject(&body.first()?)
        }
        _ => None,
    }
}

impl<'pr> Visit<'pr> for Walker {
    fn visit_if_node(&mut self, node: &prism::IfNode<'pr>) {
        self.conditional(
            true,
            &node.as_node(),
            node.predicate(),
            node.statements(),
            node.subsequent(),
        );
    }

    /// CRuby compiles `unless c; a; else; b; end` as `if c; b; else; a;
    /// end`, the `else` clause first.
    fn visit_unless_node(&mut self, node: &prism::UnlessNode<'pr>) {
        let else_ = node.else_clause().and_then(|e| e.statements());
        self.conditional(
            false,
            &node.as_node(),
            node.predicate(),
            else_,
            node.statements().map(|s| s.as_node()),
        );
    }

    fn visit_while_node(&mut self, node: &prism::WhileNode<'pr>) {
        self.r#loop(true, &node.as_node(), node.predicate(), node.statements());
    }

    fn visit_until_node(&mut self, node: &prism::UntilNode<'pr>) {
        self.r#loop(false, &node.as_node(), node.predicate(), node.statements());
    }

    /// `case` / `when` (`pm_compile_case_node`).
    fn visit_case_node(&mut self, node: &prism::CaseNode<'pr>) {
        let location = node.location();
        let pos = self.pos(&location);
        let clauses: Vec<_> = node
            .conditions()
            .iter()
            .filter_map(|c| c.as_when_node())
            .collect();
        let mut arms: Vec<_> = clauses
            .iter()
            .map(|w| {
                let p = match w.statements() {
                    Some(s) => self.pos(&s.location()),
                    None => self.pos(&w.location()),
                };
                ("when", p)
            })
            .collect();
        let else_pos = match node.else_clause() {
            Some(e) => self.else_pos(&e),
            None => pos,
        };
        arms.push(("else", else_pos));
        self.declare(BranchKey::new(kind::CASE, &location), "case", pos, arms);
        match node.predicate() {
            // With a subject, each clause compiles its conditions and
            // then its body; the subject itself comes after them all.
            Some(predicate) => {
                for w in &clauses {
                    for c in w.conditions().iter() {
                        self.visit(&c);
                    }
                    self.visit_opt_statements(w.statements());
                }
                self.visit(&predicate);
            }
            // Without one, the bodies go first.
            None => {
                for w in &clauses {
                    self.visit_opt_statements(w.statements());
                    for c in w.conditions().iter() {
                        self.visit(&c);
                    }
                }
            }
        }
        self.visit_else(node.else_clause());
    }

    /// `case` / `in` (`pm_compile_case_match_node`).
    fn visit_case_match_node(&mut self, node: &prism::CaseMatchNode<'pr>) {
        let location = node.location();
        let pos = self.pos(&location);
        let clauses: Vec<_> = node
            .conditions()
            .iter()
            .filter_map(|c| c.as_in_node())
            .collect();
        let mut arms: Vec<_> = clauses
            .iter()
            .map(|c| {
                let p = match c.statements() {
                    Some(s) => self.pos(&s.location()),
                    None => self.pos(&c.location()),
                };
                ("in", p)
            })
            .collect();
        let else_pos = match node.else_clause() {
            Some(e) => self.else_pos(&e),
            None => pos,
        };
        arms.push(("else", else_pos));
        self.declare(
            BranchKey::new(kind::CASE_MATCH, &location),
            "case",
            pos,
            arms,
        );
        if let Some(predicate) = node.predicate() {
            self.visit(&predicate);
        }
        for c in &clauses {
            self.visit_opt_statements(c.statements());
            // A guard (`in pat if cond`) is part of the pattern, not a
            // conditional of its own.
            let pattern = c.pattern();
            match &pattern {
                prism::Node::IfNode { .. } => {
                    let g = pattern.as_if_node().unwrap();
                    self.visit_opt_statements(g.statements());
                    self.visit(&g.predicate());
                }
                prism::Node::UnlessNode { .. } => {
                    let g = pattern.as_unless_node().unwrap();
                    self.visit_opt_statements(g.statements());
                    self.visit(&g.predicate());
                }
                _ => self.visit(&pattern),
            }
        }
        self.visit_else(node.else_clause());
    }

    /// `recv&.m(args)` (`pm_compile_call`): declared once the receiver
    /// is compiled.
    fn visit_call_node(&mut self, node: &prism::CallNode<'pr>) {
        if !node.is_safe_navigation() {
            prism::visit_call_node(self, node);
            return;
        }
        if let Some(r) = node.receiver() {
            self.visit(&r);
        }
        let location = node.location();
        // From the call to the end of the latest of its closing
        // parenthesis, its arguments and its name.
        let end = [
            node.closing_loc().map(|l| l.end()),
            node.arguments().map(|a| a.location().end()),
            node.message_loc().map(|l| l.end()),
        ]
        .into_iter()
        .flatten()
        .max()
        .unwrap_or(location.end());
        let pos = self.span(location.start() as usize, end as usize);
        self.declare(
            BranchKey::new(kind::SAFE_NAV, &location),
            "&.",
            pos,
            vec![("then", pos), ("else", pos)],
        );
        if let Some(a) = node.arguments() {
            self.visit_arguments_node(&a);
        }
        if let Some(b) = node.block() {
            self.visit(&b);
        }
    }

    /// `begin` (`pm_compile_ensure` / `pm_compile_rescue`): the `ensure`
    /// body is compiled first, then the `rescue` clauses, the body and
    /// the `else` clause.
    fn visit_begin_node(&mut self, node: &prism::BeginNode<'pr>) {
        if let Some(e) = node.ensure_clause() {
            self.visit_opt_statements(e.statements());
        }
        if let Some(r) = node.rescue_clause() {
            self.visit_rescue_node(&r);
        }
        self.visit_opt_statements(node.statements());
        self.visit_else(node.else_clause());
    }

    /// `a rescue b`: the rescue expression is compiled first.
    fn visit_rescue_modifier_node(&mut self, node: &prism::RescueModifierNode<'pr>) {
        self.visit(&node.rescue_expression());
        self.visit(&node.expression());
    }

    /// `defined?(expr)` does not compile *expr*.
    fn visit_defined_node(&mut self, _: &prism::DefinedNode<'pr>) {}
}

#[cfg(test)]
mod tests {
    use super::*;

    fn labels(code: &str) -> Vec<(&'static str, CodePos, Vec<&'static str>)> {
        branch_bases(code.as_bytes(), 1)
            .into_iter()
            .map(|b| (b.label, b.pos, b.arms.iter().map(|a| a.0).collect()))
            .collect()
    }

    #[test]
    fn order_and_positions() {
        let code = "if a&.b\n  1\nend\nx = 1 unless c\nwhile d do e end\n";
        let bases = labels(code);
        assert_eq!(bases[0].0, "&.");
        assert_eq!(bases[0].1, (1, 3, 1, 7));
        assert_eq!(bases[1], ("if", (1, 0, 3, 3), vec!["then", "else"]));
        assert_eq!(bases[2], ("unless", (4, 0, 4, 14), vec!["else", "then"]));
        assert_eq!(bases[3], ("while", (5, 0, 5, 16), vec!["body"]));
    }

    #[test]
    fn literal_conditions() {
        for cond in ["true", "nil", "(true)", "x && false", "x || :a"] {
            assert!(
                labels(&format!("if {cond} then 1 else 2 end\n")).is_empty(),
                "{cond}"
            );
        }
        // `1..2` in a condition is a flip-flop.
        for cond in ["x", "(nil)", "false && x", "true || x", "!true", "1..2"] {
            assert_eq!(
                labels(&format!("if {cond} then 1 end\n")).len(),
                1,
                "{cond}"
            );
        }
    }

    #[test]
    fn unreachable_side() {
        assert!(labels("if false\n  x = 1\n  x ? 1 : 2\nend\n").is_empty());
        assert_eq!(labels("if true\n  1\nelse\n  a ? 1 : 2\nend\n").len(), 0);
        assert_eq!(labels("if true\n  a ? 1 : 2\nend\n").len(), 1);
    }

    #[test]
    fn unless_else_first() {
        let code = "unless c\n  a if b\nelse\n  d if e\nend\n";
        let bases = labels(code);
        assert_eq!(bases[0], ("unless", (1, 0, 5, 3), vec!["else", "then"]));
        assert_eq!(bases[1].1.0, 4);
        assert_eq!(bases[2].1.0, 2);
    }

    #[test]
    fn begin_order() {
        let code = "begin\n  a if b\nrescue\n  c if d\nensure\n  e if f\nend\n";
        let lines: Vec<_> = labels(code).iter().map(|b| b.1.0).collect();
        assert_eq!(lines, vec![6, 4, 2]);
    }
}
