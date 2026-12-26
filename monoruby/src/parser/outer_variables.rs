//!
//! Which local variables of its enclosing scopes a block touches, and how
//! those variables are assigned.
//!
//! A Ractor's block may touch none of them, and a shareable Proc may only
//! read the ones that are assigned once: CRuby's compiler records both for
//! every body (`outer_variables` and `lvar_states` of an iseq). Nothing
//! else needs them, so they are worked out here from the source when a
//! block is handed to `Ractor.new` or made shareable.
//!

use super::prism_backend::location_to_loc;
use crate::HashMap;
use crate::ast::Loc;
use ruby_prism::{self as prism, Visit};

/// A variable of an enclosing scope that the block names.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct OuterVariable {
    /// The name as the source spells it.
    pub name: Vec<u8>,
    /// The block (or something in it) assigns to the variable.
    pub written: bool,
    /// The variable is assigned at more than one place.
    pub reassigned: bool,
    /// How many scopes between the block and the variable's own hold
    /// another variable of this name (one declared after the block).
    pub shadows: usize,
    /// How many scopes out of the block it lives (0: the nearest).
    pub depth: usize,
}

/// What a block takes from outside of it.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub(crate) struct OuterVariables {
    /// The block yields to the block of its method.
    pub uses_yield: bool,
    /// In the order in which the names are first declared in the source.
    pub variables: Vec<OuterVariable>,
}

///
/// What the block or lambda literal at *target* of *code* takes from
/// outside. *scopes* are the locals of the scopes *code* was evaluated in,
/// the outermost first (none for a file).
///
/// `None` when no block is written there.
///
pub(crate) fn outer_variables(
    code: &[u8],
    target: Loc,
    scopes: Vec<Vec<Vec<u8>>>,
) -> Option<OuterVariables> {
    let options = prism::Options::default()
        .version(prism::Version::CRuby4_0)
        .scopes(
            scopes
                .iter()
                .map(|names| prism::Scope::default().locals(names.clone()))
                .chain((!scopes.is_empty()).then(prism::Scope::default))
                .collect::<Vec<_>>(),
        )
        .build();
    super::with_prism_stack(code.len(), || {
        let result = prism::parse_with_options(code, &options);
        let mut walker = Walker {
            target,
            ..Default::default()
        };
        for names in scopes {
            walker.push_scope(names);
        }
        walker.visit(&result.node());
        walker.finish()
    })
}

/// The locals of a scope, and how many places assign to each.
#[derive(Default)]
struct Scope {
    writes: HashMap<Vec<u8>, usize>,
}

/// The block looked for, once the walk has come to it.
struct Found {
    /// Its position in [`Walker::stack`].
    level: usize,
    /// The scopes around it, as [`Walker::stack`] had them.
    outer: Vec<usize>,
    uses_yield: bool,
    /// The variable (its scope and name) and whether the block writes it.
    uses: Vec<(usize, Vec<u8>, bool)>,
}

#[derive(Default)]
struct Walker {
    target: Loc,
    scopes: Vec<Scope>,
    /// The scopes around the node being visited, the outermost first.
    stack: Vec<usize>,
    /// Every name declared, in the order of the source.
    declared: Vec<Vec<u8>>,
    /// The walk is inside the block looked for (and not in a `def` or a
    /// class body there, whose `yield` is another one).
    in_target: bool,
    found: Option<Found>,
}

impl Walker {
    fn push_scope(&mut self, names: impl IntoIterator<Item = Vec<u8>>) {
        let mut scope = Scope::default();
        for name in names {
            if !self.declared.contains(&name) {
                self.declared.push(name.clone());
            }
            scope.writes.insert(name, 0);
        }
        self.stack.push(self.scopes.len());
        self.scopes.push(scope);
    }

    fn in_scope(&mut self, locals: prism::ConstantList<'_>, f: impl FnOnce(&mut Self)) {
        self.push_scope(locals.iter().map(|id| id.as_slice().to_vec()));
        f(self);
        self.stack.pop();
    }

    /// The body of a `def`, a class or a module.
    fn in_closed_scope(&mut self, locals: prism::ConstantList<'_>, f: impl FnOnce(&mut Self)) {
        let in_target = std::mem::take(&mut self.in_target);
        self.in_scope(locals, f);
        self.in_target = in_target;
    }

    /// The scope of a block or a lambda literal at *location*.
    fn in_block(
        &mut self,
        location: prism::Location<'_>,
        locals: prism::ConstantList<'_>,
        f: impl FnOnce(&mut Self),
    ) {
        let is_target = self.found.is_none() && location_to_loc(&location) == self.target;
        if is_target {
            self.found = Some(Found {
                level: self.stack.len(),
                outer: self.stack.clone(),
                uses_yield: false,
                uses: vec![],
            });
            self.in_target = true;
        }
        self.in_scope(locals, f);
        if is_target {
            self.in_target = false;
        }
    }

    fn access(&mut self, name: prism::ConstantId<'_>, depth: u32, write: bool) {
        let Some(level) = self.stack.len().checked_sub(depth as usize + 1) else {
            return;
        };
        let scope = self.stack[level];
        let name = name.as_slice().to_vec();
        if write {
            *self.scopes[scope].writes.entry(name.clone()).or_default() += 1;
        }
        // The stack is as deep as the block's own scope only inside it.
        if let Some(found) = &mut self.found
            && level < found.level
            && self.stack.len() > found.level
            && self.stack[..found.level] == found.outer
            && self.in_target
        {
            match found
                .uses
                .iter_mut()
                .find(|(s, n, _)| *s == scope && *n == name)
            {
                Some((_, _, written)) => *written |= write,
                None => found.uses.push((scope, name, write)),
            }
        }
    }

    fn finish(self) -> Option<OuterVariables> {
        let Found {
            outer,
            uses_yield,
            uses,
            ..
        } = self.found?;
        let mut variables: Vec<_> = uses
            .into_iter()
            .map(|(scope, name, written)| OuterVariable {
                written,
                reassigned: self.scopes[scope].writes.get(&name).is_some_and(|n| *n > 1),
                shadows: outer
                    .iter()
                    .rev()
                    .take_while(|s| **s != scope)
                    .filter(|s| self.scopes[**s].writes.contains_key(&name))
                    .count(),
                depth: outer.iter().rev().take_while(|s| **s != scope).count(),
                name,
            })
            .collect();
        variables.sort_by_key(|v| self.declared.iter().position(|n| *n == v.name));
        Some(OuterVariables {
            uses_yield,
            variables,
        })
    }

    /// Which way a condition written as a literal goes. CRuby compiles only
    /// that side of an `if`, so what the other one does with a variable
    /// does not count.
    fn static_condition(node: &prism::Node<'_>) -> Option<bool> {
        use prism::Node::*;
        match node {
            NilNode { .. } | FalseNode { .. } => Some(false),
            TrueNode { .. }
            | IntegerNode { .. }
            | FloatNode { .. }
            | RationalNode { .. }
            | ImaginaryNode { .. }
            | StringNode { .. }
            | SymbolNode { .. }
            | RegularExpressionNode { .. } => Some(true),
            _ => None,
        }
    }

    /// Whether the default value of a keyword parameter is one the
    /// compiler keeps with the parameter, without code that assigns it.
    fn is_literal_default(node: &prism::Node<'_>) -> bool {
        use prism::Node::*;
        matches!(
            node,
            NilNode { .. }
                | TrueNode { .. }
                | FalseNode { .. }
                | IntegerNode { .. }
                | FloatNode { .. }
                | RationalNode { .. }
                | ImaginaryNode { .. }
                | SymbolNode { .. }
                | RegularExpressionNode { .. }
                | SourceLineNode { .. }
                | SourceEncodingNode { .. }
        )
    }
}

impl<'pr> Visit<'pr> for Walker {
    fn visit_program_node(&mut self, node: &prism::ProgramNode<'pr>) {
        self.in_scope(node.locals(), |w| prism::visit_program_node(w, node));
    }

    fn visit_block_node(&mut self, node: &prism::BlockNode<'pr>) {
        self.in_block(node.location(), node.locals(), |w| {
            prism::visit_block_node(w, node)
        });
    }

    fn visit_lambda_node(&mut self, node: &prism::LambdaNode<'pr>) {
        self.in_block(node.location(), node.locals(), |w| {
            prism::visit_lambda_node(w, node)
        });
    }

    fn visit_def_node(&mut self, node: &prism::DefNode<'pr>) {
        if let Some(receiver) = node.receiver() {
            self.visit(&receiver);
        }
        self.in_closed_scope(node.locals(), |w| {
            if let Some(params) = node.parameters() {
                w.visit_parameters_node(&params);
            }
            if let Some(body) = node.body() {
                w.visit(&body);
            }
        });
    }

    fn visit_class_node(&mut self, node: &prism::ClassNode<'pr>) {
        self.visit(&node.constant_path());
        if let Some(superclass) = node.superclass() {
            self.visit(&superclass);
        }
        self.in_closed_scope(node.locals(), |w| {
            if let Some(body) = node.body() {
                w.visit(&body);
            }
        });
    }

    fn visit_module_node(&mut self, node: &prism::ModuleNode<'pr>) {
        self.visit(&node.constant_path());
        self.in_closed_scope(node.locals(), |w| {
            if let Some(body) = node.body() {
                w.visit(&body);
            }
        });
    }

    fn visit_singleton_class_node(&mut self, node: &prism::SingletonClassNode<'pr>) {
        self.visit(&node.expression());
        self.in_closed_scope(node.locals(), |w| {
            if let Some(body) = node.body() {
                w.visit(&body);
            }
        });
    }

    fn visit_if_node(&mut self, node: &prism::IfNode<'pr>) {
        let condition = Self::static_condition(&node.predicate());
        self.visit(&node.predicate());
        if condition != Some(false)
            && let Some(body) = node.statements()
        {
            self.visit_statements_node(&body);
        }
        if condition != Some(true)
            && let Some(rest) = node.subsequent()
        {
            self.visit(&rest);
        }
    }

    fn visit_unless_node(&mut self, node: &prism::UnlessNode<'pr>) {
        let condition = Self::static_condition(&node.predicate());
        self.visit(&node.predicate());
        if condition != Some(true)
            && let Some(body) = node.statements()
        {
            self.visit_statements_node(&body);
        }
        if condition != Some(false)
            && let Some(rest) = node.else_clause()
        {
            self.visit_else_node(&rest);
        }
    }

    // A variable that stands alone as a statement whose value nothing
    // takes leaves no code, so it is not an access.
    fn visit_statements_node(&mut self, node: &prism::StatementsNode<'pr>) {
        let body = node.body();
        let last = body.iter().count().saturating_sub(1);
        for (i, stmt) in body.iter().enumerate() {
            if i == last || stmt.as_local_variable_read_node().is_none() {
                self.visit(&stmt);
            }
        }
    }

    // CRuby compiles an `ensure` clause twice: for the normal end of the
    // body, and for an exception.
    fn visit_ensure_node(&mut self, node: &prism::EnsureNode<'pr>) {
        prism::visit_ensure_node(self, node);
        prism::visit_ensure_node(self, node);
    }

    fn visit_yield_node(&mut self, node: &prism::YieldNode<'pr>) {
        if self.in_target
            && let Some(found) = &mut self.found
        {
            found.uses_yield = true;
        }
        prism::visit_yield_node(self, node);
    }

    fn visit_local_variable_read_node(&mut self, node: &prism::LocalVariableReadNode<'pr>) {
        self.access(node.name(), node.depth(), false);
    }

    fn visit_local_variable_write_node(&mut self, node: &prism::LocalVariableWriteNode<'pr>) {
        self.visit(&node.value());
        self.access(node.name(), node.depth(), true);
    }

    fn visit_local_variable_target_node(&mut self, node: &prism::LocalVariableTargetNode<'pr>) {
        self.access(node.name(), node.depth(), true);
    }

    fn visit_local_variable_operator_write_node(
        &mut self,
        node: &prism::LocalVariableOperatorWriteNode<'pr>,
    ) {
        self.visit(&node.value());
        self.access(node.name(), node.depth(), true);
    }

    fn visit_local_variable_and_write_node(
        &mut self,
        node: &prism::LocalVariableAndWriteNode<'pr>,
    ) {
        self.visit(&node.value());
        self.access(node.name(), node.depth(), true);
    }

    fn visit_local_variable_or_write_node(&mut self, node: &prism::LocalVariableOrWriteNode<'pr>) {
        self.visit(&node.value());
        self.access(node.name(), node.depth(), true);
    }

    fn visit_required_parameter_node(&mut self, node: &prism::RequiredParameterNode<'pr>) {
        self.access(node.name(), 0, true);
    }

    fn visit_optional_parameter_node(&mut self, node: &prism::OptionalParameterNode<'pr>) {
        self.visit(&node.value());
        self.access(node.name(), 0, true);
    }

    fn visit_rest_parameter_node(&mut self, node: &prism::RestParameterNode<'pr>) {
        if let Some(name) = node.name() {
            self.access(name, 0, true);
        }
    }

    fn visit_required_keyword_parameter_node(
        &mut self,
        node: &prism::RequiredKeywordParameterNode<'pr>,
    ) {
        self.access(node.name(), 0, true);
    }

    fn visit_optional_keyword_parameter_node(
        &mut self,
        node: &prism::OptionalKeywordParameterNode<'pr>,
    ) {
        self.visit(&node.value());
        self.access(node.name(), 0, true);
        if !Self::is_literal_default(&node.value()) {
            self.access(node.name(), 0, true);
        }
    }

    fn visit_keyword_rest_parameter_node(&mut self, node: &prism::KeywordRestParameterNode<'pr>) {
        if let Some(name) = node.name() {
            self.access(name, 0, true);
        }
    }

    fn visit_block_parameter_node(&mut self, node: &prism::BlockParameterNode<'pr>) {
        if let Some(name) = node.name() {
            self.access(name, 0, true);
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The variables of the block that starts at `@` in *code*, as `name`
    /// with `=` when the block writes it, `!` when it is reassigned and
    /// `+` per shadowing scope, and `yield` in front.
    fn vars(code: &str, scopes: &[&[&str]]) -> String {
        let start = code.find('@').unwrap();
        let end = code.find('$').unwrap() - 2;
        let code = code.replace(['@', '$'], "");
        let scopes = scopes
            .iter()
            .map(|s| s.iter().map(|n| n.as_bytes().to_vec()).collect())
            .collect();
        let res = outer_variables(code.as_bytes(), Loc(start, end), scopes).unwrap();
        let mut list = vec![];
        if res.uses_yield {
            list.push("yield".to_string());
        }
        for v in res.variables {
            let mut s = String::from_utf8(v.name).unwrap();
            if v.written {
                s.push('=');
            }
            if v.reassigned {
                s.push('!');
            }
            s.push_str(&"+".repeat(v.shadows));
            list.push(s);
        }
        list.join(" ")
    }

    #[test]
    fn outer_variables_of_blocks() {
        for (code, expected) in [
            ("a = 1; f @{ a }$", "a"),
            ("a = 1; f @{ b = 2; b }$", ""),
            ("a = 1; f @{ a = 2 }$", "a=!"),
            ("a = 1; f @{ a; 1 }$", ""),
            ("a = 1; f @{ [1].each { a += 1 } }$", "a=!"),
            ("b = a = 1; f @{ [b, a] }$; a = 3", "b a!"),
            ("a = 1; g { f @{ a }$; a }", "a"),
            ("a = 1; f @{ g { |a| a } }$", ""),
            ("a = 1; f @{ def m = yield; 1 }$", ""),
            ("a = 1; f @{ class C; a = 1; end }$", ""),
            ("def m; f @{ g { yield } }$; end", "yield"),
            (
                "def m(a, b = 1, *c, d:, e: 1, g: x, **h, &i); f @{ [a, b, c, d, e, g, h, i] }$; end",
                "a b c d e g! h i",
            ),
            ("a, b = 1, 2; f(@-> { a + b }$)", "a b"),
            ("a ||= 1; f @{ a }$", "a"),
            ("begin; ensure; a = 1; end; f @{ a }$", "a!"),
            ("/(?<a>.)/ =~ x; f @{ a }$", "a"),
            ("for a in x; end; f @{ a }$", "a"),
            ("a = 1; f @{ g(a:) }$", "a"),
            ("a = 1; f @{ a }$; f { a }", "a"),
            ("a = 1; a &&= 2; f @{ a }$", "a!"),
            ("a = 1; f @{ a &&= 2; a ||= 3 }$", "a=!"),
            ("a = 1; f @{ module M; a = 1; end }$", ""),
            ("a = 1; f @{ class << a; a = 1; self; end }$", "a"),
            ("a = 1; f @{ class C < a; end }$", "a"),
            ("a = 1; f @{ def a.m; a = 1; end }$", "a"),
            ("def m(a: g); f @{ a }$; end", "a!"),
            ("a = 1; g { f @{ a }$; a = 2 }", "a!"),
            ("a = 1; a = 2 if false; f @{ a }$", "a"),
            ("a = 1; a = 2 if 1; f @{ a }$", "a!"),
            ("a = 1; if true; else a = 2; end; f @{ a }$", "a"),
            ("a = 1; if g; a = 2; else a = 3; end; f @{ a }$", "a!"),
            ("a = 1; a = 2 unless :x; f @{ a }$", "a"),
            ("a = 1; unless nil; else a = 2; end; f @{ a }$", "a"),
            ("a = 1; unless g; 1; else a = 2; end; f @{ a }$", "a!"),
            ("a = 1; f @{ a if false; 3 }$", ""),
        ] {
            assert_eq!(vars(code, &[]), expected, "{code}");
        }
    }

    #[test]
    fn outer_variables_in_eval() {
        assert_eq!(vars("f @{ a }$", &[&["a"]]), "a");
        assert_eq!(vars("f @{ a }$", &[&["b"]]), "");
        assert_eq!(vars("f @{ [a, b] }$", &[&["a"], &["b"]]), "a b");
    }

    #[test]
    fn no_block_there() {
        assert_eq!(outer_variables(b"a = 1", Loc(0, 4), vec![]), None);
    }
}
