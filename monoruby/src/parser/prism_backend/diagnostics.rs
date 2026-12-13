//!
//! The warnings CRuby prints at parse time that prism leaves out or
//! reports differently, recovered by walking the tree.
//!

use super::*;

/// The level CRuby reports a prism warning at.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum PrismWarningLevel {
    /// `rb_warn`: printed unless `$VERBOSE` is `nil`.
    Default,
    /// `rb_warning`: printed only when `$VERBOSE` is `true` (`-w`).
    Verbose,
    /// "regex literal in condition" / "… in flip-flop": `Default` for a
    /// plain regexp literal, `Verbose` for an interpolated one. The two
    /// share their text, so the node decides.
    RegexpLiteral,
}

/// The level of one of prism's warnings, told from its message: every
/// `PM_WARN_*` of prism's `diagnostic.c` except the Ruby 3.3 wording of
/// "found '= literal' in conditional" (monoruby parses as Ruby 4.0),
/// "… is too big for a number variable", which the lowerer raises where
/// it resolves the reference, and "shebang line ending with \r …",
/// which prism keeps for a main script (`take_cli_shebang_cr`). Each
/// wording and level was checked against CRuby 4.0.9. `None` for
/// anything else.
pub(super) fn prism_warning_level(msg: &str) -> Option<PrismWarningLevel> {
    use PrismWarningLevel::*;
    let level = match msg {
        "END in method; use at_exit"
        | "found '= literal' in conditional, should be =="
        | "integer literal in flip-flop"
        | "string literal in condition"
        | "string literal in flip-flop"
        | "... at EOL, should be parenthesized?"
        | "encountered \\r in middle of line, treated as a mere space" => Default,
        "regex literal in condition" | "regex literal in flip-flop" => RegexpLiteral,
        "literal in condition"
        | "literal in flip-flop"
        | "symbol literal in condition"
        | "symbol literal in flip-flop"
        | "statement not reached"
        | "'frozen_string_literal' is ignored after any tokens"
        | "'shareable_constant_value' is ignored unless in comment-only line"
        | "ambiguous first argument; put parentheses or a space even after `-` operator"
        | "ambiguous first argument; put parentheses or a space even after `+` operator"
        | "ambiguous `&` has been interpreted as an argument prefix"
        | "ambiguous `*` has been interpreted as an argument prefix"
        | "ambiguous `**` has been interpreted as an argument prefix"
        | "ambiguous `/`; wrap regexp in parentheses or add a space after `/` operator" => Verbose,
        // A repeated static key in a Hash literal or in the keyword
        // arguments of a call (`pm_hash_key_static_literals_add`),
        // placed at the key that is overwritten.
        _ if msg.starts_with("key ") && msg.contains(" is duplicated and overwritten on line ") => {
            Default
        }
        // `"\C- "`, `"\M-<TAB>"`: a space or a tab as the character of
        // a control / meta escape.
        _ if msg.starts_with("invalid character syntax; use ") => Default,
        // prism decides where it applies (not at the top level of an
        // eval or of `-e`) and skips `_`-prefixed names, as CRuby's own
        // check does.
        _ if msg.starts_with(UNUSED_LOCAL_WARNING) => Verbose,
        // A statement whose value nothing uses — "a variable", "a
        // literal", "==", "self", "defined?" … prism leaves out the last
        // statement of an eval, which is the eval's value.
        _ if msg.starts_with("possibly useless use of ") && msg.ends_with(" in void context") => {
            Verbose
        }
        _ if msg.starts_with("'when' clause on line ") && msg.ends_with(" and is ignored") => {
            Verbose
        }
        // `a +1`, `a *b`, `a /1`, `a <<EOS` … after a local variable or
        // a literal: "seems like unary operator", "argument prefix",
        // "regexp literal", "string literal", "here document".
        _ if msg.starts_with('\'')
            && msg.contains(
                "' after local variable or literal is interpreted as binary operator \
                 even though it seems like ",
            ) =>
        {
            Verbose
        }
        // `1 < a >= 0`.
        _ if msg.starts_with("comparison '") && msg.ends_with("' after comparison") => Verbose,
        _ if msg.starts_with("Float ") && msg.ends_with(" out of range") => Verbose,
        _ if msg.starts_with("mismatched indentations at '") => Verbose,
        // A magic comment prism knows with a value it does not:
        // `# frozen_string_literal: foo`.
        _ if msg.starts_with("invalid value for ") => Verbose,
        // `if` / `elsif` with the condition on the next line.
        _ if msg.starts_with('`')
            && msg.ends_with("` at the end of line without an expression") =>
        {
            Verbose
        }
        _ => return None,
    };
    Some(level)
}

/// Where the interpolated regexp literals used as a condition start
/// (`if /#{a}/`, a flip-flop's `/#{a}/../b/`): prism turns each into an
/// `InterpolatedMatchLastLineNode`. See
/// [`PrismWarningLevel::RegexpLiteral`].
#[derive(Default)]
pub(super) struct InterpolatedRegexpConditions {
    pub(super) offsets: std::collections::HashSet<usize>,
}

impl<'pr> prism::Visit<'pr> for InterpolatedRegexpConditions {
    fn visit_interpolated_match_last_line_node(
        &mut self,
        node: &prism::InterpolatedMatchLastLineNode<'pr>,
    ) {
        self.offsets.insert(node.location().start() as usize);
        prism::visit_interpolated_match_last_line_node(self, node);
    }
}

/// The messages of prism's regexp parser about the syntax of a regexp
/// literal (`pm_regexp_parse_error`), the ones CRuby 4.0's prism gives
/// too. See [`EscapedRegexpLiterals`].
pub(super) const REGEXP_PARSE_MESSAGES: &[&[u8]] = &[
    b"empty char-class",
    b"end pattern in group",
    b"end pattern with unmatched parenthesis",
    b"group name is empty",
    b"parse depth limit over",
    b"target of repeat operator is not specified",
    b"undefined group option",
    b"unmatched close parenthesis",
];

/// The regexp literals (`/…/flags`, `%r…`, one used as a condition)
/// whose content has a backslash, as `(start, end)` of the whole
/// literal. CRuby's prism 1.x parsed a regexp's unescaped content, so
/// it could point an error at the source only when that content was
/// the source itself; for any other it marked the whole literal (#2256).
#[derive(Default)]
pub(super) struct EscapedRegexpLiterals {
    pub(super) spans: Vec<(usize, usize)>,
}

impl EscapedRegexpLiterals {
    fn note(&mut self, location: Location<'_>, content: Location<'_>) {
        if content.as_slice().contains(&b'\\') {
            self.spans
                .push((location.start() as usize, location.end() as usize));
        }
    }
}

impl<'pr> prism::Visit<'pr> for EscapedRegexpLiterals {
    fn visit_regular_expression_node(&mut self, node: &prism::RegularExpressionNode<'pr>) {
        self.note(node.location(), node.content_loc());
        prism::visit_regular_expression_node(self, node);
    }

    fn visit_match_last_line_node(&mut self, node: &prism::MatchLastLineNode<'pr>) {
        self.note(node.location(), node.content_loc());
        prism::visit_match_last_line_node(self, node);
    }
}

/// The `\u` escapes of regexp literals that name no Unicode character
/// (a surrogate, or a value past U+10FFFF), as `(start, end)` of the
/// escape's hex digits. CRuby's prism 1.x read a regexp's escapes as it
/// reads a string's and refused these there, with a string's message
/// over the digits; prism 2.x leaves them to its regexp parser, which
/// says "invalid Unicode range" of the whole literal, and does not look
/// at an interpolated literal at all (#2258).
#[derive(Default)]
pub(super) struct InvalidRegexpUnicodeEscapes {
    pub(super) spans: Vec<(usize, usize)>,
}

/// The message CRuby's prism gives an escape [`InvalidRegexpUnicodeEscapes`]
/// finds (`PM_ERR_ESCAPE_INVALID_UNICODE`).
pub(super) const INVALID_UNICODE_ESCAPE: &[u8] = b"invalid Unicode escape sequence";

/// What prism 2.x's regexp parser says of a malformed `\u` escape
/// (`pm_regexp_parse_unicode_escape`), besides "invalid Unicode range:
/// /…/" and "invalid Unicode list: …". CRuby's prism 1.x had no such
/// checks: `rb_reg_preprocess` refuses these escapes when the literal is
/// compiled, with its own messages (#2258).
pub(super) const REGEXP_UNICODE_ESCAPE_MESSAGES: &[&[u8]] = &[
    b"invalid Unicode escape",
    b"invalid Unicode range",
    b"unterminated Unicode escape",
];

impl InvalidRegexpUnicodeEscapes {
    /// Whether `code` has a `\u` escape this could object to at all: a
    /// file with none (nearly every one) is not walked.
    pub(super) fn may_have_any(code: &[u8]) -> bool {
        memchr::memmem::find_iter(code, b"\\u").any(|i| {
            let mut spans = vec![];
            unicode_escape_at(code, i + 2, i, &mut spans);
            !spans.is_empty()
        })
    }

    /// Walk one piece of a literal's source, as prism 1.x's lexer does:
    /// an escape is a backslash and the character after it, and `\c`,
    /// `\C-` and `\M-` take the escape that follows them along (prism
    /// refuses a `\u` there with a message of its own).
    fn scan(&mut self, content: Location<'_>) {
        let base = content.start() as usize;
        let src = content.as_slice();
        let mut i = 0;
        while i + 1 < src.len() {
            if src[i] != b'\\' {
                i += 1;
                continue;
            }
            match src[i + 1] {
                b'u' => i = unicode_escape_at(src, i + 2, base, &mut self.spans),
                b'c' => i += 2 + 2 * usize::from(src.get(i + 2) == Some(&b'\\')),
                b'C' | b'M' if src.get(i + 2) == Some(&b'-') => {
                    i += 3 + 2 * usize::from(src.get(i + 3) == Some(&b'\\'))
                }
                _ => i += 2,
            }
        }
    }

    fn scan_parts(&mut self, parts: prism::NodeList<'_>) {
        for part in parts.iter() {
            if let Some(s) = part.as_string_node() {
                self.scan(s.content_loc());
            }
        }
    }
}

/// The `\u` escape whose `u` is just before `src[at]`: push the span of
/// every codepoint in it that is no Unicode character (`base` added),
/// and answer where the escape ends.
pub(super) fn unicode_escape_at(src: &[u8], at: usize, base: usize, spans: &mut Vec<(usize, usize)>) -> usize {
    let hex_run = |from: usize| {
        src[from..]
            .iter()
            .take_while(|b| b.is_ascii_hexdigit())
            .count()
    };
    let invalid = |digits: &[u8]| {
        let value = digits
            .iter()
            .fold(0u32, |v, &d| (v << 4) | (d as char).to_digit(16).unwrap());
        value > 0x10FFFF || (0xD800..=0xDFFF).contains(&value)
    };
    let inline_space = |from: usize| {
        src[from..]
            .iter()
            .take_while(|&&b| b == b' ' || b == b'\t')
            .count()
    };
    if src.get(at) == Some(&b'{') {
        let mut i = at + 1;
        i += inline_space(i);
        while i < src.len() && src[i] != b'}' {
            let len = hex_run(i);
            if len == 0 {
                return i;
            }
            if invalid(&src[i..i + len]) {
                spans.push((base + i, base + i + len));
            }
            i += len;
            i += inline_space(i);
        }
        i + usize::from(i < src.len())
    } else {
        let len = hex_run(at).min(4);
        // Four digits are at most U+FFFF: only a surrogate (`D800` to
        // `DFFF`) is no character.
        if len == 4 && matches!(src[at], b'd' | b'D') && invalid(&src[at..at + 4]) {
            spans.push((base + at, base + at + 4));
        }
        at + len
    }
}

impl<'pr> prism::Visit<'pr> for InvalidRegexpUnicodeEscapes {
    fn visit_regular_expression_node(&mut self, node: &prism::RegularExpressionNode<'pr>) {
        self.scan(node.content_loc());
        prism::visit_regular_expression_node(self, node);
    }

    fn visit_match_last_line_node(&mut self, node: &prism::MatchLastLineNode<'pr>) {
        self.scan(node.content_loc());
        prism::visit_match_last_line_node(self, node);
    }

    fn visit_interpolated_regular_expression_node(
        &mut self,
        node: &prism::InterpolatedRegularExpressionNode<'pr>,
    ) {
        self.scan_parts(node.parts());
        prism::visit_interpolated_regular_expression_node(self, node);
    }

    fn visit_interpolated_match_last_line_node(
        &mut self,
        node: &prism::InterpolatedMatchLastLineNode<'pr>,
    ) {
        self.scan_parts(node.parts());
        prism::visit_interpolated_match_last_line_node(self, node);
    }
}

/// What prism says of a local that is written and never read; the
/// name follows.
pub(super) const UNUSED_LOCAL_WARNING: &str = "assigned but unused variable - ";

/// A warning of prism's on its way to `ParseResult::warnings`.
pub(super) struct ForwardedWarning {
    /// The line CRuby prints.
    pub(super) line: String,
    pub(super) verbose_only: bool,
    /// For [`UNUSED_LOCAL_WARNING`]: where the local is first written,
    /// and its name.
    pub(super) unused_local: Option<(usize, String)>,
}

///
/// Put the "assigned but unused variable" warnings of each scope in the
/// order CRuby 4.0 prints them (#2192).
///
/// prism reports them as a scope closes, walking the scope's table of
/// locals slot by slot (`pm_locals_order`). The table is a list in the
/// order the locals were first written while it is small and a hash
/// table keyed by the name's constant id once it grows, so the order is
/// an artifact of that table — and the table differs between the prism
/// CRuby 4.0 bundles (1.8) and the one linked here (2.x): 1.8 switches
/// to hashing at a capacity of 16 where 2.x does at 8, and 2.x hands a
/// closed scope's table, capacity included, to the next scope opened.
/// A method with three unused locals is reported in source order by
/// CRuby and in hash order by prism 2.x.
///
/// The warnings of one scope are consecutive in prism's list, so each
/// run of them is put in the order [`cruby_locals_order`] rebuilds from
/// the scope's locals. A run this cannot place (a scope or a name it
/// does not find) stays as prism gave it.
///
pub(super) fn order_unused_locals_as_cruby(root: &prism::Node<'_>, warnings: &mut [ForwardedWarning]) {
    use prism::Visit;
    // Almost every source: no two such warnings in a row, nothing to do.
    if !warnings
        .windows(2)
        .any(|w| w[0].unused_local.is_some() && w[1].unused_local.is_some())
    {
        return;
    }
    let mut scopes = LocalScopes::default();
    scopes.visit(root);
    let scope_of = |w: &ForwardedWarning| {
        w.unused_local
            .as_ref()
            .and_then(|(offset, _)| scopes.innermost(*offset))
    };
    let mut start = 0;
    while start < warnings.len() {
        let Some(scope) = scope_of(&warnings[start]) else {
            start += 1;
            continue;
        };
        let mut end = start + 1;
        while end < warnings.len() && scope_of(&warnings[end]) == Some(scope) {
            end += 1;
        }
        if end - start > 1 {
            let order = scopes.scopes[scope].cruby_order();
            let rank = |w: &ForwardedWarning| {
                let (_, name) = w.unused_local.as_ref()?;
                order.iter().position(|local| local == name)
            };
            let run = &mut warnings[start..end];
            if run.iter().all(|w| rank(w).is_some()) {
                run.sort_by_key(rank);
            }
        }
        start = end;
    }
}

/// A node that opens a scope of locals, and the part of the source
/// whose assignments make locals of that scope: the node without what
/// the enclosing scope evaluates (a `def`'s receiver, a class's path
/// and superclass, the object of `class <<`).
pub(super) struct LocalScope<'pr> {
    pub(super) start: usize,
    pub(super) end: usize,
    /// The enclosing scope, as an index into [`LocalScopes::scopes`].
    pub(super) parent: Option<usize>,
    pub(super) node: prism::Node<'pr>,
}

/// Every scope of a source, in the order they open.
#[derive(Default)]
pub(super) struct LocalScopes<'pr> {
    pub(super) scopes: Vec<LocalScope<'pr>>,
    /// The scope the visit is in.
    pub(super) current: Option<usize>,
}

impl<'pr> LocalScopes<'pr> {
    /// Record the scope `node` opens at `start` and visit what is
    /// inside it with `walk`.
    fn scope(&mut self, start: u32, node: prism::Node<'pr>, walk: impl FnOnce(&mut Self)) {
        let parent = self.current;
        self.current = Some(self.scopes.len());
        self.scopes.push(LocalScope {
            start: start as usize,
            end: node.location().end() as usize,
            parent,
            node,
        });
        walk(self);
        self.current = parent;
    }

    fn visit_opt(&mut self, node: Option<prism::Node<'pr>>) {
        use prism::Visit;
        if let Some(node) = node {
            self.visit(&node);
        }
    }

    /// The index of the innermost scope around `offset`.
    fn innermost(&self, offset: usize) -> Option<usize> {
        // The last scope opened before `offset` is the innermost one
        // around it, or is inside that one.
        let opened = self.scopes.partition_point(|s| s.start <= offset);
        let mut scope = opened.checked_sub(1);
        while let Some(i) = scope
            && self.scopes[i].end <= offset
        {
            scope = self.scopes[i].parent;
        }
        scope
    }
}

impl<'pr> prism::Visit<'pr> for LocalScopes<'pr> {
    fn visit_program_node(&mut self, node: &prism::ProgramNode<'pr>) {
        self.scope(node.location().start(), node.as_node(), |this| {
            prism::visit_program_node(this, node)
        });
    }

    // What a scope leaves to the enclosing one is visited as part of
    // the enclosing one, before the scope opens.
    fn visit_def_node(&mut self, node: &prism::DefNode<'pr>) {
        self.visit_opt(node.receiver());
        self.scope(node.name_loc().end(), node.as_node(), |this| {
            if let Some(params) = node.parameters() {
                this.visit_parameters_node(&params);
            }
            this.visit_opt(node.body());
        });
    }

    fn visit_class_node(&mut self, node: &prism::ClassNode<'pr>) {
        self.visit(&node.constant_path());
        self.visit_opt(node.superclass());
        let head = node.superclass().unwrap_or_else(|| node.constant_path());
        self.scope(head.location().end(), node.as_node(), |this| {
            this.visit_opt(node.body())
        });
    }

    fn visit_module_node(&mut self, node: &prism::ModuleNode<'pr>) {
        self.visit(&node.constant_path());
        let start = node.constant_path().location().end();
        self.scope(start, node.as_node(), |this| this.visit_opt(node.body()));
    }

    fn visit_singleton_class_node(&mut self, node: &prism::SingletonClassNode<'pr>) {
        self.visit(&node.expression());
        let start = node.expression().location().end();
        self.scope(start, node.as_node(), |this| this.visit_opt(node.body()));
    }

    fn visit_block_node(&mut self, node: &prism::BlockNode<'pr>) {
        self.scope(node.location().start(), node.as_node(), |this| {
            prism::visit_block_node(this, node)
        });
    }

    fn visit_lambda_node(&mut self, node: &prism::LambdaNode<'pr>) {
        self.scope(node.location().start(), node.as_node(), |this| {
            prism::visit_lambda_node(this, node)
        });
    }
}

impl<'pr> LocalScope<'pr> {
    /// The names of the scope's locals in the order CRuby's prism walks
    /// them when the scope closes. Empty for a scope it cannot rebuild.
    fn cruby_order(&self) -> Vec<String> {
        use prism::Visit;
        let mut writes = ScopeWrites::default();
        let node = &self.node;
        let locals = if let Some(n) = node.as_program_node() {
            writes.visit_statements_node(&n.statements());
            n.locals()
        } else if let Some(n) = node.as_def_node() {
            if let Some(params) = n.parameters() {
                writes.visit_parameters_node(&params);
            }
            writes.visit_opt(n.body());
            n.locals()
        } else if let Some(n) = node.as_class_node() {
            writes.visit_opt(n.body());
            n.locals()
        } else if let Some(n) = node.as_module_node() {
            writes.visit_opt(n.body());
            n.locals()
        } else if let Some(n) = node.as_singleton_class_node() {
            writes.visit_opt(n.body());
            n.locals()
        } else if let Some(n) = node.as_block_node() {
            writes.visit_opt(n.parameters());
            writes.visit_opt(n.body());
            n.locals()
        } else if let Some(n) = node.as_lambda_node() {
            writes.visit_opt(n.parameters());
            writes.visit_opt(n.body());
            n.locals()
        } else {
            return vec![];
        };
        // `ConstantId` shows its number only through `Debug`.
        let Some(ids) = locals
            .iter()
            .map(|id| format!("{id:?}").parse::<u32>().ok())
            .collect::<Option<Vec<u32>>>()
        else {
            return vec![];
        };
        let names: Vec<&[u8]> = locals.iter().map(|id| id.as_slice()).collect();
        let written_again = names
            .last()
            .is_some_and(|last| writes.written_after_first(last));
        cruby_locals_order(&ids, written_again)
            .into_iter()
            .map(|i| String::from_utf8_lossy(names[i]).into_owned())
            .collect()
    }
}

///
/// The order in which prism 1.8 (CRuby 4.0) walks a scope's table of
/// locals, as indices into `ids`: the constant ids of the scope's locals
/// in the order they were added. A port of its `pm_locals_write` /
/// `pm_locals_resize` / `pm_locals_order`.
///
/// The table doubles when a write finds it three quarters full: 4 slots,
/// then 8 — both a plain list, walked in the order of addition — then 16
/// and up, an open-addressed hash table walked slot by slot. Every write
/// makes that check, a new local's or not, so whether the table grew a
/// last time depends on whether anything was written after the last
/// local was added (`written_again`): the second of the two writes a
/// plain `name = value` makes is enough.
///
pub(super) fn cruby_locals_order(ids: &[u32], written_again: bool) -> Vec<usize> {
    const HASH_THRESHOLD: usize = 9;
    fn hash(mut name: u32) -> usize {
        name = ((name >> 16) ^ name).wrapping_mul(0x45d9f3b);
        name = ((name >> 16) ^ name).wrapping_mul(0x45d9f3b);
        ((name >> 16) ^ name) as usize
    }
    // Put local `i` in its slot of a hash table.
    let insert = |table: &mut [Option<usize>], i: usize| {
        let mask = table.len() - 1;
        let mut slot = hash(ids[i]);
        while table[slot & mask].is_some() {
            slot = slot.wrapping_add(1);
        }
        table[slot & mask] = Some(i);
    };
    let grow = |table: &mut Vec<Option<usize>>| {
        let capacity = if table.is_empty() { 4 } else { table.len() * 2 };
        let mut next = vec![None; capacity];
        if capacity < HASH_THRESHOLD {
            next[..table.len()].copy_from_slice(table);
        } else {
            for &i in table.iter().flatten() {
                insert(&mut next, i);
            }
        }
        *table = next;
    };
    let mut table: Vec<Option<usize>> = vec![];
    for i in 0..ids.len() {
        // `i` is the number of locals so far.
        if i >= table.len() / 4 * 3 {
            grow(&mut table);
        }
        if table.len() < HASH_THRESHOLD {
            table[i] = Some(i);
        } else {
            insert(&mut table, i);
        }
    }
    if written_again && ids.len() >= table.len() / 4 * 3 {
        grow(&mut table);
    }
    table.into_iter().flatten().collect()
}

/// The writes to a scope's own locals, for [`cruby_locals_order`]'s
/// `written_again`.
#[derive(Default)]
pub(super) struct ScopeWrites<'pr> {
    /// The scope's parameters (and block-local variables): never added
    /// by an assignment.
    pub(super) params: std::collections::HashSet<&'pr [u8]>,
    /// Where each local is first written.
    pub(super) first: std::collections::HashMap<&'pr [u8], usize>,
    /// The plain assignments `name = value`: the name, where it starts
    /// and where the value ends.
    pub(super) assignments: Vec<(&'pr [u8], usize, usize)>,
}

impl<'pr> ScopeWrites<'pr> {
    fn visit_opt(&mut self, node: Option<prism::Node<'pr>>) {
        use prism::Visit;
        if let Some(node) = node {
            self.visit(&node);
        }
    }

    fn write(&mut self, name: prism::ConstantId<'pr>, depth: u32, start: u32) {
        if depth == 0 {
            let start = start as usize;
            let first = self.first.entry(name.as_slice()).or_insert(start);
            *first = start.min(*first);
        }
    }

    /// Whether prism writes its table of locals once more after it has
    /// added `last`, the scope's last local. Only an assignment that
    /// adds its local does: prism adds the name before it parses the
    /// value, so that the value can read it, and writes it again once
    /// the assignment is complete. Such an assignment still open where
    /// `last` is added — its own, or one whose value adds `last` — is
    /// that write. An assignment to a local that exists is not one.
    fn written_after_first(&self, last: &[u8]) -> bool {
        let Some(&added) = self.first.get(last) else {
            return false;
        };
        self.assignments.iter().any(|&(name, start, end)| {
            !self.params.contains(name) && self.first.get(name) == Some(&start) && end > added
        })
    }
}

impl<'pr> prism::Visit<'pr> for ScopeWrites<'pr> {
    fn visit_local_variable_write_node(&mut self, node: &prism::LocalVariableWriteNode<'pr>) {
        let start = node.name_loc().start();
        self.write(node.name(), node.depth(), start);
        if node.depth() == 0 {
            self.assignments.push((
                node.name().as_slice(),
                start as usize,
                node.location().end() as usize,
            ));
        }
        prism::visit_local_variable_write_node(self, node);
    }

    fn visit_local_variable_target_node(&mut self, node: &prism::LocalVariableTargetNode<'pr>) {
        self.write(node.name(), node.depth(), node.location().start());
    }

    fn visit_local_variable_operator_write_node(
        &mut self,
        node: &prism::LocalVariableOperatorWriteNode<'pr>,
    ) {
        self.write(node.name(), node.depth(), node.name_loc().start());
        prism::visit_local_variable_operator_write_node(self, node);
    }

    fn visit_local_variable_and_write_node(
        &mut self,
        node: &prism::LocalVariableAndWriteNode<'pr>,
    ) {
        self.write(node.name(), node.depth(), node.name_loc().start());
        prism::visit_local_variable_and_write_node(self, node);
    }

    fn visit_local_variable_or_write_node(&mut self, node: &prism::LocalVariableOrWriteNode<'pr>) {
        self.write(node.name(), node.depth(), node.name_loc().start());
        prism::visit_local_variable_or_write_node(self, node);
    }

    fn visit_required_parameter_node(&mut self, node: &prism::RequiredParameterNode<'pr>) {
        self.params.insert(node.name().as_slice());
    }

    fn visit_optional_parameter_node(&mut self, node: &prism::OptionalParameterNode<'pr>) {
        self.params.insert(node.name().as_slice());
        prism::visit_optional_parameter_node(self, node);
    }

    fn visit_rest_parameter_node(&mut self, node: &prism::RestParameterNode<'pr>) {
        self.params.extend(node.name().map(|name| name.as_slice()));
    }

    fn visit_required_keyword_parameter_node(
        &mut self,
        node: &prism::RequiredKeywordParameterNode<'pr>,
    ) {
        self.params.insert(node.name().as_slice());
    }

    fn visit_optional_keyword_parameter_node(
        &mut self,
        node: &prism::OptionalKeywordParameterNode<'pr>,
    ) {
        self.params.insert(node.name().as_slice());
        prism::visit_optional_keyword_parameter_node(self, node);
    }

    fn visit_keyword_rest_parameter_node(&mut self, node: &prism::KeywordRestParameterNode<'pr>) {
        self.params.extend(node.name().map(|name| name.as_slice()));
    }

    fn visit_block_parameter_node(&mut self, node: &prism::BlockParameterNode<'pr>) {
        self.params.extend(node.name().map(|name| name.as_slice()));
    }

    fn visit_block_local_variable_node(&mut self, node: &prism::BlockLocalVariableNode<'pr>) {
        self.params.insert(node.name().as_slice());
    }

    // A scope inside this one: only what it leaves to this scope to
    // evaluate can write this scope's locals.
    fn visit_def_node(&mut self, node: &prism::DefNode<'pr>) {
        self.visit_opt(node.receiver());
    }

    fn visit_class_node(&mut self, node: &prism::ClassNode<'pr>) {
        self.visit(&node.constant_path());
        self.visit_opt(node.superclass());
    }

    fn visit_module_node(&mut self, node: &prism::ModuleNode<'pr>) {
        self.visit(&node.constant_path());
    }

    fn visit_singleton_class_node(&mut self, node: &prism::SingletonClassNode<'pr>) {
        self.visit(&node.expression());
    }

    fn visit_block_node(&mut self, _: &prism::BlockNode<'pr>) {}

    fn visit_lambda_node(&mut self, _: &prism::LambdaNode<'pr>) {}
}

/// Whether `msg` is prism's duplicated-key warning for a Float zero key
/// (`key 0.0 is duplicated and overwritten on line N`, or `-0.0`).
pub(super) fn is_zero_float_key_warning(msg: &str) -> bool {
    msg.strip_prefix("key ")
        .and_then(|rest| rest.split_once(" is duplicated and overwritten on line "))
        .and_then(|(key, _)| key.parse::<f64>().ok())
        .is_some_and(|f| f == 0.0)
}

/// The start offsets of the Float zero keys of Hash literals and keyword
/// arguments that prism 2.x warns about although no later key of the
/// same literal has their sign (#2165): CRuby's prism keeps `0.0` and
/// `-0.0` apart.
#[derive(Default)]
pub(super) struct ZeroFloatKeys {
    pub(super) spurious: std::collections::HashSet<usize>,
}

impl ZeroFloatKeys {
    fn elements(&mut self, elements: prism::NodeList<'_>) {
        // (offset, negative) of each zero key, in order.
        let zeros: Vec<(usize, bool)> = elements
            .iter()
            .filter_map(|e| e.as_assoc_node())
            .filter_map(|a| a.key().as_float_node())
            .filter(|f| f.value() == 0.0)
            .map(|f| (f.location().start() as usize, f.value().is_sign_negative()))
            .collect();
        for (i, &(offset, negative)) in zeros.iter().enumerate() {
            let rest = &zeros[i + 1..];
            if rest.iter().any(|&(_, n)| n != negative) && !rest.iter().any(|&(_, n)| n == negative)
            {
                self.spurious.insert(offset);
            }
        }
    }
}

impl<'pr> prism::Visit<'pr> for ZeroFloatKeys {
    fn visit_hash_node(&mut self, node: &prism::HashNode<'pr>) {
        self.elements(node.elements());
        prism::visit_hash_node(self, node);
    }
    fn visit_keyword_hash_node(&mut self, node: &prism::KeywordHashNode<'pr>) {
        self.elements(node.elements());
        prism::visit_keyword_hash_node(self, node);
    }
}
