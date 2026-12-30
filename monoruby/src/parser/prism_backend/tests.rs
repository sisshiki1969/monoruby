use super::*;
use prism::Visit;
use std::collections::HashSet;

/// `Visit`or that records every `node_kind_name` it sees, plus
/// the `Debug`-formatted prefix of any node that landed in the
/// catch-all `<other>` arm so the failure message names the
/// missing variant.
///
/// Most variants flow through the generic `visit_branch_node_enter`
/// / `visit_leaf_node_enter` hooks. A handful (e.g.
/// `ParametersNode`, `ArgumentsNode`) are dispatched via typed
/// callbacks from their parents and bypass the enum hook, so we
/// override those typed hooks individually.
#[derive(Default)]
struct Collector {
    names: HashSet<&'static str>,
    unknown: Vec<String>,
}
impl Collector {
    fn record(&mut self, node: &prism::Node<'_>) {
        let name = node_kind_name(node);
        if name == "<other>" {
            self.unknown
                .push(format!("{:?}", node).chars().take(80).collect());
        }
        self.names.insert(name);
    }
}
impl<'pr> Visit<'pr> for Collector {
    fn visit_branch_node_enter(&mut self, node: prism::Node<'pr>) {
        self.record(&node);
    }
    fn visit_leaf_node_enter(&mut self, node: prism::Node<'pr>) {
        self.record(&node);
    }
    fn visit_parameters_node(&mut self, node: &prism::ParametersNode<'pr>) {
        self.record(&node.as_node());
        prism::visit_parameters_node(self, node);
    }
    fn visit_arguments_node(&mut self, node: &prism::ArgumentsNode<'pr>) {
        self.record(&node.as_node());
        prism::visit_arguments_node(self, node);
    }
    fn visit_block_parameter_node(&mut self, node: &prism::BlockParameterNode<'pr>) {
        self.record(&node.as_node());
        prism::visit_block_parameter_node(self, node);
    }
    fn visit_else_node(&mut self, node: &prism::ElseNode<'pr>) {
        self.record(&node.as_node());
        prism::visit_else_node(self, node);
    }
    fn visit_ensure_node(&mut self, node: &prism::EnsureNode<'pr>) {
        self.record(&node.as_node());
        prism::visit_ensure_node(self, node);
    }
    fn visit_rescue_node(&mut self, node: &prism::RescueNode<'pr>) {
        self.record(&node.as_node());
        prism::visit_rescue_node(self, node);
    }
}

fn collect_names(source: &str) -> HashSet<&'static str> {
    collect(source).0
}

fn collect(source: &str) -> (HashSet<&'static str>, Vec<String>) {
    let result = prism::parse(source.as_bytes());
    let node = result.node();
    let mut visitor = Collector::default();
    visitor.visit(&node);
    (visitor.names, visitor.unknown)
}

fn assert_contains(names: &HashSet<&'static str>, expected: &[&'static str]) {
    for name in expected {
        assert!(
            names.contains(name),
            "expected node_kind_name to yield `{name}`; got: {:?}",
            names
        );
    }
}

/// PR #439: prism wraps the body of a file with a
/// `# shareable_constant_value:` magic comment in a
/// `ShareableConstantNode`. The lowerer must unwrap it; without
/// the handler, parsing errors with "unsupported node".
#[test]
fn shareable_constant_value_literal_parses() {
    let source = "# shareable_constant_value: literal\nFOO = [1, 2, 3]\n".to_owned();
    let result = parse_program(source.into(), PathBuf::from("test.rb"), true);
    assert!(
        result.is_ok(),
        "parse_program should succeed; got {:?}",
        result.err().map(|e| format!("{:?}", e.kind))
    );
}

/// And confirm the AST really contains a `ShareableConstantNode`,
/// so this test would notice if prism stopped emitting one.
#[test]
fn shareable_constant_value_emits_shareable_constant_node() {
    let names = collect_names("# shareable_constant_value: literal\nFOO = [1, 2, 3]\n");
    assert_contains(&names, &["ShareableConstantNode", "ConstantWriteNode"]);
}

/// Drive a wide swath of Ruby syntax through prism and check that
/// `node_kind_name` returns a real name (not `<other>`) for every
/// variant the parser produces. This pins the match arms so a
/// future prism bump that introduces a new node type forces us
/// to extend the function.
#[test]
fn node_kind_name_no_other_for_broad_syntax() {
    // Multiple snippets so each magic comment / construct lives
    // at the position prism expects.
    let snippets: &[&str] = &[
        // Literals, control flow, classes, methods, parameters.
        r#"
module M
  CONST = 42
  @ivar = 1
  @@cvar = 2
  $gvar = 3
  class C < Object
    def self.foo(x, y = 1, *r, k:, kk: 2, **kw, &b)
      return nil if x.nil?
      unless y
        while true; break; end
        until false; next; end
        loop { redo }
      end
      begin
        raise "oops"
      rescue StandardError => e
        retry
      ensure
      end
      yield 1, 2
    end
  end
end
puts "string", :sym, :"sy#{1}m", 1.5, 1r, 1i, /re/i, %r{x}, `cmd`, "i#{1}p", `e#{1}c`
[1, 2, *a]
{k: 1, **h, "x" => 1}
x..y; x...y
x = 1; x ||= 1; x &&= 1; x += 1
@i ||= 1; @i &&= 1; @i += 1
@@c ||= 1; @@c &&= 1; @@c += 1
$g ||= 1; $g &&= 1; $g += 1
C ||= 1; C &&= 1; C += 1
A::B = 1; A::B ||= 1; A::B &&= 1; A::B += 1
arr[0] = 1; arr[0] ||= 1; arr[0] &&= 1; arr[0] += 1
o.x = 1; o.x ||= 1; o.x &&= 1; o.x += 1
a, b = 1, 2; a, *b, c = [1, 2, 3, 4]
__FILE__; __LINE__; __ENCODING__
@ivar; @@cvar; $gvar; FOO
super; super(1, &b)
-> (a) { a }
class << obj; end
defined?(x)
alias :a :b
alias_method :a, :b
undef :a
$1; $`; $&
nil; true; false; self
case x
when 1, 2 then 0
else 1
end
case x
in [a, b]
in {k: v}
in Integer => n
end
for i in 1..3; end
$0 =~ /pat/
$1
"#,
        // BEGIN/END (pre/post execution) need to be at top level.
        "BEGIN { 1 }\nEND { 2 }\n",
        // Magic-comment-driven nodes need to be at top of file.
        "# shareable_constant_value: literal\nFOO = [1, 2, 3]\n",
        // Numbered / `it` block parameters.
        "[1].each { _1 + _2 }\n[1].each { it + 1 }\n",
        // Forwarding parameters.
        "def f(...); g(...); end\n",
        // Pinned vars / find pattern in a pattern match.
        "x = 1; case [1,2,3]; in [*, ^x, *]; end\n",
        // Flip-flop. Prism emits this only inside a conditional.
        "if (x..y); end\n",
        // `ImplicitRestNode` is the trailing-comma rest in
        // multi-assignment (`a, = [1]`).
        "a, = [1, 2]\n",
    ];

    let mut all = HashSet::new();
    let mut unknown = Vec::new();
    for s in snippets {
        let (names, unk) = collect(s);
        all.extend(names);
        unknown.extend(unk);
    }

    assert!(
        unknown.is_empty(),
        "node_kind_name returned `<other>` for these prism nodes — extend the match arm:\n{:#?}",
        unknown
    );

    // Spot-check a representative cross-section of variants.
    assert_contains(
        &all,
        &[
            "ProgramNode",
            "StatementsNode",
            "ModuleNode",
            "ClassNode",
            "DefNode",
            "ParametersNode",
            "RequiredParameterNode",
            "OptionalParameterNode",
            "RestParameterNode",
            "RequiredKeywordParameterNode",
            "OptionalKeywordParameterNode",
            "KeywordRestParameterNode",
            "BlockParameterNode",
            "ConstantWriteNode",
            "InstanceVariableWriteNode",
            "ClassVariableWriteNode",
            "GlobalVariableReadNode",
            "GlobalVariableWriteNode",
            "LocalVariableWriteNode",
            "CapturePatternNode",
            "ConstantPathWriteNode",
            "IndexOperatorWriteNode",
            "CallOperatorWriteNode",
            "LocalVariableOperatorWriteNode",
            "InstanceVariableOperatorWriteNode",
            "ClassVariableOperatorWriteNode",
            "GlobalVariableOperatorWriteNode",
            "ConstantOperatorWriteNode",
            "IfNode",
            "UnlessNode",
            "WhileNode",
            "UntilNode",
            "BreakNode",
            "NextNode",
            "RedoNode",
            "RetryNode",
            "ReturnNode",
            "YieldNode",
            "BeginNode",
            "RescueNode",
            "EnsureNode",
            "ArrayNode",
            "HashNode",
            "AssocNode",
            "SplatNode",
            "RangeNode",
            "StringNode",
            "InterpolatedStringNode",
            "SymbolNode",
            "InterpolatedSymbolNode",
            "RegularExpressionNode",
            "XStringNode",
            "RationalNode",
            "ImaginaryNode",
            "FloatNode",
            "IntegerNode",
            "NilNode",
            "TrueNode",
            "FalseNode",
            "SelfNode",
            "LambdaNode",
            "BlockNode",
            "BlockParametersNode",
            "SingletonClassNode",
            "DefinedNode",
            "AliasMethodNode",
            "UndefNode",
            "SuperNode",
            "CaseNode",
            "CaseMatchNode",
            "WhenNode",
            "InNode",
            "ArrayPatternNode",
            "HashPatternNode",
            "ForNode",
            "PreExecutionNode",
            "PostExecutionNode",
            "SourceFileNode",
            "SourceLineNode",
            "SourceEncodingNode",
            "ForwardingArgumentsNode",
            "ForwardingParameterNode",
            "ImplicitRestNode",
            "ShareableConstantNode",
            "NumberedParametersNode",
            "ItParametersNode",
            "MultiWriteNode",
            "ArgumentsNode",
            "BackReferenceReadNode",
            "NumberedReferenceReadNode",
            "ConstantReadNode",
            "InstanceVariableReadNode",
            "ClassVariableReadNode",
            "LocalVariableReadNode",
            "CallNode",
        ],
    );
}

// ----- # encoding: / # coding: magic-comment handling -----------------
//
// Source encoding flows: prism's `magic_comments()` -> SourceInfo's
// `source_encoding` field -> bytecodegen's `emit_string` / `emit_bytes`
// -> the resulting `String` literal's `encoding` tag at runtime.
//
// These tests pin the end-to-end behaviour by running short scripts
// through the full parse → bytecode → eval pipeline and reading back
// `String#encoding.to_s`. Going through the live runtime keeps the
// test honest: it would notice if any layer (parser, bytecodegen,
// value constructors) lost the encoding on the way through.
//
// These go through the full parse → bytecode → eval pipeline; prism
// is monoruby's only parser, so `crate::parser::parse_program` is the
// backend under test.

/// Drive a short Ruby script through the parser explicitly,
/// returning the final `Value` and the `Globals` it ran against.
/// Callers inspect the value with the returned `Globals` (needed
/// for `Value::inspect`).
fn run_prism_source(source: &str) -> (crate::Globals, crate::Value) {
    let path = std::path::Path::new("(test)");
    let mut globals = crate::Globals::new_test();
    let parsed = crate::parser::parse_program(source.to_owned(), path).expect("parse_program");
    let fid = crate::bytecodegen::bytecode_compile_script(&mut globals, parsed)
        .expect("bytecode_compile_script");
    let mut executor =
        crate::executor::Executor::init(&mut globals, "(test)").expect("Executor::init");
    executor.init_stack_limit(&mut globals);
    let val = executor
        .eval_toplevel(&mut globals, fid)
        .expect("eval_toplevel");
    (globals, val)
}

fn run_encoding_query(source: &str) -> String {
    let (globals, val) = run_prism_source(source);
    val.inspect(&globals.store).trim_matches('"').to_owned()
}

/// Under `# frozen_string_literal: true`, every string literal is a
/// shared frozen object, so two literals with the same content are
/// `equal?` (interned) and each is frozen.
#[test]
fn frozen_string_literal_interns_and_freezes() {
    let (_g, val) = run_prism_source(
        "# frozen_string_literal: true\n\"abc\".frozen? && \"abc\".equal?(\"abc\")\n",
    );
    assert_eq!(val, crate::Value::bool(true));
}

/// Without the pragma, literals stay mutable and each evaluation is a
/// fresh object.
#[test]
fn without_frozen_string_literal_literals_are_mutable() {
    let (_g, val) = run_prism_source("!\"abc\".frozen? && !\"abc\".equal?(\"abc\")\n");
    assert_eq!(val, crate::Value::bool(true));
}

/// `# encoding: binary` makes every string literal in the file
/// ASCII-8BIT. Without honouring the comment, `pack`-style spec
/// files (which all open with `# encoding: binary`) compare a
/// pack output (ASCII-8BIT) against a literal we'd tagged UTF-8
/// and the encoding-aware `String#==` returns false.
#[test]
fn magic_comment_encoding_binary_tags_literal_ascii8bit() {
    let enc = run_encoding_query("# encoding: binary\n\"hello\".encoding.to_s\n");
    assert_eq!(enc, "ASCII-8BIT");
}

/// `# coding: NAME` is the legacy form prism still emits.
#[test]
fn magic_comment_coding_alias_resolves() {
    let enc = run_encoding_query("# coding: us-ascii\n\"abc\".encoding.to_s\n");
    assert_eq!(enc, "US-ASCII");
}

/// Emacs-style `# -*- coding: NAME -*-` — prism normalises the
/// `-*-` decoration away and surfaces the same `coding` key.
#[test]
fn magic_comment_emacs_style_resolves() {
    let enc = run_encoding_query("# -*- coding: shift_jis -*-\n\"abc\".encoding.to_s\n");
    assert_eq!(enc, "Shift_JIS");
}

/// No magic comment -> UTF-8 (Ruby 2.0+ default source encoding).
#[test]
fn magic_comment_default_is_utf8() {
    let enc = run_encoding_query("\"abc\".encoding.to_s\n");
    assert_eq!(enc, "UTF-8");
}

/// ASCII-compatible national byte encodings (Big5, GBK, …) are now
/// name-preserved via `Encoding::NamedByte` rather than folded onto
/// ASCII-8BIT, so `# encoding: big5` reports "Big5".
#[test]
fn magic_comment_named_byte_encoding_preserves_name() {
    assert_eq!(
        run_encoding_query("# encoding: big5\n\"abc\".encoding.to_s\n"),
        "Big5"
    );
    assert_eq!(
        run_encoding_query("# encoding: GBK\n\"abc\".encoding.to_s\n"),
        "GBK"
    );
    // ASCII-only content stays SevenBit and inspects normally
    // (not \xHH-escaped) — Big5 is ASCII-compatible.
    assert_eq!(run_encoding_query("# encoding: big5\n\"abc\"\n"), "abc");
}

/// `detect_source_encoding` follows CRuby's placement rules.
#[test]
fn magic_comment_placement_rules() {
    // Case-insensitive key, mixed-case value.
    assert_eq!(parse_coding_directive(" CoDiNg: bIg5"), Some("bIg5".into()));
    // `=` separator and a junk prefix are allowed.
    assert_eq!(
        parse_coding_directive(" foo encoding = big5"),
        Some("big5".into())
    );
    // `coding` must be immediately followed by `:`/`=`; `encodings:`
    // does not match.
    assert_eq!(parse_coding_directive(" encodings: big5"), None);
    // `fileencoding=` inside a vim modeline is caught by the same scan.
    assert_eq!(
        parse_coding_directive(" vim: filetype=ruby, fileencoding=big5, tabsize=3"),
        Some("big5".into())
    );

    // Only the first line (or the second after a shebang) counts, and
    // only when the line is a comment from its first token.
    assert_eq!(
        detect_source_encoding(b"# encoding: big5\nx = 1\n"),
        Some("big5".into())
    );
    assert_eq!(
        detect_source_encoding(b"#!/usr/bin/ruby\n# encoding: big5\n"),
        Some("big5".into())
    );
    assert_eq!(detect_source_encoding(b"\n# encoding: big5\n"), None);
    assert_eq!(detect_source_encoding(b"1 + 1 # encoding: big5\n"), None);
    assert_eq!(detect_source_encoding(b"x = 1\n"), None);
}

/// `detect_frozen_string_literal` follows CRuby's magic-comment rules
/// for the `frozen_string_literal` pragma.
#[test]
fn frozen_string_literal_placement_rules() {
    // Case-insensitive key, `:` or `=` separator, true/false values.
    assert_eq!(
        parse_bool_directive(" frozen_string_literal: true", "frozen_string_literal"),
        Some(true)
    );
    assert_eq!(
        parse_bool_directive(" Frozen_String_Literal = FALSE", "frozen_string_literal"),
        Some(false)
    );
    // Missing or non-boolean value does not match.
    assert_eq!(
        parse_bool_directive(" frozen_string_literal:", "frozen_string_literal"),
        None
    );
    assert_eq!(
        parse_bool_directive(" frozen_string_literal: yes", "frozen_string_literal"),
        None
    );
    // Key must be followed by `:`/`=`.
    assert_eq!(
        parse_bool_directive(" frozen_string_literal true", "frozen_string_literal"),
        None
    );

    // First line, or after a shebang.
    assert_eq!(
        detect_frozen_string_literal(b"# frozen_string_literal: true\nx = 1\n"),
        Some(true)
    );
    assert_eq!(
        detect_frozen_string_literal(b"#!/usr/bin/ruby\n# frozen_string_literal: true\n"),
        Some(true)
    );
    // May appear on a later comment line in the leading block (e.g.
    // below an `# encoding:` directive).
    assert_eq!(
        detect_frozen_string_literal(
            b"# encoding: euc-jp\n# frozen_string_literal: true\n\nx = 1\n"
        ),
        Some(true)
    );
    // Absent, or after the leading comment block, yields None.
    assert_eq!(detect_frozen_string_literal(b"x = 1\n"), None);
    // monoruby's own pragma shares the scanner.
    let detect_hidden_ivars = |code| detect_monoruby_pragmas(code).0;
    assert!(detect_hidden_ivars(
        b"# monoruby-hidden-ivars: true\nx = 1\n"
    ));
    assert!(detect_hidden_ivars(
        b"# frozen_string_literal: true\n# monoruby_hidden_ivars: true\n"
    ));
    assert!(!detect_hidden_ivars(b"# monoruby-hidden-ivars: false\n"));
    assert!(!detect_hidden_ivars(
        b"x = 1\n# monoruby-hidden-ivars: true\n"
    ));
    assert!(!detect_hidden_ivars(b"# hidden-ivars: true\n"));
    // The two of monoruby's own are told apart, on one line or two.
    assert_eq!(
        detect_monoruby_pragmas(b"# monoruby-untraced: true\nx = 1\n"),
        (false, true, false)
    );
    assert_eq!(
        detect_monoruby_pragmas(b"# Monoruby-Hidden-Ivars: true\n# monoruby-untraced: true\n"),
        (true, true, false)
    );
    assert_eq!(
        detect_monoruby_pragmas(b"# monoruby-untraced: false\n# untraced: true\n"),
        (false, false, false)
    );
    assert_eq!(
        detect_monoruby_pragmas(b"# monoruby-hidden-ivars: true\n# monoruby-block-procs: true\n"),
        (true, false, true)
    );
    assert_eq!(
        detect_frozen_string_literal(b"\n# frozen_string_literal: true\n"),
        None
    );
    assert_eq!(
        detect_frozen_string_literal(b"x = 1\n# frozen_string_literal: true\n"),
        None
    );
}

/// `\xNN` byte escapes in a `# encoding: binary` source come out
/// of the lowerer as `NodeKind::Bytes` (their bytes don't UTF-8
/// decode). The bytecodegen must still tag those as ASCII-8BIT,
/// not silently UTF-8.
#[test]
fn magic_comment_binary_byte_literal_is_ascii8bit() {
    let enc = run_encoding_query("# encoding: binary\n\"\\x80\".encoding.to_s\n");
    assert_eq!(enc, "ASCII-8BIT");
}

/// The proximate fix for PR #462: pack output (ASCII-8BIT) and a
/// `# encoding: binary` literal with the same bytes must compare
/// equal under the encoding-aware `String#==`. This is the exact
/// shape of every `core/array/pack/*_spec.rb` assertion.
#[test]
fn magic_comment_pack_output_eq_binary_literal() {
    let (_globals, val) =
        run_prism_source("# encoding: binary\n[\"1\"].pack(\"B\") == \"\\x80\"\n");
    assert!(val.as_bool(), "pack output should equal binary literal");
}

/// Sanity check on the parser layer in isolation: prism reports
/// the magic comment, and `parse_program` stashes its value on
/// the `SourceInfo` for downstream consumers.
#[test]
fn parse_program_extracts_source_encoding_from_magic_comment() {
    let result = parse_program(
        "# encoding: binary\nx = 1\n".to_owned().into(),
        PathBuf::from("test.rb"),
        true,
    )
    .expect("parse_program");
    assert_eq!(
        result.source_info.source_encoding.as_deref(),
        Some("binary")
    );

    let result = parse_program("x = 1\n".to_owned().into(), PathBuf::from("test.rb"), true)
        .expect("parse_program");
    assert_eq!(result.source_info.source_encoding, None);
}

/// CRuby promotes a string literal to UTF-8 the moment it contains
/// a `\u` escape, even when the source file declares a non-UTF-8
/// encoding. Prism flags this case via
/// `PM_STRING_FLAGS_FORCED_UTF8_ENCODING`; the lowerer must lower
/// it as `EncodedString("UTF-8")` so bytecodegen tags the result
/// UTF-8 instead of inheriting the file's `# encoding: binary`.
/// Tested cases: `\u` in binary source, `\u` in shift_jis source,
/// and the negative — a plain ASCII literal in binary source
/// stays ASCII-8BIT (no spurious upgrade).
#[test]
fn magic_comment_unicode_escape_forces_utf8_in_binary_source() {
    let enc = run_encoding_query("# encoding: binary\n\"\\u{9819}\".encoding.to_s\n");
    assert_eq!(enc, "UTF-8");
}

#[test]
fn magic_comment_unicode_escape_forces_utf8_in_shift_jis_source() {
    let enc = run_encoding_query("# encoding: shift_jis\n\"\\u{1234}\".encoding.to_s\n");
    assert_eq!(enc, "UTF-8");
}

#[test]
fn magic_comment_no_unicode_escape_keeps_source_encoding() {
    let enc = run_encoding_query("# encoding: binary\n\"abc\".encoding.to_s\n");
    assert_eq!(enc, "ASCII-8BIT");
}

/// A parse hands each `def` body on as a [`DeferredDef`], so the
/// AST carries a handle on prism's node rather than a lowered body.
/// `DeferredDef` has to satisfy `NodeKind`'s `Clone` / `PartialEq` /
/// `Debug`, and each of those reaches into the erased-lifetime node
/// handle — a clone duplicates it, equality reads its location.
#[test]
fn deferred_def_handle_clones_compares_and_prints() {
    let parsed = parse_program(
        "def a = 1\ndef b = 2\n".to_owned().into(),
        PathBuf::from("test.rb"),
        true,
    )
    .expect("parse_program");
    let NodeKind::CompStmt(stmts) = &parsed.node.kind else {
        panic!("expected a CompStmt, got {:?}", parsed.node.kind);
    };
    let body = |n: &Node| match &n.kind {
        NodeKind::MethodDef(_, d) => (**d).clone(),
        other => panic!("expected a deferred MethodDef, got {other:?}"),
    };
    let a = body(&stmts[0]);
    let b = body(&stmts[1]);
    // Two handles on the same `def` are equal; two different `def`s
    // are not, and neither comparison dereferences a dead tree.
    assert_eq!(a, a.clone());
    assert_ne!(a, b);
    assert!(format!("{a:?}").starts_with("DeferredDef(@"));
    // The tree outlives the parse: the handles still resolve.
    assert!(a.node().location().start() < b.node().location().start());
    assert_eq!(a.scope_level(), 0);
    assert_eq!(a.pm_temp(), 0);
}

/// `parse_program_eager` is what `-c` uses: it never compiles, so a
/// construct the lowerer rejects inside a method body would go
/// unreported. It lowers each body for the errors and drops it — the
/// node it produces is the same deferred handle either way.
///
/// Observable through a warning the *lowerer* raises (prism's own are
/// collected either way): deferred, nothing looks inside the body.
#[test]
fn only_the_eager_parse_looks_inside_a_def_body() {
    let src = "def a\n  $4294967296\nend\n";
    let warns = |defer: bool| {
        parse_program(src.to_owned().into(), PathBuf::from("test.rb"), defer)
            .expect("parse_program")
            .warnings
            .iter()
            .filter(|(m, _)| m.contains("is too big for a number variable"))
            .count()
    };
    assert_eq!(warns(true), 0, "the deferred parse should not look inside");
    assert_eq!(warns(false), 1, "the eager parse should lower the body");
}

/// `delegator::sites`: which `def`s only pass their `*rest, **kwrest[,
/// &blk]` on, and how many passing calls they have.
#[test]
fn delegators_are_recognized() {
    let sites = |src: &str| {
        let result = prism::parse(src.as_bytes());
        let program = result.node();
        let def = program
            .as_program_node()
            .unwrap()
            .statements()
            .body()
            .iter()
            .next()
            .unwrap();
        delegator::sites(&def.as_def_node().unwrap()).map(|s| s.len())
    };
    for (src, expected) in [
        ("def f(*a, **k) = g(*a, **k)", Some(1)),
        ("def f(*a, **k, &b) = g(*a, **k, &b)", Some(1)),
        ("def f(*a, **k, &b) = g(*a, **k)", Some(1)),
        ("def f(*, **, &) = g(*, **, &)", Some(1)),
        ("def f(*, **) = g(*, **)", Some(1)),
        ("def f(x, y, *a, **k) = @t.g(y, x, *a, **k)", Some(1)),
        ("def f(*a, **k) = T.new(*a, **k).call", Some(1)),
        ("def f(n, *a, **k, &b) = @t.public_send(n, *a, **k, &b)", Some(1)),
        ("def self.f(*a, **k) = g(*a, **k)", Some(1)),
        ("def f(*a, **k)\n  @n += 1\n  r = g(*a, **k)\n  h(1, *a, **k) if r\nend", Some(2)),
        ("def f(*a, **k)\n  super(*a, **k)\n  @x = 1\nend", Some(1)),
        ("def f(*a, **k, &b) = super(*a, **k, &b)", Some(1)),
        ("def f(*a, **k) = g(*a, **k) rescue nil", Some(1)),
        // The parameters.
        ("def f(*a) = g(*a)", None),
        ("def f(**k) = g(**k)", None),
        ("def f(o = 1, *a, **k) = g(*a, **k)", None),
        ("def f(*a, z, **k) = g(*a, **k)", None),
        ("def f(*a, x: 1, **k) = g(*a, **k)", None),
        ("def f(*a, **nil) = g(*a)", None),
        ("def f(...) = g(...)", None),
        ("def f = g", None),
        // Not passed on at all.
        ("def f(*a, **k) = 1", None),
        // Mentioned anywhere else.
        ("def f(*a, **k) = (a.size > 2 ? nil : g(*a, **k))", None),
        ("def f(*a, **k) = g(*a, **k).merge(k)", None),
        ("def f(*a, **k, &b) = (g(*a, **k, &b); b.call)", None),
        ("def f(*a, **k) = (k = k.dup; g(*a, **k))", None),
        ("def f(*a, **k) = (a += [1]; g(*a, **k))", None),
        ("def f(*a, **k) = (a ||= []; g(*a, **k))", None),
        ("def f(*a, **k) = (k &&= {}; g(*a, **k))", None),
        ("def f(*a, **k) = (def a.h = 1; g(*a, **k))", None),
        ("def f(*, **) = g(*x, **)", None),
        ("def f(*a, **k) = g(*a, **)", None),
        ("def f(*a, **k) = (x, a = 1, 2; g(*a, **k))", None),
        ("def f(*a, **k) = \"#{a}\" + g(*a, **k)", None),
        ("def f(*a, **k) = [g(*a, **k), [*a]]", None),
        ("def f(*, **) = [g(*, **), [*]]", None),
        ("def f(*, **) = [g(*, **), {**}]", None),
        ("def f(*, **, &) = [g(*, **, &), h(&)]", None),
        // Not all together, or with something between.
        ("def f(*a, **k) = g(*a)", None),
        ("def f(*a, **k) = g(**k)", None),
        ("def f(*a, **k) = g(*a, 1, **k)", None),
        ("def f(*a, **k) = g(*a, x: 1, **k)", None),
        ("def f(*a, **k) = g(*a, **k, x: 1)", None),
        ("def f(*a, **k) = g(*a, **k, **k)", None),
        ("def f(*a, **k) = g(*k, **a)", None),
        ("def f(*a, **k) = g(a, **k)", None),
        ("def f(*a, **k, &b) = g(*a, **k, &:x)", None),
        ("def f(*a, **k) = yield(*a, **k)", None),
        ("def f(*a, **k) = @t[*a, **k]", None),
        // What could keep the frame, or reads every parameter.
        ("def f(*a, **k) = g(*a, **k) { 1 }", None),
        ("def f(*a, **k) = [h { 1 }, g(*a, **k)]", None),
        ("def f(*a, **k) = [-> { 1 }, g(*a, **k)]", None),
        ("def f(*a, **k)\n  for x in [1]\n    g(*a, **k)\n  end\nend", None),
        ("def f(*a, **k) = (super; g(*a, **k))", None),
        ("def f(*a, **k) = (class << self; end; g(*a, **k))", None),
        ("def f(*a, **k) = (END { 1 }; g(*a, **k))", None),
        ("def f(*a, **k, &b) = g(*a, **k) { 1 }", None),
        ("def f(*a, **k, &b) = g(*a, **k, &:x)", None),
        // A scope of its own does not count.
        ("def f(*a, **k) = (def h(a) = a; g(*a, **k))", Some(1)),
    ] {
        assert_eq!(sites(src), expected, "{src}");
    }
}
