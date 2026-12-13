//! Prism-backed parser entry points.
//!
//! Calls `ruby_prism::parse(...)` and lowers the borrowed Prism
//! `Node<'pr>` tree into monoruby's owned [`crate::ast::Node`] shape that
//! the rest of monoruby consumes.
//!
//! Prism failures fall into two cases:
//!
//! * **Parse error** — Prism rejected the source as invalid Ruby.
//!   Surfaced to the caller as a normal [`MonorubyErr`] so the
//!   interpreter can report it the same way as a CRuby
//!   `SyntaxError`.
//! * **Unsupported node** — Prism parsed successfully but the
//!   lowerer has no handler for one of the produced node types.
//!   Surfaced as a Ruby-level [`MonorubyErrKind::Fatal`] error
//!   carrying the offending node name and the file path. The host
//!   process keeps running and the script gets the same trace it
//!   would for any other unhandled error; add the missing arm to
//!   [`Lowerer::lower_node`] (or the relevant sub-helper) when the
//!   error fires.

use crate::IdentName;
use std::path::PathBuf;
use std::rc::Rc;

use ruby_prism::{
    self as prism, ArrayNode, BeginNode, BlockNode, ClassNode, ConstantId, ConstantList,
    ConstantPathNode, ConstantReadNode, ConstantWriteNode, DefNode, FloatNode, HashNode, IfNode,
    IntegerNode, InterpolatedRegularExpressionNode, InterpolatedStringNode, LambdaNode,
    LocalVariableReadNode, LocalVariableWriteNode, Location, ModuleNode, MultiWriteNode,
    ParametersNode, ProgramNode, RangeNode, RegularExpressionNode, RescueNode, ReturnNode,
    StatementsNode, StringNode, SymbolNode, UnlessNode, UntilNode, WhileNode,
};

use crate::ast::LocalsContext;
use crate::ast::{
    AnonForwarding, ConstInfo, DeferCtx, DeferredDef, PrismTree,
    ArgList, BinOp, BlockInfo, CmpKind, DestructEntry, Loc, LvarCollector, NReal, Node, NodeKind,
    ParamKind, ParseResult, SourceInfoRef, UnOp,
};
use crate::globals::{ExternalContext, MonorubyErr};
use crate::id_table::IdentId;
use ruby_prism::Visit as _;

mod diagnostics;
mod lower;
mod pragmas;

use diagnostics::*;
use lower::*;
use pragmas::*;

/// Reserved, unspellable local names bound to anonymous `*` / `**`
/// parameters so their forwarding forms (`foo(*)` / `foo(**)`) can
/// reference them. Neither is a valid Ruby identifier, so they can't
/// collide with a user variable (mirrors the empty name used for `&`).
const ANON_REST_NAME: &str = "*";
const ANON_KWREST_NAME: &str = "**";
/// The name `def m(&)` leaves its block parameter under (`store.rs`
/// gives an unnamed block parameter the empty name).
const ANON_BLOCK_NAME: &str = "";

/// Reserved, unspellable local bound to the hidden single loop variable
/// synthesized for a `for <complex-target> in ...` loop (one whose index
/// has a splat / post element / nested or non-local target). The body is
/// prefixed with `<target> = <this>` so the ordinary multiple-assignment
/// machinery destructures each element while the targets still leak to the
/// enclosing scope. Not a valid Ruby identifier, so it can't collide.
const FOR_INDEX_NAME: &str = "(for)";

pub(super) fn parse_program(
    code: Vec<u8>,
    path: PathBuf,
    defer_bodies: bool,
) -> Result<ParseResult, MonorubyErr> {
    try_prism_inner(
        code,
        path,
        None,
        None,
        0,
        None,
        false,
        defer_bodies,
        AnonForwarding::default(),
        false,
        0,
    )
}

pub(super) fn parse_program_eval(
    mut code: Vec<u8>,
    path: PathBuf,
    extern_context: Option<&ExternalContext>,
    mut line_offset: i64,
    default_encoding: Option<String>,
) -> Result<ParseResult, MonorubyErr> {
    let injected = inject_encoding_comment(&mut code, &default_encoding, &mut line_offset);
    let (options, anon_forwarding) = build_prism_options(extern_context, None, line_offset);
    try_prism_inner(
        code,
        path,
        Some(options),
        None,
        line_offset,
        default_encoding,
        false,
        true,
        anon_forwarding,
        false,
        injected,
    )
}

///
/// Lower the parameters and body of a [`DeferredDef`] — the `def` prism
/// parsed and the lowerer walked past. Called by bytecodegen when it
/// reaches the definition.
///
/// Returns the warnings the lowering raised along with the body; they
/// join the parse's own in `Store::compile_warnings`.
///
pub(super) fn lower_deferred_def(
    deferred: &DeferredDef,
) -> Result<(BlockInfo, Vec<(String, bool)>), MonorubyErr> {
    let ctx = deferred.ctx();
    let mut lowerer =
        Lowerer::new_deferred(ctx, deferred.scope_level(), deferred.pm_temp());
    let info = lowerer.lower_def_body(deferred.node())?;
    Ok((info, lowerer.warnings))
}

/// CRuby lexes an eval source in the string's *own* encoding. The
/// vendored ruby-prism wrapper does not expose
/// `pm_options_encoding_set`, but prism honours a `# encoding:` magic
/// comment natively, so a non-UTF-8 eval source that doesn't carry its
/// own directive gets one injected — with the line option shifted so
/// every reported line number stays where CRuby puts it. Returns the
/// length of what was put in front of the source (0 for nothing).
fn inject_encoding_comment(
    code: &mut Vec<u8>,
    default_encoding: &Option<String>,
    line_offset: &mut i64,
) -> usize {
    let Some(enc) = default_encoding else {
        return 0;
    };
    if enc.eq_ignore_ascii_case("UTF-8") {
        return 0;
    }
    if detect_source_encoding(code).is_some() {
        return 0;
    }
    let header = format!("# encoding: {enc}\n").into_bytes();
    let len = header.len();
    code.splice(0..0, header);
    *line_offset -= 1;
    len
}

pub(super) fn parse_program_binding(
    mut code: Vec<u8>,
    path: PathBuf,
    context: Option<LvarCollector>,
    extern_context: Option<&ExternalContext>,
    mut line_offset: i64,
    default_encoding: Option<String>,
    main_script: bool,
) -> Result<ParseResult, MonorubyErr> {
    let injected = inject_encoding_comment(&mut code, &default_encoding, &mut line_offset);
    let (options, anon_forwarding) =
        build_prism_options(extern_context, context.as_ref(), line_offset);
    // The main script's scopes stand for a still empty TOPLEVEL_BINDING;
    // see `try_prism_inner` for why they may be left out.
    let scopes_droppable =
        main_script && context.is_none() && extern_context.is_none_or(ExternalContext::is_vacant);
    try_prism_inner(
        code,
        path,
        Some(options),
        context,
        line_offset,
        default_encoding,
        main_script,
        true,
        anon_forwarding,
        scopes_droppable,
        injected,
    )
}

/// Build a `prism::Options` for an eval/binding parse. Prism's
/// scope list is **outermost-first**; monoruby's `ExternalContext`
/// stores them innermost-first (`scope[0]` = caller of eval), so we
/// iterate in reverse. If `binding_locals` is supplied we append it
/// as the very innermost scope (the binding's own frame).
fn build_prism_options(
    extern_context: Option<&ExternalContext>,
    binding_locals: Option<&LvarCollector>,
    line_offset: i64,
) -> (prism::Options, AnonForwarding) {
    // Prism's `line` is 1-indexed. monoruby tracks an offset
    // (`lineno - 1`) at the call sites in `globals.rs`, so the
    // wire-format we want is `line_offset + 1`.
    let line = line_offset.saturating_add(1).clamp(0, i32::MAX as i64) as i32;

    let mut scopes: Vec<prism::Scope> = Vec::new();

    if let Some(ctx) = extern_context {
        // Walk outermost -> innermost.
        for scope_idx in (0..ctx.len()).rev() {
            let (locals, block_param) = &ctx[scope_idx];
            // prism matches the eval source's bytes against these, so a
            // local of a non-UTF-8 source is handed over as its bytes
            // (`x\x87]` of a Windows-31J one), not as lossy text.
            let mut names: Vec<Vec<u8>> = locals
                .keys()
                .map(|id: &IdentId| id.get_ident_name_clone().as_bytes().to_vec())
                .collect();
            if let Some(blk_id) = block_param {
                let name = blk_id.get_ident_name_clone().as_bytes().to_vec();
                // A reassigned `&block` already has a local slot.
                if !names.contains(&name) {
                    names.push(name);
                }
            }
            scopes.push(prism::Scope::default().locals(names));
        }
    }

    // Prism's `pm_parser_init` makes the *last* options scope the
    // parser's current scope, which `parse_program` then reuses as
    // the program's own scope. So whichever scope we push last is
    // the "eval body" scope.
    //
    // - For plain `eval(code)` (no binding), the body needs its own
    //   fresh, empty scope on top of the surrounding-scope stack;
    //   any reference to e.g. `str` inside `eval("str")` shows up
    //   with `depth=1` so bytecodegen walks the outer chain. This
    //   matches Ruby's `Prism.parse(source, scopes:)` API, which
    //   internally appends an empty scope.
    // - For `binding.eval(code)` the body *shares* the binding's
    //   own frame — that frame's locals are visible at depth 0 and
    //   any new locals introduced by the eval append onto it. So
    //   the binding's locals go in as the last (eval-body-itself)
    //   scope, and we don't append a separate empty placeholder.
    if let Some(coll) = binding_locals {
        let names: Vec<Vec<u8>> = coll
            .table()
            .iter()
            .map(|n| {
                crate::id_table::uncarry_source_ident(n).unwrap_or_else(|| n.as_bytes().to_vec())
            })
            .collect();
        scopes.push(prism::Scope::default().locals(names));
    } else {
        scopes.push(prism::Scope::default());
    }

    let anon = resolve_anon_forwarding(extern_context, binding_locals);

    // Prism takes the forwarding flags as *permission* at the first
    // enclosing scope it finds marked `closed`, and as a **conflict**
    // at any scope inside that one. `pm_parser_init` marks only options
    // scope 0 — the outermost — as closed, so the flags belong there
    // and nowhere else; on the eval body's own scope, which is where
    // the parameters were actually declared, they read as a conflict
    // and the error does not change.
    let flags = anon.prism_flags();
    if !flags.is_empty()
        && let Some(outermost) = scopes.first_mut()
    {
        *outermost = std::mem::replace(outermost, prism::Scope::default()).forwarding(flags);
    }

    (prism::Options::default().line(line).scopes(scopes), anon)
}

/// Find the anonymous parameters the frames around an `eval` declared,
/// and how far out each one lives. `*` and `**` are ordinary (if
/// unspellable) locals, so they are looked up by name; `&` is the
/// empty-named block parameter; `...` leaves no local at all and is
/// carried on the context itself.
fn resolve_anon_forwarding(
    extern_context: Option<&ExternalContext>,
    binding_locals: Option<&LvarCollector>,
) -> AnonForwarding {
    let Some(ctx) = extern_context else {
        return AnonForwarding::default();
    };
    // A `binding.eval` body *is* the binding's frame, so a parameter
    // there is at depth 0; without one the body gets a scope of its
    // own and everything external starts at 1, which is what
    // `find_lvar` already counts from.
    let depth_of = |name: &str| {
        if binding_locals.is_some_and(|coll| coll.table().iter().any(|n| n == name)) {
            Some(0)
        } else {
            ctx.find_lvar(name)
        }
    };
    AnonForwarding {
        rest: depth_of(ANON_REST_NAME),
        kwrest: depth_of(ANON_KWREST_NAME),
        block: (0..ctx.len()).any(|i| ctx[i].1 == Some(IdentId::get_id(ANON_BLOCK_NAME))),
        all: ctx.is_forwarding(),
    }
}

/// Result of lowering the `block` slot on a Prism call/super node.
enum CallBlock {
    /// A block literal (`{ ... }` / `do ... end`) or a `&expr`
    /// argument — placed into `ArgList::block` as-is.
    Block(Node),
    /// `foo(&)` — anonymous forward of the enclosing method's block.
    /// Caller flips `ArgList::delegate_block`.
    Delegate,
}


fn try_prism_inner(
    mut code: Vec<u8>,
    path: PathBuf,
    mut options: Option<prism::Options>,
    seed_lvars: Option<LvarCollector>,
    mut line_offset: i64,
    default_encoding: Option<String>,
    main_script: bool,
    defer_bodies: bool,
    anon_forwarding: AnonForwarding,
    scopes_droppable: bool,
    injected_encoding_line: usize,
) -> Result<ParseResult, MonorubyErr> {
    super::stash_error_warnings(vec![]);
    let path_display = path.display().to_string();
    // An `eval` arrives with its options; a file (the main script with
    // TOPLEVEL_BINDING included) is not one, whatever options the
    // `-e` / `-K` handling below gives it.
    let is_eval_source = options.is_some() && !main_script;
    // `-n` / `-p`: the main script (and only the main script) gets its
    // top-level statements wrapped in an implicit `while gets ... end`.
    let cli_loop_wrap = super::take_cli_loop_wrap(&path);
    // `-K`, and the locale encoding a `-e` script is read in: the main
    // script's source encoding, when it carries no magic comment.
    let cli_source_encoding = super::take_cli_source_encoding(&path);
    // Hand it to prism the only way the vendored wrapper allows — as a
    // magic comment — rather than recording it after the parse. It has
    // to *lex* in that encoding, or a `-e` script under a `C` locale
    // would take a multibyte character as US-ASCII bytes instead of
    // rejecting it the way CRuby does. The extra line is subtracted
    // back out so every reported line number stays put.
    // The length of that line (or of the one an eval source was given,
    // `inject_encoding_comment`), for what quotes the source as written.
    let mut cli_encoding_line = injected_encoding_line;
    if let Some(enc) = &cli_source_encoding
        && options.is_none()
        && detect_source_encoding(&code).is_none()
    {
        let line = format!("# encoding: {enc}\n").into_bytes();
        cli_encoding_line = line.len();
        code.splice(0..0, line);
        line_offset -= 1;
        // No scopes unless there are locals to seed: any scope at all
        // makes the parse an eval's to prism (`parsing_eval`).
        options = Some(match &seed_lvars {
            Some(_) => build_prism_options(None, seed_lvars.as_ref(), line_offset).0,
            None => {
                let line = line_offset.saturating_add(1).clamp(0, i32::MAX as i64) as i32;
                prism::Options::default().line(line)
            }
        });
    }
    let cli_e_script = super::take_cli_e_script(&path);
    let cli_shebang_cr = super::take_cli_shebang_cr(&path);
    // prism takes any options scope for an eval (`parsing_eval`) and
    // then keeps to itself what it reports about a script's top level:
    // an "assigned but unused variable" there, and a last statement
    // whose value nothing uses (an eval's is the eval's value). CRuby
    // warns about both for a script, so a main script whose
    // TOPLEVEL_BINDING has nothing in it yet parses without scopes,
    // which resolves every name exactly as the one empty scope would.
    if scopes_droppable {
        let line = line_offset.saturating_add(1).clamp(0, i32::MAX as i64) as i32;
        options = Some(prism::Options::default().line(line));
    }
    // `-e`: prism's own command-line flag, as CRuby sets it. It keeps the
    // flip-flop / condition-literal warnings (the idiomatic awk/sed
    // `-ne` / `-pe` conditions) and a top-level unused variable quiet.
    if cli_e_script {
        options = Some(
            options
                .unwrap_or_else(|| prism::Options::default().line(1))
                .command_line(vec![prism::CommandLineFlag::E]),
        );
    }
    // prism reads the file name wherever the parser itself needs the
    // value of `__FILE__`: the duplicated-key warning compares and
    // prints a `__FILE__` key by it, so `{__FILE__ => 1, "t.rb" => 2}`
    // warns as on CRuby (#2050). A plain parse needs an options block
    // for it, which is otherwise the defaults (`line(1)` is what no
    // options at all would give). The crate hands the name to prism as a
    // C string, so it stops at a NUL an `eval` file name may contain.
    let is_eval = options.is_some();
    let prism_options = options
        .unwrap_or_else(|| prism::Options::default().line(1))
        .filepath(path_display.split('\0').next().unwrap_or_default());

    let tree = PrismTree::parse(code, Some(prism_options));
    let result = tree.result();
    let code = tree.source();
    let data_loc_start = result.data_loc().map(|loc| loc.start() as usize);

    // Detect the source encoding from the `# coding:` / `# encoding:`
    // magic comment ourselves rather than via prism's `magic_comments()`
    // list: prism reports every `key: value` comment regardless of
    // position, whereas CRuby only honours an encoding directive on the
    // first line (or the second line when the first is a shebang) and
    // only when the line is a comment from its first token. See
    // `detect_source_encoding`.
    // A magic comment wins; otherwise fall back to the caller-supplied
    // default (the eval'd string's own encoding — CRuby uses it as the
    // eval source encoding when no `# encoding:` comment is present).
    let source_encoding: Option<String> = detect_source_encoding(code)
        .or(cli_source_encoding)
        .or(default_encoding);
    let regexp_check_encoding = source_encoding
        .as_deref()
        .and_then(|name| crate::value::Encoding::try_from_str(name).ok())
        .unwrap_or(crate::value::Encoding::UTF8);
    // Per-file magic comment wins; otherwise fall back to the
    // `--enable/--disable-frozen-string-literal` process default, which
    // monoruby's own startup and stand-in files do not take: they are
    // C in CRuby, out of the flag's reach (#2384).
    let frozen_string_literal: Option<bool> = detect_frozen_string_literal(code).or_else(|| {
        super::frozen_string_literal_default()
            .filter(|_| !crate::globals::is_core_stand_in_path(&path))
    });

    // SourceInfo's copy of the source is display-only (error carets,
    // `get_line`), so a binary source with invalid UTF-8 bytes is
    // stored lossily; the parse and the lowerer above work on the raw
    // bytes. For valid-UTF-8 sources (the overwhelming case) the lossy
    // conversion is the identity.
    // Load-time canonical path for file parses (plain `parse_program`
    // and the TOPLEVEL_BINDING-hosted main script). Eval'd sources —
    // whatever filename they claim — get `None`:
    // `Location#absolute_path` is nil for them in CRuby.
    let absolute_path = if !is_eval || main_script {
        std::fs::canonicalize(&path).ok()
    } else {
        None
    };
    let (hidden_ivars, untraced) = detect_monoruby_pragmas(code);
    let source_info: SourceInfoRef = std::rc::Rc::new(
        crate::ast::SourceInfo::new_eval(
            path,
            String::from_utf8_lossy(code).into_owned(),
            line_offset,
        )
        .with_absolute_path(absolute_path)
        .with_source_encoding(source_encoding)
        .with_frozen_string_literal(frozen_string_literal)
        .with_hidden_ivars(hidden_ivars)
        .with_untraced(untraced),
    );
    source_info.set_path_encodings(super::source_path_encoding(
        &source_info.path,
        is_eval_source,
    ));

    // Forward prism's parse warnings, formatted the way CRuby prints
    // them. The Rust prism wrapper does not expose a diagnostic's level,
    // so `prism_warning_level` recovers it from the message; a message
    // it does not know is dropped rather than risking a warning CRuby
    // would not print.
    // The `0.0` / `-0.0` keys prism 2.x calls duplicates of each other,
    // found only when it warned about a zero key at all.
    let mut zero_keys: Option<ZeroFloatKeys> = None;
    let mut interpolated_regexps: Option<InterpolatedRegexpConditions> = None;
    // The main script's `#!ruby` line ends in `\r\n`: prism's
    // `PM_WARN_SHEBANG_CARRIAGE_RETURN`, raised before anything is
    // parsed. See `take_cli_shebang_cr` for why it is not prism's own.
    let shebang_cr = cli_shebang_cr.map(|line| {
        (
            format!(
                "{}:{}: warning: shebang line ending with \\r may cause problems",
                path_display, line
            ),
            false,
        )
    });
    let mut warnings: Vec<ForwardedWarning> = result
        .warnings()
        .filter_map(|w| {
            let msg = String::from_utf8_lossy(w.message()).into_owned();
            let msg = msg.as_str();
            // prism 2.x compares Float keys by value, so `0.0` and `-0.0`
            // are one key to it; CRuby 4.0.9's prism 1.x tells them apart
            // by sign, and so does `Hash` at run time (#2165).
            if is_zero_float_key_warning(msg) {
                let keys = zero_keys.get_or_insert_with(|| {
                    let mut keys = ZeroFloatKeys::default();
                    keys.visit(&tree.root());
                    keys
                });
                if keys.spurious.contains(&(w.location().start() as usize)) {
                    return None;
                }
            }
            let verbose_only = match prism_warning_level(msg)? {
                PrismWarningLevel::Default => false,
                PrismWarningLevel::Verbose => true,
                // One message at two levels: a plain regexp literal
                // warns by default, an interpolated one under `-w` only.
                PrismWarningLevel::RegexpLiteral => interpolated_regexps
                    .get_or_insert_with(|| {
                        let mut found = InterpolatedRegexpConditions::default();
                        found.visit(&tree.root());
                        found
                    })
                    .offsets
                    .contains(&(w.location().start() as usize)),
            };
            let loc = location_to_loc(&w.location());
            let line = source_info.get_line(&loc);
            Some(ForwardedWarning {
                line: format!("{}:{}: warning: {}", path_display, line, msg),
                verbose_only,
                unused_local: msg
                    .strip_prefix(UNUSED_LOCAL_WARNING)
                    .map(|name| (w.location().start() as usize, name.to_string())),
            })
        })
        .collect();
    // prism 2.x reports the unused locals of a scope in another order
    // than CRuby's prism does (#2192).
    order_unused_locals_as_cruby(&tree.root(), &mut warnings);
    let warnings = warnings.into_iter().map(|w| (w.line, w.verbose_only));
    let warnings: Vec<(String, bool)> = shebang_cr.into_iter().chain(warnings).collect();

    // prism >= 2.0 validates the byte escapes of a regexp literal against
    // its encoding and calls every sequence it rejects an "invalid
    // multibyte escape" — including a valid character spelled with mixed
    // escapes (`/\xE3\201\202/`) and a truncated one, which CRuby 4.0
    // (prism 1.x) accepts or calls "too short escaped multibyte
    // character". `rb_reg_preprocess`, which monoruby ports as
    // `reg_preprocess` and runs where the literal is compiled, is the
    // authority: prism's diagnostic stands only when it agrees.
    let escaped_regexps: std::cell::OnceCell<EscapedRegexpLiterals> = std::cell::OnceCell::new();
    let escaped_regexps = || {
        escaped_regexps.get_or_init(|| {
            let mut found = EscapedRegexpLiterals::default();
            found.visit(&tree.root());
            found
        })
    };
    // CRuby's prism refused a `\u` escape of a regexp literal that names
    // no character itself, and left every other malformed one to
    // `rb_reg_preprocess`; prism 2.x judges them all in its regexp
    // parser, with messages of its own (#2258).
    let bad_unicode: Vec<(usize, usize)> = if InvalidRegexpUnicodeEscapes::may_have_any(&code) {
        let mut found = InvalidRegexpUnicodeEscapes::default();
        found.visit(&tree.root());
        found.spans
    } else {
        vec![]
    };
    let mut errors: Vec<super::parse_error::Diagnostic> = result
        .errors()
        .filter(|d| !is_regexp_escape_left_to_preprocess(d, regexp_check_encoding))
        .filter(|d| {
            let msg = d.message();
            let regexp_unicode_escape = REGEXP_UNICODE_ESCAPE_MESSAGES.contains(&msg)
                || msg.starts_with(b"invalid Unicode range: /")
                || msg.starts_with(b"invalid Unicode list: ");
            if !regexp_unicode_escape {
                return true;
            }
            // The lexer gives a string's escapes some of these messages
            // too: only one inside a regexp literal is the regexp parser's.
            let (start, end) = (d.location().start() as usize, d.location().end() as usize);
            !escaped_regexps()
                .spans
                .iter()
                .any(|(s, e)| *s <= start && end <= *e)
        })
        .map(|d| {
            let loc = d.location();
            let (mut start, mut end) = (loc.start() as usize, loc.end() as usize);
            // prism 2.x points a regexp-syntax error into the literal's
            // source; CRuby's prism 1.x could only do so while the
            // literal's content had no backslash, and marked the whole
            // literal otherwise (#2256).
            if REGEXP_PARSE_MESSAGES.contains(&d.message())
                && let Some(&span) = escaped_regexps()
                    .spans
                    .iter()
                    .filter(|(s, e)| *s <= start && end <= *e)
                    .min_by_key(|(s, e)| e - s)
            {
                (start, end) = span;
            }
            super::parse_error::Diagnostic {
                message: d.message().to_vec(),
                start: start.saturating_sub(cli_encoding_line),
                end: end.saturating_sub(cli_encoding_line),
            }
        })
        .collect();
    for (start, end) in bad_unicode {
        // Each after the errors that start no later, as prism 1.x raised
        // it while reading the escape: `/\u{1100000}/` has the
        // "maximum length" error first.
        let at = errors
            .iter()
            .position(|e| e.start + cli_encoding_line > start)
            .unwrap_or(errors.len());
        errors.insert(
            at,
            super::parse_error::Diagnostic {
                message: INVALID_UNICODE_ESCAPE.to_vec(),
                start: start.saturating_sub(cli_encoding_line),
                end: end.saturating_sub(cli_encoding_line),
            },
        );
    }
    if let Some(head) = errors.first() {
        // CRuby prints a parse's warnings before it raises the parse's
        // error: they are left for whoever reports the error.
        super::stash_error_warnings(warnings);
        let loc = Loc(
            head.start + cli_encoding_line,
            (head.end + cli_encoding_line)
                .saturating_sub(1)
                .max(head.start + cli_encoding_line),
        );
        // The message is the one CRuby builds (`pm_parse_process_error`):
        // "FILE:LINE: syntax error(s) found" and the source around every
        // error, in the encoding of the source and colored for a
        // terminal. The source is what the program wrote: the magic
        // comment a `-e` / `-K` script was given above is not part of it.
        let char_width = |bytes: &[u8]| -> usize {
            use crate::value::Encoding;
            let enc = regexp_check_encoding;
            if matches!(enc, Encoding::Ascii8 | Encoding::UsAscii) {
                return 1;
            }
            let width = crate::value::rvalue::char_width_at(enc, bytes, 0).min(bytes.len());
            // A byte sequence that is no character of the encoding has
            // no width (prism's `char_width` answers 0).
            match enc.classify(&bytes[..width]) {
                crate::value::rvalue::CodeRange::Broken => 0,
                _ => width,
            }
        };
        let start_line = (line_offset + 1 + i64::from(cli_encoding_line != 0))
            .clamp(i32::MIN as i64, i32::MAX as i64) as i32;
        let source =
            super::parse_error::Source::new(&code[cli_encoding_line..], start_line, &char_width);
        let filepath = match crate::globals::non_utf8_path(&source_info) {
            Some(raw) => raw.to_vec(),
            None => crate::globals::display_path(&source_info)
                .into_owned()
                .into_bytes(),
        };
        let (level, message) =
            super::parse_error::process_error(&source, &filepath, &errors, stderr_highlight());
        return Err(MonorubyErr::parse(crate::ast::ParseErr {
            kind: crate::ast::ParseErrKind::Diagnostics {
                level,
                message,
                encoding: regexp_check_encoding,
            },
            loc,
            source_info,
        }));
    }

    // `data_loc` spans from the `__END__` marker to EOF; `DATA` content
    // starts after the marker's line terminator (or at EOF when the file
    // ends right at `__END__` with no newline). Computed here rather than
    // at the end because it reads `code`, which borrows the tree `ctx`
    // is about to take.
    let data_offset = data_loc_start.map(|start| {
        match code[start..].iter().position(|&b| b == b'\n') {
            Some(i) => start + i + 1,
            None => code.len(),
        }
    });

    // `__FILE__` is in the encoding of the path String CRuby compiled
    // the source under (#2096). Two names are not that String's: CRuby
    // hands prism `-e` as a BINARY String of its own, and standard
    // input with none.
    let file_encoding = match path_display.as_str() {
        "-e" if !is_eval_source => crate::value::Encoding::Ascii8,
        "-" if !is_eval_source => crate::value::Encoding::UTF8,
        _ => source_info.path_encoding(),
    };
    let ctx = Rc::new(DeferCtx {
        tree,
        path: path_display,
        file_encoding,
        source_info: source_info.clone(),
        line_offset,
        // The main script parses with binding scopes (it executes inside
        // TOPLEVEL_BINDING) but *is* a script top level — keep script-level
        // warnings like "argument of top-level return is ignored".
        eval_parse: is_eval && !main_script,
        anon_forwarding,
    });
    let root = ctx.tree.root();
    let mut lowerer = Lowerer::new(&ctx);
    lowerer.defer_bodies = defer_bodies;
    lowerer.cli_loop_wrap = cli_loop_wrap;
    if let Some(seed) = seed_lvars {
        // For `binding.eval`, monoruby preloads a `LvarCollector`
        // with the binding's existing locals so any *new* names the
        // eval body introduces append onto it. Match that on the
        // Prism side too.
        lowerer.lvars = seed;
    }
    // The lowerer raises a recoverable `SyntaxError` (via
    // `unsupported_node`) when it hits a node it doesn't handle, so
    // we just propagate the error here. Prism parsed the file fine,
    // but the construct is not accepted by this implementation, so
    // `SyntaxError` is the correct Ruby class and — being `rescue`-
    // able — a single unsupported construct only fails its own
    // example instead of aborting the whole process.
    let mut warnings = warnings;
    let body = match lowerer.lower_top(&root) {
        Ok(body) => body,
        Err(err) => {
            // As for prism's own errors above.
            warnings.append(&mut lowerer.warnings);
            super::stash_error_warnings(warnings);
            return Err(err);
        }
    };
    warnings.append(&mut lowerer.warnings);

    Ok(ParseResult {
        node: body,
        source_info,
        warnings,
        data_offset,
    })
}


/// A read of a local of the scope being lowered: the operand shape
/// bytecodegen reads in place (an outer local is loaded into a temp).
fn is_frame_local(node: &prism::Node<'_>) -> bool {
    node.as_local_variable_read_node()
        .is_some_and(|r| r.depth() == 0)
}

/// Can evaluating `node` assign a local, or run code that might?
fn may_write_locals(node: &prism::Node<'_>) -> bool {
    let mut scan = WriteScan { found: false };
    scan.visit(node);
    scan.found
}

/// See [`may_write_locals`]. Any local assignment counts, whichever local
/// it is and however deep in a block literal.
struct WriteScan {
    found: bool,
}

impl<'pr> prism::Visit<'pr> for WriteScan {
    fn visit_branch_node_enter(&mut self, node: prism::Node<'pr>) {
        self.check(&node);
    }
    fn visit_leaf_node_enter(&mut self, node: prism::Node<'pr>) {
        self.check(&node);
    }
}

impl WriteScan {
    fn check(&mut self, node: &prism::Node<'_>) {
        use prism::Node::*;
        if matches!(
            node,
            // Code that runs: calls (operators included), implicit
            // conversions (`to_s`, `to_a`, `to_hash`, `to_proc`), and
            // bodies that execute in place.
            CallNode { .. }
                | YieldNode { .. }
                | SuperNode { .. }
                | ForwardingSuperNode { .. }
                | EmbeddedStatementsNode { .. }
                | EmbeddedVariableNode { .. }
                | SplatNode { .. }
                | AssocSplatNode { .. }
                | BlockArgumentNode { .. }
                | XStringNode { .. }
                | InterpolatedXStringNode { .. }
                | ForNode { .. }
                | DefNode { .. }
                | ClassNode { .. }
                | ModuleNode { .. }
                | SingletonClassNode { .. }
                // Local assignments.
                | LocalVariableWriteNode { .. }
                | LocalVariableTargetNode { .. }
                | LocalVariableOperatorWriteNode { .. }
                | LocalVariableAndWriteNode { .. }
                | LocalVariableOrWriteNode { .. }
                | MatchWriteNode { .. }
        ) {
            self.found = true;
        }
    }
}

/// Intermediate, owned representation of a constant-path chain used
/// while flattening Prism's recursive `ConstantPathNode` into the
/// flat `prefix` / `name` shape ruruby expects.
struct ConstChain {
    toplevel: bool,
    parent: Option<Box<Node>>,
    prefix: Vec<String>,
    name: String,
}

/// Conservative test for "this expression has no side effects and
/// produces a value known at compile time", used to set the
/// `is_constant_expr` flag on `Array` / `Range` literals so that
/// bytecodegen can fold them into the constant pool.
/// Build the value-producing inner node for a `return` / `break` /
/// `next` from its lowered argument list. See `lower_jump_value` for
/// the wrapping rules.
fn jump_value_node(values: Vec<Node>, loc: Loc) -> Node {
    match values.len() {
        0 => Node {
            kind: NodeKind::Nil,
            loc,
        },
        1 if matches!(values[0].kind, NodeKind::Splat(_)) => {
            let all_const = values.iter().all(|n| is_constant_literal(&n.kind));
            Node {
                kind: NodeKind::Array(values, all_const),
                loc,
            }
        }
        1 => values.into_iter().next().unwrap(),
        _ => {
            let all_const = values.iter().all(|n| is_constant_literal(&n.kind));
            Node {
                kind: NodeKind::Array(values, all_const),
                loc,
            }
        }
    }
}

/// A symbol literal's name: UTF-8 text when the bytes are valid UTF-8,
/// else the raw bytes (a non-UTF-8 source), which bytecodegen interns
/// under the source encoding as CRuby does.
fn symbol_name(bytes: &[u8]) -> IdentName {
    match std::str::from_utf8(bytes) {
        Ok(s) => IdentName::Utf8(s.to_owned()),
        Err(_) => IdentName::Bytes(bytes.to_vec()),
    }
}

/// The name of one side of `alias $foo $bar`, as spelled in the source
/// with its sigil (`$foo`, `$1`, `$~` ...), for `NodeKind::AliasGlobalVar`.
fn global_var_alias_name(node: &prism::Node<'_>) -> Result<String, MonorubyErr> {
    match std::str::from_utf8(node.location().as_slice()) {
        Ok(s) => Ok(s.to_owned()),
        Err(_) => Err(MonorubyErr::fatal(
            "prism lowerer: non-utf8 global variable name",
        )),
    }
}

fn is_constant_literal(kind: &NodeKind) -> bool {
    matches!(
        kind,
        NodeKind::Nil
            | NodeKind::Bool(_)
            | NodeKind::Integer(_)
            | NodeKind::Bignum(_)
            | NodeKind::Float(_)
            | NodeKind::Imaginary(_)
            | NodeKind::Rational(_)
            | NodeKind::RImaginary(_)
            | NodeKind::String(_)
            | NodeKind::Bytes(_)
            | NodeKind::EncodedString(..)
            | NodeKind::Symbol(_)
    )
}


/// 1-based line number of `offset` in `source`, used to inline
/// `__LINE__`.
fn source_line_for_offset(source: &[u8], offset: usize) -> usize {
    let upper = offset.min(source.len());
    1 + source[..upper].iter().filter(|&&b| b == b'\n').count()
}

/// Convert Prism's `Integer<'_>` (numeric handle exposing
/// `to_u32_digits`) into a `num::BigInt`.
fn prism_integer_to_bigint(value: &prism::Integer<'_>) -> num::BigInt {
    let (negative, digits) = value.to_u32_digits();
    let mut bytes: Vec<u8> = Vec::with_capacity(digits.len() * 4);
    for &d in digits {
        bytes.extend_from_slice(&d.to_le_bytes());
    }
    let mag = num::BigInt::from_bytes_le(num::bigint::Sign::Plus, &bytes);
    if negative { -mag } else { mag }
}

/// Convert the byte body of a regex literal (Prism's `unescaped()`)
/// into the `NodeKind::String(...)` part used inside ruruby's
/// `RegExp` parts list.
fn regex_body_to_string(bytes: &[u8], _loc: Loc) -> Result<NodeKind, MonorubyErr> {
    match std::str::from_utf8(bytes) {
        Ok(s) => Ok(NodeKind::String(s.to_owned())),
        // A literal in a non-UTF-8 source file (`# encoding: EUC-JP`):
        // the bytes as written, which bytecodegen reads in the file's
        // encoding (#1622).
        Err(_) => Ok(NodeKind::Bytes(bytes.to_vec())),
    }
}

/// Pull the option flags out of a regex closing-delimiter slice.
/// Prism reports the closing as the literal closing characters from
/// the source (`b"/"`, `b"/i"`, `b"]i"`, `b"}"`, `b")im"`, …) — the
/// first byte is the closing delimiter character (which varies by
/// `%r{...}` / `%r[...]` / `%r(...)` / `/.../`) and any trailing
/// bytes are option flags.
///
/// Of those, only `i`/`m`/`x`/`n` survive into the regex options
/// string; ruruby drops `o` (compile-once, runtime-only),
/// `u`/`s`/`e` (legacy encoding selectors), and we follow that
/// convention so the resulting flag string can be passed straight
/// into Onigmo (which only knows the four). Without this filter,
/// e.g. `%r[\A...\z]o` would inject `o` into `(?o-mix:...)` and
/// Onigmo errors with `undefined group option`.
fn regex_flags_from_closing(closing: &Location<'_>) -> String {
    let bytes = closing.as_slice();
    let tail = if bytes.is_empty() { bytes } else { &bytes[1..] };
    tail.iter()
        .copied()
        // Onigmo flags (`i` / `m` / `x`) plus the encoding-pin
        // letters (`n` / `u` / `e` / `s`) — `const_regexp` /
        // `gen_regexp` decode the latter into the
        // `RegexpInner::KCODE_*` bits the encoding resolver
        // reads.
        .filter(|b| matches!(b, b'i' | b'm' | b'x' | b'n' | b'u' | b'e' | b's'))
        .map(|b| b as char)
        .collect()
}

/// `/#{...}/o` interpolates and compiles once per site: every later
/// evaluation yields the Regexp the first one built. Lowered to
///
/// ```text
/// <cache> || (<cache> = /#{...}/)      # the global `/regexp_once_N`
/// ```
///
/// with a fresh hidden global per site (as `END { }` keeps its
/// once-only gate). The name has no `$`, so no program can
/// read, write or trace it and `global_variables` does not list it.
/// A Regexp is always truthy, so the gate is the cached value itself.
/// Without `o` the node is returned unchanged.
fn regex_once(regex: Node, closing: &Location<'_>, loc: Loc) -> Node {
    use std::sync::atomic::{AtomicUsize, Ordering};
    static NEXT_REGEXP_ONCE_ID: AtomicUsize = AtomicUsize::new(0);
    let bytes = closing.as_slice();
    if bytes.len() < 2 || !bytes[1..].contains(&b'o') {
        return regex;
    }
    let cache = format!(
        "/regexp_once_{}",
        NEXT_REGEXP_ONCE_ID.fetch_add(1, Ordering::Relaxed)
    );
    let cache_var = || Node::new_global_var(cache.clone(), loc);
    Node::new_if(
        cache_var(),
        cache_var(),
        Node::new_mul_assign(vec![cache_var()], vec![regex]),
        loc,
    )
}

/// Wrap a regexp-literal node as `<regex> =~ $_` — the implicit
/// last-read-line match a bare regexp literal performs in a conditional
/// (prism's `MatchLastLineNode` / `InterpolatedMatchLastLineNode`).
fn match_last_line(regex: Node, loc: crate::ast::Loc) -> Node {
    let lastline = Node {
        kind: NodeKind::GlobalVar("$_".to_string()),
        loc,
    };
    Node {
        kind: NodeKind::MethodCall {
            receiver: Box::new(regex),
            method: "=~".to_owned(),
            arglist: Box::new(crate::ast::ArgList {
                args: vec![lastline],
                ..Default::default()
            }),
            safe_nav: false,
        },
        loc,
    }
}

// ---- pattern-matching desugar helpers ----

fn binop_from_name(name: &str) -> Option<BinOp> {
    Some(match name {
        "+" => BinOp::Add,
        "-" => BinOp::Sub,
        "*" => BinOp::Mul,
        "/" => BinOp::Div,
        "%" => BinOp::Rem,
        "**" => BinOp::Exp,
        "<<" => BinOp::Shl,
        ">>" => BinOp::Shr,
        "&" => BinOp::BitAnd,
        "|" => BinOp::BitOr,
        "^" => BinOp::BitXor,
        "<=>" => BinOp::Compare,
        "==" => BinOp::Cmp(CmpKind::Eq),
        "!=" => BinOp::Cmp(CmpKind::Ne),
        "<" => BinOp::Cmp(CmpKind::Lt),
        "<=" => BinOp::Cmp(CmpKind::Le),
        ">" => BinOp::Cmp(CmpKind::Gt),
        ">=" => BinOp::Cmp(CmpKind::Ge),
        "===" => BinOp::Cmp(CmpKind::TEq),
        "=~" => BinOp::Match,
        "!~" => BinOp::Unmatch,
        _ => return None,
    })
}

fn unop_from_name(name: &str) -> Option<UnOp> {
    Some(match name {
        "-@" | "-" => UnOp::Neg,
        "+@" | "+" => UnOp::Pos,
        "~" => UnOp::BitNot,
        "!" => UnOp::Not,
        _ => return None,
    })
}

/// Whether `diag` is prism's "invalid multibyte escape" for a regexp
/// literal that CRuby's `rb_reg_preprocess` does not refuse as such:
/// one it accepts, or refuses with another message (see the call site).
fn is_regexp_escape_left_to_preprocess(
    diag: &prism::Diagnostic<'_>,
    source_encoding: crate::value::Encoding,
) -> bool {
    if !diag.message().starts_with(b"invalid multibyte escape: /") {
        return false;
    }
    // The location is the literal, `/body/flags` or `%r<d>body<d>flags`.
    let lit = diag.location().as_slice();
    let flags_len = lit.iter().rev().take_while(|b| b.is_ascii_alphabetic()).count();
    let open = if lit.starts_with(b"%r") { 2 } else { 0 };
    let close = lit.len() - flags_len - 1;
    let (body, flags) = (&lit[(open + 1).min(close)..close], &lit[close + 1..]);
    let enc = match flags.iter().rev().find(|b| b"esun".contains(b)) {
        Some(b'n') => return false,
        Some(b'e') => crate::value::Encoding::try_from_str("EUC-JP").unwrap(),
        Some(b's') => crate::value::Encoding::try_from_str("Windows-31J").unwrap(),
        Some(_) => crate::value::Encoding::UTF8,
        None => source_encoding,
    };
    !matches!(
        crate::value::rvalue::regexp::reg_preprocess(body, enc, flags.contains(&b'x')),
        Err("invalid multibyte escape")
    )
}

/// CRuby's `highlight` for the message of a parse error: 0 unless
/// standard error is a terminal, where it is 2 (colors), or 1 (bold
/// only) under a non-empty `NO_COLOR`.
fn stderr_highlight() -> u8 {
    // SAFETY: isatty only inspects the descriptor.
    if unsafe { libc::isatty(2) } != 1 {
        0
    } else if std::env::var_os("NO_COLOR").is_some_and(|v| !v.is_empty()) {
        1
    } else {
        2
    }
}

fn location_to_loc(loc: &Location<'_>) -> Loc {
    let start = loc.start() as usize;
    let end = loc.end() as usize;
    Loc(start, end.saturating_sub(1).max(start))
}

fn node_kind_name(node: &prism::Node<'_>) -> &'static str {
    use prism::Node::*;
    match node {
        ProgramNode { .. } => "ProgramNode",
        StatementsNode { .. } => "StatementsNode",
        NilNode { .. } => "NilNode",
        TrueNode { .. } => "TrueNode",
        FalseNode { .. } => "FalseNode",
        SelfNode { .. } => "SelfNode",
        IntegerNode { .. } => "IntegerNode",
        FloatNode { .. } => "FloatNode",
        StringNode { .. } => "StringNode",
        SymbolNode { .. } => "SymbolNode",
        CallNode { .. } => "CallNode",
        DefNode { .. } => "DefNode",
        ClassNode { .. } => "ClassNode",
        ModuleNode { .. } => "ModuleNode",
        IfNode { .. } => "IfNode",
        UnlessNode { .. } => "UnlessNode",
        WhileNode { .. } => "WhileNode",
        UntilNode { .. } => "UntilNode",
        ArrayNode { .. } => "ArrayNode",
        HashNode { .. } => "HashNode",
        LocalVariableReadNode { .. } => "LocalVariableReadNode",
        LocalVariableWriteNode { .. } => "LocalVariableWriteNode",
        ConstantReadNode { .. } => "ConstantReadNode",
        ConstantWriteNode { .. } => "ConstantWriteNode",
        InstanceVariableReadNode { .. } => "InstanceVariableReadNode",
        InstanceVariableWriteNode { .. } => "InstanceVariableWriteNode",
        BeginNode { .. } => "BeginNode",
        InterpolatedStringNode { .. } => "InterpolatedStringNode",
        RangeNode { .. } => "RangeNode",
        ReturnNode { .. } => "ReturnNode",
        LocalVariableTargetNode { .. } => "LocalVariableTargetNode",
        MultiWriteNode { .. } => "MultiWriteNode",
        BlockNode { .. } => "BlockNode",
        BlockParametersNode { .. } => "BlockParametersNode",
        BlockArgumentNode { .. } => "BlockArgumentNode",
        LambdaNode { .. } => "LambdaNode",
        SingletonClassNode { .. } => "SingletonClassNode",
        ClassVariableReadNode { .. } => "ClassVariableReadNode",
        ClassVariableWriteNode { .. } => "ClassVariableWriteNode",
        BackReferenceReadNode { .. } => "BackReferenceReadNode",
        NumberedReferenceReadNode { .. } => "NumberedReferenceReadNode",
        ItLocalVariableReadNode { .. } => "ItLocalVariableReadNode",
        ItParametersNode { .. } => "ItParametersNode",
        NumberedParametersNode { .. } => "NumberedParametersNode",
        ImplicitNode { .. } => "ImplicitNode",
        ImplicitRestNode { .. } => "ImplicitRestNode",
        ShareableConstantNode { .. } => "ShareableConstantNode",
        FlipFlopNode { .. } => "FlipFlopNode",
        SourceFileNode { .. } => "SourceFileNode",
        SourceLineNode { .. } => "SourceLineNode",
        SourceEncodingNode { .. } => "SourceEncodingNode",
        ForwardingArgumentsNode { .. } => "ForwardingArgumentsNode",
        ForwardingSuperNode { .. } => "ForwardingSuperNode",
        ForwardingParameterNode { .. } => "ForwardingParameterNode",
        SuperNode { .. } => "SuperNode",
        YieldNode { .. } => "YieldNode",
        DefinedNode { .. } => "DefinedNode",
        AliasMethodNode { .. } => "AliasMethodNode",
        AliasGlobalVariableNode { .. } => "AliasGlobalVariableNode",
        UndefNode { .. } => "UndefNode",
        BreakNode { .. } => "BreakNode",
        NextNode { .. } => "NextNode",
        RedoNode { .. } => "RedoNode",
        RetryNode { .. } => "RetryNode",
        ForNode { .. } => "ForNode",
        CaseNode { .. } => "CaseNode",
        CaseMatchNode { .. } => "CaseMatchNode",
        WhenNode { .. } => "WhenNode",
        InNode { .. } => "InNode",
        ArrayPatternNode { .. } => "ArrayPatternNode",
        HashPatternNode { .. } => "HashPatternNode",
        FindPatternNode { .. } => "FindPatternNode",
        CapturePatternNode { .. } => "CapturePatternNode",
        PinnedExpressionNode { .. } => "PinnedExpressionNode",
        PinnedVariableNode { .. } => "PinnedVariableNode",
        SplatNode { .. } => "SplatNode",
        AssocNode { .. } => "AssocNode",
        AssocSplatNode { .. } => "AssocSplatNode",
        ParenthesesNode { .. } => "ParenthesesNode",
        RegularExpressionNode { .. } => "RegularExpressionNode",
        InterpolatedRegularExpressionNode { .. } => "InterpolatedRegularExpressionNode",
        MatchLastLineNode { .. } => "MatchLastLineNode",
        InterpolatedMatchLastLineNode { .. } => "InterpolatedMatchLastLineNode",
        InterpolatedSymbolNode { .. } => "InterpolatedSymbolNode",
        RationalNode { .. } => "RationalNode",
        ImaginaryNode { .. } => "ImaginaryNode",
        ConstantPathNode { .. } => "ConstantPathNode",
        ConstantPathWriteNode { .. } => "ConstantPathWriteNode",
        ConstantPathOperatorWriteNode { .. } => "ConstantPathOperatorWriteNode",
        ConstantPathOrWriteNode { .. } => "ConstantPathOrWriteNode",
        ConstantPathAndWriteNode { .. } => "ConstantPathAndWriteNode",
        ConstantPathTargetNode { .. } => "ConstantPathTargetNode",
        IndexOperatorWriteNode { .. } => "IndexOperatorWriteNode",
        IndexOrWriteNode { .. } => "IndexOrWriteNode",
        IndexAndWriteNode { .. } => "IndexAndWriteNode",
        IndexTargetNode { .. } => "IndexTargetNode",
        CallOperatorWriteNode { .. } => "CallOperatorWriteNode",
        CallOrWriteNode { .. } => "CallOrWriteNode",
        CallAndWriteNode { .. } => "CallAndWriteNode",
        CallTargetNode { .. } => "CallTargetNode",
        LocalVariableOperatorWriteNode { .. } => "LocalVariableOperatorWriteNode",
        LocalVariableOrWriteNode { .. } => "LocalVariableOrWriteNode",
        LocalVariableAndWriteNode { .. } => "LocalVariableAndWriteNode",
        InstanceVariableOperatorWriteNode { .. } => "InstanceVariableOperatorWriteNode",
        InstanceVariableOrWriteNode { .. } => "InstanceVariableOrWriteNode",
        InstanceVariableAndWriteNode { .. } => "InstanceVariableAndWriteNode",
        InstanceVariableTargetNode { .. } => "InstanceVariableTargetNode",
        GlobalVariableReadNode { .. } => "GlobalVariableReadNode",
        GlobalVariableWriteNode { .. } => "GlobalVariableWriteNode",
        GlobalVariableOperatorWriteNode { .. } => "GlobalVariableOperatorWriteNode",
        GlobalVariableOrWriteNode { .. } => "GlobalVariableOrWriteNode",
        GlobalVariableAndWriteNode { .. } => "GlobalVariableAndWriteNode",
        GlobalVariableTargetNode { .. } => "GlobalVariableTargetNode",
        ClassVariableOperatorWriteNode { .. } => "ClassVariableOperatorWriteNode",
        ClassVariableOrWriteNode { .. } => "ClassVariableOrWriteNode",
        ClassVariableAndWriteNode { .. } => "ClassVariableAndWriteNode",
        ClassVariableTargetNode { .. } => "ClassVariableTargetNode",
        ConstantOperatorWriteNode { .. } => "ConstantOperatorWriteNode",
        ConstantOrWriteNode { .. } => "ConstantOrWriteNode",
        ConstantAndWriteNode { .. } => "ConstantAndWriteNode",
        ConstantTargetNode { .. } => "ConstantTargetNode",
        MatchPredicateNode { .. } => "MatchPredicateNode",
        MatchRequiredNode { .. } => "MatchRequiredNode",
        MatchWriteNode { .. } => "MatchWriteNode",
        PreExecutionNode { .. } => "PreExecutionNode",
        PostExecutionNode { .. } => "PostExecutionNode",
        EmbeddedStatementsNode { .. } => "EmbeddedStatementsNode",
        EmbeddedVariableNode { .. } => "EmbeddedVariableNode",
        ElseNode { .. } => "ElseNode",
        EnsureNode { .. } => "EnsureNode",
        RescueNode { .. } => "RescueNode",
        RescueModifierNode { .. } => "RescueModifierNode",
        ParametersNode { .. } => "ParametersNode",
        OptionalParameterNode { .. } => "OptionalParameterNode",
        OptionalKeywordParameterNode { .. } => "OptionalKeywordParameterNode",
        RequiredKeywordParameterNode { .. } => "RequiredKeywordParameterNode",
        RestParameterNode { .. } => "RestParameterNode",
        KeywordRestParameterNode { .. } => "KeywordRestParameterNode",
        BlockParameterNode { .. } => "BlockParameterNode",
        RequiredParameterNode { .. } => "RequiredParameterNode",
        MultiTargetNode { .. } => "MultiTargetNode",
        XStringNode { .. } => "XStringNode",
        InterpolatedXStringNode { .. } => "InterpolatedXStringNode",
        ArgumentsNode { .. } => "ArgumentsNode",
        _ => "<other>",
    }
}

#[cfg(test)]
mod tests {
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
        let parsed = crate::parser::parse_program(source.to_owned(), path)
            .expect("parse_program");
        let fid = crate::bytecodegen::bytecode_compile_script(&mut globals, parsed)
            .expect("bytecode_compile_script");
        let mut executor = crate::executor::Executor::init(&mut globals, "(test)")
            .expect("Executor::init");
        executor.init_stack_limit(&mut globals);
        let val = executor
            .eval_toplevel(&mut globals, fid)
            .expect("eval_toplevel");
        (globals, val)
    }

    fn run_encoding_query(source: &str) -> String {
        let (globals, val) = run_prism_source(source);
        val.inspect(&globals.store)
            .trim_matches('"')
            .to_owned()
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
        let (_g, val) =
            run_prism_source("!\"abc\".frozen? && !\"abc\".equal?(\"abc\")\n");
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
            (false, true)
        );
        assert_eq!(
            detect_monoruby_pragmas(
                b"# Monoruby-Hidden-Ivars: true\n# monoruby-untraced: true\n"
            ),
            (true, true)
        );
        assert_eq!(
            detect_monoruby_pragmas(
                b"# monoruby-untraced: false\n# untraced: true\n"
            ),
            (false, false)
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

        let result =
            parse_program("x = 1\n".to_owned().into(), PathBuf::from("test.rb"), true)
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
}
