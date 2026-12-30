//!
//! Magic comments: the source encoding, `frozen_string_literal` and
//! monoruby's own pragmas, read off the leading comments.
//!

/// Extract the source-encoding name declared by a `# coding:` /
/// `# encoding:` magic comment, following CRuby's placement rules:
///
/// * The directive must be on the first line, or the second line when
///   the first line is a shebang (`#!...`).
/// * That line must be a comment from its first token — only ASCII
///   whitespace may precede the `#` (so `1 + 1 # encoding: x` does not
///   count).
/// * Within the comment the name is whatever follows `coding` (as a
///   substring, so both `coding` and `encoding` match — and `fileencoding`
///   in a vim modeline) immediately followed by `:` or `=`. The match is
///   case-insensitive. Emacs `-*- coding: X -*-` and vim
///   `fileencoding=X` fall out of the same scan.
///
/// Returns the raw declared name (e.g. `"big5"`); the caller maps it to an
/// [`crate::value::Encoding`] via `Encoding::try_from_str`.
pub(super) fn detect_source_encoding(code: &[u8]) -> Option<String> {
    let mut lines = code.split(|&b| b == b'\n');
    let first = lines.next().unwrap_or(&[]);
    let candidate: &[u8] = if first.starts_with(b"#!") {
        lines.next().unwrap_or(&[])
    } else {
        first
    };
    // Only ASCII whitespace may precede the `#`.
    let mut i = 0;
    while i < candidate.len()
        && matches!(candidate[i], b' ' | b'\t' | b'\r' | 0x0b | 0x0c)
    {
        i += 1;
    }
    let comment = candidate.get(i..)?.strip_prefix(b"#")?;
    let comment = std::str::from_utf8(comment).ok()?;
    parse_coding_directive(comment)
}

/// Scan a comment body for `coding` immediately followed (after optional
/// blanks) by `:` or `=` and an encoding name. See `detect_source_encoding`.
pub(super) fn parse_coding_directive(comment: &str) -> Option<String> {
    let lower = comment.to_ascii_lowercase();
    let lb = lower.as_bytes();
    let cb = comment.as_bytes();
    let mut from = 0;
    while let Some(off) = lower[from..].find("coding") {
        let mut j = from + off + "coding".len();
        while j < lb.len() && matches!(lb[j], b' ' | b'\t') {
            j += 1;
        }
        if j < lb.len() && matches!(lb[j], b':' | b'=') {
            j += 1;
            while j < lb.len() && matches!(lb[j], b' ' | b'\t') {
                j += 1;
            }
            let start = j;
            while j < cb.len()
                && (cb[j].is_ascii_alphanumeric() || cb[j] == b'_' || cb[j] == b'-')
            {
                j += 1;
            }
            if j > start {
                // Preserve the declared case; `try_from_str` normalizes.
                return Some(comment[start..j].to_string());
            }
        }
        from += off + 1;
    }
    None
}

/// Detect a `# frozen_string_literal: true|false` magic comment.
///
/// Unlike the encoding directive (which CRuby honours only on the very
/// first line), the `frozen_string_literal` pragma may appear on any of the
/// leading comment lines — CRuby scans the contiguous comment block at the
/// top of the file (after an optional shebang) and stops at the first line
/// that is not a comment. Returns `Some(true)`/`Some(false)` for the last
/// matching directive, or `None` when the pragma is absent.
pub(super) fn detect_frozen_string_literal(code: &[u8]) -> Option<bool> {
    detect_bool_pragma(code, "frozen_string_literal")
}

/// Detect monoruby's own magic comments, which the runtime's Ruby files
/// use: `(hidden_ivars, untraced, block_procs)`.
///
/// - `# monoruby-hidden-ivars: true` keeps state where CRuby keeps it in a
///   C struct (see `SourceInfo::hidden_ivars`).
/// - `# monoruby-untraced: true` keeps the file's frames out of what a
///   `TracePoint` is told (see `SourceInfo::untraced`).
/// - `# monoruby-block-procs: true` says that the file's methods make a
///   Proc of their block where their C originals do (see
///   `SourceInfo::block_procs`).
///
/// Same placement rules as `frozen_string_literal`. One scan answers
/// all: every file read pays for it, and the names share their prefix.
pub(super) fn detect_monoruby_pragmas(code: &[u8]) -> (bool, bool, bool) {
    let mut hidden_ivars = None;
    let mut untraced = None;
    let mut block_procs = None;
    for_each_leading_comment(code, |comment| {
        let lower = normalize_directive(comment);
        if lower.contains("monoruby_") {
            if let Some(v) = bool_directive(&lower, "monoruby_hidden_ivars") {
                hidden_ivars = Some(v);
            }
            if let Some(v) = bool_directive(&lower, "monoruby_untraced") {
                untraced = Some(v);
            }
            if let Some(v) = bool_directive(&lower, "monoruby_block_procs") {
                block_procs = Some(v);
            }
        }
    });
    (
        hidden_ivars == Some(true),
        untraced == Some(true),
        block_procs == Some(true),
    )
}

/// The value of the boolean magic comment `key` in the leading comment
/// block of `code`, the last one winning.
pub(super) fn detect_bool_pragma(code: &[u8], key: &str) -> Option<bool> {
    let mut result = None;
    for_each_leading_comment(code, |comment| {
        if let Some(v) = parse_bool_directive(comment, key) {
            result = Some(v);
        }
    });
    result
}

/// Hand *f* the body of each comment of the leading comment block of
/// `code` that is valid UTF-8.
pub(super) fn for_each_leading_comment(code: &[u8], mut f: impl FnMut(&str)) {
    for (idx, line) in code.split(|&b| b == b'\n').enumerate() {
        // Only ASCII whitespace may precede the `#`.
        let mut i = 0;
        while i < line.len() && matches!(line[i], b' ' | b'\t' | b'\r' | 0x0b | 0x0c) {
            i += 1;
        }
        let rest = &line[i..];
        // A shebang is allowed only on the first line and does not end the
        // magic-comment block.
        if idx == 0 && rest.starts_with(b"#!") {
            continue;
        }
        match rest.strip_prefix(b"#") {
            Some(comment) => {
                if let Ok(s) = std::str::from_utf8(comment) {
                    f(s);
                }
            }
            // First non-comment line (code or blank) ends the block.
            None => break,
        }
    }
}

/// A comment body as magic-comment names are matched in it.
///
/// CRuby treats `-` and `_` in magic-comment names as equivalent
/// (`# frozen-string-literal: false` appears in the stock
/// `rbconfig.rb`), so normalize before matching.
pub(super) fn normalize_directive(comment: &str) -> String {
    comment.to_ascii_lowercase().replace('-', "_")
}

/// Scan a comment body for `key` (`frozen_string_literal`, say)
/// immediately followed (after optional blanks) by `:` or `=` and a
/// `true`/`false` value.
pub(super) fn parse_bool_directive(comment: &str, key: &str) -> Option<bool> {
    bool_directive(&normalize_directive(comment), key)
}

/// [`parse_bool_directive`] of a comment body already normalized.
pub(super) fn bool_directive(lower: &str, key: &str) -> Option<bool> {
    let lb = lower.as_bytes();
    let mut from = 0;
    while let Some(off) = lower[from..].find(key) {
        let mut j = from + off + key.len();
        while j < lb.len() && matches!(lb[j], b' ' | b'\t') {
            j += 1;
        }
        if j < lb.len() && matches!(lb[j], b':' | b'=') {
            j += 1;
            while j < lb.len() && matches!(lb[j], b' ' | b'\t') {
                j += 1;
            }
            let start = j;
            while j < lb.len() && (lb[j].is_ascii_alphanumeric() || lb[j] == b'_') {
                j += 1;
            }
            match &lower[start..j] {
                "true" => return Some(true),
                "false" => return Some(false),
                _ => {}
            }
        }
        from += off + 1;
    }
    None
}
