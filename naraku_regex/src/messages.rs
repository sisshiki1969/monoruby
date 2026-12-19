//! naraku's errors and warnings in the wording CRuby shows.
//!
//! CRuby's messages are Onigmo's (`regerror.c`, `regparse.c`), with a few
//! of CRuby's own for the escapes `re.c` reads before Onigmo does. naraku
//! has its own error codes and texts, one per kind of error, and gives the
//! place in the pattern; Onigmo's texts sometimes depend on where the error
//! is (`end pattern in group` against `end pattern with unmatched
//! parenthesis`) or quote a part of the pattern (`undefined name <a>
//! reference`). So each translation reads the source around naraku's
//! span. An error naraku has and Onigmo does not (its own switches, a `\K`
//! in a look-around, which Onigmo accepted wrongly) keeps naraku's text.

use crate::*;

/// naraku's own message for `err`.
pub fn naraku_error_message(err: nk_error_t) -> &'static str {
    // SAFETY: naraku returns a static NUL-terminated string or NULL.
    unsafe { c_str(nk_error_message(err)).unwrap_or("undefined error code") }
}

/// naraku's own message for a warning.
pub fn naraku_warning_message(w: nk_warning_t) -> &'static str {
    // SAFETY: as above.
    unsafe { c_str(nk_warning_message(w)).unwrap_or("") }
}

unsafe fn c_str(p: *const u8) -> Option<&'static str> {
    if p.is_null() {
        return None;
    }
    // SAFETY: the caller hands a static NUL-terminated string.
    unsafe { std::ffi::CStr::from_ptr(p as *const std::ffi::c_char) }
        .to_str()
        .ok()
}

/// Onigmo's `MAX_ERROR_PAR_LEN`: a quoted name longer than this less 3 is
/// cut there and ends in `...`.
const MAX_ERROR_PAR_LEN: usize = 50;

/// A name as Onigmo quotes it in a message.
fn quoted(name: &[u8]) -> String {
    if name.len() > MAX_ERROR_PAR_LEN - 3 {
        let mut cut = MAX_ERROR_PAR_LEN - 3;
        // Onigmo cuts at the byte and may split a character, which
        // leaves its message invalid; cut before that character instead.
        while cut > 0 && cut < name.len() && (name[cut] & 0xC0) == 0x80 {
            cut -= 1;
        }
        format!("{}...", String::from_utf8_lossy(&name[..cut]))
    } else {
        String::from_utf8_lossy(name).into_owned()
    }
}

fn is_number(s: &[u8]) -> bool {
    let digits = match s.first() {
        Some(b'+' | b'-') => &s[1..],
        _ => s,
    };
    !digits.is_empty() && digits.iter().all(u8::is_ascii_digit)
}

/// The name of a group reference `\k<name>`, `\g'name'`, `(?(<name>)`, …
/// (without a level suffix `+n` / `-n` of `\k<name+1>`).
fn reference_name(span: &[u8]) -> &[u8] {
    let open = span.iter().position(|&b| b == b'<' || b == b'\'');
    match open {
        Some(i) => {
            let rest = &span[i + 1..];
            let close = rest
                .iter()
                .position(|&b| b == b'>' || b == b'\'')
                .unwrap_or(rest.len());
            &rest[..close]
        }
        None => span.strip_prefix(b"\\").unwrap_or(span),
    }
}

/// Whether a condition `(?(<name>)` / `(?('name')` names its group in
/// brackets, which Onigmo resolves as a name reference.
fn is_bracketed_name(span: &[u8]) -> bool {
    matches!(span.get(3), Some(b'<' | b'\''))
}

/// The escape (`\x`, `\u`) whose code naraku's span points into: the last
/// backslash at or before the span start.
fn escape_letter(pattern: &[u8], start: usize) -> u8 {
    let start = start.min(pattern.len());
    match pattern[..(start + 1).min(pattern.len())]
        .iter()
        .rposition(|&b| b == b'\\')
    {
        Some(i) => pattern.get(i + 1).copied().unwrap_or(0),
        None => 0,
    }
}

/// The Onigmo error code of a translated message, for the few callers
/// that look at it.
fn onigmo_code(msg: &str) -> Option<isize> {
    Some(match msg {
        "premature end of char-class" => ONIGERR_PREMATURE_END_OF_CHAR_CLASS,
        "end pattern with unmatched parenthesis" => ONIGERR_END_PATTERN_WITH_UNMATCHED_PARENTHESIS,
        "end pattern in group" => ONIGERR_END_PATTERN_IN_GROUP,
        "target of repeat operator is not specified" => {
            ONIGERR_TARGET_OF_REPEAT_OPERATOR_NOT_SPECIFIED
        }
        "unmatched close parenthesis" => ONIGERR_UNMATCHED_CLOSE_PARENTHESIS,
        "parse depth limit over" => ONIGERR_PARSE_DEPTH_LIMIT_OVER,
        "failed to allocate memory" => ONIGERR_MEMORY,
        _ => return None,
    } as isize)
}

/// A compile error in CRuby's wording.
pub(crate) fn compile_error(
    err: nk_error_t,
    perr: &nk_parser_error_t,
    pattern: &[u8],
    _encoding: OnigmoEncoding,
) -> OnigmoError {
    let has_span = perr.error != NK_SUCCESS;
    let start = if has_span {
        perr.offset.min(pattern.len())
    } else {
        0
    };
    let end = if has_span {
        (perr.offset + perr.length).min(pattern.len())
    } else {
        0
    };
    let s = &pattern[start..end];
    let after = &pattern[end..];
    let msg: String = match err {
        NK_ERR_MEMORY_ALLOCATION_FAILED => "failed to allocate memory".into(),
        NK_ERR_INVALID_BYTE_SEQUENCE_IN_PATTERN | NK_ERR_INVALID_BYTE_SEQUENCE => {
            "invalid multibyte character".into()
        }
        // The escapes CRuby's `re.c` reads before Onigmo does.
        NK_ERR_INCOMPLETE_ESCAPE => "too short escape sequence".into(),
        NK_ERR_INVALID_ESCAPED_BYTE_SEQUENCE => "invalid multibyte escape".into(),
        NK_ERR_INCOMPLETE_ESCAPED_BYTE_SEQUENCE => "too short escaped multibyte character".into(),
        NK_ERR_INCOMPLETE_HEX_ESCAPE => "invalid hex escape".into(),
        NK_ERR_INCOMPLETE_META_ESCAPE => "too short meta escape".into(),
        NK_ERR_INCOMPLETE_CONTROL_ESCAPE => "too short control escape".into(),
        NK_ERR_INVALID_META_ESCAPE_CODE => "invalid meta-code syntax".into(),
        NK_ERR_INVALID_CONTROL_ESCAPE_CODE => "invalid control-code syntax".into(),
        NK_ERR_DUPLICATE_META_ESCAPE => "duplicate meta escape".into(),
        NK_ERR_DUPLICATE_CONTROL_ESCAPE => "duplicate control escape".into(),
        NK_ERR_TOO_LARGE_OCTAL_ESCAPE => "invalid escape code".into(),
        NK_ERR_INCOMPLETE_UNICODE_ESCAPE => {
            if s == b"\\u" && after.is_empty() {
                "too short escape sequence".into()
            } else {
                "invalid Unicode escape".into()
            }
        }
        NK_ERR_EMPTY_CODE_ESCAPE_BRACE
        | NK_ERR_INVALID_CODE_ESCAPE
        | NK_ERR_UNTERMINATED_CODE_ESCAPE => {
            if escape_letter(pattern, start) == b'u' {
                "invalid Unicode list".into()
            } else {
                "invalid hex escape".into()
            }
        }
        NK_ERR_INVALID_CODE_POINT | NK_ERR_CODE_POINT_OUT_OF_RANGE => {
            if escape_letter(pattern, start) == b'u' {
                "invalid Unicode range".into()
            } else {
                "invalid hex escape".into()
            }
        }
        NK_ERR_UNTERMINATED_CHAR_PROP => {
            // Onigmo quotes what it read after `{`, less the last byte.
            let name = pattern.get(end..).unwrap_or(&[]);
            let name = &name[..name.len().saturating_sub(1)];
            format!("invalid character property name {{{}}}", quoted(name))
        }
        NK_ERR_EMPTY_CHAR_PROP_NAME => "invalid character property name {}".into(),
        NK_ERR_INVALID_CHAR_PROP_NAME_IN_PATTERN
        | NK_ERR_UNSUPPORTED_CHAR_PROPERTY_IN_PATTERN
        | NK_ERR_INVALID_CHAR_PROP_NAME
        | NK_ERR_UNSUPPORTED_CHAR_PROPERTY => {
            format!("invalid character property name {{{}}}", quoted(s))
        }
        NK_ERR_NUMBERS_OUT_OF_ORDER_IN_QUANTIFIER => {
            "upper is smaller than lower in repeat range".into()
        }
        NK_ERR_NOTHING_TO_REPEAT => "target of repeat operator is not specified".into(),
        NK_ERR_QUANTIFIED_ASSERTION => "target of repeat operator is invalid".into(),
        NK_ERR_UNMATCHED_CLOSE_PARENTHESIS => "unmatched close parenthesis".into(),
        NK_ERR_UNDEFINED_INLINE_FLAG | NK_ERR_NON_BOOLEAN_INLINE_FLAG => {
            "undefined group option".into()
        }
        NK_ERR_UNTERMINATED_GROUP => {
            // Onigmo: "in group" while still reading the head of a group
            // (`(?`, `(?#...`, `(?im`), "with unmatched parenthesis" once
            // the group has begun.
            let in_head = s.starts_with(b"(?")
                && (s.len() == 2 || s[2] == b'#' || s[2..].iter().all(|b| b"imxadu-".contains(b)));
            if in_head {
                "end pattern in group".into()
            } else {
                "end pattern with unmatched parenthesis".into()
            }
        }
        NK_ERR_INVALID_CONDITION | NK_ERR_TOO_MANY_CONDITIONAL_BRANCHES => {
            "invalid conditional pattern".into()
        }
        NK_ERR_INVALID_GROUP_NUMBER => format!("invalid group name <{}>", quoted(s)),
        NK_ERR_INVALID_GROUP_NAME => {
            // In a call (`\g<1a>`) Onigmo quotes the closing `>` too; in a
            // backreference (`\k<1a>`) it does not.
            let in_ref = start >= 3 && matches!(&pattern[start - 3..start], b"\\g<" | b"\\g'");
            let name = match pattern.get(end) {
                Some(b'>' | b'\'') if in_ref => &pattern[start..end + 1],
                _ => s,
            };
            format!("invalid group name <{}>", quoted(name))
        }
        NK_ERR_EMPTY_GROUP_NAME => "group name is empty".into(),
        NK_ERR_UNTERMINATED_GROUP_NAME => {
            if after.is_empty() {
                "group name is empty".into()
            } else {
                format!("invalid group name <{}>", quoted(after))
            }
        }
        NK_ERR_UNDEFINED_GROUP => {
            let name = reference_name(s);
            if s.starts_with(b"\\g") {
                if is_number(name) {
                    // A `+n` call is named by its absolute number, which
                    // for an undefined one is `n` as written.
                    let name = name.strip_prefix(b"+").unwrap_or(name);
                    format!("undefined group <{}> reference", quoted(name))
                } else {
                    format!("undefined name <{}> reference", quoted(name))
                }
            } else if is_number(name) || (s.starts_with(b"(?(") && !is_bracketed_name(s)) {
                "invalid backref number/name".into()
            } else {
                format!("undefined name <{}> reference", quoted(name))
            }
        }
        NK_ERR_NUMBERED_REF_WITH_NAMED_GROUPS => {
            "numbered backref/call is not allowed. (use name)".into()
        }
        NK_ERR_AMBIGUOUS_SUBEXP_CALL => {
            format!(
                "multiplex definition name <{}> call",
                quoted(reference_name(s))
            )
        }
        NK_ERR_RECURSION_AT_SAME_POSITION => "never ending recursion".into(),
        NK_ERR_UNTERMINATED_CHAR_CLASS => "premature end of char-class".into(),
        NK_ERR_INVALID_CHAR_CLASS_RANGE => {
            if start > 0 && pattern[start - 1] == b'-' {
                "char-class value at end of range".into()
            } else {
                "unmatched range specifier in char-class".into()
            }
        }
        NK_ERR_CHAR_CLASS_RANGE_OUT_OF_ORDER => "empty range in char class".into(),
        NK_ERR_EMPTY_CHAR_CLASS => "empty char-class".into(),
        NK_ERR_EMPTY_POSIX_BRACKET_NAME
        | NK_ERR_INVALID_POSIX_BRACKET_NAME
        | NK_ERR_UNSUPPORTED_POSIX_BRACKET => "invalid POSIX bracket type".into(),
        NK_ERR_TOO_LARGE_NUMBER_IN_QUANTIFIER => "too big number for repeat range".into(),
        NK_ERR_TOO_MANY_CAPTURE_GROUPS => "too many capture groups are specified".into(),
        NK_ERR_TOO_LARGE_CAPTURE_NUMBER => "invalid backref number/name".into(),
        NK_ERR_PARSE_DEPTH_LIMIT_EXCEEDED => "parse depth limit over".into(),
        _ => naraku_error_message(err).into(),
    };
    let code = onigmo_code(&msg);
    OnigmoError::new_with_span(msg, has_span.then_some((start, end))).with_codes(code, err)
}

/// The popular quantifiers, in Onigmo's order (`PopularQStr`).
const POPULAR_Q: [&str; 6] = ["?", "*", "+", "??", "*?", "+?"];

/// What CRuby says of a quantifier `p` on a group whose last item has the
/// quantifier `c` (`ReduceTypeTable`, read off CRuby 4.0.9's warnings):
/// `None` nothing, `Some("")` that `c` is redundant, `Some(r)` that the
/// two were replaced with `r`. Indexed `[c][p]` by [`POPULAR_Q`].
const REDUCE: [[Option<&str>; 6]; 6] = [
    // p:    ?           *            +            ??                *?                +?
    [Some(""), Some("*"), Some("*"), Some("??"), Some("*?"), None], // c = ?
    [
        Some(""),
        Some(""),
        Some(""),
        Some("+ and ??"),
        Some("+ and ??"),
        Some(""),
    ], // c = *
    [
        Some("*"),
        Some("*"),
        Some(""),
        None,
        Some("+ and ??"),
        Some(""),
    ], // c = +
    [
        Some(""),
        Some("*?"),
        Some("*?"),
        Some(""),
        Some("*?"),
        Some("*?"),
    ], // c = ??
    [Some(""), Some(""), Some(""), Some(""), Some(""), Some("")],   // c = *?
    [None, None, None, Some("*?"), Some("*?"), Some("")],           // c = +?
];

/// The popular quantifier that ends at `end` in `pattern` (exclusive).
fn quantifier_before(pattern: &[u8], end: usize) -> Option<(usize, usize)> {
    let q = |i: usize| pattern.get(i).copied();
    let mut last = end.checked_sub(1)?;
    // A lazy one: `??`, `*?`, `+?`, `{n,m}?` (but not an escaped `\?`).
    let lazy = q(last)? == b'?'
        && last >= 1
        && matches!(q(last - 1), Some(b'?' | b'*' | b'+' | b'}'))
        && (last < 2 || q(last - 2) != Some(b'\\'));
    if lazy {
        last -= 1;
    }
    let start = match q(last)? {
        b'?' | b'*' | b'+' if last == 0 || q(last - 1) != Some(b'\\') => last,
        b'}' => {
            let open = pattern[..last].iter().rposition(|&b| b == b'{')?;
            if open > 0 && pattern[open - 1] == b'\\' {
                return None;
            }
            open
        }
        _ => return None,
    };
    Some((start, simple_quantifier(&pattern[start..end])?))
}

/// The index in [`POPULAR_Q`] of the quantifier `text` (`?`, `{0,1}`, `{,1}`,
/// `*`, `{0,}`, `+`, `{1,}`, each maybe lazy), as Onigmo names an interval
/// that means the same as a popular one.
fn simple_quantifier(text: &[u8]) -> Option<usize> {
    let (body, lazy) = match text {
        [b'?'] | [b'*'] | [b'+'] => (text, false),
        [b, b'?'] if matches!(b, b'?' | b'*' | b'+') => (&text[..1], true),
        [b'{', .., b'}'] => (text, false),
        [b'{', .., b'}', b'?'] => (&text[..text.len() - 1], true),
        _ => return None,
    };
    let base = match body {
        b"?" | b"{0,1}" | b"{,1}" => 0,
        b"*" | b"{0,}" => 1,
        b"+" | b"{1,}" => 2,
        _ => return None,
    };
    Some(if lazy { base + 3 } else { base })
}

/// The warning for a redundant nested quantifier whose outer quantifier
/// is at `start..end`, or none where CRuby says nothing.
fn nested_quantifier(pattern: &[u8], start: usize, end: usize) -> Option<String> {
    let p = simple_quantifier(pattern.get(start..end)?)?;
    // The inner quantifier ends just before the outer one, or before the
    // `)` that closes the group the outer one applies to.
    let inner_end = if start > 0 && pattern[start - 1] == b')' {
        start - 1
    } else {
        start
    };
    let (_, c) = quantifier_before(pattern, inner_end)?;
    match REDUCE[c][p]? {
        "" => Some(format!(
            "regular expression has redundant nested repeat operator '{}'",
            POPULAR_Q[c]
        )),
        r => Some(format!(
            "nested repeat operator '{}' and '{}' was replaced with '{}' in regular expression",
            POPULAR_Q[c], POPULAR_Q[p], r
        )),
    }
}

/// The pattern as Onigmo shows it after a warning
/// (`onig_snprintf_with_pattern`): between slashes, `/` escaped, control
/// and undecodable bytes as `\xHH`, every byte of a UTF-16/32 pattern too.
pub fn pattern_for_message(pattern: &[u8], encoding: OnigmoEncoding) -> String {
    let mut out: Vec<u8> = vec![b'/'];
    let hex = |out: &mut Vec<u8>, b: u8| out.extend_from_slice(format!("\\x{b:02X}").as_bytes());
    if !encoding.is_ascii_compatible() {
        for &b in pattern {
            hex(&mut out, b);
        }
    } else {
        let mut p = 0;
        while p < pattern.len() {
            let b = pattern[p];
            let len = if encoding.is_single_byte() {
                1
            } else {
                encoding.char_len(pattern, p)
            };
            if len > 1 {
                out.extend_from_slice(&pattern[p..(p + len).min(pattern.len())]);
                p += len;
            } else if b == b'\\' {
                out.push(b);
                p += 1;
                if p < pattern.len() {
                    let len = encoding.char_len(pattern, p).min(pattern.len() - p);
                    out.extend_from_slice(&pattern[p..p + len]);
                    p += len;
                }
            } else if b == b'/' {
                out.extend_from_slice(b"\\/");
                p += 1;
            } else if b < 0x20 || b == 0x7F || (b >= 0x80 && !printable_high(b, encoding)) {
                hex(&mut out, b);
                p += 1;
            } else {
                out.push(b);
                p += 1;
            }
        }
    }
    out.push(b'/');
    String::from_utf8_lossy(&out).into_owned()
}

/// Whether a byte at or above 0x80 is a printable character of a
/// single-byte encoding (ISO-8859-1's `é`): not of ASCII-8BIT, not an
/// invalid byte of a multibyte one.
fn printable_high(b: u8, encoding: OnigmoEncoding) -> bool {
    encoding.is_single_byte() && encoding != OnigmoEncoding::ASCII && b >= 0xA0
}

/// Whether `pos` in `pattern` is inside a character class: a scan from
/// the start that skips escapes, counts nested classes (`[a[b]]`) and
/// POSIX brackets (`[[:alpha:]]`), and takes a `]` right after `[` or
/// `[^` literally.
fn in_char_class(pattern: &[u8], pos: usize) -> bool {
    let mut depth = 0usize;
    let mut i = 0;
    while i < pos.min(pattern.len()) {
        match pattern[i] {
            b'\\' => i += 1,
            b'[' if depth > 0 && pattern.get(i + 1) == Some(&b':') => {
                // A POSIX bracket: skip to its `:]`, if it has one.
                if let Some(e) = pattern[i + 2..]
                    .windows(2)
                    .position(|w| w == b":]")
                    .filter(|&e| i + 2 + e + 2 <= pos)
                {
                    i += 2 + e + 1;
                } else {
                    depth += 1;
                }
            }
            b'[' => {
                depth += 1;
                // A `]` just after `[` or `[^` is a member.
                let mut j = i + 1;
                if pattern.get(j) == Some(&b'^') {
                    j += 1;
                }
                if pattern.get(j) == Some(&b']') && j < pos {
                    i = j;
                }
            }
            b']' if depth > 0 => depth -= 1,
            _ => {}
        }
        i += 1;
    }
    depth > 0
}

/// The warnings of a pattern in CRuby's wording, each followed by the
/// pattern (`: /.../`). The ones CRuby shows only with `-W2` are the
/// `Unknown escape` and `duplicated range` ones; telling them apart is
/// the caller's job.
pub(crate) fn warnings(
    list: &[nk_parser_warning_t],
    pattern: &[u8],
    encoding: OnigmoEncoding,
) -> Vec<String> {
    let mut out = vec![];
    for w in list {
        let start = w.offset.min(pattern.len());
        let end = (w.offset + w.length).min(pattern.len());
        let msg = match w.warning {
            NK_WARN_UNKNOWN_ESCAPE => {
                let in_class = in_char_class(pattern, start);
                match pattern.get(start + 1) {
                    // Onigmo's own words for a `\p` without braces and a
                    // `\k` without a name; nothing for a lone `\g` or `\k`.
                    // In a character class they are plain unknown escapes.
                    Some(b'p' | b'P') => Some(format!(
                        "invalid Unicode Property \\{}",
                        pattern[start + 1] as char
                    )),
                    Some(b'k') if !in_class && start + 2 < pattern.len() => {
                        Some("invalid back reference".into())
                    }
                    Some(b'g' | b'k') if !in_class => None,
                    // Escapes of other syntaxes Onigmo's tokenizer knows
                    // and passes over without a word under Ruby's: `\o{..}`
                    // anywhere, `\Q` outside a character class.
                    Some(b'o') => None,
                    Some(b'Q') if !in_class => None,
                    // Otherwise it warns of an escaped ASCII letter only.
                    Some(&c) if pattern[start] == b'\\' && c.is_ascii_alphabetic() => {
                        Some(format!("Unknown escape \\{} is ignored", c as char))
                    }
                    _ => None,
                }
            }
            NK_WARN_LITERAL_HYPHEN_IN_CHAR_CLASS
            | NK_WARN_LITERAL_HYPHEN_AT_BEGINNING_OF_CHAR_CLASS
            | NK_WARN_LITERAL_HYPHEN_AT_END_OF_CHAR_CLASS => {
                Some("character class has '-' without escape".into())
            }
            NK_WARN_LITERAL_RIGHT_BRACKET_IN_CHAR_CLASS => {
                Some("character class has ']' without escape".into())
            }
            NK_WARN_DUPLICATE_RANGE_IN_CHAR_CLASS => {
                Some("character class has duplicated range".into())
            }
            NK_WARN_REDUNDANT_NESTED_QUANTIFIER => nested_quantifier(pattern, start, end),
            // Not at the very start, where Onigmo allows it (`/].../`).
            NK_WARN_LITERAL_RIGHT_BRACKET_OUTSIDE_CHAR_CLASS => {
                (start > 0).then(|| "regular expression has ']' without escape".to_string())
            }
            // CRuby says nothing of this.
            NK_WARN_REDUNDANT_INLINE_FLAG_MINUS => None,
            // naraku's own syntax, which Onigmo does not have.
            other => Some(naraku_warning_message(other).into()),
        };
        if let Some(msg) = msg {
            let line = format!("{msg}: {}", pattern_for_message(pattern, encoding));
            // Onigmo reports a duplicated range once per pattern.
            if w.warning == NK_WARN_DUPLICATE_RANGE_IN_CHAR_CLASS && out.contains(&line) {
                continue;
            }
            out.push(line);
        }
    }
    out
}

/// Onigmo's own text for the error code `code` (`onig_error_code_to_str`
/// without an `OnigErrorInfo`, from Onigmo 6.2's `regerror.c`), for the
/// codes whose message names no pattern part. naraku's Onigmo layer
/// words several of them its own way ("memory allocation failed").
pub fn onigmo_error_code_text(code: isize) -> Option<&'static str> {
    let code = code as i32;
    Some(match code {
        c if c == ONIG_MISMATCH as i32 => "mismatch",
        c if c == ONIG_NO_SUPPORT_CONFIG as i32 => "no support in this configuration",
        c if c == ONIGERR_MEMORY as i32 => "failed to allocate memory",
        c if c == ONIGERR_TYPE_BUG as i32 => "undefined type (bug)",
        c if c == ONIGERR_PARSER_BUG as i32 => "internal parser error (bug)",
        c if c == ONIGERR_STACK_BUG as i32 => "stack error (bug)",
        c if c == ONIGERR_UNDEFINED_BYTECODE as i32 => "undefined bytecode (bug)",
        c if c == ONIGERR_UNEXPECTED_BYTECODE as i32 => "unexpected bytecode (bug)",
        c if c == ONIGERR_MATCH_STACK_LIMIT_OVER as i32 => "match-stack limit over",
        c if c == ONIGERR_TIMEOUT as i32 => "regexp match timeout",
        c if c == ONIGERR_PARSE_DEPTH_LIMIT_OVER as i32 => "parse depth limit over",
        c if c == ONIGERR_DEFAULT_ENCODING_IS_NOT_SET as i32 => {
            "default multibyte-encoding is not set"
        }
        c if c == ONIGERR_SPECIFIED_ENCODING_CANT_CONVERT_TO_WIDE_CHAR as i32 => {
            "can't convert to wide-char on specified multibyte-encoding"
        }
        c if c == ONIGERR_INVALID_ARGUMENT as i32 => "invalid argument",
        c if c == ONIGERR_END_PATTERN_AT_LEFT_BRACE as i32 => "end pattern at left brace",
        c if c == ONIGERR_END_PATTERN_AT_LEFT_BRACKET as i32 => "end pattern at left bracket",
        c if c == ONIGERR_EMPTY_CHAR_CLASS as i32 => "empty char-class",
        c if c == ONIGERR_PREMATURE_END_OF_CHAR_CLASS as i32 => "premature end of char-class",
        c if c == ONIGERR_END_PATTERN_AT_ESCAPE as i32 => "end pattern at escape",
        c if c == ONIGERR_END_PATTERN_AT_META as i32 => "end pattern at meta",
        c if c == ONIGERR_END_PATTERN_AT_CONTROL as i32 => "end pattern at control",
        c if c == ONIGERR_META_CODE_SYNTAX as i32 => "invalid meta-code syntax",
        c if c == ONIGERR_CONTROL_CODE_SYNTAX as i32 => "invalid control-code syntax",
        c if c == ONIGERR_CHAR_CLASS_VALUE_AT_END_OF_RANGE as i32 => {
            "char-class value at end of range"
        }
        c if c == ONIGERR_CHAR_CLASS_VALUE_AT_START_OF_RANGE as i32 => {
            "char-class value at start of range"
        }
        c if c == ONIGERR_UNMATCHED_RANGE_SPECIFIER_IN_CHAR_CLASS as i32 => {
            "unmatched range specifier in char-class"
        }
        c if c == ONIGERR_TARGET_OF_REPEAT_OPERATOR_NOT_SPECIFIED as i32 => {
            "target of repeat operator is not specified"
        }
        c if c == ONIGERR_TARGET_OF_REPEAT_OPERATOR_INVALID as i32 => {
            "target of repeat operator is invalid"
        }
        c if c == ONIGERR_NESTED_REPEAT_OPERATOR as i32 => "nested repeat operator",
        c if c == ONIGERR_UNMATCHED_CLOSE_PARENTHESIS as i32 => "unmatched close parenthesis",
        c if c == ONIGERR_END_PATTERN_WITH_UNMATCHED_PARENTHESIS as i32 => {
            "end pattern with unmatched parenthesis"
        }
        c if c == ONIGERR_END_PATTERN_IN_GROUP as i32 => "end pattern in group",
        c if c == ONIGERR_UNDEFINED_GROUP_OPTION as i32 => "undefined group option",
        c if c == ONIGERR_INVALID_POSIX_BRACKET_TYPE as i32 => "invalid POSIX bracket type",
        c if c == ONIGERR_INVALID_LOOK_BEHIND_PATTERN as i32 => "invalid pattern in look-behind",
        c if c == ONIGERR_INVALID_REPEAT_RANGE_PATTERN as i32 => {
            "invalid repeat range {lower,upper}"
        }
        c if c == ONIGERR_INVALID_CONDITION_PATTERN as i32 => "invalid conditional pattern",
        c if c == ONIGERR_TOO_BIG_NUMBER as i32 => "too big number",
        c if c == ONIGERR_TOO_BIG_NUMBER_FOR_REPEAT_RANGE as i32 => {
            "too big number for repeat range"
        }
        c if c == ONIGERR_UPPER_SMALLER_THAN_LOWER_IN_REPEAT_RANGE as i32 => {
            "upper is smaller than lower in repeat range"
        }
        c if c == ONIGERR_EMPTY_RANGE_IN_CHAR_CLASS as i32 => "empty range in char class",
        c if c == ONIGERR_MISMATCH_CODE_LENGTH_IN_CLASS_RANGE as i32 => {
            "mismatch multibyte code length in char-class range"
        }
        c if c == ONIGERR_TOO_MANY_MULTI_BYTE_RANGES as i32 => {
            "too many multibyte code ranges are specified"
        }
        c if c == ONIGERR_TOO_SHORT_MULTI_BYTE_STRING as i32 => "too short multibyte code string",
        c if c == ONIGERR_TOO_BIG_BACKREF_NUMBER as i32 => "too big backref number",
        c if c == ONIGERR_NUMBERED_BACKREF_OR_CALL_NOT_ALLOWED as i32 => {
            "numbered backref/call is not allowed. (use name)"
        }
        c if c == ONIGERR_TOO_SHORT_DIGITS as i32 => "too short digits",
        c if c == ONIGERR_TOO_LONG_WIDE_CHAR_VALUE as i32 => "too long wide-char value",
        c if c == ONIGERR_EMPTY_GROUP_NAME as i32 => "group name is empty",
        c if c == ONIGERR_NEVER_ENDING_RECURSION as i32 => "never ending recursion",
        c if c == ONIGERR_GROUP_NUMBER_OVER_FOR_CAPTURE_HISTORY as i32 => {
            "group number is too big for capture history"
        }
        c if c == ONIGERR_TOO_MANY_CAPTURE_GROUPS as i32 => "too many capture groups are specified",
        c if c == ONIGERR_INVALID_CODE_POINT_VALUE as i32 => "invalid code point value",
        c if c == ONIGERR_TOO_BIG_WIDE_CHAR_VALUE as i32 => "too big wide-char value",
        c if c == ONIGERR_NOT_SUPPORTED_ENCODING_COMBINATION as i32 => {
            "not supported encoding combination"
        }
        c if c == ONIGERR_INVALID_COMBINATION_OF_OPTIONS as i32 => "invalid combination of options",
        _ => return None,
    })
}
