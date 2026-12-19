//! Patterns simple enough to match without the engine.
//!
//! A search is a call into naraku that costs several hundred
//! instructions before it reads the subject (setting up its prefilter,
//! its DFA, the backtracker for the groups), which is most of the time
//! when the matches are short and many — `gsub(/\s+/, " ")`,
//! `split(/,/)`, `scan(/\w+/)`. A pattern that is one ASCII byte class,
//! or one such class repeated with `+`, is matched here instead, with a
//! table lookup per byte, as long as the bytes read are ASCII; the first
//! non-ASCII byte hands the search to the engine, from where it began,
//! so what a character beyond ASCII would match (`\w` takes letters of
//! every script, a negated class every non-ASCII character, `/k/i` the
//! Kelvin sign) is always the engine's answer.

use crate::{ONIG_OPTION_EXTEND, ONIG_OPTION_IGNORECASE, Search};

/// A pattern that matches one ASCII byte of `set`, or (`repeat`) the
/// longest run of them, and nothing else.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct ByteRun {
    /// The bytes of the class, as 256 bits; only ASCII ones are ever set.
    pub set: [u64; 4],
    /// The class is followed by `+`.
    pub repeat: bool,
    /// The class is this one byte, in an encoding where a byte below
    /// 0x80 is always a character of its own (never the trail byte of
    /// another), so that the search can skip to it with `memchr` and
    /// needs no engine whatever the other bytes are.
    literal: Option<u8>,
}

unsafe extern "C" {
    fn memchr(s: *const std::ffi::c_void, c: std::ffi::c_int, n: usize) -> *mut std::ffi::c_void;
}

/// The first `b` in `s`.
#[inline]
fn find_byte(s: &[u8], b: u8) -> Option<usize> {
    // SAFETY: `s` is a live byte slice of `s.len()` bytes.
    let p = unsafe { memchr(s.as_ptr().cast(), b as std::ffi::c_int, s.len()) };
    if p.is_null() {
        None
    } else {
        Some(p as usize - s.as_ptr() as usize)
    }
}

impl ByteRun {
    /// Classify a regexp source under `option` (Onigmo's bits). Accepted:
    /// a top-level alternation of one-character atoms, a single such
    /// atom, or a single atom followed by `+`, where an atom is a literal
    /// character, a `\`-escaped punctuation character, a control escape
    /// (`\n` `\t` `\r` `\f` `\v` `\a` `\e`), `\xHH` below 0x80, one of
    /// `\d` `\w` `\s` `\h` and their negations, or a bracket class of
    /// those plus ranges (`a-z`), optionally negated. The `i` option folds
    /// ASCII case. Everything else — another quantifier, a group, an
    /// anchor, `.`, a POSIX or nested class, `&&`, `x` mode, a non-ASCII
    /// source — is `None`: this is a pure recognizer, never a guess.
    ///
    /// The set describes ASCII subjects only: `\w`, a negated class and a
    /// case-folded letter also match characters beyond ASCII, which
    /// [`ByteRun::find`] leaves to the engine.
    pub fn of(src: &[u8], option: u32) -> Option<ByteRun> {
        if src.is_empty() || !src.is_ascii() || option & ONIG_OPTION_EXTEND != 0 {
            return None;
        }
        let fold = option & ONIG_OPTION_IGNORECASE != 0;
        let mut set = [0u64; 4];
        let mut i = byte_class_atom(src, 0, &mut set, fold)?;
        let mut repeat = false;
        if i + 1 == src.len() && src[i] == b'+' {
            repeat = true;
            i += 1;
        }
        while i < src.len() {
            // Any other quantifier, or one on an alternative, would make
            // the pattern match something else than one byte or a run.
            if src[i] != b'|' || repeat {
                return None;
            }
            i += 1;
            if i == src.len() {
                // A trailing `|` is an empty alternative: zero-width.
                return None;
            }
            i = byte_class_atom(src, i, &mut set, fold)?;
        }
        if fold {
            fold_ascii_case(&mut set);
        }
        Some(ByteRun {
            set,
            repeat,
            literal: None,
        })
    }

    /// Let a one-byte class be searched with `memchr`; `whole_ascii` says
    /// that the encoding never uses a byte below 0x80 inside another
    /// character.
    pub(crate) fn with_encoding(mut self, whole_ascii: bool) -> Self {
        let members = self.set.iter().map(|w| w.count_ones()).sum::<u32>();
        if whole_ascii && members == 1 {
            self.literal = (0..0x80u8).find(|&b| self.has(b));
        }
        self
    }

    #[inline(always)]
    fn has(&self, b: u8) -> bool {
        byte_set_has(&self.set, b)
    }

    /// The match a `search` from `start` in `heystack` finds, read off
    /// the ASCII bytes from `start`: `Some(Some((begin, end)))` for a
    /// match, `Some(None)` for none, and `None` when a non-ASCII byte
    /// came first, or right after a run (which a character beyond ASCII
    /// could go on), so that only the engine can tell. `start` is a
    /// character boundary of an ASCII-compatible encoding: every byte
    /// below 0x80 read from there on, up to the first one that is not,
    /// is a character of its own.
    #[inline(never)]
    pub(crate) fn find(
        &self,
        heystack: &[u8],
        start: usize,
        search: Search,
    ) -> Option<Option<(usize, usize)>> {
        if let Some(lit) = self.literal {
            return self.find_literal(lit, heystack, start, search);
        }
        let begin = match search {
            Search::Forward { last } => {
                let mut i = start;
                loop {
                    let &b = match heystack.get(i) {
                        Some(b) => b,
                        None => return Some(None),
                    };
                    if b >= 0x80 {
                        return None;
                    }
                    if self.has(b) {
                        break;
                    }
                    i += 1;
                }
                if i > last {
                    return Some(None);
                }
                i
            }
            Search::At => match heystack.get(start) {
                Some(&b) if b >= 0x80 => return None,
                Some(&b) if self.has(b) => start,
                _ => return Some(None),
            },
            Search::Backward { .. } => return None,
        };
        let mut end = begin + 1;
        if self.repeat {
            while let Some(&b) = heystack.get(end) {
                if self.has(b) {
                    end += 1;
                } else if b >= 0x80 {
                    return None;
                } else {
                    break;
                }
            }
        }
        Some(Some((begin, end)))
    }

    /// [`ByteRun::find`] for a [`ByteRun::literal`]: the byte cannot be
    /// part of another character, so no byte read needs the engine.
    #[inline(never)]
    fn find_literal(
        &self,
        lit: u8,
        heystack: &[u8],
        start: usize,
        search: Search,
    ) -> Option<Option<(usize, usize)>> {
        let begin = match search {
            Search::Forward { last } => {
                let tail = heystack.get(start..)?;
                match find_byte(tail, lit) {
                    Some(i) if start + i <= last => start + i,
                    _ => return Some(None),
                }
            }
            Search::At => match heystack.get(start) {
                Some(&b) if b == lit => start,
                _ => return Some(None),
            },
            Search::Backward { .. } => return None,
        };
        let mut end = begin + 1;
        if self.repeat {
            while heystack.get(end) == Some(&lit) {
                end += 1;
            }
        }
        Some(Some((begin, end)))
    }
}

pub(crate) fn byte_set_has(set: &[u64; 4], b: u8) -> bool {
    set[(b >> 6) as usize] & (1u64 << (b & 63)) != 0
}

/// Add the other case of every ASCII letter in `set`.
fn fold_ascii_case(set: &mut [u64; 4]) {
    for c in b'a'..=b'z' {
        let u = c.to_ascii_uppercase();
        if byte_set_has(set, c) || byte_set_has(set, u) {
            byte_set_add(set, c);
            byte_set_add(set, u);
        }
    }
}

fn byte_set_add(set: &mut [u64; 4], b: u8) {
    set[(b >> 6) as usize] |= 1u64 << (b & 63);
}

/// One character-or-class item of a pattern, as [`ByteRun::of`]
/// understands it.
enum ByteClassItem {
    /// One byte.
    Byte(u8),
    /// A predefined class (`\d` and friends), already as a set.
    Set([u64; 4]),
}

/// Parse one top-level atom of `src` at `i` into `set`; the index past
/// it, or `None` for anything that is not a one-byte atom.
fn byte_class_atom(src: &[u8], i: usize, set: &mut [u64; 4], fold: bool) -> Option<usize> {
    match src[i] {
        b'[' => byte_class_bracket(src, i + 1, set, fold),
        // Groups, quantifiers, anchors, any-char, an empty alternative
        // or a stray `]`.
        b'(' | b')' | b'*' | b'+' | b'?' | b'{' | b'}' | b'^' | b'$' | b'.' | b'|' | b']' => None,
        _ => {
            let (item, next) = byte_class_char(src, i)?;
            match item {
                ByteClassItem::Byte(b) => byte_set_add(set, b),
                ByteClassItem::Set(s) => {
                    for (d, x) in set.iter_mut().zip(s) {
                        *d |= x;
                    }
                }
            }
            Some(next)
        }
    }
}

/// Parse a bracket class whose body starts at `i` (just past the `[`)
/// into `set`; the index past the closing `]`.
fn byte_class_bracket(src: &[u8], mut i: usize, set: &mut [u64; 4], fold: bool) -> Option<usize> {
    let negate = src.get(i) == Some(&b'^');
    if negate {
        i += 1;
    }
    let mut class = [0u64; 4];
    let mut any = false;
    loop {
        match *src.get(i)? {
            b']' if any => break,
            // An empty class, a nested or POSIX class, an intersection.
            b']' | b'[' => return None,
            b'&' if src.get(i + 1) == Some(&b'&') => return None,
            _ => {}
        }
        let (item, next) = byte_class_char(src, i)?;
        any = true;
        i = next;
        match item {
            ByteClassItem::Set(s) => {
                for (d, x) in class.iter_mut().zip(s) {
                    *d |= x;
                }
            }
            // `a-z`: a range, unless the `-` is the last character
            // before `]` (then it is a literal, added on the next turn).
            ByteClassItem::Byte(lo)
                if src.get(i) == Some(&b'-') && src.get(i + 1) != Some(&b']') =>
            {
                if lo == b'-' {
                    return None;
                }
                let (hi, next) = byte_class_char(src, i + 1)?;
                let ByteClassItem::Byte(hi) = hi else {
                    return None;
                };
                if lo > hi {
                    return None;
                }
                for b in lo..=hi {
                    byte_set_add(&mut class, b);
                }
                i = next;
            }
            ByteClassItem::Byte(b) => byte_set_add(&mut class, b),
        }
    }
    if fold {
        // Case folding applies to the members, before the negation:
        // `/[^a-z]/i` excludes `A`-`Z` too.
        fold_ascii_case(&mut class);
    }
    if negate {
        // Within ASCII: the callers only ever scan ASCII-only subjects.
        class[0] = !class[0];
        class[1] = !class[1];
        class[2] = 0;
        class[3] = 0;
    }
    for (d, x) in set.iter_mut().zip(class) {
        *d |= x;
    }
    Some(i + 1)
}

/// Parse one character (literal or escaped) or predefined class at
/// `i`; `None` for any escape the recognizer does not know.
fn byte_class_char(src: &[u8], i: usize) -> Option<(ByteClassItem, usize)> {
    let c = *src.get(i)?;
    if c != b'\\' {
        return Some((ByteClassItem::Byte(c), i + 1));
    }
    let e = *src.get(i + 1)?;
    let byte = |b: u8| Some((ByteClassItem::Byte(b), i + 2));
    let class = |members: &dyn Fn(u8) -> bool, negate: bool| {
        let mut s = [0u64; 4];
        for b in 0u8..128 {
            if members(b) != negate {
                byte_set_add(&mut s, b);
            }
        }
        Some((ByteClassItem::Set(s), i + 2))
    };
    match e {
        b'n' => byte(b'\n'),
        b't' => byte(b'\t'),
        b'r' => byte(b'\r'),
        b'f' => byte(0x0c),
        b'v' => byte(0x0b),
        b'a' => byte(0x07),
        b'e' => byte(0x1b),
        b'd' | b'D' => class(&|b| b.is_ascii_digit(), e == b'D'),
        b'w' | b'W' => class(&|b| b.is_ascii_alphanumeric() || b == b'_', e == b'W'),
        b's' | b'S' => class(
            &|b| matches!(b, b' ' | b'\t' | b'\n' | 0x0b | 0x0c | b'\r'),
            e == b'S',
        ),
        b'h' | b'H' => class(&|b| b.is_ascii_hexdigit(), e == b'H'),
        b'x' => {
            let hex = |k: usize| src.get(i + 2 + k).and_then(|d| (*d as char).to_digit(16));
            let d0 = hex(0)?;
            match hex(1) {
                Some(d1) => {
                    let v = d0 * 16 + d1;
                    (v < 0x80).then(|| (ByteClassItem::Byte(v as u8), i + 4))
                }
                None => Some((ByteClassItem::Byte(d0 as u8), i + 3)),
            }
        }
        // `\b` `\A` `\z` `\p{..}` `\k<..>` `\1` `\cX` `\u...` and the rest.
        _ if e.is_ascii_alphanumeric() => None,
        // An escaped punctuation character stands for itself.
        _ => byte(e),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{ONIG_OPTION_EXTEND, ONIG_OPTION_IGNORECASE};

    fn members(src: &str, option: u32) -> Option<Vec<u8>> {
        ByteRun::of(src.as_bytes(), option)
            .filter(|r| !r.repeat)
            .map(|r| (0u8..=255).filter(|b| byte_set_has(&r.set, *b)).collect())
    }

    #[test]
    fn accepts_single_byte_classes() {
        assert_eq!(members(">|<|&", 0), Some(b"&<>".to_vec()));
        assert_eq!(members("['&\\\"<>]", 0), Some(b"\"&'<>".to_vec()));
        assert_eq!(members("a", 0), Some(b"a".to_vec()));
        assert_eq!(members("\\.", 0), Some(b".".to_vec()));
        assert_eq!(members("[a-c]", 0), Some(b"abc".to_vec()));
        assert_eq!(members("[-a]", 0), Some(b"-a".to_vec()));
        assert_eq!(members("[a-]", 0), Some(b"-a".to_vec()));
        assert_eq!(members("[\\-a]", 0), Some(b"-a".to_vec()));
        assert_eq!(members("\\d", 0), Some(b"0123456789".to_vec()));
        assert_eq!(members("[\\s]", 0), Some(b"\t\n\x0b\x0c\r ".to_vec()));
        assert_eq!(members("\\x41|\\x2", 0), Some(b"\x02A".to_vec()));
        assert_eq!(members("a\\|b", 0), None);
        let uri = members("[^*\\-.0-9A-Z_a-z]", 0).unwrap();
        assert!(uri.contains(&b'/') && uri.contains(&b' ') && uri.contains(&0));
        assert!(!uri.contains(&b'-') && !uri.contains(&b'*') && !uri.contains(&b'Z'));
        assert!(!uri.contains(&0x80) && !uri.contains(&0xff));
        assert_eq!(
            members("[a-c]", ONIG_OPTION_IGNORECASE),
            Some(b"ABCabc".to_vec())
        );
        assert_eq!(members("\\D", 0).map(|v| v.len()), Some(128 - 10));
        // Case folding comes before the negation.
        let not_lower = members("[^a-z]", ONIG_OPTION_IGNORECASE).unwrap();
        assert!(!not_lower.contains(&b'K') && !not_lower.contains(&b'k'));
        assert!(not_lower.contains(&b',') && not_lower.contains(&b'0'));
        let not_a = members("[^a]|b", ONIG_OPTION_IGNORECASE).unwrap();
        assert!(!not_a.contains(&b'a') && !not_a.contains(&b'A') && not_a.contains(&b'B'));
    }

    #[test]
    fn rejects_anything_else() {
        for src in [
            "",
            "a+",
            "a*",
            "a?",
            "a{1}",
            "[ab]+",
            "ab",
            "a|bc",
            "(a)",
            "(?:a)",
            ".",
            "^a",
            "a$",
            "\\A",
            "\\ba",
            "\\1",
            "\\u0041",
            "\\p{Alpha}",
            "[[:alpha:]]",
            "[a[b]]",
            "[a&&b]",
            "[]",
            "[^]",
            "[z-a]",
            "a|",
            "|a",
            "[--a]",
            "\\x80",
            "\\cA",
            "é",
            "[é]",
            "\\M-a",
        ] {
            assert_eq!(members(src, 0), None, "{src:?}");
        }
        assert_eq!(members("a", ONIG_OPTION_EXTEND), None);
    }

    fn run_of(src: &str) -> Option<(Vec<u8>, bool)> {
        ByteRun::of(src.as_bytes(), 0).map(|r| {
            (
                (0u8..=255).filter(|b| byte_set_has(&r.set, *b)).collect(),
                r.repeat,
            )
        })
    }

    #[test]
    fn accepts_one_class_repeated() {
        assert_eq!(run_of("a+"), Some((b"a".to_vec(), true)));
        assert_eq!(run_of("\\d+"), Some((b"0123456789".to_vec(), true)));
        assert_eq!(run_of("[ab]+"), Some((b"ab".to_vec(), true)));
        assert_eq!(run_of("a"), Some((b"a".to_vec(), false)));
        for src in [
            "a+|b", "a|b+", "a+?", "a++", "a+*", "+", "a{1,}", "(a)+", "a+b",
        ] {
            assert_eq!(run_of(src), None, "{src:?}");
        }
    }

    #[test]
    fn find_reads_ascii_only() {
        let ws = ByteRun::of(b"\\s+", 0).unwrap();
        let fwd = Search::Forward { last: usize::MAX };
        assert_eq!(ws.find(b"ab  cd", 0, fwd), Some(Some((2, 4))));
        assert_eq!(ws.find(b"ab  cd", 4, fwd), Some(None));
        assert_eq!(
            ws.find(b"ab  cd", 0, Search::Forward { last: 1 }),
            Some(None)
        );
        assert_eq!(ws.find(b"ab  cd", 2, Search::At), Some(Some((2, 4))));
        assert_eq!(ws.find(b"ab  cd", 1, Search::At), Some(None));
        // A non-ASCII byte before the match, or right after the run.
        assert_eq!(ws.find("é a".as_bytes(), 0, fwd), None);
        assert_eq!(ws.find("a \u{3000}".as_bytes(), 0, fwd), None);
        assert_eq!(ws.find("a \u{3000}".as_bytes(), 0, Search::At), Some(None));
        assert_eq!(ws.find("\u{3000}".as_bytes(), 0, Search::At), None);
        assert_eq!(ws.find(b"a b", 0, Search::Backward { last: 0 }), None);
        // A single byte does not look past itself.
        let comma = ByteRun::of(b",", 0).unwrap();
        assert_eq!(
            comma.find("a,\u{e9}".as_bytes(), 0, fwd),
            Some(Some((1, 2)))
        );
    }

    #[test]
    fn literal_skips_with_memchr() {
        let fwd = Search::Forward { last: usize::MAX };
        // Only in an encoding that never puts ASCII inside a character.
        assert_eq!(
            ByteRun::of(b"\\n", 0).unwrap().with_encoding(false).literal,
            None
        );
        assert_eq!(
            ByteRun::of(b"[ab]", 0).unwrap().with_encoding(true).literal,
            None
        );
        assert_eq!(
            ByteRun::of(b"a", ONIG_OPTION_IGNORECASE)
                .unwrap()
                .with_encoding(true)
                .literal,
            None
        );
        let nl = ByteRun::of(b"\\n", 0).unwrap().with_encoding(true);
        assert_eq!(nl.literal, Some(b'\n'));
        let s = "\u{e9}t\u{e9}\n\u{3000}\n".as_bytes();
        assert_eq!(nl.find(s, 0, fwd), Some(Some((5, 6))));
        assert_eq!(nl.find(s, 6, fwd), Some(Some((9, 10))));
        assert_eq!(nl.find(s, 10, fwd), Some(None));
        assert_eq!(nl.find(s, 0, Search::Forward { last: 4 }), Some(None));
        assert_eq!(nl.find(s, 5, Search::At), Some(Some((5, 6))));
        assert_eq!(nl.find(s, 0, Search::At), Some(None));
        let sp = ByteRun::of(b" +", 0).unwrap().with_encoding(true);
        assert_eq!(
            sp.find("\u{e9}   \u{e9}".as_bytes(), 0, fwd),
            Some(Some((2, 5)))
        );
    }
}
