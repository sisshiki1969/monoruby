use super::*;
use smallvec::SmallVec;
use std::borrow::Cow;

/// Byte span of one capture group, `(start, end)`.
///
/// `NO_MATCH` (the all-ones span) marks a group that did not
/// participate in the match. Real spans never reach `u32::MAX`
/// because match subjects are limited to < 4 GiB (asserted at
/// construction).
type Span = (u32, u32);
const NO_MATCH: Span = (u32::MAX, u32::MAX);

#[inline]
fn encode_span(m: Option<(usize, usize)>) -> Span {
    match m {
        Some((start, end)) => (start as u32, end as u32),
        None => NO_MATCH,
    }
}

/// The spans of a match's region, sized once (a pattern with more
/// groups than the inline two would otherwise grow the vector as it
/// went).
fn encode_region(region: &naraku_regex::Region) -> SmallVec<[Span; 2]> {
    let raw = region.raw();
    let mut spans = SmallVec::with_capacity(raw.len() / 2);
    for pair in raw.chunks_exact(2) {
        spans.push(if pair[0] == usize::MAX {
            NO_MATCH
        } else {
            (pair[0] as u32, pair[1] as u32)
        });
    }
    spans
}

#[inline]
fn decode_span(span: Span) -> Option<(usize, usize)> {
    if span == NO_MATCH {
        None
    } else {
        Some((span.0 as usize, span.1 as usize))
    }
}

///
/// MatchData payload.
///
/// `$~` is materialized on every successful regexp match, so this
/// struct is sized to keep that as cheap as possible while fitting
/// RValue's 48-byte payload: 8 (regex) + 8 (`Value`) + 24 (SmallVec)
/// = 40. The inline capacity of 2 covers the most common match shapes
/// (whole match only, or one capture group) without a positions heap
/// allocation.
///
/// `heystack` is a *snapshot* String taken at match time — a shared
/// (copy-on-write) view when the subject's Value was known to the
/// matcher (see `Executor::resolve_haystack`), an owned copy
/// otherwise — so later mutation of the subject never changes this
/// MatchData (CRuby behaviour: `MatchData#string` is frozen). Its
/// content is guaranteed valid UTF-8: every constructor takes the
/// haystack as `&str`.
///
#[derive(Debug, Clone)]
#[repr(C)]
pub struct MatchDataInner {
    regex: Option<Regexp>,
    heystack: Value,
    /// The byte span of every group; once `char_cached`, followed by
    /// the character span of every group, in the same order.
    matches: SmallVec<[Span; 2]>,
    /// The match was found by a substring search — `String#sub` /
    /// `#gsub` / `#scan` with a String pattern — and nothing has asked
    /// for its Regexp yet: CRuby's `RMATCH(match)->regexp == Qnil`.
    /// `MatchData#regexp` builds the Regexp from the matched text on
    /// demand ([`set_regexp`](Self::set_regexp)), so `$~.regexp` reads
    /// the same as after the regex path without paying a compile on
    /// every match.
    substring: bool,
    /// The character spans of the groups have been worked out and
    /// appended to `matches` (CRuby's `update_char_offset`): a
    /// multibyte subject's `#begin` / `#end` / `#offset` count the
    /// characters once per MatchData, not once per call. A flag rather
    /// than a field of its own, so that the MatchData stays the size of
    /// an `RValue` payload.
    char_cached: bool,
    /// The block walk of a `gsub` made this MatchData for one of its
    /// matches and nothing has taken it as an object since — the block
    /// read no `$~` — so the walk writes its next match into it rather
    /// than allocating another: what CRuby does with a match object
    /// that is not `MATCH_BUSY`. Cleared wherever the object is handed
    /// to Ruby (`Executor::get_last_matchdata`).
    walk_owned: bool,
}

impl GC<RValue> for MatchDataInner {
    fn mark(&self, alloc: &mut Allocator<RValue>) {
        if let Some(re) = &self.regex {
            re.mark(alloc);
        }
        self.heystack.mark(alloc);
    }
}

impl MatchDataInner {
    /// Snapshot the haystack as a String `Value`. When `resolved` says
    /// `s` borrows from a known String Value's buffer (verified by
    /// pointer containment in `Executor::resolve_haystack`), the
    /// snapshot is a zero-copy shared substring (the subject becomes a
    /// CoW sharer); otherwise the bytes are copied, exactly as the old
    /// `Box<str>` field did.
    fn snapshot(s: &str, resolved: Option<(Value, usize)>) -> Value {
        match resolved {
            Some((val, offset)) => string_substring(val, offset, offset + s.len()),
            None => Value::string_from_str(s),
        }
    }

    /// Build directly from onigmo `Captures` without intermediate
    /// position vectors (hot path: `$~` save on every match).
    /// `resolved` (from `Executor::resolve_haystack`) enables the
    /// zero-copy haystack snapshot.
    pub fn from_captures_snap(
        captures: &Captures,
        heystack: &str,
        resolved: Option<(Value, usize)>,
    ) -> Self {
        assert!(
            heystack.len() < u32::MAX as usize,
            "match subject longer than 4GiB is not supported"
        );
        MatchDataInner {
            regex: None,
            heystack: Self::snapshot(heystack, resolved),
            matches: encode_region(captures.region()),
            substring: false,
            char_cached: false,
            walk_owned: false,
        }
    }

    /// As [`Self::from_captures_snap`], from the group spans already
    /// read out of an onigmo `Region` (`None` for a group that did not
    /// participate), for a scan that reuses one region across matches
    /// and builds `$~` once at the end, for the last match.
    pub fn from_spans(
        spans: &[Option<(usize, usize)>],
        heystack: &str,
        resolved: Option<(Value, usize)>,
    ) -> Self {
        assert!(
            heystack.len() < u32::MAX as usize,
            "match subject longer than 4GiB is not supported"
        );
        MatchDataInner {
            regex: None,
            heystack: Self::snapshot(heystack, resolved),
            matches: spans.iter().map(|m| encode_span(*m)).collect(),
            substring: false,
            char_cached: false,
            walk_owned: false,
        }
    }

    /// Build from a single byte range of `heystack` — the whole-match
    /// span of a String-pattern search (`String#sub` / `#gsub` with a
    /// String pattern set `$~` without running the regex engine). Like
    /// `from_captures_bytes`, `heystack` must be the exact String Value
    /// the search ran over; the snapshot is a CoW substring of it.
    pub fn from_byte_span(heystack: Value, start: usize, end: usize) -> Self {
        let len = heystack.as_rstring_inner().as_bytes().len();
        assert!(
            len < u32::MAX as usize,
            "match subject longer than 4GiB is not supported"
        );
        let mut matches = SmallVec::new();
        matches.push(encode_span(Some((start, end))));
        MatchDataInner {
            regex: None,
            heystack: string_substring(heystack, 0, len),
            matches,
            substring: true,
            char_cached: false,
            walk_owned: false,
        }
    }

    /// As `from_captures_bytes`, from group spans read out of a
    /// caller-owned onigmo `Region` over `heystack`'s raw bytes.
    pub fn from_spans_bytes(spans: &[Option<(usize, usize)>], heystack: Value) -> Self {
        let len = heystack.as_rstring_inner().as_bytes().len();
        assert!(
            len < u32::MAX as usize,
            "match subject longer than 4GiB is not supported"
        );
        MatchDataInner {
            regex: None,
            heystack: string_substring(heystack, 0, len),
            matches: spans.iter().map(|m| encode_span(*m)).collect(),
            substring: false,
            char_cached: false,
            walk_owned: false,
        }
    }

    /// `from_captures_snap` without a haystack Value (always copies).
    pub fn from_captures(captures: &Captures, heystack: &str) -> Self {
        Self::from_captures_snap(captures, heystack, None)
    }

    /// Build from a byte-oriented match (`Regex::captures_bytes`)
    /// against a non-UTF-8 subject. `heystack` must be the exact
    /// String Value the match ran over — its raw bytes are the
    /// coordinate system of the byte offsets in `captures`. The
    /// snapshot is a CoW substring of the whole subject, so the
    /// stored bytes and encoding are the subject's own (no lossy
    /// UTF-8 round-trip).
    pub fn from_captures_bytes(captures: &naraku_regex::CapturesBytes, heystack: Value) -> Self {
        let len = heystack.as_rstring_inner().as_bytes().len();
        assert!(
            len < u32::MAX as usize,
            "match subject longer than 4GiB is not supported"
        );
        MatchDataInner {
            regex: None,
            heystack: string_substring(heystack, 0, len),
            matches: encode_region(captures.region()),
            substring: false,
            char_cached: false,
            walk_owned: false,
        }
    }

    /// Builder helper: attach a `Regexp` to a freshly-constructed
    /// `MatchDataInner`. Used when reconstructing a `MatchData`
    /// from `Executor`'s special-variable stash so named-capture
    /// lookup (`md["name"]` / `md[:name]`) finds the regex's
    /// group table.
    pub fn with_regex(mut self, regex: Regexp) -> Self {
        self.regex = Some(regex);
        self
    }

    /// Builder helper: mark a freshly-constructed `MatchDataInner` as a
    /// substring-search match — one the regex engine found for an
    /// escaped String pattern (`"abc".sub("b") { }`), which CRuby finds
    /// with a plain search and records without a Regexp.
    pub fn as_substring_match(mut self) -> Self {
        self.substring = true;
        self
    }

    /// Whether the `gsub` walk that made this MatchData may still write
    /// its next match into it (see the field).
    #[inline]
    pub(crate) fn is_walk_owned(&self) -> bool {
        self.walk_owned
    }

    #[inline]
    pub(crate) fn set_walk_owned(&mut self, owned: bool) {
        self.walk_owned = owned;
    }

    /// Turn this MatchData into the one of another match over the same
    /// haystack by the same pattern: the registers in `region` replace
    /// its spans. Only for a [walk-owned](Self::is_walk_owned) one.
    pub(crate) fn reset_from_region(&mut self, region: &naraku_regex::Region) {
        debug_assert!(self.walk_owned);
        self.matches.clear();
        for pair in region.raw().chunks_exact(2) {
            self.matches.push(if pair[0] == usize::MAX {
                NO_MATCH
            } else {
                (pair[0] as u32, pair[1] as u32)
            });
        }
        self.char_cached = false;
    }

    /// As [`reset_from_region`](Self::reset_from_region), for a
    /// substring match: the whole-match span `start..end`.
    #[inline]
    pub(crate) fn reset_span(&mut self, start: usize, end: usize) {
        debug_assert!(self.walk_owned);
        // The character spans a `$~.begin(0)` in the block appended.
        self.matches.truncate(1);
        self.matches[0] = (start as u32, end as u32);
        self.char_cached = false;
    }

    /// The Regexp attached to this match: `None` for a
    /// [substring match](Self::is_substring_match), which has no group
    /// names to look up.
    pub fn regexp(&self) -> Option<Regexp> {
        self.regex
    }

    /// Attach the Regexp `MatchData#regexp` built for a substring match
    /// (CRuby's `match_regexp`): the next call answers the same object
    /// and the match stops being a
    /// [substring match](Self::is_substring_match) — which shows in
    /// `#inspect`.
    pub fn set_regexp(&mut self, regex: Regexp) {
        self.regex = Some(regex);
        self.substring = false;
    }

    /// A match found by a substring search (`String#sub` with a String
    /// pattern) whose Regexp nothing has asked for yet: CRuby's
    /// `RMATCH(match)->regexp == Qnil`.
    pub fn is_substring_match(&self) -> bool {
        self.regex.is_none() && self.substring
    }

    fn heystack_bytes(&self) -> &[u8] {
        self.heystack.as_rstring_inner().as_bytes()
    }

    pub fn string(&self) -> Cow<'_, str> {
        // &str-based constructors always store valid UTF-8 (borrowed
        // fast path); `from_captures_bytes` may store non-UTF-8
        // subject bytes, for which char-count consumers get a lossy
        // view. Byte-precise consumers should use `at()` /
        // `string_value()` instead.
        String::from_utf8_lossy(self.heystack_bytes())
    }

    /// The stored haystack snapshot as a String `Value`.
    ///
    /// This is the exact object `MatchData#string` returns: a single
    /// per-MatchData snapshot, so repeated calls hand back the *same*
    /// (frozen) String — matching CRuby, where `md.string.equal?(md.string)`.
    pub fn string_value(&self) -> Value {
        self.heystack
    }

    pub fn pos(&self, pos: usize) -> Option<(usize, usize)> {
        decode_span(self.matches[pos])
    }

    /// The span of group `pos` in characters, counted under the
    /// haystack's *declared encoding* (`MatchData#begin` / `#end` /
    /// `#offset`), or `None` for a group that took no part in the match.
    ///
    /// As CRuby's `update_char_offset`: the byte span itself when the
    /// haystack is single-byte-optimizable, and otherwise the character
    /// spans of all the groups, counted in one pass over the haystack
    /// the first time one is asked for and kept (#2535).
    pub fn char_pos(&mut self, pos: usize) -> Option<(usize, usize)> {
        let span = self.pos(pos)?;
        if self
            .heystack
            .as_rstring_inner()
            .is_single_byte_optimizable()
        {
            return Some(span);
        }
        if !self.char_cached {
            self.cache_char_spans();
        }
        decode_span(self.matches[self.len() + pos])
    }

    /// Append the character span of every group to `matches`.
    fn cache_char_spans(&mut self) {
        let heystack = self.heystack;
        let rs = heystack.as_rstring_inner();
        let n = self.matches.len();
        // Every byte offset a group starts or ends at, in order, and
        // the character offset of each, counted from the previous one.
        let mut offs: SmallVec<[u32; 8]> = self.matches[..n]
            .iter()
            .filter(|span| **span != NO_MATCH)
            .flat_map(|span| [span.0, span.1])
            .collect();
        offs.sort_unstable();
        offs.dedup();
        let bytes = rs.as_bytes();
        let mut chars: SmallVec<[u32; 8]> = SmallVec::with_capacity(offs.len());
        if matches!(rs.encoding(), crate::value::Encoding::Utf8(_)) && rs.is_valid_encoding() {
            let (mut prev, mut c) = (0, 0);
            for &off in &offs {
                let off = (off as usize).min(bytes.len());
                c += crate::value::rvalue::utf8_char_count(&bytes[prev..off]);
                chars.push(c as u32);
                prev = off;
            }
        } else {
            // The characters that start before each offset (a character
            // an offset falls inside counts).
            let mut it = rs.iter_char_bytes();
            let (mut consumed, mut c) = (0usize, 0u32);
            for &off in &offs {
                while consumed < off as usize {
                    match it.next() {
                        Some(ch) => {
                            consumed += ch.len();
                            c += 1;
                        }
                        None => break,
                    }
                }
                chars.push(c);
            }
        }
        let char_of = |b: u32| chars[offs.binary_search(&b).unwrap()];
        for i in 0..n {
            let span = self.matches[i];
            let char_span = if span == NO_MATCH {
                NO_MATCH
            } else {
                (char_of(span.0), char_of(span.1))
            };
            self.matches.push(char_span);
        }
        self.char_cached = true;
    }

    /// Matched bytes for capture `pos`. Slices the haystack on
    /// **byte** boundaries (always safe) — required for binary
    /// (`/n`) regexps whose onigmo byte offsets land mid-UTF-8 of
    /// the underlying Rust `String`. Returning `&str` here would
    /// panic in `core::str::slice_error_fail` on a non-char boundary
    /// (which is a `panic_nounwind` ⇒ process abort across the
    /// `#[monoruby_builtin]` extern "C" boundary).
    pub fn at(&self, pos: usize) -> Option<&[u8]> {
        self.pos(pos)
            .map(|(start, end)| &self.heystack_bytes()[start..end])
    }

    /// Matched capture `pos` as a String `Value` carrying the **source
    /// string's encoding** (CRuby: capture/pre/post strings inherit the
    /// subject's encoding). A zero-copy shared (CoW) substring of the
    /// haystack snapshot, sliced on byte boundaries (safe for binary
    /// regexps).
    pub fn at_value(&self, pos: usize) -> Option<Value> {
        self.pos(pos)
            .map(|(start, end)| string_substring(self.heystack, start, end))
    }

    /// `pre_match` as a String `Value` in the source string's encoding
    /// (the portion of the subject before the whole match; empty when
    /// there is no match position).
    pub fn pre_match_value(&self) -> Value {
        let start = self.pos(0).map(|(s, _)| s).unwrap_or(0);
        string_substring(self.heystack, 0, start)
    }

    /// `post_match` as a String `Value` in the source string's encoding
    /// (the portion of the subject after the whole match).
    pub fn post_match_value(&self) -> Value {
        let len = self.heystack_bytes().len();
        let end = self.pos(0).map(|(_, e)| e).unwrap_or(len);
        string_substring(self.heystack, end, len)
    }

    /// The number of groups, the whole match included.
    pub fn len(&self) -> usize {
        if self.char_cached {
            self.matches.len() / 2
        } else {
            self.matches.len()
        }
    }

    pub fn captures(&self) -> impl Iterator<Item = Option<&[u8]>> {
        self.matches[..self.len()]
            .iter()
            .map(|m| decode_span(*m).map(|(start, end)| &self.heystack_bytes()[start..end]))
    }

    /// Like [`captures`] but yields each group as a String `Value` in the
    /// source string's encoding (`None` for groups that did not match).
    pub fn captures_values(&self) -> impl Iterator<Item = Option<Value>> + '_ {
        (0..self.len()).map(move |i| self.at_value(i))
    }

    pub fn to_s(&self) -> String {
        String::from_utf8_lossy(self.at(0).unwrap()).into_owned()
    }

    pub fn inspect(&self) -> String {
        let mut s = format!(
            "#<MatchData \"{}\"",
            String::from_utf8_lossy(self.at(0).unwrap())
        );
        let names = self
            .regexp()
            .map(|r| r.capture_names().to_vec())
            .unwrap_or_default();
        for i in 1..self.len() {
            match names.get(i - 1) {
                Some(name) => s.push_str(&format!(" {}:", String::from_utf8_lossy(name))),
                None => s.push_str(&format!(" {i}:")),
            }
            if let Some(capture) = self.at(i) {
                s.push_str(&format!("\"{}\"", String::from_utf8_lossy(capture)));
            } else {
                s.push_str(&format!("nil"));
            }
        }
        s.push_str(">");
        s
    }
}

impl MatchDataInner {
    /// The bytes of the spans that are not in the cell.
    pub(super) fn memsize(&self) -> usize {
        if self.matches.spilled() {
            self.matches.capacity() * std::mem::size_of::<Span>()
        } else {
            0
        }
    }
}
