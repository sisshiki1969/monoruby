//! Character selectors: the sets `String#tr`, `#tr_s`, `#delete`,
//! `#squeeze`, `#count` and the `strip` family take.
//!
//! This is CRuby's own machinery (`string.c`), function for function,
//! because what a selector means is how that code reads it:
//!
//! - [`TrCursor`] is `struct tr` + `trnext`: one member of a set per
//!   call. A set is read *as far as it is asked for* and no further, so
//!   what is wrong with the rest of it (a descending range, bytes that
//!   are no character) is never met: `"aabb".tr("a", "xz-a")` is
//!   `"xxbb"`, because one source character takes one replacement
//!   (#2748).
//! - [`TrMap`] is the first half of `tr_trans` (the pairing of the two
//!   sets) and [`TrMap::walk`] its second half.
//! - [`SelectorTable`] is `tr_setup_table` + `tr_find`: the
//!   intersection of the sets of `delete` / `squeeze` / `count` /
//!   `strip`. [`selector_table`] is the loop every one of those methods
//!   runs over its arguments: convert one (`to_str`), check it against
//!   the receiver's encoding, read it, and only then turn to the next
//!   (#2751).
//!
//! Codepoints are `rb_enc_mbc_to_codepoint`'s: the Unicode scalar in a
//! Unicode encoding, the character's bytes packed big-endian in any
//! other. A range compares on that value.

use super::*;
use crate::value::{Encoding, PreciseLen};
use fxhash::{FxHashMap as HashMap, FxHashSet as HashSet};

/// `trnext`'s and `tr_trans`'s "no character".
const ERRC: u32 = u32::MAX;

/// Append `src`: a few bytes one at a time (SmallVec's slice append
/// costs as much as a dozen pushes), a longer run in one copy.
#[inline(always)]
fn put(out: &mut StringBuf, src: &[u8]) {
    if src.len() <= 8 {
        for &b in src {
            out.push(b);
        }
    } else {
        out.extend_from_slice(src);
    }
}

/// The refusal of bytes that are no character of `enc`
/// (`rb_enc_codepoint_len`, and the walks of `tr_trans`).
#[cold]
pub(super) fn invalid_byte_sequence(enc: Encoding) -> MonorubyErr {
    MonorubyErr::argumenterr(format!("invalid byte sequence in {}", enc.name()))
}

/// CRuby quotes the offending endpoints only when both are ASCII;
/// anything wider gets the bare message (`trnext`).
#[cold]
fn invalid_tr_range(lo: u32, hi: u32) -> MonorubyErr {
    if lo < 0x80 && hi < 0x80 {
        MonorubyErr::argumenterr(format!(
            "invalid range \"{}-{}\" in string transliteration",
            char::from(lo as u8),
            char::from(hi as u8)
        ))
    } else {
        MonorubyErr::argumenterr("invalid range in string transliteration")
    }
}

/// `rb_enc_check`: the encoding an operation on `a` and `b` works in,
/// or the Encoding::CompatibilityError naming the two.
fn enc_check(store: &Store, a: &RStringInner, b: &RStringInner) -> Result<Encoding> {
    match a.compatible_encoding(b) {
        Some(enc) => Ok(enc),
        None => Err(MonorubyErr::incompatible_encoding(
            store,
            a.encoding(),
            b.encoding(),
        )),
    }
}

/// `rb_enc_codepoint_len`: the character of `enc` at `bytes[pos]` as
/// (codepoint, width), or the ArgumentError for bytes that are none.
#[inline(always)]
pub(super) fn codepoint_at(enc: Encoding, bytes: &[u8], pos: usize) -> Result<(u32, usize)> {
    if let Encoding::Utf8(_) = enc {
        let b = bytes[pos];
        if b < 0x80 {
            return Ok((b as u32, 1));
        }
        return match utf8_at(b, &bytes[pos + 1..]) {
            Some(c) => Ok(c),
            None => Err(invalid_byte_sequence(enc)),
        };
    }
    codepoint_at_walked(enc, bytes, pos)
}

/// [`codepoint_at`] for the encodings that are not UTF-8.
fn codepoint_at_walked(enc: Encoding, bytes: &[u8], pos: usize) -> Result<(u32, usize)> {
    match crate::value::precise_mbclen(enc, bytes, pos) {
        PreciseLen::Char(n) => {
            let ch = &bytes[pos..pos + n];
            let cp = crate::value::enc_codepoint(enc, ch)
                .unwrap_or_else(|| ch.iter().fold(0u32, |acc, b| (acc << 8) | u32::from(*b)));
            Ok((cp, n))
        }
        _ => Err(invalid_byte_sequence(enc)),
    }
}

/// The UTF-8 character that starts with the byte `b0` (not ASCII) and
/// goes on in `rest`, as (scalar, width): `None` for what is no
/// well-formed character (a stray or missing continuation byte, an
/// overlong form, a surrogate, a value past U+10FFFF).
#[inline(always)]
fn utf8_at(b0: u8, rest: &[u8]) -> Option<(u32, usize)> {
    #[inline(always)]
    fn cont(rest: &[u8], i: usize) -> Option<u32> {
        let b = *rest.get(i)?;
        (b & 0xC0 == 0x80).then_some(u32::from(b & 0x3F))
    }
    match b0 {
        0xC2..=0xDF => Some(((u32::from(b0 & 0x1F) << 6) | cont(rest, 0)?, 2)),
        0xE0..=0xEF => {
            let c = (u32::from(b0 & 0x0F) << 12) | (cont(rest, 0)? << 6) | cont(rest, 1)?;
            (c >= 0x800 && !(0xD800..0xE000).contains(&c)).then_some((c, 3))
        }
        0xF0..=0xF4 => {
            let c = (u32::from(b0 & 0x07) << 18)
                | (cont(rest, 0)? << 12)
                | (cont(rest, 1)? << 6)
                | cont(rest, 2)?;
            (0x10000..=0x10FFFF).contains(&c).then_some((c, 4))
        }
        _ => None,
    }
}

/// [`codepoint_at`] in a walk over a receiver: an ASCII byte of an
/// ASCII-compatible encoding (`ascompat`) is its own character.
#[inline(always)]
fn char_at(enc: Encoding, ascompat: bool, bytes: &[u8], pos: usize) -> Result<(u32, usize)> {
    let b = bytes[pos];
    if ascompat && b < 0x80 {
        return Ok((b as u32, 1));
    }
    codepoint_at(enc, bytes, pos)
}

/// `ONIGENC_CODE_TO_MBCLEN(enc, code) > 0`: whether a range of a set
/// counts `code` as one of its members. This is each encoding's own
/// rough test, not "is a character": UTF-8 counts the surrogates, and
/// Shift_JIS looks at the trail byte only — which is what makes
/// `"ぁ-ん"` and `"ァ-ン"` pair up there, the katakana row having a
/// hole at `0x837F` that the hiragana row has not.
#[derive(Clone, Copy, PartialEq, Eq)]
enum CodeRule {
    /// Every code: the Unicode encodings, the single-byte ones, and
    /// the double- and four-byte sets (whose test is on the size of
    /// the number alone).
    All,
    EucJp,
    Sjis,
    /// Emacs-Mule and the stateless ISO-2022-JP pair built on it.
    Mule,
}

impl CodeRule {
    fn of(enc: Encoding) -> Self {
        match enc {
            Encoding::EucJp(_) => Self::EucJp,
            Encoding::Sjis(_) => Self::Sjis,
            Encoding::NamedByte(i)
                if matches!(
                    crate::value::rvalue::named_byte_const_name(i),
                    "Emacs_Mule"
                        | "EMACS_MULE"
                        | "STATELESS_ISO_2022_JP"
                        | "STATELESS_ISO_2022_JP_KDDI"
                ) =>
            {
                Self::Mule
            }
            _ => Self::All,
        }
    }

    fn has(self, code: u32) -> bool {
        match self {
            Self::All => true,
            Self::EucJp => {
                code < 0x80
                    || (code <= 0x00ff_ffff
                        && ((code & 0xff80_8080) == 0x0080_8080 || (code & 0xffff_8080) == 0x8080))
            }
            Self::Sjis => {
                if code < 0x100 {
                    // Not a lead byte.
                    !matches!(code, 0x81..=0x9f | 0xe0..=0xfc)
                } else if code <= 0xffff {
                    matches!(code & 0xff, 0x40..=0x7e | 0x80..=0xfc)
                } else {
                    false
                }
            }
            Self::Mule => {
                code < 0x80
                    || (code & 0xff00_0000) >= 0x8000_0000
                    || (code & 0x00ff_0000) >= 0x0080_0000
                    || (code & 0xff00) >= 0x8000
            }
        }
    }
}

/// `rb_enc_mbcput`: the bytes of the character numbered `cp`, the
/// inverse of [`codepoint_at`] — a scalar's encoded form in a Unicode
/// encoding (UTF-16 / UTF-32 code units and CESU-8's surrogate pairs
/// included, #1986), and for any other encoding the packed value with
/// its leading zero bytes dropped.
fn cp_to_bytes(enc: Encoding, cp: u32) -> SmallVec<[u8; 4]> {
    let mut out: SmallVec<[u8; 4]> = SmallVec::new();
    if (matches!(enc, Encoding::Utf8(_))
        || enc.unit_width() > 1
        || enc == Encoding::NamedByte(crate::value::CESU_8))
        && let Ok(bytes) = crate::value::enc_mbcput(enc, cp)
    {
        out.extend_from_slice(&bytes);
        return out;
    }
    if cp <= 0xff {
        out.push(cp as u8);
        return out;
    }
    let mut started = false;
    for shift in [24u32, 16, 8, 0] {
        let b = ((cp >> shift) & 0xff) as u8;
        started |= b != 0;
        if started {
            out.push(b);
        }
    }
    out
}

/// `rb_enc_codelen(cp, enc) == 1`.
fn is_one_byte(enc: Encoding, cp: u32) -> bool {
    if enc.is_ascii_compatible() && cp < 0x80 {
        return true;
    }
    enc.is_byte_indexed() || cp_to_bytes(enc, cp).len() == 1
}

///
/// CRuby's `struct tr`: the place in a set, and the range it is in the
/// middle of.
///
pub(super) struct TrCursor<'a> {
    set: &'a [u8],
    pos: usize,
    /// The encoding the set is read in: the one negotiated with the
    /// receiver, which is not always the set's own.
    enc: Encoding,
    /// `enc` is ASCII-compatible: an ASCII byte is its own character.
    ascompat: bool,
    /// Which codes a range of the set counts.
    rule: CodeRule,
    /// Inside a range (`gen`): `now` is its last member handed out and
    /// `max` its end.
    in_range: bool,
    now: u32,
    max: u32,
}

impl<'a> TrCursor<'a> {
    fn new(set: &'a [u8], enc: Encoding) -> Self {
        Self {
            set,
            pos: 0,
            enc,
            ascompat: enc.is_ascii_compatible(),
            rule: CodeRule::of(enc),
            in_range: false,
            now: 0,
            max: 0,
        }
    }

    /// `rb_enc_ascget`: the ASCII character at the cursor and its
    /// width, `None` when there is none there (the end of the set, a
    /// wider character, bytes that are no character).
    #[inline(always)]
    fn ascget(&self) -> Option<(u8, usize)> {
        let b = *self.set.get(self.pos)?;
        if self.ascompat {
            return (b < 0x80).then_some((b, 1));
        }
        match codepoint_at(self.enc, self.set, self.pos) {
            Ok((cp, n)) if cp < 0x80 => Some((cp as u8, n)),
            _ => None,
        }
    }

    /// The character at the cursor, which is not at the end.
    #[inline(always)]
    fn read(&self) -> Result<(u32, usize)> {
        char_at(self.enc, self.ascompat, self.set, self.pos)
    }

    /// Whether the cursor is on the ASCII character `ch` with something
    /// after it; its width if so.
    #[inline(always)]
    fn at_ascii_before_more(&self, ch: u8) -> Option<usize> {
        match self.ascget() {
            Some((c, n)) if c == ch && self.pos + n < self.set.len() => Some(n),
            _ => None,
        }
    }

    /// `trnext`: the next member of the set, `None` at its end.
    ///
    /// A backslash takes the character after it literally. `a-b` is a
    /// range, whose end is read as it stands — no backslash applies to
    /// it, so `"a-\\z"` is the range from `a` to the backslash (a
    /// descending one, refused) and not the one to `z`. A `-` with
    /// nothing after it is a member like any other.
    #[inline(always)]
    fn next(&mut self) -> Result<Option<u32>> {
        // The two cases almost every set is made of, without the
        // call: an ASCII character that starts no range, and the next
        // member of a range that passes over nothing.
        if self.in_range {
            if self.rule == CodeRule::All {
                self.now += 1;
                if self.now >= self.max {
                    self.in_range = false;
                }
                return Ok(Some(self.now));
            }
        } else if self.ascompat {
            let Some(&b) = self.set.get(self.pos) else {
                return Ok(None);
            };
            if b < 0x80 && b != b'\\' && self.set.get(self.pos + 1) != Some(&b'-') {
                self.pos += 1;
                self.now = u32::from(b);
                return Ok(Some(self.now));
            }
        }
        self.next_member()
    }

    fn next_member(&mut self) -> Result<Option<u32>> {
        loop {
            if !self.in_range {
                if self.pos == self.set.len() {
                    return Ok(None);
                }
                if let Some(n) = self.at_ascii_before_more(b'\\') {
                    self.pos += n;
                }
                let (now, n) = self.read()?;
                self.now = now;
                self.pos += n;
                if let Some(n) = self.at_ascii_before_more(b'-') {
                    self.pos += n;
                    let (end, n) = self.read()?;
                    self.pos += n;
                    if self.now > end {
                        return Err(invalid_tr_range(self.now, end));
                    }
                    if self.now < end {
                        self.in_range = true;
                        self.max = end;
                    }
                }
                return Ok(Some(self.now));
            }
            // The next member of the range: what is no codepoint of
            // the encoding is passed over.
            let mut ended = false;
            loop {
                self.now += 1;
                if self.rule.has(self.now) {
                    break;
                }
                if self.now == self.max {
                    ended = true;
                    break;
                }
            }
            if ended {
                self.in_range = false;
                continue;
            }
            if self.now >= self.max {
                self.in_range = false;
                return Ok(Some(self.max));
            }
            return Ok(Some(self.now));
        }
    }
}

///
/// The pairing of the two sets of `tr` / `tr_s`: the first half of
/// CRuby's `tr_trans`.
///
pub(super) struct TrMap {
    /// What each codepoint below 256 becomes; [`ERRC`] for one that
    /// stays.
    trans: [u32; 256],
    /// The same for the wider codepoints the source set names. With a
    /// negated source set (`negated`) the keys are the set's wide
    /// members and the values mean nothing.
    wide: Option<HashMap<u32, u32>>,
    negated: bool,
    /// The last character of the replacement set: what a negated set
    /// turns everything outside itself into.
    last: u32,
    /// `e1`: the encoding the receiver is walked in.
    recv_enc: Encoding,
    /// The encoding of the result once a character was translated.
    enc: Encoding,
    /// A replacement that is wider than a byte: the receiver cannot be
    /// translated a byte at a time.
    wide_repl: bool,
}

impl TrMap {
    ///
    /// The encodings of a `tr` on a receiver that is not empty, as
    /// (the one the receiver is walked in, the one of a translated
    /// result): `rb_enc_check` of the receiver with each set, then of
    /// the sets with each other when those two answers differ.
    ///
    /// [`Self::read`] then reads the source set to its end, and the
    /// replacement set one character for each source character and no
    /// further — except under a negated source set, which wants its
    /// *last* character and so reads all of it.
    ///
    #[inline(always)]
    pub(super) fn encodings(
        store: &Store,
        recv: &RStringInner,
        src: &RStringInner,
        repl: &RStringInner,
    ) -> Result<(Encoding, Encoding)> {
        let e1 = enc_check(store, recv, src)?;
        let e2 = enc_check(store, recv, repl)?;
        let enc = if e1 == e2 {
            e1
        } else {
            enc_check(store, src, repl)?
        };
        Ok((e1, enc))
    }

    /// A map that translates nothing, for the encodings
    /// [`Self::encodings`] answered. The table is a kilobyte: it is
    /// laid out in the caller's frame and [`Self::read`] fills it
    /// there.
    #[inline(always)]
    pub(super) fn blank((recv_enc, enc): (Encoding, Encoding)) -> Self {
        Self {
            trans: [ERRC; 256],
            wide: None,
            negated: false,
            last: 0,
            recv_enc,
            enc,
            wide_repl: false,
        }
    }

    /// Read the two sets into a [blank](Self::blank) map.
    pub(super) fn read(&mut self, src: &[u8], repl: &[u8]) -> Result<()> {
        let enc = self.enc;
        let mut s = TrCursor::new(src, enc);
        let mut r = TrCursor::new(repl, enc);
        if src.len() > 1
            && let Some(n) = s.at_ascii_before_more(b'^')
        {
            self.negated = true;
            s.pos += n;
        }
        if self.negated {
            let mut members: SmallVec<[u8; 64]> = SmallVec::new();
            while let Some(c) = s.next()? {
                if c < 256 {
                    members.push(c as u8);
                } else {
                    self.wide.get_or_insert_with(HashMap::default).insert(c, 0);
                }
            }
            while r.next()?.is_some() {}
            let last = r.now;
            self.last = last;
            self.trans = [last; 256];
            for m in members {
                self.trans[m as usize] = ERRC;
            }
            // CRuby keeps its byte walk here whatever `last` is, and
            // writes the low byte of a wide one into the receiver
            // (`"abc".tr("^a", "é")` is `"a\xE9\xE9"` with a stale code
            // range). Not followed: the character is written.
            self.wide_repl = !is_one_byte(enc, last);
        } else {
            while let Some(c) = s.next()? {
                let r = match r.next()? {
                    Some(r) => r,
                    None => r.now,
                };
                if c < 256 {
                    self.trans[c as usize] = r;
                    if r >= 0x80 && !is_one_byte(enc, r) {
                        self.wide_repl = true;
                    }
                } else {
                    self.wide.get_or_insert_with(HashMap::default).insert(c, r);
                }
            }
        }
        Ok(())
    }

    /// What `c` of the receiver becomes ([`ERRC`]: it stays). `squeeze`
    /// is `tr_s`, whose walk consults no negated set for a codepoint
    /// past the table unless the set put a wide member of its own
    /// there: `"あa".tr("^a", "z")` replaces the あ and `#tr_s` does
    /// not.
    #[inline(always)]
    fn translate(&self, c: u32, squeeze: bool) -> u32 {
        if c < 256 {
            return self.trans[c as usize];
        }
        match &self.wide {
            Some(wide) => match wide.get(&c) {
                None if self.negated => self.last,
                None => ERRC,
                Some(_) if self.negated => ERRC,
                Some(r) => *r,
            },
            None if self.negated && !squeeze => self.last,
            None => ERRC,
        }
    }

    ///
    /// The second half of `tr_trans`: the receiver translated, or
    /// `None` when no character of it was (the receiver is then left as
    /// it is, encoding included).
    ///
    /// A receiver that is broken in its own encoding is refused where
    /// the walk decodes it: by `#tr_s` always, by `#tr` unless the
    /// receiver can be translated a byte at a time.
    ///
    pub(super) fn walk(&self, recv: &RStringInner, squeeze: bool) -> Result<Option<RStringInner>> {
        let bytes = recv.as_bytes();
        let mut modify = false;
        let (e1, enc) = (self.recv_enc, self.enc);
        let ascompat = e1.is_ascii_compatible();
        let ascompat_out = enc.is_ascii_compatible();
        // What a 7-bit receiver becomes is 7-bit until a character
        // outside ASCII is written into it.
        let mut seven_bit = ascompat_out && recv.is_ascii_only();
        let singlebyte = recv.is_single_byte_optimizable() && !self.wide_repl;
        if !squeeze && (enc.is_byte_indexed() || (singlebyte && self.wide.is_none())) {
            let mut out: StringBuf = SmallVec::from_slice(bytes);
            for b in out.iter_mut() {
                let c = self.trans[*b as usize];
                if c != ERRC {
                    *b = c as u8;
                    modify = true;
                    seven_bit &= c < 0x80;
                }
            }
            return Ok(modify.then(|| self.result(out, seven_bit)));
        }
        let mut save = ERRC;
        if squeeze && singlebyte && self.wide.is_none() && enc == e1 && seven_bit {
            // `tr_s` on a 7-bit receiver whose characters stay bytes:
            // the walk below a byte at a time.
            let mut out: StringBuf = SmallVec::from_elem(0, bytes.len());
            let mut len = 0;
            for &b in bytes {
                let c = self.trans[b as usize];
                if c != ERRC {
                    modify = true;
                    if save == c {
                        continue;
                    }
                    save = c;
                    seven_bit &= c < 0x80;
                    out[len] = c as u8;
                } else {
                    save = ERRC;
                    out[len] = b;
                }
                len += 1;
            }
            out.truncate(len);
            return Ok(modify.then(|| self.result(out, seven_bit)));
        }
        let utf8_out = matches!(enc, Encoding::Utf8(_));
        let mut out: StringBuf = SmallVec::with_capacity(bytes.len());
        let mut pos = 0;
        // `bytes[kept..pos]` are characters that stay and are not
        // copied yet.
        let mut kept = 0;
        while pos < bytes.len() {
            let (c0, clen) = char_at(e1, ascompat, bytes, pos)?;
            let start = pos;
            pos += clen;
            let c = self.translate(c0, squeeze);
            if c != ERRC {
                modify = true;
                put(&mut out, &bytes[kept..start]);
                kept = pos;
                if squeeze {
                    if save == c {
                        continue;
                    }
                    save = c;
                }
                if c < 0x80 && ascompat_out {
                    out.push(c as u8);
                    continue;
                }
                seven_bit = false;
                if utf8_out && let Some(ch) = char::from_u32(c) {
                    put(&mut out, ch.encode_utf8(&mut [0; 4]).as_bytes());
                } else {
                    put(&mut out, &cp_to_bytes(enc, c));
                }
                continue;
            }
            save = ERRC;
            if enc == e1 {
                continue;
            }
            // The receiver is 7-bit here and the sets moved the
            // encoding: the character is written again in the new one,
            // as the same byte. `tr_s` then compares it with the bytes
            // *after* it in the receiver (its source pointer is already
            // advanced; past the end is the terminator) and takes a
            // difference for a change, so such a `tr_s` answers in the
            // new encoding though it translated nothing.
            kept = pos;
            let written = cp_to_bytes(enc, c0);
            if squeeze {
                let differs = written
                    .iter()
                    .enumerate()
                    .any(|(i, b)| bytes.get(pos + i).copied().unwrap_or(0) != *b);
                modify |= differs;
            }
            seven_bit &= written.is_ascii();
            put(&mut out, &written);
        }
        put(&mut out, &bytes[kept..]);
        Ok(modify.then(|| self.result(out, seven_bit)))
    }

    /// The String of a walk's bytes: in the negotiated encoding, its
    /// code range known without a scan when the walk kept it 7-bit.
    #[inline(always)]
    fn result(&self, out: StringBuf, seven_bit: bool) -> RStringInner {
        if seven_bit {
            RStringInner::from_ascii_bytes(out, self.enc)
        } else {
            let cr = self.enc.classify(&out);
            RStringInner::from_buf_cr(out, self.enc, cr)
        }
    }
}

///
/// The intersection of the sets of `delete` / `squeeze` / `count` /
/// `strip`: CRuby's `tr_setup_table` (one call of [`Self::add`] per
/// set) and `tr_find` ([`Self::contains`]).
///
pub(super) struct SelectorTable {
    /// Membership of each codepoint below 256.
    table: [bool; 256],
    /// `stable[TR_TABLE_MAX]`: whether a codepoint past the table that
    /// neither `del` nor `nodel` settles is a member — every set so far
    /// was negated.
    rest: bool,
    /// The wide members the sets that are not negated agree on.
    del: Option<HashSet<u32>>,
    /// The wide characters some negated set excludes.
    nodel: Option<HashSet<u32>>,
    /// Every set so far was `single_byte_optimizable`.
    pub(super) single_byte_sets: bool,
    first: bool,
}

impl SelectorTable {
    pub(super) fn new() -> Self {
        Self {
            table: [true; 256],
            rest: false,
            del: None,
            nodel: None,
            single_byte_sets: true,
            first: true,
        }
    }

    /// `tr_setup_table`: narrow the table to the members of `set`, read
    /// in `enc`.
    pub(super) fn add(&mut self, set: &[u8], enc: Encoding) -> Result<()> {
        let mut cur = TrCursor::new(set, enc);
        let mut negated = false;
        // CRuby asks only for more than one *byte* here, so a set that
        // is the one character `^` of UTF-16 negates the empty set and
        // matches everything. Not followed: as in `tr`, and as in
        // UTF-8, a `^` with nothing after it is a member.
        if set.len() > 1
            && let Some(n) = cur.at_ascii_before_more(b'^')
        {
            negated = true;
            cur.pos += n;
        }
        let first = std::mem::replace(&mut self.first, false);
        if first {
            self.rest = negated;
        } else if self.rest && !negated {
            self.rest = false;
        }
        // The first set is the table; a later one narrows it.
        let mut later = [negated; 256];
        let buf = if first {
            self.table = [negated; 256];
            &mut self.table
        } else {
            &mut later
        };
        // The wide members of this set go to a table only when one can
        // still matter: for the first set, when earlier sets left wide
        // members, or while everything past the table is a member.
        let mut tabled = false;
        let mut earlier_del: Option<HashSet<u32>> = None;
        while let Some(c) = cur.next()? {
            if c < 256 {
                buf[c as usize] = !negated;
                continue;
            }
            if !tabled && (first || self.del.is_some() || self.rest) {
                tabled = true;
                if negated {
                    self.nodel.get_or_insert_with(HashSet::default);
                } else {
                    earlier_del = self.del.replace(HashSet::default());
                }
            }
            if !tabled {
                continue;
            }
            if negated {
                // The union of what the negated sets exclude.
                self.nodel.as_mut().unwrap().insert(c);
            } else if earlier_del.as_ref().is_none_or(|p| p.contains(&c)) {
                // The intersection of what the other sets include.
                self.del.as_mut().unwrap().insert(c);
            }
        }
        if !first {
            for (t, b) in self.table.iter_mut().zip(later) {
                *t &= b;
            }
        }
        if !tabled && !negated {
            self.del = None;
        }
        Ok(())
    }

    /// `tr_find`.
    #[inline(always)]
    pub(super) fn contains(&self, c: u32) -> bool {
        if c < 256 {
            return self.table[c as usize];
        }
        self.contains_wide(c)
    }

    fn contains_wide(&self, c: u32) -> bool {
        match (&self.del, &self.nodel) {
            (Some(del), nodel) => {
                if del.contains(&c) && nodel.as_ref().is_none_or(|n| !n.contains(&c)) {
                    return true;
                }
            }
            (None, Some(nodel)) => {
                if nodel.contains(&c) {
                    return false;
                }
            }
            (None, None) => {}
        }
        self.rest
    }

    /// `delete`'s walk (`rb_str_delete_bang`): the receiver without the
    /// members. Every character outside ASCII is decoded, so a receiver
    /// that is broken in its own encoding is refused.
    ///
    /// Answers the bytes and whether a character outside ASCII is
    /// among them.
    pub(super) fn delete(&self, recv: &RStringInner) -> Result<(StringBuf, bool)> {
        let bytes = recv.as_bytes();
        let enc = recv.encoding();
        let ascompat = enc.is_ascii_compatible();
        let mut out: StringBuf = SmallVec::with_capacity(bytes.len());
        let mut pos = 0;
        // `bytes[kept..pos]` are characters that stay and are not
        // copied yet.
        let mut kept = 0;
        let mut wide_left = false;
        while pos < bytes.len() {
            let b = bytes[pos];
            let (member, clen) = if ascompat && b < 0x80 {
                (self.table[b as usize], 1)
            } else {
                let (c, clen) = codepoint_at(enc, bytes, pos)?;
                let member = self.contains(c);
                wide_left |= !member;
                (member, clen)
            };
            if member {
                put(&mut out, &bytes[kept..pos]);
                kept = pos + clen;
            }
            pos += clen;
        }
        put(&mut out, &bytes[kept..]);
        Ok((out, wide_left))
    }

    /// `count`'s walk (`rb_str_count`).
    pub(super) fn count(&self, recv: &RStringInner) -> Result<usize> {
        let bytes = recv.as_bytes();
        let enc = recv.encoding();
        let ascompat = enc.is_ascii_compatible();
        let mut n = 0;
        let mut pos = 0;
        while pos < bytes.len() {
            let b = bytes[pos];
            if ascompat && b < 0x80 {
                n += self.table[b as usize] as usize;
                pos += 1;
                continue;
            }
            let (c, clen) = codepoint_at(enc, bytes, pos)?;
            n += self.contains(c) as usize;
            pos += clen;
        }
        Ok(n)
    }

    /// `lstrip_offset_table`: the width of the leading run of members.
    /// The first character that is kept is decoded too, so one that is
    /// no character is refused.
    pub(super) fn leading(&self, recv: &RStringInner) -> Result<usize> {
        let bytes = recv.as_bytes();
        let enc = recv.encoding();
        let ascompat = enc.is_ascii_compatible();
        let mut pos = 0;
        while pos < bytes.len() {
            let (c, n) = char_at(enc, ascompat, bytes, pos)?;
            if !self.contains(c) {
                break;
            }
            pos += n;
        }
        Ok(pos)
    }

    /// `rstrip_offset_table` over a receiver that is valid in its
    /// encoding: where the trailing run of members starts, looking no
    /// further back than `from` (a character boundary).
    pub(super) fn trailing(&self, recv: &RStringInner, from: usize) -> usize {
        let bytes = recv.as_bytes();
        let enc = recv.encoding();
        let mut end = bytes.len();
        if recv.is_single_byte_optimizable() {
            while end > from && self.table[bytes[end - 1] as usize] {
                end -= 1;
            }
            return end;
        }
        // Forwards, since not every encoding can be read backwards:
        // the start of the last run of members is what is asked for.
        let ascompat = enc.is_ascii_compatible();
        let mut pos = from;
        let mut run: Option<usize> = None;
        while pos < bytes.len() {
            let Ok((c, n)) = char_at(enc, ascompat, bytes, pos) else {
                // Not reached for a valid receiver.
                run = None;
                pos += 1;
                continue;
            };
            if self.contains(c) {
                run.get_or_insert(pos);
            } else {
                run = None;
            }
            pos += n;
        }
        if let Some(run) = run {
            end = run;
        }
        end
    }
}

///
/// `squeeze`'s walk (`rb_str_squeeze_bang`): runs of one character cut
/// to one, for the members of `table` — every character when there is
/// no table (`squeeze` without arguments).
///
/// A receiver and sets that are all `single_byte_optimizable` are
/// walked by bytes, which refuses nothing; any other walk decodes the
/// characters outside ASCII and refuses a broken receiver.
///
pub(super) fn squeeze_walk(
    recv: &RStringInner,
    table: Option<&SelectorTable>,
) -> Result<StringBuf> {
    let bytes = recv.as_bytes();
    let enc = recv.encoding();
    let mut save = ERRC;
    if recv.is_single_byte_optimizable() && table.is_none_or(|t| t.single_byte_sets) {
        let mut out: StringBuf = SmallVec::from_elem(0, bytes.len());
        let mut len = 0;
        for &b in bytes {
            let c = b as u32;
            if c != save || table.is_some_and(|t| !t.table[b as usize]) {
                out[len] = b;
                len += 1;
                save = c;
            }
        }
        out.truncate(len);
        return Ok(out);
    }
    let ascompat = enc.is_ascii_compatible();
    let mut out: StringBuf = SmallVec::with_capacity(bytes.len());
    let mut pos = 0;
    // `bytes[kept..pos]` are characters that stay and are not copied
    // yet.
    let mut kept = 0;
    while pos < bytes.len() {
        let (c, clen) = char_at(enc, ascompat, bytes, pos)?;
        if c != save || table.is_some_and(|t| !t.contains(c)) {
            save = c;
        } else {
            put(&mut out, &bytes[kept..pos]);
            kept = pos + clen;
        }
        pos += clen;
    }
    put(&mut out, &bytes[kept..]);
    Ok(out)
}

///
/// The loop `delete` / `squeeze` / `count` / `strip` run over their
/// sets (`tr_setup_table_multi`): each one is converted (`to_str`),
/// checked against the receiver's encoding and read before the next is
/// looked at, so of two bad arguments the first is the one reported —
/// `"あ".delete("z-a", euc)` is the invalid range and
/// `"あ".delete(1, euc)` the TypeError (#2751).
///
/// A set is read in the encoding `rb_enc_check` answers for it and the
/// receiver: its own when it has characters outside ASCII and the
/// receiver has none, and for any set against an empty receiver.
///
/// The receiver is asked for again at every set: a `to_str` may have
/// changed it.
///
pub(super) fn selector_table(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    args: &[Value],
) -> Result<SelectorTable> {
    let mut table = SelectorTable::new();
    for arg in args.iter() {
        let set_val = arg.coerce_to_rstring(vm, globals)?.as_val();
        let set = set_val.as_rstring_inner();
        let enc = enc_check(&globals.store, self_val.as_rstring_inner(), set)?;
        table.single_byte_sets &= set.is_single_byte_optimizable();
        table.add(set.as_bytes(), enc)?;
    }
    Ok(table)
}
