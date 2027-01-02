use super::*;
use transcode::carrier::{
    CarrierPair, SjisCarrier, Utf8Carrier, carrier_base, carrier_pair, carrier_route,
    carrier_utf8_form, carrier_vendor, sjis_carrier, utf8_carrier,
};
use transcode::{
    JisCell, JisWrapper, StreamConvertResult, TranscodeOpts, carrier_no_unicode_message,
    carrier_pua_bytes, cell_decode, cell_table, chain_names, conversion_walker,
    converter_not_found, decode_utf16_32, dst_can_hold, dummy_wide_source, dummy_wide_target,
    encode_utf16_32, encoding_to_rs, first_bad_sequence, has_codec, ibm037_to_utf8,
    insert_encoding, inserted_replacement, invalid_byte_sequence, is_ibm037, is_utf16_or_32,
    jis_direct_from_euc, jis_direct_one, jis_family_chain, jis_wrapper, jp_decode, jp_encode,
    jp_fixup, kddi_char_cell, kddi_read, kddi_undefined_message, kddi_wrapper,
    latin1_bytes_to_ibm037, mac_replace_pivot, mac_replacement_leads, pivot_chain,
    quote_error_bytes, reporting_as, single_byte_table, source_byte_table, stateless_good_prefix,
    stateless_iso2022jp, stateless_kddi_enc, stream_convert, table_cell_encode, table_decode,
    table_decode_lossy, table_encode, undefined_before_eucjp_message,
    utf8_kddi_enc, validate_replacement, wrapper_dst_undefined,
};

/// Longest encoding name `Encoding::try_from_str` can recognise
/// (`WINDOWS_31J` and friends are far shorter; the cap only has to be an
/// upper bound for the stack-buffer fast path).
const MAX_ENC_NAME: usize = 32;

use smallvec::SmallVec;
use std::cell::Cell;
use std::cmp::Ordering;

pub mod pack;
pub(crate) mod transcode;

/// The widest an EUC-JP character gets (onigenc's `mbmaxlen`).
pub(crate) const EUCJP_MAX_LEN: usize = 3;

/// The widest a Shift_JIS character gets.
pub(crate) const SJIS_MAX_LEN: usize = 2;

/// Classify the EUC-JP sequence starting at `bytes[pos]`.
///
/// The lead byte fixes the width — ASCII (1); `0x8E` + 1 (2, JIS X
/// 0201 katakana); `0x8F` + 2 (3, JIS X 0212); `0xA1..=0xFE` + 1 (2,
/// JIS X 0208) — and every byte after it must be `0xA1..=0xFE`.
/// `0x80..=0x8D`, `0x90..=0xA0` and `0xFF` lead nothing.
///
/// Read off onigenc's own answers: `0x8E`'s second byte is the full
/// `0xA1..=0xFE`, not just the `0xA1..=0xDF` the kana block occupies,
/// so `"\x8E\xFC"` is a valid two-byte character to CRuby.
pub(crate) fn eucjp_precise_len(bytes: &[u8], pos: usize) -> PreciseLen {
    let Some(&lead) = bytes.get(pos) else {
        return PreciseLen::NeedMore;
    };
    let len = match lead {
        0x00..=0x7f => return PreciseLen::Char(1),
        0x8e | 0xa1..=0xfe => 2,
        0x8f => 3,
        _ => return PreciseLen::Invalid,
    };
    for i in 1..len {
        match bytes.get(pos + i) {
            None => return PreciseLen::NeedMore,
            Some(0xa1..=0xfe) => {}
            Some(_) => return PreciseLen::Invalid,
        }
    }
    PreciseLen::Char(len)
}

/// Classify the sequence starting at `bytes[pos]` the way CRuby's
/// CP51932 *transcoder* cuts its input: EUC-JP without the three-byte
/// JIS X 0212 plane, so `0x8F` leads nothing there (#1520). The
/// encoding's own walk is EUC-JP's and still accepts it, which is the
/// same split the Big5 family has.
pub(crate) fn cp51932_transcoder_len(bytes: &[u8], pos: usize) -> PreciseLen {
    match bytes.get(pos) {
        Some(0x8f) => PreciseLen::Invalid,
        _ => eucjp_precise_len(bytes, pos),
    }
}

/// Classify the Shift_JIS / CP932 sequence starting at `bytes[pos]`.
///
/// ASCII and the `0xA1..=0xDF` half-width kana stand alone; a
/// `0x81..=0x9F | 0xE0..=0xFC` lead takes a `0x40..=0x7E | 0x80..=0xFC`
/// trail. `0x80`, `0xA0` and `0xFD..=0xFF` lead nothing.
pub(crate) fn sjis_precise_len(bytes: &[u8], pos: usize) -> PreciseLen {
    let Some(&lead) = bytes.get(pos) else {
        return PreciseLen::NeedMore;
    };
    match lead {
        0x00..=0x7f | 0xa1..=0xdf => PreciseLen::Char(1),
        0x81..=0x9f | 0xe0..=0xfc => match bytes.get(pos + 1) {
            None => PreciseLen::NeedMore,
            Some(0x40..=0x7e | 0x80..=0xfc) => PreciseLen::Char(2),
            Some(_) => PreciseLen::Invalid,
        },
        _ => PreciseLen::Invalid,
    }
}

/// Classify the EUC-KR sequence starting at `bytes[pos]`.
///
/// A 94×94 double-byte set over ASCII: `0xA1..=0xFE` leads and takes a
/// trail from the same range. GB2312 and GB12345 have exactly this
/// shape, and so does EUC-TW's two-byte half (#1473).
/// Classify the stateless-ISO-2022-JP sequence starting at `bytes[pos]`.
///
/// ISO-2022-JP's repertoire with the escape sequences taken out: ASCII,
/// plus a two-byte form with a lead in `0x81..=0x8F` and a trail in
/// `0xA0..=0xFF`. Despite sitting with the EUC-JP family in CRuby's
/// naming, it shares none of EUC-JP's byte structure — the two disagree
/// on 10182 of the one- and two-byte sequences — so it gets a walk of
/// its own rather than riding EUC-JP's the way `eucJP-ms` and `CP51932`
/// legitimately do (#1562).
pub(crate) fn stateless_iso2022jp_precise_len(bytes: &[u8], pos: usize) -> PreciseLen {
    let Some(&lead) = bytes.get(pos) else {
        return PreciseLen::NeedMore;
    };
    match lead {
        0x00..=0x7f => PreciseLen::Char(1),
        // The shift-free form of ISO-2022-JP: a character set is named
        // by a lead byte rather than by an escape sequence still in
        // effect, and the bytes after it are that set's cell, as
        // EUC-JP writes it. `0x81..=0x8f` names a single-byte set,
        // `0x90..=0x99` a two-byte one — so those sequences are three
        // bytes long, which the walk read as a stray byte followed by
        // a two-byte one (#1600).
        //
        // `0x90` and `0x92` are JIS X 0208, 1978 and 1983, mapping to
        // the same cells. The rest of the range the walk takes
        // converts nowhere, the way CP949's and the Big5 family's
        // walks reach past their transcoders.
        0x81..=0x99 => {
            let trail = if lead >= 0x90 { 2 } else { 1 };
            for i in 1..=trail {
                match bytes.get(pos + i) {
                    None => return PreciseLen::NeedMore,
                    Some(0xa0..=0xff) => {}
                    Some(_) => return PreciseLen::Invalid,
                }
            }
            PreciseLen::Char(1 + trail)
        }
        _ => PreciseLen::Invalid,
    }
}

pub(crate) fn euckr_precise_len(bytes: &[u8], pos: usize) -> PreciseLen {
    let Some(&lead) = bytes.get(pos) else {
        return PreciseLen::NeedMore;
    };
    match lead {
        0x00..=0x7f => PreciseLen::Char(1),
        0xa1..=0xfe => match bytes.get(pos + 1) {
            None => PreciseLen::NeedMore,
            Some(0xa1..=0xfe) => PreciseLen::Char(2),
            Some(_) => PreciseLen::Invalid,
        },
        _ => PreciseLen::Invalid,
    }
}

/// Classify the EUC-TW sequence starting at `bytes[pos]`.
///
/// [`euckr_precise_len`]'s shape plus the four-byte plane form: `0x8E`,
/// a plane byte `0xA1..=0xB0`, then two bytes from `0xA1..=0xFE`
/// (#1473).
pub(crate) fn euctw_precise_len(bytes: &[u8], pos: usize) -> PreciseLen {
    if bytes.get(pos) != Some(&0x8e) {
        return euckr_precise_len(bytes, pos);
    }
    for (i, range) in [0xa1..=0xb0u8, 0xa1..=0xfe, 0xa1..=0xfe]
        .into_iter()
        .enumerate()
    {
        match bytes.get(pos + 1 + i) {
            None => return PreciseLen::NeedMore,
            Some(b) if range.contains(b) => {}
            Some(_) => return PreciseLen::Invalid,
        }
    }
    PreciseLen::Char(4)
}

/// Classify the CP949 (Unified Hangul Code) sequence starting at
/// `bytes[pos]`.
///
/// EUC-KR's superset: `0x80` stands alone, `0x81..=0xFE` leads, and the
/// trail widens to the three ASCII-overlapping runs Microsoft added
/// (#1473).
pub(crate) fn cp949_precise_len(bytes: &[u8], pos: usize) -> PreciseLen {
    let Some(&lead) = bytes.get(pos) else {
        return PreciseLen::NeedMore;
    };
    match lead {
        0x00..=0x80 => PreciseLen::Char(1),
        0x81..=0xfe => match bytes.get(pos + 1) {
            None => PreciseLen::NeedMore,
            Some(0x41..=0x5a | 0x61..=0x7a | 0x81..=0xfe) => PreciseLen::Char(2),
            Some(_) => PreciseLen::Invalid,
        },
        _ => PreciseLen::Invalid,
    }
}

/// Classify the Big5 sequence starting at `bytes[pos]`.
///
/// `0xA1..=0xFE` leads and takes a `0x40..=0x7E | 0xA1..=0xFE` trail.
/// Big5-HKSCS, Big5-UAO and CP950 extend the *characters*, not the byte
/// structure, so they walk the same way (#1473).
pub(crate) fn big5_precise_len(bytes: &[u8], pos: usize) -> PreciseLen {
    let Some(&lead) = bytes.get(pos) else {
        return PreciseLen::NeedMore;
    };
    match lead {
        0x00..=0x7f => PreciseLen::Char(1),
        0xa1..=0xfe => match bytes.get(pos + 1) {
            None => PreciseLen::NeedMore,
            Some(0x40..=0x7e | 0xa1..=0xfe) => PreciseLen::Char(2),
            Some(_) => PreciseLen::Invalid,
        },
        _ => PreciseLen::Invalid,
    }
}

/// Classify the sequence starting at `bytes[pos]` the way CRuby's
/// *transcoders* for the Big5 family cut their input, which is wider
/// than the walk `#valid_encoding?` answers from: every byte from
/// `0x81` to `0xFE` leads a cell there, with the trail from
/// `0x40..=0x7E` or `0xA1..=0xFE`. So `"\x81\x40"` is a cell the
/// encoding has no character for — an *undefined* conversion, not a
/// malformed one — while the same bytes are `valid_encoding? == false`
/// (#1500). Big5-HKSCS and Big5-UAO fill rows below `0xA1` that Big5
/// itself leaves empty, and all of them read through this one shape.
pub(crate) fn big5_transcoder_len(bytes: &[u8], pos: usize) -> PreciseLen {
    let Some(&lead) = bytes.get(pos) else {
        return PreciseLen::NeedMore;
    };
    match lead {
        0x00..=0x7f => PreciseLen::Char(1),
        0x81..=0xfe => match bytes.get(pos + 1) {
            None => PreciseLen::NeedMore,
            Some(0x40..=0x7e | 0xa1..=0xfe) => PreciseLen::Char(2),
            Some(_) => PreciseLen::Invalid,
        },
        _ => PreciseLen::Invalid,
    }
}

/// Classify the GBK sequence starting at `bytes[pos]`.
///
/// `0x80` stands alone, `0x81..=0xFE` leads, and the trail is
/// `0x40..=0x7E | 0x80..=0xFE` — everything but `0x7F` and the ASCII
/// controls (#1473).
pub(crate) fn gbk_precise_len(bytes: &[u8], pos: usize) -> PreciseLen {
    let Some(&lead) = bytes.get(pos) else {
        return PreciseLen::NeedMore;
    };
    match lead {
        0x00..=0x80 => PreciseLen::Char(1),
        0x81..=0xfe => match bytes.get(pos + 1) {
            None => PreciseLen::NeedMore,
            Some(0x40..=0x7e | 0x80..=0xfe) => PreciseLen::Char(2),
            Some(_) => PreciseLen::Invalid,
        },
        _ => PreciseLen::Invalid,
    }
}

/// Classify the GB18030 sequence starting at `bytes[pos]`.
///
/// GBK's two-byte form, minus GBK's lone `0x80`, plus the four-byte
/// form: the *second* byte decides, since a digit `0x30..=0x39` cannot
/// be a two-byte trail. The remaining two are `0x81..=0xFE` and another
/// digit (#1473).
pub(crate) fn gb18030_precise_len(bytes: &[u8], pos: usize) -> PreciseLen {
    let Some(&lead) = bytes.get(pos) else {
        return PreciseLen::NeedMore;
    };
    match lead {
        0x00..=0x7f => PreciseLen::Char(1),
        0x81..=0xfe => match bytes.get(pos + 1) {
            None => PreciseLen::NeedMore,
            Some(0x40..=0x7e | 0x80..=0xfe) => PreciseLen::Char(2),
            Some(0x30..=0x39) => {
                for (i, range) in [0x81..=0xfeu8, 0x30..=0x39].into_iter().enumerate() {
                    match bytes.get(pos + 2 + i) {
                        None => return PreciseLen::NeedMore,
                        Some(b) if range.contains(b) => {}
                        Some(_) => return PreciseLen::Invalid,
                    }
                }
                PreciseLen::Char(4)
            }
            Some(_) => PreciseLen::Invalid,
        },
        _ => PreciseLen::Invalid,
    }
}

/// Width (in bytes) of the *complete* EUC-JP character starting at
/// `b[0]`, or `None` if none starts there — a well-formed prefix that
/// merely ran out of bytes counts as none.
pub(crate) fn eucjp_char_width(b: &[u8]) -> Option<usize> {
    match eucjp_precise_len(b, 0) {
        PreciseLen::Char(n) => Some(n),
        _ => None,
    }
}

/// Width of the *complete* Shift_JIS / CP932 character starting at
/// `b[0]`, or `None`.
pub(crate) fn sjis_char_width(b: &[u8]) -> Option<usize> {
    match sjis_precise_len(b, 0) {
        PreciseLen::Char(n) => Some(n),
        _ => None,
    }
}

#[monoruby_object]
pub struct RString(Value);

impl RString {
    pub fn bytes(v: Vec<u8>) -> Self {
        Self(Value::bytes(v))
    }
}

/// Iterator yielding one character's worth of bytes per call,
/// honouring the declared encoding. For UTF-8, walks valid UTF-8
/// scalars; broken byte sequences advance one byte at a time so the
/// iterator always terminates. Non-UTF-8 encodings use the
/// fixed-code-unit width (1 for Ascii8/UsAscii/Iso8859, 2 for
/// UTF-16, 4 for UTF-32). The multibyte ASCII-compatible families
/// (EUC-JP, Shift_JIS, Emacs-Mule) go through their own
/// `precise_mbclen`, and a sequence that is not a complete character
/// there advances one byte, as it does in UTF-8.
pub struct CharByteIter<'a> {
    bytes: &'a [u8],
    pos: usize,
    encoding: Encoding,
}

/// The byte width of the character of `encoding` starting at
/// `bytes[pos]` (1 for a byte past the end or a malformed lead), and
/// the number of characters in `bytes` — the two boundary questions the
/// byte-offset pattern walkers (`Subject`) ask of a non-UTF-8 subject.
pub(crate) fn char_width_at(encoding: Encoding, bytes: &[u8], pos: usize) -> usize {
    CharByteIter {
        bytes,
        pos,
        encoding,
    }
    .next()
    .map_or(1, |c| c.len())
}

pub(crate) fn char_count(encoding: Encoding, bytes: &[u8]) -> usize {
    CharByteIter {
        bytes,
        pos: 0,
        encoding,
    }
    .count()
}

impl<'a> Iterator for CharByteIter<'a> {
    type Item = &'a [u8];

    fn next(&mut self) -> Option<&'a [u8]> {
        if self.pos >= self.bytes.len() {
            return None;
        }
        let width = match self.encoding {
            // A valid Emacs-Mule sequence is one character; a byte
            // that starts none stands on its own, the way a stray
            // byte does in every other encoding here.
            Encoding::NamedByte(EMACS_MULE) => {
                emacs_mule_char_len(self.bytes, self.pos).unwrap_or(1)
            }
            // EUC-JP / Shift_JIS, likewise: the lead byte alone does
            // not settle the width, because a lead whose continuation
            // is not a continuation leads nothing and stands on its
            // own. Taking the width off the lead swallowed the next
            // byte instead (`"\x8E "` counted 1 character, CRuby 2).
            Encoding::EucJp(_) => match eucjp_precise_len(self.bytes, self.pos) {
                PreciseLen::Char(n) => n,
                _ => 1,
            },
            Encoding::Sjis(_) => match sjis_precise_len(self.bytes, self.pos) {
                PreciseLen::Char(n) => n,
                _ => 1,
            },
            // The CJK double-byte sets, the same way (#1473).
            Encoding::NamedByte(_) if mbc_walker(self.encoding).is_some() => {
                let (_, precise) = mbc_walker(self.encoding).expect("just checked");
                match precise(self.bytes, self.pos) {
                    PreciseLen::Char(n) => n,
                    _ => 1,
                }
            }
            Encoding::Ascii8
            | Encoding::UsAscii
            | Encoding::Iso8859(_)
            | Encoding::Other(_)
            | Encoding::NamedByte(_)
            // ISO-2022-JP groups bytes 1-at-a-time at the codepoint
            // iterator level — the actual char-vs-ESC-sequence
            // chunking happens further up via `encoding_rs`. This
            // matches the behaviour of `String#bytes.length` ==
            // `String#bytesize` for stateful encodings.
            | Encoding::Iso2022Jp => 1,
            // A well-formed surrogate pair is one character, four
            // bytes wide; a lone surrogate (or a trailing odd byte)
            // stands on its own, as CRuby's UTF-16 walker has it.
            Encoding::Utf16Le | Encoding::Utf16Be => {
                let rest = self.bytes.len() - self.pos;
                let unit = |i: usize| {
                    let (a, b) = (self.bytes[i], self.bytes[i + 1]);
                    if self.encoding == Encoding::Utf16Be {
                        ((a as u32) << 8) | b as u32
                    } else {
                        ((b as u32) << 8) | a as u32
                    }
                };
                if rest >= 4
                    && (0xD800..0xDC00).contains(&unit(self.pos))
                    && (0xDC00..0xE000).contains(&unit(self.pos + 2))
                {
                    4
                } else {
                    2
                }
            }
            Encoding::Utf32Le | Encoding::Utf32Be => 4,
            Encoding::Utf8(_) => {
                let b = self.bytes[self.pos];
                if b < 0x80 {
                    1
                } else if b < 0xC0 {
                    1 // continuation byte at scalar boundary => broken; consume one
                } else {
                    let needed = if b < 0xE0 {
                        2
                    } else if b < 0xF0 {
                        3
                    } else {
                        4
                    };
                    let end = (self.pos + needed).min(self.bytes.len());
                    // Validate the candidate scalar; on failure, fall
                    // back to one byte (CRuby's "adds 1 for every
                    // invalid byte in UTF-8" rule).
                    if end - self.pos == needed
                        && std::str::from_utf8(&self.bytes[self.pos..end]).is_ok()
                    {
                        needed
                    } else {
                        1
                    }
                }
            }
        };
        let end = (self.pos + width).min(self.bytes.len());
        let slice = &self.bytes[self.pos..end];
        self.pos = end;
        Some(slice)
    }
}

/// Cached classification of an `RStringInner`'s byte content relative
/// to its declared `encoding`. CRuby's `enum ruby_coderange_type`
/// equivalent — keeps `valid_encoding?` / `ascii_only?` /
/// compatibility checks O(1) after the first walk.
/// `repr(u8)` with fixed discriminants because the JIT's inline
/// `String#setbyte` pokes the cached classification directly (see
/// `STRING_CR_OFFSET` / `emit_string_setbyte`).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(u8)]
pub enum CodeRange {
    /// Not yet computed.
    Unknown = 0,
    /// Every byte is < 0x80; safe under any ASCII-compatible encoding.
    SevenBit = 1,
    /// Encoding-valid (and contains at least one non-ASCII codepoint).
    Valid = 2,
    /// Contains a byte sequence invalid in the declared encoding.
    Broken = 3,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[repr(u8)]
pub enum Encoding {
    /// Binary / ASCII-8BIT.
    Ascii8,
    /// UTF-8, and the encodings whose bytes are UTF-8 but whose
    /// *content* is normalised differently — currently `UTF8-MAC`,
    /// Apple's HFS+ decomposed form.
    ///
    /// The payload indexes [`UTF8_VARIANTS`]. Storage, iteration and
    /// validity are UTF-8's for every variant; only the name and the
    /// normalisation a conversion applies differ (#1562).
    Utf8(u8),
    /// US-ASCII (a 7-bit subset of UTF-8 for storage purposes).
    UsAscii,
    /// UTF-16 little-endian.
    Utf16Le,
    /// UTF-16 big-endian.
    Utf16Be,
    /// UTF-32 little-endian.
    Utf32Le,
    /// UTF-32 big-endian.
    Utf32Be,
    /// ISO-8859-N for N in 1..=16 (excluding 12). One byte per char,
    /// every byte is "valid" in the encoding.
    Iso8859(u8),
    /// EUC-JP and the encodings that share its byte structure exactly
    /// and differ in their mapping tables: `eucJP-ms`, `CP51932`,
    /// `stateless-ISO-2022-JP`, `EUC-JIS-2004` and
    /// `stateless-ISO-2022-JP-KDDI`. ASCII-compatible multibyte. Each
    /// converts with its own table (`transcode::jp_fixup`: `CP51932`'s
    /// NEC / IBM rows, `eucJP-ms`'s vendor rows and user-defined area,
    /// `EUC-JIS-2004`'s JIS X 0213, #2668).
    ///
    /// The payload indexes [`EUC_JP_VARIANTS`] and decides the name
    /// only — as `Sjis`'s does for Windows-31J and MacJapanese. Without
    /// it these five collapsed onto EUC-JP, so `force_encoding` handed
    /// back an encoding the caller had not asked for while
    /// `Encoding.find` answered correctly (#1562).
    EucJp(u8),
    /// Shift_JIS / Windows-31J / CP932 (we treat these as one
    /// implementation, but the canonical name is preserved). The
    /// `u8` distinguishes the alias for `name()`/`==`.
    Sjis(u8),
    /// ISO-2022-JP. Stateful 7-bit encoding using ESC sequences
    /// (`ESC ( B`, `ESC $ B`, `ESC ( J`) to switch between
    /// ASCII / JIS X 0208 / JIS X 0201 character sets. Not
    /// ASCII-compatible — a literal `0x42` byte may decode as
    /// either `'B'` or part of a JIS X 0208 codepoint depending
    /// on the surrounding ESC state.
    Iso2022Jp,
    /// A byte-oriented encoding monoruby has no native codec for but
    /// must still name-preserve and treat as ASCII-incompatible
    /// (CRuby's stateful / dummy encodings: UTF-7, CP50220/1,
    /// ISO-2022-JP-2/KDDI, the BOM-form UTF-16/UTF-32, IBM037, …).
    /// The payload indexes [`OTHER_ENC_NAMES`] (kept `u8` so the enum
    /// stays small — `RValue` must remain exactly 64 bytes).
    /// Transcoding and per-char iteration behave like ASCII-8BIT (raw
    /// bytes); only `#name`, `#inspect` and ASCII-incompatibility
    /// differ.
    Other(u8),
    /// An ASCII-*compatible* byte-oriented national encoding monoruby
    /// has no native codec for (Big5, GBK, GB18030, EUC-KR, the
    /// Windows-125x / IBM / KOI8 / TIS-620 family, …). Unlike
    /// [`Encoding::Other`] these keep bytes < 0x80 as ASCII, so they
    /// behave like `ASCII-8BIT` for storage/iteration but preserve
    /// their declared name (so `# encoding: big5` makes
    /// `__ENCODING__.name == "Big5"`). The payload indexes
    /// [`NAMED_BYTE_ENCODINGS`].
    NamedByte(u8),
}

/// Canonical names for [`Encoding::Other`] variants (stateful /
/// dummy byte encodings monoruby has no native codec for). The
/// index is the `Encoding::Other` payload.
/// `(display name, `Encoding::<CONST>` suffix)` for the [`Encoding::EucJp`]
/// family. Index 0 is canonical EUC-JP; the rest ride its character walk
/// and differ only in the name they report.
/// `(display name, `Encoding::<CONST>` suffix)` for the
/// [`Encoding::Utf8`] family. Index 0 is canonical UTF-8; the rest hold
/// the same bytes under a different normalisation, so they share every
/// UTF-8 path and differ only in name and in what a conversion does.
pub(crate) const UTF8_VARIANTS: &[(&str, &str)] = &[
    ("UTF-8", "UTF_8"),
    // Apple's HFS+ form: canonically decomposed, minus the codepoints
    // it leaves alone (see `UTF8_MAC_NO_DECOMPOSE`).
    ("UTF8-MAC", "UTF8_MAC"),
    // The carrier sets: UTF-8's bytes, with a block of characters
    // spelled as one Japanese carrier's private-use emoji (#1573).
    ("UTF8-DoCoMo", "UTF8_DOCOMO"),
    ("UTF8-KDDI", "UTF8_KDDI"),
    ("UTF8-SoftBank", "UTF8_SOFTBANK"),
];

/// The three carrier members of [`UTF8_VARIANTS`].
pub(crate) const UTF8_DOCOMO: u8 = utf8_variant_index("UTF8_DOCOMO");
pub(crate) const UTF8_KDDI: u8 = utf8_variant_index("UTF8_KDDI");
pub(crate) const UTF8_SOFTBANK: u8 = utf8_variant_index("UTF8_SOFTBANK");

/// Index of `UTF8-MAC` in [`UTF8_VARIANTS`].
pub(crate) const UTF8_MAC: u8 = utf8_variant_index("UTF8_MAC");

/// Look up a [`UTF8_VARIANTS`] index by its constant suffix.
pub(crate) const fn utf8_variant_index(konst: &str) -> u8 {
    let mut i = 0;
    while i < UTF8_VARIANTS.len() {
        if const_str_eq(UTF8_VARIANTS[i].1.as_bytes(), konst.as_bytes()) {
            return i as u8;
        }
        i += 1;
    }
    panic!("UTF8_VARIANTS has no such constant suffix")
}

/// The `Encoding::<CONST>` suffix for an [`Encoding::Utf8`] payload.
pub(crate) fn utf8_const_name(index: u8) -> &'static str {
    UTF8_VARIANTS[index as usize].1
}

/// The codepoints `UTF8-MAC` leaves alone where NFD would decompose
/// them.
///
/// Apple's HFS+ form is canonical decomposition with a fixed set of
/// exceptions — the composition exclusions, the singleton mappings
/// (`2126` OHM, `212A` KELVIN, `212B` ANGSTROM, `2329` / `232A`), and
/// the CJK compatibility ideographs. Enumerating CRuby over all
/// 0x110000 codepoints says the two agree exactly otherwise: nothing
/// decomposes differently, and nothing decomposes here that NFD leaves
/// alone. So the whole of the difference is these 1128 codepoints,
/// derived from CRuby rather than transcribed (#1562).
///
/// Sorted, so a lookup is a binary search.
const UTF8_MAC_NO_DECOMPOSE: &[(u32, u32)] = &[
    (0x0390, 0x0390),
    (0x03B0, 0x03B0),
    (0x1B06, 0x1B06),
    (0x1B08, 0x1B08),
    (0x1B0A, 0x1B0A),
    (0x1B0C, 0x1B0C),
    (0x1B0E, 0x1B0E),
    (0x1B12, 0x1B12),
    (0x1B3B, 0x1B3B),
    (0x1B3D, 0x1B3D),
    (0x1B40, 0x1B41),
    (0x1B43, 0x1B43),
    (0x1F71, 0x1F71),
    (0x1F73, 0x1F73),
    (0x1F75, 0x1F75),
    (0x1F77, 0x1F77),
    (0x1F79, 0x1F79),
    (0x1F7B, 0x1F7B),
    (0x1F7D, 0x1F7D),
    (0x1FBB, 0x1FBB),
    (0x1FC9, 0x1FC9),
    (0x1FCB, 0x1FCB),
    (0x1FDB, 0x1FDB),
    (0x1FEB, 0x1FEB),
    (0x1FEE, 0x1FEE),
    (0x1FF9, 0x1FF9),
    (0x1FFB, 0x1FFB),
    (0x2000, 0x2001),
    (0x2126, 0x2126),
    (0x212A, 0x212B),
    (0x219A, 0x219B),
    (0x21AE, 0x21AE),
    (0x21CD, 0x21CF),
    (0x2204, 0x2204),
    (0x2209, 0x2209),
    (0x220C, 0x220C),
    (0x2224, 0x2224),
    (0x2226, 0x2226),
    (0x2241, 0x2241),
    (0x2244, 0x2244),
    (0x2247, 0x2247),
    (0x2249, 0x2249),
    (0x2260, 0x2260),
    (0x2262, 0x2262),
    (0x226D, 0x2271),
    (0x2274, 0x2275),
    (0x2278, 0x2279),
    (0x2280, 0x2281),
    (0x2284, 0x2285),
    (0x2288, 0x2289),
    (0x22AC, 0x22AF),
    (0x22E0, 0x22E3),
    (0x22EA, 0x22ED),
    (0x2329, 0x232A),
    (0x2ADC, 0x2ADC),
    (0xF900, 0xFA0D),
    (0xFA10, 0xFA10),
    (0xFA12, 0xFA12),
    (0xFA15, 0xFA1E),
    (0xFA20, 0xFA20),
    (0xFA22, 0xFA22),
    (0xFA25, 0xFA26),
    (0xFA2A, 0xFA6D),
    (0xFA70, 0xFAD9),
    (0x105C9, 0x105C9),
    (0x105E4, 0x105E4),
    (0x1109A, 0x1109A),
    (0x1109C, 0x1109C),
    (0x110AB, 0x110AB),
    (0x1112E, 0x1112F),
    (0x1134B, 0x1134C),
    (0x11383, 0x11383),
    (0x11385, 0x11385),
    (0x1138E, 0x1138E),
    (0x11391, 0x11391),
    (0x113C5, 0x113C5),
    (0x113C7, 0x113C8),
    (0x114BB, 0x114BC),
    (0x114BE, 0x114BE),
    (0x115BA, 0x115BB),
    (0x11938, 0x11938),
    (0x16121, 0x16128),
    (0x16D68, 0x16D6A),
    (0x1D15E, 0x1D164),
    (0x1D1BB, 0x1D1C0),
    (0x2F800, 0x2FA1D),
];

/// Whether `c` is one of the codepoints [`UTF8_MAC_NO_DECOMPOSE`] names.
fn utf8_mac_keeps_composed(c: char) -> bool {
    let cp = c as u32;
    UTF8_MAC_NO_DECOMPOSE
        .binary_search_by(|&(lo, hi)| {
            if cp < lo {
                std::cmp::Ordering::Greater
            } else if cp > hi {
                std::cmp::Ordering::Less
            } else {
                std::cmp::Ordering::Equal
            }
        })
        .is_ok()
}

/// Put a decomposed sequence into canonical order: within each run of
/// combining marks, sort by canonical combining class, stably.
///
/// UAX #15's canonical ordering algorithm. `unicode-normalization` does
/// this inside `nfd()`, which is no use here because the decomposition
/// has to skip [`UTF8_MAC_NO_DECOMPOSE`] first.
fn canonical_order(chars: &mut [char]) {
    use unicode_normalization::char::canonical_combining_class as ccc;
    let mut i = 0;
    while i < chars.len() {
        if ccc(chars[i]) == 0 {
            i += 1;
            continue;
        }
        let start = i;
        while i < chars.len() && ccc(chars[i]) != 0 {
            i += 1;
        }
        chars[start..i].sort_by_key(|&c| ccc(c));
    }
}

/// `UTF-8` -> `UTF8-MAC`: canonical decomposition, skipping the
/// codepoints Apple's form keeps composed.
pub(crate) fn utf8_to_mac(s: &str) -> String {
    use unicode_normalization::char::decompose_canonical;
    let mut out: Vec<char> = Vec::with_capacity(s.len());
    for c in s.chars() {
        if utf8_mac_keeps_composed(c) {
            out.push(c);
        } else {
            decompose_canonical(c, |d| out.push(d));
        }
    }
    canonical_order(&mut out);
    out.into_iter().collect()
}

/// The byte ranges of `s`'s canonical-composition clusters: each is a
/// starter (canonical combining class 0) together with the marks that
/// follow it, and with the starters that compose onto it: the vowel and
/// the final consonant of a Hangul syllable.
///
/// Neither the canonical reordering nor the composition below reaches
/// across a starter, so a cluster converts to and from `UTF8-MAC` on
/// its own and the pieces concatenate. That is what lets a streamed
/// conversion hold the trailing cluster back until it knows whether
/// the next chunk opens with a mark that composes onto it (#1576).
pub(crate) fn mac_clusters(s: &str) -> Vec<std::ops::Range<usize>> {
    use unicode_normalization::char::{canonical_combining_class as ccc, compose};
    let mut out: Vec<std::ops::Range<usize>> = vec![];
    // What the cluster has come to, while nothing but starters is in it.
    let mut starter: Option<char> = None;
    for (at, c) in s.char_indices() {
        let end = at + c.len_utf8();
        let composed = match starter {
            Some(s) if !c.is_ascii() => compose(s, c),
            _ => None,
        };
        let is_mark = !c.is_ascii() && ccc(c) != 0;
        match out.last_mut() {
            Some(last) if is_mark || composed.is_some() => {
                last.end = end;
                starter = composed.filter(|_| !is_mark);
            }
            _ => {
                out.push(at..end);
                starter = Some(c);
            }
        }
    }
    out
}

/// `UTF8-MAC` -> `UTF-8`: the same restricted decomposition, then
/// canonical composition.
///
/// Not `nfc()`: that would decompose `212B` ANGSTROM to `0041 030A` and
/// compose that to `00C5`, where CRuby hands back the `212B` it was
/// given. Composing *after* the restricted decomposition is what keeps
/// the two apart.
pub(crate) fn mac_to_utf8(s: &str) -> String {
    use unicode_normalization::char::{canonical_combining_class as ccc, compose};
    let decomposed: Vec<char> = utf8_to_mac(s).chars().collect();
    let mut out: Vec<char> = Vec::with_capacity(decomposed.len());
    // UAX #15's canonical composition: each character composes onto the
    // last starter unless something blocks it, and a character is
    // blocked when the mark before it has a class at least its own.
    let mut starter: Option<usize> = None;
    let mut last_class: Option<u8> = None;
    for c in decomposed {
        let c_class = ccc(c);
        if let Some(si) = starter
            && last_class.is_none_or(|prev| prev < c_class)
            && let Some(composed) = compose(out[si], c)
        {
            out[si] = composed;
            continue;
        }
        if c_class == 0 {
            starter = Some(out.len());
            last_class = None;
        } else {
            last_class = Some(c_class);
        }
        out.push(c);
    }
    out.into_iter().collect()
}

/// Where a stateless-ISO-2022-JP sequence ends according to the
/// *transcoder*, which is narrower than the encoding object's walk:
/// only `0x90` and `0x92` name a set it can convert, and their cells
/// are `0xA1..=0xFE` rather than `0xA0..=0xFF`. The two questions are
/// separate, as they are for CP949 and the Big5 family, and this is
/// the one that decides a malformed run (#1600).
pub(crate) fn stateless_iso2022jp_transcode_len(bytes: &[u8], pos: usize) -> PreciseLen {
    let Some(&lead) = bytes.get(pos) else {
        return PreciseLen::NeedMore;
    };
    match lead {
        // SO, SI and ESC are what the stateful form's escapes are
        // made of, and the transcoder out of this one has no cell
        // for them either (#2892).
        0x0e | 0x0f | 0x1b => PreciseLen::Invalid,
        0x00..=0x7f => PreciseLen::Char(1),
        0x90 | 0x92 => {
            for i in 1..=2 {
                match bytes.get(pos + i) {
                    None => return PreciseLen::NeedMore,
                    Some(0xa1..=0xfe) => {}
                    Some(_) => return PreciseLen::Invalid,
                }
            }
            PreciseLen::Char(3)
        }
        _ => PreciseLen::Invalid,
    }
}

/// What stopped an ISO-2022-JP parse: where, the bytes CRuby reports
/// as the malformed run, the ones it reads again, and whether the
/// input simply ended in the middle.
pub(crate) struct Iso2022JpStop {
    pub at: usize,
    pub error: Vec<u8>,
    pub again: Vec<u8>,
    pub incomplete: bool,
}

impl Iso2022JpStop {
    /// An ESC at `at` that starts no escape sequence, `next` following
    /// it: every sequence goes on with `(` or `$`, so the ESC alone is
    /// malformed and `next` is read again as text (or as the ESC of a
    /// sequence that is one).
    fn not_an_escape(at: usize, next: u8) -> Self {
        Self {
            at,
            error: vec![0x1b],
            again: vec![next],
            incomplete: false,
        }
    }
}

/// The stateless-ISO-2022-JP bytes the ISO-2022-JP `bytes` stand for,
/// starting in the designation `start` left in effect and reporting
/// the one this chunk leaves — which is what a converter needs, the
/// escape staying in effect across `#convert` calls.
///
/// The two are the same repertoire written two ways: ISO-2022-JP
/// names the character set with an escape sequence that stays in
/// effect, stateless names it with a lead byte on every character.
/// `ESC $ @` and `ESC $ B` are JIS X 0208 1978 and 1983, which are
/// stateless's `0x90` and `0x92`; `ESC ( B` and `ESC ( J` are ASCII
/// and JIS X 0201 Roman, and CRuby reads both as plain ASCII bytes
/// (#1609).
pub(crate) fn iso2022jp_to_stateless_from(
    bytes: &[u8],
    start: Option<u8>,
) -> std::result::Result<(Vec<u8>, Option<u8>), Iso2022JpStop> {
    let mut out = Vec::with_capacity(bytes.len());
    let mut lead: Option<u8> = start;
    let mut pos = 0;
    while pos < bytes.len() {
        if bytes[pos] == 0x1b {
            let rest = &bytes[pos..];
            match (rest.get(1), rest.get(2)) {
                (Some(b'('), Some(b'B' | b'J')) => lead = None,
                (Some(b'$'), Some(b'@')) => lead = Some(0x90),
                (Some(b'$'), Some(b'B')) => lead = Some(0x92),
                // An escape the encoding does not have: the prefix is
                // the run and the byte that disproved it is read again.
                (Some(&b1), _) if !matches!(b1, b'(' | b'$') => {
                    return Err(Iso2022JpStop::not_an_escape(pos, b1));
                }
                (Some(&b1), Some(&b2)) => {
                    return Err(Iso2022JpStop {
                        at: pos,
                        error: vec![0x1b, b1],
                        again: vec![b2],
                        incomplete: false,
                    });
                }
                _ => {
                    return Err(Iso2022JpStop {
                        at: pos,
                        error: rest.to_vec(),
                        again: vec![],
                        incomplete: true,
                    });
                }
            }
            pos += 3;
            continue;
        }
        // Shift Out / Shift In belong to CP50220 / CP50221, not here.
        if matches!(bytes[pos], 0x0e | 0x0f) {
            return Err(Iso2022JpStop {
                at: pos,
                error: vec![bytes[pos]],
                again: vec![],
                incomplete: false,
            });
        }
        match lead {
            None => {
                if bytes[pos] >= 0x80 {
                    return Err(Iso2022JpStop {
                        at: pos,
                        error: vec![bytes[pos]],
                        again: vec![],
                        incomplete: false,
                    });
                }
                out.push(bytes[pos]);
                pos += 1;
            }
            Some(l) => {
                let b1 = bytes[pos];
                if !(0x21..=0x7e).contains(&b1) {
                    return Err(Iso2022JpStop {
                        at: pos,
                        error: vec![b1],
                        again: vec![],
                        incomplete: false,
                    });
                }
                let Some(&b2) = bytes.get(pos + 1) else {
                    return Err(Iso2022JpStop {
                        at: pos,
                        error: vec![b1],
                        again: vec![],
                        incomplete: true,
                    });
                };
                if !(0x21..=0x7e).contains(&b2) {
                    return Err(Iso2022JpStop {
                        at: pos,
                        error: vec![b1],
                        again: vec![b2],
                        incomplete: false,
                    });
                }
                out.extend_from_slice(&[l, b1 + 0x80, b2 + 0x80]);
                pos += 2;
            }
        }
    }
    Ok((out, lead))
}

/// The ISO-2022-JP bytes for the stateless-ISO-2022-JP `bytes`, or
/// `Err(offset)` at the first sequence ISO-2022-JP cannot hold — the
/// single-byte sets `0x81..=0x8F` name and the two-byte ones other
/// than JIS X 0208 — starting in the designation `start` and closing
/// back to ASCII only when `close`: a converter emits that last escape
/// from `#finish`, not from every `#convert` (#1609).
pub(crate) fn stateless_to_iso2022jp_from(
    bytes: &[u8],
    start: Option<u8>,
    close: bool,
) -> std::result::Result<(Vec<u8>, Option<u8>), usize> {
    let mut out = Vec::with_capacity(bytes.len());
    let mut lead: Option<u8> = start;
    let mut pos = 0;
    while pos < bytes.len() {
        match bytes[pos] {
            b @ 0x00..=0x7f => {
                if lead.take().is_some() {
                    out.extend_from_slice(b"\x1b(B");
                }
                out.push(b);
                pos += 1;
            }
            l @ (0x90 | 0x92)
                if matches!(bytes.get(pos + 1), Some(0xa1..=0xfe))
                    && matches!(bytes.get(pos + 2), Some(0xa1..=0xfe)) =>
            {
                if lead != Some(l) {
                    out.extend_from_slice(if l == 0x90 { b"\x1b$@" } else { b"\x1b$B" });
                    lead = Some(l);
                }
                out.push(bytes[pos + 1] - 0x80);
                out.push(bytes[pos + 2] - 0x80);
                pos += 3;
            }
            _ => return Err(pos),
        }
    }
    // A run of cells is closed off, so the bytes end in ASCII.
    if close && lead.take().is_some() {
        out.extend_from_slice(b"\x1b(B");
    }
    Ok((out, lead))
}

/// The JIS X 0208 cell CP50220 writes for each half-width katakana
/// (JIS X 0201's `0xA1..=0xDF`), as its two EUC bytes: the encoding
/// folds the half-width forms into the full-width ones, since
/// ISO-2022-JP proper has no room for JIS X 0201 kana. Read off CRuby
/// 4.0.6 for every kana, alone and followed by the two sound marks.
static CP50220_KANA_FOLD: [u16; 63] = [
    0xa1a3, 0xa1d6, 0xa1d7, 0xa1a2, 0xa1a6, 0xa5f2, 0xa5a1, 0xa5a3, // A1..A8
    0xa5a5, 0xa5a7, 0xa5a9, 0xa5e3, 0xa5e5, 0xa5e7, 0xa5c3, 0xa1bc, // A9..B0
    0xa5a2, 0xa5a4, 0xa5a6, 0xa5a8, 0xa5aa, 0xa5ab, 0xa5ad, 0xa5af, // B1..B8
    0xa5b1, 0xa5b3, 0xa5b5, 0xa5b7, 0xa5b9, 0xa5bb, 0xa5bd, 0xa5bf, // B9..C0
    0xa5c1, 0xa5c4, 0xa5c6, 0xa5c8, 0xa5ca, 0xa5cb, 0xa5cc, 0xa5cd, // C1..C8
    0xa5ce, 0xa5cf, 0xa5d2, 0xa5d5, 0xa5d8, 0xa5db, 0xa5de, 0xa5df, // C9..D0
    0xa5e0, 0xa5e1, 0xa5e2, 0xa5e4, 0xa5e6, 0xa5e8, 0xa5e9, 0xa5ea, // D1..D8
    0xa5eb, 0xa5ec, 0xa5ed, 0xa5ef, 0xa5f3, 0xa1ab, 0xa1ac, // D9..DF
];

/// The full-width cell for the half-width kana `kana` followed by the
/// sound mark `mark` (`0xDE` voiced, `0xDF` semi-voiced), when the two
/// fold into one character: カ..ト and ハ..ホ take the voiced mark, ハ..ホ
/// the semi-voiced one, and the cell is the next one (or the one after)
/// in the row. Anything else keeps the mark as a character of its own —
/// CRuby writes ｳﾞ as ウ゛, not ヴ.
fn cp50220_kana_fold_pair(kana: u8, mark: u8) -> Option<u16> {
    let cell = CP50220_KANA_FOLD[(kana - 0xa1) as usize];
    match (kana, mark) {
        (0xb6..=0xc4 | 0xca..=0xce, 0xde) => Some(cell + 1),
        (0xca..=0xce, 0xdf) => Some(cell + 2),
        _ => None,
    }
}

/// CP50220 / CP50221, the Windows readings of ISO-2022-JP, rewritten
/// as CP51932 (EUC) bytes — the hop CRuby's `convpath` names for the
/// pair, `CP5022x ↔ CP51932`. Both read the same input: the JIS X 0208
/// designations (`ESC $ @`, `ESC $ B`), the ASCII ones (`ESC ( B`,
/// `ESC ( J`), and three ways of spelling JIS X 0201 katakana that
/// ISO-2022-JP proper has none of — `ESC ( I` with the 7-bit bytes,
/// Shift Out / Shift In around them, and the 8-bit bytes `0xA1..=0xDF`
/// as they are. Every kana comes out as EUC-JP's `8E xx` (#1520).
///
/// `start` is the designation in effect from the previous chunk and
/// the result carries the one this chunk leaves: `None` for ASCII,
/// `0x90` inside JIS X 0208-1978 (`ESC $ @`) and `0x92` inside JIS X
/// 0208-1983 (`ESC $ B`), `0x8E` after `ESC ( I` and `0x0E` after
/// Shift Out, which Shift In ends (CRuby returns to ASCII from it, not
/// to the set designated before).
///
/// The two JIS X 0208 sets come out as the same cells and differ in the
/// rows they have ([`cp5022x_has_row`]): a lead byte of a row the set
/// in effect lacks is an invalid sequence of that one byte, and the
/// byte after it starts over as a lead byte (#2976).
pub(crate) fn cp5022x_to_eucjp_from(
    bytes: &[u8],
    start: Option<u8>,
) -> std::result::Result<(Vec<u8>, Option<u8>), Iso2022JpStop> {
    let mut out = Vec::with_capacity(bytes.len());
    let mut state: Option<u8> = start;
    let mut pos = 0;
    while pos < bytes.len() {
        let b = bytes[pos];
        if b == 0x1b {
            let rest = &bytes[pos..];
            match (rest.get(1), rest.get(2)) {
                (Some(b'('), Some(b'B' | b'J')) => state = None,
                (Some(b'$'), Some(b'@')) => state = Some(0x90),
                (Some(b'$'), Some(b'B')) => state = Some(0x92),
                (Some(b'('), Some(b'I')) => state = Some(0x8e),
                (Some(&b1), _) if !matches!(b1, b'(' | b'$') => {
                    return Err(Iso2022JpStop::not_an_escape(pos, b1));
                }
                (Some(&b1), Some(&b2)) => {
                    return Err(Iso2022JpStop {
                        at: pos,
                        error: vec![0x1b, b1],
                        again: vec![b2],
                        incomplete: false,
                    });
                }
                _ => {
                    return Err(Iso2022JpStop {
                        at: pos,
                        error: rest.to_vec(),
                        again: vec![],
                        incomplete: true,
                    });
                }
            }
            pos += 3;
            continue;
        }
        if b == 0x0e {
            state = Some(0x0e);
            pos += 1;
            continue;
        }
        if b == 0x0f {
            state = None;
            pos += 1;
            continue;
        }
        match state {
            None => {
                if b < 0x80 {
                    out.push(b);
                } else if (0xa1..=0xdf).contains(&b) {
                    out.extend_from_slice(&[0x8e, b]);
                } else {
                    return Err(Iso2022JpStop {
                        at: pos,
                        error: vec![b],
                        again: vec![],
                        incomplete: false,
                    });
                }
                pos += 1;
            }
            Some(0x8e | 0x0e) => {
                if (0x21..=0x5f).contains(&b) {
                    out.extend_from_slice(&[0x8e, b | 0x80]);
                } else if (0xa1..=0xdf).contains(&b) {
                    out.extend_from_slice(&[0x8e, b]);
                } else {
                    return Err(Iso2022JpStop {
                        at: pos,
                        error: vec![b],
                        again: vec![],
                        incomplete: false,
                    });
                }
                pos += 1;
            }
            Some(set) => {
                if !cp5022x_has_row(set, b) {
                    return Err(Iso2022JpStop {
                        at: pos,
                        error: vec![b],
                        again: vec![],
                        incomplete: false,
                    });
                }
                let Some(&b2) = bytes.get(pos + 1) else {
                    return Err(Iso2022JpStop {
                        at: pos,
                        error: vec![b],
                        again: vec![],
                        incomplete: true,
                    });
                };
                if !(0x21..=0x7e).contains(&b2) {
                    return Err(Iso2022JpStop {
                        at: pos,
                        error: vec![b],
                        again: vec![b2],
                        incomplete: false,
                    });
                }
                out.extend_from_slice(&[b | 0x80, b2 | 0x80]);
                pos += 2;
            }
        }
    }
    Ok((out, state))
}

/// Whether `lead` starts a cell of the JIS X 0208 set `set` (`0x90`
/// for 1978, `0x92` for 1983) as CP50220 / CP50221 read it, which is
/// CRuby's `fun_si_cp50221_decoder`: rows 1 to 8 and the kanji rows 16
/// to 84 in both, and in the 1983 set also row 13 (NEC's special
/// characters) and rows 89 to 92 (NEC's selection of IBM extensions).
/// No row in between has a character in CP51932.
fn cp5022x_has_row(set: u8, lead: u8) -> bool {
    match lead {
        0x21..=0x28 | 0x30..=0x74 => true,
        0x2d | 0x79..=0x7c => set == 0x92,
        _ => false,
    }
}

/// The CP50220 (`fold_kana`) or CP50221 bytes for the CP51932 (EUC)
/// `bytes`, or `Err(offset)` at the first sequence neither can hold —
/// a JIS X 0212 cell, or bytes that are not CP51932's. JIS X 0208 cells
/// go out under `ESC $ B`; a half-width kana goes out under `ESC ( I`
/// as CP50221 writes it, or folded into its full-width cell — with the
/// sound mark after it, where the pair is one character — as CP50220
/// does. `start` and `close` are as for
/// [`stateless_to_iso2022jp_from`]: the designation left over from the
/// previous chunk, and whether the bytes end in ASCII.
pub(crate) fn eucjp_to_cp5022x_from(
    bytes: &[u8],
    start: Option<u8>,
    close: bool,
    fold_kana: bool,
) -> std::result::Result<(Vec<u8>, Option<u8>), usize> {
    let mut out = Vec::with_capacity(bytes.len() + 8);
    let mut state: Option<u8> = start;
    let mut pos = 0;
    let designate = |out: &mut Vec<u8>, state: &mut Option<u8>, set: Option<u8>| {
        if *state != set {
            out.extend_from_slice(match set {
                None => b"\x1b(B",
                Some(0x8e) => b"\x1b(I",
                Some(_) => b"\x1b$B",
            });
            *state = set;
        }
    };
    while pos < bytes.len() {
        match bytes[pos] {
            b @ 0x00..=0x7f => {
                designate(&mut out, &mut state, None);
                out.push(b);
                pos += 1;
            }
            0x8e if matches!(bytes.get(pos + 1), Some(0xa1..=0xdf)) => {
                let kana = bytes[pos + 1];
                if fold_kana {
                    let mark = match (bytes.get(pos + 2), bytes.get(pos + 3)) {
                        (Some(0x8e), Some(&m @ (0xde | 0xdf))) => Some(m),
                        _ => None,
                    };
                    let (cell, n) = match mark.and_then(|m| cp50220_kana_fold_pair(kana, m)) {
                        Some(cell) => (cell, 4),
                        None => (CP50220_KANA_FOLD[(kana - 0xa1) as usize], 2),
                    };
                    designate(&mut out, &mut state, Some(0x92));
                    out.push((cell >> 8) as u8 & 0x7f);
                    out.push(cell as u8 & 0x7f);
                    pos += n;
                } else {
                    designate(&mut out, &mut state, Some(0x8e));
                    out.push(kana & 0x7f);
                    pos += 2;
                }
            }
            0xa1..=0xfe if matches!(bytes.get(pos + 1), Some(0xa1..=0xfe)) => {
                designate(&mut out, &mut state, Some(0x92));
                out.push(bytes[pos] & 0x7f);
                out.push(bytes[pos + 1] & 0x7f);
                pos += 2;
            }
            _ => return Err(pos),
        }
    }
    if close {
        designate(&mut out, &mut state, None);
    }
    Ok((out, state))
}

/// The EUC-JP bytes the stateless-ISO-2022-JP `bytes` stand for, or
/// `Err(offset)` at the first sequence that is not stateless's.
///
/// stateless-ISO-2022-JP is ISO-2022-JP with the character set named
/// by a lead byte instead of by an escape sequence still in effect,
/// and the cell after it written exactly as EUC-JP writes it. So the
/// conversion out of it is this rewrite followed by EUC-JP's own — the
/// chain CRuby names in its errors, `stateless-ISO-2022-JP to EUC-JP
/// to UTF-8` (#1600).
///
/// `0x90` and `0x92` are JIS X 0208, 1978 and 1983; CRuby maps them to
/// the same cells. The rest of the `0x90..=0x99` range the walk
/// accepts converts nowhere, so it is malformed *here* even though
/// `valid_encoding?` is true for it — the same split the Big5 family
/// and CP949 have.
pub(crate) fn stateless_iso2022jp_to_eucjp(bytes: &[u8]) -> std::result::Result<Vec<u8>, usize> {
    let mut out = Vec::with_capacity(bytes.len());
    let mut pos = 0;
    while pos < bytes.len() {
        match bytes[pos] {
            0x0e | 0x0f | 0x1b => return Err(pos),
            b @ 0x00..=0x7f => {
                out.push(b);
                pos += 1;
            }
            0x90 | 0x92
                if matches!(bytes.get(pos + 1), Some(0xa1..=0xfe))
                    && matches!(bytes.get(pos + 2), Some(0xa1..=0xfe)) =>
            {
                out.extend_from_slice(&bytes[pos + 1..pos + 3]);
                pos += 3;
            }
            _ => return Err(pos),
        }
    }
    Ok(out)
}

/// The stateless-ISO-2022-JP bytes for the EUC-JP `bytes`, or
/// `Err(offset)` at the first character stateless has no cell for.
///
/// Only JIS X 0208 and ASCII are in it: EUC-JP's half-width katakana
/// (`0x8E` + one byte) and JIS X 0212 (`0x8F` + a cell) have nowhere
/// to go, which is what makes them an undefined conversion — the same
/// two EUC-JP forms ISO-2022-JP itself cannot spell (#1600).
pub(crate) fn eucjp_to_stateless_iso2022jp(bytes: &[u8]) -> std::result::Result<Vec<u8>, usize> {
    let mut out = Vec::with_capacity(bytes.len());
    let mut pos = 0;
    while pos < bytes.len() {
        match bytes[pos] {
            b @ 0x00..=0x7f => {
                out.push(b);
                pos += 1;
            }
            0xa1..=0xfe if matches!(bytes.get(pos + 1), Some(0xa1..=0xfe)) => {
                out.push(0x92);
                out.extend_from_slice(&bytes[pos..pos + 2]);
                pos += 2;
            }
            _ => return Err(pos),
        }
    }
    Ok(out)
}

/// CESU-8's bytes for `s`.
///
/// Below `U+10000` the bytes are UTF-8's; above it the character is its
/// UTF-16 surrogate pair, and each half is written as if it were an
/// ordinary three-byte character. So a conversion into CESU-8 is UTF-8
/// plus this rewrite, exactly as one into `UTF8-MAC` is UTF-8 plus a
/// normalisation (#1562).
pub(crate) fn utf8_to_cesu8(s: &str) -> Vec<u8> {
    let mut out = Vec::with_capacity(s.len());
    let mut buf = [0u8; 4];
    for c in s.chars() {
        let cp = c as u32;
        if cp < 0x10000 {
            out.extend_from_slice(c.encode_utf8(&mut buf).as_bytes());
        } else {
            let c = cp - 0x10000;
            for half in [0xd800 + (c >> 10), 0xdc00 + (c & 0x3ff)] {
                out.push(0xe0 | (half >> 12) as u8);
                out.push(0x80 | ((half >> 6) & 0x3f) as u8);
                out.push(0x80 | (half & 0x3f) as u8);
            }
        }
    }
    out
}

/// The UTF-8 bytes of the CESU-8 `bytes`, or `None` if they are not
/// well-formed CESU-8 (the caller reports the offending sequence).
pub(crate) fn cesu8_to_utf8(bytes: &[u8]) -> Option<String> {
    let mut out = String::with_capacity(bytes.len());
    let mut pos = 0;
    while pos < bytes.len() {
        let PreciseLen::Char(n) = cesu8_precise_len(bytes, pos) else {
            return None;
        };
        if n == 6 {
            let half = |i: usize| -> u32 {
                (((bytes[i] & 0x0f) as u32) << 12)
                    | (((bytes[i + 1] & 0x3f) as u32) << 6)
                    | ((bytes[i + 2] & 0x3f) as u32)
            };
            let cp = 0x10000 + ((half(pos) - 0xd800) << 10) + (half(pos + 3) - 0xdc00);
            // The walk proved both halves are surrogates in range, so
            // the pair names a character of the supplementary planes.
            out.push(char::from_u32(cp)?);
        } else {
            // Below `U+10000` and not a surrogate: the same bytes are
            // this character's UTF-8, so they go out as they came in.
            out.push_str(std::str::from_utf8(&bytes[pos..pos + n]).ok()?);
        }
        pos += n;
    }
    Some(out)
}

pub(crate) const SJIS_VARIANTS: &[(&str, &str)] = &[
    ("Shift_JIS", "SHIFT_JIS"),
    ("Windows-31J", "WINDOWS_31J"),
    // Rides the Shift_JIS walk and has no converter of its own in
    // CRuby either, so only its name is kept apart (#1471).
    ("MacJapanese", "MACJAPANESE"),
    // The carrier sets: Windows-31J's cells, with a block of them
    // reading as one Japanese carrier's emoji (#1573).
    ("SJIS-DoCoMo", "SJIS_DOCOMO"),
    ("SJIS-KDDI", "SJIS_KDDI"),
    ("SJIS-SoftBank", "SJIS_SOFTBANK"),
];

/// Index of `Windows-31J` in [`SJIS_VARIANTS`] — the member whose
/// cells the carriers are a difference from.
pub(crate) const WINDOWS_31J: u8 = sjis_variant_index("WINDOWS_31J");
/// Index of `MacJapanese`, which has no converter at all.
pub(crate) const MACJAPANESE: u8 = sjis_variant_index("MACJAPANESE");
/// The three carrier members, in [`SJIS_VARIANTS`] order.
pub(crate) const SJIS_DOCOMO: u8 = sjis_variant_index("SJIS_DOCOMO");
pub(crate) const SJIS_KDDI: u8 = sjis_variant_index("SJIS_KDDI");
pub(crate) const SJIS_SOFTBANK: u8 = sjis_variant_index("SJIS_SOFTBANK");

/// Look up a [`SJIS_VARIANTS`] index by its constant suffix.
pub(crate) const fn sjis_variant_index(konst: &str) -> u8 {
    let mut i = 0;
    while i < SJIS_VARIANTS.len() {
        if const_str_eq(SJIS_VARIANTS[i].1.as_bytes(), konst.as_bytes()) {
            return i as u8;
        }
        i += 1;
    }
    panic!("SJIS_VARIANTS has no such constant suffix")
}

pub(crate) const EUC_JP_VARIANTS: &[(&str, &str)] = &[
    ("EUC-JP", "EUC_JP"),
    ("eucJP-ms", "EUCJP_MS"),
    ("CP51932", "CP51932"),
    ("EUC-JIS-2004", "EUC_JIS_2004"),
];

/// Look up an [`EUC_JP_VARIANTS`] index by its constant suffix.
pub(crate) const fn euc_jp_variant_index(konst: &str) -> u8 {
    let mut i = 0;
    while i < EUC_JP_VARIANTS.len() {
        if const_str_eq(EUC_JP_VARIANTS[i].1.as_bytes(), konst.as_bytes()) {
            return i as u8;
        }
        i += 1;
    }
    panic!("EUC_JP_VARIANTS has no such constant suffix")
}

const fn const_str_eq(a: &[u8], b: &[u8]) -> bool {
    if a.len() != b.len() {
        return false;
    }
    let mut i = 0;
    while i < a.len() {
        if a[i] != b[i] {
            return false;
        }
        i += 1;
    }
    true
}

pub(crate) const OTHER_ENC_NAMES: &[&str] = &[
    "UTF-7",
    "CP50220",
    "CP50221",
    "UTF-16",
    "UTF-32",
    // EBCDIC, and the two stateful ISO-2022-JP variants. All three are
    // dummy in CRuby, so raw bytes with a preserved name is the whole
    // of what they need (#1555).
    "IBM037",
    "ISO-2022-JP-2",
    "ISO-2022-JP-KDDI",
];

/// The dummy encodings defined at run time (`rb_define_dummy_encoding`
/// from a C extension), as the [`Encoding::Other`] payloads after
/// [`OTHER_ENC_NAMES`]'s: CRuby builds one as a replica of ASCII-8BIT
/// flagged dummy, which is what an `Other` encoding is (raw bytes, not
/// ASCII-compatible, the name preserved).
///
/// The table is per process, as an `Encoding`'s name is; which of these
/// names an interpreter knows is its own `Encoding.list`
/// (`Globals::encoding_list`). A name is added once and kept, so its
/// payload stays the same for every interpreter that defines it.
static DYNAMIC_DUMMY_NAMES: std::sync::RwLock<Vec<&'static str>> =
    std::sync::RwLock::new(Vec::new());
/// `DYNAMIC_DUMMY_NAMES.len()`, read without the lock: a name lookup
/// that misses every static table asks it first, and it is nearly
/// always 0.
static DYNAMIC_DUMMY_COUNT: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);

/// The run-time dummy encoding named `name` (ASCII case ignored, as
/// every encoding name lookup ignores it).
pub(crate) fn dynamic_dummy_encoding(name: &str) -> Option<Encoding> {
    if DYNAMIC_DUMMY_COUNT.load(std::sync::atomic::Ordering::Acquire) == 0 {
        return None;
    }
    let names = DYNAMIC_DUMMY_NAMES.read().unwrap();
    let i = names.iter().position(|n| n.eq_ignore_ascii_case(name))?;
    Some(Encoding::Other((OTHER_ENC_NAMES.len() + i) as u8))
}

/// The run-time dummy encoding for `name`, added to the table when it
/// is not there yet. `None` once the `u8` payload space is used up.
pub(crate) fn define_dynamic_dummy_encoding(name: &str) -> Option<Encoding> {
    if let Some(enc) = dynamic_dummy_encoding(name) {
        return Some(enc);
    }
    let mut names = DYNAMIC_DUMMY_NAMES.write().unwrap();
    let i = OTHER_ENC_NAMES.len() + names.len();
    if i > u8::MAX as usize {
        return None;
    }
    names.push(Box::leak(name.to_string().into_boxed_str()));
    DYNAMIC_DUMMY_COUNT.store(names.len(), std::sync::atomic::Ordering::Release);
    Some(Encoding::Other(i as u8))
}

/// `name` is a dummy encoding defined at run time.
pub(crate) fn is_dynamic_dummy_name(name: &str) -> bool {
    dynamic_dummy_encoding(name).is_some()
}

/// The name of an [`Encoding::Other`] payload.
fn other_encoding_name(i: u8) -> &'static str {
    match OTHER_ENC_NAMES.get(i as usize) {
        Some(name) => name,
        None => DYNAMIC_DUMMY_NAMES.read().unwrap()[i as usize - OTHER_ENC_NAMES.len()],
    }
}

/// `(display name, `Encoding::<CONST>` suffix)` for
/// [`Encoding::NamedByte`] variants — ASCII-compatible byte
/// encodings monoruby name-preserves but has no native codec for.
/// The index is the `Encoding::NamedByte` payload. The constant
/// suffix must match a registered `Encoding::*` constant so
/// `__ENCODING__` can load it.
pub(crate) const NAMED_BYTE_ENCODINGS: &[(&str, &str)] = &[
    ("Big5", "Big5"),
    ("Big5-HKSCS", "Big5_HKSCS"),
    ("Big5-UAO", "Big5_UAO"),
    ("GBK", "GBK"),
    ("GB2312", "GB2312"),
    ("GB18030", "GB18030"),
    ("GB12345", "GB12345"),
    ("EUC-KR", "EUC_KR"),
    ("EUC-TW", "EUC_TW"),
    ("CP949", "CP949"),
    ("TIS-620", "TIS_620"),
    // Single-byte national sets with no codec, like the rest of this
    // table: the Arabic and Thai DOS pages, and the ISO-646 Chinese
    // variant (#1555).
    ("IBM720", "IBM720"),
    ("Windows-874", "Windows_874"),
    ("GB1988", "GB1988"),
    // Big5 variants: same byte structure as their base (checked over
    // every one- and two-byte sequence), so they ride its walk and
    // keep their own names.
    ("CP950", "CP950"),
    ("CP951", "CP951"),
    // ISO-2022-JP's repertoire without the escapes. CRuby names them
    // with the EUC-JP family, but their byte structure is their own
    // (#1562).
    ("stateless-ISO-2022-JP", "STATELESS_ISO_2022_JP"),
    ("stateless-ISO-2022-JP-KDDI", "STATELESS_ISO_2022_JP_KDDI"),
    ("KOI8-R", "KOI8_R"),
    ("KOI8-U", "KOI8_U"),
    ("Windows-1250", "Windows_1250"),
    ("Windows-1251", "Windows_1251"),
    ("Windows-1252", "Windows_1252"),
    ("Windows-1253", "Windows_1253"),
    ("Windows-1254", "Windows_1254"),
    ("Windows-1255", "Windows_1255"),
    ("Windows-1256", "Windows_1256"),
    ("Windows-1257", "Windows_1257"),
    ("Windows-1258", "Windows_1258"),
    ("IBM437", "IBM437"),
    ("IBM737", "IBM737"),
    ("IBM775", "IBM775"),
    // CRuby's canonical name for code page 850 is `CP850`; the
    // constant stays `Encoding::IBM850` (with `Encoding::CP850` beside
    // it) as it does for the rest of the family (#1520).
    ("CP850", "IBM850"),
    ("IBM852", "IBM852"),
    ("IBM855", "IBM855"),
    // CP852 / CP855 are *separate* encodings from IBM852 / IBM855 in
    // CRuby, each with a single name — not the two-name pairs the rest
    // of the family forms. They were an alias of the IBM ones here,
    // which is a different encoding to answer with (#1555).
    ("CP852", "CP852"),
    ("CP855", "CP855"),
    ("IBM857", "IBM857"),
    ("IBM860", "IBM860"),
    ("IBM861", "IBM861"),
    ("IBM862", "IBM862"),
    ("IBM863", "IBM863"),
    ("IBM864", "IBM864"),
    ("IBM865", "IBM865"),
    ("IBM866", "IBM866"),
    ("IBM869", "IBM869"),
    // Not a national codepage, but the same shape: ASCII-compatible,
    // name-preserved, no codec (so `Encoding::Converter.new` refuses
    // it while 7-bit content still converts).
    ("Emacs-Mule", "Emacs_Mule"),
    // The Mac OS script encodings. Eight of them have a table of their
    // own (`transcode::single_byte_table`); CRuby has
    // no converter at all for `macCentEuro` and `macThai`, so those two
    // are name-only, which is what this variant is for. CRuby spells
    // the family with a lowercase `mac` — `MacJapanese` is the one
    // exception, and it is a Shift_JIS variant rather than one of these.
    ("macRoman", "MacRoman"),
    ("macCyrillic", "MacCyrillic"),
    ("macCentEuro", "MacCentEuro"),
    ("macCroatian", "MacCroatian"),
    ("macGreek", "MacGreek"),
    ("macIceland", "MacIceland"),
    ("macRomania", "MacRomania"),
    ("macThai", "MacThai"),
    ("macTurkish", "MacTurkish"),
    ("macUkraine", "MacUkraine"),
    // Not a national byte encoding at all: CESU-8 is here because what
    // it needs from this table is a name of its own and a byte walk,
    // and those are what the table carries. Its codec is a wrapper
    // around UTF-8's, in `transcode_bytes_with_opts` (#1562).
    ("CESU-8", "CESU_8"),
];

/// Index of `Emacs-Mule` in [`NAMED_BYTE_ENCODINGS`]. It is the one
/// entry monoruby validates rather than passing through as raw bytes,
/// so `classify` and the character walk single it out by index rather
/// than by name.
///
/// Found at compile time: written out as a number, inserting an entry
/// anywhere above it in the table silently re-pointed it at whatever
/// moved into the slot (#1555).
pub(crate) const EMACS_MULE: u8 = named_byte_index_const("Emacs_Mule");

/// Index of `CESU-8` in [`NAMED_BYTE_ENCODINGS`], found the same way
/// and for the same reason.
pub(crate) const CESU_8: u8 = named_byte_index_const("CESU_8");

/// [`named_byte_index`] for a `const` context. Panics — at compile
/// time — on a constant suffix the table does not carry.
const fn named_byte_index_const(konst: &str) -> u8 {
    let mut i = 0;
    while i < NAMED_BYTE_ENCODINGS.len() {
        if const_str_eq(NAMED_BYTE_ENCODINGS[i].1.as_bytes(), konst.as_bytes()) {
            return i as u8;
        }
        i += 1;
    }
    panic!("NAMED_BYTE_ENCODINGS has no such constant suffix")
}

/// What the multibyte sequence at a given offset is — CRuby's
/// `rb_enc_precise_mbclen` three-way answer. Shared by every encoding
/// monoruby walks itself (Emacs-Mule, EUC-JP, Shift_JIS), because the
/// three answers are what `#length`, `#chars` and `#scrub` each need to
/// tell apart: a width to advance by, a tail that is still only a
/// prefix, and a byte no character can start at.
/// Whether a UTF-32 code unit is a character, the way Onigmo's UTF-32
/// walker decides it (and so `valid_encoding?`, `chars`, `inspect` and
/// `scrub`): a unit that is negative as a signed 32-bit value is taken
/// as a character — `"\xFF\xFF\xFF\xFF"` is `"\u{FFFFFFFF}"`, valid —
/// while any other must be a scalar value: at most U+10FFFF and not a
/// surrogate.
pub(crate) fn utf32_unit_is_char(u: u32) -> bool {
    (u as i32) < 0 || (u <= 0x10FFFF && !(0xD800..0xE000).contains(&u))
}

/// The code unit of a UTF-16 / UTF-32 string at `pos`, read in the
/// encoding's byte order; `None` short of a whole unit.
pub(crate) fn unicode_unit_at(bytes: &[u8], pos: usize, enc: Encoding) -> Option<u32> {
    match enc {
        Encoding::Utf16Le => bytes
            .get(pos..pos + 2)
            .map(|b| u16::from_le_bytes([b[0], b[1]]) as u32),
        Encoding::Utf16Be => bytes
            .get(pos..pos + 2)
            .map(|b| u16::from_be_bytes([b[0], b[1]]) as u32),
        Encoding::Utf32Le => bytes
            .get(pos..pos + 4)
            .map(|b| u32::from_le_bytes([b[0], b[1], b[2], b[3]])),
        Encoding::Utf32Be => bytes
            .get(pos..pos + 4)
            .map(|b| u32::from_be_bytes([b[0], b[1], b[2], b[3]])),
        _ => None,
    }
}

/// `rb_enc_precise_mbclen` for the UTF-16 / UTF-32 family: a
/// character (two units for a surrogate pair), a well-formed prefix
/// that wants more bytes, or nothing that starts a character.
pub(crate) fn unicode_unit_precise_len(bytes: &[u8], pos: usize, enc: Encoding) -> PreciseLen {
    let width = enc.unit_width();
    let Some(u) = unicode_unit_at(bytes, pos, enc) else {
        return PreciseLen::NeedMore;
    };
    if width == 4 {
        return if utf32_unit_is_char(u) {
            PreciseLen::Char(4)
        } else {
            PreciseLen::Invalid
        };
    }
    if (0xD800..0xDC00).contains(&u) {
        match unicode_unit_at(bytes, pos + 2, enc) {
            Some(lo) if (0xDC00..0xE000).contains(&lo) => PreciseLen::Char(4),
            Some(_) => PreciseLen::Invalid,
            None => PreciseLen::NeedMore,
        }
    } else if (0xDC00..0xE000).contains(&u) {
        PreciseLen::Invalid
    } else {
        PreciseLen::Char(2)
    }
}

/// The code point of the character `bytes` spells in a UTF-16 / UTF-32
/// encoding (one unit, or a surrogate pair), if it is one.
pub(crate) fn unicode_unit_codepoint(bytes: &[u8], enc: Encoding) -> Option<u32> {
    match unicode_unit_precise_len(bytes, 0, enc) {
        PreciseLen::Char(n) if n == bytes.len() => {
            let u = unicode_unit_at(bytes, 0, enc)?;
            Some(if n == 4 && enc.unit_width() == 2 {
                let lo = unicode_unit_at(bytes, 2, enc)?;
                0x10000 + ((u - 0xD800) << 10) + (lo - 0xDC00)
            } else {
                u
            })
        }
        _ => None,
    }
}

/// The bytes of code point `cp` in a UTF-16 / UTF-32 encoding
/// (`rb_enc_mbcput`), or `None` where the encoding has no character for
/// it (a surrogate or a value past U+10FFFF in UTF-16).
pub(crate) fn unicode_unit_encode(cp: u32, enc: Encoding) -> Option<Vec<u8>> {
    match enc {
        Encoding::Utf32Le => Some(cp.to_le_bytes().to_vec()),
        Encoding::Utf32Be => Some(cp.to_be_bytes().to_vec()),
        Encoding::Utf16Le | Encoding::Utf16Be => {
            if (0xD800..0xE000).contains(&cp) || cp > 0x10FFFF {
                return None;
            }
            let be = enc == Encoding::Utf16Be;
            let put = |out: &mut Vec<u8>, u: u16| {
                out.extend_from_slice(&if be { u.to_be_bytes() } else { u.to_le_bytes() })
            };
            let mut out = Vec::with_capacity(4);
            if cp >= 0x10000 {
                let v = cp - 0x10000;
                put(&mut out, 0xD800 + (v >> 10) as u16);
                put(&mut out, 0xDC00 + (v & 0x3FF) as u16);
            } else {
                put(&mut out, cp as u16);
            }
            Some(out)
        }
        _ => None,
    }
}

/// `rb_enc_precise_mbclen` for every encoding: the width of the
/// character of `enc` starting at `bytes[pos]`, or why there is none.
///
/// UTF-8 (and the variants that store UTF-8) decode; the wide forms
/// walk by code unit; the multibyte CJK sets use their own walkers;
/// US-ASCII has no character above `0x7F`; and every other encoding —
/// BINARY, ISO-8859-N, the single-byte code pages, and the dummies
/// monoruby does not decode — is a byte per character.
pub(crate) fn precise_mbclen(enc: Encoding, bytes: &[u8], pos: usize) -> PreciseLen {
    if let Some((_, precise)) = mbc_walker(enc) {
        return precise(bytes, pos);
    }
    if enc.unit_width() > 1 {
        return unicode_unit_precise_len(bytes, pos, enc);
    }
    if !matches!(enc, Encoding::Utf8(_)) {
        if pos >= bytes.len() {
            return PreciseLen::NeedMore;
        }
        if enc == Encoding::UsAscii && bytes[pos] >= 0x80 {
            return PreciseLen::Invalid;
        }
        return PreciseLen::Char(1);
    }
    // One character is at most four bytes: validating the whole tail
    // would make a walk over a string quadratic (a C extension's
    // `rb_enc_mbclen(p, RSTRING_END(str), enc)` per character).
    let rest = &bytes[pos..bytes.len().min(pos.saturating_add(4))];
    match std::str::from_utf8(rest) {
        Ok(s) => match s.chars().next() {
            Some(c) => PreciseLen::Char(c.len_utf8()),
            None => PreciseLen::NeedMore,
        },
        Err(e) if e.valid_up_to() > 0 => {
            // SAFETY: `valid_up_to` bounds a valid UTF-8 prefix.
            let head = unsafe { std::str::from_utf8_unchecked(&rest[..e.valid_up_to()]) };
            PreciseLen::Char(head.chars().next().unwrap().len_utf8())
        }
        // A truncated tail is "need more"; anything else is invalid here.
        Err(e) if e.error_len().is_none() => PreciseLen::NeedMore,
        Err(_) => PreciseLen::Invalid,
    }
}

/// `rb_enc_mbc_to_codepoint`: the code point of the one character
/// `bytes` spells in `enc`, or `None` when `bytes` is not exactly one
/// character of it.
///
/// Only the Unicode encodings have code points of their own; for every
/// other multibyte encoding CRuby's "code point" is the character's
/// byte image read big-endian (`onigenc_mbn_mbc_to_code`), so `あ` in
/// EUC-JP is `0xA4A2` and a four-byte GB18030 character is a value
/// past `2**31`. A single-byte encoding's character is its byte.
pub(crate) fn enc_codepoint(enc: Encoding, bytes: &[u8]) -> Option<u32> {
    match precise_mbclen(enc, bytes, 0) {
        PreciseLen::Char(n) if n == bytes.len() => {}
        _ => return None,
    }
    match enc {
        Encoding::Utf8(_) => std::str::from_utf8(bytes)
            .ok()?
            .chars()
            .next()
            .map(|c| c as u32),
        Encoding::Utf16Le | Encoding::Utf16Be | Encoding::Utf32Le | Encoding::Utf32Be => {
            unicode_unit_codepoint(bytes, enc)
        }
        Encoding::NamedByte(CESU_8) => cesu8_codepoint(bytes),
        _ => Some(bytes.iter().fold(0u32, |acc, &b| (acc << 8) | b as u32)),
    }
}

/// The scalar a CESU-8 character's bytes stand for: UTF-8's for the
/// three-byte-and-under forms, the pair's for the six-byte form.
fn cesu8_codepoint(bytes: &[u8]) -> Option<u32> {
    let unit = |b: &[u8]| {
        ((b[0] as u32 & 0x0F) << 12) | ((b[1] as u32 & 0x3F) << 6) | (b[2] as u32 & 0x3F)
    };
    match bytes.len() {
        6 => {
            let (hi, lo) = (unit(&bytes[..3]), unit(&bytes[3..]));
            Some(0x10000 + ((hi - 0xD800) << 10) + (lo - 0xDC00))
        }
        _ => std::str::from_utf8(bytes)
            .ok()?
            .chars()
            .next()
            .map(|c| c as u32),
    }
}

/// Why an encoding has no byte sequence for a code point. CRuby draws
/// the same distinction in `rb_enc_uint_chr` and `rb_str_concat`:
/// Onigmo answers either "not a code point of this encoding" or "wider
/// than anything this encoding encodes", and the two get different
/// messages.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum CodepointErr {
    /// The encoding has sequences, just not this one —
    /// `"invalid codepoint 0x%X in %s"`.
    Invalid,
    /// Past the widest sequence the encoding has at all —
    /// `"%u out of char range"`.
    OutOfRange,
}

/// `rb_enc_codelen` + `rb_enc_mbcput` + the `rb_enc_precise_mbclen`
/// check `rb_enc_uint_chr` runs on the result: the bytes of code point
/// `cp` in `enc`, or the refusal.
///
/// The Unicode encodings encode a scalar. Everything else spells the
/// code point's own bytes, big-endian and without leading zero bytes
/// (the inverse of [`enc_codepoint`]), and the sequence is a character
/// only if the encoding's walker reads it back as exactly one: `0x3042`
/// in EUC-JP is the two bytes `30 42`, which are two characters, so it
/// is an invalid code point there. What is *out of range* rather than
/// invalid is per encoding: a value past one byte for a single-byte
/// encoding, past two for the double-byte sets, past three for EUC-JP,
/// past `U+10FFFF` for UTF-8 — and nothing at all for the four-byte
/// sets and the UTF-16 / UTF-32 family, where every refusal is an
/// invalid code point.
pub(crate) fn enc_mbcput(enc: Encoding, cp: u32) -> std::result::Result<Vec<u8>, CodepointErr> {
    let surrogate = (0xD800..0xE000).contains(&cp);
    let bytes = match enc {
        Encoding::Utf8(_) | Encoding::NamedByte(CESU_8) => {
            if cp > 0x10FFFF {
                // Onigmo's UTF-8 knows two "code points" past Unicode:
                // the stand-ins for the bytes `FE` / `FF`, which it
                // writes as those bytes and then cannot read back.
                return Err(if cp >= 0xFFFF_FFFE {
                    CodepointErr::Invalid
                } else {
                    CodepointErr::OutOfRange
                });
            }
            if surrogate {
                return Err(CodepointErr::Invalid);
            }
            let mut buf = [0u8; 4];
            let utf8 = char::from_u32(cp)
                .ok_or(CodepointErr::Invalid)?
                .encode_utf8(&mut buf)
                .as_bytes()
                .to_vec();
            if enc == Encoding::NamedByte(CESU_8) && cp >= 0x10000 {
                // The astral plane is a surrogate pair, each half as
                // a three-byte sequence.
                let v = cp - 0x10000;
                [0xD800 + (v >> 10), 0xDC00 + (v & 0x3FF)]
                    .into_iter()
                    .flat_map(|u| {
                        [
                            0xE0 | (u >> 12) as u8,
                            0x80 | ((u >> 6) & 0x3F) as u8,
                            0x80 | (u & 0x3F) as u8,
                        ]
                    })
                    .collect()
            } else {
                utf8
            }
        }
        Encoding::Utf16Le | Encoding::Utf16Be => {
            unicode_unit_encode(cp, enc).ok_or(CodepointErr::Invalid)?
        }
        Encoding::Utf32Le | Encoding::Utf32Be => {
            if !utf32_unit_is_char(cp) {
                return Err(CodepointErr::Invalid);
            }
            unicode_unit_encode(cp, enc).ok_or(CodepointErr::Invalid)?
        }
        Encoding::UsAscii => {
            if cp > 0xFF {
                return Err(CodepointErr::OutOfRange);
            }
            if cp > 0x7F {
                return Err(CodepointErr::Invalid);
            }
            vec![cp as u8]
        }
        _ => {
            let widest = match enc {
                Encoding::EucJp(_) => 0xFF_FFFF,
                Encoding::Sjis(_) => 0xFFFF,
                _ => match mbc_walker(enc) {
                    Some((2, _)) => 0xFFFF,
                    Some(_) => u32::MAX,
                    None => 0xFF,
                },
            };
            if cp > widest {
                return Err(CodepointErr::OutOfRange);
            }
            let be = cp.to_be_bytes();
            let skip = be.iter().take(3).take_while(|&&b| b == 0).count();
            be[skip..].to_vec()
        }
    };
    match precise_mbclen(enc, &bytes, 0) {
        PreciseLen::Char(n) if n == bytes.len() => Ok(bytes),
        _ => Err(CodepointErr::Invalid),
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum PreciseLen {
    /// A complete character, this many bytes wide.
    Char(usize),
    /// A well-formed prefix: it would still become a character with
    /// more bytes after it.
    NeedMore,
    /// No character can start here.
    Invalid,
}

/// The widest an Emacs-Mule character gets (CRuby's `mbmaxlen`).
const EMACS_MULE_MAX_LEN: usize = 4;

/// The widest a CESU-8 character gets: the six bytes of a surrogate
/// pair.
pub(crate) const CESU8_MAX_LEN: usize = 6;

/// Classify the CESU-8 sequence starting at `bytes[pos]`.
///
/// CESU-8 is UTF-8 with the astral plane spelled the way UTF-16 does:
/// a character above `U+FFFF` is its surrogate pair, and each half of
/// that pair is encoded as if it were an ordinary three-byte
/// character. So the two differences from UTF-8 are that a four-byte
/// sequence is invalid (`F0..FF` starts nothing) and that
/// `ED A0..AF xx` is not a character on its own but the first half of
/// a six-byte one, which must be followed by `ED B0..BF xx`.
///
/// A lone surrogate of either half is therefore invalid, where plain
/// UTF-8 rejects both halves outright and CESU-8 rejects only the
/// unpaired ones. Read off CRuby's own validator over every one- and
/// two-byte sequence and every shape of the six-byte form.
pub(crate) fn cesu8_precise_len(bytes: &[u8], pos: usize) -> PreciseLen {
    let Some(&lead) = bytes.get(pos) else {
        return PreciseLen::NeedMore;
    };
    // The second byte's range is what the lead narrows: `E0` may not
    // encode a value below `U+0800`, and `ED` splits into the plain
    // `D000..D7FF` block and the surrogate halves.
    let (len, second) = match lead {
        0x00..=0x7f => return PreciseLen::Char(1),
        0xc2..=0xdf => (2, 0x80..=0xbf),
        0xe0 => (3, 0xa0..=0xbf),
        0xe1..=0xec | 0xee..=0xef => (3, 0x80..=0xbf),
        0xed => match bytes.get(pos + 1) {
            None => return PreciseLen::NeedMore,
            // A high surrogate: the six-byte form, whose second half
            // has to be a low one.
            Some(0xa0..=0xaf) => return cesu8_surrogate_pair(bytes, pos),
            Some(0x80..=0x9f) => (3, 0x80..=0x9f),
            Some(_) => return PreciseLen::Invalid,
        },
        _ => return PreciseLen::Invalid,
    };
    for (i, range) in std::iter::once(second)
        .chain(std::iter::repeat(0x80..=0xbf))
        .take(len - 1)
        .enumerate()
    {
        match bytes.get(pos + 1 + i) {
            None => return PreciseLen::NeedMore,
            Some(b) if range.contains(b) => {}
            Some(_) => return PreciseLen::Invalid,
        }
    }
    PreciseLen::Char(len)
}

/// The six-byte form, given that `bytes[pos..pos + 2]` is `ED A0..AF`.
fn cesu8_surrogate_pair(bytes: &[u8], pos: usize) -> PreciseLen {
    for (i, range) in [0x80..=0xbf, 0xed..=0xed, 0xb0..=0xbf, 0x80..=0xbf]
        .into_iter()
        .enumerate()
    {
        match bytes.get(pos + 2 + i) {
            None => return PreciseLen::NeedMore,
            Some(b) if range.contains(b) => {}
            Some(_) => return PreciseLen::Invalid,
        }
    }
    PreciseLen::Char(6)
}

/// Classify the Emacs-Mule sequence starting at `bytes[pos]`.
///
/// The lead byte fixes both the width and the range the *second* byte
/// must fall in — that byte is a charset id, and the private charsets
/// are what narrow it — and every byte after that must be
/// `0xA0..=0xFF`. Read off CRuby's own validator (`enc/emacs_mule.c`)
/// and checked against it over the whole lead/continuation space.
pub(crate) fn emacs_mule_precise_len(bytes: &[u8], pos: usize) -> PreciseLen {
    let Some(&lead) = bytes.get(pos) else {
        return PreciseLen::NeedMore;
    };
    let (len, second) = match lead {
        0x00..=0x7f => return PreciseLen::Char(1),
        0x81..=0x8f => (2, 0xa0..=0xff),
        0x90..=0x99 => (3, 0xa0..=0xff),
        0x9a..=0x9b => (3, 0xe0..=0xef),
        0x9c => (4, 0xf0..=0xf4),
        0x9d => (4, 0xf5..=0xfe),
        // 0x80, and everything from 0x9E up, lead nothing.
        _ => return PreciseLen::Invalid,
    };
    let avail = bytes.len() - pos;
    for i in 1..len {
        if i >= avail {
            return PreciseLen::NeedMore;
        }
        let b = bytes[pos + i];
        let ok = if i == 1 {
            second.contains(&b)
        } else {
            b >= 0xa0
        };
        if !ok {
            return PreciseLen::Invalid;
        }
    }
    PreciseLen::Char(len)
}

/// The length of the complete Emacs-Mule character starting at
/// `bytes[pos]`, or `None` when none starts there — a prefix that
/// merely ran out of bytes counts as none.
pub(crate) fn emacs_mule_char_len(bytes: &[u8], pos: usize) -> Option<usize> {
    match emacs_mule_precise_len(bytes, pos) {
        PreciseLen::Char(n) => Some(n),
        _ => None,
    }
}

/// How long the ill-formed subpart starting at `bytes[pos]` is, given
/// that no character starts there.
///
/// CRuby's subparts are not one per byte: a run that is a well-formed
/// *prefix* of a character is one subpart, so Emacs-Mule `90 A0 20`
/// gives one replacement and then keeps the `0x20`. `enc_str_scrub`
/// finds the run by shortening the window until the prefix would only
/// need more bytes; this is that walk. An encoding whose `mbmaxlen` is
/// 2 can never have such a run, so it always answers 1.
fn ill_formed_run(
    bytes: &[u8],
    pos: usize,
    max_len: usize,
    precise: fn(&[u8], usize) -> PreciseLen,
) -> usize {
    let mut clen = max_len.min(bytes.len() - pos);
    if clen <= 2 {
        return 1;
    }
    clen -= 1;
    while clen > 1 && precise(&bytes[..pos + clen], pos) != PreciseLen::NeedMore {
        clen -= 1;
    }
    clen
}

/// One piece of a [`walk_mbc`] walk.
pub(crate) enum MbcPiece<'a> {
    /// A complete character.
    Char(&'a [u8]),
    /// One ill-formed subpart, whole.
    Bad(&'a [u8]),
}

/// Walk `bytes` as `precise` sees them, handing each complete
/// character and each ill-formed subpart to `on`.
///
/// The shared half of `String#scrub` and its block form: both need the
/// same notion of where one subpart ends and the next begins, and they
/// differ only in what they put in its place. A prefix at the very end
/// is one subpart covering the whole tail, and ends the walk.
pub(crate) fn walk_mbc(
    bytes: &[u8],
    max_len: usize,
    precise: fn(&[u8], usize) -> PreciseLen,
    on: impl FnMut(MbcPiece<'_>) -> Result<()>,
) -> Result<()> {
    walk_mbc_with(bytes, max_len, precise, IllFormed::Run, on)
}

/// How much of the buffer one ill-formed piece covers.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum IllFormed {
    /// A *run*: the bytes that start no character, and a truncated
    /// character's whole tail, are each one piece. `#scrub` replaces
    /// them once however many bytes they have.
    Run,
    /// One byte, then look again. `rb_str_inspect` advances
    /// `mbminlen` — one byte in every encoding walked here — on any
    /// byte that starts no character, so GB18030's `81 30` is a bad
    /// `\x81` followed by the *printable* `0` rather than two escapes,
    /// and EUC-TW's `8E A1 A1 41` is a bad `\x8E` and then a whole
    /// character (#1473).
    Byte,
}

/// [`walk_mbc`], with the caller's reading of an ill-formed piece.
pub(crate) fn walk_mbc_with(
    bytes: &[u8],
    max_len: usize,
    precise: fn(&[u8], usize) -> PreciseLen,
    ill_formed: IllFormed,
    mut on: impl FnMut(MbcPiece<'_>) -> Result<()>,
) -> Result<()> {
    let mut pos = 0;
    while pos < bytes.len() {
        match precise(bytes, pos) {
            PreciseLen::Char(n) => {
                on(MbcPiece::Char(&bytes[pos..pos + n]))?;
                pos += n;
            }
            _ if ill_formed == IllFormed::Byte => {
                on(MbcPiece::Bad(&bytes[pos..pos + 1]))?;
                pos += 1;
            }
            PreciseLen::NeedMore => {
                on(MbcPiece::Bad(&bytes[pos..]))?;
                return Ok(());
            }
            PreciseLen::Invalid => {
                let clen = ill_formed_run(bytes, pos, max_len, precise);
                on(MbcPiece::Bad(&bytes[pos..pos + clen]))?;
                pos += clen;
            }
        }
    }
    Ok(())
}

/// Copy `bytes`, putting `repl` in place of every ill-formed subpart.
pub(crate) fn scrub_mbc(
    bytes: &[u8],
    repl: &[u8],
    max_len: usize,
    precise: fn(&[u8], usize) -> PreciseLen,
) -> Vec<u8> {
    let mut out = Vec::with_capacity(bytes.len());
    let _ = walk_mbc(bytes, max_len, precise, |piece| {
        match piece {
            MbcPiece::Char(c) => out.extend_from_slice(c),
            MbcPiece::Bad(_) => out.extend_from_slice(repl),
        }
        Ok(())
    });
    out
}

/// Whether `enc` can be one whose printable non-ASCII characters
/// `#inspect` copies as they are when it is the result encoding — one
/// [`native_mbc_walker`] walks, or a single-byte one with a printable
/// table ([`single_byte_print_table`]): a test cheap enough to inline
/// ahead of them on every `#inspect`, which a `C` locale (US-ASCII) and
/// a UTF-8 one fail at once.
#[inline]
pub(crate) fn may_be_native_mbc(enc: Encoding) -> bool {
    matches!(
        enc,
        Encoding::Sjis(_) | Encoding::EucJp(_) | Encoding::NamedByte(_) | Encoding::Iso8859(_)
    )
}

/// The bytes 0x80..=0xFF a single-byte, ASCII-compatible encoding
/// prints — bit `b - 0x80` set when `rb_enc_isprint(b, enc)` holds — read
/// from Onigmo's ctype for the encoding, which is where CRuby reads it.
/// `None` for an encoding that is not single-byte or has no such table:
/// the IBM / Mac code pages, Windows-1258 and the like are replicas of
/// ASCII-8BIT in CRuby, whose high bytes print nowhere.
///
/// Windows-1255, Windows-1256 and TIS-620 / Windows-874 are CRuby's
/// replicas of ISO-8859-8, ISO-8859-6 and ISO-8859-11, and take their
/// tables.
pub(crate) fn single_byte_print_table(enc: Encoding) -> Option<u128> {
    use naraku_regex::OnigmoEncoding as O;
    let onig = match enc {
        Encoding::Iso8859(_) => super::RegexpInner::onigmo_encoding_for(enc)?,
        Encoding::NamedByte(_) => match enc.name() {
            "Windows-1255" => O::ISO_8859_8,
            "Windows-1256" => O::ISO_8859_6,
            "TIS-620" | "Windows-874" => O::ISO_8859_11,
            "KOI8-R" | "KOI8-U" | "Windows-1250" | "Windows-1251" | "Windows-1252"
            | "Windows-1253" | "Windows-1254" | "Windows-1257" => {
                super::RegexpInner::onigmo_encoding_for(enc)?
            }
            _ => return None,
        },
        _ => return None,
    };
    let ty = onig.as_type();
    // SAFETY: `as_type` points at one of Onigmo's static
    // `OnigEncodingType`s, which live for the whole process; their
    // `is_code_ctype` reads only its arguments and the encoding's own
    // static tables.
    let is_code_ctype = unsafe { (*ty).is_code_ctype }?;
    let mut table = 0u128;
    for b in 0x80u32..=0xFF {
        // SAFETY: as above.
        if unsafe { is_code_ctype(b, naraku_regex::ONIGENC_CTYPE_PRINT, ty) } != 0 {
            table |= 1 << (b - 0x80);
        }
    }
    Some(table)
}

/// Whether byte `b` is printable under [`single_byte_print_table`]'s
/// `table`: every ASCII byte is judged by the ASCII rules, not here.
#[inline]
fn single_byte_prints(table: u128, b: u8) -> bool {
    b >= 0x80 && table & (1 << (b - 0x80)) != 0
}

/// Whether `#inspect` copies the printable non-ASCII characters of a
/// string in `enc` as they are when `enc` is the result encoding:
/// [`RStringInner::inspect_in`] has a walk for it.
pub(crate) fn inspects_natively(enc: Encoding) -> bool {
    native_mbc_walker(enc).is_some() || single_byte_print_table(enc).is_some()
}

/// [`mbc_walker`] for the ASCII-compatible, non-Unicode multibyte
/// encodings only — those whose printable characters `#inspect` copies
/// as they are when the result encoding is theirs
/// ([`RStringInner::inspect_in`]).
pub(crate) fn native_mbc_walker(
    enc: Encoding,
) -> Option<(usize, fn(&[u8], usize) -> PreciseLen)> {
    if matches!(enc, Encoding::NamedByte(CESU_8)) || !enc.is_ascii_compatible() {
        return None;
    }
    mbc_walker(enc)
}

/// The `(mbmaxlen, precise_mbclen)` pair for an encoding monoruby walks
/// itself, or `None` for one it leaves to `encoding_rs` or to a
/// fixed-width rule.
pub(crate) fn mbc_walker(enc: Encoding) -> Option<(usize, fn(&[u8], usize) -> PreciseLen)> {
    match enc {
        Encoding::EucJp(_) => Some((EUCJP_MAX_LEN, eucjp_precise_len)),
        Encoding::Sjis(_) => Some((SJIS_MAX_LEN, sjis_precise_len)),
        Encoding::NamedByte(EMACS_MULE) => Some((EMACS_MULE_MAX_LEN, emacs_mule_precise_len)),
        // The CJK double-byte sets. Without a walk here nothing can
        // tell a character from a stray byte in them, so
        // `valid_encoding?` answered `true` for any bytes at all and
        // `#inspect` split characters down the middle (#1473).
        Encoding::NamedByte(i) => match named_byte_const_name(i) {
            "EUC_KR" | "GB2312" | "GB12345" => Some((2, euckr_precise_len)),
            "EUC_TW" => Some((4, euctw_precise_len)),
            "CP949" => Some((2, cp949_precise_len)),
            "Big5" | "Big5_HKSCS" | "Big5_UAO" | "CP950" | "CP951" => Some((2, big5_precise_len)),
            "STATELESS_ISO_2022_JP" | "STATELESS_ISO_2022_JP_KDDI" => {
                Some((3, stateless_iso2022jp_precise_len))
            }
            "CESU_8" => Some((CESU8_MAX_LEN, cesu8_precise_len)),
            "GBK" => Some((2, gbk_precise_len)),
            "GB18030" => Some((4, gb18030_precise_len)),
            _ => None,
        },
        _ => None,
    }
}

/// Look up a [`Encoding::NamedByte`] index by its normalized
/// (uppercased, `-`/`.`→`_`) constant suffix.
pub(crate) fn named_byte_index(normalized_const: &str) -> Option<u8> {
    NAMED_BYTE_ENCODINGS
        .iter()
        .position(|(_, konst)| konst.eq_ignore_ascii_case(normalized_const))
        .map(|i| i as u8)
}

/// The `Encoding::<CONST>` suffix for a [`Encoding::NamedByte`] payload.
pub(crate) fn named_byte_const_name(index: u8) -> &'static str {
    NAMED_BYTE_ENCODINGS[index as usize].1
}

/// The `Encoding::<CONST>` suffix for an [`Encoding::EucJp`] payload.
pub(crate) fn euc_jp_const_name(index: u8) -> &'static str {
    EUC_JP_VARIANTS[index as usize].1
}

/// The `Encoding::<CONST>` suffix for an [`Encoding::Sjis`] payload.
pub(crate) fn sjis_const_name(index: u8) -> &'static str {
    SJIS_VARIANTS[index as usize].1
}

impl Encoding {
    /// Whether every byte is one character, so that character indices
    /// are byte offsets ([`RStringInner::is_byte_indexed`]).
    pub fn is_byte_indexed(self) -> bool {
        match self {
            Encoding::NamedByte(_) => mbc_walker(self).is_none(),
            Encoding::Ascii8
            | Encoding::UsAscii
            | Encoding::Iso8859(_)
            | Encoding::Other(_)
            | Encoding::Iso2022Jp => true,
            _ => false,
        }
    }

    /// True if the encoding is a strict superset of US-ASCII for
    /// 7-bit bytes — every byte 0..0x80 represents the same ASCII
    /// character regardless of the encoding. UTF-16 / UTF-32 are
    /// not (their code units are 2 / 4 bytes).
    pub fn is_ascii_compatible(self) -> bool {
        !matches!(
            self,
            Self::Utf16Le
                | Self::Utf16Be
                | Self::Utf32Le
                | Self::Utf32Be
                | Self::Iso2022Jp
                | Self::Other(_)
        )
    }

    /// True if the encoding pairs with US-ASCII / UTF-8 such that
    /// existing UTF-8-internal pipelines (`expect_str`,
    /// `String::chars`, regex calls) can run without modification.
    pub fn is_utf8_compatible(self) -> bool {
        matches!(self, Encoding::Utf8(_) | Encoding::UsAscii)
    }

    /// True if `self` and `other` are two *different* members of the
    /// [`UTF8_VARIANTS`] family.
    ///
    /// They hold the same bytes, so every read path treats them alike
    /// and [`Self::is_utf8_compatible`] answers `true` for both — but
    /// CRuby calls them incompatible encodings, and mixing them in one
    /// string raises. The pairwise checks that exempt a UTF-8 /
    /// US-ASCII pair have to exclude this one (#1562).
    pub fn is_distinct_utf8_variant(self, other: Self) -> bool {
        matches!((self, other), (Encoding::Utf8(a), Encoding::Utf8(b)) if a != b)
    }

    /// A wide-character encoding — one whose smallest character is
    /// more than one byte (`rb_enc_mbminlen(enc) != 1`): the UTF-16 /
    /// UTF-32 family, the BOM-carrying dummies included.
    pub fn is_wide(self) -> bool {
        matches!(
            self,
            Encoding::Utf16Le | Encoding::Utf16Be | Encoding::Utf32Le | Encoding::Utf32Be
        ) || matches!(self.name(), "UTF-16" | "UTF-32")
    }

    /// The width of a code unit of a fixed-width encoding: 2 for
    /// UTF-16, 4 for UTF-32, 1 for everything else.
    pub fn unit_width(self) -> usize {
        match self {
            Encoding::Utf16Le | Encoding::Utf16Be => 2,
            Encoding::Utf32Le | Encoding::Utf32Be => 4,
            _ => 1,
        }
    }

    /// True for the encodings `Encoding#dummy?` answers true for in
    /// CRuby (UTF-7, the BOM-carrying UTF-16 / UTF-32, the stateful
    /// ISO-2022-JP family, IBM037): no Regexp can be built in one, and
    /// none is a class path's encoding. The three everyday encodings
    /// are answered without looking at the name.
    pub(crate) fn is_cruby_dummy(self) -> bool {
        !matches!(
            self,
            Encoding::Ascii8 | Encoding::Utf8(_) | Encoding::UsAscii
        ) && transcode::is_cruby_dummy_name(self.name())
    }

    /// True if monoruby has no native byte→character decoder for
    /// this encoding and the bytes are stored opaquely. Used to
    /// route operations down the binary-style path.
    pub fn is_dummy(self) -> bool {
        !matches!(
            self,
            Encoding::Ascii8 | Encoding::Utf8(_) | Encoding::UsAscii
        )
    }

    /// True for the byte-oriented encodings whose 8-bit content runs
    /// through the byte↔U+00XX surrogate space
    /// ([`RStringInner::regex_view`]) rather than direct UTF-8 reads.
    pub fn is_byte_oriented(self) -> bool {
        matches!(
            self,
            Encoding::Ascii8
                | Encoding::Iso8859(_)
                | Encoding::EucJp(_)
                | Encoding::Sjis(_)
                | Encoding::Iso2022Jp
                | Encoding::Other(_)
                | Encoding::NamedByte(_)
        )
    }

    /// Canonical CRuby-facing name. Matches the constant-name suffix
    /// after `Encoding::`, except `_` is rendered as `-` for the
    /// hyphenated forms users see in `Encoding#to_s`.
    pub fn name(self) -> &'static str {
        match self {
            Encoding::Other(i) => other_encoding_name(i),
            Encoding::NamedByte(i) => NAMED_BYTE_ENCODINGS[i as usize].0,
            Encoding::Ascii8 => "ASCII-8BIT",
            Encoding::Utf8(i) => UTF8_VARIANTS[i as usize].0,
            Encoding::UsAscii => "US-ASCII",
            Encoding::Utf16Le => "UTF-16LE",
            Encoding::Utf16Be => "UTF-16BE",
            Encoding::Utf32Le => "UTF-32LE",
            Encoding::Utf32Be => "UTF-32BE",
            Encoding::Iso8859(1) => "ISO-8859-1",
            Encoding::Iso8859(2) => "ISO-8859-2",
            Encoding::Iso8859(3) => "ISO-8859-3",
            Encoding::Iso8859(4) => "ISO-8859-4",
            Encoding::Iso8859(5) => "ISO-8859-5",
            Encoding::Iso8859(6) => "ISO-8859-6",
            Encoding::Iso8859(7) => "ISO-8859-7",
            Encoding::Iso8859(8) => "ISO-8859-8",
            Encoding::Iso8859(9) => "ISO-8859-9",
            Encoding::Iso8859(10) => "ISO-8859-10",
            Encoding::Iso8859(11) => "ISO-8859-11",
            Encoding::Iso8859(13) => "ISO-8859-13",
            Encoding::Iso8859(14) => "ISO-8859-14",
            Encoding::Iso8859(15) => "ISO-8859-15",
            Encoding::Iso8859(16) => "ISO-8859-16",
            Encoding::Iso8859(_) => "ISO-8859-1",
            Encoding::EucJp(i) => EUC_JP_VARIANTS[i as usize].0,
            Encoding::Sjis(i) => SJIS_VARIANTS[i as usize].0,
            Encoding::Iso2022Jp => "ISO-2022-JP",
        }
    }

    /// Inspect form used by `Encoding#inspect` /
    /// `RStringInner::str_encoding`'s i-var label.
    pub fn inspect_label(self) -> String {
        match self {
            Encoding::Ascii8 => "BINARY (ASCII-8BIT)".to_string(),
            other => other.name().to_string(),
        }
    }

    /// Walk `bytes` and classify them into a `CodeRange` for *this*
    /// encoding. Used to populate the `cr` cache lazily.
    pub fn classify(self, bytes: &[u8]) -> CodeRange {
        if bytes.is_empty() {
            return CodeRange::SevenBit;
        }
        // Quick path: bytes that are all ASCII are SevenBit under any
        // ASCII-compatible encoding (UTF-8/US-ASCII/EUC-JP/SJIS/
        // ISO-8859-*). UTF-16/32 don't qualify even for "abc" (since
        // their code units are 2/4 bytes), so skip the fast path.
        if self.is_ascii_compatible() && bytes.is_ascii() {
            return CodeRange::SevenBit;
        }
        match self {
            Encoding::UsAscii => {
                // US-ASCII permits *only* 7-bit bytes; the SevenBit
                // fast path above handles the all-ASCII case, so
                // anything reaching here has at least one high byte
                // and is therefore Broken.
                CodeRange::Broken
            }
            Encoding::Utf8(_) => match std::str::from_utf8(bytes) {
                Ok(_) => CodeRange::Valid,
                Err(_) => CodeRange::Broken,
            },
            Encoding::Ascii8 => CodeRange::Valid, // every byte is "valid"
            // Emacs-Mule has no codec either, but it does have a
            // shape, and CRuby reports a byte that does not fit it as
            // broken — which is what lets `String#scrub` and
            // `#encode(invalid: :replace)` see anything to replace.
            Encoding::NamedByte(EMACS_MULE) => {
                let mut pos = 0;
                while pos < bytes.len() {
                    match emacs_mule_char_len(bytes, pos) {
                        Some(n) => pos += n,
                        None => return CodeRange::Broken,
                    }
                }
                CodeRange::Valid
            }
            // The CJK double-byte sets have no codec here either, but
            // they do have a shape, and CRuby reports bytes that do not
            // fit it as broken — which is what `#valid_encoding?`,
            // `#scrub` and `invalid: :replace` all key off (#1473).
            Encoding::NamedByte(_) if mbc_walker(self).is_some() => {
                let (_, precise) = mbc_walker(self).expect("just checked");
                let mut pos = 0;
                while pos < bytes.len() {
                    match precise(bytes, pos) {
                        PreciseLen::Char(n) => pos += n,
                        _ => return CodeRange::Broken,
                    }
                }
                CodeRange::Valid
            }
            // No native codec and no shape: raw bytes, every sequence
            // "valid". ISO-2022-JP belongs here with the other dummy
            // encodings (UTF-7, CP50220/1, …): it is stateful, so Ruby
            // gives it no character decoder at all and every byte
            // string labelled with it is valid. Decoding it to look
            // for truncated escapes, as this used to, made the same
            // bytes Broken here and Valid as CP50220 — its own variant
            // — and `valid_encoding?` answer `false` where CRuby says
            // `true` (#1554).
            Encoding::Other(_) | Encoding::NamedByte(_) | Encoding::Iso2022Jp => CodeRange::Valid,
            Encoding::Iso8859(_) => CodeRange::Valid, // every byte 0..256 represents a glyph
            // For encodings we don't decode natively, treat any
            // sequence as Valid unless its byte count contradicts
            // the code-unit width.
            // The surrogate rules are part of the encoding, not of
            // Unicode alone: a lone half is Broken in UTF-16, and a
            // UTF-32 unit must be a scalar value.
            Encoding::Utf16Le | Encoding::Utf16Be => {
                if bytes.len() % 2 != 0 {
                    return CodeRange::Broken;
                }
                let be = self == Encoding::Utf16Be;
                let unit = |i: usize| {
                    let (hi, lo) = if be {
                        (bytes[i], bytes[i + 1])
                    } else {
                        (bytes[i + 1], bytes[i])
                    };
                    ((hi as u32) << 8) | lo as u32
                };
                let mut i = 0;
                while i < bytes.len() {
                    let u = unit(i);
                    if (0xD800..0xDC00).contains(&u) {
                        // A high surrogate needs a low one after it.
                        if i + 4 > bytes.len() || !(0xDC00..0xE000).contains(&unit(i + 2)) {
                            return CodeRange::Broken;
                        }
                        i += 4;
                    } else if (0xDC00..0xE000).contains(&u) {
                        // A low surrogate on its own.
                        return CodeRange::Broken;
                    } else {
                        i += 2;
                    }
                }
                CodeRange::Valid
            }
            Encoding::Utf32Le | Encoding::Utf32Be => {
                if bytes.len() % 4 != 0 {
                    return CodeRange::Broken;
                }
                let be = self == Encoding::Utf32Be;
                for unit in bytes.chunks_exact(4) {
                    let u = if be {
                        u32::from_be_bytes([unit[0], unit[1], unit[2], unit[3]])
                    } else {
                        u32::from_le_bytes([unit[0], unit[1], unit[2], unit[3]])
                    };
                    if !utf32_unit_is_char(u) {
                        return CodeRange::Broken;
                    }
                }
                CodeRange::Valid
            }
            Encoding::EucJp(_) | Encoding::Sjis(_) => {
                let char_w = if matches!(self, Encoding::EucJp(_)) {
                    eucjp_char_width
                } else {
                    sjis_char_width
                };
                let mut i = 0;
                while i < bytes.len() {
                    match char_w(&bytes[i..]) {
                        Some(w) => i += w,
                        None => return CodeRange::Broken,
                    }
                }
                CodeRange::Valid
            }
        }
    }

    /// Best-effort encoding-name parser. Recognises every name in
    /// `init_encoding`'s constant table; unknown names raise
    /// `ArgumentError` matching CRuby.
    pub fn try_from_str(s: &str) -> Result<Self> {
        match Self::try_from_static_name(s) {
            Ok(enc) => Ok(enc),
            // A dummy encoding an extension defined at run time.
            Err(err) => dynamic_dummy_encoding(s).ok_or(err),
        }
    }

    fn try_from_static_name(s: &str) -> Result<Self> {
        // CRuby resolves a name through `StringValueCStr`, so an
        // embedded NUL is rejected before any table is consulted, with
        // a message of its own.
        if s.as_bytes().contains(&0) {
            return Err(MonorubyErr::argumenterr("invalid encoding name (NUL byte)"));
        }
        // Normalize: uppercase, replace '-' / '.' with '_'.
        //
        // Every name we recognise is ASCII and short, so normalise into a
        // stack buffer. The obvious
        // `s.to_uppercase().replace('-', "_").replace('.', "_")` allocates
        // three times per call, and this runs on every `IO#getc` /
        // `IO#gets` (three times each, resolving the stream's encodings).
        let mut buf = [0u8; MAX_ENC_NAME];
        let normalized: &str = if s.len() <= MAX_ENC_NAME && s.is_ascii() {
            for (i, b) in s.as_bytes().iter().enumerate() {
                buf[i] = match b {
                    b'-' | b'.' => b'_',
                    b => b.to_ascii_uppercase(),
                };
            }
            // SAFETY: the input was ASCII and every replacement is ASCII.
            unsafe { std::str::from_utf8_unchecked(&buf[..s.len()]) }
        } else {
            // Only reachable for names no encoding has; fall through to
            // the error arm below without a fast path.
            return Err(MonorubyErr::argumenterr(format!(
                "unknown encoding name - {s}"
            )));
        };
        match normalized {
            "UTF_8" | "UTF8" | "CP65001" => Ok(Encoding::UTF8),
            // Apple's HFS+ form. Its bytes are UTF-8, so it shares
            // every storage and iteration path; what differs is the
            // name and the decomposition a conversion applies (#1562).
            "UTF8_MAC" | "UTF_8_MAC" | "UTF_8_HFS" => Ok(Encoding::Utf8(UTF8_MAC)),
            // UTF-8's bytes throughout; a conversion spells a block of
            // characters as the carrier's own emoji instead (#1573).
            "UTF8_DOCOMO" => Ok(Encoding::Utf8(UTF8_DOCOMO)),
            "UTF8_KDDI" => Ok(Encoding::Utf8(UTF8_KDDI)),
            "UTF8_SOFTBANK" => Ok(Encoding::Utf8(UTF8_SOFTBANK)),
            // CESU-8 is not a UTF-8 variant: a four-byte sequence is
            // invalid in it and a surrogate pair is one character, so
            // it has a walk of its own ([`cesu8_precise_len`]) and
            // sits with the encodings that carry their own name.
            "CESU_8" | "CESU8" => Ok(Encoding::NamedByte(CESU_8)),

            // ASCII-incompatible stateful / dummy byte encodings with
            // no native codec: name-preserved, `#inspect` escapes
            // every byte, symbols are quoted (CRuby semantics).
            "UTF_7" | "CP65000" => Ok(Encoding::Other(0)),
            "CP50220" => Ok(Encoding::Other(1)),
            "CP50221" => Ok(Encoding::Other(2)),
            "ASCII_8BIT" | "BINARY" => Ok(Encoding::Ascii8),
            "US_ASCII" | "ASCII" | "ANSI_X3_4_1968" | "646" => Ok(Encoding::UsAscii),
            // `"locale"`, `"external"`, `"filesystem"` and `"internal"`
            // are deliberately absent. They name no encoding of their
            // own — CRuby keeps them in the encoding table as aliases it
            // re-points whenever the setting behind them moves — so they
            // cannot be answered by a pure function on the name. This
            // one declines them and the callers that hold the
            // interpreter state resolve them first (#1575).

            // Bare `UTF-16` / `UTF-32` are CRuby's BOM-based *dummy*
            // encodings, distinct from the real `UTF-16LE` / … codecs:
            // ASCII-incompatible, byte-oriented, name-preserved.
            "UTF_16" => Ok(Encoding::Other(3)),
            "UTF_32" => Ok(Encoding::Other(4)),
            "IBM037" | "EBCDIC_CP_US" => Ok(Encoding::Other(5)),
            "ISO_2022_JP_2" | "ISO2022_JP2" => Ok(Encoding::Other(6)),
            "ISO_2022_JP_KDDI" => Ok(Encoding::Other(7)),
            "UTF_16LE" => Ok(Encoding::Utf16Le),
            "UTF_16BE" | "UCS_2BE" => Ok(Encoding::Utf16Be),
            "UTF_32LE" | "UCS_4LE" => Ok(Encoding::Utf32Le),
            "UTF_32BE" | "UCS_4BE" => Ok(Encoding::Utf32Be),

            "ISO_8859_1" | "ISO8859_1" | "LATIN1" => Ok(Encoding::Iso8859(1)),
            "ISO_8859_2" | "ISO8859_2" | "LATIN2" => Ok(Encoding::Iso8859(2)),
            "ISO_8859_3" | "ISO8859_3" | "LATIN3" => Ok(Encoding::Iso8859(3)),
            "ISO_8859_4" | "ISO8859_4" | "LATIN4" => Ok(Encoding::Iso8859(4)),
            "ISO_8859_5" | "ISO8859_5" => Ok(Encoding::Iso8859(5)),
            "ISO_8859_6" | "ISO8859_6" => Ok(Encoding::Iso8859(6)),
            "ISO_8859_7" | "ISO8859_7" => Ok(Encoding::Iso8859(7)),
            "ISO_8859_8" | "ISO8859_8" => Ok(Encoding::Iso8859(8)),
            "ISO_8859_9" | "ISO8859_9" | "LATIN5" => Ok(Encoding::Iso8859(9)),
            "ISO_8859_10" | "ISO8859_10" | "LATIN6" => Ok(Encoding::Iso8859(10)),
            "ISO_8859_11" | "ISO8859_11" => Ok(Encoding::Iso8859(11)),
            "ISO_8859_13" | "ISO8859_13" | "LATIN7" => Ok(Encoding::Iso8859(13)),
            "ISO_8859_14" | "ISO8859_14" | "LATIN8" => Ok(Encoding::Iso8859(14)),
            "ISO_8859_15" | "ISO8859_15" | "LATIN9" => Ok(Encoding::Iso8859(15)),
            "ISO_8859_16" | "ISO8859_16" | "LATIN10" => Ok(Encoding::Iso8859(16)),

            "EUC_JP" | "EUCJP" => Ok(Encoding::EUC_JP),
            // The rest of the family: one codec, their own names. They
            // used to answer as EUC-JP, so a string asked to be
            // `CP51932` came back labelled `EUC-JP` while
            // `Encoding.find` said otherwise (#1562).
            "EUCJP_MS" | "EUCJP_WIN" | "EUC_JP_MS" | "EUC_JP_WIN" => {
                Ok(Encoding::EucJp(euc_jp_variant_index("EUCJP_MS")))
            }
            "CP51932" => Ok(Encoding::EucJp(euc_jp_variant_index("CP51932"))),
            "EUC_JIS_2004" | "EUC_JISX0213" => {
                Ok(Encoding::EucJp(euc_jp_variant_index("EUC_JIS_2004")))
            }
            "STATELESS_ISO_2022_JP" => Ok(Encoding::NamedByte(
                named_byte_index("STATELESS_ISO_2022_JP").unwrap(),
            )),
            "STATELESS_ISO_2022_JP_KDDI" => Ok(Encoding::NamedByte(
                named_byte_index("STATELESS_ISO_2022_JP_KDDI").unwrap(),
            )),
            // Only ISO-2022-JP's own two names. `ISO-2022-JP-2` and
            // `ISO-2022-JP-KDDI` are encodings of their own in CRuby,
            // and answering them with this one relabelled the string
            // as something the caller did not ask for — while
            // `Encoding.find`, which reads the registry rather than
            // this table, rejected the same names outright (#1554).
            // `ISO-2022-JP-2004` is not a Ruby encoding at all.
            // Registering the real ones is #1555.
            "ISO_2022_JP" | "ISO2022_JP" => Ok(Encoding::Iso2022Jp),
            "SHIFT_JIS" => Ok(Encoding::Sjis(sjis_variant_index("SHIFT_JIS"))),
            // MacJapanese is a Shift_JIS variant. monoruby runs it on
            // the Shift_JIS codec and keeps only its name apart, as it
            // does for Windows-31J (#1471).
            "MACJAPANESE" | "MACJAPAN" => Ok(Encoding::Sjis(MACJAPANESE)),
            // The carrier sets ride Windows-31J's walk and differ from
            // it only in what a conversion does (#1573).
            "SJIS_DOCOMO" => Ok(Encoding::Sjis(SJIS_DOCOMO)),
            "SJIS_KDDI" => Ok(Encoding::Sjis(SJIS_KDDI)),
            "SJIS_SOFTBANK" => Ok(Encoding::Sjis(SJIS_SOFTBANK)),
            // CRuby's "SJIS" is an alias of Windows-31J, not of Shift_JIS.
            "WINDOWS_31J" | "CP932" | "CSWINDOWS31J" | "WINDOWS31J" | "PCK" | "SJIS" => {
                Ok(Encoding::Sjis(WINDOWS_31J))
            }

            // ASCII-compatible national byte encodings without a native
            // codec: bytes are stored raw (like ASCII-8BIT) but the
            // declared name is preserved via `Encoding::NamedByte`, so
            // `# encoding: big5` reports `__ENCODING__.name == "Big5"`.
            "BIG5" => Ok(Encoding::NamedByte(named_byte_index("Big5").unwrap())),
            // `:2008` is the year of the revision, and part of the
            // name CRuby answers to (#1520).
            "BIG5_HKSCS" | "BIG5HKSCS" | "BIG5_HKSCS:2008" => {
                Ok(Encoding::NamedByte(named_byte_index("Big5_HKSCS").unwrap()))
            }
            // CP950 / CP951 are encodings of their own rather than
            // aliases of the two above, which is how they were read
            // here (#1555).
            "CP950" => Ok(Encoding::NamedByte(named_byte_index("CP950").unwrap())),
            "CP951" => Ok(Encoding::NamedByte(named_byte_index("CP951").unwrap())),
            "BIG5_UAO" => Ok(Encoding::NamedByte(named_byte_index("Big5_UAO").unwrap())),
            "GBK" | "CP936" => Ok(Encoding::NamedByte(named_byte_index("GBK").unwrap())),
            "GB2312" | "EUC_CN" | "EUCCN" => {
                Ok(Encoding::NamedByte(named_byte_index("GB2312").unwrap()))
            }
            "GB18030" => Ok(Encoding::NamedByte(named_byte_index("GB18030").unwrap())),
            "GB12345" => Ok(Encoding::NamedByte(named_byte_index("GB12345").unwrap())),
            "EUC_KR" | "EUCKR" => Ok(Encoding::NamedByte(named_byte_index("EUC_KR").unwrap())),
            // CP949 is EUC-KR's superset, and a *different* encoding to
            // CRuby: `Encoding::CP949 != Encoding::EUC_KR`, and the name
            // it keeps is the one a conversion error reports (#1471).
            "CP949" => Ok(Encoding::NamedByte(named_byte_index("CP949").unwrap())),
            "EUC_TW" | "EUCTW" => Ok(Encoding::NamedByte(named_byte_index("EUC_TW").unwrap())),
            "TIS_620" | "TIS620" => Ok(Encoding::NamedByte(named_byte_index("TIS_620").unwrap())),
            "IBM720" | "CP720" => Ok(Encoding::NamedByte(named_byte_index("IBM720").unwrap())),
            "WINDOWS_874" | "CP874" => Ok(Encoding::NamedByte(
                named_byte_index("Windows_874").unwrap(),
            )),
            "GB1988" => Ok(Encoding::NamedByte(named_byte_index("GB1988").unwrap())),
            "KOI8_R" | "CP878" => Ok(Encoding::NamedByte(named_byte_index("KOI8_R").unwrap())),
            "KOI8_U" => Ok(Encoding::NamedByte(named_byte_index("KOI8_U").unwrap())),
            "WINDOWS_1250" | "CP1250" => Ok(Encoding::NamedByte(
                named_byte_index("Windows_1250").unwrap(),
            )),
            "WINDOWS_1251" | "CP1251" => Ok(Encoding::NamedByte(
                named_byte_index("Windows_1251").unwrap(),
            )),
            "WINDOWS_1252" | "CP1252" => Ok(Encoding::NamedByte(
                named_byte_index("Windows_1252").unwrap(),
            )),
            "WINDOWS_1253" | "CP1253" => Ok(Encoding::NamedByte(
                named_byte_index("Windows_1253").unwrap(),
            )),
            "WINDOWS_1254" | "CP1254" => Ok(Encoding::NamedByte(
                named_byte_index("Windows_1254").unwrap(),
            )),
            "WINDOWS_1255" | "CP1255" => Ok(Encoding::NamedByte(
                named_byte_index("Windows_1255").unwrap(),
            )),
            "WINDOWS_1256" | "CP1256" => Ok(Encoding::NamedByte(
                named_byte_index("Windows_1256").unwrap(),
            )),
            "WINDOWS_1257" | "CP1257" => Ok(Encoding::NamedByte(
                named_byte_index("Windows_1257").unwrap(),
            )),
            "WINDOWS_1258" | "CP1258" => Ok(Encoding::NamedByte(
                named_byte_index("Windows_1258").unwrap(),
            )),
            "IBM437" | "CP437" => Ok(Encoding::NamedByte(named_byte_index("IBM437").unwrap())),
            "IBM737" | "CP737" => Ok(Encoding::NamedByte(named_byte_index("IBM737").unwrap())),
            "IBM775" | "CP775" => Ok(Encoding::NamedByte(named_byte_index("IBM775").unwrap())),
            "IBM850" | "CP850" => Ok(Encoding::NamedByte(named_byte_index("IBM850").unwrap())),
            "IBM852" => Ok(Encoding::NamedByte(named_byte_index("IBM852").unwrap())),
            "IBM855" => Ok(Encoding::NamedByte(named_byte_index("IBM855").unwrap())),
            "CP852" => Ok(Encoding::NamedByte(named_byte_index("CP852").unwrap())),
            "CP855" => Ok(Encoding::NamedByte(named_byte_index("CP855").unwrap())),
            "IBM857" | "CP857" => Ok(Encoding::NamedByte(named_byte_index("IBM857").unwrap())),
            "IBM860" | "CP860" => Ok(Encoding::NamedByte(named_byte_index("IBM860").unwrap())),
            "IBM861" | "CP861" => Ok(Encoding::NamedByte(named_byte_index("IBM861").unwrap())),
            "IBM862" | "CP862" => Ok(Encoding::NamedByte(named_byte_index("IBM862").unwrap())),
            "IBM863" | "CP863" => Ok(Encoding::NamedByte(named_byte_index("IBM863").unwrap())),
            "IBM864" | "CP864" => Ok(Encoding::NamedByte(named_byte_index("IBM864").unwrap())),
            "IBM865" | "CP865" => Ok(Encoding::NamedByte(named_byte_index("IBM865").unwrap())),
            "IBM866" | "CP866" => Ok(Encoding::NamedByte(named_byte_index("IBM866").unwrap())),
            "IBM869" | "CP869" => Ok(Encoding::NamedByte(named_byte_index("IBM869").unwrap())),

            "EMACS_MULE" => Ok(Encoding::NamedByte(named_byte_index("Emacs_Mule").unwrap())),

            // The Mac OS script encodings keep their own names, and
            // the eight with a table convert through it (#1471).
            "MACROMAN" => Ok(Encoding::NamedByte(named_byte_index("MacRoman").unwrap())),
            "MACCYRILLIC" => Ok(Encoding::NamedByte(
                named_byte_index("MacCyrillic").unwrap(),
            )),
            "MACCENTEURO" => Ok(Encoding::NamedByte(
                named_byte_index("MacCentEuro").unwrap(),
            )),
            "MACCROATIAN" => Ok(Encoding::NamedByte(
                named_byte_index("MacCroatian").unwrap(),
            )),
            "MACGREEK" => Ok(Encoding::NamedByte(named_byte_index("MacGreek").unwrap())),
            "MACICELAND" => Ok(Encoding::NamedByte(named_byte_index("MacIceland").unwrap())),
            "MACROMANIA" => Ok(Encoding::NamedByte(named_byte_index("MacRomania").unwrap())),
            "MACTHAI" => Ok(Encoding::NamedByte(named_byte_index("MacThai").unwrap())),
            "MACTURKISH" => Ok(Encoding::NamedByte(named_byte_index("MacTurkish").unwrap())),
            "MACUKRAINE" => Ok(Encoding::NamedByte(named_byte_index("MacUkraine").unwrap())),

            _ => Err(MonorubyErr::argumenterr(format!(
                "unknown encoding name - {s}"
            ))),
        }
    }

    /// CRuby's `Encoding.compatible?(a, b)` algorithm for two
    /// strings (ignoring Symbols / nil / Regexp inputs handled by
    /// the caller). Returns the result encoding, or `None` if the
    /// pair is incompatible.
    pub fn compatible(
        a_enc: Encoding,
        a_cr: CodeRange,
        b_enc: Encoding,
        b_cr: CodeRange,
    ) -> Option<Encoding> {
        if a_enc == b_enc {
            return Some(a_enc);
        }
        // CRuby's `rb_enc_compatible` order:
        //
        // 1. Both sides ASCII-compatible AND both 7-bit → the *first*
        //    encoding (left side wins) — `compatible?("abc",
        //    "def".encode("US-ASCII")) == Encoding::UTF_8`.
        // 2. Both ASCII-compatible, exactly one 7-bit → the
        //    non-7-bit side (whoever has actual non-ASCII content
        //    keeps its encoding).
        // 3. Otherwise → incompatible.
        let a_ascii = a_enc.is_ascii_compatible();
        let b_ascii = b_enc.is_ascii_compatible();
        let a_seven = matches!(a_cr, CodeRange::SevenBit);
        let b_seven = matches!(b_cr, CodeRange::SevenBit);
        if a_ascii && b_ascii {
            if a_seven && b_seven {
                return Some(a_enc);
            }
            if a_seven {
                return Some(b_enc);
            }
            if b_seven {
                return Some(a_enc);
            }
        }
        None
    }
}

/// Tag stored in the `capacity` slot of a *shared* `StringContent`.
///
/// A real `SmallVec` capacity can never be `isize::MAX` (Rust
/// allocations are bounded by `isize::MAX` bytes), so the value is an
/// unambiguous discriminant. It is deliberately `isize::MAX` rather
/// than `usize::MAX`: the JIT's inline `String#bytesize` / `#getbyte`
/// select inline-vs-heap storage with a *signed* `capa > INLINE_CAP`
/// compare (`cmovgt` / `csel gt`), so the tag must stay positive to
/// route shared strings onto the heap path (where the shared `ptr` /
/// `len` overlay the spilled SmallVec's fields — see `SharedContent`).
pub(crate) const STRING_SHARED_TAG: usize = isize::MAX as usize;
pub(crate) const STRING_SHARED_ROOT_OFFSET: usize =
    super::RVALUE_OFFSET_KIND + std::mem::offset_of!(SharedContent, root);

/// Payload of a shared (zero-copy substring) `StringContent`. Field
/// order is layout-critical: it overlays the vendored `SmallVec`
/// (whose layout the JIT already depends on via `smallvec::OFFSET_*`):
///
/// | offset | `SmallVec` (spilled)  | `SharedContent` |
/// |--------|-----------------------|-----------------|
/// | 0      | capacity              | tag (= `STRING_SHARED_TAG`) |
/// | 8      | heap ptr              | ptr             |
/// | 16     | heap len              | len             |
/// | 24     | (inline tail)         | root            |
///
/// Keeping `ptr`/`len` on the spilled heap-ptr/len offsets means the
/// JIT's read-only inline string ops (`bytesize`, `getbyte`) work on
/// shared strings without modification; only mutating inline ops
/// (`setbyte`) need a shared check (they deopt).
#[repr(C)]
#[derive(Clone, Copy)]
struct SharedContent {
    tag: usize,
    /// Start of this string's view, pointing into `root`'s heap buffer.
    ptr: *const u8,
    /// Byte length of the view.
    len: usize,
    /// The hidden, frozen String that owns the heap buffer. Kept alive
    /// by the GC via `RValue::mark` on every sharer.
    root: Value,
}

/// The owned byte buffer of a String: inline up to `STRING_INLINE_CAP`
/// bytes, spilled to the heap beyond. Builders that know their result
/// lands in a String assemble it in one of these and hand it over with
/// `RStringInner::from_buf_cr`, so short results never allocate.
pub(crate) type StringBuf = SmallVec<[u8; STRING_INLINE_CAP]>;

/// Append `bytes` at the end of `buf`.
///
/// `SmallVec::extend_from_slice` is `insert_from_slice(len, ..)`, which
/// shifts the (empty) tail with a `memmove` before the `memcpy` and keeps
/// the whole general insert in an out-of-line call. Appending is the
/// common case by far — `<<`, `"#{}"`, the `gsub` builders — so it gets
/// the direct form: one reserve and one copy.
#[inline]
pub(crate) fn buf_append(buf: &mut StringBuf, bytes: &[u8]) {
    let len = buf.len();
    buf.reserve(bytes.len());
    // SAFETY: `reserve` made room for `bytes.len()` more bytes past `len`,
    // and `bytes` cannot alias `buf`'s spare capacity.
    unsafe {
        std::ptr::copy_nonoverlapping(bytes.as_ptr(), buf.as_mut_ptr().add(len), bytes.len());
        buf.set_len(len + bytes.len());
    }
}

/// A string being built by appending pieces of various encodings, the
/// way CRuby's `rb_enc_cr_str_buf_cat` builds the result of `gsub`
/// (`str_gsub`) and the expansion of a replacement template
/// (`rb_reg_regsub`): the buffer starts in a given encoding and settles
/// its own as the pieces come.
///
/// A piece in the buffer's encoding is appended as it is. Otherwise a
/// 7-bit piece (ASCII bytes in an ASCII-compatible encoding) never
/// changes the buffer's encoding; a non-7-bit piece is taken when the
/// buffer holds nothing but 7-bit content (an empty buffer included)
/// and gives it its encoding; two non-7-bit contents in different
/// encodings are `Encoding::CompatibilityError`, the buffer's encoding
/// named first. An ASCII-incompatible side (UTF-16, UTF-32) is a
/// non-7-bit one that no other encoding's content can join: an empty
/// piece is skipped, an empty buffer adopts the piece's encoding, and
/// anything else is the error — so `"-".gsub(/-/, "a".encode("UTF-16LE"))`
/// is a UTF-16LE string, and `"-b".gsub(...)` is refused when `b`
/// comes ("UTF-16LE and UTF-8").
pub struct EncBuf {
    buf: StringBuf,
    enc: Encoding,
    /// The buffer holds only 7-bit content in an ASCII-compatible
    /// encoding — what CRuby's `str_cr == ENC_CODERANGE_7BIT` means
    /// there, an empty buffer counting as 7-bit.
    seven_bit: bool,
}

impl EncBuf {
    pub fn new(enc: Encoding) -> Self {
        Self::with_capacity(enc, 0)
    }

    pub fn with_capacity(enc: Encoding, cap: usize) -> Self {
        EncBuf {
            buf: SmallVec::with_capacity(cap),
            enc,
            seven_bit: true,
        }
    }

    /// Append `piece`, which is in `enc`; `known_7bit` says the caller
    /// knows it to be ASCII-only (it is checked otherwise).
    pub fn append(
        &mut self,
        store: &Store,
        piece: &[u8],
        enc: Encoding,
        known_7bit: bool,
    ) -> Result<()> {
        let piece_7bit = enc.is_ascii_compatible() && (known_7bit || piece.is_ascii());
        if enc != self.enc {
            if !self.enc.is_ascii_compatible() || !enc.is_ascii_compatible() {
                if piece.is_empty() {
                    return Ok(());
                }
                if !self.buf.is_empty() {
                    return Err(MonorubyErr::incompatible_encoding(store, self.enc, enc));
                }
                self.enc = enc;
            } else if self.seven_bit {
                if !piece_7bit {
                    self.enc = enc;
                }
            } else if !piece_7bit {
                return Err(MonorubyErr::incompatible_encoding(store, self.enc, enc));
            }
        }
        self.seven_bit &= piece_7bit;
        buf_append(&mut self.buf, piece);
        Ok(())
    }

    /// Append a stretch of the haystack being rewritten: `enc` is its
    /// encoding and `known_7bit` whether the whole haystack is known to
    /// be ASCII-only.
    pub fn append_stretch(
        &mut self,
        store: &Store,
        piece: &[u8],
        enc: Encoding,
        known_7bit: bool,
    ) -> Result<()> {
        self.append(store, piece, enc, known_7bit)
    }

    /// Append a string: its bytes under its own encoding.
    pub fn append_inner(&mut self, store: &Store, s: &RStringInner) -> Result<()> {
        self.append(store, s.as_bytes(), s.encoding(), s.is_ascii_only())
    }

    /// Append ASCII bytes without touching the encoding: CRuby's
    /// `rb_str_buf_cat` of a separator.
    pub fn push_ascii(&mut self, s: &[u8]) {
        debug_assert!(s.is_ascii());
        buf_append(&mut self.buf, s);
    }

    /// Append bytes as they are, whatever they hold, without touching
    /// the encoding: CRuby's `rb_str_buf_cat` of bytes that are not
    /// known to be ASCII (a regexp group name in `match_inspect`). The
    /// buffer stops being 7-bit when they are not, so a later non-ASCII
    /// piece in another encoding is refused as CRuby refuses it.
    pub fn push_bytes(&mut self, s: &[u8]) {
        self.seven_bit &= s.is_ascii();
        buf_append(&mut self.buf, s);
    }

    /// Re-tag what has been built so far: CRuby's `rb_enc_copy`.
    pub fn set_encoding(&mut self, enc: Encoding) {
        self.enc = enc;
        self.seven_bit = enc.is_ascii_compatible() && self.buf.is_ascii();
    }

    /// The string built. 7-bit content under an ASCII-compatible encoding
    /// is `SevenBit` outright — every piece was checked for that on its
    /// way in — so the result of one `gsub` is not rescanned by the next;
    /// anything else is classified on demand.
    pub fn finish(self) -> RStringInner {
        let cr = if self.seven_bit && self.enc.is_ascii_compatible() {
            CodeRange::SevenBit
        } else {
            CodeRange::Unknown
        };
        RStringInner::from(self.buf, self.enc, cr)
    }
}

/// Byte storage of a Ruby String: either an owned buffer (the plain
/// `SmallVec`, inline ≤ `STRING_INLINE_CAP` bytes or spilled to the
/// heap) or a zero-copy view into a frozen root's buffer. The active
/// variant is discriminated by the first `usize` (the SmallVec
/// `capacity` slot): `STRING_SHARED_TAG` means shared.
#[repr(C)]
union StringContent {
    owned: ManuallyDrop<SmallVec<[u8; STRING_INLINE_CAP]>>,
    shared: SharedContent,
}

impl StringContent {
    #[inline]
    fn is_shared(&self) -> bool {
        // SAFETY: both variants start with a usize (SmallVec's
        // `capacity` / SharedContent's `tag`), so reading it through
        // either field is always valid.
        unsafe { self.shared.tag == STRING_SHARED_TAG }
    }

    #[inline]
    fn as_slice(&self) -> &[u8] {
        unsafe {
            if self.is_shared() {
                // SAFETY: `ptr`/`len` describe a live sub-range of the
                // root's heap buffer; the root is kept alive by the GC
                // as long as this sharer is, and its buffer is frozen
                // (never reallocated).
                std::slice::from_raw_parts(self.shared.ptr, self.shared.len)
            } else {
                &self.owned
            }
        }
    }

    #[inline]
    fn from_owned(owned: SmallVec<[u8; STRING_INLINE_CAP]>) -> Self {
        StringContent {
            owned: ManuallyDrop::new(owned),
        }
    }
}

///
/// Ruby-level String.
///
/// This struct is used to represent a Ruby-level String.
/// `content` is an opaque byte buffer; the declared `ty` (encoding)
/// is informational only — invalid byte sequences for the declared
/// encoding are tolerated (e.g. `"\xff".force_encoding("UTF-8")`).
/// `cr` caches the result of walking `content` against `ty` so that
/// `valid_encoding?` / `ascii_only?` / encoding-compatibility checks
/// don't re-scan on every call.
///
/// `content` must stay the first field (the JIT's inline string ops
/// address it at `RVALUE_OFFSET_KIND + smallvec::OFFSET_*`).
///
#[repr(C)]
pub struct RStringInner {
    content: StringContent,
    ty: Encoding,
    cr: Cell<CodeRange>,
    /// What the C API layer knows of the NUL after the bytes: the length
    /// it was written for, plus one, or 0 for none. While it matches the
    /// length, `RSTRING_PTR` does not write the NUL again, since the
    /// extension may have written past the end since, for
    /// `rb_str_set_len` to take in (#3201). [`Self::owned_mut`], which
    /// the interpreter's own writes go through, clears it; the JIT's
    /// inline append only makes the string longer, which does as well.
    c_term: u32,
}

impl RStringInner {
    /// Whether dropping this string frees anything: an owned buffer on
    /// the heap. A view borrows its root's, and a short string lives in
    /// the cell. The sweep's test (`RValue::owns_memory`).
    #[inline(always)]
    pub(super) fn owns_buffer(&self) -> bool {
        // SAFETY: tag-discriminated; `owned` is the live variant.
        !self.content.is_shared() && unsafe { self.content.owned.spilled() }
    }
}

impl Drop for RStringInner {
    fn drop(&mut self) {
        if !self.content.is_shared() {
            // SAFETY: discriminated by the tag — `owned` is the live
            // variant here, and it is dropped exactly once.
            unsafe { ManuallyDrop::drop(&mut self.content.owned) }
        }
        // Shared: nothing to drop — the root's buffer is owned by the
        // root RValue and freed when the GC collects it.
    }
}

impl Clone for RStringInner {
    fn clone(&self) -> Self {
        let content = if self.content.is_shared() {
            // Cloning a sharer just adds another sharer of the same
            // root (O(1)); copy-on-write protects all of them.
            // SAFETY: tag-discriminated; `shared` is the live variant.
            StringContent {
                shared: unsafe { self.content.shared },
            }
        } else {
            // SAFETY: tag-discriminated; `owned` is the live variant.
            // `from_slice` is one memcpy; `SmallVec::clone` extends
            // from an iterator, a byte at a time.
            let bytes = unsafe { self.content.owned.as_slice() };
            StringContent::from_owned(SmallVec::from_slice(bytes))
        };
        RStringInner {
            content,
            ty: self.ty,
            cr: self.cr.clone(),
            c_term: 0,
        }
    }
}

impl std::fmt::Debug for RStringInner {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("RStringInner")
            .field("content", &self.as_bytes())
            .field("shared", &self.content.is_shared())
            .field("ty", &self.ty)
            .field("cr", &self.cr)
            .finish()
    }
}

impl Eq for RStringInner {}

/// Forward surrogate map for [`RStringInner::regex_view`]: every
/// byte becomes the Unicode scalar of the same value (i.e. the
/// Latin-1 → UTF-8 transcode). One input byte ↔ one output `char`.
pub fn map_bytes_to_utf8(bytes: &[u8]) -> String {
    bytes.iter().map(|&b| b as char).collect()
}

/// Byte offset of the cached `CodeRange` (`cr`) from the head of an
/// `RValue` holding a String, for the JIT's inline `String#setbyte`.
/// `Cell<CodeRange>` has the same layout as `CodeRange` (`repr(u8)`).
pub const STRING_CR_OFFSET: usize =
    super::RVALUE_OFFSET_KIND + std::mem::offset_of!(RStringInner, cr);

/// Byte offset of the encoding tag (`ty`) from the head of an `RValue`
/// holding a String, for the JIT's inline `String#<<`. `Encoding` is
/// `repr(u8)`, so its first byte is the discriminant (`Ascii8` == 0)
/// and the byte after it is [`Encoding::payload`] — the variant index
/// of the variants that carry one.
pub const STRING_TY_OFFSET: usize =
    super::RVALUE_OFFSET_KIND + std::mem::offset_of!(RStringInner, ty);

// The C API layer reads a String cell's length and bytes, and its
// encoding tag, straight from the cell (`monoruby_capi/include/ruby/ruby.h`,
// `RB_MONORUBY_STR_*`; `capi.c`, `RB_MONORUBY_STR_ENC_OFFSET`).
const _: () = {
    assert!(super::RVALUE_OFFSET_KIND + std::mem::offset_of!(RStringInner, c_term) == 60);
    assert!(super::RVALUE_OFFSET_KIND == 16);
    assert!(std::mem::offset_of!(RStringInner, content) == 0);
    assert!(STRING_INLINE_CAP == 32);
    assert!(STRING_SHARED_TAG == isize::MAX as usize);
    assert!(smallvec::OFFSET_CAPA == 0);
    assert!(smallvec::OFFSET_INLINE == 8);
    assert!(smallvec::OFFSET_HEAP_PTR == 8);
    assert!(smallvec::OFFSET_HEAP_LEN == 16);
    assert!(std::mem::offset_of!(SharedContent, tag) == 0);
    assert!(std::mem::offset_of!(SharedContent, ptr) == 8);
    assert!(std::mem::offset_of!(SharedContent, len) == 16);
    assert!(std::mem::offset_of!(SharedContent, root) == 24);
    assert!(STRING_TY_OFFSET == 56);
    // RB_MONORUBY_ENC_PAYLOAD_TAGS: the variants that carry a payload.
    assert!(Encoding::Ascii8.tag() == 0);
    assert!(Encoding::UTF8.tag() == 1);
    assert!(Encoding::UsAscii.tag() == 2);
    assert!(Encoding::Utf16Le.tag() == 3);
    assert!(Encoding::Utf16Be.tag() == 4);
    assert!(Encoding::Utf32Le.tag() == 5);
    assert!(Encoding::Utf32Be.tag() == 6);
    assert!(Encoding::Iso8859(0).tag() == 7);
    assert!(Encoding::EucJp(0).tag() == 8);
    assert!(Encoding::Sjis(0).tag() == 9);
    assert!(Encoding::Iso2022Jp.tag() == 10);
    assert!(Encoding::Other(0).tag() == 11);
    assert!(Encoding::NamedByte(0).tag() == 12);
};

/// The word at [`STRING_TY_OFFSET`] of a fresh String, for the JIT's
/// inline string literal: encoding tag, payload, code range, and
/// `c_term` (0).
pub(crate) fn string_tail_word(ty: Encoding, cr: u8) -> u64 {
    u64::from(ty.tag()) | u64::from(ty.payload()) << 8 | u64::from(cr) << 16
}

const _: () = {
    assert!(STRING_TY_PAYLOAD_OFFSET == STRING_TY_OFFSET + 1);
    assert!(STRING_CR_OFFSET == STRING_TY_OFFSET + 2);
    assert!(std::mem::size_of::<RStringInner>() == 48);
    assert!(cfg!(target_endian = "little"));
};

/// Byte offset of the encoding's payload — the variant index of an
/// `Encoding` variant that carries one, padding for one that does not.
///
/// The JIT's inline string literal writes it, and the inline
/// `String#<<` reads it to tell UTF-8 from `UTF8-MAC`: those two share
/// a discriminant, so within `Utf8` the tag byte alone is not the
/// encoding (#1562).
pub const STRING_TY_PAYLOAD_OFFSET: usize = STRING_TY_OFFSET + 1;

/// The one discriminant `STRING_TY_MAX_INLINE_SHL` admits that carries
/// a payload byte, so the inline `String#<<` has to read
/// [`STRING_TY_PAYLOAD_OFFSET`] before calling two equal tags an equal
/// encoding.
pub const STRING_TY_PAYLOAD_TAG: u8 = Encoding::UTF8.tag();

/// The largest encoding tag the JIT's inline `String#<<` may append a
/// raw byte into: `Ascii8` (0), `Utf8` (1), `UsAscii` (2). In these
/// three a 7-bit codepoint *is* its byte; in UTF-16 / UTF-32 it is two
/// or four, and the encodings past `UsAscii` have multibyte sequences
/// the fast path does not know how to build, so they take the helper.
/// The `Utf8` tag covers every [`UTF8_VARIANTS`] entry, which is what
/// this path wants: they hold UTF-8 bytes, so a 7-bit byte is that
/// character in all of them.
/// (The high-byte case narrows further to `Ascii8` — see
/// `emit_string_shl`.)
pub const STRING_TY_MAX_INLINE_SHL: u8 = Encoding::UsAscii.tag();

impl Encoding {
    /// Canonical UTF-8. The other [`UTF8_VARIANTS`] hold the same
    /// bytes under a different normalisation.
    pub const UTF8: Self = Encoding::Utf8(0);

    /// Canonical EUC-JP. The other [`EUC_JP_VARIANTS`] share its codec
    /// and differ only in the name they report.
    pub const EUC_JP: Self = Encoding::EucJp(0);

    /// The `repr(u8)` discriminant, as the JIT reads it out of
    /// [`STRING_TY_OFFSET`].
    pub const fn tag(self) -> u8 {
        // SAFETY: `Encoding` is `#[repr(u8)]`, so its first byte is the
        // discriminant and reading it through a pointer cast is the
        // documented way to obtain one from a value with fields.
        unsafe { *(&self as *const Self as *const u8) }
    }

    /// The variant index the discriminant is followed by, or `0` for a
    /// variant that carries none.
    ///
    /// The second half of what [`STRING_TY_OFFSET`] addresses: a
    /// payload-carrying variant's index sits one byte past its
    /// discriminant, so writing a whole `Encoding` from the JIT is the
    /// two bytes together. A payload-free variant's second byte is
    /// padding, and `0` is what the JIT stores there — reading it back
    /// is never a payload, so any value would do.
    pub const fn payload(self) -> u8 {
        match self {
            Encoding::Utf8(i)
            | Encoding::Iso8859(i)
            | Encoding::EucJp(i)
            | Encoding::Sjis(i)
            | Encoding::Other(i)
            | Encoding::NamedByte(i) => i,
            _ => 0,
        }
    }
}

impl std::ops::Deref for RStringInner {
    type Target = [u8];
    fn deref(&self) -> &Self::Target {
        self.content.as_slice()
    }
}

/// CRuby's `rb_str_eql`: the same bytes *and* encodings that can be
/// compared. This is `String#==` / `#eql?`, and it is also what a Hash
/// or Set asks of a String key — `RubyEql for Value` answers a pair of
/// plain Strings from here.
///
/// It used to compare bytes alone, which the Ruby-level `==` then
/// corrected with its own encoding check. The container had no such
/// correction, so `{"あ" => 1}["あ".b]` found the entry and
/// `[a, b].uniq` collapsed the pair, for every encoding rather than
/// only the UTF-8 family (#1569).
impl std::cmp::PartialEq for RStringInner {
    fn eq(&self, other: &Self) -> bool {
        // Same bytes, and encodings that can be compared. Equal tags are
        // the common case by far (every key of a Hash built from one
        // source string), so answer them here rather than through
        // `compatible_encoding`'s general negotiation.
        self.as_bytes() == other.as_bytes()
            && (self.ty == other.ty || self.compatible_encoding(other).is_some())
    }
}

/// The digest [`PartialEq`] obliges: equal strings must hash alike.
///
/// CRuby's `rb_str_hash` xors the encoding index into the byte digest,
/// except for ASCII-only content, where it uses 0. So two 7-bit
/// strings hash alike whatever their encodings — which is what makes
/// `"abc" == "abc".b` usable as one Hash key — and two others only
/// when their encodings match, which is exactly when `eq` above can
/// call them equal with the same bytes.
impl std::hash::Hash for RStringInner {
    fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
        self.as_bytes().hash(state);
        if !self.is_ascii_only() {
            self.ty.tag().hash(state);
            self.ty.payload().hash(state);
        }
    }
}

impl RStringInner {
    /// The hash value of a String ([`Value::hash_value`]): its bytes,
    /// and its encoding where they are not all ASCII, through the
    /// hasher `hash_builder` makes.
    #[inline(always)]
    pub(crate) fn hash_value_with(&self, hash_builder: &rubymap::RubyRandomState) -> i64 {
        use std::hash::{BuildHasher, Hash};
        let mut h = hash_builder.build_hasher();
        self.hash(&mut h);
        h.hash_value()
    }

    /// [`Self::hash_value_with`] the process seed.
    pub(crate) fn hash_value(&self) -> i64 {
        self.hash_value_with(&rubymap::RubyRandomState::new())
    }
}

impl std::cmp::PartialOrd<Self> for RStringInner {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        let lhs = self.as_bytes();
        let rhs = other.as_bytes();
        let ord = if lhs.len() >= rhs.len() {
            for (r, l) in rhs.iter().zip(lhs.iter()) {
                match l.cmp(r) {
                    Ordering::Equal => {}
                    ord => return Some(ord),
                }
            }
            if lhs.len() == rhs.len() {
                Ordering::Equal
            } else {
                Ordering::Greater
            }
        } else {
            for (l, r) in lhs.iter().zip(rhs.iter()) {
                match l.cmp(r) {
                    Ordering::Equal => {}
                    ord => return Some(ord),
                }
            }
            Ordering::Less
        };
        Some(ord)
    }
}

impl std::cmp::Ord for RStringInner {
    fn cmp(&self, other: &Self) -> Ordering {
        self.partial_cmp(other).unwrap()
    }
}

impl RStringInner {
    pub fn to_str(&self) -> Result<std::borrow::Cow<'_, str>> {
        // All-ASCII bytes read the same under every encoding, so a
        // BINARY / ISO-8859 / UTF-16 string holding only ASCII (a
        // `pack` template under `# encoding: ascii-8bit`, say) is
        // borrowed as it is rather than re-rendered byte by byte.
        if !self.ty.is_utf8_compatible() && self.as_bytes().is_ascii() {
            // SAFETY: every byte is < 0x80, hence valid UTF-8.
            return Ok(std::borrow::Cow::Borrowed(unsafe {
                std::str::from_utf8_unchecked(self.as_bytes())
            }));
        }
        if self.ty.is_utf8_compatible() {
            match std::str::from_utf8(self) {
                Ok(s) => Ok(std::borrow::Cow::Borrowed(s)),
                Err(err) => Err(MonorubyErr::runtimeerr(format!(
                    "invalid byte sequence: {} {}",
                    err,
                    String::from_utf8_lossy(self.as_bytes())
                ))),
            }
        } else {
            // Binary / non-UTF-8 encodings (Ascii8, UTF-16/32,
            // ISO-8859, EUC-JP, Shift_JIS, …): render byte-wise
            // with `\xHH` for high bytes.
            let mut res = String::new();
            for c in self.as_bytes() {
                if c.is_ascii() {
                    res.push(*c as char);
                } else {
                    res += &format!(r#"\x{:0>2X}"#, c);
                }
            }
            Ok(std::borrow::Cow::Owned(res))
        }
    }

    /// `String#dump`'s text: [`Self::dump`] in its quotes. A
    /// non-ASCII-compatible encoding cannot be recovered from the
    /// escaped bytes alone, so CRuby appends the call that restores
    /// it.
    pub fn dump_quoted(&self) -> String {
        if self.encoding().is_ascii_compatible() {
            format!(r#""{}""#, self.dump())
        } else {
            format!(
                r#""{}".dup.force_encoding("{}")"#,
                self.dump(),
                self.encoding().name()
            )
        }
    }

    pub fn dump(&self) -> String {
        // `rb_str_dump` spells a character as `\u` only in UTF-8
        // itself; a UTF8-MAC or CESU-8 string gets its bytes.
        if self.ty == Encoding::UTF8 || self.ty == Encoding::UsAscii {
            let mut res = String::with_capacity(self.len());
            utf8_dump_with_lookahead(&mut res, self.as_bytes());
            res
        } else {
            let mut res = String::with_capacity(self.len());
            let bytes = self.as_bytes();
            for (i, c) in bytes.iter().enumerate() {
                let next = bytes.get(i + 1).copied().unwrap_or(0);
                if *c == b'#' && matches!(next, b'$' | b'@' | b'{') {
                    res.push_str("\\#");
                } else {
                    ascii_escape(&mut res, *c);
                }
            }
            res
        }
    }

    pub fn inspect(&self) -> String {
        match self.ty {
            Encoding::Utf8(_) => {
                let mut res = String::with_capacity(self.len());
                utf8_inspect_with_lookahead(&mut res, self.as_bytes(), true);
                // UTF8-MAC and its like are Unicode, but are not the
                // result encoding, so no character shows as it is.
                if self.ty != Encoding::UTF8 && !res.is_ascii() {
                    res = crate::value::escape_nonascii_to_u(&res);
                }
                res
            }
            // UTF-16 / UTF-32 (not ASCII-compatible, Unicode): decode
            // to scalar values, then render ASCII chars with the
            // normal escape rules and every non-ASCII codepoint as
            // `\uXXXX` / `\u{XXXXX}` (CRuby never shows them literally
            // because the result encoding differs from the string's).
            Encoding::Utf16Le | Encoding::Utf16Be | Encoding::Utf32Le | Encoding::Utf32Be => {
                let bytes = self.as_bytes();
                let units = unicode_units(bytes, self.ty);
                let mut res = String::with_capacity(self.len());
                for (idx, unit) in units.iter().enumerate() {
                    match *unit {
                        UnicodeUnit::Char(cp) => {
                            // The `#` lookahead sees the next character
                            // only when there is one.
                            let next = match units.get(idx + 1) {
                                Some(UnicodeUnit::Char(n)) if *n < 0x80 => *n as u8 as char,
                                _ => '\0',
                            };
                            unicode_inspect_char(&mut res, cp, next);
                        }
                        UnicodeUnit::Bad(from, to) => {
                            for b in &bytes[from..to] {
                                res.push_str(&format!("\\x{:0>2X}", b));
                            }
                        }
                    }
                }
                res
            }
            // ASCII-compatible, non-Unicode multibyte (EUC-JP,
            // Shift_JIS, Emacs-Mule): CRuby's `rb_str_inspect` picks
            // its escape by whether the bytes form a *character*.
            //
            // - ASCII characters use the normal rules;
            // - a **valid** character with no rendering is written
            //   whole, in one `\x{HH..}` — but a one-byte character
            //   (Shift_JIS's halfwidth katakana, say) is just `\xHH`,
            //   since there is nothing to group;
            // - a byte that starts no character is written on its own,
            //   `\xHH`, one per byte, and a printable byte after the
            //   ill-formed run stays outside the escape.
            //
            // That last rule is why this walks with `walk_mbc` rather
            // than `iter_char_bytes`: the walker separates complete
            // characters from ill-formed subparts, which is exactly the
            // distinction the two escapes encode.
            // CESU-8 is a Unicode encoding too (`rb_enc_unicode_p`), so
            // a character with no rendering is `\uXXXX` rather than its
            // bytes — the six-byte surrogate-pair form as the scalar it
            // stands for.
            Encoding::NamedByte(CESU_8) => {
                let bytes = self.as_bytes();
                let mut res = String::with_capacity(self.len());
                let mut pos = 0;
                let _ = walk_mbc_with(
                    bytes,
                    CESU8_MAX_LEN,
                    cesu8_precise_len,
                    IllFormed::Byte,
                    |piece| {
                        match piece {
                            MbcPiece::Char(cb) => {
                                let cp = cesu8_codepoint(cb).unwrap_or(cb[0] as u32);
                                let next = match bytes.get(pos + cb.len()) {
                                    Some(&b) if b < 0x80 => b as char,
                                    _ => '\0',
                                };
                                unicode_inspect_char(&mut res, cp, next);
                                pos += cb.len();
                            }
                            MbcPiece::Bad(cb) => {
                                for b in cb {
                                    res.push_str(&format!("\\x{b:0>2X}"));
                                }
                                pos += cb.len();
                            }
                        }
                        Ok(())
                    },
                );
                res
            }
            ty if mbc_walker(ty).is_some() => {
                let (max_len, precise) = mbc_walker(ty).unwrap();
                let bytes = self.as_bytes();
                let mut res = String::with_capacity(self.len());
                let mut pos = 0;
                let _ = walk_mbc_with(bytes, max_len, precise, IllFormed::Byte, |piece| {
                    let len = match piece {
                        MbcPiece::Char(cb) | MbcPiece::Bad(cb) => cb.len(),
                    };
                    let next = bytes.get(pos + 1).copied();
                    pos += len;
                    match piece {
                        MbcPiece::Char(cb) if cb.len() == 1 => {
                            ascii_escape_with_next(&mut res, cb[0], next)
                        }
                        MbcPiece::Char(cb) => {
                            res.push_str("\\x{");
                            for b in cb {
                                res.push_str(&format!("{b:0>2X}"));
                            }
                            res.push('}');
                        }
                        MbcPiece::Bad(cb) => {
                            for b in cb {
                                res.push_str(&format!("\\x{b:0>2X}"));
                            }
                        }
                    }
                    Ok(())
                });
                res
            }
            // ASCII-incompatible stateful / no-codec byte encodings
            // (ISO-2022-JP, UTF-7, CP50220/1, …): CRuby escapes *every*
            // byte as `\xHH`, even printable ASCII — except the control
            // characters that have a named escape, which keep it
            // (`\e\x24\x42` for an ESC $ B sequence, not `\x1B\x24\x42`).
            Encoding::Iso2022Jp | Encoding::Other(_) => {
                let mut res = String::with_capacity(self.len() * 4);
                for b in self.as_bytes() {
                    match b {
                        0x07 => res.push_str("\\a"),
                        0x08 => res.push_str("\\b"),
                        0x09 => res.push_str("\\t"),
                        0x0a => res.push_str("\\n"),
                        0x0b => res.push_str("\\v"),
                        0x0c => res.push_str("\\f"),
                        0x0d => res.push_str("\\r"),
                        0x1b => res.push_str("\\e"),
                        _ => res.push_str(&format!("\\x{b:0>2X}")),
                    }
                }
                res
            }
            // US-ASCII, ASCII-8BIT, ISO-8859-N: pure per-byte —
            // ASCII rules for < 0x80, `\xHH` otherwise.
            _ => {
                let bytes = self.as_bytes();
                let mut res = String::with_capacity(self.len());
                for (i, c) in bytes.iter().enumerate() {
                    ascii_escape_with_next(&mut res, *c, bytes.get(i + 1).copied());
                }
                res
            }
        }
    }

    pub fn valid(&self) -> bool {
        self.is_valid_encoding()
    }

    /// The multibyte walk of an ASCII-compatible, non-Unicode encoding
    /// (Windows-31J, EUC-JP, GBK, …) — the encodings whose printable
    /// characters `rb_str_inspect` copies as they are when the result
    /// encoding is the string's own.
    fn native_mbc_walker(&self) -> Option<(usize, fn(&[u8], usize) -> PreciseLen)> {
        native_mbc_walker(self.ty)
    }

    /// `rb_str_inspect` (the part between the quotes) when the result
    /// encoding `resenc` is this string's own multibyte encoding: a
    /// non-ASCII character — printable there, Windows-31J's one-byte
    /// halfwidth katakana included — is copied as it is, so the rendering is
    /// bytes in that encoding rather than the UTF-8 text
    /// [`inspect`](Self::inspect) gives (`"\x87] x"` in Windows-31J is
    /// `"\x87] x"`, not `"\x{875D} x"`, under `-E Windows-31J`). The
    /// rest — ASCII, an ill-formed byte — is
    /// escaped as `inspect` escapes it. `None` when `inspect`'s rendering
    /// is the answer: another result encoding, or nothing to copy.
    ///
    /// A single-byte encoding with a printable table of its own (ISO-8859-1,
    /// Windows-1252, KOI8-R, …) copies each byte it prints and escapes the
    /// rest as `\xHH` (`"caf\xE9"` in ISO-8859-1 is `"café"` there, but
    /// its `"\x80"` stays escaped, and so does KOI8-R's printable 0x85).
    pub fn inspect_in(&self, resenc: Encoding) -> Option<Vec<u8>> {
        if self.ty != resenc || self.as_bytes().is_ascii() {
            return None;
        }
        if let Some(table) = single_byte_print_table(self.ty) {
            let bytes = self.as_bytes();
            let mut out = Vec::with_capacity(bytes.len() + 2);
            let mut tmp = String::new();
            for (i, &b) in bytes.iter().enumerate() {
                // 0x85 (NEXT LINE) prints in Onigmo's tables but not in
                // `[[:print:]]`, and `rb_str_inspect` escapes it (Ruby
                // Bug #16842); `sym_printable` does not make the exception.
                if single_byte_prints(table, b) && b != 0x85 {
                    out.push(b);
                } else {
                    tmp.clear();
                    ascii_escape_with_next(&mut tmp, b, bytes.get(i + 1).copied());
                    out.extend_from_slice(tmp.as_bytes());
                }
            }
            return Some(out);
        }
        let (max_len, precise) = self.native_mbc_walker()?;
        let bytes = self.as_bytes();
        let mut out = Vec::with_capacity(bytes.len() + 2);
        let mut tmp = String::new();
        let mut pos = 0;
        let _ = walk_mbc_with(bytes, max_len, precise, IllFormed::Byte, |piece| {
            let next = bytes.get(pos + 1).copied();
            match piece {
                MbcPiece::Char(cb) if cb.len() > 1 || cb[0] >= 0x80 => out.extend_from_slice(cb),
                // One byte here: `IllFormed::Byte` cuts a bad piece
                // a byte at a time.
                MbcPiece::Char(cb) | MbcPiece::Bad(cb) => {
                    tmp.clear();
                    ascii_escape_with_next(&mut tmp, cb[0], next);
                    out.extend_from_slice(tmp.as_bytes());
                }
            }
            pos += match piece {
                MbcPiece::Char(cb) | MbcPiece::Bad(cb) => cb.len(),
            };
            Ok(())
        });
        Some(out)
    }

    /// A symbol name in this string's multibyte encoding, as UTF-8 text
    /// the symbol-name predicates can read: ASCII as it is, and every
    /// multibyte character as one stand-in identifier character (CRuby's
    /// `is_identchar` takes any non-ASCII character). `None` when the
    /// bytes hold an ill-formed one, which no symbol name has, or for an
    /// encoding this walk does not cover.
    ///
    /// A single-byte encoding's character stands in when the encoding
    /// prints it, and a byte it does not print makes the answer `None`:
    /// `sym_printable` refuses the name, so `#inspect` quotes it.
    pub(crate) fn symname_stand_in(&self) -> Option<String> {
        if let Some(table) = single_byte_print_table(self.ty) {
            let mut out = String::with_capacity(self.len());
            for &b in self.as_bytes() {
                if b.is_ascii() {
                    out.push(b as char);
                } else if single_byte_prints(table, b) {
                    out.push('\u{3042}');
                } else {
                    return None;
                }
            }
            return Some(out);
        }
        let (max_len, precise) = self.native_mbc_walker()?;
        let mut out = String::with_capacity(self.len());
        let mut ok = true;
        let _ = walk_mbc_with(
            self.as_bytes(),
            max_len,
            precise,
            IllFormed::Byte,
            |piece| {
                match piece {
                    MbcPiece::Char(&[b]) if b.is_ascii() => out.push(b as char),
                    MbcPiece::Char(_) => out.push('\u{3042}'),
                    MbcPiece::Bad(_) => ok = false,
                }
                Ok(())
            },
        );
        ok.then_some(out)
    }
}

/// True iff byte position `pos` falls on a UTF-8 character boundary
/// inside `bytes`. Assumes the surrounding bytes are valid UTF-8 — under
/// that invariant, a non-continuation byte (top two bits != 10) is
/// always the start of a new codepoint.
#[inline]
fn is_utf8_char_boundary(bytes: &[u8], pos: usize) -> bool {
    pos == 0 || pos == bytes.len() || (bytes[pos] & 0xC0) != 0x80
}

fn utf8_escape(s: &mut String, ch: char) {
    let cp = ch as u32;
    if cp < 0x80 {
        // ASCII bytes are escaped per the standard `\\xNN` /
        // named-escape rules. Letting `ascii_escape` handle this
        // keeps `dump` and `inspect` aligned for plain ASCII.
        ascii_escape(s, ch as u8);
    } else if cp <= 0xFFFF {
        // BMP non-ASCII: 4-digit `\uNNNN` form.
        s.push_str(&format!("\\u{:0>4X}", cp));
    } else {
        // Supplementary planes: brace form, variable width.
        s.push_str(&format!("\\u{{{:X}}}", cp));
    }
}

/// Whether `#inspect` copies a character outside ASCII as it is:
/// `rb_enc_isprint`, which is Onigmo's `Print` class of the encoding —
/// for Unicode every assigned character but the controls, the
/// surrogates and the line / paragraph separators, so the space
/// separators, the format characters and the private use area print
/// (#2804). Read from the regexp engine's tables, where CRuby reads it,
/// so it is of the Unicode version `/[[:print:]]/` is.
#[inline]
pub(crate) fn unicode_prints(ch: char) -> bool {
    let ty = naraku_regex::OnigmoEncoding::UTF8.as_type();
    // SAFETY: `as_type` points at the engine's static `OnigEncodingType`
    // for UTF-8, which lives for the whole process; its `is_code_ctype`
    // reads only its arguments and the encoding's own static tables.
    let Some(is_code_ctype) = (unsafe { (*ty).is_code_ctype }) else {
        return false;
    };
    // SAFETY: as above.
    let prints = unsafe { is_code_ctype(ch as u32, naraku_regex::ONIGENC_CTYPE_PRINT, ty) };
    prints != 0
}

/// Render a single character for `String#inspect`. `next_ch` is the
/// following character (or `'\0'` if there is none); used to escape
/// `#` when followed by `$`, `@`, or `{`. `is_utf8` switches the
/// escape style for ASCII control characters: UTF-8 strings use the
/// `\uNNNN` form, while US-ASCII / binary strings use `\xNN`.
fn utf8_inspect_with_next(s: &mut String, ch: char, next_ch: char, is_utf8: bool) {
    if ch.is_ascii() {
        let b = ch as u8;
        match b {
            b'"' => s.push_str("\\\""),
            b'\\' => s.push_str("\\\\"),
            b'\t' => s.push_str("\\t"),
            b'\n' => s.push_str("\\n"),
            b'\r' => s.push_str("\\r"),
            b'\x0c' => s.push_str("\\f"),
            b'\x08' => s.push_str("\\b"),
            b'\x07' => s.push_str("\\a"),
            b'\x1b' => s.push_str("\\e"),
            b'\x0b' => s.push_str("\\v"),
            b'#' if matches!(next_ch, '$' | '@' | '{') => s.push_str("\\#"),
            c if c.is_ascii_graphic() || c == b' ' => s.push(c as char),
            _ => {
                if is_utf8 {
                    s.push_str(&format!("\\u{:0>4X}", b));
                } else {
                    s.push_str(&format!("\\x{:0>2X}", b));
                }
            }
        }
    } else if unicode_prints(ch) {
        s.push(ch);
    } else {
        let cp = ch as u32;
        // CRuby prefers the 4-digit `\uNNNN` form for BMP codepoints
        // and only falls back to `\u{N}` once the codepoint exceeds
        // 0xFFFF (`"\u{1F600}".inspect` → `"\\u{1F600}"`).
        if cp <= 0xFFFF {
            s.push_str(&format!("\\u{:0>4X}", cp));
        } else {
            s.push_str(&format!("\\u{{{:X}}}", cp));
        }
    }
}

/// One step of `rb_str_inspect`'s walk over a UTF-16 / UTF-32 string:
/// a character, or the bytes at a position no character starts at.
enum UnicodeUnit {
    /// A character, by code point — which for UTF-32 may exceed
    /// U+10FFFF (see [`utf32_unit_is_char`]).
    Char(u32),
    /// The bytes `rb_str_inspect` writes as `\xHH` where no character
    /// starts: `mbminlen` of them (2 / 4), or what is left of the string.
    Bad(usize, usize),
}

/// Walk UTF-16/UTF-32 (LE/BE) bytes the way `rb_str_inspect` does:
/// `rb_enc_precise_mbclen` at each position, a character where it
/// finds one and `mbminlen` raw bytes where it does not — a lone
/// surrogate, a UTF-32 unit that is no scalar, an odd tail.
fn unicode_units(bytes: &[u8], enc: Encoding) -> Vec<UnicodeUnit> {
    let mut out = Vec::new();
    let mut i = 0;
    match enc {
        Encoding::Utf32Le | Encoding::Utf32Be => {
            let be = matches!(enc, Encoding::Utf32Be);
            while i < bytes.len() {
                if i + 4 > bytes.len() {
                    out.push(UnicodeUnit::Bad(i, bytes.len()));
                    break;
                }
                let c = &bytes[i..i + 4];
                let v = if be {
                    u32::from_be_bytes([c[0], c[1], c[2], c[3]])
                } else {
                    u32::from_le_bytes([c[0], c[1], c[2], c[3]])
                };
                out.push(if utf32_unit_is_char(v) {
                    UnicodeUnit::Char(v)
                } else {
                    UnicodeUnit::Bad(i, i + 4)
                });
                i += 4;
            }
        }
        _ => {
            let be = matches!(enc, Encoding::Utf16Be);
            let unit = |at: usize| {
                let (a, b) = (bytes[at], bytes[at + 1]);
                if be {
                    ((a as u32) << 8) | b as u32
                } else {
                    ((b as u32) << 8) | a as u32
                }
            };
            while i < bytes.len() {
                if i + 2 > bytes.len() {
                    out.push(UnicodeUnit::Bad(i, bytes.len()));
                    break;
                }
                let u = unit(i);
                if (0xD800..0xDC00).contains(&u) {
                    if i + 4 <= bytes.len() && (0xDC00..0xE000).contains(&unit(i + 2)) {
                        let lo = unit(i + 2);
                        out.push(UnicodeUnit::Char(
                            0x10000 + ((u - 0xD800) << 10) + (lo - 0xDC00),
                        ));
                        i += 4;
                    } else {
                        out.push(UnicodeUnit::Bad(i, i + 2));
                        i += 2;
                    }
                } else if (0xDC00..0xE000).contains(&u) {
                    out.push(UnicodeUnit::Bad(i, i + 2));
                    i += 2;
                } else {
                    out.push(UnicodeUnit::Char(u));
                    i += 2;
                }
            }
        }
    }
    out
}

/// `#inspect` for a single char of a Unicode but non-ASCII-compatible
/// encoding (UTF-16/UTF-32): ASCII chars use the normal escape rules;
/// every non-ASCII codepoint is `\uXXXX` / `\u{XXXXX}` (never shown
/// literally, because the result encoding differs from the string's).
fn unicode_inspect_char(s: &mut String, cp: u32, next_ch: char) {
    if cp < 0x80 {
        utf8_inspect_with_next(s, cp as u8 as char, next_ch, true);
    } else if cp <= 0xFFFF {
        s.push_str(&format!("\\u{:0>4X}", cp));
    } else {
        s.push_str(&format!("\\u{{{:X}}}", cp));
    }
}

/// Like `utf8_escape_bytes(..., utf8_inspect)` but threads the next
/// character through so `utf8_inspect_with_next` can decide whether to
/// escape `#` as `\#` (when followed by `$`, `@`, `{`).
fn utf8_inspect_with_lookahead(res: &mut String, bytes: &[u8], is_utf8: bool) {
    let mut i = 0;
    while i < bytes.len() {
        match std::str::from_utf8(&bytes[i..]) {
            Ok(valid) => {
                let chars: Vec<char> = valid.chars().collect();
                for (idx, &c) in chars.iter().enumerate() {
                    let next_ch = chars.get(idx + 1).copied().unwrap_or('\0');
                    utf8_inspect_with_next(res, c, next_ch, is_utf8);
                }
                break;
            }
            Err(e) => {
                let valid_up_to = e.valid_up_to();
                if valid_up_to > 0 {
                    let valid = std::str::from_utf8(&bytes[i..i + valid_up_to]).unwrap_or("");
                    let chars: Vec<char> = valid.chars().collect();
                    for (idx, &c) in chars.iter().enumerate() {
                        let next_ch = chars.get(idx + 1).copied().unwrap_or('\0');
                        utf8_inspect_with_next(res, c, next_ch, is_utf8);
                    }
                    i += valid_up_to;
                }
                let bad_len = e.error_len().unwrap_or(bytes.len() - i);
                for &b in &bytes[i..i + bad_len] {
                    res.push_str(&format!("\\x{:0>2X}", b));
                }
                i += bad_len;
            }
        }
    }
}

/// [`ascii_escape`] with the one-byte lookahead CRuby's `rb_str_inspect`
/// applies in *every* ASCII-compatible encoding: a `#` immediately
/// before `$`, `@` or `{` is written `\#`, so the inspected form does
/// not read back as an interpolation. (`#dump` does the same, and
/// already did so here for every encoding.)
fn ascii_escape_with_next(s: &mut String, ch: u8, next: Option<u8>) {
    if ch == b'#' && matches!(next, Some(b'$') | Some(b'@') | Some(b'{')) {
        s.push_str("\\#");
        return;
    }
    ascii_escape(s, ch);
}

fn ascii_escape(s: &mut String, ch: u8) {
    let str = match ch {
        b'"' => "\\\"",
        b'\\' => "\\\\",
        c if c.is_ascii_graphic() => {
            s.push(c as char);
            return;
        }
        b' ' => " ",
        b'\t' => "\\t",
        b'\x0b' => "\\v",
        b'\n' => "\\n",
        b'\r' => "\\r",
        b'\x0c' => "\\f",
        b'\x08' => "\\b",
        b'\x07' => "\\a",
        b'\x1b' => "\\e",
        _ => {
            s.push_str(&format!("\\x{:0>2X}", ch));
            return;
        }
    };
    s.push_str(str);
}

/// `String#dump` with one-character lookahead so `#` can be escaped
/// to `\#` when the next char is `$` / `@` / `{` (CRuby keeps the
/// dumped form parseable as a Ruby literal — those trigrams would
/// otherwise re-trigger interpolation when parsed back).
fn utf8_dump_with_lookahead(res: &mut String, bytes: &[u8]) {
    let mut i = 0;
    while i < bytes.len() {
        match std::str::from_utf8(&bytes[i..]) {
            Ok(valid) => {
                let chars: Vec<char> = valid.chars().collect();
                for (idx, &c) in chars.iter().enumerate() {
                    let next_ch = chars.get(idx + 1).copied().unwrap_or('\0');
                    utf8_dump_one(res, c, next_ch);
                }
                break;
            }
            Err(err) => {
                let valid_up_to = err.valid_up_to();
                if valid_up_to > 0 {
                    let valid_str =
                        unsafe { std::str::from_utf8_unchecked(&bytes[i..i + valid_up_to]) };
                    let chars: Vec<char> = valid_str.chars().collect();
                    for (idx, &c) in chars.iter().enumerate() {
                        let next_ch = chars.get(idx + 1).copied().unwrap_or('\0');
                        utf8_dump_one(res, c, next_ch);
                    }
                }
                let error_len = err.error_len().unwrap_or(bytes.len() - i - valid_up_to);
                for b in &bytes[i + valid_up_to..i + valid_up_to + error_len] {
                    res.push_str(&format!("\\x{:0>2X}", b));
                }
                i += valid_up_to + error_len;
            }
        }
    }
}

fn utf8_dump_one(s: &mut String, ch: char, next_ch: char) {
    if ch == '#' && matches!(next_ch, '$' | '@' | '{') {
        s.push_str("\\#");
        return;
    }
    utf8_escape(s, ch);
}

fn scrub_utf8(bytes: &[u8], repl: &[u8], out: &mut Vec<u8>) {
    // Walk the byte stream, replacing each "maximal subpart" of an
    // ill-formed sequence with a single replacement (matches the
    // Unicode/CRuby definition of `scrub`).
    let mut i = 0;
    while i < bytes.len() {
        match std::str::from_utf8(&bytes[i..]) {
            Ok(rest) => {
                out.extend_from_slice(rest.as_bytes());
                return;
            }
            Err(e) => {
                let valid_up_to = e.valid_up_to();
                if valid_up_to > 0 {
                    out.extend_from_slice(&bytes[i..i + valid_up_to]);
                    i += valid_up_to;
                }
                let bad_len = e.error_len().unwrap_or(bytes.len() - i);
                out.extend_from_slice(repl);
                i += bad_len;
            }
        }
    }
}

impl RStringInner {
    /// CRuby's `StringValueCStr` check: the String holds no null
    /// character. In an encoding whose characters are at least two
    /// bytes wide (UTF-16, UTF-32) that is a whole zero code unit, not
    /// a zero byte, and the error says "null char"; the bytes may then
    /// hold zero bytes (#2231).
    pub(crate) fn check_c_str(&self) -> Result<()> {
        let bytes = self.as_bytes();
        let unit = self.encoding().unit_width();
        if unit == 1 {
            if bytes.contains(&0) {
                return Err(MonorubyErr::argumenterr("string contains null byte"));
            }
        } else if bytes.chunks_exact(unit).any(|c| c.iter().all(|b| *b == 0)) {
            return Err(MonorubyErr::argumenterr("string contains null char"));
        }
        Ok(())
    }
}

impl RStringInner {
    /// Low-level constructor. Callers pass the `cr` they want to
    /// record — either `Unknown` (defer classification to the first
    /// query) or a value computed up front (caller has already done
    /// the scan). Keeping `cr` explicit at this layer means every
    /// public constructor states its scanning behaviour in one place.
    fn from(content: SmallVec<[u8; STRING_INLINE_CAP]>, ty: Encoding, cr: CodeRange) -> Self {
        RStringInner {
            content: StringContent::from_owned(content),
            ty,
            cr: Cell::new(cr),
            c_term: 0,
        }
    }

    /// Construct a zero-copy view of `len` bytes at `ptr` inside
    /// `root`'s heap buffer. `root` must be a frozen String whose
    /// content is owned and spilled (so the buffer address is stable
    /// for the root's lifetime).
    fn from_shared(root: Value, ptr: *const u8, len: usize, ty: Encoding, cr: CodeRange) -> Self {
        RStringInner {
            content: StringContent {
                shared: SharedContent {
                    tag: STRING_SHARED_TAG,
                    ptr,
                    len,
                    root,
                },
            },
            ty,
            cr: Cell::new(cr),
            c_term: 0,
        }
    }

    /// Whether this string is a zero-copy view into a shared root's
    /// buffer.
    #[inline]
    pub(crate) fn is_shared(&self) -> bool {
        self.content.is_shared()
    }

    /// The hidden root whose buffer this string shares, if any. Used
    /// by the GC to keep the buffer owner alive.
    #[inline]
    pub(crate) fn shared_root(&self) -> Option<Value> {
        if self.content.is_shared() {
            // SAFETY: tag-discriminated.
            Some(unsafe { self.content.shared.root })
        } else {
            None
        }
    }

    /// Mutation funnel: every write to the byte buffer goes through
    /// here. A shared string is first detached from its root
    /// (copy-on-write); an owned string is returned as-is.
    #[inline]
    fn owned_mut(&mut self) -> &mut SmallVec<[u8; STRING_INLINE_CAP]> {
        self.c_term = 0;
        self.owned_buffer()
    }

    /// [`Self::owned_mut`] for the C API layer, which keeps track of the
    /// NUL after the bytes itself (`c_term`).
    #[inline]
    fn owned_buffer(&mut self) -> &mut SmallVec<[u8; STRING_INLINE_CAP]> {
        if self.content.is_shared() {
            self.uniquify();
        }
        // SAFETY: owned is the live variant (just uniquified if needed).
        unsafe { &mut self.content.owned }
    }

    /// [`Self::owned_mut`] for an append of `additional` bytes: a shared
    /// view is detached into a buffer that already has the room, sized as
    /// `SmallVec` would have grown it, so the copy-on-write and the growth
    /// are one allocation and one copy instead of an exact-fit copy that
    /// the append reallocates at once.
    #[inline]
    fn owned_mut_for_append(
        &mut self,
        additional: usize,
    ) -> &mut SmallVec<[u8; STRING_INLINE_CAP]> {
        if self.content.is_shared() {
            self.uniquify_with_room(additional);
        }
        self.c_term = 0;
        // SAFETY: owned is the live variant (just uniquified if needed).
        unsafe { &mut self.content.owned }
    }

    /// Grow the owned buffer so it can hold `cap` bytes without
    /// reallocating — `String.new(capacity:)`'s allocation hint. A
    /// shared view is detached first: a sharer has no buffer of its own
    /// to grow. Nothing observable changes, so the cached code range
    /// stays valid.
    ///
    /// Fallible on purpose. `capacity: 2 ** 62` is a legal Ruby
    /// expression that CRuby answers with `NoMemoryError`; an
    /// infallible `reserve` would abort the process instead.
    pub(crate) fn try_reserve_capacity(&mut self, cap: usize) -> bool {
        let buf = self.owned_mut();
        let additional = cap.saturating_sub(buf.len());
        if additional == 0 {
            return true;
        }
        // Ask `may_allocate` first: the `MONORUBY_MALLOC_HARD_LIMIT` guard
        // aborts the process rather than failing the allocation, so
        // `try_reserve` would never get to report a `capacity: 2 ** 62`,
        // and macOS would grant one past physical memory.
        if !crate::alloc::may_allocate(additional) {
            return false;
        }
        buf.try_reserve(additional).is_ok()
    }

    /// The bytes, for overwriting in place at the same length (a shared
    /// view is detached first). The cached code range is dropped, since
    /// the caller may write anything.
    pub(crate) fn as_bytes_mut(&mut self) -> &mut [u8] {
        self.cr.set(CodeRange::Unknown);
        self.owned_mut().as_mut_slice()
    }

    /// The buffer as CRuby's `RSTRING_PTR` hands it to a C extension
    /// (`ext.rs`, `str_cptr`): detached from any shared root, with a NUL
    /// in the spare capacity right after the last byte (the length is
    /// unchanged), and the cached code range dropped, since the caller
    /// may write through the pointer. Returns the pointer and the length.
    pub(crate) fn c_str_ptr(&mut self) -> (*mut u8, usize) {
        self.cr.set(CodeRange::Unknown);
        self.c_str_ptr_read()
    }

    /// `rb_str_capacity` for a C extension: the bytes `c_str_ptr_read`'s
    /// buffer holds before the NUL, never less than CRuby's embedded
    /// capacity (23 on 64-bit). CRuby keeps every short string embedded
    /// with that much room, and extensions rely on it being positive:
    /// liquid-c grows its output by doubling `rb_str_capacity` until it
    /// fits, which never ends from 0. A long shared view answers its
    /// length, as CRuby's shared strings do; a short one is detached.
    pub(crate) fn c_capacity(&mut self) -> usize {
        const EMBED_CAPA: usize = 23;
        if self.content.is_shared() && self.content.as_slice().len() > EMBED_CAPA {
            return self.content.as_slice().len();
        }
        let buf = self.owned_buffer();
        let need = buf.len().max(EMBED_CAPA) + 1;
        if buf.capacity() < need {
            buf.reserve(need - buf.len());
            self.c_term = 0;
        }
        self.c_str_ptr_read();
        self.owned_buffer().capacity() - 1
    }

    /// `rb_str_modify`: the bytes become this string's own and the code
    /// range is dropped, with no terminator written, so bytes an extension
    /// put past the length (to `rb_str_set_len` over next) survive.
    pub(crate) fn c_modify(&mut self) {
        self.cr.set(CodeRange::Unknown);
        self.owned_buffer();
    }

    /// `rb_str_modify_expand`: [`Self::c_modify`] with room for
    /// `additional` bytes (and the terminator) after the ones there.
    pub(crate) fn c_modify_expand(&mut self, additional: usize) {
        let len = self.len();
        let room = len
            .checked_add(additional)
            .and_then(|n| n.checked_add(self.terminator_len()))
            .expect("string length overflow");
        self.c_modify();
        if self.owned_buffer().capacity() < room {
            self.set_buffer_len(len + additional);
            // SAFETY: `len` bytes were there before the growth.
            unsafe { self.owned_buffer().set_len(len) };
            self.c_term = 0;
        }
        self.c_str_ptr_read();
    }

    /// How many NUL bytes end a C string of this encoding: CRuby's
    /// `TERM_LEN`.
    #[inline(always)]
    fn terminator_len(&self) -> usize {
        match self.ty {
            Encoding::Utf16Le | Encoding::Utf16Be => 2,
            Encoding::Utf32Le | Encoding::Utf32Be => 4,
            _ => 1,
        }
    }

    /// Write the NUL after the bytes of the owned buffer.
    #[inline]
    fn write_terminator(&mut self) {
        let n = self.terminator_len();
        let buf = self.owned_buffer();
        buf.reserve(n);
        let len = buf.len();
        // SAFETY: `reserve(n)` made room for `n` bytes past `len`; writing
        // spare capacity does not change the contents.
        unsafe {
            let end = buf.as_mut_ptr().add(len);
            // Not one `write_bytes`, which would call `memset` for a byte.
            *end = 0;
            if n > 1 {
                std::ptr::write_bytes(end.add(1), 0, n - 1);
            }
        }
        // A length that does not fit is written each time.
        self.c_term = u32::try_from(len + 1).unwrap_or(0);
    }

    /// [`Self::c_str_ptr`] for a reader (`RSTRING_PTR`): the same
    /// NUL-terminated owned buffer, but the cached code range stands,
    /// since the bytes do not change. A C extension that writes through
    /// the pointer calls `rb_str_modify` (`c_str_ptr`) first, as CRuby
    /// requires — clearing the code range on every read would rescan
    /// the whole string at the next regexp match (strscan).
    pub(crate) fn c_str_ptr_read(&mut self) -> (*mut u8, usize) {
        if self.content.is_shared() {
            // Detach with the terminator's byte already there, rather than
            // copying at the exact length and growing the copy at once.
            let bytes = self.content.as_slice();
            let mut owned = SmallVec::with_capacity(bytes.len() + 1);
            owned.extend_from_slice(bytes);
            // Plain assignment: the old value is shared, so RStringInner's
            // Drop has nothing to release for it.
            self.content = StringContent::from_owned(owned);
            self.c_term = 0;
        }
        let len = self.len();
        if self.c_term as usize != len + 1 {
            self.write_terminator();
        }
        (self.owned_buffer().as_mut_ptr(), len)
    }

    /// `RSTRING_PTR` as `ext.rs`'s `str_rptr` hands it out: the bytes of
    /// a shared view in place when a NUL follows them, otherwise
    /// [`Self::c_str_ptr_read`]'s owned, terminated buffer.
    ///
    /// A view's bytes must not move from one call to the next while
    /// nothing writes to the string: C code does pointer arithmetic
    /// across calls (stringio's `ptr->pos = e - RSTRING_PTR(str)`, its
    /// `rb_str_subseq` in between making the string a view of a root).
    /// A root with a spare byte after its bytes keeps a NUL there
    /// (`terminate_root`), and a root's buffer is frozen, so a view that
    /// ends where such a root ends — or at a byte of the root that is
    /// NUL — is terminated for as long as it stays a view. Any other
    /// view (the middle of a buffer, or the end of one with no spare
    /// byte) is copied out once, as CRuby never shares the middle of a
    /// buffer (its `SHARABLE_MIDDLE_SUBSTRING` is off) and every string
    /// it hands out is terminated (#2398).
    pub(crate) fn c_rptr(&mut self) -> (*mut u8, usize) {
        if self.content.is_shared() {
            // SAFETY: tag-discriminated.
            let sc = unsafe { self.content.shared };
            // A writable C pointer must not alias process-wide bytes.
            if sc.root.is_process_string() {
                return self.c_str_ptr_read();
            }
            let root = sc.root.as_rstring_inner();
            debug_assert!(root.owned_spilled());
            let base = root.as_ptr();
            // SAFETY: a view lies inside its root's bytes.
            let end = unsafe { sc.ptr.add(sc.len).offset_from(base) } as usize;
            let terminated = if end < root.len() {
                root.as_bytes()[end] == 0
            } else {
                end < root.owned_capacity()
            };
            if terminated {
                return (sc.ptr as *mut u8, sc.len);
            }
        }
        self.c_str_ptr_read()
    }

    /// Set the length to `len` — CRuby's `rb_str_resize` /
    /// `rb_str_set_len` for a C extension. Truncating keeps the buffer;
    /// growing within the buffer's capacity keeps the bytes already there
    /// (the extension wrote them through `c_str_ptr`: json's parser fills
    /// an `rb_str_buf_new` buffer and then `rb_str_set_len`s it); growing
    /// past the capacity pads with NUL bytes.
    ///
    /// Growing past the capacity allocates `len + 1` bytes, or twice the
    /// old capacity when that is more: the extra byte is the terminator
    /// `c_str_ptr_read` writes, so the `RSTRING_PTR` that follows (a
    /// `recv` into `rb_str_new(NULL, len)`) finds room for it instead of
    /// reallocating and copying the whole buffer. `SmallVec`'s own growth
    /// rounds to a power of two, so a 64 KiB `len` used to get exactly
    /// 64 KiB and the terminator then doubled it to 128 KiB — the size at
    /// which glibc's allocator starts returning the heap top to the kernel,
    /// so puma's `read_nonblock(65536)` paid for fresh pages on every
    /// request. Doubling keeps repeated growth (StringIO's writes)
    /// amortized. An empty buffer is replaced by a `calloc`ed one rather
    /// than grown and filled.
    ///
    /// The terminator goes after the new length at once, as CRuby's does:
    /// a later `rb_str_set_len` past it takes it in.
    pub(crate) fn resize_keep_capacity(&mut self, len: usize) {
        self.cr.set(CodeRange::Unknown);
        self.set_buffer_len(len);
        self.write_terminator();
    }

    #[inline(always)]
    fn set_buffer_len(&mut self, len: usize) {
        let buf = self.owned_buffer();
        if len <= buf.capacity() {
            // SAFETY: `len` is within the allocation. The bytes between
            // the old and the new length were written by the extension
            // or belonged to the string before a truncation (the C API
            // layer's `rb_str_buf_new` zero-fills its capacity first),
            // and `u8` has no invalid bit pattern.
            unsafe { buf.set_len(len) };
        } else {
            let want = len
                .checked_add(1)
                .expect("string length overflow")
                .max(buf.capacity().saturating_mul(2));
            if buf.is_empty() {
                // A fresh buffer (`rb_str_new(NULL, len)`,
                // `rb_str_buf_new`): zeroed by `calloc`, which leaves
                // memory fresh from the kernel untouched, where filling
                // it here would fault in every page of a 64 KiB `recv`
                // buffer that the kernel then writes a few hundred bytes
                // of.
                let mut v = vec![0u8; want];
                v.truncate(len);
                *buf = SmallVec::from_vec(v);
            } else {
                buf.reserve_exact(want - buf.len());
                buf.resize(len, 0);
            }
        }
    }

    /// Detach a shared string from its root in place — `uniquify` for
    /// callers outside this module (the JIT's inline `String#<<` calls
    /// this through `runtime::str_detach` and retries its append on the
    /// now-owned buffer instead of deopting). A no-op on an owned string.
    pub(crate) fn detach(&mut self) {
        self.uniquify();
    }

    pub(crate) fn fstring_from_bytes(bytes: &[u8], enc: Encoding, cr: CodeRange) -> Self {
        let content = if bytes.len() > STRING_INLINE_CAP {
            let mut buf = SmallVec::with_capacity(bytes.len() + 1);
            buf.extend_from_slice(bytes);
            terminate_root(&mut buf, false);
            buf
        } else {
            SmallVec::from_slice(bytes)
        };
        RStringInner::from(content, enc, cr)
    }

    /// Detach a shared string from its root by copying the viewed
    /// bytes into a fresh owned buffer (the "write" half of
    /// copy-on-write).
    fn uniquify(&mut self) {
        if self.content.is_shared() {
            let owned = SmallVec::from_slice(self.content.as_slice());
            // Plain assignment: the old value is shared, so RStringInner's
            // Drop has nothing to release for it.
            self.content = StringContent::from_owned(owned);
            self.c_term = 0;
        }
    }

    /// [`Self::uniquify`] ahead of an append of `additional` bytes: the
    /// owned buffer gets the capacity `SmallVec::reserve` would grow an
    /// exact-fit copy to.
    fn uniquify_with_room(&mut self, additional: usize) {
        debug_assert!(self.content.is_shared());
        let bytes = self.content.as_slice();
        let cap = bytes
            .len()
            .checked_add(additional)
            .and_then(usize::checked_next_power_of_two)
            .expect("capacity overflow");
        // A `Vec` of that capacity, adopted as it is: one allocation and
        // one copy (`SmallVec::with_capacity` goes through its general
        // `try_grow`).
        let mut buf = Vec::<u8>::with_capacity(cap);
        // SAFETY: `cap >= bytes.len()`, and a fresh allocation cannot
        // overlap the root's buffer.
        unsafe {
            std::ptr::copy_nonoverlapping(bytes.as_ptr(), buf.as_mut_ptr(), bytes.len());
            buf.set_len(bytes.len());
        }
        // Plain assignment, as in `uniquify`.
        self.content = StringContent::from_owned(SmallVec::from_vec(buf));
        self.c_term = 0;
    }

    /// [`Self::detach`] for a caller about to append (the JIT's inline
    /// `String#<<`): the owned buffer has room to grow into.
    pub(crate) fn detach_for_append(&mut self) {
        if self.content.is_shared() {
            self.uniquify_with_room(1);
        }
    }

    pub fn encoding(&self) -> Encoding {
        self.ty
    }

    /// Set the declared encoding tag. Resets the cached code range
    /// since the same bytes may now classify differently
    /// (`"abc".force_encoding("UTF-16LE")` was SevenBit under
    /// UTF-8 but has odd byte count under UTF-16LE).
    pub fn set_encoding(&mut self, ty: Encoding) {
        // Re-tagging with the same encoding changes nothing the code
        // range describes; keep it cached. (Dropping it made every
        // `sub` / `gsub` / `force_encoding` result an *uncached* piece,
        // which the append fast path then folded into an Unknown
        // receiver — see `emit_string_shl`.)
        if self.ty != ty {
            self.ty = ty;
            // No bytes are 7-bit in every encoding (`classify`), so an
            // empty buffer made by `String.new(encoding: ..)` starts
            // with a cached range instead of one no append can fold.
            self.cr.set(if self.is_empty() {
                CodeRange::SevenBit
            } else {
                CodeRange::Unknown
            });
        }
    }

    /// Read the same bytes under `enc`, for a conversion that changes
    /// none of them. The code range is carried over where it still
    /// holds: under the same encoding, and for 7-bit text between two
    /// ASCII-compatible ones.
    pub(crate) fn retag_under(&mut self, enc: Encoding) {
        let cr = match self.cr.get() {
            cr if enc == self.ty => cr,
            CodeRange::SevenBit if self.ty.is_ascii_compatible() && enc.is_ascii_compatible() => {
                CodeRange::SevenBit
            }
            _ => CodeRange::Unknown,
        };
        self.ty = enc;
        self.cr.set(cr);
    }

    /// Returns the cached code range, computing it on first call.
    pub fn code_range(&self) -> CodeRange {
        match self.cr.get() {
            CodeRange::Unknown => {
                let cr = self.ty.classify(self.as_bytes());
                self.cr.set(cr);
                cr
            }
            other => other,
        }
    }

    pub fn is_ascii_only(&self) -> bool {
        matches!(self.code_range(), CodeRange::SevenBit)
    }

    /// Whether the string is already known to be ASCII-only text in an
    /// ASCII-compatible encoding, so that every byte is a character.
    /// Reads the cached code range and never scans: `false` means "not
    /// known", and the caller takes its general path.
    #[inline]
    pub(crate) fn is_known_single_byte(&self) -> bool {
        self.cr.get() == CodeRange::SevenBit && self.ty.is_ascii_compatible()
    }

    pub fn is_valid_encoding(&self) -> bool {
        matches!(self.code_range(), CodeRange::SevenBit | CodeRange::Valid)
    }

    /// Number of characters under the declared encoding. Always
    /// succeeds — broken byte sequences fall back to byte counting
    /// (matches CRuby's `String#length` returning byte length on
    /// invalid UTF-8).
    /// Whether every byte is one character, so that character indices
    /// are byte offsets: the single-byte encodings (BINARY, US-ASCII,
    /// ISO-8859-*, …) and ISO-2022-JP, which `char_length` and
    /// `get_range` count by bytes too. ASCII-only content in any other
    /// encoding is not included; ask `is_ascii_only` for that.
    pub fn is_byte_indexed(&self) -> bool {
        self.ty.is_byte_indexed()
    }

    /// Whether a character index of this string is its byte offset at
    /// every position: a byte-indexed encoding, or ASCII-only content
    /// in an ASCII-compatible one (CRuby's `single_byte_optimizable`).
    pub fn is_single_byte_optimizable(&self) -> bool {
        self.is_byte_indexed()
            || (self.ty.is_ascii_compatible() && self.code_range() == CodeRange::SevenBit)
    }

    /// The number of characters that start before byte offset `byte`
    /// (a character `byte` falls inside counts), under the string's
    /// declared encoding: what `MatchData#begin` and `String#=~` answer
    /// for a byte offset. The byte offset itself for a
    /// [single-byte-optimizable](Self::is_single_byte_optimizable)
    /// string, UTF-8 counted a word at a time when the string is valid,
    /// and a walk of the characters otherwise (#2535).
    pub fn char_index_of_byte(&self, byte: usize) -> usize {
        if byte == 0 || self.is_single_byte_optimizable() {
            return byte;
        }
        let bytes = self.as_bytes();
        if matches!(self.ty, Encoding::Utf8(_)) && self.code_range() == CodeRange::Valid {
            // The character heads before `byte`: a byte inside a
            // character counts it, as the walk below does.
            return utf8_char_count(&bytes[..byte.min(bytes.len())]);
        }
        let mut n = 0;
        let mut consumed = 0;
        for c in self.iter_char_bytes() {
            if consumed >= byte {
                break;
            }
            consumed += c.len();
            n += 1;
        }
        n
    }

    pub fn char_length(&self) -> usize {
        match self.ty {
            // Fixed 1-byte-per-char.
            // Walked encodings count characters, not bytes: Emacs-Mule
            // and the CJK double-byte sets (#1473).
            Encoding::NamedByte(_) if mbc_walker(self.ty).is_some() => match self.code_range() {
                CodeRange::SevenBit => self.len(),
                _ => self.iter_char_bytes().count(),
            },
            Encoding::Ascii8
            | Encoding::UsAscii
            | Encoding::Iso8859(_)
            | Encoding::Other(_)
            | Encoding::NamedByte(_)
            // ISO-2022-JP counts bytes, as CRuby does for a dummy
            // encoding and as this string's own character iterator
            // already does (`fixed_char_width` is 1 for it). Decoding
            // it here made `length` 2 where `chars.size` was 10.
            | Encoding::Iso2022Jp => self.len(),
            // UTF-16 / UTF-32 with one extra unit per broken trailing
            // byte. CRuby's `String#length` for these reports the
            // number of *complete* code units plus one per stray byte
            // ("adds 1 (and not 2) for a incomplete surrogate in
            // UTF-16").
            // A surrogate pair counts once, so the units have to be
            // walked; a stray trailing byte still adds one.
            Encoding::Utf16Le | Encoding::Utf16Be => self.iter_char_bytes().count(),
            Encoding::Utf32Le | Encoding::Utf32Be => {
                let len = self.len();
                len / 4 + (len % 4 > 0) as usize
            }
            // UTF-8: count valid scalars and count each invalid byte
            // individually (CRuby's "adds 1 for every invalid byte
            // in UTF-8" rule). Use the cached cr instead of re-running
            // from_utf8 -- a SevenBit string can answer in O(1).
            Encoding::Utf8(_) => match self.code_range() {
                CodeRange::SevenBit => self.len(),
                CodeRange::Valid => utf8_char_count(self.as_bytes()),
                CodeRange::Broken => self.iter_char_bytes().count(),
                // code_range() always populates `cr` to a concrete
                // variant before returning; Unknown is unreachable.
                CodeRange::Unknown => unreachable!(),
            },
            // EUC-JP / Shift_JIS: native stateless multibyte decode.
            // ASCII-only content is 1 byte/char, so the cached
            // SevenBit range answers in O(1); otherwise walk the
            // encoding-aware character iterator.
            Encoding::EucJp(_) | Encoding::Sjis(_) => match self.code_range() {
                CodeRange::SevenBit => self.len(),
                _ => self.iter_char_bytes().count(),
            },
        }
    }

    /// Iterate the string's characters as byte-slice views into
    /// `self`. The yielded slices reference `self.content`. Used by
    /// `String#chars` / `#each_char` / `#slice` to be encoding-aware
    /// without converting through a `&str`.
    pub fn iter_char_bytes(&self) -> CharByteIter<'_> {
        CharByteIter {
            bytes: self.as_bytes(),
            pos: 0,
            encoding: self.ty,
        }
    }

    /// Codepoint-reversed copy of `self`. The declared encoding and
    /// the cached code range are both preserved: reversing UTF-8
    /// codepoints yields valid UTF-8, ASCII-only buffers stay
    /// ASCII-only, and a broken UTF-8 input stays broken because
    /// `iter_char_bytes` walks invalid bytes one-at-a-time (the
    /// same "each invalid byte is its own char" rule CRuby's
    /// `rb_str_reverse` applies).
    pub fn reverse(&self) -> Self {
        let enc = self.ty;
        let bytes = self.as_bytes();
        let cr = self.code_range();

        // Fast path — pure byte reversal — when every char occupies
        // a single byte: SevenBit (ASCII-only under any encoding) or
        // genuine single-byte encodings regardless of content.
        let byte_reversible = matches!(cr, CodeRange::SevenBit)
            || matches!(
                enc,
                Encoding::Ascii8 | Encoding::UsAscii | Encoding::Iso8859(_)
            );
        if byte_reversible {
            let mut buf: SmallVec<[u8; STRING_INLINE_CAP]> = SmallVec::with_capacity(bytes.len());
            buf.extend(bytes.iter().rev().copied());
            return RStringInner::from(buf, enc, cr);
        }

        // Encoding-aware path. Walk the source forward via
        // `iter_char_bytes` and copy each char's bytes into the
        // output starting from the tail. This costs one allocation
        // and one forward pass — no intermediate Vec of slices.
        let n = bytes.len();
        let mut buf: SmallVec<[u8; STRING_INLINE_CAP]> = SmallVec::with_capacity(n);
        // SAFETY: capacity is exactly `n` and the loop below writes
        // every byte before the value is observed (each
        // `iter_char_bytes` step consumes a disjoint slice covering
        // the whole buffer in aggregate).
        unsafe {
            buf.set_len(n);
            let dst = buf.as_mut_ptr();
            let mut write = n;
            for slice in self.iter_char_bytes() {
                write -= slice.len();
                std::ptr::copy_nonoverlapping(slice.as_ptr(), dst.add(write), slice.len());
            }
            debug_assert_eq!(write, 0);
        }
        RStringInner::from(buf, enc, cr)
    }

    /// Negotiate the result encoding for an operation that combines
    /// `self` and `other` (string concatenation, replacement, …).
    /// Returns `None` if the two encodings are not compatible —
    /// callers should raise `Encoding::CompatibilityError`.
    pub fn compatible_encoding(&self, other: &Self) -> Option<Encoding> {
        // Equal encodings always compatible (even dummy / non-ASCII-
        // compatible — `"".force_encoding("UTF-7") +
        // "".force_encoding("UTF-7")` keeps UTF-7).
        if self.encoding() == other.encoding() {
            return Some(self.encoding());
        }
        let self_empty = self.is_empty();
        let other_empty = other.is_empty();
        // Both empty: left wins unconditionally (CRuby preserves
        // the receiver's declared encoding when both sides carry
        // no bytes — even when the encodings are non-ASCII-compat
        // or dummy, e.g. `"".encode("UTF-16BE") << "".encode("US-ASCII")`
        // ⇒ UTF-16BE).
        if self_empty && other_empty {
            return Some(self.encoding());
        }
        // One side empty (E), other non-empty (N) — CRuby's
        // `rb_enc_compatible` rule:
        //   - If N is 7-bit ASCII-only AND E.encoding is
        //     ASCII-compatible → the *left*-most encoding wins.
        //   - Otherwise → N's encoding wins (covers both "N has
        //     non-ASCII content" and "E is non-ASCII-compat").
        // The "left wins on 7-bit" branch matches behaviour like
        // `"".encode("UTF-8") << "abc".encode("US-ASCII")` ⇒ UTF-8
        // and its mirror `"abc".encode("US-ASCII") << "".encode("UTF-8")`
        // ⇒ US-ASCII.
        if self_empty {
            if self.encoding().is_ascii_compatible()
                && matches!(other.code_range(), CodeRange::SevenBit)
            {
                return Some(self.encoding());
            }
            return Some(other.encoding());
        }
        if other_empty {
            // N is `self`: its encoding wins on both arms of the rule
            // above, so its content is not looked at.
            return Some(self.encoding());
        }
        // Both non-empty: `Encoding::compatible`'s rule, asking for
        // `other`'s code range first. A 7-bit `other` settles it for
        // `self`'s encoding whatever `self` holds, as in CRuby's
        // `rb_str_buf_append` / `rb_enc_cr_str_buf_cat`, which never
        // scan the receiver for a 7-bit piece. `self` is the receiver
        // of an append here, and its cached range may be gone before
        // every append: a C extension's `rb_str_modify` drops it
        // (StringIO#write calls that each time), as do `force_encoding`
        // and `append_as_bytes`. Classifying it regardless made a run
        // of appends of ASCII text in another encoding quadratic
        // (#2622).
        if !self.encoding().is_ascii_compatible() || !other.encoding().is_ascii_compatible() {
            return None;
        }
        if matches!(other.code_range(), CodeRange::SevenBit) {
            return Some(self.encoding());
        }
        if matches!(self.code_range(), CodeRange::SevenBit) {
            return Some(other.encoding());
        }
        None
    }

    /// True if the `&str`-based pattern/transform machinery must go
    /// through the byte↔`U+00XX` surrogate mapping ([`Self::regex_view`])
    /// instead of reading the bytes as UTF-8 directly: the declared
    /// encoding is a byte-oriented one (not UTF-8/US-ASCII, not
    /// UTF-16/32) and the content has non-ASCII bytes. ASCII-only
    /// content needs no mapping — it is its own UTF-8 image.
    ///
    /// Note this is keyed on the *declared* encoding, not on whether
    /// the bytes happen to be valid UTF-8: ISO-8859-1 `"\xC3\xA9"`
    /// is two characters (`Ã©`), and reading it as UTF-8 (`é`) would
    /// give regex `.`/char-offset semantics of the wrong encoding.
    pub fn needs_byte_mapping(&self) -> bool {
        self.ty.is_byte_oriented() && !self.is_ascii_only()
    }

    /// A guaranteed-valid-UTF-8 view of `self` for the `&str`-based
    /// pattern/transform machinery (regex matching, `tr`, `succ`,
    /// `split`, …).
    ///
    /// - UTF-8 / US-ASCII / ASCII-only content: the direct byte view
    ///   (borrowed), erroring like [`Self::check_utf8`] on broken
    ///   UTF-8 — matching CRuby's `ArgumentError` for regex
    ///   operations on invalid strings.
    /// - Byte-oriented encodings with 8-bit content: an owned
    ///   surrogate image where every byte `b` becomes the scalar
    ///   `U+00bb` ([`map_bytes_to_utf8`]). One original byte ↔ one
    ///   `char` in the view, so *char* offsets/counts in the view
    ///   equal *byte* (= character, for single-byte encodings)
    ///   offsets in the original. Results computed in view space are
    ///   decoded back with [`Self::from_mapped_utf8`].
    ///
    /// For multibyte byte-oriented encodings (EUC-JP / Shift_JIS)
    /// this is a byte-wise approximation of CRuby's per-encoding
    /// character walking; ASCII-pattern matching still lands on the
    /// right bytes (previously these raised outright).
    pub fn regex_view(&self) -> Result<std::borrow::Cow<'_, str>> {
        if self.needs_byte_mapping() {
            Ok(std::borrow::Cow::Owned(map_bytes_to_utf8(self.as_bytes())))
        } else {
            self.check_utf8().map(std::borrow::Cow::Borrowed)
        }
    }

    /// Decode a string built in [`Self::regex_view`]'s surrogate
    /// space back to raw bytes tagged `enc`: every scalar `≤ U+00FF`
    /// becomes the single byte of the same value. Scalars above
    /// `U+00FF` can only appear if a replacement smuggled in
    /// characters the byte encoding cannot hold (the compatibility
    /// checks normally raise first); those keep their UTF-8 bytes as
    /// a best effort rather than panicking.
    pub fn from_mapped_utf8(s: &str, enc: Encoding) -> Self {
        let mut out: SmallVec<[u8; STRING_INLINE_CAP]> = SmallVec::with_capacity(s.len());
        for c in s.chars() {
            let cp = c as u32;
            if cp <= 0xFF {
                out.push(cp as u8);
            } else {
                let mut buf = [0u8; 4];
                out.extend_from_slice(c.encode_utf8(&mut buf).as_bytes());
            }
        }
        RStringInner::from(out, enc, CodeRange::Unknown)
    }

    pub fn check_utf8(&self) -> Result<&str> {
        // Skip the O(n) re-validation when we already know the answer:
        //
        //   - SevenBit: every byte is < 0x80, which is a strict subset
        //     of valid UTF-8, regardless of the declared encoding.
        //   - Utf8 + Valid: classify ran from_utf8 and accepted the
        //     bytes. Other encodings can also classify as Valid (e.g.
        //     EUC-JP / ASCII-8BIT) without being valid UTF-8, so we
        //     still re-check those.
        let cr = self.code_range();
        if matches!(cr, CodeRange::SevenBit)
            || (matches!(self.ty, Encoding::Utf8(_)) && matches!(cr, CodeRange::Valid))
        {
            // SAFETY: see above.
            return Ok(unsafe { std::str::from_utf8_unchecked(self.as_bytes()) });
        }
        match std::str::from_utf8(self) {
            Ok(s) => Ok(s),
            Err(_) => Err(MonorubyErr::argumenterr("invalid byte sequence in UTF-8")),
        }
    }

    /// Returns a copy of `self` with each invalid byte sequence replaced
    /// by `repl` (default `"\u{FFFD}"` for Unicode-aware encodings, `"?"`
    /// for ASCII-only encodings).
    pub fn scrub(&self, repl: &RStringInner) -> Result<RStringInner> {
        let bytes = self.as_bytes();
        let enc = self.encoding();
        if self.is_valid_encoding() {
            // Already valid — clone the receiver so the result inherits
            // its cached cr instead of reverting to Unknown. Same alloc
            // cost as `from_encoding(bytes, enc)` (both copy `bytes`),
            // but preserves the SevenBit/Valid classification the caller
            // had already paid for.
            return Ok(self.clone());
        }
        let mut out: Vec<u8> = Vec::with_capacity(bytes.len());
        match enc {
            Encoding::Utf8(_) => scrub_utf8(bytes, repl.as_bytes(), &mut out),
            Encoding::UsAscii => {
                for &b in bytes {
                    if b < 0x80 {
                        out.push(b);
                    } else {
                        out.extend_from_slice(repl.as_bytes());
                    }
                }
            }
            // Emacs-Mule, EUC-JP and Shift_JIS share one walk: an
            // ill-formed subpart is a *run*, not a byte, so a
            // truncated EUC-JP tail (`8F A1`) is one replacement and
            // not two. Shift_JIS never has such a run — its widest
            // character is two bytes — but it costs nothing to say so
            // once.
            _ if mbc_walker(enc).is_some() => {
                let (max_len, precise) = mbc_walker(enc).unwrap();
                out = scrub_mbc(bytes, repl.as_bytes(), max_len, precise);
            }
            // UTF-16/32: replace each ill-formed coding unit (a lone
            // surrogate half, a non-scalar UTF-32 unit) and the odd
            // tail, unit by unit, as `rb_enc_str_scrub` does.
            Encoding::Utf16Le | Encoding::Utf16Be => {
                let be = enc == Encoding::Utf16Be;
                let unit = |i: usize| {
                    let (hi, lo) = if be {
                        (bytes[i], bytes[i + 1])
                    } else {
                        (bytes[i + 1], bytes[i])
                    };
                    ((hi as u32) << 8) | lo as u32
                };
                let mut i = 0;
                while i + 2 <= bytes.len() {
                    let u = unit(i);
                    let width = if (0xD800..0xDC00).contains(&u) {
                        if i + 4 <= bytes.len() && (0xDC00..0xE000).contains(&unit(i + 2)) {
                            4
                        } else {
                            0
                        }
                    } else if (0xDC00..0xE000).contains(&u) {
                        0
                    } else {
                        2
                    };
                    if width == 0 {
                        out.extend_from_slice(repl.as_bytes());
                        // Little-endian, a high surrogate before a
                        // cut unit is one character cut short: the
                        // byte that would tell is the missing one
                        // (#2912).
                        i += if !be && (0xD800..0xDC00).contains(&u) && i + 3 == bytes.len() {
                            3
                        } else {
                            2
                        };
                    } else {
                        out.extend_from_slice(&bytes[i..i + width]);
                        i += width;
                    }
                }
                if i < bytes.len() {
                    out.extend_from_slice(repl.as_bytes());
                }
            }
            Encoding::Utf32Le | Encoding::Utf32Be => {
                let be = enc == Encoding::Utf32Be;
                let mut i = 0;
                while i + 4 <= bytes.len() {
                    let u = if be {
                        u32::from_be_bytes([bytes[i], bytes[i + 1], bytes[i + 2], bytes[i + 3]])
                    } else {
                        u32::from_le_bytes([bytes[i], bytes[i + 1], bytes[i + 2], bytes[i + 3]])
                    };
                    if !utf32_unit_is_char(u) {
                        out.extend_from_slice(repl.as_bytes());
                    } else {
                        out.extend_from_slice(&bytes[i..i + 4]);
                    }
                    i += 4;
                }
                if i < bytes.len() {
                    out.extend_from_slice(repl.as_bytes());
                }
            }
            _ => out.extend_from_slice(bytes),
        }
        // Scrub by definition produces a fully valid byte sequence under
        // `enc`, so we eagerly classify the result. Skipping this leaves
        // cr=Unknown and the next operation that touches cr would walk
        // the whole buffer again.
        Ok(RStringInner::from_encoding_scanned(&out, enc))
    }

    /// O(1): build a UTF-8 string from `&str` without scanning.
    /// `&str` guarantees valid UTF-8 bytes, but the resulting string
    /// starts with `cr = Unknown` — the first operation that needs
    /// the code range (e.g. `is_ascii_only?`, `check_utf8`,
    /// encoding compatibility) will lazy-classify. Use this for
    /// ephemeral strings where the cr may never be queried; pay the
    /// scan only when something needs it.
    pub fn from_str(s: &str) -> Self {
        RStringInner::from(
            SmallVec::from_slice(s.as_bytes()),
            Encoding::UTF8,
            CodeRange::Unknown,
        )
    }

    /// O(N): build a UTF-8 string and pre-scan it so `cr` is set to
    /// `SevenBit` (all bytes < 0x80) or `Valid`. Use for long-lived
    /// strings whose `cr` will be queried often or that are templates
    /// for many `deep_copy` clones — paying the scan once up front
    /// amortises across every later cr-needing operation.
    pub fn from_str_scanned(s: &str) -> Self {
        let cr = if s.is_ascii() {
            CodeRange::SevenBit
        } else {
            CodeRange::Valid
        };
        RStringInner::from(SmallVec::from_slice(s.as_bytes()), Encoding::UTF8, cr)
    }

    /// O(1) variant of `from_str_scanned` that consumes a `String`.
    /// See `from_str` for the distinction between scanning and lazy
    /// variants.
    pub fn from_string(s: String) -> Self {
        RStringInner::from(
            SmallVec::from_vec(s.into_bytes()),
            Encoding::UTF8,
            CodeRange::Unknown,
        )
    }

    /// O(N) variant of `from_string` that pre-scans for SevenBit.
    pub fn from_string_scanned(s: String) -> Self {
        let cr = if s.is_ascii() {
            CodeRange::SevenBit
        } else {
            CodeRange::Valid
        };
        RStringInner::from(SmallVec::from_vec(s.into_bytes()), Encoding::UTF8, cr)
    }

    pub fn bytes(slice: &[u8]) -> Self {
        RStringInner::from(
            SmallVec::from_slice(slice),
            Encoding::Ascii8,
            CodeRange::Unknown,
        )
    }

    pub fn bytes_from_vec(vec: Vec<u8>) -> Self {
        RStringInner::from(
            SmallVec::from_vec(vec),
            Encoding::Ascii8,
            CodeRange::Unknown,
        )
    }

    /// O(1): build a string with the given encoding without
    /// scanning. `cr = Unknown`; lazy-classify on first need.
    pub fn from_encoding(slice: &[u8], encoding: Encoding) -> Self {
        RStringInner::from(SmallVec::from_slice(slice), encoding, CodeRange::Unknown)
    }

    /// O(1): take ownership of an already-built byte buffer with a
    /// pre-computed `cr` (the caller tracked it while building — see
    /// `Array#join`).
    pub(crate) fn from_vec_cr(bytes: Vec<u8>, encoding: Encoding, cr: CodeRange) -> Self {
        RStringInner::from(SmallVec::from_vec(bytes), encoding, cr)
    }

    /// O(1): take ownership of a buffer that was built directly in the
    /// string's own representation — a short result never touched the
    /// heap, a long one is adopted without a copy (see
    /// `concatenate_string_inner`). `cr` was tracked by the builder.
    pub(crate) fn from_buf_cr(bytes: StringBuf, encoding: Encoding, cr: CodeRange) -> Self {
        RStringInner::from(bytes, encoding, cr)
    }

    /// O(N): build a string with the given encoding and pre-classify
    /// `cr` via `Encoding::classify`. Useful for source-byte
    /// literals (`"\xFF"`) and other long-lived inputs where the
    /// classification will outlive many clones.
    #[inline]
    pub fn from_encoding_scanned(slice: &[u8], encoding: Encoding) -> Self {
        RStringInner::from(
            SmallVec::from_slice(slice),
            encoding,
            encoding.classify(slice),
        )
    }

    /// O(1): build a string whose bytes the caller guarantees are
    /// all 7-bit ASCII (< 0x80), recording `cr = SevenBit` directly
    /// and skipping the classification scan. The caller is
    /// responsible for the invariant — in debug builds this is
    /// checked. Used by byte-level fast paths (charset ops, case
    /// mapping, etc.) whose output is provably ASCII whenever every
    /// input was.
    ///
    /// The encoding must be ASCII-compatible, except for no bytes at
    /// all: an empty string is `SevenBit` in every encoding
    /// ([`Encoding::classify`]), so an empty UTF-16 receiver takes the
    /// same byte paths and hands its empty result here (#2802).
    pub fn from_ascii_bytes(bytes: SmallVec<[u8; STRING_INLINE_CAP]>, encoding: Encoding) -> Self {
        debug_assert!(
            bytes.is_ascii(),
            "from_ascii_bytes: caller passed a byte >= 0x80"
        );
        debug_assert!(
            bytes.is_empty() || encoding.is_ascii_compatible(),
            "from_ascii_bytes: encoding must be ASCII-compatible"
        );
        RStringInner::from(bytes, encoding, CodeRange::SevenBit)
    }

    /// Build a substring of `parent` covering the byte range
    /// `start..end`, inheriting the parent's encoding and propagating
    /// the cached code range when the parent's classification implies
    /// the child's. Avoids the O(N) re-classification that
    /// `String#match` and friends would otherwise pay on every
    /// byteslice of an already-classified haystack.
    pub fn from_substring(parent: &RStringInner, start: usize, end: usize) -> Self {
        RStringInner::from(
            SmallVec::from_slice(&parent.as_bytes()[start..end]),
            parent.encoding(),
            Self::propagated_cr(parent, start, end),
        )
    }

    /// Owned, with the byte buffer spilled to the heap (so its address
    /// is stable and shareable).
    ///
    /// The bytes, encoding tag and code range of a literal template the
    /// JIT may instantiate inline: owned content the copy can hold in
    /// its own inline buffer, so there is no heap buffer to clone and
    /// nothing for [`share_string_buffer`] to convert.
    ///
    /// The encoding goes out whole: the JIT writes both its
    /// discriminant and its [`Encoding::payload`], so a variant
    /// carrying an index reproduces exactly (#1562).
    ///
    pub(crate) fn inline_copyable(&self) -> Option<(Vec<u8>, Encoding, u8)> {
        if self.content.is_shared() || self.owned_spilled() {
            return None;
        }
        Some((
            self.content.as_slice().to_vec(),
            self.ty,
            self.cr.get() as u8,
        ))
    }

    /// The owned buffer's capacity (not for a shared view).
    pub(crate) fn owned_capacity(&self) -> usize {
        debug_assert!(!self.content.is_shared());
        // SAFETY: tag-discriminated; `owned` is the live variant.
        unsafe { self.content.owned.capacity() }
    }

    /// The bytes of the buffer the String owns: none for an inline one, nor
    /// for a view, whose buffer is its root's.
    pub(super) fn memsize(&self) -> usize {
        if self.owned_spilled() {
            self.owned_capacity()
        } else {
            0
        }
    }

    pub(crate) fn owned_spilled(&self) -> bool {
        // SAFETY: tag-discriminated; `owned` is the live variant.
        !self.content.is_shared() && unsafe { self.content.owned.spilled() }
    }

    /// Determine the child code range for a `start..end` byte-range
    /// view of `parent`. Returns `Unknown` when the parent's state
    /// doesn't imply the child's (e.g. UTF-8 + Valid where the cut
    /// could land in the middle of a multi-byte sequence, or
    /// encodings without a native decoder).
    fn propagated_cr(parent: &RStringInner, start: usize, end: usize) -> CodeRange {
        // Empty slice: trivially SevenBit (matches `classify` for
        // every encoding).
        if start == end {
            return CodeRange::SevenBit;
        }
        match parent.code_range() {
            // SevenBit: every byte is < 0x80, so any byte-range view
            // is still SevenBit, regardless of encoding or character
            // boundaries.
            CodeRange::SevenBit => CodeRange::SevenBit,
            CodeRange::Valid => match parent.encoding() {
                // Single-byte encodings: every byte position is a
                // character boundary, so the range is well-formed —
                // but Valid means "well-formed *and* has a high byte",
                // and the parent's high byte need not be in this
                // range. `"\xff abc"[1..]` is SevenBit.
                // BINARY: `classify` on demand is the very same
                // high-byte scan, so a view of a Valid BINARY parent
                // is left Unknown and classified only if something
                // asks (`byteslice` results are mostly re-tagged with
                // `force_encoding` or consumed as bytes, and never
                // ask).
                Encoding::Ascii8 => CodeRange::Unknown,
                Encoding::Iso8859(_) | Encoding::Other(_) | Encoding::NamedByte(_) => {
                    Self::valid_or_seven_bit(parent.encoding(), &parent.as_bytes()[start..end])
                }
                // UTF-8: the cut points must land on character
                // boundaries (a non-continuation byte or one-past-the-
                // end). When both endpoints align, the byte sequence
                // between them is still valid UTF-8 — and, as above,
                // SevenBit when it holds no high byte, which is what
                // `ascii_only?` and every compatibility decision read.
                Encoding::Utf8(_) => {
                    if Self::is_utf8_char_boundary(parent, start)
                        && Self::is_utf8_char_boundary(parent, end)
                    {
                        Self::valid_or_seven_bit(parent.encoding(), &parent.as_bytes()[start..end])
                    } else {
                        CodeRange::Unknown
                    }
                }
                // UTF-16/UTF-32: code-unit width is fixed at 2/4
                // bytes. A byte slice that starts and ends on a code-
                // unit boundary is still well-formed under the same
                // "byte count parity" rule that `classify` uses.
                Encoding::Utf16Le | Encoding::Utf16Be => {
                    if start % 2 == 0 && end % 2 == 0 {
                        CodeRange::Valid
                    } else {
                        CodeRange::Unknown
                    }
                }
                Encoding::Utf32Le | Encoding::Utf32Be => {
                    if start % 4 == 0 && end % 4 == 0 {
                        CodeRange::Valid
                    } else {
                        CodeRange::Unknown
                    }
                }
                // No native multibyte decoder; defer to lazy
                // re-classify on first use. ISO-2022-JP joins this
                // bucket because the cut points might land inside
                // an ESC sequence — a sub-range that's syntactically
                // separate from the parent's escape state and would
                // need re-decoding to classify.
                Encoding::UsAscii
                | Encoding::EucJp(_)
                | Encoding::Sjis(_)
                | Encoding::Iso2022Jp => CodeRange::Unknown,
            },
            // Broken parents are never safe to propagate — a sub-
            // range could be Valid (if the broken bytes are outside
            // it) or still Broken.
            CodeRange::Broken | CodeRange::Unknown => CodeRange::Unknown,
        }
    }

    /// The code range of a *well-formed* byte range under `enc`:
    /// SevenBit when the encoding is ASCII-compatible and no byte is
    /// `>= 0x80`, Valid otherwise. Non-ASCII-compatible encodings are
    /// never SevenBit, as in [`Encoding::classify`].
    fn valid_or_seven_bit(enc: Encoding, bytes: &[u8]) -> CodeRange {
        if enc.is_ascii_compatible() && bytes.is_ascii() {
            CodeRange::SevenBit
        } else {
            CodeRange::Valid
        }
    }

    /// Whether byte index `i` is a UTF-8 character boundary. `0` and
    /// `content.len()` are always boundaries; otherwise the byte at
    /// `i` must not be a continuation byte (top two bits != `10`).
    fn is_utf8_char_boundary(parent: &RStringInner, i: usize) -> bool {
        i == 0 || i == parent.len() || (parent.as_bytes()[i] & 0xC0) != 0x80
    }

    /// O(N): build a string from arbitrary bytes with auto-detected
    /// encoding (UTF-8 if valid, else ASCII-8BIT) and pre-classified
    /// `cr`. Always scans — encoding detection requires walking the
    /// bytes, so we fold the SevenBit/Valid classification into the
    /// same pass.
    pub fn from_vec_scanned(vec: Vec<u8>) -> Self {
        let (enc, cr) = Self::detect_utf8_or_binary(&vec);
        RStringInner::from(SmallVec::from_vec(vec), enc, cr)
    }

    /// `from_vec_scanned` from borrowed bytes: one copy, straight into
    /// the inline buffer when they fit, with no intermediate `Vec` (the
    /// extension ABI's `str_new` builds every String a native method
    /// returns this way).
    pub fn from_slice_scanned(slice: &[u8]) -> Self {
        let (enc, cr) = Self::detect_utf8_or_binary(slice);
        RStringInner::from(SmallVec::from_slice(slice), enc, cr)
    }

    fn detect_utf8_or_binary(bytes: &[u8]) -> (Encoding, CodeRange) {
        if bytes.is_ascii() {
            (Encoding::UTF8, CodeRange::SevenBit)
        } else if std::str::from_utf8(bytes).is_ok() {
            (Encoding::UTF8, CodeRange::Valid)
        } else {
            // Ascii8 — every byte is "valid" under the binary tag.
            (Encoding::Ascii8, CodeRange::Valid)
        }
    }

    pub fn as_bytes(&self) -> &[u8] {
        self.content.as_slice()
    }

    /// Make the buffer C-string compatible without changing the visible
    /// Ruby content: ensure capacity ≥ `len + 1` and write a NUL byte at
    /// `content[len]` (in spare capacity, *not* part of `as_bytes`).
    /// Returns a raw pointer to the start of the buffer.
    ///
    /// Used by the Fiddle / FFI bridge so a Ruby String passed where
    /// C expects `char*` / `void*` can be:
    ///   * read by `strlen`-style C code (the trailing NUL stops the scan
    ///     at `len`), and
    ///   * written into by `memcpy`-style C code (writes within the first
    ///     `len` bytes are visible to subsequent Ruby reads of the same
    ///     String, because we expose the actual backing buffer instead of
    ///     a copy).
    ///
    /// SAFETY: The pointer is valid until the next mutation of `self`
    /// (which may reallocate). `as_bytes`, `len`, `hash`, and equality
    /// of `self` are unchanged — the NUL lives in spare capacity.
    pub fn nul_terminated_buf_ptr(&mut self) -> *mut u8 {
        // C callees may write through the returned pointer, so a shared
        // string must be detached from its root first (copy-on-write).
        let buf = self.owned_mut();
        let len = buf.len();
        if buf.capacity() <= len {
            buf.reserve(1);
        }
        // SAFETY: capacity > len after the reserve above, so the byte at
        // offset `len` is owned spare capacity that we can write to.
        unsafe { buf.as_mut_ptr().add(len).write(0) };
        buf.as_mut_ptr()
    }

    pub fn set_byte(&mut self, index: usize, byte: u8) {
        self.owned_mut()[index] = byte;
        // Phase 1 lets a UTF-8-tagged buffer hold invalid bytes,
        // so we no longer downgrade the encoding tag here.
        //
        // Most setbyte calls poke ASCII bytes into already-SevenBit
        // strings; we can preserve the cached classification for that
        // common case to avoid an O(N) re-classify on the next
        // `valid_encoding?` / encoding-compat check. Anything else
        // falls back to lazy re-classify.
        let new_cr = match (self.cr.get(), byte) {
            (CodeRange::SevenBit, b) if b < 0x80 => CodeRange::SevenBit,
            _ => CodeRange::Unknown,
        };
        self.cr.set(new_cr);
    }

    ///
    /// Convert `char_pos` to the true position in char of the string `self`.
    ///
    /// Return None if `i` is out of range.
    ///
    pub fn conv_char_index(&self, char_pos: i64) -> Option<usize> {
        // A forward index into valid UTF-8 only needs the prefix up to
        // it, not the whole length (#2523).
        if char_pos >= 0
            && matches!(self.ty, Encoding::Utf8(_))
            && matches!(self.code_range(), CodeRange::Valid)
        {
            return utf8_nth_char_offset(self.as_bytes(), char_pos as usize)
                .map(|_| char_pos as usize);
        }
        let len = self.char_length();
        if char_pos >= 0 {
            if char_pos <= len as i64 {
                Some(char_pos as usize)
            } else {
                None
            }
        } else {
            match len as i64 + char_pos {
                n if n < 0 => None,
                n => Some(n as usize),
            }
        }
    }

    ///
    /// Convert `char_pos` to the true position in char of the string `self`.
    ///
    /// Return None if `i` is negative.
    ///
    pub fn conv_char_index2(&self, char_pos: i64) -> Option<usize> {
        let len = self.char_length();
        if char_pos >= 0 {
            Some(char_pos as usize)
        } else {
            match len as i64 + char_pos {
                n if n < 0 => None,
                n => Some(n as usize),
            }
        }
    }

    pub fn byte_to_char_index(&self, byte_pos: usize) -> Result<usize> {
        for (i, (pos, _)) in self.check_utf8()?.char_indices().enumerate() {
            match pos {
                pos if pos == byte_pos => {
                    return Ok(i);
                }
                pos if pos > byte_pos => {
                    return Err(MonorubyErr::runtimeerr(format!(
                        "invalid byte position: {byte_pos}"
                    )));
                }
                _ => {}
            }
        }
        Err(MonorubyErr::runtimeerr(format!(
            "invalid byte position: {byte_pos}"
        )))
    }

    /// The byte range of `len` characters from character `char_pos`
    /// (negative counts from the end), or `None` when `char_pos` is out
    /// of bounds: `conv_char_index` and `get_range` in one, which for a
    /// forward index into valid UTF-8 walks the prefix once (#2523).
    pub fn char_substr_range(&self, char_pos: i64, len: usize) -> Option<std::ops::Range<usize>> {
        if char_pos >= 0
            && matches!(self.ty, Encoding::Utf8(_))
            && matches!(self.code_range(), CodeRange::Valid)
        {
            let bytes = self.as_bytes();
            let start = utf8_nth_char_offset(bytes, char_pos as usize)?;
            let end = utf8_nth_char_offset(&bytes[start..], len).map_or(bytes.len(), |e| start + e);
            return Some(start..end);
        }
        let index = self.conv_char_index(char_pos)?;
        Some(self.get_range(index, len))
    }

    pub fn get_range(&self, index: usize, len: usize) -> std::ops::Range<usize> {
        // Valid UTF-8 (not ASCII-only): a character starts at every
        // byte that is not a continuation byte, so both ends come from
        // counting those, a chunk at a time (`utf8_nth_char_offset`),
        // instead of decoding every character up to them (#2523).
        if matches!(self.ty, Encoding::Utf8(_)) && matches!(self.code_range(), CodeRange::Valid) {
            let bytes = self.as_bytes();
            // Past the end: `index` equal to the character count is the
            // append point (empty range at the end); beyond it, nothing.
            let Some(start) = utf8_nth_char_offset(bytes, index) else {
                return 0..0;
            };
            let end = utf8_nth_char_offset(&bytes[start..], len).map_or(bytes.len(), |e| start + e);
            return start..end;
        }
        // Walk the encoding-aware char iterator, accumulating the
        // byte offsets of chars `index` through `index+len`. Falls
        // back to byte indexing for fixed-1-byte encodings (which
        // is what `iter_char_bytes` would do anyway, but we
        // shortcut it for performance).
        let unit = match self.ty {
            // Emacs-Mule is a `NamedByte` encoding but not a byte-wide
            // one: it has a validator and a multibyte shape, so it has
            // to walk the iterator like EUC-JP does. Without this,
            // `s[1]` handed back the lead byte alone while `s.chars[1]`
            // gave the whole character.
            // Emacs-Mule and the CJK double-byte sets, likewise: a
            // `NamedByte` encoding with a walk is not byte-wide, and
            // indexing it by bytes handed back a lead byte alone where
            // `#chars` gave the whole character (#1473).
            Encoding::NamedByte(_) if mbc_walker(self.ty).is_some() => None,
            Encoding::Ascii8
            | Encoding::UsAscii
            | Encoding::Iso8859(_)
            | Encoding::Other(_)
            | Encoding::NamedByte(_) => Some(1),
            // UTF-16 is not fixed-width: a surrogate pair is one
            // character of two units, which `char_length` counts once,
            // so the offsets have to come from the same walk (#1986).
            Encoding::Utf16Le | Encoding::Utf16Be => None,
            Encoding::Utf32Le | Encoding::Utf32Be => Some(4),
            // ISO-2022-JP still iterates byte-wise (stateful decode
            // deferred), so the fixed-1-byte shortcut matches its
            // iterator.
            Encoding::Iso2022Jp => Some(1),
            // ASCII-only UTF-8: every character is a single byte, so
            // char index == byte index — take the O(1) offset path
            // instead of walking the scalar iterator. (Must precede the
            // generic UTF-8 arm below.)
            Encoding::Utf8(_) if matches!(self.code_range(), CodeRange::SevenBit) => Some(1),
            // EUC-JP / Shift_JIS are variable-width: walk the
            // (now encoding-aware) char iterator so `String#[]` /
            // `#slice` index by characters, not bytes.
            Encoding::EucJp(_) | Encoding::Sjis(_) | Encoding::Utf8(_) => None,
        };
        if let Some(u) = unit {
            let total = self.len();
            let start_byte = (index * u).min(total);
            let end_byte = ((index + len) * u).min(total);
            return start_byte..end_byte;
        }
        // UTF-8 path: walk per scalar (or per broken byte) so
        // `String#[char_index]` indexes by *characters*, not bytes.
        let mut start_byte: Option<usize> = None;
        let mut end_byte = self.len();
        let mut byte_pos = 0usize;
        for (i, c) in self.iter_char_bytes().enumerate() {
            if i == index {
                start_byte = Some(byte_pos);
                if len == 0 {
                    end_byte = byte_pos;
                    break;
                }
            }
            byte_pos += c.len();
            if start_byte.is_some() && i + 1 == index + len {
                end_byte = byte_pos;
                break;
            }
        }
        match start_byte {
            // `index` past the end but exactly equal to char count
            // is the "append point" — empty range at end.
            None if index == self.char_length() => self.len()..self.len(),
            None => 0..0,
            Some(s) => s..end_byte,
        }
    }

    /// Build the independent result of String#+ in its final storage.
    /// With no suffix a clone can retain a shared view until the first write.
    #[inline(always)]
    pub(crate) fn concat(&self, other: &Self, store: &Store) -> Result<Self> {
        if other.is_empty() {
            return Ok(self.clone());
        }
        let (enc, cr) = self.append_encoding(other, store)?;
        let left = self.as_bytes();
        let right = other.as_bytes();
        let len = left.len() + right.len();
        if len > STRING_INLINE_CAP {
            // A spilled Vec is adopted as-is, bypassing SmallVec::try_grow.
            let mut bytes = Vec::with_capacity(len);
            bytes.extend_from_slice(left);
            bytes.extend_from_slice(right);
            return Ok(Self::from_vec_cr(bytes, enc, cr));
        }
        let mut bytes = StringBuf::new();
        // SAFETY: the sum of two slice lengths fits usize. Both copies
        // fit in the fresh inline buffer and initialize exactly len bytes.
        unsafe {
            let dst = bytes.as_mut_ptr();
            std::ptr::copy_nonoverlapping(left.as_ptr(), dst, left.len());
            std::ptr::copy_nonoverlapping(right.as_ptr(), dst.add(left.len()), right.len());
            bytes.set_len(len);
        }
        Ok(Self::from_buf_cr(bytes, enc, cr))
    }

    /// Append in place, checking compatibility before mutating the buffer.
    pub fn extend(&mut self, other: &Self, store: &Store) -> Result<()> {
        if other.is_empty() {
            return Ok(());
        }
        let (result_enc, new_cr) = self.append_encoding(other, store)?;
        buf_append(self.owned_mut_for_append(other.len()), other.as_bytes());
        self.ty = result_enc;
        self.cr.set(new_cr);
        Ok(())
    }

    /// Compute the encoding and code range for a nonempty suffix.
    #[inline(always)]
    fn append_encoding(&self, other: &Self, store: &Store) -> Result<(Encoding, CodeRange)> {
        let result_enc = self
            .compatible_encoding(other)
            .ok_or_else(|| MonorubyErr::incompatible_encoding(store, self.ty, other.ty))?;
        // Snapshot (possibly cached) classifications BEFORE extending the
        // buffer and fold them into a combined cr in O(1). Previously every
        // append wiped self.cr to Unknown, which forced the *next*
        // extend's compatible_encoding() call to re-classify the
        // entire growing buffer -- turning N appends from O(N) into O(N²).
        // (See String#<< micro-bench: a 100k-iter `s << "abcde"` loop took
        // ~5.7s before this change vs 5.6ms in CRuby.)
        // Classify the (short, new) piece rather than reading its raw
        // `cr`: on the common equal-encoding path `compatible_encoding`
        // never touched it, and folding an Unknown piece would degrade
        // `self.cr` to Unknown — forcing a later full re-scan of the
        // whole accumulated buffer (or an O(len) `size` on it). The
        // piece scan is amortized O(total appended bytes), and its
        // result is cached in the piece itself.
        // An empty receiver is 7-bit whatever its cache says.
        let self_cr = if self.is_empty() {
            CodeRange::SevenBit
        } else {
            self.cr.get()
        };
        let new_cr = match (self_cr, other.code_range()) {
            (CodeRange::SevenBit, CodeRange::SevenBit) => CodeRange::SevenBit,
            (CodeRange::SevenBit | CodeRange::Valid, CodeRange::SevenBit | CodeRange::Valid) => {
                // compatible_encoding already verified the encodings are
                // compatible (equal, or the non-winning side is 7-bit),
                // so two well-formed pieces concatenate to a well-formed
                // whole. (Multi-byte boundaries can only collide at the
                // junction if one side was already Broken.)
                CodeRange::Valid
            }
            // The accumulated side is Broken/never-computed, or the
            // piece is Broken -- fall back to lazy re-classify.
            _ => CodeRange::Unknown,
        };
        Ok((result_enc, new_cr))
    }

    pub fn extend_from_slice_checked(&mut self, slice: &[u8]) -> Result<()> {
        if self.ty.is_utf8_compatible() && std::str::from_utf8(slice).is_err() {
            return Err(MonorubyErr::runtimeerr(format!(
                "invalid byte sequence: {:?}",
                slice
            )));
        }
        // We just verified `slice` validates under self.ty when
        // utf8-compatible, so its cr is at worst Valid; if every byte is
        // < 0x80 it's still SevenBit. Combine with self.cr in O(1) so
        // repeated callers (e.g. String#<< with single-char Integer args
        // or per-codepoint encode loops) don't degenerate to O(N²) when
        // self.code_range() is later queried.
        let slice_cr = if slice.is_ascii() {
            CodeRange::SevenBit
        } else if self.ty.is_utf8_compatible() {
            CodeRange::Valid
        } else {
            CodeRange::Unknown
        };
        let new_cr = match (self.cr.get(), slice_cr) {
            (CodeRange::SevenBit, CodeRange::SevenBit) => CodeRange::SevenBit,
            (CodeRange::SevenBit | CodeRange::Valid, CodeRange::SevenBit | CodeRange::Valid) => {
                CodeRange::Valid
            }
            _ => CodeRange::Unknown,
        };
        buf_append(self.owned_mut_for_append(slice.len()), slice);
        self.cr.set(new_cr);
        Ok(())
    }

    /// Append raw bytes without any encoding validation. Used by
    /// `String#append_as_bytes` where deliberately producing
    /// "broken" sequences in the receiver's encoding is permitted.
    pub fn extend_from_slice_no_validate(&mut self, slice: &[u8]) {
        buf_append(self.owned_mut_for_append(slice.len()), slice);
        self.cr.set(CodeRange::Unknown);
    }

    /// Append raw bytes without validation, merging the cached code range
    /// in O(`slice`): the slice is classified standalone under the
    /// receiver's encoding and combined with the cached cr, so hot append
    /// loops (e.g. `Array#pack` with `buffer:`) stay linear and a later
    /// `code_range()` query doesn't rescan the whole string. Unlike
    /// `extend_from_slice_checked`, bytes invalid in the receiver's
    /// encoding are permitted — the cr just degrades to Unknown (a later
    /// query classifies to Broken), matching pack's semantics of writing
    /// arbitrary binary into a text-tagged buffer.
    pub fn extend_from_slice_merge_cr(&mut self, slice: &[u8]) {
        if slice.is_empty() {
            return;
        }
        let slice_cr = if self.ty.is_ascii_compatible() && slice.is_ascii() {
            CodeRange::SevenBit
        } else {
            self.ty.classify(slice)
        };
        // Both sides classifying SevenBit/Valid standalone makes the
        // concatenation Valid: a SevenBit/Valid receiver ends on a
        // complete character, and the appended part is a well-formed
        // sequence from its first byte. Anything else (either side
        // Broken/Unknown) is left Unknown for lazy reclassification.
        let new_cr = match (self.cr.get(), slice_cr) {
            (CodeRange::SevenBit, CodeRange::SevenBit) => CodeRange::SevenBit,
            (CodeRange::SevenBit | CodeRange::Valid, CodeRange::SevenBit | CodeRange::Valid) => {
                CodeRange::Valid
            }
            _ => CodeRange::Unknown,
        };
        buf_append(self.owned_mut_for_append(slice.len()), slice);
        self.cr.set(new_cr);
    }

    pub fn repeat(&self, len: usize) -> RStringInner {
        // Repetition of a classified buffer trivially preserves cr:
        // SevenBit/Valid stay so under concatenation of identical
        // valid runs, and Broken stays Broken. The empty case
        // (`len == 0`) collapses to SevenBit, matching `classify(b"")`.
        // Broken does not: two odd UTF-16 halves make an even whole
        // (`("a\x00b".force_encoding("UTF-16LE") * 2).valid_encoding?`
        // is true), so that one is classified afresh.
        let cr = match (len, self.cr.get()) {
            (0, _) => CodeRange::SevenBit,
            (_, CodeRange::Broken) => CodeRange::Unknown,
            (_, cr) => cr,
        };
        RStringInner::from(SmallVec::from_vec(self.as_bytes().repeat(len)), self.ty, cr)
    }

    /// Apply a set of non-overlapping replacements to the haystack
    /// `bytes` (in encoding `given_enc`; `given_7bit` says it is
    /// ASCII-only) in a single forward pass, producing a fresh
    /// `RStringInner`. `replacements` must be sorted by start position
    /// and non-overlapping — `gsub`/`sub` collect them that way.
    ///
    /// This is O(`given` + Σ replacement) instead of the
    /// O(`given` · matches) you get from applying each replacement with
    /// an individual buffer-shifting `bytesplice_with` (which `copy_within`s
    /// the tail every time — quadratic in the match count). The pieces
    /// are appended to an [`EncBuf`], so the result's encoding is what
    /// CRuby's `str_gsub` settles piece by piece, and a piece that
    /// cannot be appended is `Encoding::CompatibilityError`. The
    /// result's code range is lazy.
    pub fn splice_all(
        store: &Store,
        bytes: &[u8],
        given_enc: Encoding,
        given_7bit: bool,
        replacements: &[(std::ops::Range<usize>, RStringInner)],
    ) -> Result<RStringInner> {
        // Final length is non-negative (ranges are within `given` and
        // non-overlapping), but the running sum can dip, so compute in
        // signed space.
        let cap = (bytes.len() as i64
            + replacements
                .iter()
                .map(|(r, rep)| rep.len() as i64 - (r.end - r.start) as i64)
                .sum::<i64>())
        .max(0) as usize;
        let mut buf = EncBuf::with_capacity(given_enc, cap);
        let mut last = 0usize;
        for (r, rep) in replacements {
            buf.append_stretch(store, &bytes[last..r.start], given_enc, given_7bit)?;
            buf.append_inner(store, rep)?;
            last = r.end;
        }
        buf.append_stretch(store, &bytes[last..], given_enc, given_7bit)?;
        Ok(buf.finish())
    }

    /// `String#sub`'s splice (`rb_str_sub_bang`): `bytes[range]` of the
    /// receiver (encoding `given_enc`, `given_7bit` when it is known to
    /// be ASCII-only) replaced by `rep`, as one operation rather than
    /// the piece-by-piece append of [`Self::splice_all`].
    ///
    /// The result's encoding is `rb_enc_compatible(str, repl)` — the
    /// receiver's for an empty or 7-bit replacement, the replacement's
    /// over a 7-bit receiver, never a merge of two non-ASCII contents
    /// or of an ASCII-incompatible side with anything. Where there is
    /// none, CRuby still splices when the bytes before and after the
    /// match are 7-bit (an ASCII-incompatible receiver never is), and
    /// the result is tagged with the *replacement's* encoding:
    /// `"x-".sub(/-/, "a".encode("UTF-16LE"))` is the three bytes
    /// `x a NUL` as UTF-16LE. Otherwise `Encoding::CompatibilityError`,
    /// the receiver named first.
    ///
    /// The code range is left lazy: CRuby stamps such a mixed-width
    /// result with the replacement's cached code range, which is what
    /// makes its `valid_encoding?` answer true, but that is a cached
    /// value that no scan of the bytes agrees with, and a wide string
    /// tagged valid with a stray byte is nothing the character walks
    /// here can be trusted on.
    pub fn sub_splice(
        store: &Store,
        bytes: &[u8],
        given_enc: Encoding,
        given_7bit: bool,
        range: std::ops::Range<usize>,
        rep: &RStringInner,
    ) -> Result<RStringInner> {
        let rep_enc = rep.encoding();
        let seven = |s: &[u8]| given_enc.is_ascii_compatible() && (given_7bit || s.is_ascii());
        let enc = if rep_enc == given_enc || rep.is_empty() {
            given_enc
        } else if bytes.is_empty() {
            if given_enc.is_ascii_compatible() && rep.is_ascii_only() {
                given_enc
            } else {
                rep_enc
            }
        } else if given_enc.is_ascii_compatible()
            && rep_enc.is_ascii_compatible()
            && rep.is_ascii_only()
        {
            given_enc
        } else if given_enc.is_ascii_compatible() && rep_enc.is_ascii_compatible() && seven(bytes) {
            rep_enc
        } else if seven(&bytes[..range.start]) && seven(&bytes[range.end..]) {
            rep_enc
        } else {
            return Err(MonorubyErr::incompatible_encoding(
                store, given_enc, rep_enc,
            ));
        };
        let mut buf: StringBuf =
            SmallVec::with_capacity(bytes.len() - (range.end - range.start) + rep.len());
        buf.extend_from_slice(&bytes[..range.start]);
        buf.extend_from_slice(rep.as_bytes());
        buf.extend_from_slice(&bytes[range.end..]);
        Ok(RStringInner::from(buf, enc, CodeRange::Unknown))
    }

    /// Mutate `self.content` in place: replace bytes `start..end` with
    /// `replacement`. Encoding tag and `cr` are *not* touched — the
    /// caller is responsible for re-classifying or otherwise updating
    /// them. The shared low-level shuffling used by `bytesplice_with`.
    fn splice_bytes(&mut self, start: usize, end: usize, replacement: &[u8]) {
        let buf = self.owned_mut();
        debug_assert!(start <= end);
        debug_assert!(end <= buf.len());
        let len = end - start;
        let new_len = buf.len() - len + replacement.len();
        if replacement.len() > len {
            // Need to grow: extend first, then shift the tail right.
            let extra = replacement.len() - len;
            buf.resize(new_len, 0);
            buf.copy_within(end..new_len - extra, end + extra);
        } else if replacement.len() < len {
            // Shrink: shift the tail left, then truncate.
            let shrink = len - replacement.len();
            let old_len = buf.len();
            buf.copy_within(end..old_len, end - shrink);
            buf.truncate(new_len);
        }
        buf[start..start + replacement.len()].copy_from_slice(replacement);
    }

    /// Replace byte range `start..start+len` with the bytes of
    /// `replacement`, taking the replacement's encoding and cached
    /// code range into account. Returns
    /// `Encoding::CompatibilityError` (rather than ignoring the
    /// mismatch the way `bytesplice(&[u8])` does) when the receiver
    /// and `replacement` carry incompatible encodings.
    ///
    /// The cached `code_range()` of `replacement` lets us short-cut
    /// the post-mutation classification: when both sides are
    /// SevenBit/Valid and the splice falls on UTF-8 character
    /// boundaries we set the result cr in O(1) without re-walking
    /// the whole buffer. A broken result keeps the encoding
    /// `compatible_encoding` negotiated, as CRuby's does, and is simply
    /// classified Broken.
    pub fn bytesplice_with(
        &mut self,
        start: usize,
        len: usize,
        replacement: &RStringInner,
        store: &Store,
    ) -> Result<()> {
        let result_enc = self
            .compatible_encoding(replacement)
            .ok_or_else(|| MonorubyErr::incompatible_encoding(store, self.ty, replacement.ty))?;

        let end = start + len;
        let prev_cr = self.cr.get();
        let prev_ty = self.ty;
        let repl_cr = replacement.code_range();
        let repl_bytes = replacement.as_bytes();

        // Test BEFORE we mutate: if the receiver is valid UTF-8 and
        // both splice endpoints fall on character boundaries, the
        // prefix-free property of UTF-8 lets the receiver-side stay
        // valid as long as the replacement is itself valid (which
        // its cached cr tells us in O(1)).
        let utf8_boundaries_ok = matches!(prev_ty, Encoding::Utf8(_))
            && matches!(prev_cr, CodeRange::Valid | CodeRange::SevenBit)
            && is_utf8_char_boundary(self.as_bytes(), start)
            && is_utf8_char_boundary(self.as_bytes(), end);

        // Whether the bytes about to go held a non-ASCII character: if
        // they did, it may have been the receiver's last one.
        let removes_non_ascii = !self.as_bytes()[start..end].is_ascii();

        self.splice_bytes(start, end, repl_bytes);
        self.ty = result_enc;

        // Fast path 1: SevenBit + ASCII-compatible encoding +
        // ASCII-only replacement (its cr already says SevenBit).
        if matches!(prev_cr, CodeRange::SevenBit)
            && matches!(repl_cr, CodeRange::SevenBit)
            && result_enc.is_ascii_compatible()
        {
            self.cr.set(CodeRange::SevenBit);
            return Ok(());
        }
        // Fast path 2: receiver and replacement are both well-formed
        // UTF-8 (or pure ASCII) and the splice respects character
        // boundaries — the result is well-formed UTF-8 too.
        if utf8_boundaries_ok && matches!(repl_cr, CodeRange::SevenBit | CodeRange::Valid) {
            // Well-formed, but 7-bit or not is only known when a
            // non-ASCII character surely remains: one the replacement
            // brings, or one the splice did not touch. Otherwise the
            // range is left to be scanned when it is asked for, as
            // `rb_str_update_0` leaves it (`"aéa"[1] = "e"` is
            // `ascii_only?`).
            let known_valid = matches!(repl_cr, CodeRange::Valid)
                || (matches!(prev_cr, CodeRange::Valid) && !removes_non_ascii);
            self.cr.set(if known_valid {
                CodeRange::Valid
            } else {
                CodeRange::Unknown
            });
            return Ok(());
        }
        // Slow path: re-classify the whole buffer. Caching the
        // result keeps a chain of in-place splices O(N) rather than
        // O(N²).
        // The encoding is whatever `compatible_encoding` negotiated, and a
        // broken result does not change it: CRuby leaves the string under
        // its own tag and lets `valid_encoding?` report false. Splicing
        // ASCII into an already-broken UTF-8 string keeps it UTF-8 there,
        // where re-tagging it ASCII-8BIT would also claim it valid.
        self.cr.set(self.ty.classify(self.as_bytes()));
        Ok(())
    }

    /// Build an empty `RStringInner` tagged with the given encoding
    /// and pre-allocated for `cap` bytes. Empty content is always
    /// SevenBit (the empty byte sequence is trivially ASCII), so
    /// callers can append into the result without paying for an
    /// initial classification.
    pub fn with_encoding_capacity(encoding: Encoding, cap: usize) -> Self {
        RStringInner::from(SmallVec::with_capacity(cap), encoding, CodeRange::SevenBit)
    }

    pub fn first_code(&self) -> Result<u32> {
        if self.len() == 0 {
            return Err(MonorubyErr::argumenterr("empty string"));
        }
        // An ASCII first byte is the character in every encoding whose
        // characters these three walk a byte at a time or as UTF-8.
        let b = self.as_bytes()[0];
        if b < 0x80
            && matches!(
                self.ty,
                Encoding::Utf8(_) | Encoding::UsAscii | Encoding::Ascii8
            )
        {
            return Ok(b as u32);
        }
        // CRuby's `rb_enc_codepoint_len` looks at the *first* character
        // only: `"a\xff"` still ords to 97, while a receiver whose
        // first character is broken for its declared encoding raises —
        // including `"©"` bytes tagged US-ASCII, which are perfectly
        // good UTF-8 and still not US-ASCII.
        self.codepoint_at(0).ok_or_else(|| {
            MonorubyErr::argumenterr(format!("invalid byte sequence in {}", self.ty.name()))
        })
    }

    /// The code point of the character at byte `pos` ([`enc_codepoint`]),
    /// or `None` when no character of the receiver's encoding starts
    /// there.
    pub fn codepoint_at(&self, pos: usize) -> Option<u32> {
        let bytes = self.as_bytes();
        match precise_mbclen(self.ty, bytes, pos) {
            PreciseLen::Char(n) => enc_codepoint(self.ty, &bytes[pos..pos + n]),
            _ => None,
        }
    }

    /// Append the bytes of one character of the receiver's encoding
    /// (what [`enc_mbcput`] answered), keeping the cached code range the
    /// way `rb_str_concat` does: a 7-bit receiver becomes valid when
    /// the character is not ASCII, a valid one stays valid, and a
    /// broken one is re-scanned on demand.
    pub fn push_char_bytes(&mut self, bytes: &[u8]) {
        let cr = match self.cr.get() {
            CodeRange::SevenBit if bytes.is_ascii() => CodeRange::SevenBit,
            CodeRange::SevenBit | CodeRange::Valid => CodeRange::Valid,
            _ => CodeRange::Unknown,
        };
        buf_append(self.owned_mut_for_append(bytes.len()), bytes);
        self.cr.set(cr);
    }
}

/// Whether a String made of `len` bytes of `parent` (a substring, or a
/// copy of the whole) is a view of `parent`'s buffer rather than a copy
/// of the bytes.
///
/// Share only when the copy would have to heap-allocate anyway (an
/// inline copy is at most STRING_INLINE_CAP bytes and cheaper than a
/// root allocation + GC edge). An fstring is never turned into a view
/// (see `RStringInner::fstring_from_bytes`): one whose buffer has no spare
/// byte, and so cannot serve as its own root, is copied from instead.
#[inline]
fn shares_buffer(parent: Value, len: usize) -> bool {
    let inner = parent.as_rstring_inner();
    len > STRING_INLINE_CAP
        && (inner.is_shared()
            || (inner.owned_spilled()
                && !(inner.owned_capacity() == inner.len() && parent.rvalue().is_fstr())))
}

///
/// Substring `start..end` (byte offsets) of the String `parent`,
/// returned as a new String `Value`.
///
/// When the slice is long enough and the parent's buffer lives on the
/// heap, the result is a zero-copy *shared* view (CRuby-style shared
/// substring): the parent's buffer is moved to a hidden frozen root
/// (or the parent itself serves as the root when it is frozen, or is
/// already a sharer), and both strings become copy-on-write views of
/// it. Otherwise this is an ordinary O(len) copy.
///
pub(crate) fn string_substring(mut parent: Value, start: usize, end: usize) -> Value {
    let inner = parent.as_rstring_inner();
    debug_assert!(start <= end && end <= inner.len());
    let len = end - start;
    let ty = inner.encoding();
    let cr = RStringInner::propagated_cr(inner, start, end);
    if shares_buffer(parent, len) {
        let (root, base) = ensure_shared_root(&mut parent, false);
        // SAFETY: `base..base+parent.len()` is a live range of the
        // root's heap buffer and `start..end` is within it.
        let ptr = unsafe { base.add(start) };
        Value::string_from_inner(RStringInner::from_shared(root, ptr, len, ty, cr))
    } else {
        Value::string_from_inner(RStringInner::from(
            SmallVec::from_slice(&parent.as_rstring_inner().as_bytes()[start..end]),
            ty,
            cr,
        ))
    }
}

/// The length from which a copy of a whole *mutable* String shares its
/// buffer ([`string_copy_inner`]).
///
/// Sharing a mutable String costs a hidden root (one more cell, ~200
/// instructions with its collection) the first time, and the String pays
/// for a buffer of its own if it is written to afterwards — `snapshot =
/// buf.dup; buf << more` is ~400 instructions (50-90 ns) dearer shared
/// than copied, at any length. What sharing saves is the copy, which
/// grows with the length: ~300 instructions (15 ns) at 256 bytes, ~540
/// (50 ns) at 1 KiB, 17,000 (700 ns) at 16 KiB. From 1 KiB up the saving
/// is at least what the worst pattern loses. (CRuby copies a String that
/// fits its object slot, up to ~600 bytes, and shares a longer one.)
pub(crate) const STRING_SHARE_COPY_MIN: usize = 1024;

///
/// The content of a copy of the whole String `src`: what `dup`, `clone`,
/// `String.new(src)`, `replace` and a conversion that changes no byte
/// (`encode` to the receiver's own encoding) give the copy.
///
/// A long String shares its buffer with the copy instead of handing it a
/// copy of the bytes, as CRuby's `str_duplicate` does (#2710): `src`
/// becomes a copy-on-write view of a hidden frozen root (or serves as
/// the root itself when it is frozen), exactly as when a substring is
/// taken from it ([`string_substring`]), and the copy is another view of
/// the whole of it, with `src`'s encoding and cached code range.
/// Whichever of the two is written to first pays for its own buffer then
/// (`RStringInner::owned_mut`); a copy that is only read never does.
///
/// "Long" is anything past the inline capacity for a frozen `src`, which
/// can never be written to and, with a spare byte in its buffer, needs
/// no root either (`+CONSTANT`, `CONSTANT.dup`), and
/// [`STRING_SHARE_COPY_MIN`] for a mutable one. A shorter String, and an
/// fstring that cannot be its own root, are copied as before.
///
/// The result may hold a reference to a root: stored into a String that
/// already exists it needs the write barrier (`Value::replace_with_inner`).
///
#[inline(always)]
pub(crate) fn string_copy_inner(src: Value) -> RStringInner {
    if copy_shares_buffer(src) {
        share_whole(src)
    } else {
        // A view's clone is one more view of its root.
        src.as_rstring_inner().clone()
    }
}

/// Whether a copy of the whole String `src` is made by [`share_whole`]
/// rather than by cloning its content ([`string_copy_inner`]'s rule).
#[inline(always)]
pub(crate) fn copy_shares_buffer(src: Value) -> bool {
    let inner = src.as_rstring_inner();
    // The copies are of short Strings mostly: one that lives inline sees
    // a single test here.
    if !inner.owned_spilled() {
        return false;
    }
    let len = inner.len();
    len > STRING_INLINE_CAP
        && (len >= STRING_SHARE_COPY_MIN || src.rvalue().is_frozen())
        && !(inner.owned_capacity() == len && src.rvalue().is_fstr())
}

/// [`string_copy_inner`] of a String that shares its buffer
/// ([`copy_shares_buffer`]).
#[inline(never)]
pub(crate) fn share_whole(mut src: Value) -> RStringInner {
    let inner = src.as_rstring_inner();
    let (len, ty, cr) = (inner.len(), inner.ty, inner.cr.get());
    let (root, base) = ensure_shared_root(&mut src, false);
    RStringInner::from_shared(root, base, len, ty, cr)
}

///
/// Return a frozen String holding a stable snapshot of `receiver`'s
/// current bytes — a buffer that never changes, so callers can borrow
/// its `&str` and slice zero-copy [`string_substring`] views from it
/// while user code (e.g. a block) may concurrently mutate `receiver`.
///
/// * frozen receiver        → itself (already immutable).
/// * shared / heap-spilled  → a frozen shared root of its buffer
///   (`receiver` becomes a CoW sharer of the same root), or a frozen
///   view of that root when the root is not what the receiver is.
/// * small inline receiver  → a frozen clone (cheap; avoids promoting
///   the receiver to a sharer for a buffer that views would copy anyway).
///
/// The snapshot is the *receiver* at this moment: its bytes, its
/// encoding and its code range. A root only says who owns the buffer.
/// It keeps the encoding of the String the buffer was first taken
/// from, and a sharer re-tagged since (`byteslice` of a binary String,
/// then `force_encoding("UTF-8")`) reads the same bytes under another
/// one (#2577: `scan` matched such a receiver as BINARY).
pub(crate) fn string_snapshot(mut receiver: Value) -> Value {
    if receiver.is_frozen() {
        return receiver;
    }
    let shareable = {
        let inner = receiver.as_rstring_inner();
        inner.is_shared() || inner.owned_spilled()
    };
    if shareable {
        let (mut root, base) = ensure_shared_root(&mut receiver, false);
        let inner = receiver.as_rstring_inner();
        let (len, ty, cr) = (inner.len(), inner.encoding(), inner.cr.get());
        let root_inner = root.as_rstring_inner();
        if base == root_inner.as_ptr() && len == root_inner.len() && ty == root_inner.encoding() {
            // `MatchData#string` answers it.
            if root.rvalue().is_hidden_root() {
                root.rvalue_mut().set_hidden_root(false);
            }
            return root;
        }
        // The receiver is a sharer viewing a sub-range of the root's
        // buffer (e.g. a CoW substring handed out by a MatchData
        // accessor), or all of it under another encoding. The snapshot
        // must present exactly that window, as the receiver reads it —
        // returning the bare root would hand callers the whole original
        // buffer, in the root's encoding.
        let mut snap = Value::string_from_inner(if len > STRING_INLINE_CAP {
            RStringInner::from_shared(root, base, len, ty, cr)
        } else {
            RStringInner::from(SmallVec::from_slice(inner.as_bytes()), ty, cr)
        });
        snap.set_frozen();
        snap
    } else {
        let mut dup = Value::string_from_inner(receiver.as_rstring_inner().clone());
        dup.set_frozen();
        dup
    }
}

/// CRuby's `str_mod_check` with the snapshot of ruby/ruby#20626 (Ruby
/// Bug #22740): what a String looked like before a block or a Ruby
/// callback ran, so that afterwards a change to it is `RuntimeError:
/// "string modified"`. CRuby 4.0.9 compares the length and the buffer
/// address only, which misses a same-length edit of a String whose
/// buffer stays where it is; the snapshot also compares the encoding
/// and, when the buffer has not moved, the bytes.
///
/// The checks are CRuby's, in its order:
/// * the length changed, or the buffer moved — a String that shares
///   its buffer with the snapshot's copy moves to a buffer of its own
///   on the first write (copy-on-write), as a shared CRuby String does;
/// * the encoding changed;
/// * the bytes differ from the copy's — compared only when the copy
///   does not share the receiver's buffer.
///
/// The copy is kept inline up to 64 bytes, as CRuby keeps it; a longer
/// String's copy is `string_snapshot(recv)`, which shares the
/// receiver's buffer when it can, so an untouched long receiver costs
/// a few loads and compares. A frozen receiver cannot change and keeps
/// nothing. The holder roots the copy (`SameBuffer` / `Apart`) for as
/// long as it checks against it.
#[derive(Clone, Copy)]
pub(crate) struct StrSnapshot {
    ptr: *const u8,
    len: usize,
    enc: Encoding,
    copy: SnapCopy,
}

#[derive(Clone, Copy)]
enum SnapCopy {
    /// A frozen receiver: nothing to compare.
    Frozen,
    /// The copy shares the receiver's buffer: while the receiver has not
    /// moved, its bytes are the copy's.
    SameBuffer,
    /// The first `len` bytes of the receiver as they were.
    Inline([u8; StrSnapshot::INLINE]),
    /// The bytes of a rooted frozen copy, which stay where they are.
    Apart(*const u8),
}

impl StrSnapshot {
    const INLINE: usize = 64;

    /// The snapshot of `recv`, whose frozen copy taken just now is `copy`
    /// (the result of [`string_snapshot`]`(recv)`).
    pub(crate) fn new(recv: Value, copy: Value) -> Self {
        let inner = recv.as_rstring_inner();
        let ptr = inner.as_bytes().as_ptr();
        let copy = if recv.is_frozen() {
            SnapCopy::Frozen
        } else {
            let orig = copy.as_rstring_inner().as_bytes().as_ptr();
            if orig == ptr {
                SnapCopy::SameBuffer
            } else {
                SnapCopy::Apart(orig)
            }
        };
        Self {
            ptr,
            len: inner.len(),
            enc: inner.encoding(),
            copy,
        }
    }

    /// `str_mod_check`: `recv` is still what it was when the snapshot
    /// was taken.
    #[inline]
    pub(crate) fn check(&self, recv: Value) -> Result<()> {
        let inner = recv.as_rstring_inner();
        let bytes = inner.as_bytes();
        if bytes.len() != self.len || bytes.as_ptr() != self.ptr {
            return Err(string_modified());
        }
        let same = match &self.copy {
            SnapCopy::Frozen => return Ok(()),
            SnapCopy::SameBuffer => true,
            SnapCopy::Inline(buf) => buf[..self.len] == *bytes,
            SnapCopy::Apart(orig) => {
                // SAFETY: the holder roots the frozen copy, whose `len`
                // bytes stay at `orig` for as long as it lives.
                let orig = unsafe { std::slice::from_raw_parts(*orig, self.len) };
                orig == bytes
            }
        };
        if !same || inner.encoding() != self.enc {
            return Err(string_modified());
        }
        Ok(())
    }
}

/// CRuby's length check for a source String that Ruby code may have
/// changed while it was being read: `String#encode`'s `fallback:`
/// (`transcode_loop`) raises `RuntimeError: "string modified"` when the
/// length moved. (The buffer address CRuby also compares has no
/// counterpart here: monoruby moves a buffer on same-length edits that
/// CRuby makes in place.)
#[inline]
pub(crate) fn check_string_not_modified(recv: Value, expected_len: usize) -> Result<()> {
    if recv.as_rstring_inner().len() != expected_len {
        Err(string_modified())
    } else {
        Ok(())
    }
}

/// Take a [`StrSnapshot`] of `recv`. A copy too long to keep inline is
/// rooted on the temp stack of the current `with_temp_scope` (or until
/// the caller clears it).
pub(crate) fn take_str_snapshot(vm: &mut Executor, recv: Value) -> StrSnapshot {
    let inner = recv.as_rstring_inner();
    let len = inner.len();
    if !recv.is_frozen() && len <= StrSnapshot::INLINE {
        let mut buf = [0u8; StrSnapshot::INLINE];
        buf[..len].copy_from_slice(inner.as_bytes());
        return StrSnapshot {
            ptr: inner.as_bytes().as_ptr(),
            len,
            enc: inner.encoding(),
            copy: SnapCopy::Inline(buf),
        };
    }
    let copy = string_snapshot(recv);
    vm.temp_push(copy);
    StrSnapshot::new(recv, copy)
}

#[cold]
fn string_modified() -> MonorubyErr {
    MonorubyErr::runtimeerr("string modified")
}

///
/// Make `parent`'s byte buffer shareable and return `(root, base)`:
/// the (frozen, hidden) String owning the buffer and the address of
/// `parent`'s first byte within it.
///
/// * already a sharer  → its existing root.
/// * frozen            → `parent` is its own root (the buffer can
///   never be reallocated; chilled strings are mutable-with-warning
///   and do NOT qualify), provided its buffer has a spare byte for the
///   NUL `RSTRING_PTR` keeps after the bytes (#2410).
/// * mutable + spilled, or frozen with an exact-fit buffer → move the
///   buffer into a fresh hidden frozen root and turn `parent` into the
///   first sharer; later mutations of `parent` copy-on-write via
///   `owned_mut`.
///
/// The caller must guarantee `parent` is a spilled-or-shared String.
///
/// Convert a heap-spilled string into a copy-on-write sharer of a
/// hidden frozen root (a no-op for inline-stored content, an existing
/// sharer, or a frozen string), so subsequent `clone`s of its inner are
/// O(1) view copies. Used on string-literal templates: every
/// per-execution `deep_copy` then shares the template's buffer — and
/// its cached code range — instead of copying the bytes. Mutating any
/// copy un-shares it through the ordinary CoW machinery.
pub(crate) fn share_string_buffer(v: &mut Value) {
    let Some(inner) = v.is_rstring_inner() else {
        return;
    };
    if !inner.content.is_shared() && (v.is_frozen() || inner.owned_spilled()) {
        let _ = ensure_shared_root(v, true);
    }
}

/// Put a NUL in the spare capacity right after a shared root's bytes, so
/// that a view ending where its root ends can be handed to C as a
/// terminated string without a copy (`RStringInner::c_rptr`, the
/// header's `RSTRING_PTR`). The root is frozen from here on, so the byte
/// stays; a root with no spare byte has none, and `c_rptr` tells the two
/// apart by the capacity.
///
/// A buffer with no spare byte is grown for the NUL only when `grow`
/// says so: a literal's template, at its first evaluation
/// (`value_deep_copy`), whose buffer nothing borrows. Anywhere else the
/// buffer must not move: Rust callers hold a `&str` into a string while
/// they slice it (`MatchDataInner::snapshot`, `string_snapshot`), a
/// frozen string may already be the root of views, and the first slice
/// of a string would pay for a reallocation (~330 Ir for a 400-byte
/// `x * 2`). A view of such a root is copied out by `c_rptr` instead.
/// `reserve_exact`: `reserve` would round a large buffer up to the next
/// power of two.
fn terminate_root(buf: &mut SmallVec<[u8; STRING_INLINE_CAP]>, grow: bool) {
    debug_assert!(buf.spilled());
    if buf.capacity() == buf.len() {
        if !grow {
            return;
        }
        buf.reserve_exact(1);
    }
    let len = buf.len();
    // SAFETY: there is room for one byte past `len`; writing spare
    // capacity does not change the contents.
    unsafe { *buf.as_mut_ptr().add(len) = 0 };
}

fn ensure_shared_root(parent: &mut Value, grow: bool) -> (Value, *const u8) {
    {
        let inner = parent.as_rstring_inner();
        if inner.content.is_shared() {
            // SAFETY: tag-discriminated.
            let sc = unsafe { inner.content.shared };
            return (sc.root, sc.ptr);
        }
        // A frozen string serves as its own root, unless its buffer has
        // no spare byte for the NUL `RSTRING_PTR` writes after the bytes
        // (#2410): handing it to C would then grow the buffer and move it
        // out from under its views. Such a buffer moves to a hidden root
        // like a mutable string's (the address stays, so a `&str` a Rust
        // caller holds into it stays valid), the string becomes a view of
        // it, and `RSTRING_PTR` copies the string out once (`c_rptr`).
        // A literal's template (`grow`) gets the byte instead: nothing
        // borrows it and nothing views it yet.
        if parent.is_frozen()
            && (!inner.owned_spilled() || grow || inner.owned_capacity() > inner.len())
        {
            if inner.owned_spilled() && !parent.is_process_string() {
                // SAFETY: tag-discriminated; `owned` is the live variant.
                terminate_root(
                    unsafe { &mut parent.as_rstring_inner_mut().content.owned },
                    grow,
                );
            }
            return (*parent, parent.as_rstring_inner().as_ptr());
        }
    }
    debug_assert!(!parent.rvalue().is_fstr(), "an fstring must not become a view");
    // Move the heap buffer out of `parent` into a hidden root.
    // `parent` is left briefly as a valid empty string: if allocating
    // the root triggers GC, every object is in a consistent state (the
    // buffer itself is owned by the local `buf`, unreachable by GC and
    // therefore safe).
    let (buf, ty, cr) = {
        let inner = parent.as_rstring_inner_mut();
        debug_assert!(inner.owned_spilled());
        // SAFETY: tag-discriminated; `owned` is the live variant.
        let mut buf = std::mem::take(unsafe { &mut *inner.content.owned });
        terminate_root(&mut buf, grow);
        (buf, inner.ty, inner.cr.get())
    };
    let mut root = Value::string_from_inner(RStringInner::from(buf, ty, cr));
    root.set_frozen();
    root.rvalue_mut().set_hidden_root(true);
    let root_inner = root.as_rstring_inner();
    let (ptr, len) = (root_inner.as_ptr(), root_inner.len());
    // Overwriting the (empty, heap-free) owned content with the shared
    // variant leaks nothing: an un-spilled SmallVec owns no allocation.
    parent.as_rstring_inner_mut().content = StringContent {
        shared: SharedContent {
            tag: STRING_SHARED_TAG,
            ptr,
            len,
            root,
        },
    };
    // `parent` now holds an edge to the freshly allocated (young) `root`.
    // If `parent` is already old, this is an un-barriered old→young store:
    // a later minor GC would reclaim `root` while `parent` still views its
    // buffer, and a subsequent mark of `parent` would walk the freed root
    // ("Dead object"). Record the edge — this (and a sharer's clone) is the
    // only path that gives a String an outgoing reference, mirrored by
    // `young_child_exists`/`is_promotable`.
    parent.write_barrier(root);
    (root, ptr)
}

//
// The byte-level transcoder.
//

/// `text` in the endianness-less dummy UTF-16 / UTF-32 (`wide` is the
/// big-endian encoding it is written in): CRuby's encoder emits a BOM
/// followed by the big-endian form. The BOM goes out ahead of the
/// first character, so a conversion that emits none writes no BOM
/// either: `"".encode("UTF-16")` is empty (#1986).
fn encode_dummy_wide(text: &str, wide: crate::value::Encoding) -> Vec<u8> {
    if text.is_empty() {
        return vec![];
    }
    let mut out: Vec<u8> = match wide {
        crate::value::Encoding::Utf16Be => vec![0xFE, 0xFF],
        _ => vec![0x00, 0x00, 0xFE, 0xFF],
    };
    out.extend(encode_utf16_32(text, wide));
    out
}

/// `src_bytes` of `src_enc` as `dst_enc` writes them.
///
/// The conversion itself is [`transcode_whole`], which looks at its
/// whole input at every hop; CRuby's converter is a pipeline, in which
/// everything in front of a malformed sequence has gone through every
/// transcoder before the sequence is reported. So when the source
/// turns out malformed, a character in front of the malformed bytes
/// that the destination has no place for is what is wrong first:
///
/// ```text
/// "\u00e9\xFF".encode("US-ASCII")    # U+00E9 from UTF-8 to US-ASCII
/// ```
///
/// rather than `"\xFF" on UTF-8` (#2860). Only an error path: the
/// well-formed prefix is converted once more, by itself, and its
/// error, if it has one, is the one to report.
pub(crate) fn transcode_bytes_with_opts(
    src_bytes: &[u8],
    src_enc: crate::value::Encoding,
    dst_enc: crate::value::Encoding,
    opts: &TranscodeOpts,
    store: &Store,
) -> Result<Vec<u8>> {
    // A conversion through several encodings calls itself for each
    // step, and the steps word their errors for the conversion they
    // are part of: the question is asked once, of the conversion the
    // caller asked for.
    thread_local! {
        static NESTED: std::cell::Cell<u32> = const { std::cell::Cell::new(0) };
    }
    struct Nesting;
    impl Drop for Nesting {
        fn drop(&mut self) {
            NESTED.with(|n| n.set(n.get() - 1));
        }
    }
    let outermost = NESTED.with(|n| {
        n.set(n.get() + 1);
        n.get() == 1
    });
    let _nesting = Nesting;
    let err = match transcode_whole(src_bytes, src_enc, dst_enc, opts, store) {
        Ok(out) => return Ok(out),
        Err(err) => err,
    };
    // A byte the source's table has no character for stops the first
    // hop; a character before it that a later hop refuses stops the
    // conversion first, as the pipeline asks its last hop first
    // (#2892).
    if outermost
        && transcode::is_econv_error(store, &err, "UndefinedConversionError")
        && let Some(table) = transcode::source_byte_table(src_enc)
        && let Some(hole) = src_bytes
            .iter()
            .position(|b| *b >= 0x80 && table[(*b - 0x80) as usize].is_none())
        && hole > 0
    {
        return match transcode_whole(&src_bytes[..hole], src_enc, dst_enc, opts, store) {
            Err(first) if transcode::is_econv_error(store, &first, "UndefinedConversionError") => {
                Err(first)
            }
            _ => Err(err),
        };
    }
    if !outermost
        || opts.invalid_replace
        || !transcode::is_econv_error(store, &err, "InvalidByteSequenceError")
    {
        return Err(err);
    }
    let mut good = well_formed_prefix(src_enc, src_bytes);
    if good == 0 || good >= src_bytes.len() {
        return Err(err);
    }
    // UTF8-MAC's reader composes, so the character it read last is
    // still in its hands, waiting for a mark to follow, when the
    // malformed bytes turn up: that one has gone nowhere yet.
    if src_enc == crate::value::Encoding::Utf8(crate::value::UTF8_MAC) {
        good = src_bytes[..good]
            .iter()
            .rposition(|b| b & 0xC0 != 0x80)
            .unwrap_or(0);
    }
    match transcode_whole(&src_bytes[..good], src_enc, dst_enc, opts, store) {
        Err(first) if transcode::is_econv_error(store, &first, "UndefinedConversionError") => {
            Err(first)
        }
        _ => Err(err),
    }
}

/// How many bytes of `bytes` are whole sequences of `enc` before the
/// first that is not, as far as the encoding's own walk can tell. An
/// encoding without one answers the whole length, which leaves the
/// caller nothing to look at.
fn well_formed_prefix(enc: crate::value::Encoding, bytes: &[u8]) -> usize {
    use crate::value::Encoding as E;
    let wide = |be: bool, unit: usize, bytes: &[u8]| {
        let read = |i: usize| -> u32 {
            let g = &bytes[i..i + unit];
            match (unit, be) {
                (2, true) => u16::from_be_bytes([g[0], g[1]]) as u32,
                (2, false) => u16::from_le_bytes([g[0], g[1]]) as u32,
                (_, true) => u32::from_be_bytes([g[0], g[1], g[2], g[3]]),
                (_, false) => u32::from_le_bytes([g[0], g[1], g[2], g[3]]),
            }
        };
        let mut at = 0;
        while at + unit <= bytes.len() {
            let u = read(at);
            if unit == 4 {
                if char::from_u32(u).is_none() {
                    break;
                }
                at += 4;
            } else if (0xD800..=0xDBFF).contains(&u) {
                if at + 4 > bytes.len() || !(0xDC00..=0xDFFF).contains(&read(at + 2)) {
                    break;
                }
                at += 4;
            } else if (0xDC00..=0xDFFF).contains(&u) {
                break;
            } else {
                at += 2;
            }
        }
        at
    };
    match enc {
        E::UsAscii => bytes.iter().position(|b| *b >= 0x80).unwrap_or(bytes.len()),
        E::Utf16Le | E::Utf16Be => wide(enc == E::Utf16Be, 2, bytes),
        E::Utf32Le | E::Utf32Be => wide(enc == E::Utf32Be, 4, bytes),
        _ if dummy_wide_target(enc).is_some() => match dummy_wide_source(enc, bytes) {
            Some((concrete, rest)) => bytes.len() - rest.len() + well_formed_prefix(concrete, rest),
            None => 0,
        },
        _ if enc.is_utf8_compatible() => match std::str::from_utf8(bytes) {
            Ok(_) => bytes.len(),
            Err(e) => e.valid_up_to(),
        },
        _ => match jis_wrapper(enc) {
            Some(w) => match (w.read)(bytes, None) {
                Ok(_) => bytes.len(),
                Err(stop) => stop.at,
            },
            None => inner_good_prefix(enc, bytes),
        },
    }
}

/// One conversion, with its error worded for the whole of it.
fn transcode_whole(
    src_bytes: &[u8],
    src_enc: crate::value::Encoding,
    dst_enc: crate::value::Encoding,
    opts: &TranscodeOpts,
    store: &Store,
) -> Result<Vec<u8>> {
    transcode_bytes_one_level(src_bytes, src_enc, dst_enc, opts, store).map_err(|mut err| {
        // The stage that refused may have known only its own hop. The
        // message names the whole conversion, and this is where it is
        // known: at every level, so a wrapper's inner conversion is
        // widened again by the wrapper's own (#2668).
        let named = opts.report_src.unwrap_or(src_enc);
        if let Some(msg) = transcode::name_whole_chain(err.message(), named, dst_enc) {
            err.set_msg(msg);
        }
        err
    })
}

fn transcode_bytes_one_level(
    src_bytes: &[u8],
    src_enc: crate::value::Encoding,
    dst_enc: crate::value::Encoding,
    opts: &TranscodeOpts,
    store: &Store,
) -> Result<Vec<u8>> {
    use crate::value::Encoding as E;
    // A replacement the destination cannot spell is refused here,
    // before any of the input is read, because that is where CRuby
    // opens the converter (#1566).
    if opens_a_converter(src_bytes, src_enc, dst_enc, opts, false) {
        // A pair with no transcoder has nothing to open, decorators
        // or not: 7-bit text passes through the fast path below only
        // when nothing is asked of a converter, as MacJapanese and
        // Windows-1258 have it in CRuby (#1591).
        if !has_codec(src_enc) || !has_codec(dst_enc) {
            return Err(converter_not_found(store, src_enc, dst_enc, opts, None));
        }
        validate_replacement(opts, src_enc, dst_enc, None, store)?;
    }
    // From here on a conversion between two encodings has the
    // replacement as text: the hops it is made of are no scrub, though
    // one of them can be between UTF-8 and itself.
    let as_text;
    let opts = if src_enc != dst_enc && opts.replace_given.is_some() {
        as_text = TranscodeOpts {
            replace_given: None,
            ..opts.clone()
        };
        &as_text
    } else {
        opts
    };
    // `invalid: :replace` has work to do even when the encodings match,
    // so a broken string with a usable codec skips the identity path
    // and goes through decode / re-encode to be scrubbed.
    // …and only when nothing else is being asked for. A newline
    // decorator on a same-encoding `encode` is the whole conversion —
    // no transcoder runs, so there is nothing for `invalid:` to act in
    // and CRuby hands the bytes through untouched:
    //
    //     "a\x80\r\nb".encode(invalid: :replace, universal_newline: true)
    //     # the 0x80 survives; only the CRLF becomes LF
    // A same-encoding `invalid: :replace` is `String#scrub`, and only
    // a receiver with something to scrub consults the replacement at
    // all (#1599).
    let scrubbing = src_enc == dst_enc
        && opts.invalid_replace
        && !opts.has_newline()
        && matches!(
            RStringInner::from_encoding_scanned(src_bytes, src_enc).code_range(),
            crate::value::CodeRange::Broken
        );
    let scrub_in_place = scrubbing
        && (encoding_to_rs(src_enc).is_some()
            || is_utf16_or_32(src_enc)
            || single_byte_table(src_enc).is_some()
            // US-ASCII has neither, but the decode below scrubs it
            // by hand, so a broken one must not take the identity
            // path that copies the offending byte (#1570).
            || src_enc == E::UsAscii);
    // The encodings monoruby walks itself (Emacs-Mule, EUC-JP,
    // Shift_JIS) scrub through that walk, not through a codec. For
    // Emacs-Mule there is no codec to use; for the other two there is,
    // and using it was wrong — `encoding_rs`'s EUC-JP and Shift_JIS are
    // WHATWG's, so a decode / re-encode round trip rewrote cells CRuby
    // leaves alone (`FC A1` came back as the JIS X 0212 `8F E3 A6`) and
    // silently accepted bytes onigenc calls broken (Shift_JIS `0x80`).
    // A same-encoding `invalid: :replace` *is* `String#scrub` in CRuby,
    // so it has to be the same walk here too.
    // The replacement has to suit the *receiver* — `rb_enc_check`'s
    // rule, not the converter's. Both scrubbing routes substitute, so
    // the question is asked once, here, and the walk below reuses the
    // bytes it answers with (#1599).
    let scrub_bytes = if scrubbing {
        Some(scrub_replacement_bytes(opts, src_enc, store)?)
    } else {
        None
    };
    // A replacement no converter reads (`"a"` in EMACS-MULE) can suit
    // the receiver all the same.
    let readable;
    let opts = if opts.replace.is_none()
        && opts.replace_given.is_some()
        && let Some(bytes) = &scrub_bytes
        && let Ok(text) = std::str::from_utf8(bytes)
    {
        readable = TranscodeOpts {
            replace: Some(text.to_string()),
            ..opts.clone()
        };
        &readable
    } else {
        opts
    };
    if src_enc == dst_enc
        && opts.invalid_replace
        && !opts.has_newline()
        && let Some((max_len, precise)) = crate::value::mbc_walker(src_enc)
    {
        let Some(replace) = scrub_bytes else {
            // Nothing to scrub: the walk would change nothing.
            return Ok(src_bytes.to_vec());
        };
        return Ok(crate::value::scrub_mbc(
            src_bytes, &replace, max_len, precise,
        ));
    }
    // UTF-16 and UTF-32 in a fixed byte order likewise: what a decode
    // and re-encode replaces is every unit that is no character,
    // where `scrub` keeps the ones onigenc takes for well-formed
    // (#2892).
    if scrubbing
        && matches!(src_enc, E::Utf16Le | E::Utf16Be | E::Utf32Le | E::Utf32Be)
        && let Some(replace) = &scrub_bytes
    {
        let text = RStringInner::from_encoding(src_bytes, src_enc);
        // (The default replacement is still text at this point.)
        let replace = match opts.replace {
            Some(_) => replace.clone(),
            None => encode_utf16_32(opts.replace_str(src_enc), src_enc),
        };
        let replace = RStringInner::from_encoding(&replace, src_enc);
        return Ok(text.scrub(&replace)?.as_bytes().to_vec());
    }
    if src_enc == dst_enc && !scrub_in_place {
        // The newline decorators still apply to a same-encoding
        // "conversion" (`"a\n".encode("UTF-8", crlf_newline: true)`).
        if opts.has_newline() && src_enc.is_ascii_compatible() {
            return Ok(apply_newline_bytes(src_bytes, opts));
        }
        if !opts.has_newline() {
            return Ok(src_bytes.to_vec());
        }
        // Non-ASCII-compatible encodings fall through to the decode /
        // re-encode pipeline so the decorators run on real characters.
    }
    // `UTF8-MAC` holds UTF-8 bytes in Apple's HFS+ decomposed form, so
    // a conversion to or from it is a normalisation wrapped around the
    // ordinary pipeline rather than a codec of its own: take the source
    // out of that form first, put the destination into it last (#1562).
    // Broken input falls through, so it is the pipeline that reports
    // it, with the message it already gets right.
    if src_enc != dst_enc {
        let mac = crate::value::Encoding::Utf8(crate::value::UTF8_MAC);
        if src_enc == mac {
            if let Ok(s) = std::str::from_utf8(src_bytes) {
                let composed = crate::value::mac_to_utf8(s);
                return transcode_bytes_with_opts(
                    composed.as_bytes(),
                    crate::value::Encoding::UTF8,
                    dst_enc,
                    &reporting_as(opts, src_enc),
                    store,
                );
            }
            if opts.invalid_replace {
                // Broken input still composes: CRuby's transcoder goes
                // on holding the cluster it was building, so the
                // replacement lands where the cluster is not yet and
                // the marks after the bad byte still join it (#1577).
                let leads = mac_replacement_leads(dst_enc);
                let replace = opts.replace.clone().unwrap_or_else(|| {
                    inserted_replacement(insert_encoding(mac, dst_enc)).to_string()
                });
                let composed = mac_replace_pivot(src_bytes, &replace, leads, false);
                return transcode_bytes_with_opts(
                    composed.pivot.as_bytes(),
                    crate::value::Encoding::UTF8,
                    dst_enc,
                    &reporting_as(opts, src_enc),
                    store,
                );
            }
            // Without it the pipeline below reports the bad byte, with
            // the message it already gets right.
        }
        if dst_enc == mac {
            let utf8 = to_pivot_for(src_bytes, src_enc, dst_enc, opts, store)?;
            return Ok(crate::value::utf8_to_mac(&utf8).into_bytes());
        }
        // The sources on the JIS lines settle a malformed run where
        // they read it: each well-formed run converts on its own and
        // the replacement goes between them, already in the
        // destination's bytes. That is only so when the destination's
        // bytes can be put together run by run. A UTF-16 / UTF-32
        // destination, or one that writes escape sequences, has an
        // encoder as its last transcoder, and CRuby inserts the
        // replacement in front of that one, in the ASCII-compatible
        // text it is handed (`rb_econv_encoding_to_insert_output`):
        // UTF-8 for the first kind, the stateless form for the other.
        // So such a conversion is two: into that text, replacing
        // there, and then the encoder over the whole (#2858).
        if opts.invalid_replace
            && let Some(mid) = insert_text_encoding(dst_enc)
            && mid != src_enc
            && (broken_jis_line_source(src_enc, src_bytes)
                || (carrier_vendor(src_enc).is_some()
                    && well_formed_prefix(src_enc, src_bytes) < src_bytes.len()))
        {
            let text = transcode_bytes_with_opts(src_bytes, src_enc, mid, opts, store)
                .map_err(|e| name_pivot_destination(e, src_enc, dst_enc))?;
            // The decorators ran with the first step, on that text.
            let encoder = TranscodeOpts {
                universal_newline: false,
                crlf_newline: false,
                cr_newline: false,
                lf_newline: false,
                ..reporting_as(opts, src_enc)
            };
            return transcode_bytes_with_opts(&text, mid, dst_enc, &encoder, store);
        }
        // stateless-ISO-2022-JP-KDDI rides UTF8-KDDI, not EUC-JP: the
        // emoji rows have no EUC-JP form, and the cells the two share
        // are CP51932's (#1530).
        if src_enc == stateless_kddi_enc() && !kddi_wrapper(dst_enc) {
            let kddi = utf8_kddi_enc();
            let (text, _, good) = kddi_read(src_bytes);
            if good < src_bytes.len() {
                if opts.invalid_replace {
                    // As stateless-ISO-2022-JP below: each good run
                    // converts whole and the destination's
                    // replacement goes between them.
                    let mut out = transcode_bytes_with_opts(
                        &src_bytes[..good],
                        src_enc,
                        dst_enc,
                        opts,
                        store,
                    )?;
                    out.extend_from_slice(&opts.replace_bytes(dst_enc, store));
                    let run = first_bad_sequence(src_enc, &src_bytes[good..])
                        .map(|(e, _, _)| e.len().max(1))
                        .unwrap_or(1);
                    let rest = transcode_bytes_with_opts(
                        &src_bytes[(good + run).min(src_bytes.len())..],
                        src_enc,
                        dst_enc,
                        opts,
                        store,
                    )?;
                    out.extend_from_slice(&rest);
                    return Ok(out);
                }
                return Err(invalid_byte_sequence(store, src_enc, dst_enc, src_bytes));
            }
            if dst_enc == kddi {
                if opts.has_newline() {
                    return Ok(apply_newline_bytes(&text, opts));
                }
                return Ok(text);
            }
            // A refusal further down the line is worded by the hop
            // that refused, and put into the whole chain where the
            // conversion's own error is finished (`transcode_whole`).
            return transcode_bytes_with_opts(&text, kddi, dst_enc, opts, store);
        }
        // A carrier source settles a malformed run where it is read,
        // like the sources on the JIS lines: each well-formed run
        // converts on its own — through the carrier's tables, emoji
        // included — and the destination's replacement goes between
        // them. Without `invalid: :replace` the run is the error, and
        // it is the source's own (#2902).
        if carrier_vendor(src_enc).is_some() && !kddi_wrapper(dst_enc) {
            let good = well_formed_prefix(src_enc, src_bytes);
            if good < src_bytes.len() {
                if !opts.invalid_replace {
                    let mut e = invalid_byte_sequence(store, src_enc, dst_enc, src_bytes);
                    // The table into `SJIS-DOCOMO` spells its source
                    // in capitals, as the one out of it spells its
                    // destination (`canonical_econv_message`).
                    if dst_enc.name() == "SJIS-DoCoMo"
                        && let Some(what) = e.message().strip_suffix(" on UTF8-DoCoMo")
                    {
                        e.set_msg(format!("{what} on UTF8-DOCOMO"));
                    }
                    return Err(e);
                }
                let mut out =
                    transcode_bytes_with_opts(&src_bytes[..good], src_enc, dst_enc, opts, store)?;
                out.extend_from_slice(&opts.replace_bytes(dst_enc, store));
                let run = first_bad_sequence(src_enc, &src_bytes[good..])
                    .map(|(e, _, _)| e.len().max(1))
                    .unwrap_or(1);
                out.extend_from_slice(&transcode_bytes_with_opts(
                    &src_bytes[(good + run).min(src_bytes.len())..],
                    src_enc,
                    dst_enc,
                    opts,
                    store,
                )?);
                return Ok(out);
            }
        }
        if dst_enc == stateless_kddi_enc() && !kddi_wrapper(src_enc) {
            let kddi = utf8_kddi_enc();
            let text = transcode_bytes_with_opts(src_bytes, src_enc, kddi, opts, store)?;
            let Ok(text) = std::str::from_utf8(&text) else {
                return Err(invalid_byte_sequence(store, src_enc, dst_enc, src_bytes));
            };
            let mut out = Vec::with_capacity(text.len());
            for c in text.chars() {
                if c.is_ascii() {
                    out.push(c as u8);
                    continue;
                }
                match kddi_char_cell(c) {
                    Some([b1, b2]) => out.extend_from_slice(&[0x92, b1, b2]),
                    None if opts.undef_replace => {
                        for r in opts.replace_str(dst_enc).chars() {
                            if r.is_ascii() {
                                out.push(r as u8);
                            } else if let Some([b1, b2]) = kddi_char_cell(r) {
                                out.extend_from_slice(&[0x92, b1, b2]);
                            }
                        }
                    }
                    None => {
                        return Err(MonorubyErr::undefined_conversion_error(
                            store,
                            kddi_undefined_message(c, opts.report_src.unwrap_or(src_enc), dst_enc),
                        ));
                    }
                }
            }
            return Ok(out);
        }
        // A carrier at each end is CRuby's own transcoder, not a round
        // trip through the pivot: a carrier's emoji converts to the
        // other's even where it has no Unicode meaning at all, and one
        // vendor's two encodings hold the same emoji in different
        // bases. `carrier_route` is the `convpath` CRuby reports for
        // the pair, and each hop is one table read in the two sides'
        // base readings (#1573).
        if carrier_vendor(src_enc).is_some() && carrier_vendor(dst_enc).is_some() {
            // The newline decorators come behind the last transcoder,
            // once, whatever the number of hops.
            let hop_opts = TranscodeOpts {
                universal_newline: false,
                crlf_newline: false,
                cr_newline: false,
                lf_newline: false,
                ..opts.clone()
            };
            let mut bytes = src_bytes.to_vec();
            for (from, to) in carrier_route(src_enc, dst_enc) {
                bytes = carrier_hop(&bytes, from, to, src_enc, dst_enc, &hop_opts, store)?;
            }
            if opts.has_newline() {
                bytes = apply_newline_bytes(&bytes, opts);
            }
            return Ok(bytes);
        }
        // The six carrier sets ride it too. Each is its base with a
        // block of characters spelled as one Japanese carrier's emoji,
        // so one side of the conversion is that table and the other is
        // the ordinary pipeline. `UTF8-*` reads and writes characters;
        // `SJIS-*` reads *cells*, because Windows-31J's table is
        // many-to-one and `SJIS-SoftBank` tells two of its cells apart
        // where Windows-31J does not (#1573).
        if let crate::value::Encoding::Utf8(i) = src_enc
            && let Some(table) = utf8_carrier(i)
            && let Ok(text) = std::str::from_utf8(src_bytes)
            // ISO-2022-JP-KDDI is written from UTF8-KDDI itself, with
            // no Unicode in between (#1530).
            && !kddi_wrapper(dst_enc)
        {
            let unicode = match carrier_utf8_to_unicode(text, table) {
                Ok(unicode) => unicode,
                // A carrier character with no Unicode meaning at all
                // is an undefined conversion, and `undef: :replace`
                // stands the destination's replacement in for it like
                // any other.
                Err(_) if opts.undef_replace => {
                    let replace = opts.replace_str(dst_enc);
                    let mut out = String::with_capacity(text.len());
                    for c in text.chars() {
                        match carrier_utf8_to_unicode(&c.to_string(), table) {
                            Ok(piece) => out.push_str(&piece),
                            Err(_) => out.push_str(&replace),
                        }
                    }
                    out
                }
                Err(c) => {
                    let mut buf = [0u8; 4];
                    if let Some(e) = refused_earlier(
                        src_bytes,
                        c.encode_utf8(&mut buf).as_bytes(),
                        src_enc,
                        dst_enc,
                        opts,
                        store,
                    ) {
                        return Err(e);
                    }
                    return Err(MonorubyErr::undefined_conversion_error(
                        store,
                        carrier_no_unicode_message(
                            c.encode_utf8(&mut buf).as_bytes(),
                            opts.report_src.unwrap_or(src_enc),
                            dst_enc,
                        ),
                    ));
                }
            };
            return transcode_bytes_with_opts(
                unicode.as_bytes(),
                crate::value::Encoding::UTF8,
                dst_enc,
                &reporting_as(opts, src_enc),
                store,
            );
        }
        if let crate::value::Encoding::Utf8(i) = dst_enc
            && let Some(table) = utf8_carrier(i)
            && !kddi_wrapper(src_enc)
        {
            let utf8 = to_pivot_for(src_bytes, src_enc, dst_enc, opts, store)?;
            return match unicode_to_carrier_utf8(&utf8, table) {
                Ok(text) => Ok(text.into_bytes()),
                Err(c) if opts.undef_replace => {
                    let replace = opts.replace_str(dst_enc);
                    let mut out = String::with_capacity(utf8.len());
                    for c in utf8.chars() {
                        match unicode_to_carrier_utf8(&c.to_string(), table) {
                            Ok(piece) => out.push_str(&piece),
                            Err(_) => out.push_str(&replace),
                        }
                    }
                    let _ = c;
                    Ok(out.into_bytes())
                }
                Err(c) => Err(MonorubyErr::undefined_conversion_error(
                    store,
                    undefined_char_message(c, opts.report_src.unwrap_or(src_enc), dst_enc),
                )),
            };
        }
        if let crate::value::Encoding::Sjis(i) = src_enc
            && let Some(table) = sjis_carrier(i)
            // ISO-2022-JP-KDDI is written from the stateless form, which
            // is written from UTF8-KDDI, which the carrier reaches by
            // its own transcoders: an emoji gets there without ever
            // being Unicode (#2902).
            && !kddi_wrapper(dst_enc)
        {
            // The same for a cell the carrier holds no character for.
            let replaced;
            let attempt = match carrier_sjis_to_unicode(src_bytes, table, store) {
                Err(Some(_)) if opts.undef_replace => {
                    let replace = opts.replace_str(dst_enc);
                    let mut out = String::with_capacity(src_bytes.len());
                    let mut at = 0;
                    while at < src_bytes.len() {
                        let n = match crate::value::sjis_precise_len(src_bytes, at) {
                            crate::value::PreciseLen::Char(n) if n > 0 => n,
                            _ => break,
                        };
                        match carrier_sjis_to_unicode(&src_bytes[at..at + n], table, store) {
                            Ok(piece) => out.push_str(&piece),
                            Err(_) => out.push_str(&replace),
                        }
                        at += n;
                    }
                    replaced = out;
                    Ok(replaced)
                }
                other => other,
            };
            match attempt {
                Ok(unicode) => {
                    return transcode_bytes_with_opts(
                        unicode.as_bytes(),
                        crate::value::Encoding::UTF8,
                        dst_enc,
                        &reporting_as(opts, src_enc),
                        store,
                    );
                }
                Err(Some(cell)) => {
                    let bytes = [(cell >> 8) as u8, cell as u8];
                    if let Some(e) =
                        refused_earlier(src_bytes, &bytes, src_enc, dst_enc, opts, store)
                    {
                        return Err(e);
                    }
                    if let Some(pua) = carrier_pua_bytes(&bytes, src_enc, store) {
                        return Err(MonorubyErr::undefined_conversion_error(
                            store,
                            carrier_no_unicode_message(&pua, src_enc, dst_enc),
                        ));
                    }
                    // A cell the carrier holds nothing for is refused
                    // by the hop that reads it, into the vendor's
                    // `UTF8-*` form (#2902).
                    return Err(MonorubyErr::undefined_conversion_error(
                        store,
                        transcode::canonical_econv_message(format!(
                            "{} from {} to {}",
                            quote_error_bytes(&bytes),
                            src_enc.name(),
                            carrier_utf8_form(src_enc).unwrap_or(dst_enc).name()
                        )),
                    ));
                }
                // The walk itself refused the bytes: the pipeline
                // reports that, with the message it already gets right.
                Err(None) => {}
            }
        }
        if let crate::value::Encoding::Sjis(i) = dst_enc
            && let Some(table) = sjis_carrier(i)
            // …and is read the same way back (#2902).
            && !kddi_wrapper(src_enc)
        {
            let utf8 = to_pivot_for(src_bytes, src_enc, dst_enc, opts, store)?;
            return match unicode_to_carrier_sjis(&utf8, table, store) {
                Ok(bytes) => Ok(bytes),
                Err(c) if opts.undef_replace => {
                    let replace = opts.replace_bytes(dst_enc, store);
                    let mut out: Vec<u8> = Vec::with_capacity(utf8.len());
                    for c in utf8.chars() {
                        match unicode_to_carrier_sjis(&c.to_string(), table, store) {
                            Ok(piece) => out.extend_from_slice(&piece),
                            Err(_) => out.extend_from_slice(&replace),
                        }
                    }
                    let _ = c;
                    Ok(out)
                }
                Err(c) => Err(MonorubyErr::undefined_conversion_error(
                    store,
                    transcode::sjis_carrier_undefined_message(
                        c,
                        opts.report_src.unwrap_or(src_enc),
                        dst_enc,
                    ),
                )),
            };
        }
        // CESU-8 rides the same wrapper: it is UTF-8 with the
        // supplementary planes spelled as surrogate pairs, so one side
        // of the conversion is the rewrite and the other is the
        // ordinary pipeline (#1562).
        let cesu = crate::value::Encoding::NamedByte(crate::value::CESU_8);
        if src_enc == cesu {
            let scrubbed;
            let mut bytes = src_bytes;
            if opts.invalid_replace {
                // The replacement is the *destination's* — an EUC-JP
                // destination takes `"?"`, not `U+FFFD` — and it goes
                // into the pivot as text, so the pipeline converts it
                // along with everything else.
                scrubbed = crate::value::scrub_mbc(
                    src_bytes,
                    opts.replace_str(dst_enc).as_bytes(),
                    crate::value::CESU8_MAX_LEN,
                    crate::value::cesu8_precise_len,
                );
                bytes = &scrubbed;
            }
            let Some(s) = crate::value::cesu8_to_utf8(bytes) else {
                return Err(invalid_byte_sequence(store, src_enc, dst_enc, bytes));
            };
            return transcode_bytes_with_opts(
                s.as_bytes(),
                crate::value::Encoding::UTF8,
                dst_enc,
                &reporting_as(opts, src_enc),
                store,
            );
        }
        if dst_enc == cesu {
            let utf8 = to_pivot_for(src_bytes, src_enc, dst_enc, opts, store)?;
            return Ok(crate::value::utf8_to_cesu8(&utf8));
        }
        // stateless-ISO-2022-JP rides it too, but its other side is
        // EUC-JP rather than UTF-8: it is ISO-2022-JP with the
        // character set named by a lead byte instead of by an escape
        // sequence, and the cell after it written as EUC-JP writes it.
        // So a conversion is that rewrite plus EUC-JP's own, which is
        // the chain CRuby's errors name (#1600).
        // ISO-2022-JP rides stateless-ISO-2022-JP, which rides EUC-JP:
        // the three are the same repertoire written three ways, and
        // CRuby's `convpath` spells exactly that chain (#1609).
        if let Some(w) = jis_wrapper(src_enc) {
            let stateless = match (w.read)(src_bytes, None).map(|(o, _)| o) {
                Ok(b) => b,
                Err(_) if opts.invalid_replace => {
                    // Each good run converts whole and the
                    // destination's replacement goes between them.
                    // Parsing resumes in the designation that was in
                    // effect, so the byte after a substituted one is
                    // still read as part of its character set rather
                    // than as ASCII.
                    let mut out: Vec<u8> = Vec::new();
                    let mut at = 0;
                    let mut state = None;
                    while at <= src_bytes.len() {
                        match (w.read)(&src_bytes[at..], state) {
                            Ok((piece, _)) => {
                                out.extend_from_slice(&transcode_bytes_with_opts(
                                    &piece,
                                    w.inner,
                                    dst_enc,
                                    &reporting_as(opts, src_enc),
                                    store,
                                )?);
                                break;
                            }
                            Err(stop) => {
                                let (piece, left) = (w.read)(&src_bytes[at..at + stop.at], state)
                                    .unwrap_or_default();
                                out.extend_from_slice(&transcode_bytes_with_opts(
                                    &piece,
                                    w.inner,
                                    dst_enc,
                                    &reporting_as(opts, src_enc),
                                    store,
                                )?);
                                out.extend_from_slice(&opts.replace_bytes(dst_enc, store));
                                state = left;
                                let step = (stop.at + stop.error.len().max(1)).max(1);
                                at += step;
                                if at > src_bytes.len() {
                                    break;
                                }
                            }
                        }
                    }
                    return Ok(out);
                }
                Err(stop) => {
                    encode_hop_first(src_bytes, stop.at, src_enc, dst_enc, opts, store)?;
                    return Err(invalid_byte_sequence(store, src_enc, dst_enc, src_bytes));
                }
            };
            if dst_enc == w.inner {
                // Nothing converts past this point, so a newline
                // decorator has its turn here: the stateless form is
                // ASCII-compatible text, where it works (#2859).
                return Ok(apply_newline_bytes(&stateless, opts));
            }
            return transcode_bytes_with_opts(
                &stateless,
                w.inner,
                dst_enc,
                &reporting_as(opts, src_enc),
                store,
            );
        }
        if let Some(w) = jis_wrapper(dst_enc) {
            let stateless = if src_enc == w.inner {
                // The source is the text the decorators work on, and
                // no conversion in front of this one ran them (#2859).
                apply_newline_bytes(src_bytes, opts)
            } else {
                transcode_bytes_with_opts(src_bytes, src_enc, w.inner, opts, store).map_err(
                    |e| {
                        // A carrier reaches the KDDI line by its own
                        // transcoders, and the hop that refused an
                        // emoji has already said so (#2902).
                        if kddi_wrapper(dst_enc) && carrier_vendor(src_enc).is_some() {
                            return e;
                        }
                        wrapper_dst_error(e, src_bytes, src_enc, dst_enc, w, opts, store)
                    },
                )?
            };
            // SO, SI and ESC are no characters of the writer's: each
            // is replaced where the options say so, and the first is
            // the error otherwise (#2892).
            let stateless = match transcode::jis_refused_control(&stateless) {
                None => stateless,
                Some(at) => {
                    let refusal =
                        transcode::jis_control_refusal(stateless[at], src_enc, w, dst_enc);
                    let replaced = if refusal.invalid {
                        opts.invalid_replace
                    } else {
                        opts.undef_replace
                    };
                    if !replaced {
                        return Err(if refusal.invalid {
                            transcode::invalid_bytes_in_hop(
                                store,
                                refusal.message,
                                (&refusal.stage.0, &refusal.stage.1),
                                &stateless[at..=at],
                                &[],
                                false,
                            )
                        } else {
                            MonorubyErr::undefined_conversion_error(store, refusal.message)
                        });
                    }
                    let replace = opts.replace_bytes(w.inner, store);
                    let mut text = Vec::with_capacity(stateless.len());
                    for &b in &stateless {
                        if matches!(b, 0x0e | 0x0f | 0x1b) {
                            text.extend_from_slice(&replace);
                        } else {
                            text.push(b);
                        }
                    }
                    text
                }
            };
            if opts.invalid_replace && (w.write)(&stateless, None, true).map(|(o, _)| o).is_err() {
                // The malformed run is the stateless source's, so it
                // is settled at that hop: the replacement goes into
                // the stateless text, where the converter inserts it
                // (the last transcoder writes escapes, so what it is
                // handed is what the replacement joins), and the
                // whole is written once: a replacement next to a
                // character of its own set shares that set's escape
                // sequences (#2858).
                let replace = opts.replace_bytes(w.inner, store);
                let mut scrubbed: Vec<u8> = Vec::with_capacity(stateless.len());
                let mut at = 0;
                while at < stateless.len() {
                    let good = inner_good_prefix(w.inner, &stateless[at..]);
                    scrubbed.extend_from_slice(&stateless[at..at + good]);
                    at += good;
                    if at >= stateless.len() {
                        break;
                    }
                    scrubbed.extend_from_slice(&replace);
                    let run = first_bad_sequence(w.inner, &stateless[at..])
                        .map(|(e, _, _)| e.len().max(1))
                        .unwrap_or(1);
                    at += run;
                }
                return match (w.write)(&scrubbed, None, true).map(|(o, _)| o) {
                    Ok(out) => Ok(out),
                    Err(_) => Err(invalid_byte_sequence(store, w.inner, dst_enc, &scrubbed)),
                };
            }
            return match (w.write)(&stateless, None, true).map(|(o, _)| o) {
                Ok(out) => Ok(out),
                // ISO-2022-JP takes exactly what stateless's
                // transcoder takes, so there is no well-formed
                // sequence without a home here — an `Err` is a
                // malformed stateless run, which only a
                // stateless *source* can hand over.
                Err(_) => Err(invalid_byte_sequence(store, w.inner, dst_enc, &stateless)),
            };
        }
        if let Some(stateless) = stateless_iso2022jp(src_enc) {
            let Ok(eucjp) = crate::value::stateless_iso2022jp_to_eucjp(src_bytes) else {
                if opts.invalid_replace {
                    // The replacement is the *destination's*, and a
                    // malformed run is settled at this hop, so each
                    // good run converts whole and the replacement
                    // goes straight into the output between them —
                    // it need not be spellable in EUC-JP, which the
                    // pivot would have required.
                    let good = stateless_good_prefix(src_bytes);
                    let mut out = transcode_bytes_with_opts(
                        &src_bytes[..good],
                        stateless,
                        dst_enc,
                        opts,
                        store,
                    )?;
                    out.extend_from_slice(&opts.replace_bytes(dst_enc, store));
                    let run = first_bad_sequence(stateless, &src_bytes[good..])
                        .map(|(e, _, _)| e.len().max(1))
                        .unwrap_or(1);
                    let rest = transcode_bytes_with_opts(
                        &src_bytes[(good + run).min(src_bytes.len())..],
                        stateless,
                        dst_enc,
                        opts,
                        store,
                    )?;
                    out.extend_from_slice(&rest);
                    return Ok(out);
                }
                return Err(invalid_byte_sequence(store, stateless, dst_enc, src_bytes));
            };
            if dst_enc == crate::value::Encoding::EUC_JP {
                return Ok(apply_newline_bytes(&eucjp, opts));
            }
            return transcode_bytes_with_opts(
                &eucjp,
                crate::value::Encoding::EUC_JP,
                dst_enc,
                &reporting_as(opts, stateless),
                store,
            );
        }
        if let Some(stateless) = stateless_iso2022jp(dst_enc) {
            // The newline decorators have run by the time the text is
            // EUC-JP: in the conversion that made it, or right here
            // when EUC-JP is the source. What is left of this branch
            // converts EUC-JP it has in hand, so it asks for none.
            let undecorated = TranscodeOpts {
                universal_newline: false,
                crlf_newline: false,
                cr_newline: false,
                lf_newline: false,
                ..opts.clone()
            };
            let eucjp = if src_enc == crate::value::Encoding::EUC_JP {
                apply_newline_bytes(src_bytes, opts)
            } else {
                transcode_bytes_with_opts(
                    src_bytes,
                    src_enc,
                    crate::value::Encoding::EUC_JP,
                    opts,
                    store,
                )
                // A character in front of the one EUC-JP refuses can
                // be one the next hop refuses, and that hop is asked
                // first (#2892): the text up to there is what the
                // rewrite below reports on.
                .or_else(|e| {
                    match first_char_eucjp_refuses(src_bytes, src_enc, store)
                        .and_then(|c| eucjp_stateless_refuses_before(src_bytes, src_enc, c, store))
                    {
                        Some(head) if !opts.undef_replace => Ok(head),
                        _ => Err(e),
                    }
                })
                // The hop that gave up is `… → EUC-JP`, but it is one
                // step of a longer conversion, and CRuby names the
                // whole of it.
                .map_err(|e| {
                    match first_char_eucjp_refuses(src_bytes, src_enc, store) {
                        Some(c) => MonorubyErr::undefined_conversion_error(
                            store,
                            undefined_before_eucjp_message(
                                c,
                                opts.report_src.unwrap_or(src_enc),
                                stateless,
                            ),
                        ),
                        // A byte of the source that stands for no
                        // character: the hop is the source's own, and
                        // the chain it is one step of goes on past
                        // EUC-JP (#2860).
                        None if transcode::is_econv_error(
                            store,
                            &e,
                            "UndefinedConversionError",
                        ) && e.message().contains(" in conversion from ")
                            && e.message().ends_with(" to EUC-JP") =>
                        {
                            let msg = format!("{} to {}", e.message(), stateless.name());
                            MonorubyErr::undefined_conversion_error(store, msg)
                        }
                        None => e,
                    }
                })?
            };
            // SO, SI and ESC have no cell in the table from EUC-JP
            // either: they are what the stateful form's escapes are
            // made of (#2892). (KDDI's table takes them, and its
            // escape writer refuses them instead.)
            let rewrite = |text: &[u8]| -> std::result::Result<Vec<u8>, usize> {
                let control = if stateless == transcode::stateless_enc() {
                    transcode::jis_refused_control(text)
                } else {
                    None
                };
                match (crate::value::eucjp_to_stateless_iso2022jp(text), control) {
                    (Ok(out), None) => Ok(out),
                    (Ok(_), Some(at)) => Err(at),
                    (Err(at), control) => Err(control.map_or(at, |c| c.min(at))),
                }
            };
            return match rewrite(&eucjp) {
                Ok(out) => Ok(out),
                // What is left in EUC-JP and not in stateless is
                // half-width katakana and JIS X 0212.
                Err(at) => {
                    let Some(n) = crate::value::eucjp_char_width(&eucjp[at..]) else {
                        // Not a cell: malformed EUC-JP from an EUC-JP
                        // source (the transcoders write none), which
                        // is `"\x80" on EUC-JP` and not an undefined
                        // conversion (#1618).
                        if opts.invalid_replace {
                            // The replacement joins EUC-JP text, so it
                            // is written as EUC-JP writes it: its
                            // UTF-8 bytes would be one more malformed
                            // run, scrubbed again and again (#2872).
                            // What is left after one scrub is
                            // well-formed, so the conversion of it
                            // has nothing more to replace.
                            let scrubbed = crate::value::scrub_mbc(
                                &eucjp,
                                &opts.replace_bytes(crate::value::Encoding::EUC_JP, store),
                                3,
                                crate::value::eucjp_precise_len,
                            );
                            let settled = TranscodeOpts {
                                invalid_replace: false,
                                ..undecorated
                            };
                            return transcode_bytes_with_opts(
                                &scrubbed,
                                crate::value::Encoding::EUC_JP,
                                stateless,
                                &settled,
                                store,
                            );
                        }
                        return Err(invalid_byte_sequence(
                            store,
                            crate::value::Encoding::EUC_JP,
                            dst_enc,
                            &eucjp[at..],
                        ));
                    };
                    let n = n.max(1);
                    let cell = &eucjp[at..(at + n).min(eucjp.len())];
                    if opts.undef_replace {
                        // Each cell with no stateless form in turn:
                        // the text is converted here, piece by piece,
                        // since a conversion of the rest on its own
                        // would take a 7-bit rest as it stands.
                        let replace = opts.replace_bytes(stateless, store);
                        let mut out = rewrite(&eucjp[..at]).unwrap_or_default();
                        out.extend_from_slice(&replace);
                        let mut rest = &eucjp[at + cell.len()..];
                        loop {
                            let at = match rewrite(rest) {
                                Ok(tail) => {
                                    out.extend_from_slice(&tail);
                                    return Ok(out);
                                }
                                Err(at) => at,
                            };
                            let Some(n) = crate::value::eucjp_char_width(&rest[at..]) else {
                                // Malformed EUC-JP further on: that
                                // conversion settles it.
                                out.extend_from_slice(&rewrite(&rest[..at]).unwrap_or_default());
                                out.extend_from_slice(&transcode_bytes_with_opts(
                                    &rest[at..],
                                    crate::value::Encoding::EUC_JP,
                                    stateless,
                                    &undecorated,
                                    store,
                                )?);
                                return Ok(out);
                            };
                            out.extend_from_slice(&rewrite(&rest[..at]).unwrap_or_default());
                            out.extend_from_slice(&replace);
                            rest = &rest[(at + n.max(1)).min(rest.len())..];
                        }
                    }
                    Err(MonorubyErr::undefined_conversion_error(
                        store,
                        undefined_stateless_cell_message(
                            cell,
                            opts.report_src.unwrap_or(src_enc),
                            stateless,
                        ),
                    ))
                }
            };
        }
    }
    // The endianness-less dummies read the other way too: the BOM
    // names the endianness and is consumed, and without one there is
    // nothing to say which end the code units start at, so the source
    // is ill-formed (#1576). `dst_enc` may be the dummy as well — the
    // encode half below writes its own BOM.
    if dummy_wide_target(src_enc).is_some() {
        // No bytes, no character to place: there is no BOM to miss in
        // an empty source, and CRuby's converter is never asked for
        // one (#2814).
        if src_bytes.is_empty() {
            return Ok(vec![]);
        }
        // What the BOM selected is a conversion's source even when
        // it is the destination too (`UTF-16` behind an LE BOM into
        // UTF-16LE): the body is read and written, not handed over,
        // so that pair goes through the pivot instead of the
        // same-encoding paths above.
        let convert = |wide: E, body: &[u8]| {
            let converted = if wide == dst_enc {
                transcode_bytes_with_opts(body, wide, E::UTF8, opts, store).and_then(|pivot| {
                    transcode_bytes_with_opts(&pivot, E::UTF8, dst_enc, opts, store)
                })
            } else {
                transcode_bytes_with_opts(body, wide, dst_enc, opts, store)
            };
            converted.map_err(|err| transcode::error_on_dummy_wide(err, wide, src_enc))
        };
        let Some((wide, rest)) = dummy_wide_source(src_enc, src_bytes) else {
            if opts.invalid_replace {
                // `invalid: :replace` goes on looking: every code
                // unit in front of a BOM is an ill-formed sequence of
                // its own, and what follows the BOM is read by it
                // (#2858).
                let (wide, marked) = transcode::dummy_wide_without_bom(src_enc, src_bytes);
                return convert(wide, &marked);
            }
            return Err(invalid_byte_sequence(store, src_enc, dst_enc, src_bytes));
        };
        return convert(wide, rest);
    }
    // EUC-JP ↔ Shift_JIS needs no pivot: CRuby maps the shared JIS
    // X 0208 plane cell to cell, which reaches the cells its own
    // tables have no Unicode home for (#1460).
    if let Some(from_euc) = jis_direct_from_euc(src_enc, dst_enc)
        && !opts.has_newline()
    {
        let (out, stop) = jis_direct_all(src_bytes, from_euc, opts, src_enc, dst_enc, store);
        return match stop {
            None => Ok(out),
            Some((at, _n, true)) => Err(invalid_byte_sequence(
                store,
                src_enc,
                dst_enc,
                &src_bytes[at..],
            )),
            Some((at, n, false)) => {
                // Named against the two encodings themselves — this
                // conversion has no pivot to name.
                let cell = &src_bytes[at..(at + n).min(src_bytes.len())];
                Err(MonorubyErr::undefined_conversion_error(
                    store,
                    format!(
                        "{} from {} to {}",
                        quote_error_bytes(cell),
                        src_enc.name(),
                        dst_enc.name()
                    ),
                ))
            }
        };
    }
    // Fast path: 7-bit content + an ascii-compatible source copies
    // through unchanged into any byte-oriented destination. Covers the
    // "BINARY ASCII → UTF-8" and "UsAscii → X" cases (encoding_rs's
    // `us-ascii` → `windows-1252` mapping isn't what CRuby does, and
    // BINARY isn't a real encoding_rs encoding) and the dummy
    // destinations CRuby has no generic converter for (Emacs-Mule,
    // UTF-7, …): 7-bit content is valid in all of them, so `encode`
    // succeeds even though `Encoding::Converter.new` would raise.
    // We require the *source* to be ASCII-compatible — `Iso2022Jp`
    // looks like 7-bit input on the wire (it's a 7-bit encoding), but
    // its bytes carry ESC sequences that change interpretation, so the
    // identity copy would silently retag escape codes as ASCII
    // characters. UTF-7 is excluded on the other side for the same
    // reason: it re-spells `+` as `+-`, so 7-bit text is not a copy
    // there, and CRuby — which ships no UTF-7 converter at all —
    // answers `ConverterNotFoundError` even for `"ab"` (#1471).
    // A byte of 0x80 or above is not US-ASCII at all, so it is a
    // malformed sequence rather than a character with no cell — and
    // the fast paths below would otherwise hand it through (#1596).
    // A conversion to its own encoding runs no converter, so CRuby
    // leaves those bytes alone and so does this.
    if src_enc == E::UsAscii
        && src_enc != dst_enc
        && !opts.invalid_replace
        && !src_bytes.is_ascii()
    {
        return Err(invalid_byte_sequence(store, src_enc, dst_enc, src_bytes));
    }
    // IBM037 is a permutation of Latin-1 with nothing in ASCII's
    // place, so it takes no fast path in either direction: the way in
    // is the table and then UTF-8's own conversion, the way out is
    // UTF-8's own conversion and then the table (#1530).
    if is_ibm037(src_enc) {
        let text = ibm037_to_utf8(src_bytes);
        return transcode_bytes_with_opts(
            text.as_bytes(),
            E::UTF8,
            dst_enc,
            &reporting_as(opts, src_enc),
            store,
        );
    }
    if is_ibm037(dst_enc) {
        // ISO-8859-1's own conversion does the reading, the
        // decorators and the refusals — a malformed source byte is
        // its to report, as CRuby's `convpath` says — and the table
        // is a byte permutation on top (#1584).
        let latin1 = transcode_bytes_with_opts(src_bytes, src_enc, E::Iso8859(1), opts, store)
            .map_err(|e| {
                let (kind, _, _, meta) =
                    stream_convert(src_bytes, src_enc, dst_enc, None, false, opts, store);
                match (kind, meta.message) {
                    (StreamConvertResult::UndefinedConversion, Some(msg)) => {
                        MonorubyErr::undefined_conversion_error(store, msg)
                    }
                    _ => e,
                }
            })?;
        return Ok(latin1_bytes_to_ibm037(&latin1));
    }
    let all_ascii = src_bytes.is_ascii();
    if all_ascii
        && src_enc.is_ascii_compatible()
        && !is_utf16_or_32(dst_enc)
        && !is_utf7(dst_enc)
        && dummy_wide_target(dst_enc).is_none()
    {
        if opts.has_newline() {
            return Ok(apply_newline_bytes(src_bytes, opts));
        }
        return Ok(src_bytes.to_vec());
    }
    // 7-bit content from any ASCII-compatible source (incl. BINARY,
    // which `encoding_rs` doesn't model) widens cleanly into the
    // non-ASCII-compatible UTF-16/UTF-32 targets — every byte is a
    // valid one-codepoint character. `"def".b.encode("utf-32le")`
    // works in CRuby; without this it raised ConverterNotFound.
    if all_ascii && src_enc.is_ascii_compatible() && is_utf16_or_32(dst_enc) {
        let s = std::str::from_utf8(src_bytes).expect("bytes < 0x80 are valid UTF-8");
        if opts.has_newline() {
            return Ok(encode_utf16_32(&opts.apply_newline(s), dst_enc));
        }
        return Ok(encode_utf16_32(s, dst_enc));
    }
    // …and into the endianness-less UTF-16 / UTF-32, behind the BOM
    // their encoder writes. US-ASCII and BINARY have no codec to take
    // the general route below with: `"a".b.encode("UTF-16")`.
    if all_ascii
        && src_enc.is_ascii_compatible()
        && let Some(wide) = dummy_wide_target(dst_enc)
    {
        let s = std::str::from_utf8(src_bytes).expect("bytes < 0x80 are valid UTF-8");
        if opts.has_newline() {
            return Ok(encode_dummy_wide(&opts.apply_newline(s), wide));
        }
        return Ok(encode_dummy_wide(s, wide));
    }
    // BINARY → ascii-compat with non-ASCII bytes is "undef":
    // there's no Unicode for "byte 0x82 in BINARY". A codec-less
    // destination (Emacs-Mule, Big5-UAO, …) is "converter not found"
    // instead — there is no transcoder to be undefined *in*.
    if src_enc == E::Ascii8 && dst_enc.is_ascii_compatible() {
        if matches!(dst_enc, E::NamedByte(_))
            && encoding_to_rs(dst_enc).is_none()
            && single_byte_table(dst_enc).is_none()
        {
            return Err(MonorubyErr::converter_not_found_error(
                store,
                format!(
                    "code converter not found ({} to {})",
                    src_enc.name(),
                    dst_enc.name()
                ),
            ));
        }
        // Everything else falls through to the source-table path,
        // which reports the offending byte and honours
        // `undef: :replace` the way every other byte-per-character
        // source does (#1596).
    }
    // → BINARY. ASCII-8BIT is a byte bucket, not a character encoding:
    // CRuby has no conversion *to* it from any character above U+007F,
    // so every one of them is an `UndefinedConversionError` (the
    // all-ASCII fast path above already handled the content that does
    // convert). `String#b` and `#force_encoding("BINARY")` are the
    // reinterpret-these-bytes operations; `#encode("BINARY")` asks for
    // a conversion, and handing back the decoded pivot's UTF-8 bytes
    // would silently rewrite the caller's EUC-JP bytes as UTF-8.
    // The conversion is the one into US-ASCII under another name: the
    // source is read by the same tables as for every other destination
    // (#2903), and what comes out of them either is ASCII or has no
    // place to go.
    if dst_enc == E::Ascii8
        && !is_utf16_or_32(src_enc)
        && source_byte_table(src_enc).is_none()
        && encoding_to_rs(src_enc).is_none()
        && src_enc != E::UsAscii
    {
        // No decoder for the source: nothing to say about which
        // character is undefined, so the bytes go through as they
        // always did.
        return Ok(src_bytes.to_vec());
    }
    // Decode the source through encoding_rs (UsAscii is decoded as
    // UTF-8 since 7-bit ASCII bytes are identical in both — the
    // all_ascii fast-path above already covered the ASCII-only
    // case, so here we know src has a non-ASCII byte; UsAscii src
    // with non-ASCII content is invalid by definition).
    let (decoded, decode_err): (std::borrow::Cow<str>, bool) = if is_utf16_or_32(src_enc) {
        let (s, e) = decode_utf16_32(src_bytes, src_enc);
        (std::borrow::Cow::Owned(s), e)
    } else if let Some(table) = source_byte_table(src_enc) {
        // A table encoding has a character for every byte it assigns
        // one to, so no byte sequence in it is *invalid* — but a cell
        // the encoding leaves unassigned has no character to convert,
        // which is an undefined conversion.
        let decoded = if opts.undef_replace {
            table_decode_lossy(src_bytes, table, &opts.replace_str(dst_enc))
        } else {
            match table_decode(src_bytes, table) {
                Ok(s) => s,
                Err((at, b)) => {
                    encode_hop_first(src_bytes, at, src_enc, dst_enc, opts, store)?;
                    return Err(MonorubyErr::undefined_conversion_error(
                        store,
                        undefined_byte_message(b, src_enc, dst_enc),
                    ));
                }
            }
        };
        (std::borrow::Cow::Owned(decoded), false)
    } else if src_enc == E::UsAscii && opts.invalid_replace {
        let out = usascii_decode_lossy(src_bytes, &opts.replace_str(dst_enc));
        (std::borrow::Cow::Owned(out), false)
    } else {
        let src_rs = match encoding_to_rs(src_enc) {
            Some(s) => s,
            None if src_enc == E::UsAscii => {
                return Err(invalid_byte_sequence(store, src_enc, dst_enc, src_bytes));
            }
            None if src_enc == E::Ascii8 => {
                // BINARY with an 8-bit byte has no defined conversion
                // to a real codec: CRuby reports the first offending
                // byte as an UndefinedConversionError, spelling out the
                // UTF-8 pivot for non-UTF-8 destinations.
                let bad = src_bytes.iter().copied().find(|b| *b >= 0x80).unwrap_or(0);
                let msg = if dst_enc == E::UTF8 {
                    format!("\"\\x{bad:02X}\" from ASCII-8BIT to UTF-8")
                } else {
                    format!(
                        "\"\\x{bad:02X}\" to UTF-8 in conversion from ASCII-8BIT to UTF-8 to {}",
                        dst_enc.name()
                    )
                };
                return Err(MonorubyErr::undefined_conversion_error(store, msg));
            }
            None => {
                return Err(MonorubyErr::converter_not_found_error(
                    store,
                    format!(
                        "code converter not found ({} to {})",
                        src_enc.name(),
                        dst_enc.name()
                    ),
                ));
            }
        };
        // EUC-JP goes through our own wrapper: `encoding_rs`'s is
        // WHATWG's, which disagrees with CRuby on eight cells and
        // accepts the NEC/IBM rows CRuby has no table for.
        if let Some(fx) = jp_fixup(src_enc) {
            let repl = opts.undef_replace.then(|| opts.replace_str(dst_enc));
            let d = jp_decode(fx, src_bytes, repl.as_deref());
            if let Some(cell) = d.unmapped {
                // A well-formed cell with no character: an undefined
                // conversion, which `invalid: :replace` does not cover.
                encode_hop_first(
                    src_bytes,
                    d.unmapped_at.unwrap_or(0),
                    src_enc,
                    dst_enc,
                    opts,
                    store,
                )?;
                return Err(MonorubyErr::undefined_conversion_error(
                    store,
                    undefined_cell_message(&cell, opts.report_src.unwrap_or(src_enc), dst_enc),
                ));
            }
            (d.text, d.had_invalid)
        } else {
            let repl = opts.undef_replace.then(|| opts.replace_str(dst_enc));
            let d = cell_decode(src_enc, src_rs, None, src_bytes, repl.as_deref());
            // A malformed run *before* the cell is what CRuby reports,
            // unless it is being substituted: `"\x8A\x8F\xA1"` in Big5
            // is `"\x8A"` followed by `"\x8F"`, and the cell `8F A1`
            // after it, which the table has no character for, comes
            // second.
            let invalid_first = !opts.invalid_replace
                && d.had_invalid
                && d.invalid_at
                    .zip(d.unmapped_at)
                    .is_some_and(|(invalid, unmapped)| invalid < unmapped);
            if let Some(cell) = d.unmapped
                && !invalid_first
            {
                encode_hop_first(
                    src_bytes,
                    d.unmapped_at.unwrap_or(0),
                    src_enc,
                    dst_enc,
                    opts,
                    store,
                )?;
                return Err(MonorubyErr::undefined_conversion_error(
                    store,
                    undefined_cell_message(&cell, opts.report_src.unwrap_or(src_enc), dst_enc),
                ));
            }
            (d.text, d.had_invalid)
        }
    };
    if decode_err && !opts.invalid_replace {
        return Err(invalid_byte_sequence(store, src_enc, dst_enc, src_bytes));
    }
    // `invalid: :replace`: the bytes `encoding_rs` turned into U+FFFD
    // are replaced with the *destination's* replacement string here.
    // Carrying U+FFFD into the encode half would make the invalid
    // sequence come back out as an *undefined* conversion (CRuby
    // substitutes at the point of the invalid bytes instead).
    let decoded: std::borrow::Cow<str> = if decode_err && opts.invalid_replace {
        let replace = opts.replace_str(dst_enc);
        if replace == "\u{FFFD}" {
            decoded
        } else {
            std::borrow::Cow::Owned(decoded.replace('\u{FFFD}', &replace))
        }
    } else {
        decoded
    };
    // Newline decorators run on the decoded text, between the decode
    // and encode halves.
    let decoded: std::borrow::Cow<str> = if opts.has_newline() {
        std::borrow::Cow::Owned(opts.apply_newline(&decoded))
    } else {
        decoded
    };
    // The endianness-less dummy UTF-16 / UTF-32: CRuby's encoder emits a
    // BOM followed by the big-endian form.
    if let Some(wide) = dummy_wide_target(dst_enc) {
        return Ok(encode_dummy_wide(&decoded, wide));
    }
    // UsAscii destination: only ASCII characters are representable.
    // Non-ASCII content raises UndefinedConversionError unless
    // `undef: :replace` was given (in which case we substitute).
    // BINARY is the same destination to a converter.
    if dst_enc == E::UsAscii || dst_enc == E::Ascii8 {
        if !decoded.chars().all(|c| c.is_ascii()) {
            if !opts.undef_replace {
                let bad = decoded.chars().find(|c| !c.is_ascii()).unwrap();
                return Err(MonorubyErr::undefined_conversion_error(
                    store,
                    undefined_char_message(bad, opts.report_src.unwrap_or(src_enc), dst_enc),
                ));
            }
            let replace = opts.replace_str(dst_enc);
            let mut out = String::with_capacity(decoded.len());
            for c in decoded.chars() {
                if c.is_ascii() {
                    out.push(c);
                } else {
                    out.push_str(&replace);
                }
            }
            return Ok(out.into_bytes());
        }
        return Ok(decoded.into_owned().into_bytes());
    }
    // UTF-16/UTF-32 destination: every Unicode scalar value is
    // representable, so there is no undefined-conversion case.
    if is_utf16_or_32(dst_enc) {
        return Ok(encode_utf16_32(&decoded, dst_enc));
    }
    // Single-byte-table destination (IBM437 &c.): encode via the
    // reverse table, honoring `undef: :replace`.
    if let Some(table) = single_byte_table(dst_enc) {
        return match table_encode(&decoded, table) {
            Ok(v) => Ok(v),
            Err(bad) if !opts.undef_replace => Err(MonorubyErr::undefined_conversion_error(
                store,
                undefined_char_message(bad, opts.report_src.unwrap_or(src_enc), dst_enc),
            )),
            Err(_) => {
                let replace = opts.replace_str(dst_enc);
                let mut out = Vec::with_capacity(decoded.len());
                for c in decoded.chars() {
                    let mut buf = [0u8; 4];
                    match table_encode(c.encode_utf8(&mut buf), table) {
                        Ok(v) => out.extend_from_slice(&v),
                        Err(_) => match table_encode(&replace, table) {
                            Ok(r) => out.extend_from_slice(&r),
                            Err(_) => out.push(b'?'),
                        },
                    }
                }
                Ok(out)
            }
        };
    }
    // The CJK tables are the same story: the codec writes cells the
    // destination does not have and reads others differently, so the
    // characters go through CRuby's table one at a time (#1544).
    if let Some(tab) = cell_table(dst_enc)
        && let Some(dst_rs) = encoding_to_rs(dst_enc)
    {
        let mut out: Vec<u8> = Vec::with_capacity(decoded.len());
        for c in decoded.chars() {
            match table_cell_encode(tab, dst_rs, c) {
                Some(b) => out.extend_from_slice(&b),
                None if opts.undef_replace => {
                    let replace = opts.replace_str(dst_enc);
                    for r in replace.chars() {
                        if let Some(b) = table_cell_encode(tab, dst_rs, r) {
                            out.extend_from_slice(&b);
                        }
                    }
                }
                None => {
                    return Err(MonorubyErr::undefined_conversion_error(
                        store,
                        undefined_char_message(c, opts.report_src.unwrap_or(src_enc), dst_enc),
                    ));
                }
            }
        }
        return Ok(out);
    }
    // EUC-JP has a second plane `encoding_rs` will not write, and
    // both Japanese codecs need the table corrections; go through the
    // encoder that knows about them.
    if let Some(fx) = jp_fixup(dst_enc) {
        match jp_encode(fx, &decoded) {
            Ok(v) => return Ok(v),
            Err(bad) if !opts.undef_replace => {
                return Err(MonorubyErr::undefined_conversion_error(
                    store,
                    undefined_char_message(bad, opts.report_src.unwrap_or(src_enc), dst_enc),
                ));
            }
            Err(_) => {
                let replace = opts.replace_str(dst_enc);
                let mut out: Vec<u8> = Vec::with_capacity(decoded.len());
                let mut buf = [0u8; 4];
                for c in decoded.chars() {
                    match jp_encode(fx, c.encode_utf8(&mut buf)) {
                        Ok(v) => out.extend_from_slice(&v),
                        Err(_) => {
                            out.extend_from_slice(&jp_encode(fx, &replace).unwrap_or_default())
                        }
                    }
                }
                return Ok(out);
            }
        }
    }
    let dst_rs = match encoding_to_rs(dst_enc) {
        Some(d) => d,
        None => {
            return Err(MonorubyErr::converter_not_found_error(
                store,
                format!(
                    "code converter not found ({} to {})",
                    src_enc.name(),
                    dst_enc.name()
                ),
            ));
        }
    };
    let (encoded, _, encode_err) = dst_rs.encode(&decoded);
    // A cell the codec wrote that the destination cannot hold counts
    // as no cell at all, so the whole output is walked before it is
    // handed back — one linear pass, and only for the encodings that
    // have a walk (#1544).
    let unholdable = !encode_err && !dst_can_hold(dst_enc, &encoded);
    if encode_err || unholdable {
        if !opts.undef_replace {
            // The character the destination cannot write, not merely
            // the first non-ASCII one: a String can hold plenty of
            // non-ASCII the encoder is perfectly happy with.
            let mut buf = [0u8; 4];
            let bad = decoded
                .chars()
                .find(|c| {
                    let (b, _, ce) = dst_rs.encode(c.encode_utf8(&mut buf));
                    ce || !dst_can_hold(dst_enc, &b)
                })
                .unwrap_or('\0');
            return Err(MonorubyErr::undefined_conversion_error(
                store,
                undefined_char_message(bad, opts.report_src.unwrap_or(src_enc), dst_enc),
            ));
        }
        // `undef: :replace`: walk character by character and substitute
        // anything the destination encoder can't represent. This is
        // O(N*M) but only runs in the slow / replace path.
        let replace = opts.replace_str(dst_enc);
        let mut out: Vec<u8> = Vec::with_capacity(encoded.len());
        for c in decoded.chars() {
            let mut buf = [0u8; 4];
            let s = c.encode_utf8(&mut buf);
            let (chunk, _, ce) = dst_rs.encode(s);
            if ce || !dst_can_hold(dst_enc, &chunk) {
                // Substitute. For the replacement we ALSO need to
                // encode it through the destination encoder so that
                // non-UTF dst encodings get the right bytes.
                let (rchunk, _, _) = dst_rs.encode(&replace);
                out.extend_from_slice(&rchunk);
            } else {
                out.extend_from_slice(&chunk);
            }
        }
        return Ok(out);
    }
    Ok(encoded.into_owned())
}

/// Map a monoruby `Encoding` to the corresponding
/// `encoding_rs::Encoding`. Returns `None` for encodings
/// `encoding_rs` doesn't support (UTF-32, UsAscii — see notes
/// below) so the caller can decide whether to fast-path them or
/// raise `Encoding::ConverterNotFoundError`.
///
/// - `UsAscii`: encoding_rs maps the "us-ascii" label to
///   `windows-1252`, which differs in the 0x80..0x9F range. We
///   intentionally return `None` and let `transcode_bytes`
///   handle UsAscii specially (only valid for 7-bit content,
///   in which case the bytes pass through unchanged).
/// - `Ascii8` (BINARY): no transcoding semantics — bytes pass
///   through unchanged for ASCII-only content; otherwise
///   `encode` raises `UndefinedConversionError` per CRuby.
/// - UTF-32: encoding_rs does not support it; we raise
///   `ConverterNotFoundError`.
/// UTF-7, the one encoding CRuby names but ships no converter for in
/// either direction — `"ab".encode("UTF-7")` is a
/// `ConverterNotFoundError` where every other dummy encoding converts
/// its 7-bit content (#1471).
fn is_utf7(enc: crate::value::Encoding) -> bool {
    matches!(enc, crate::value::Encoding::Other(0))
}

/// The table corrections for an encoding, or `None` for one
/// `encoding_rs` already answers CRuby's way.
/// Walks a whole buffer through [`jis_direct_one`], honouring
/// `invalid:` / `undef: :replace`. Stops at the first refusal it
/// cannot replace, returning what converted, where it stopped, and
/// whether the character was ill-formed or merely homeless.
fn jis_direct_all(
    bytes: &[u8],
    from_euc: bool,
    opts: &TranscodeOpts,
    src_enc: crate::value::Encoding,
    dst_enc: crate::value::Encoding,
    store: &Store,
) -> (Vec<u8>, Option<(usize, usize, bool)>) {
    let mut out = Vec::with_capacity(bytes.len());
    let mut at = 0;
    while at < bytes.len() {
        match jis_direct_one(&bytes[at..], from_euc) {
            JisCell::Cell(b, n) => {
                out.extend_from_slice(&b);
                at += n;
            }
            JisCell::Undefined(n) if opts.undef_replace => {
                out.extend_from_slice(&opts.replace_bytes(dst_enc, store));
                at += n;
            }
            JisCell::Invalid(n) if opts.invalid_replace => {
                out.extend_from_slice(&opts.replace_bytes(dst_enc, store));
                // The bytes read to disprove the sequence are read
                // again rather than swallowed with it, so the walk
                // decides how far the malformed run reaches — the
                // same answer the raising path gets.
                at += first_bad_sequence(src_enc, &bytes[at..])
                    .map(|(err, _, _)| err.len().max(1))
                    .unwrap_or(n);
            }
            JisCell::Undefined(n) => return (out, Some((at, n, false))),
            JisCell::Invalid(n) => return (out, Some((at, n, true))),
        }
    }
    (out, None)
}

/// CRuby's `UndefinedConversionError` message for a source cell with
/// no character, spelling out the UTF-8 pivot for a non-UTF-8
/// destination exactly as the BINARY path above does.
fn undefined_cell_message(
    cell: &[u8],
    src_enc: crate::value::Encoding,
    dst_enc: crate::value::Encoding,
) -> String {
    // The same rendering every other quoted run gets: a printable
    // trail byte is printed, not escaped (#1607).
    let quoted = quote_error_bytes(cell);
    // A source on one of the JIS lines reaches UTF-8 through its
    // line, and CRuby names every hop of it (#1609).
    if let Some(chain) = jis_family_chain(src_enc, dst_enc)
        && chain.contains(&crate::value::Encoding::UTF8)
    {
        return format!(
            "{quoted} to UTF-8 in conversion from {}",
            chain_names(&chain)
        );
    }
    if dst_enc == crate::value::Encoding::UTF8 {
        format!("{quoted} from {} to UTF-8", src_enc.name())
    } else {
        format!(
            "{quoted} to UTF-8 in conversion from {} to UTF-8 to {}",
            src_enc.name(),
            dst_enc.name()
        )
    }
}

/// CRuby's `UndefinedConversionError` message for a character the
/// destination has no cell for.
///
/// A UTF-8(-compatible) source converts in one hop and is reported as
/// `U+3042 from UTF-8 to EUC-JP`; anything else runs through the UTF-8
/// pivot, and CRuby then spells the whole chain out —
/// `U+3042 to IBM437 in conversion from EUC-JP to UTF-8 to IBM437`.
/// [`undefined_char_message`] for a *byte* the source encoding assigns
/// a character to that Unicode has nowhere to put — ISO-8859-11's eight
/// unassigned Thai cells are the only ones here. CRuby quotes the byte
/// where it would otherwise name a codepoint.
/// A source cell with no character, at `at`, is reported only when
/// everything before it converts: a character the destination has no
/// cell for, earlier in the string, is what CRuby reports — the
/// encode hop gets first refusal, as it does in the stream (#1611).
fn encode_hop_first(
    src_bytes: &[u8],
    at: usize,
    src_enc: crate::value::Encoding,
    dst_enc: crate::value::Encoding,
    opts: &TranscodeOpts,
    store: &Store,
) -> Result<()> {
    if at == 0 || at > src_bytes.len() {
        return Ok(());
    }
    transcode_bytes_with_opts(&src_bytes[..at], src_enc, dst_enc, opts, store).map(|_| ())
}

fn undefined_byte_message(
    b: u8,
    src_enc: crate::value::Encoding,
    dst_enc: crate::value::Encoding,
) -> String {
    let quoted = quote_error_bytes(&[b]);
    // Worded with the encodings' own names; the error constructor
    // respells them as the transcoders do (`canonical_econv_message`).
    if dst_enc == crate::value::Encoding::UTF8 {
        format!("{quoted} from {} to {}", src_enc.name(), dst_enc.name())
    } else {
        format!(
            "{quoted} to UTF-8 in conversion from {} to UTF-8 to {}",
            src_enc.name(),
            dst_enc.name()
        )
    }
}

/// The ASCII-compatible text a conversion into `dst` passes through
/// last, when `dst`'s own transcoder is an encoder out of such text:
/// UTF-8 for the UTF-16 / UTF-32 forms, the stateless form for the
/// encodings that write escape sequences. `None` for a destination
/// that is ASCII-compatible itself.
pub(crate) fn insert_text_encoding(dst: crate::value::Encoding) -> Option<crate::value::Encoding> {
    if is_utf16_or_32(dst) || dummy_wide_target(dst).is_some() {
        return Some(crate::value::Encoding::UTF8);
    }
    jis_wrapper(dst).map(|w| w.inner)
}

/// Whether `bytes` is a source on one of the JIS lines (ISO-2022-JP
/// and its relatives, and their stateless forms) with a malformed run
/// in it: the sources `transcode_bytes_with_opts` converts run by run
/// under `invalid: :replace`.
fn broken_jis_line_source(enc: crate::value::Encoding, bytes: &[u8]) -> bool {
    if let Some(w) = jis_wrapper(enc) {
        return (w.read)(bytes, None).is_err();
    }
    if enc == stateless_kddi_enc() {
        return kddi_read(bytes).2 < bytes.len();
    }
    stateless_iso2022jp(enc).is_some() && crate::value::stateless_iso2022jp_to_eucjp(bytes).is_err()
}

/// [`wrapper_dst_undefined`] for the single-shot transcoder: the
/// inner conversion's error, re-worded from a streamed run of the
/// same bytes when it is a character the inner encoding refused.
fn wrapper_dst_error(
    e: MonorubyErr,
    src_bytes: &[u8],
    src_enc: crate::value::Encoding,
    dst_enc: crate::value::Encoding,
    w: JisWrapper,
    opts: &TranscodeOpts,
    store: &Store,
) -> MonorubyErr {
    // Only a character that was refused is worded here: malformed
    // bytes are the source's, and are reported as they were found
    // (with `undef: :replace` they are all there is to report).
    if !transcode::is_econv_error(store, &e, "UndefinedConversionError") {
        return e;
    }
    let (kind, _, _, mut meta) =
        stream_convert(src_bytes, src_enc, w.inner, None, false, opts, store);
    if !matches!(kind, StreamConvertResult::UndefinedConversion) {
        return e;
    }
    wrapper_dst_undefined(&mut meta, opts.report_src.unwrap_or(src_enc), dst_enc, w);
    match meta.message {
        Some(msg) => MonorubyErr::undefined_conversion_error(store, msg),
        None => e,
    }
}

/// How much of `inner` bytes read as whole sequences of their own —
/// stateless-ISO-2022-JP by its transcoder's walk, an EUC-JP variant
/// by its own.
fn inner_good_prefix(inner: crate::value::Encoding, bytes: &[u8]) -> usize {
    if inner == stateless_kddi_enc() {
        return kddi_read(bytes).2;
    }
    if stateless_iso2022jp(inner).is_some() {
        return stateless_good_prefix(bytes);
    }
    let Some((_, precise)) = conversion_walker(inner) else {
        return bytes.len();
    };
    let mut at = 0;
    while at < bytes.len() {
        match precise(bytes, at) {
            crate::value::PreciseLen::Char(n) if n > 0 => at += n,
            _ => break,
        }
    }
    at
}

/// The first character of `src_bytes` that EUC-JP has no cell for, so
/// the chain message can name it. `None` when the source cannot even
/// be read, in which case the inner error stands as it is.
fn first_char_eucjp_refuses(
    src_bytes: &[u8],
    src_enc: crate::value::Encoding,
    store: &Store,
) -> Option<char> {
    let utf8 = if src_enc == crate::value::Encoding::UTF8 {
        src_bytes.to_vec()
    } else {
        transcode_bytes_with_opts(
            src_bytes,
            src_enc,
            crate::value::Encoding::UTF8,
            &TranscodeOpts::default(),
            store,
        )
        .ok()?
    };
    let mut buf = [0u8; 4];
    String::from_utf8(utf8).ok()?.chars().find(|c| {
        transcode_bytes_with_opts(
            c.encode_utf8(&mut buf).as_bytes(),
            crate::value::Encoding::UTF8,
            crate::value::Encoding::EUC_JP,
            &TranscodeOpts::default(),
            store,
        )
        .is_err()
    })
}

/// The EUC-JP form of what stands in front of `refused` (the first
/// character EUC-JP has no cell for), when stateless-ISO-2022-JP has
/// no cell for something in it: the later hop's refusal of an earlier
/// character is the one CRuby reports.
fn eucjp_stateless_refuses_before(
    src_bytes: &[u8],
    src_enc: crate::value::Encoding,
    refused: char,
    store: &Store,
) -> Option<Vec<u8>> {
    let utf8 = if src_enc == crate::value::Encoding::UTF8 {
        src_bytes.to_vec()
    } else {
        transcode_bytes_with_opts(
            src_bytes,
            src_enc,
            crate::value::Encoding::UTF8,
            &TranscodeOpts::default(),
            store,
        )
        .ok()?
    };
    let text = String::from_utf8(utf8).ok()?;
    let head = &text[..text.find(refused)?];
    let eucjp = transcode_bytes_with_opts(
        head.as_bytes(),
        crate::value::Encoding::UTF8,
        crate::value::Encoding::EUC_JP,
        &TranscodeOpts::default(),
        store,
    )
    .ok()?;
    (crate::value::eucjp_to_stateless_iso2022jp(&eucjp).is_err()
        || transcode::jis_refused_control(&eucjp).is_some())
    .then_some(eucjp)
}

/// A character that reached EUC-JP and has no stateless-ISO-2022-JP
/// cell: half-width katakana (`0x8E` + a byte) or JIS X 0212 (`0x8F`
/// + a cell), the two forms ISO-2022-JP cannot spell either.
///
/// The failing hop is EUC-JP → stateless, so CRuby quotes the *EUC-JP
/// bytes* rather than naming a codepoint, and spells the chain unless
/// the source was EUC-JP itself — in which case there is only the one
/// hop to name (#1600).
fn undefined_stateless_cell_message(
    eucjp_cell: &[u8],
    src_enc: crate::value::Encoding,
    dst_enc: crate::value::Encoding,
) -> String {
    let bytes = quote_error_bytes(eucjp_cell);
    if src_enc == crate::value::Encoding::EUC_JP {
        format!("{bytes} from EUC-JP to {}", dst_enc.name())
    } else {
        // Every hop the source takes to get to EUC-JP is named, the
        // UTF-8 pivot included (#2668).
        format!(
            "{bytes} to {} in conversion from {}",
            dst_enc.name(),
            transcode::conversion_chain(src_enc, dst_enc)
        )
    }
}

fn undefined_char_message(
    c: char,
    src_enc: crate::value::Encoding,
    dst_enc: crate::value::Encoding,
) -> String {
    // Worded with the encodings' own names; the error constructor
    // respells them as the transcoders do (`canonical_econv_message`).
    // The short form is for a conversion that really is one hop, so
    // the source has to *be* the pivot — `UTF8-MAC` is UTF-8
    // compatible and still a step of its own (#1609).
    if src_enc == crate::value::Encoding::UTF8 || src_enc == crate::value::Encoding::UsAscii {
        format!(
            "U+{:04X} from {} to {}",
            c as u32,
            src_enc.name(),
            dst_enc.name()
        )
    } else {
        format!(
            "U+{:04X} to {} in conversion from {} to {}",
            c as u32,
            dst_enc.name(),
            pivot_chain(src_enc),
            dst_enc.name()
        )
    }
}

/// A US-ASCII source decoded with `invalid: :replace`.
///
/// US-ASCII has no `encoding_rs` codec here, no single-byte table and
/// no `mbc_walker`, so none of the three paths that honour `invalid:`
/// covered it and a byte above 0x7F raised whatever the caller had
/// asked for (#1570). Its walk needs none of them: every byte below
/// 0x80 is its own character and every byte at or above it is one
/// ill-formed byte.
fn usascii_decode_lossy(src_bytes: &[u8], repl: &str) -> String {
    let mut out = String::with_capacity(src_bytes.len());
    for &b in src_bytes {
        if b < 0x80 {
            out.push(b as char);
        } else {
            out.push_str(repl);
        }
    }
    out
}

/// Byte-level [`TranscodeOpts::apply_newline`], sound for any
/// ASCII-compatible encoding (no multibyte sequence contains the 0x0A /
/// 0x0D bytes in those encodings).
pub(crate) fn apply_newline_bytes(bytes: &[u8], opts: &TranscodeOpts) -> Vec<u8> {
    let mut out = Vec::with_capacity(bytes.len());
    let mut i = 0;
    while i < bytes.len() {
        let b = bytes[i];
        if (opts.universal_newline || opts.lf_newline) && b == b'\r' {
            // CRLF or bare CR → LF.
            if bytes.get(i + 1) == Some(&b'\n') {
                i += 1;
            }
            out.push(b'\n');
        } else if b == b'\n' && opts.crlf_newline {
            out.extend_from_slice(b"\r\n");
        } else if b == b'\n' && opts.cr_newline {
            out.push(b'\r');
        } else {
            out.push(b);
        }
        i += 1;
    }
    out
}

/// `src_bytes` as UTF-8, on the way to a destination whose codec is
/// UTF-8's with a rewrite after it (`UTF8-MAC`, CESU-8).
///
/// The pivot conversion is the ordinary pipeline with UTF-8 as its
/// destination; what this adds is `dst_enc`'s share of the *reporting*.
/// A source that is already UTF-8 converts by doing nothing, so nothing
/// would otherwise notice that its bytes are broken — CRuby raises
/// there, naming the destination the caller asked for. And an
/// `UndefinedConversionError` out of the pivot is a two-hop failure to
/// CRuby, which spells both hops.
/// One hop of a carrier-to-carrier conversion: read the bytes in the
/// hop's source base, rewrite what its table names, write them in the
/// destination base. `src_enc` and `dst_enc` are the conversion's own
/// ends, which is what an error message names (#1573).
#[allow(clippy::too_many_arguments)]
fn carrier_hop(
    bytes: &[u8],
    from: crate::value::Encoding,
    to: crate::value::Encoding,
    src_enc: crate::value::Encoding,
    dst_enc: crate::value::Encoding,
    opts: &TranscodeOpts,
    store: &Store,
) -> Result<Vec<u8>> {
    let from_base = carrier_base(from).expect("a carrier has a base");
    let to_base = carrier_base(to).expect("a carrier has a base");
    let text = if from_base == crate::value::Encoding::UTF8 {
        std::str::from_utf8(bytes)
            .map_err(|_| invalid_byte_sequence(store, src_enc, dst_enc, bytes))?
            .to_string()
    } else {
        let utf8 = crate::value::Encoding::UTF8;
        let plain = TranscodeOpts::default();
        let pivot = match transcode_bytes_with_opts(bytes, from_base, utf8, &plain, store) {
            Ok(pivot) => pivot,
            // A cell with no character in it is this hop's to refuse,
            // and so this hop's to replace (#2902).
            Err(e)
                if opts.undef_replace
                    && transcode::is_econv_error(store, &e, "UndefinedConversionError") =>
            {
                let Some((_, precise)) = conversion_walker(from_base) else {
                    return Err(e);
                };
                let replace = opts.replace_str(dst_enc);
                let mut out = Vec::with_capacity(bytes.len());
                let mut at = 0;
                while at < bytes.len() {
                    let n = match precise(bytes, at) {
                        crate::value::PreciseLen::Char(n) if n > 0 => n,
                        _ => return Err(e),
                    };
                    match transcode_bytes_with_opts(
                        &bytes[at..at + n],
                        from_base,
                        utf8,
                        &plain,
                        store,
                    ) {
                        Ok(piece) => out.extend_from_slice(&piece),
                        Err(_) => out.extend_from_slice(replace.as_bytes()),
                    }
                    at += n;
                }
                out
            }
            Err(mut e) => {
                // The cell was read by the carrier's own hop, whatever
                // table stands behind it.
                let base_hop = format!(" from {} to UTF-8", from_base.name());
                if let Some(what) = e.message().strip_suffix(&base_hop) {
                    let hop = format!("{what} from {} to {}", from.name(), to.name());
                    e.set_msg(transcode::canonical_econv_message(hop));
                }
                return Err(e);
            }
        };
        String::from_utf8(pivot)
            .map_err(|_| invalid_byte_sequence(store, src_enc, dst_enc, bytes))?
    };
    // Crossing a vendor's two forms, only its own emoji go by the
    // table; everything else is Unicode's to carry, and the base
    // tables have things to say about it — the `SJIS-*` encoders
    // prefer the NEC-selected row for the 383 characters Windows-31J
    // has two cells for. So that hop is the ordinary conversion with
    // the table standing in for the emoji Unicode cannot hold.
    if carrier_vendor(from) == carrier_vendor(to) {
        let table = carrier_pair(from, to);
        let mut out: Vec<u8> = Vec::with_capacity(bytes.len());
        for c in text.chars() {
            let piece = match table.and_then(|t| t.maps(&[c])) {
                Some(Some(spelled)) => {
                    let s: String = spelled.into_iter().collect();
                    transcode_bytes_with_opts(
                        s.as_bytes(),
                        crate::value::Encoding::UTF8,
                        to_base,
                        opts,
                        store,
                    )?
                }
                Some(None) => {
                    return Err(MonorubyErr::undefined_conversion_error(
                        store,
                        carrier_hop_refusal(c, from, to),
                    ));
                }
                // `text` is already Unicode, so what is left is the
                // ordinary conversion into the destination form —
                // which is where its own table runs. A refusal there
                // is worded against the conversion that was asked
                // for.
                None => transcode_bytes_with_opts(
                    c.to_string().as_bytes(),
                    crate::value::Encoding::UTF8,
                    to,
                    &reporting_as(opts, src_enc),
                    store,
                )
                .or_else(|e| {
                    if opts.undef_replace {
                        Ok(opts.replace_bytes(dst_enc, store))
                    } else {
                        Err(e)
                    }
                })?,
            };
            out.extend_from_slice(&piece);
        }
        return Ok(out);
    }
    let spelled = match carrier_pair(from, to) {
        None => text,
        Some(table) => match carrier_to_carrier(&text, table) {
            Ok(spelled) => spelled,
            Err(c) if opts.undef_replace => {
                let replace = opts.replace_str(dst_enc);
                let mut out = String::with_capacity(text.len());
                for c in text.chars() {
                    match carrier_to_carrier(&c.to_string(), table) {
                        Ok(piece) => out.push_str(&piece),
                        Err(_) => out.push_str(&replace),
                    }
                }
                let _ = c;
                out
            }
            Err(c) => {
                return Err(MonorubyErr::undefined_conversion_error(
                    store,
                    carrier_hop_refusal(c, from, to),
                ));
            }
        },
    };
    if to_base == crate::value::Encoding::UTF8 {
        Ok(spelled.into_bytes())
    } else {
        transcode_bytes_with_opts(
            spelled.as_bytes(),
            crate::value::Encoding::UTF8,
            to_base,
            opts,
            store,
        )
    }
}

/// An emoji the next carrier has no counterpart for. The hop reads
/// the vendor's `UTF8-*` form, not UTF-8, so the character is quoted
/// as its bytes, and the hop is the one named:
/// `"\xEE\x9C\xB5" to UTF8-SoftBank in conversion from SJIS-DOCOMO
/// to UTF8-DOCOMO to UTF8-SoftBank to SJIS-SoftBank` once
/// `name_whole_chain` has put the hop into the conversion it is part
/// of (#2902).
fn carrier_hop_refusal(
    c: char,
    from: crate::value::Encoding,
    to: crate::value::Encoding,
) -> String {
    let mut buf = [0u8; 4];
    format!(
        "{} from {} to {}",
        quote_error_bytes(c.encode_utf8(&mut buf).as_bytes()),
        from.name(),
        to.name()
    )
}

/// The error of the text in front of `refused`, a character of
/// `src_bytes` that the source's own hop has no Unicode for.
///
/// CRuby converts as a stream, so of two characters refused at
/// different hops the one that comes first in the text is the error,
/// whichever hop refuses it: `"a\u3042"` and an emoji in SJIS-DoCoMo,
/// to US-ASCII, is `U+3042 to US-ASCII`, not the emoji that comes
/// after it. A conversion of the whole text per hop meets the emoji
/// first, so the text in front of it is asked on its own (#2902).
fn refused_earlier(
    src_bytes: &[u8],
    refused: &[u8],
    src_enc: crate::value::Encoding,
    dst_enc: crate::value::Encoding,
    opts: &TranscodeOpts,
    store: &Store,
) -> Option<MonorubyErr> {
    let at = if let crate::value::Encoding::Utf8(_) = src_enc {
        std::str::from_utf8(src_bytes)
            .ok()?
            .find(std::str::from_utf8(refused).ok()?)?
    } else {
        let (_, precise) = conversion_walker(src_enc)?;
        let mut at = 0;
        while at < src_bytes.len() && !src_bytes[at..].starts_with(refused) {
            match precise(src_bytes, at) {
                crate::value::PreciseLen::Char(n) if n > 0 => at += n,
                _ => return None,
            }
        }
        at
    };
    if at == 0 {
        return None;
    }
    transcode_bytes_with_opts(&src_bytes[..at], src_enc, dst_enc, opts, store).err()
}

/// An `SJIS-*` carrier source read as Unicode.
///
/// The walk is Windows-31J's, and each two-byte cell is asked of the
/// carrier's table first: it reads a block of them as its own emoji
/// and holds no character at all for another block, both of which
/// Windows-31J reads as private-use characters. Everything else is
/// Windows-31J's own reading. `Err(Some(cell))` is a cell the carrier
/// does not hold; `Err(None)` is a byte sequence the walk itself
/// rejects, which the caller reports as it reports any other (#1573).
fn carrier_sjis_to_unicode(
    bytes: &[u8],
    table: &'static SjisCarrier,
    store: &Store,
) -> std::result::Result<String, Option<u16>> {
    let base = crate::value::Encoding::Sjis(crate::value::WINDOWS_31J);
    let mut out = String::with_capacity(bytes.len());
    let mut at = 0;
    while at < bytes.len() {
        let b = bytes[at];
        if b < 0x80 {
            out.push(b as char);
            at += 1;
            continue;
        }
        let width = match crate::value::sjis_precise_len(bytes, at) {
            crate::value::PreciseLen::Char(n) => n,
            _ => return Err(None),
        };
        if width == 2 {
            let cell = ((bytes[at] as u16) << 8) | bytes[at + 1] as u16;
            if table.unreadable(cell) {
                return Err(Some(cell));
            }
            if let Some(cs) = table.reads(cell) {
                out.extend(cs);
                at += 2;
                continue;
            }
        }
        let piece = transcode_bytes_with_opts(
            &bytes[at..at + width],
            base,
            crate::value::Encoding::UTF8,
            &TranscodeOpts::default(),
            store,
        )
        .map_err(|_| Some(((bytes[at] as u16) << 8) | *bytes.get(at + 1).unwrap_or(&0) as u16))?;
        let Ok(text) = String::from_utf8(piece) else {
            return Err(None);
        };
        out.push_str(&text);
        at += width;
    }
    Ok(out)
}

/// Unicode written as an `SJIS-*` carrier: the characters its table
/// names go into the carrier's own cells — its emoji, and the
/// NEC-selected row it prefers where Windows-31J has two cells for one
/// character — and the rest are Windows-31J's to write (#1573).
fn unicode_to_carrier_sjis(
    s: &str,
    table: &'static SjisCarrier,
    store: &Store,
) -> std::result::Result<Vec<u8>, char> {
    let base = crate::value::Encoding::Sjis(crate::value::WINDOWS_31J);
    let mut out: Vec<u8> = Vec::with_capacity(s.len());
    let mut buf = [0u8; 4];
    for c in s.chars() {
        if table.refuses(c) {
            return Err(c);
        }
        if let Some(bytes) = table.writes(c) {
            out.extend_from_slice(&bytes);
            continue;
        }
        let piece = transcode_bytes_with_opts(
            c.encode_utf8(&mut buf).as_bytes(),
            crate::value::Encoding::UTF8,
            base,
            &TranscodeOpts::default(),
            store,
        )
        .map_err(|_| c)?;
        out.extend_from_slice(&piece);
    }
    Ok(out)
}

/// One carrier's text rewritten as another's.
///
/// A conversion with a carrier at each end is a transcoder of its own
/// in CRuby, not a round trip through the pivot: a carrier's emoji
/// converts to the other's even where it has no Unicode meaning at all
/// and so could not have gone through one. Everything the table has no
/// say in keeps its own spelling (#1573).
fn carrier_to_carrier(s: &str, table: &'static CarrierPair) -> std::result::Result<String, char> {
    let cs: Vec<char> = s.chars().collect();
    let mut out = String::with_capacity(s.len());
    let mut at = 0;
    while at < cs.len() {
        // The longer key wins: two of one carrier's characters can be
        // one of another's.
        let mut took = None;
        for n in (1..=CarrierPair::LOOKAHEAD.min(cs.len() - at)).rev() {
            if let Some(answer) = table.maps(&cs[at..at + n]) {
                took = Some((n, answer));
                break;
            }
        }
        match took {
            Some((_, None)) => return Err(cs[at]),
            Some((n, Some(spelled))) => {
                out.extend(spelled);
                at += n;
            }
            None => {
                out.push(cs[at]);
                at += 1;
            }
        }
    }
    Ok(out)
}

/// A `UTF8-*` carrier source read as Unicode: the carrier's own
/// characters mean what its table says, and the rest mean what UTF-8
/// means. `Err` names the first character the carrier holds no meaning
/// for (#1573).
fn carrier_utf8_to_unicode(
    s: &str,
    table: &'static Utf8Carrier,
) -> std::result::Result<String, char> {
    let mut out = String::with_capacity(s.len());
    for c in s.chars() {
        if table.unreadable(c) {
            return Err(c);
        }
        match table.reads(c) {
            Some(cs) => out.extend(cs),
            None => out.push(c),
        }
    }
    Ok(out)
}

/// Unicode written as a `UTF8-*` carrier: the characters its table
/// names become the carrier's own emoji, the rest keep their UTF-8
/// spelling. `Err` names the first character the carrier cannot spell.
fn unicode_to_carrier_utf8(
    s: &str,
    table: &'static Utf8Carrier,
) -> std::result::Result<String, char> {
    let mut out = String::with_capacity(s.len());
    for c in s.chars() {
        if table.refuses(c) {
            return Err(c);
        }
        match table.writes(c) {
            Some(cs) => out.extend(cs),
            None => out.push(c),
        }
    }
    Ok(out)
}

fn to_pivot_for(
    src_bytes: &[u8],
    src_enc: crate::value::Encoding,
    dst_enc: crate::value::Encoding,
    opts: &TranscodeOpts,
    store: &Store,
) -> Result<String> {
    // The inner conversion runs to UTF-8, so left alone it resolves
    // `invalid:` / `undef:`'s default replacement against the *pivot*.
    // That is right for one of these two destinations and not the
    // other, so pin it here rather than letting the recursion decide
    // (#1571).
    let pinned;
    let opts = if opts.replace.is_none() && (opts.invalid_replace || opts.undef_replace) {
        pinned = TranscodeOpts {
            replace: Some(inserted_replacement(dst_enc).to_string()),
            ..opts.clone()
        };
        &pinned
    } else {
        opts
    };
    // A source that is UTF-8 already has no conversion into the pivot,
    // and between an encoding and itself a newline decorator is all
    // that runs: `invalid: :replace` would be left with nothing to act
    // in. Here it is one step of a conversion that does have a
    // transcoder, so the malformed bytes are replaced first and the
    // decorator runs on what that leaves (#2858).
    if src_enc == crate::value::Encoding::UTF8 && opts.invalid_replace && opts.has_newline() {
        let undecorated = TranscodeOpts {
            universal_newline: false,
            crlf_newline: false,
            cr_newline: false,
            lf_newline: false,
            ..opts.clone()
        };
        let scrubbed = transcode_bytes_with_opts(src_bytes, src_enc, src_enc, &undecorated, store)?;
        return match String::from_utf8(scrubbed) {
            Ok(s) => Ok(opts.apply_newline(&s)),
            Err(e) => Err(invalid_byte_sequence(store, src_enc, dst_enc, e.as_bytes())),
        };
    }
    let utf8 = transcode_bytes_with_opts(
        src_bytes,
        src_enc,
        crate::value::Encoding::UTF8,
        opts,
        store,
    )
    .map_err(|e| name_pivot_destination(e, src_enc, dst_enc))?;
    match String::from_utf8(utf8) {
        Ok(s) => Ok(s),
        Err(e) => Err(invalid_byte_sequence(store, src_enc, dst_enc, e.as_bytes())),
    }
}

/// Re-spell a pivot conversion's error for the destination the caller
/// actually named.
///
/// The inner conversion ran to UTF-8, so an undefined source byte was
/// reported as `"\xFF" from ASCII-8BIT to UTF-8` — the one-hop form.
/// With a destination past the pivot the failure is the first of two
/// hops, and CRuby names them both. Everything else (an invalid byte
/// sequence, which names only the *source*) already reads correctly.
fn name_pivot_destination(
    err: MonorubyErr,
    src_enc: crate::value::Encoding,
    dst_enc: crate::value::Encoding,
) -> MonorubyErr {
    let one_hop = format!(" from {} to UTF-8", src_enc.name());
    let Some(quoted) = err.message().strip_suffix(&one_hop) else {
        // A failure further up a chain that ends at the pivot (`"\xEE\x9B\xB1"
        // to UTF-8 in conversion from SJIS-DOCOMO to UTF8-DOCOMO to UTF-8`)
        // names the whole path, so the destination goes on its end.
        if err.message().contains(" in conversion from ") && err.message().ends_with(" to UTF-8") {
            let msg = format!("{} to {}", err.message(), dst_enc.name());
            let mut err = err;
            err.set_msg(msg);
            return err;
        }
        return err;
    };
    let msg = format!(
        "{quoted} to UTF-8 in conversion from {} to UTF-8 to {}",
        src_enc.name(),
        dst_enc.name()
    );
    let mut err = err;
    err.set_msg(msg);
    err
}

/// The bytes a same-encoding `invalid: :replace` substitutes, which
/// is `String#scrub`'s replacement and follows its rule: it has to be
/// *compatible with the receiver*, not spellable in some destination,
/// and what goes into the string is its own bytes (#1599).
///
/// An ASCII-only replacement suits any ASCII-compatible receiver, and
/// one already in the receiver's encoding suits it too; anything else
/// is what `rb_enc_check` refuses.
fn scrub_replacement_bytes(
    opts: &TranscodeOpts,
    enc: crate::value::Encoding,
    store: &Store,
) -> Result<Vec<u8>> {
    let Some((given, repl_enc)) = &opts.replace_given else {
        let Some(text) = &opts.replace else {
            // The default replacement is the encoding's own.
            return Ok(opts.replace_str(enc).as_bytes().to_vec());
        };
        // One hop of a conversion between two encodings, not a scrub:
        // the destination was found to have the replacement already.
        return transcode_bytes_with_opts(
            text.as_bytes(),
            crate::value::Encoding::UTF8,
            enc,
            &TranscodeOpts::default(),
            store,
        );
    };
    if *repl_enc != enc
        && !(given.is_ascii() && repl_enc.is_ascii_compatible() && enc.is_ascii_compatible())
    {
        return Err(MonorubyErr::incompatible_encoding(store, enc, *repl_enc));
    }
    Ok(given.clone())
}

/// Whether a conversion opens a converter at all, which is when
/// CRuby validates the `replace:` string (#1566). `String#encode`
/// hands the bytes straight back when the source and destination
/// agree, and when both are ASCII-compatible and the source is
/// 7-bit — and a replacement it never had to look at goes
/// unexamined. A decorator is work of its own, so it opens one
/// whatever the source looks like.
fn opens_a_converter(
    src_bytes: &[u8],
    src_enc: crate::value::Encoding,
    dst_enc: crate::value::Encoding,
    opts: &TranscodeOpts,
    xml: bool,
) -> bool {
    if src_enc == dst_enc {
        return false;
    }
    if opts.has_newline() || xml {
        return true;
    }
    !(src_enc.is_ascii_compatible() && dst_enc.is_ascii_compatible() && src_bytes.is_ascii())
}

#[cfg(test)]
mod encoding_tests {
    use super::*;

    /// `EncBuf` tracks whether everything appended was 7-bit; `finish`
    /// hands that on as the code range so a `gsub` result is not
    /// rescanned by the next `gsub`.
    #[test]
    fn encbuf_finish_records_seven_bit() {
        let globals = Globals::new_test();
        let mut buf = EncBuf::new(Encoding::UTF8);
        buf.append(&globals.store, b"abc", Encoding::UTF8, false)
            .unwrap();
        buf.push_ascii(b", ");
        assert_eq!(buf.finish().cr.get(), CodeRange::SevenBit);

        // A high byte leaves the range to be classified on demand.
        let mut buf = EncBuf::new(Encoding::UTF8);
        buf.append(&globals.store, "\u{e9}".as_bytes(), Encoding::UTF8, false)
            .unwrap();
        let s = buf.finish();
        assert_eq!(s.cr.get(), CodeRange::Unknown);
        assert_eq!(s.code_range(), CodeRange::Valid);

        // Not under an encoding that is not ASCII-compatible: two ASCII
        // bytes are one UTF-16 code unit, not two 7-bit characters.
        let mut buf = EncBuf::new(Encoding::Utf16Le);
        buf.push_ascii(b"ab");
        let s = buf.finish();
        assert_eq!(s.cr.get(), CodeRange::Unknown);
        assert_ne!(s.code_range(), CodeRange::SevenBit);
    }

    /// The JIT's inline `String#<<` compares the encoding tag against a
    /// numeric bound, so the three encodings a raw byte append is sound
    /// in must stay the *first* three variants, in this order. Adding a
    /// variant among them without moving the bound would let a UTF-16
    /// receiver take the byte path.
    #[test]
    fn inline_shl_encoding_tags_are_pinned() {
        assert_eq!(0, Encoding::Ascii8.tag());
        assert_eq!(1, Encoding::UTF8.tag());
        assert_eq!(2, Encoding::UsAscii.tag());
        assert_eq!(STRING_TY_MAX_INLINE_SHL, Encoding::UsAscii.tag());
        // Everything the fast path must refuse sorts above the bound.
        for enc in [
            Encoding::Utf16Le,
            Encoding::Utf16Be,
            Encoding::Utf32Le,
            Encoding::Utf32Be,
            Encoding::Iso8859(1),
            Encoding::EUC_JP,
            Encoding::Sjis(0),
            Encoding::Iso2022Jp,
            Encoding::Other(0),
            Encoding::NamedByte(0),
        ] {
            assert!(enc.tag() > STRING_TY_MAX_INLINE_SHL, "{enc:?}");
        }
    }

    #[test]
    fn cesu8_round_trips_every_codepoint() {
        // Read off CRuby over the whole codepoint space when the walk
        // was written; this keeps the two halves consistent with each
        // other, which is what a conversion round trip needs.
        let mut checked = 0;
        for cp in 0..=0x10FFFFu32 {
            let Some(c) = char::from_u32(cp) else {
                continue;
            };
            let s = c.to_string();
            let bytes = utf8_to_cesu8(&s);
            // A supplementary character is six bytes and one character;
            // everything below `U+10000` is UTF-8's own bytes.
            if cp >= 0x10000 {
                assert_eq!(bytes.len(), 6, "U+{cp:04X}");
            } else {
                assert_eq!(bytes.as_slice(), s.as_bytes(), "U+{cp:04X}");
            }
            assert_eq!(cesu8_precise_len(&bytes, 0), PreciseLen::Char(bytes.len()));
            assert_eq!(
                cesu8_to_utf8(&bytes).as_deref(),
                Some(s.as_str()),
                "U+{cp:04X}"
            );
            checked += 1;
        }
        assert!(checked > 1_000_000, "checked {checked}");
    }

    #[test]
    fn cesu8_refuses_what_utf8_spells_differently() {
        // The two differences from UTF-8, both ways round.
        let emoji = "\u{1F600}";
        assert_eq!(
            utf8_to_cesu8(emoji),
            vec![0xed, 0xa0, 0xbd, 0xed, 0xb8, 0x80]
        );
        // Its four-byte UTF-8 form starts no character here.
        assert_eq!(cesu8_precise_len(emoji.as_bytes(), 0), PreciseLen::Invalid);
        assert_eq!(cesu8_to_utf8(emoji.as_bytes()), None);
        // A lone surrogate half is a prefix, not a character...
        assert_eq!(
            cesu8_precise_len(&[0xed, 0xa0, 0xbd], 0),
            PreciseLen::NeedMore
        );
        // ...and a low half on its own starts nothing.
        assert_eq!(
            cesu8_precise_len(&[0xed, 0xb0, 0x80], 0),
            PreciseLen::Invalid
        );
        // `U+D7FF` sits just below the surrogates and is an ordinary
        // three-byte character.
        assert_eq!(
            cesu8_precise_len(&[0xed, 0x9f, 0xbf], 0),
            PreciseLen::Char(3)
        );
        // The ill-formed run the walk reports is the well-formed
        // prefix, which is what CRuby's error messages quote.
        let runs = |bytes: &[u8]| {
            let mut out: Vec<Vec<u8>> = vec![];
            let _ = walk_mbc(bytes, CESU8_MAX_LEN, cesu8_precise_len, |piece| {
                if let MbcPiece::Bad(b) = piece {
                    out.push(b.to_vec());
                }
                Ok(())
            });
            out
        };
        assert_eq!(
            runs(&[0x41, 0xf0, 0x9f, 0x98, 0x80, 0x42]),
            vec![vec![0xf0], vec![0x9f], vec![0x98], vec![0x80]]
        );
        assert_eq!(
            runs(&[0x41, 0xed, 0xa0, 0xbd, 0x42]),
            vec![vec![0xed, 0xa0, 0xbd]]
        );
        assert_eq!(
            runs(&[0x41, 0xed, 0xa0, 0xbd, 0xed, 0x9f, 0xbf, 0x42]),
            vec![vec![0xed, 0xa0, 0xbd, 0xed], vec![0x9f], vec![0xbf]]
        );
    }

    #[test]
    fn utf8_mac_agrees_with_cruby_everywhere() {
        // The table was derived from CRuby; this re-derives CRuby's
        // answer for all 0x110000 codepoints and compares, so a change
        // to `unicode-normalization`'s tables cannot drift silently.
        let script = r#"
            require "json"
            out = {}
            (0..0x10FFFF).each do |cp|
              next if (0xD800..0xDFFF).cover?(cp)
              s = begin; [cp].pack("U"); rescue; next; end
              t = begin; s.encode("UTF8-MAC").force_encoding("UTF-8"); rescue; next; end
              out[cp] = t.codepoints if t.codepoints != [cp]
            end
            print JSON.dump(out)
        "#;
        let Ok(out) = std::process::Command::new(crate::tests::ruby_path())
            .arg("-e")
            .arg(script)
            .output()
        else {
            eprintln!("no ruby on PATH; skipping");
            return;
        };
        if !out.status.success() {
            eprintln!("ruby failed; skipping");
            return;
        }
        let json = String::from_utf8(out.stdout).unwrap();
        // {"cp":[a,b,..],...} — parsed by hand rather than pulling in
        // serde for one test.
        let mut expected: std::collections::HashMap<u32, String> = std::collections::HashMap::new();
        for entry in json.trim_matches(|c| c == '{' || c == '}').split("],") {
            let Some((k, v)) = entry.split_once(":[") else {
                continue;
            };
            let cp: u32 = k.trim_matches('"').parse().unwrap();
            let s: String = v
                .trim_end_matches(']')
                .split(',')
                .map(|n| char::from_u32(n.trim().parse().unwrap()).unwrap())
                .collect();
            expected.insert(cp, s);
        }
        let mut checked = 0;
        for cp in 0..=0x10FFFFu32 {
            let Some(c) = char::from_u32(cp) else {
                continue;
            };
            let s = c.to_string();
            let want = expected.get(&cp).cloned().unwrap_or_else(|| s.clone());
            assert_eq!(utf8_to_mac(&s), want, "U+{cp:04X}");
            checked += 1;
        }
        assert!(checked > 1_000_000, "checked {checked}");
    }

    #[test]
    fn utf8_mac_round_trips_every_codepoint() {
        // Checked against CRuby over all 0x110000 codepoints when the
        // table was derived; this keeps the two halves consistent with
        // each other, which is what a conversion round trip needs.
        for cp in 0..=0x10FFFFu32 {
            let Some(c) = char::from_u32(cp) else {
                continue;
            };
            let s = c.to_string();
            let mac = utf8_to_mac(&s);
            // Decomposing an already-decomposed string is a no-op.
            assert_eq!(utf8_to_mac(&mac), mac, "U+{cp:04X}");
            // And composing it back returns the composed form, which
            // for anything the table keeps composed is the input.
            if utf8_mac_keeps_composed(c) {
                assert_eq!(mac, s, "U+{cp:04X} must not decompose");
                assert_eq!(mac_to_utf8(&mac), s, "U+{cp:04X}");
            }
        }
    }

    #[test]
    fn utf8_mac_matches_the_documented_cases() {
        // The four shapes that separate this from plain NFD/NFC.
        let ga = "\u{304C}";
        assert_eq!(utf8_to_mac(ga), "\u{304B}\u{3099}");
        assert_eq!(mac_to_utf8("\u{304B}\u{3099}"), ga);
        // A singleton the table keeps: ANGSTROM stays put, where NFC
        // would answer U+00C5.
        assert_eq!(utf8_to_mac("\u{212B}"), "\u{212B}");
        assert_eq!(mac_to_utf8("\u{212B}"), "\u{212B}");
        // ...while the decomposed form of the same letter composes.
        assert_eq!(mac_to_utf8("A\u{030A}"), "\u{00C5}");
        // A CJK compatibility ideograph is left alone both ways.
        assert_eq!(utf8_to_mac("\u{F900}"), "\u{F900}");
        assert_eq!(mac_to_utf8("\u{F900}"), "\u{F900}");
        // A compatibility ligature is not a canonical decomposition, so
        // neither direction touches it.
        assert_eq!(utf8_to_mac("\u{FB01}"), "\u{FB01}");
        // Two marks on one base come back in canonical order.
        assert_eq!(utf8_to_mac("\u{1E69}"), "s\u{0323}\u{0307}");
        assert_eq!(mac_to_utf8("s\u{0307}\u{0323}"), "\u{1E69}");
    }

    /// The JIT addresses an `RStringInner`'s encoding as two bytes —
    /// the discriminant and [`Encoding::payload`] — and its code range
    /// as the byte after them. Nothing in the language pins that
    /// layout, so pin it here: a `cr` that moved onto the payload byte
    /// would have the inline string literal write the code range and
    /// then stamp the encoding index over it.
    #[test]
    fn the_encoding_payload_byte_sits_between_the_tag_and_the_code_range() {
        assert_eq!(STRING_TY_PAYLOAD_OFFSET, STRING_TY_OFFSET + 1);
        assert_eq!(STRING_CR_OFFSET, STRING_TY_PAYLOAD_OFFSET + 1);
        assert_eq!(std::mem::size_of::<Encoding>(), 2);
        assert_eq!(std::mem::align_of::<Encoding>(), 1);
    }

    /// `Encoding::payload` has to name every variant that carries an
    /// index: one left out would read back as `0` and silently become
    /// the canonical member of its family.
    #[test]
    fn every_payload_carrying_variant_reports_its_index() {
        for enc in [
            Encoding::Utf8(1),
            Encoding::Iso8859(9),
            Encoding::EucJp(2),
            Encoding::Sjis(1),
            Encoding::Other(3),
            Encoding::NamedByte(CESU_8),
        ] {
            // SAFETY: `Encoding` is `#[repr(u8)]` with a `u8` field, so
            // the second byte of a payload-carrying variant is that
            // field — which is the byte the JIT reads.
            let byte = unsafe { *(&enc as *const Encoding as *const u8).add(1) };
            assert_eq!(enc.payload(), byte, "{enc:?}");
            assert_ne!(enc.payload(), 0, "{enc:?}");
        }
        for enc in [
            Encoding::Ascii8,
            Encoding::UsAscii,
            Encoding::Utf16Le,
            Encoding::Utf16Be,
            Encoding::Utf32Le,
            Encoding::Utf32Be,
            Encoding::Iso2022Jp,
        ] {
            assert_eq!(enc.payload(), 0, "{enc:?}");
        }
    }

    /// The inline `String#<<` reads one tag byte and only then the
    /// payload, so exactly one discriminant it admits may carry one.
    /// Insert a payload-carrying variant above `Utf32Be` and the fast
    /// path would call two different encodings equal.
    #[test]
    fn utf8_is_the_only_payload_carrying_tag_the_inline_shl_admits() {
        assert_eq!(STRING_TY_PAYLOAD_TAG, Encoding::UTF8.tag());
        for enc in [
            Encoding::Ascii8,
            Encoding::UsAscii,
            Encoding::Utf16Le,
            Encoding::Utf16Be,
            Encoding::Utf32Le,
            Encoding::Utf32Be,
        ] {
            assert!(enc.tag() <= 6, "{enc:?}");
            assert_ne!(enc.tag(), STRING_TY_PAYLOAD_TAG, "{enc:?}");
        }
        assert!(Encoding::UTF8.tag() <= 6);
        // Everything that carries an index and is not `Utf8` sits past
        // the range, so the fast path never sees it.
        for enc in [
            Encoding::Iso8859(1),
            Encoding::EUC_JP,
            Encoding::Sjis(0),
            Encoding::Iso2022Jp,
            Encoding::Other(0),
            Encoding::NamedByte(0),
        ] {
            assert!(enc.tag() > 6, "{enc:?}");
        }
    }

    #[test]
    fn named_byte_index_const_agrees_with_the_table() {
        // `EMACS_MULE` is the one index `NAMED_BYTE_ENCODINGS` is read
        // by number rather than by name, and it used to be written out
        // as `37` — inserting an entry above it re-pointed it at
        // `IBM861` and broke both encodings' validation. Its doc
        // comment credited `emacs_mule_index_is_pinned` with keeping
        // the two in step; that test did not exist. This is it, and it
        // runs the `const fn` at run time so the walk it does at
        // compile time is exercised as well.
        assert_eq!(
            NAMED_BYTE_ENCODINGS[EMACS_MULE as usize],
            ("Emacs-Mule", "Emacs_Mule")
        );
        for (index, (_, konst)) in NAMED_BYTE_ENCODINGS.iter().enumerate() {
            assert_eq!(named_byte_index_const(konst), index as u8, "{konst}");
            assert_eq!(named_byte_index(konst), Some(index as u8), "{konst}");
        }
        // The two ways the byte compare can reject a candidate: a
        // different length, and a same-length mismatch.
        assert_eq!(named_byte_index_const("Big5"), 0);
        assert!(named_byte_index("Big5X").is_none());
        assert!(named_byte_index("Big4").is_none());
    }

    #[test]
    #[should_panic(expected = "NAMED_BYTE_ENCODINGS has no such constant suffix")]
    fn named_byte_index_const_rejects_an_unknown_suffix() {
        // The compile-time failure this gives for a typo in a `const`
        // position, seen from run time.
        let _ = named_byte_index_const("NoSuchEncoding");
    }

    #[test]
    fn try_from_str_normalises_separators_and_aliases() {
        // The normalisation runs in a fixed stack buffer, so the edges of
        // that buffer matter: an empty name, a name exactly at the cap, a
        // longer one, and a non-ASCII one must all still be rejected
        // rather than truncated into a match.
        assert!(Encoding::try_from_str("").is_err());
        assert!(Encoding::try_from_str(&"A".repeat(MAX_ENC_NAME)).is_err());
        assert!(Encoding::try_from_str(&"A".repeat(MAX_ENC_NAME + 1)).is_err());
        assert!(Encoding::try_from_str("UTF-8\u{3042}").is_err());
        // `.` normalises like `-` (CRuby accepts `UTF.8`).
        assert_eq!(Encoding::try_from_str("UTF.8").unwrap(), Encoding::UTF8);
        // The longest name we recognise still fits the buffer.
        assert_eq!(
            Encoding::try_from_str("ANSI_X3.4-1968").unwrap(),
            Encoding::UsAscii
        );
        assert_eq!(Encoding::try_from_str("UTF-8").unwrap(), Encoding::UTF8);
        assert_eq!(Encoding::try_from_str("utf-8").unwrap(), Encoding::UTF8);
        assert_eq!(Encoding::try_from_str("UTF8").unwrap(), Encoding::UTF8);
        assert_eq!(Encoding::try_from_str("BINARY").unwrap(), Encoding::Ascii8);
        assert_eq!(
            Encoding::try_from_str("ASCII-8BIT").unwrap(),
            Encoding::Ascii8
        );
        assert_eq!(
            Encoding::try_from_str("US-ASCII").unwrap(),
            Encoding::UsAscii
        );
        // ISO-8859-N round-trips through `_` and `-` separators.
        assert_eq!(
            Encoding::try_from_str("ISO-8859-1").unwrap(),
            Encoding::Iso8859(1)
        );
        assert_eq!(
            Encoding::try_from_str("ISO_8859_15").unwrap(),
            Encoding::Iso8859(15)
        );
        assert_eq!(
            Encoding::try_from_str("LATIN1").unwrap(),
            Encoding::Iso8859(1)
        );
        // UTF-16 / UTF-32 family.
        assert_eq!(
            Encoding::try_from_str("UTF-16LE").unwrap(),
            Encoding::Utf16Le
        );
        assert_eq!(
            Encoding::try_from_str("UTF-16BE").unwrap(),
            Encoding::Utf16Be
        );
        // Bare `UTF-16` / `UTF-32` are CRuby's BOM-based *dummy*
        // encodings — distinct ASCII-incompatible `Other` variants,
        // not the real LE codecs.
        assert_eq!(
            Encoding::try_from_str("UTF-16").unwrap(),
            Encoding::Other(3)
        );
        assert_eq!(
            Encoding::try_from_str("UTF-32").unwrap(),
            Encoding::Other(4)
        );
        // Japanese.
        assert_eq!(Encoding::try_from_str("EUC-JP").unwrap(), Encoding::EUC_JP);
        assert_eq!(
            Encoding::try_from_str("Shift_JIS").unwrap(),
            Encoding::Sjis(0)
        );
        assert_eq!(
            Encoding::try_from_str("Windows-31J").unwrap(),
            Encoding::Sjis(1)
        );
        assert_eq!(Encoding::try_from_str("CP932").unwrap(), Encoding::Sjis(1));
        // The names that stand for a setting rather than an encoding are
        // not this function's to answer (#1575).
        for n in ["locale", "LOCALE", "external", "filesystem", "internal"] {
            assert!(Encoding::try_from_str(n).is_err());
        }
        // Unknown name → ArgumentError.
        assert!(Encoding::try_from_str("Bogus-1").is_err());
    }

    #[test]
    fn name_round_trips_through_try_from_str() {
        for enc in [
            Encoding::Ascii8,
            Encoding::UTF8,
            Encoding::UsAscii,
            Encoding::Utf16Le,
            Encoding::Utf16Be,
            Encoding::Utf32Le,
            Encoding::Utf32Be,
            Encoding::Iso8859(1),
            Encoding::Iso8859(5),
            Encoding::Iso8859(15),
            Encoding::EUC_JP,
            Encoding::Sjis(0),
            Encoding::Sjis(1),
        ] {
            assert_eq!(Encoding::try_from_str(enc.name()).unwrap(), enc);
        }
    }

    #[test]
    fn ascii_compatible_flags() {
        assert!(Encoding::UTF8.is_ascii_compatible());
        assert!(Encoding::UsAscii.is_ascii_compatible());
        assert!(Encoding::Ascii8.is_ascii_compatible());
        assert!(Encoding::Iso8859(1).is_ascii_compatible());
        assert!(Encoding::EUC_JP.is_ascii_compatible());
        assert!(Encoding::Sjis(0).is_ascii_compatible());
        assert!(!Encoding::Utf16Le.is_ascii_compatible());
        assert!(!Encoding::Utf16Be.is_ascii_compatible());
        assert!(!Encoding::Utf32Le.is_ascii_compatible());
        assert!(!Encoding::Utf32Be.is_ascii_compatible());
    }

    #[test]
    fn dummy_flags_cover_non_native_decoders() {
        assert!(!Encoding::UTF8.is_dummy());
        assert!(!Encoding::UsAscii.is_dummy());
        assert!(!Encoding::Ascii8.is_dummy());
        assert!(Encoding::Utf16Le.is_dummy());
        assert!(Encoding::Iso8859(1).is_dummy());
        assert!(Encoding::EUC_JP.is_dummy());
    }

    /// `emacs_mule_precise_len`'s three answers, including the two
    /// only `emacs_mule_scrub`'s window-shortening ever asks for: a
    /// well-formed prefix, and an offset with nothing at it.
    #[test]
    fn emacs_mule_precise_len_answers() {
        use PreciseLen::*;
        // Nothing there at all, and a prefix that ran out of bytes.
        assert_eq!(emacs_mule_precise_len(&[], 0), NeedMore);
        assert_eq!(emacs_mule_precise_len(&[0x61], 1), NeedMore);
        assert_eq!(emacs_mule_precise_len(&[0x90, 0xa0], 0), NeedMore);
        assert_eq!(emacs_mule_precise_len(&[0x9c, 0xf0, 0xa0], 0), NeedMore);
        // One of each width.
        assert_eq!(emacs_mule_precise_len(b"a", 0), Char(1));
        assert_eq!(emacs_mule_precise_len(&[0x81, 0xa0], 0), Char(2));
        assert_eq!(emacs_mule_precise_len(&[0x90, 0xa0, 0xa0], 0), Char(3));
        assert_eq!(emacs_mule_precise_len(&[0x9a, 0xe0, 0xa0], 0), Char(3));
        assert_eq!(
            emacs_mule_precise_len(&[0x9c, 0xf0, 0xa0, 0xa0], 0),
            Char(4)
        );
        assert_eq!(
            emacs_mule_precise_len(&[0x9d, 0xf5, 0xa0, 0xa0], 0),
            Char(4)
        );
        // A lead that leads nothing, a charset id out of range, and a
        // continuation that is not one.
        assert_eq!(emacs_mule_precise_len(&[0x80, 0xa0], 0), Invalid);
        assert_eq!(emacs_mule_precise_len(&[0x9e, 0xa0], 0), Invalid);
        assert_eq!(emacs_mule_precise_len(&[0x9a, 0xa0, 0xa0], 0), Invalid);
        assert_eq!(
            emacs_mule_precise_len(&[0x9d, 0xf0, 0xa0, 0xa0], 0),
            Invalid
        );
        assert_eq!(emacs_mule_precise_len(&[0x90, 0xa0, 0x20], 0), Invalid);
    }

    /// `eucjp_precise_len` / `sjis_precise_len`, read off onigenc's own
    /// answers over the whole lead/continuation space.
    #[test]
    fn eucjp_sjis_precise_len_answers() {
        use PreciseLen::*;
        // EUC-JP: nothing there, and each width's truncated prefix.
        assert_eq!(eucjp_precise_len(&[], 0), NeedMore);
        assert_eq!(eucjp_precise_len(&[0xa1], 0), NeedMore);
        assert_eq!(eucjp_precise_len(&[0x8e], 0), NeedMore);
        assert_eq!(eucjp_precise_len(&[0x8f, 0xa1], 0), NeedMore);
        // One of each width.
        assert_eq!(eucjp_precise_len(b"a", 0), Char(1));
        assert_eq!(eucjp_precise_len(&[0xa1, 0xa1], 0), Char(2));
        assert_eq!(eucjp_precise_len(&[0xfe, 0xfe], 0), Char(2));
        assert_eq!(eucjp_precise_len(&[0x8f, 0xa1, 0xa1], 0), Char(3));
        // 0x8E takes the whole A1..FE, not just the kana block: onigenc
        // validates the shape, not the JIS X 0201 table.
        assert_eq!(eucjp_precise_len(&[0x8e, 0xa1], 0), Char(2));
        assert_eq!(eucjp_precise_len(&[0x8e, 0xfe], 0), Char(2));
        // Leads that lead nothing, and continuations that are not one.
        for lead in [0x80u8, 0x8d, 0x90, 0xa0, 0xff] {
            assert_eq!(eucjp_precise_len(&[lead, 0xa1], 0), Invalid, "{lead:#04x}");
        }
        assert_eq!(eucjp_precise_len(&[0x8e, 0x20], 0), Invalid);
        assert_eq!(eucjp_precise_len(&[0xa1, 0xa0], 0), Invalid);
        assert_eq!(eucjp_precise_len(&[0x8f, 0xa1, 0x20], 0), Invalid);

        // Shift_JIS: the single-byte ranges, the double-byte pair, and
        // the four bytes that lead nothing.
        assert_eq!(sjis_precise_len(&[], 0), NeedMore);
        assert_eq!(sjis_precise_len(&[0x81], 0), NeedMore);
        assert_eq!(sjis_precise_len(b"a", 0), Char(1));
        assert_eq!(sjis_precise_len(&[0xa1], 0), Char(1));
        assert_eq!(sjis_precise_len(&[0xdf], 0), Char(1));
        assert_eq!(sjis_precise_len(&[0x81, 0x40], 0), Char(2));
        assert_eq!(sjis_precise_len(&[0x9f, 0x7e], 0), Char(2));
        assert_eq!(sjis_precise_len(&[0xe0, 0x80], 0), Char(2));
        assert_eq!(sjis_precise_len(&[0xfc, 0xfc], 0), Char(2));
        for lead in [0x80u8, 0xa0, 0xfd, 0xff] {
            assert_eq!(sjis_precise_len(&[lead, 0x40], 0), Invalid, "{lead:#04x}");
        }
        assert_eq!(sjis_precise_len(&[0x81, 0x3f], 0), Invalid);
        assert_eq!(sjis_precise_len(&[0x81, 0x7f], 0), Invalid);
        assert_eq!(sjis_precise_len(&[0x81, 0xfd], 0), Invalid);
    }

    #[test]
    fn classify_seven_bit_short_circuit() {
        // SevenBit fast path applies to every ASCII-compatible enc
        // when all bytes are < 0x80.
        for enc in [
            Encoding::UTF8,
            Encoding::UsAscii,
            Encoding::Ascii8,
            Encoding::Iso8859(1),
            Encoding::EUC_JP,
            Encoding::Sjis(0),
        ] {
            assert_eq!(enc.classify(b"abc"), CodeRange::SevenBit, "{:?}", enc);
        }
        // UTF-16/32 don't qualify even for 7-bit-only payloads.
        assert_ne!(Encoding::Utf16Le.classify(b"ab"), CodeRange::SevenBit);
        assert_ne!(Encoding::Utf32Le.classify(b"abcd"), CodeRange::SevenBit);
        // Empty → SevenBit by definition.
        assert_eq!(Encoding::UTF8.classify(b""), CodeRange::SevenBit);
        assert_eq!(Encoding::Utf16Le.classify(b""), CodeRange::SevenBit);
    }

    #[test]
    fn classify_us_ascii_rejects_high_bytes() {
        // High byte under US-ASCII is Broken (Phase 1's stricter
        // semantics — was Valid pre-refactor).
        assert_eq!(Encoding::UsAscii.classify(b"\xff"), CodeRange::Broken);
        assert_eq!(Encoding::UsAscii.classify(b"a\xffz"), CodeRange::Broken);
    }

    #[test]
    fn classify_utf8_validity() {
        assert_eq!(Encoding::UTF8.classify("é".as_bytes()), CodeRange::Valid);
        assert_eq!(Encoding::UTF8.classify(&[0xff]), CodeRange::Broken);
        // Truncated 2-byte scalar.
        assert_eq!(Encoding::UTF8.classify(&[0xC3]), CodeRange::Broken);
    }

    #[test]
    fn classify_utf16_byte_count_parity() {
        // UTF-16 needs even byte count to validate.
        assert_eq!(Encoding::Utf16Le.classify(&[0x61, 0x00]), CodeRange::Valid);
        assert_eq!(
            Encoding::Utf16Le.classify(&[0x61, 0x00, 0x62]),
            CodeRange::Broken
        );
        assert_eq!(Encoding::Utf16Be.classify(&[0x00, 0x61]), CodeRange::Valid);
    }

    #[test]
    fn classify_utf32_byte_count_parity() {
        assert_eq!(
            Encoding::Utf32Le.classify(&[0x61, 0x00, 0x00, 0x00]),
            CodeRange::Valid
        );
        assert_eq!(
            Encoding::Utf32Le.classify(&[0x61, 0x00, 0x00]),
            CodeRange::Broken
        );
    }

    #[test]
    fn cr_cache_is_lazy_and_then_stable() {
        // First read computes; subsequent reads return the same
        // value without re-walking. We can't directly observe
        // "didn't re-walk" in a unit test, but we can pin the
        // computed value.
        let s = RStringInner::from_str("abc");
        assert_eq!(s.code_range(), CodeRange::SevenBit);
        assert_eq!(s.code_range(), CodeRange::SevenBit);
        assert!(s.is_ascii_only());
        assert!(s.is_valid_encoding());

        let bad = RStringInner::from_encoding(b"\xff", Encoding::UTF8);
        assert_eq!(bad.code_range(), CodeRange::Broken);
        assert!(!bad.is_ascii_only());
        assert!(!bad.is_valid_encoding());
    }

    #[test]
    fn set_encoding_invalidates_cache() {
        let mut s = RStringInner::from_str("abc");
        // Prime the cache (SevenBit under UTF-8).
        assert_eq!(s.code_range(), CodeRange::SevenBit);
        // Switch to UTF-16LE — 3 bytes is now a broken code-unit
        // sequence. The cache must clear so the next read returns
        // Broken.
        s.set_encoding(Encoding::Utf16Le);
        assert_eq!(s.code_range(), CodeRange::Broken);
    }

    #[test]
    fn from_str_does_not_scan_until_queried() {
        // The no-scan constructor should leave cr at Unknown so
        // ephemeral strings that never need cr pay nothing. Once
        // queried, lazy classify computes and caches.
        let s = RStringInner::from_str("abc");
        assert_eq!(s.cr.get(), CodeRange::Unknown);
        assert_eq!(s.code_range(), CodeRange::SevenBit);
        assert_eq!(s.cr.get(), CodeRange::SevenBit);

        let s = RStringInner::from_str("あいう");
        assert_eq!(s.cr.get(), CodeRange::Unknown);
        assert_eq!(s.code_range(), CodeRange::Valid);
    }

    #[test]
    fn from_str_scanned_sets_cr_eagerly() {
        // The scanning constructor records cr at construction time
        // so subsequent queries are O(1) and `deep_copy` clones
        // inherit the classification without rescanning.
        let s = RStringInner::from_str_scanned("abc");
        assert_eq!(s.cr.get(), CodeRange::SevenBit);

        let s = RStringInner::from_str_scanned("あいう");
        assert_eq!(s.cr.get(), CodeRange::Valid);

        // Empty -> classify returns SevenBit; eager constructor
        // mirrors that.
        let s = RStringInner::from_str_scanned("");
        assert_eq!(s.cr.get(), CodeRange::SevenBit);
    }

    #[test]
    fn from_string_does_not_scan_until_queried() {
        let s = RStringInner::from_string("abc".to_string());
        assert_eq!(s.cr.get(), CodeRange::Unknown);
        assert_eq!(s.code_range(), CodeRange::SevenBit);
    }

    #[test]
    fn from_string_scanned_sets_cr_eagerly() {
        let s = RStringInner::from_string_scanned("abc".to_string());
        assert_eq!(s.cr.get(), CodeRange::SevenBit);

        let s = RStringInner::from_string_scanned("カナ".to_string());
        assert_eq!(s.cr.get(), CodeRange::Valid);
    }

    /// `rb_str_new(NULL, len)` is an empty string `resize_keep_capacity`d
    /// to `len`: the buffer must already hold the terminator
    /// `RSTRING_PTR` writes, so that does not reallocate (and copy) it.
    #[test]
    fn resize_keep_capacity_leaves_room_for_the_terminator() {
        for len in [33, 1000, 4096, 65536] {
            let mut s = RStringInner::from_encoding(b"", Encoding::Ascii8);
            s.resize_keep_capacity(len);
            assert_eq!(s.len(), len);
            assert!(s.as_bytes().iter().all(|&b| b == 0));
            let cap = s.owned_mut().capacity();
            assert!(
                cap > len && cap <= len.max(32) * 2 + 1,
                "len {len}, cap {cap}"
            );
            let before = s.owned_mut().as_ptr();
            let (ptr, n) = s.c_str_ptr_read();
            assert_eq!(n, len);
            assert_eq!(ptr as *const u8, before, "RSTRING_PTR reallocated at {len}");
            assert_eq!(s.owned_mut().capacity(), cap);
        }
        // Repeated growth still doubles.
        let mut s = RStringInner::from_encoding(b"", Encoding::Ascii8);
        s.resize_keep_capacity(100);
        let cap = s.owned_mut().capacity();
        s.resize_keep_capacity(cap + 1);
        assert!(s.owned_mut().capacity() >= cap * 2);
    }

    #[test]
    fn from_encoding_does_not_scan_until_queried() {
        let s = RStringInner::from_encoding(b"abc", Encoding::UTF8);
        assert_eq!(s.cr.get(), CodeRange::Unknown);
        assert_eq!(s.code_range(), CodeRange::SevenBit);
    }

    #[test]
    fn from_encoding_scanned_sets_cr_eagerly() {
        // Source-byte literal that's all ASCII -> SevenBit.
        let s = RStringInner::from_encoding_scanned(b"abc", Encoding::UTF8);
        assert_eq!(s.cr.get(), CodeRange::SevenBit);

        // Source-byte literal with valid UTF-8 multi-byte content.
        let s = RStringInner::from_encoding_scanned("é".as_bytes(), Encoding::UTF8);
        assert_eq!(s.cr.get(), CodeRange::Valid);

        // Source-byte literal with broken UTF-8 (e.g. `"\xff"`).
        let s = RStringInner::from_encoding_scanned(b"\xff", Encoding::UTF8);
        assert_eq!(s.cr.get(), CodeRange::Broken);

        // Ascii8 + high bytes: trivially Valid (no cut into char
        // sequences).
        let s = RStringInner::from_encoding_scanned(b"\xff\xfe", Encoding::Ascii8);
        assert_eq!(s.cr.get(), CodeRange::Valid);
    }

    #[test]
    fn propagated_cr_empty_range_is_seven_bit() {
        // Any empty byte range matches the way `Encoding::classify`
        // treats `b""` — SevenBit by definition, regardless of the
        // parent's encoding or cr.
        let parent = RStringInner::from_encoding(b"\xff", Encoding::Ascii8);
        assert_eq!(parent.code_range(), CodeRange::Valid);
        assert_eq!(
            RStringInner::propagated_cr(&parent, 0, 0),
            CodeRange::SevenBit
        );
        assert_eq!(
            RStringInner::propagated_cr(&parent, 1, 1),
            CodeRange::SevenBit
        );
    }

    #[test]
    fn propagated_cr_is_seven_bit_when_the_range_holds_no_high_byte() {
        // Valid means well-formed *with* a high byte somewhere in the
        // parent; a range that has none is SevenBit, which is what
        // `ascii_only?` and every compatibility decision read.
        // A BINARY view is left Unknown (classifying it on demand is
        // the same scan), and the demand gives the same answers.
        let parent = RStringInner::from_encoding(b"\xffab", Encoding::Ascii8);
        assert_eq!(parent.code_range(), CodeRange::Valid);
        assert_eq!(
            RStringInner::propagated_cr(&parent, 1, 3),
            CodeRange::Unknown
        );
        assert_eq!(
            RStringInner::from_substring(&parent, 1, 3).code_range(),
            CodeRange::SevenBit
        );
        assert_eq!(
            RStringInner::from_substring(&parent, 0, 2).code_range(),
            CodeRange::Valid
        );
        // ISO-8859-1 propagates eagerly.
        let parent = RStringInner::from_encoding(b"\xffab", Encoding::Iso8859(1));
        assert_eq!(parent.code_range(), CodeRange::Valid);
        assert_eq!(
            RStringInner::propagated_cr(&parent, 1, 3),
            CodeRange::SevenBit
        );
        assert_eq!(RStringInner::propagated_cr(&parent, 0, 2), CodeRange::Valid);

        let parent =
            RStringInner::from_encoding("abc\u{65e5}\u{672c}xyz".as_bytes(), Encoding::UTF8);
        assert_eq!(parent.code_range(), CodeRange::Valid);
        assert_eq!(
            RStringInner::propagated_cr(&parent, 0, 3),
            CodeRange::SevenBit
        );
        assert_eq!(RStringInner::propagated_cr(&parent, 3, 9), CodeRange::Valid);
        assert_eq!(
            RStringInner::propagated_cr(&parent, 9, 12),
            CodeRange::SevenBit
        );
        assert_eq!(
            RStringInner::propagated_cr(&parent, 3, 5),
            CodeRange::Unknown
        );

        // A non-ASCII-compatible encoding is never SevenBit.
        let parent =
            RStringInner::from_encoding(&[0x61, 0x00, 0x62, 0x00, 0x63, 0x00], Encoding::Utf16Le);
        assert_eq!(parent.code_range(), CodeRange::Valid);
        assert_eq!(RStringInner::propagated_cr(&parent, 0, 2), CodeRange::Valid);
    }

    #[test]
    fn propagated_cr_valid_single_byte_encodings_propagate_unconditionally() {
        // ASCII-8BIT: every byte position is a character boundary, so
        // a Valid parent always yields a Valid child for any non-empty
        // sub-range with a high byte; the view is classified lazily.
        let parent = RStringInner::from_encoding(&[0xff, 0x80, 0x81], Encoding::Ascii8);
        assert_eq!(parent.code_range(), CodeRange::Valid);
        assert_eq!(
            RStringInner::propagated_cr(&parent, 0, 3),
            CodeRange::Unknown
        );
        assert_eq!(
            RStringInner::from_substring(&parent, 1, 2).code_range(),
            CodeRange::Valid
        );

        // ISO-8859-1: same — every byte represents a glyph, so any
        // cut respects character boundaries.
        let parent = RStringInner::from_encoding(&[0xc3, 0xa9, 0xfe], Encoding::Iso8859(1));
        assert_eq!(parent.code_range(), CodeRange::Valid);
        assert_eq!(RStringInner::propagated_cr(&parent, 0, 3), CodeRange::Valid);
        assert_eq!(RStringInner::propagated_cr(&parent, 1, 3), CodeRange::Valid);
    }

    #[test]
    fn propagated_cr_valid_utf8_only_propagates_on_char_boundaries() {
        // "abcあdef" — 9 bytes; the あ scalar occupies offsets 3..6
        // (E3 81 82). Cuts that land on offsets 0/3/6/9 are character
        // boundaries; offsets 4/5/7/8 land on continuation bytes and
        // must NOT inherit Valid.
        let parent = RStringInner::from_encoding("abcあdef".as_bytes(), Encoding::UTF8);
        assert_eq!(parent.code_range(), CodeRange::Valid);

        for &(start, end) in &[(0, 6), (3, 6), (3, 9), (0, 9)] {
            assert_eq!(
                RStringInner::propagated_cr(&parent, start, end),
                CodeRange::Valid,
                "{start}..{end} should propagate Valid"
            );
        }
        // A cut on character boundaries that leaves no high byte behind
        // is SevenBit, not Valid.
        for &(start, end) in &[(0, 3), (6, 9)] {
            assert_eq!(
                RStringInner::propagated_cr(&parent, start, end),
                CodeRange::SevenBit,
                "{start}..{end} holds only ASCII"
            );
        }

        for &(start, end) in &[(0, 4), (0, 5), (3, 5), (4, 6), (4, 9), (5, 9)] {
            assert_eq!(
                RStringInner::propagated_cr(&parent, start, end),
                CodeRange::Unknown,
                "{start}..{end} crosses a UTF-8 continuation byte"
            );
        }
    }

    #[test]
    fn propagated_cr_valid_utf16_requires_even_byte_endpoints() {
        // "abc" encoded as UTF-16LE: 6 bytes, code-unit width 2.
        let parent =
            RStringInner::from_encoding(&[0x61, 0x00, 0x62, 0x00, 0x63, 0x00], Encoding::Utf16Le);
        assert_eq!(parent.code_range(), CodeRange::Valid);

        for &(start, end) in &[(0, 2), (0, 4), (0, 6), (2, 6), (4, 6)] {
            assert_eq!(
                RStringInner::propagated_cr(&parent, start, end),
                CodeRange::Valid,
                "{start}..{end} should propagate Valid"
            );
        }

        for &(start, end) in &[(0, 1), (0, 3), (0, 5), (1, 4), (3, 6)] {
            assert_eq!(
                RStringInner::propagated_cr(&parent, start, end),
                CodeRange::Unknown,
                "{start}..{end} would split a UTF-16 code unit"
            );
        }

        // BE side: same parity rule.
        let parent = RStringInner::from_encoding(&[0x00, 0x61, 0x00, 0x62], Encoding::Utf16Be);
        assert_eq!(parent.code_range(), CodeRange::Valid);
        assert_eq!(RStringInner::propagated_cr(&parent, 0, 4), CodeRange::Valid);
        assert_eq!(
            RStringInner::propagated_cr(&parent, 1, 4),
            CodeRange::Unknown
        );
    }

    #[test]
    fn propagated_cr_valid_utf32_requires_endpoints_aligned_to_four() {
        // "ab" encoded as UTF-32LE: 8 bytes, code-unit width 4.
        let parent = RStringInner::from_encoding(
            &[0x61, 0x00, 0x00, 0x00, 0x62, 0x00, 0x00, 0x00],
            Encoding::Utf32Le,
        );
        assert_eq!(parent.code_range(), CodeRange::Valid);

        for &(start, end) in &[(0, 4), (0, 8), (4, 8)] {
            assert_eq!(
                RStringInner::propagated_cr(&parent, start, end),
                CodeRange::Valid
            );
        }

        for &(start, end) in &[(0, 2), (0, 5), (1, 4), (2, 8)] {
            assert_eq!(
                RStringInner::propagated_cr(&parent, start, end),
                CodeRange::Unknown
            );
        }
    }

    #[test]
    fn propagated_cr_valid_no_native_decoder_falls_back_to_unknown() {
        // EUC-JP / Shift_JIS: variable-width but monoruby has no
        // native decoder, so we can't tell whether `start`/`end`
        // land on a character boundary. The conservative choice is
        // Unknown so the next operation lazy-classifies.
        let parent = RStringInner::from_encoding(&[0xc6, 0xfc, 0xcb, 0xdc], Encoding::EUC_JP);
        assert_eq!(parent.code_range(), CodeRange::Valid);
        assert_eq!(
            RStringInner::propagated_cr(&parent, 0, 2),
            CodeRange::Unknown
        );
        assert_eq!(
            RStringInner::propagated_cr(&parent, 0, 4),
            CodeRange::Unknown
        );

        let parent = RStringInner::from_encoding(&[0x82, 0xa0, 0x82, 0xa2], Encoding::Sjis(0));
        assert_eq!(parent.code_range(), CodeRange::Valid);
        assert_eq!(
            RStringInner::propagated_cr(&parent, 0, 1),
            CodeRange::Unknown
        );
        assert_eq!(
            RStringInner::propagated_cr(&parent, 0, 4),
            CodeRange::Unknown
        );
    }

    #[test]
    fn propagated_cr_broken_or_unknown_parent_never_propagates() {
        // A Broken parent could have either Broken or Valid sub-
        // ranges depending on which bytes the slice covers, so we
        // don't propagate.
        let parent = RStringInner::from_encoding(&[0x61, 0xff, 0x62], Encoding::UTF8);
        assert_eq!(parent.code_range(), CodeRange::Broken);
        assert_eq!(
            RStringInner::propagated_cr(&parent, 0, 1),
            CodeRange::Unknown
        );
        assert_eq!(
            RStringInner::propagated_cr(&parent, 0, 3),
            CodeRange::Unknown
        );
        assert_eq!(
            RStringInner::propagated_cr(&parent, 2, 3),
            CodeRange::Unknown
        );
    }

    #[test]
    fn from_vec_scanned_classifies_eagerly() {
        // All-ASCII bytes: tagged UTF-8 and pre-classified as
        // SevenBit, skipping the `from_utf8` rerun the lazy path
        // would do on first use.
        let s = RStringInner::from_vec_scanned(b"abc".to_vec());
        assert_eq!(s.encoding(), Encoding::UTF8);
        assert_eq!(s.code_range(), CodeRange::SevenBit);

        // Non-ASCII but valid UTF-8: tagged UTF-8 and pre-classified
        // Valid (the from_utf8 check landed on Ok).
        let s = RStringInner::from_vec_scanned("あいう".as_bytes().to_vec());
        assert_eq!(s.encoding(), Encoding::UTF8);
        assert_eq!(s.code_range(), CodeRange::Valid);

        // Two-byte UTF-8 scalar: still Valid + UTF-8.
        let s = RStringInner::from_vec_scanned("é".as_bytes().to_vec());
        assert_eq!(s.encoding(), Encoding::UTF8);
        assert_eq!(s.code_range(), CodeRange::Valid);

        // Invalid UTF-8 falls back to ASCII-8BIT, which classifies
        // every non-empty byte sequence as Valid.
        let s = RStringInner::from_vec_scanned(vec![0xff, 0xfe, 0x80]);
        assert_eq!(s.encoding(), Encoding::Ascii8);
        assert_eq!(s.code_range(), CodeRange::Valid);

        // Empty input: SevenBit by definition under any encoding.
        let s = RStringInner::from_vec_scanned(vec![]);
        assert_eq!(s.encoding(), Encoding::UTF8);
        assert_eq!(s.code_range(), CodeRange::SevenBit);
    }

    /// A `Hash`/`Eq` pair must agree: whatever `eq` calls equal has to
    /// hash alike, or a lookup misses a key the container holds.
    #[test]
    fn equal_strings_hash_alike_and_unequal_ones_are_told_apart() {
        use std::hash::{BuildHasher, RandomState};
        let s = RandomState::new();
        let mk = |bytes: &[u8], enc: Encoding| RStringInner::from_encoding_scanned(bytes, enc);
        let same = |a: &RStringInner, b: &RStringInner| {
            assert_eq!(a, b, "{a:?} vs {b:?}");
            assert_eq!(s.hash_one(a), s.hash_one(b), "{a:?} vs {b:?}");
        };
        let apart = |a: &RStringInner, b: &RStringInner| {
            assert_ne!(a, b, "{a:?} vs {b:?}");
            assert_ne!(s.hash_one(a), s.hash_one(b), "{a:?} vs {b:?}");
        };
        // 7-bit content is one key whatever the encoding carries.
        let ascii = [
            Encoding::UTF8,
            Encoding::Ascii8,
            Encoding::UsAscii,
            Encoding::EUC_JP,
            Encoding::Utf8(UTF8_MAC),
        ];
        for enc in ascii {
            same(&mk(b"abc", Encoding::UTF8), &mk(b"abc", enc));
        }
        // ...and so is the empty string, even where the encodings
        // could not be negotiated with any content in them.
        for enc in [Encoding::Utf16Be, Encoding::Iso2022Jp, Encoding::Ascii8] {
            same(&mk(b"", Encoding::UTF8), &mk(b"", enc));
        }
        // 8-bit content is a key per encoding.
        let hi = "\u{3042}".as_bytes();
        let utf8 = mk(hi, Encoding::UTF8);
        for enc in [
            Encoding::Ascii8,
            Encoding::EUC_JP,
            Encoding::Sjis(0),
            Encoding::Utf8(UTF8_MAC),
            Encoding::NamedByte(CESU_8),
        ] {
            apart(&utf8, &mk(hi, enc));
        }
        // Different bytes stay different whatever the encodings.
        apart(&utf8, &mk("\u{3044}".as_bytes(), Encoding::UTF8));
    }

    /// The bytes alone never decide: a `PartialEq` that read them and
    /// nothing else made every pair above one key (#1569).
    #[test]
    fn the_encoding_is_part_of_a_strings_identity() {
        let hi = "\u{3042}".as_bytes();
        assert_eq!(
            RStringInner::from_encoding_scanned(hi, Encoding::UTF8).as_bytes(),
            RStringInner::from_encoding_scanned(hi, Encoding::Ascii8).as_bytes(),
        );
        assert_ne!(
            RStringInner::from_encoding_scanned(hi, Encoding::UTF8),
            RStringInner::from_encoding_scanned(hi, Encoding::Ascii8),
        );
    }

    #[test]
    fn encoding_compatible_same_encoding() {
        // `Encoding::compatible` (the bare classifier used by
        // `Encoding.compatible?`) — same encoding always returns
        // that encoding regardless of CR.
        assert_eq!(
            Encoding::compatible(
                Encoding::UTF8,
                CodeRange::Valid,
                Encoding::UTF8,
                CodeRange::Broken
            ),
            Some(Encoding::UTF8)
        );
    }

    #[test]
    fn encoding_compatible_seven_bit_left_wins() {
        // Both ASCII-compatible AND both 7-bit → left wins.
        assert_eq!(
            Encoding::compatible(
                Encoding::UTF8,
                CodeRange::SevenBit,
                Encoding::UsAscii,
                CodeRange::SevenBit,
            ),
            Some(Encoding::UTF8)
        );
        assert_eq!(
            Encoding::compatible(
                Encoding::UsAscii,
                CodeRange::SevenBit,
                Encoding::UTF8,
                CodeRange::SevenBit,
            ),
            Some(Encoding::UsAscii)
        );
    }

    #[test]
    fn encoding_compatible_seven_bit_defers_to_other() {
        // Exactly one side 7-bit → the non-7-bit side keeps its
        // encoding.
        assert_eq!(
            Encoding::compatible(
                Encoding::UTF8,
                CodeRange::SevenBit,
                Encoding::Iso8859(1),
                CodeRange::Valid,
            ),
            Some(Encoding::Iso8859(1))
        );
        assert_eq!(
            Encoding::compatible(
                Encoding::Iso8859(1),
                CodeRange::Valid,
                Encoding::UTF8,
                CodeRange::SevenBit,
            ),
            Some(Encoding::Iso8859(1))
        );
    }

    #[test]
    fn encoding_compatible_incompatible_pairs() {
        // Two non-7-bit, distinct ASCII-compatible encodings → None.
        assert_eq!(
            Encoding::compatible(
                Encoding::UTF8,
                CodeRange::Valid,
                Encoding::Iso8859(1),
                CodeRange::Valid,
            ),
            None
        );
        // UTF-16 vs anything → None (UTF-16 isn't ASCII-compatible).
        assert_eq!(
            Encoding::compatible(
                Encoding::Utf16Le,
                CodeRange::Valid,
                Encoding::UTF8,
                CodeRange::SevenBit,
            ),
            None
        );
    }

    // ---------- Non-UTF-8 / error-path coverage ----------

    #[test]
    fn to_str_errors_on_invalid_utf8_in_utf8_string() {
        // UTF-8-tagged bytes containing an invalid sequence: `to_str`
        // returns Err with the "invalid byte sequence: ..." prefix.
        let s = RStringInner::from_encoding(b"abc\xFFdef", Encoding::UTF8);
        let err = s.to_str().unwrap_err();
        let msg = err.message();
        assert!(
            msg.starts_with("invalid byte sequence:"),
            "unexpected message: {msg}"
        );
    }

    #[test]
    fn to_str_escapes_high_bytes_for_binary_encoding() {
        // Non-UTF-8 encodings always succeed; high bytes come back as
        // `\xHH` literal in the resulting string.
        let s = RStringInner::from_encoding(b"a\xFFb", Encoding::Ascii8);
        assert_eq!(s.to_str().unwrap().as_ref(), r"a\xFFb");

        let utf16 = RStringInner::from_encoding(&[0x00, 0xD8], Encoding::Utf16Le);
        // 0x00 stays ASCII-printable; 0xD8 escapes.
        assert_eq!(utf16.to_str().unwrap().as_ref(), "\x00\\xD8");
    }

    #[test]
    fn byte_to_char_index_errors_on_invalid_utf8_bytes() {
        // `byte_to_char_index` walks `check_utf8()`, which fails on
        // any byte sequence that isn't valid UTF-8 — here a Shift_JIS
        // string whose high bytes are not valid UTF-8 starters.
        let s = RStringInner::from_encoding(b"\x82\xa0", Encoding::Sjis(0));
        assert!(s.byte_to_char_index(0).is_err());

        // Same for an explicitly-broken UTF-8 string.
        let s = RStringInner::from_encoding(b"abc\xFF", Encoding::UTF8);
        assert!(s.byte_to_char_index(3).is_err());
    }

    #[test]
    fn byte_to_char_index_errors_off_char_boundary() {
        // UTF-8 valid string ("aあb"). `あ` occupies bytes 1..4. A
        // byte position pointing into the middle of `あ` is rejected.
        let s = RStringInner::from_str("aあb");
        assert_eq!(s.byte_to_char_index(0).unwrap(), 0);
        assert_eq!(s.byte_to_char_index(1).unwrap(), 1);
        assert_eq!(s.byte_to_char_index(4).unwrap(), 2);
        assert!(s.byte_to_char_index(2).is_err());
        assert!(s.byte_to_char_index(3).is_err());
        // Out-of-range byte position also errors.
        assert!(s.byte_to_char_index(99).is_err());
    }

    #[test]
    fn dump_non_utf8_compatible_routes_through_ascii_escape() {
        // Non-UTF-8-compatible encodings (UTF-16/32, ISO-8859,
        // EUC-JP, Shift_JIS) take the byte-wise branch in `dump`.
        // Each byte goes through `ascii_escape` (high bytes become
        // `\xHH`).
        let s = RStringInner::from_encoding(b"a\x80\xFFb", Encoding::Ascii8);
        assert_eq!(s.dump(), "a\\x80\\xFFb");

        let s = RStringInner::from_encoding(&[0x00, 0xD8, 0x00, 0x00], Encoding::Utf16Le);
        assert_eq!(s.dump(), "\\x00\\xD8\\x00\\x00");

        // The `#`-trigram lookahead also fires on the byte-wise path.
        let s = RStringInner::from_encoding(b"a#$b", Encoding::Ascii8);
        assert_eq!(s.dump(), "a\\#$b");
        let s = RStringInner::from_encoding(b"#@x", Encoding::Ascii8);
        assert_eq!(s.dump(), "\\#@x");
        let s = RStringInner::from_encoding(b"#{}", Encoding::Ascii8);
        assert_eq!(s.dump(), "\\#{}");
        // Lone `#` (not followed by a trigram char) is left alone.
        let s = RStringInner::from_encoding(b"#abc", Encoding::Ascii8);
        assert_eq!(s.dump(), "#abc");
    }

    #[test]
    fn utf8_dump_with_lookahead_handles_invalid_utf8() {
        // Invalid bytes within a UTF-8-tagged buffer fall into the
        // `Err(_)` arm of `from_utf8` and emit `\xHH` per byte.
        let mut out = String::new();
        utf8_dump_with_lookahead(&mut out, b"a\xFFb");
        assert_eq!(out, "a\\xFFb");

        // Multiple invalid bytes in a row → one `\xHH` each.
        let mut out = String::new();
        utf8_dump_with_lookahead(&mut out, &[0xC0, 0xC1, 0xF5]);
        assert_eq!(out, "\\xC0\\xC1\\xF5");

        // Mixed valid + invalid: walk-and-resume keeps the rest of
        // the input. `#$` inside the valid prefix is escaped.
        let mut out = String::new();
        utf8_dump_with_lookahead(&mut out, b"#$\xFFhi");
        assert_eq!(out, "\\#$\\xFFhi");

        // Truncated multibyte at the end (the `error_len() == None`
        // arm): the leading bytes surface as `\xHH`.
        let mut out = String::new();
        utf8_dump_with_lookahead(&mut out, &[b'a', 0xE3, 0x81]);
        assert_eq!(out, "a\\xE3\\x81");

        // BMP non-ASCII still passes through `utf8_dump_one` →
        // `utf8_escape`, so it lands on `\uNNNN` (confirms the
        // lookahead-driven path doesn't bypass the codepoint-form
        // rule for valid runs).
        let mut out = String::new();
        utf8_dump_with_lookahead(&mut out, "\u{0080}".as_bytes());
        assert_eq!(out, "\\u0080");

        // Supplementary-plane char → brace form.
        let mut out = String::new();
        utf8_dump_with_lookahead(&mut out, "\u{1F600}".as_bytes());
        assert_eq!(out, "\\u{1F600}");
    }

    #[test]
    fn with_encoding_capacity_starts_seven_bit() {
        // The empty byte sequence is trivially ASCII, so a freshly
        // allocated empty buffer should advertise SevenBit
        // regardless of the declared encoding.
        let s = RStringInner::with_encoding_capacity(Encoding::Sjis(0), 16);
        assert_eq!(s.cr.get(), CodeRange::SevenBit);
        assert_eq!(s.encoding(), Encoding::Sjis(0));
        assert_eq!(s.as_bytes().len(), 0);

        let s = RStringInner::with_encoding_capacity(Encoding::Utf16Le, 0);
        assert_eq!(s.cr.get(), CodeRange::SevenBit);
        assert_eq!(s.encoding(), Encoding::Utf16Le);
    }

    #[test]
    fn extend_from_slice_merge_cr_merges_in_o1_queries() {
        // SevenBit + SevenBit stays SevenBit.
        let mut s = RStringInner::from_str_scanned("abc");
        s.extend_from_slice_merge_cr(b"def");
        assert_eq!(s.cr.get(), CodeRange::SevenBit);

        // SevenBit + valid multi-byte UTF-8 → Valid.
        s.extend_from_slice_merge_cr("あ".as_bytes());
        assert_eq!(s.cr.get(), CodeRange::Valid);

        // Appending bytes invalid in the receiver's encoding degrades to
        // Unknown, and a later query classifies the truth (Broken).
        s.extend_from_slice_merge_cr(b"\xff");
        assert_eq!(s.cr.get(), CodeRange::Unknown);
        assert_eq!(s.code_range(), CodeRange::Broken);

        // Ascii8 receiver: high bytes are Valid, so the merge keeps an
        // O(1)-queryable cr.
        let mut b = RStringInner::from_encoding_scanned(b"ab", Encoding::Ascii8);
        b.extend_from_slice_merge_cr(b"\xff\xfe");
        assert_eq!(b.cr.get(), CodeRange::Valid);

        // Empty append is a no-op.
        let mut e = RStringInner::from_str_scanned("x");
        e.extend_from_slice_merge_cr(b"");
        assert_eq!(e.cr.get(), CodeRange::SevenBit);
    }

    #[test]
    fn compatible_encoding_leaves_the_receiver_unscanned_for_a_7bit_piece() {
        // #2622: the receiver's range is unknown before every append
        // when a C extension `rb_str_modify`s it first (StringIO#write).
        // A 7-bit piece is settled without classifying the receiver.
        let recv = RStringInner::from_encoding(b"abc\xE3\x81\x82", Encoding::UsAscii);
        let piece = RStringInner::from_encoding(b"de", Encoding::UTF8);
        assert_eq!(recv.compatible_encoding(&piece), Some(Encoding::UsAscii));
        assert_eq!(recv.cr.get(), CodeRange::Unknown);
        assert_eq!(piece.cr.get(), CodeRange::SevenBit);

        // An empty piece: the receiver's encoding, nothing scanned.
        let empty = RStringInner::from_encoding(b"", Encoding::UTF8);
        assert_eq!(recv.compatible_encoding(&empty), Some(Encoding::UsAscii));
        assert_eq!(recv.cr.get(), CodeRange::Unknown);

        // `extend` keeps it that way from one append to the next.
        let globals = Globals::new_test();
        let mut buf = RStringInner::from_encoding(b"abc", Encoding::UsAscii);
        for _ in 0..3 {
            buf.cr.set(CodeRange::Unknown);
            buf.extend(&piece, &globals.store).unwrap();
            assert_eq!(buf.cr.get(), CodeRange::Unknown);
            assert_eq!(buf.encoding(), Encoding::UsAscii);
        }
        assert_eq!(buf.as_bytes(), b"abcdedede");
        assert_eq!(buf.code_range(), CodeRange::SevenBit);

        // A piece that is not 7-bit still needs the receiver's range.
        let wide = RStringInner::from_encoding("あ".as_bytes(), Encoding::UTF8);
        let ascii = RStringInner::from_encoding(b"abc", Encoding::UsAscii);
        assert_eq!(ascii.compatible_encoding(&wide), Some(Encoding::UTF8));
        assert_eq!(ascii.cr.get(), CodeRange::SevenBit);
        assert_eq!(recv.compatible_encoding(&wide), None);
        assert_eq!(recv.cr.get(), CodeRange::Broken);
    }

    #[test]
    fn compatible_encoding_agrees_with_the_encoding_rule() {
        // Both sides non-empty: the same answer as `Encoding::compatible`
        // on the two code ranges, for every pair of these.
        let samples: &[(&[u8], Encoding)] = &[
            (b"abc", Encoding::UTF8),
            ("あ".as_bytes(), Encoding::UTF8),
            (b"\xff", Encoding::UTF8),
            (b"abc", Encoding::UsAscii),
            (b"\xff", Encoding::UsAscii),
            (b"abc", Encoding::Ascii8),
            (b"\xff", Encoding::Ascii8),
            (b"abc", Encoding::Sjis(0)),
            (b"\x82\xa0", Encoding::Sjis(0)),
            (b"a\x00", Encoding::Utf16Le),
            (b"\x00\xd8", Encoding::Utf16Le),
        ];
        for &(a, a_enc) in samples {
            for &(b, b_enc) in samples {
                let lhs = RStringInner::from_encoding(a, a_enc);
                let rhs = RStringInner::from_encoding(b, b_enc);
                assert_eq!(
                    lhs.compatible_encoding(&rhs),
                    Encoding::compatible(a_enc, a_enc.classify(a), b_enc, b_enc.classify(b)),
                    "{a:?} {a_enc:?} / {b:?} {b_enc:?}"
                );
            }
        }
    }

    #[test]
    fn bytesplice_with_seven_bit_combines_to_seven_bit() {
        let globals = Globals::new_test();
        let mut s = RStringInner::from_str_scanned("abcdef");
        let repl = RStringInner::from_str_scanned("XY");
        assert_eq!(s.code_range(), CodeRange::SevenBit);
        assert_eq!(repl.code_range(), CodeRange::SevenBit);

        s.bytesplice_with(2, 2, &repl, &globals.store).unwrap();
        assert_eq!(s.as_bytes(), b"abXYef");
        assert_eq!(s.cr.get(), CodeRange::SevenBit);
        assert_eq!(s.encoding(), Encoding::UTF8);
    }

    #[test]
    fn bytesplice_with_seven_bit_plus_valid_is_valid() {
        let globals = Globals::new_test();
        let mut s = RStringInner::from_str_scanned("abcdef");
        let repl = RStringInner::from_str_scanned("あ"); // 3 bytes, Valid
        assert_eq!(s.code_range(), CodeRange::SevenBit);
        assert_eq!(repl.code_range(), CodeRange::Valid);

        s.bytesplice_with(2, 2, &repl, &globals.store).unwrap();
        assert_eq!(s.as_bytes(), "abあef".as_bytes());
        // SevenBit + Valid on aligned UTF-8 boundaries → Valid in O(1).
        assert_eq!(s.cr.get(), CodeRange::Valid);
    }

    #[test]
    fn bytesplice_with_valid_plus_valid_keeps_valid() {
        let globals = Globals::new_test();
        let mut s = RStringInner::from_str_scanned("xあy");
        let repl = RStringInner::from_str_scanned("いう");
        assert_eq!(s.code_range(), CodeRange::Valid);
        assert_eq!(repl.code_range(), CodeRange::Valid);

        // Replace the middle 3 bytes ("あ") with the 6-byte replacement.
        s.bytesplice_with(1, 3, &repl, &globals.store).unwrap();
        assert_eq!(s.as_bytes(), "xいうy".as_bytes());
        assert_eq!(s.cr.get(), CodeRange::Valid);
    }

    #[test]
    fn bytesplice_with_us_ascii_and_utf8_combine() {
        // Pure-ASCII Utf8 and UsAscii are compatible; CRuby keeps
        // the receiver's encoding when both sides are SevenBit. The
        // important guarantees here are (a) the call succeeds and
        // (b) cr stays SevenBit, since both sides are pure ASCII
        // and the result encoding is ASCII-compatible.
        let globals = Globals::new_test();
        let mut s = RStringInner::from_str_scanned("hi");
        s.set_encoding(Encoding::UsAscii);
        let repl = RStringInner::from_str_scanned("X");
        assert_eq!(s.encoding(), Encoding::UsAscii);
        assert_eq!(repl.encoding(), Encoding::UTF8);

        s.bytesplice_with(0, 1, &repl, &globals.store).unwrap();
        assert_eq!(s.as_bytes(), b"Xi");
        assert!(s.encoding().is_ascii_compatible());
        assert_eq!(s.cr.get(), CodeRange::SevenBit);
    }

    #[test]
    fn bytesplice_with_incompatible_encodings_errors() {
        // Sjis with a non-ASCII byte cannot be combined with a
        // non-ASCII UTF-8 replacement.
        let globals = Globals::new_test();
        let mut s = RStringInner::from_encoding_scanned(b"\x82\xa0", Encoding::Sjis(0)); // "あ" in Sjis
        let repl = RStringInner::from_str_scanned("え");
        assert!(s.bytesplice_with(0, 0, &repl, &globals.store).is_err());
    }

    #[test]
    fn bytesplice_with_breaks_utf8_boundary_stays_utf8() {
        // Splicing into the middle of a multi-byte UTF-8 character
        // produces broken bytes. The string keeps its UTF-8 tag and is
        // classified Broken: re-tagging it ASCII-8BIT would also declare
        // it valid, and CRuby reports `valid_encoding?` false instead.
        // `String#bytesplice` itself never gets here, rejecting a
        // non-boundary offset with IndexError as CRuby does; this is the
        // helper that `index_assign` also splices through.
        let globals = Globals::new_test();
        let mut s = RStringInner::from_str_scanned("あ"); // 3 bytes
        let repl = RStringInner::from_str_scanned("X");

        // Replace byte 1 (middle of "あ") — boundary check fails.
        s.bytesplice_with(1, 0, &repl, &globals.store).unwrap();
        assert_eq!(s.encoding(), Encoding::UTF8);
        assert_eq!(s.cr.get(), CodeRange::Broken);
    }
}

#[cfg(test)]
mod shared_string_tests {
    use super::*;

    /// The shared overlay is only sound if `SharedContent`'s fields sit
    /// exactly on the vendored SmallVec's capacity / heap-ptr / heap-len
    /// offsets (the JIT's inline `bytesize`/`getbyte` read shared strings
    /// through those offsets). Verify behaviourally against a spilled
    /// SmallVec rather than trusting the (non-repr(C)) SmallVec layout.
    #[test]
    fn shared_overlay_matches_spilled_smallvec_layout() {
        assert_eq!(
            std::mem::offset_of!(SharedContent, tag),
            smallvec::OFFSET_CAPA
        );
        assert_eq!(
            std::mem::offset_of!(SharedContent, ptr),
            smallvec::OFFSET_HEAP_PTR
        );
        assert_eq!(
            std::mem::offset_of!(SharedContent, len),
            smallvec::OFFSET_HEAP_LEN
        );
        assert_eq!(
            std::mem::size_of::<StringContent>(),
            std::mem::size_of::<SmallVec<[u8; STRING_INLINE_CAP]>>()
        );

        // A spilled owned buffer read through the `shared` overlay must
        // expose its heap ptr / len on the same offsets.
        let bytes: Vec<u8> = (0..100u8).collect();
        let inner = RStringInner::from(
            SmallVec::from_slice(&bytes),
            Encoding::Ascii8,
            CodeRange::Valid,
        );
        assert!(inner.owned_spilled());
        let (ptr, len) = unsafe { (inner.content.shared.ptr, inner.content.shared.len) };
        assert_eq!(ptr, inner.as_ptr());
        assert_eq!(len, inner.len());
        // ... and a real capacity can never collide with the tag.
        assert_ne!(unsafe { inner.content.shared.tag }, STRING_SHARED_TAG);
    }

    #[test]
    fn substring_shares_and_copy_on_write_isolates() {
        let _globals = Globals::new_test();
        let src: String = ('a'..='z').cycle().take(200).collect();
        let mut parent = Value::string(src.clone());
        assert!(parent.as_rstring_inner().owned_spilled());

        // Long suffix: shared, zero-copy.
        let mut child = string_substring(parent, 50, 200);
        assert!(child.as_rstring_inner().is_shared());
        // Parent has been converted into a sharer of the same hidden root.
        assert!(parent.as_rstring_inner().is_shared());
        let root = child.as_rstring_inner().shared_root().unwrap();
        assert_eq!(parent.as_rstring_inner().shared_root(), Some(root));
        assert!(root.is_frozen());
        assert_eq!(
            child.as_rstring_inner().as_bytes(),
            &src.as_bytes()[50..200]
        );
        assert_eq!(parent.as_rstring_inner().as_bytes(), src.as_bytes());
        // Both views alias the root's buffer (no copy happened).
        assert_eq!(
            unsafe { parent.as_rstring_inner().as_ptr().add(50) },
            child.as_rstring_inner().as_ptr()
        );

        // Mutating the parent copies it out; the child is unaffected.
        parent.as_rstring_inner_mut().set_byte(50, b'!');
        assert!(!parent.as_rstring_inner().is_shared());
        assert_eq!(parent.as_rstring_inner().as_bytes()[50], b'!');
        assert_eq!(child.as_rstring_inner().as_bytes()[0], src.as_bytes()[50]);

        // Mutating the child copies it out; the root stays intact.
        child.as_rstring_inner_mut().set_byte(0, b'?');
        assert!(!child.as_rstring_inner().is_shared());
        assert_eq!(root.as_rstring_inner().as_bytes(), src.as_bytes());

        // Short slices stay plain owned copies.
        let small = string_substring(parent, 0, 10);
        assert!(!small.as_rstring_inner().is_shared());

        // A substring of a sharer shares the same root (no chains).
        let mut parent2 = Value::string(src.clone());
        let c1 = string_substring(parent2, 10, 190);
        let c2 = string_substring(c1, 5, 120);
        assert_eq!(
            c2.as_rstring_inner().shared_root(),
            c1.as_rstring_inner().shared_root()
        );
        assert_eq!(c2.as_rstring_inner().as_bytes(), &src.as_bytes()[15..130]);
        let _ = &mut parent2;
    }

    /// A frozen String of `src`'s bytes whose buffer holds `spare` bytes
    /// past them.
    fn frozen_string_with_spare(src: &[u8], spare: usize) -> Value {
        let mut bytes = Vec::with_capacity(src.len() + spare);
        bytes.extend_from_slice(src);
        if spare == 0 {
            bytes = bytes.into_boxed_slice().into_vec();
        }
        let mut s = Value::string_from_inner(RStringInner::from(
            SmallVec::from_vec(bytes),
            Encoding::Ascii8,
            CodeRange::Valid,
        ));
        assert_eq!(s.as_rstring_inner().owned_capacity(), src.len() + spare);
        s.set_frozen();
        s
    }

    #[test]
    fn frozen_parent_is_its_own_root() {
        let _globals = Globals::new_test();
        let src: Vec<u8> = (b'0'..=b'9').cycle().take(120).collect();
        let parent = frozen_string_with_spare(&src, 8);
        let child = string_substring(parent, 0, 100);
        assert!(child.as_rstring_inner().is_shared());
        // No hidden root was created: the frozen parent serves directly.
        assert_eq!(child.as_rstring_inner().shared_root(), Some(parent));
        assert!(!parent.as_rstring_inner().is_shared());
        assert_eq!(child.as_rstring_inner().as_bytes(), &src[0..100]);
    }

    /// #2410: a frozen String whose buffer has no room for the NUL is not
    /// made the root of its slices, since `RSTRING_PTR` would grow (and
    /// move) the buffer under them. The buffer moves to a hidden root at
    /// the same address, and the string becomes a view of it.
    #[test]
    fn frozen_exact_fit_parent_gets_a_hidden_root() {
        let _globals = Globals::new_test();
        let src: Vec<u8> = (b'a'..=b'z').cycle().take(128).collect();
        let mut parent = frozen_string_with_spare(&src, 0);
        let addr = parent.as_rstring_inner().as_ptr();
        let mut child = string_substring(parent, 64, 128);
        let root = child.as_rstring_inner().shared_root().unwrap();
        assert_ne!(root, parent);
        assert!(parent.is_frozen());
        assert_eq!(parent.as_rstring_inner().shared_root(), Some(root));
        assert_eq!(root.as_rstring_inner().as_ptr(), addr);
        assert_eq!(parent.as_rstring_inner().as_ptr(), addr);
        assert_eq!(child.as_rstring_inner().as_ptr(), unsafe { addr.add(64) });

        // RSTRING_PTR of the parent copies it out, terminated; the root
        // and the slice keep the old buffer.
        let (p, n) = parent.as_rstring_inner_mut().c_rptr();
        assert_eq!(n, 128);
        assert_ne!(p as *const u8, addr);
        assert_eq!(unsafe { *p.add(n) }, 0);
        assert_eq!(unsafe { std::slice::from_raw_parts(p, n) }, &src[..]);
        assert!(!parent.as_rstring_inner().is_shared());
        assert_eq!(root.as_rstring_inner().as_ptr(), addr);
        assert_eq!(child.as_rstring_inner().as_ptr(), unsafe { addr.add(64) });
        assert_eq!(child.as_rstring_inner().as_bytes(), &src[64..128]);
        // ...once: the copy has the spare byte, so the parent is its own
        // root from here on, and its pointer stays.
        let (p2, _) = parent.as_rstring_inner_mut().c_rptr();
        assert_eq!(p2, p);
        let child2 = string_substring(parent, 10, 100);
        assert_eq!(child2.as_rstring_inner().shared_root(), Some(parent));
        let (p3, _) = parent.as_rstring_inner_mut().c_rptr();
        assert_eq!(p3, p);

        // The slice ends where the exact-fit root ends: copied out too.
        let (q, m) = child.as_rstring_inner_mut().c_rptr();
        assert_eq!(m, 64);
        assert_eq!(unsafe { *q.add(m) }, 0);
        assert_eq!(unsafe { std::slice::from_raw_parts(q, m) }, &src[64..128]);
    }

    /// #2710: a copy of a whole long String is a view of its buffer. A
    /// mutable one shares from `STRING_SHARE_COPY_MIN` bytes, through a
    /// hidden root; below that it is copied.
    #[test]
    fn copy_of_a_long_mutable_string_shares_its_buffer() {
        let _globals = Globals::new_test();
        let src = "m".repeat(STRING_SHARE_COPY_MIN);
        let mut parent = Value::string(src.clone());
        let addr = parent.as_rstring_inner().as_ptr();
        let _ = parent.as_rstring_inner().code_range();
        let mut copy = string_copy_inner(parent);
        assert!(copy.is_shared());
        assert!(parent.as_rstring_inner().is_shared());
        let root = copy.shared_root().unwrap();
        assert!(root.is_frozen());
        assert_eq!(parent.as_rstring_inner().shared_root(), Some(root));
        // The whole of it, in place, with the encoding and the cached
        // code range of the original.
        assert_eq!(copy.as_ptr(), addr);
        assert_eq!(copy.len(), src.len());
        assert_eq!(copy.encoding(), parent.as_rstring_inner().encoding());
        assert_eq!(copy.cr.get(), CodeRange::SevenBit);
        // A second copy is one more view of the same root.
        let again = string_copy_inner(parent);
        assert_eq!(again.shared_root(), Some(root));
        // Writing to the copy leaves the original alone, and the other
        // way round.
        copy.set_byte(0, b'X');
        assert!(!copy.is_shared());
        assert_eq!(parent.as_rstring_inner().as_bytes(), src.as_bytes());
        parent.as_rstring_inner_mut().set_byte(1, b'Y');
        assert!(!parent.as_rstring_inner().is_shared());
        assert_eq!(again.as_bytes(), src.as_bytes());
        assert_eq!(&copy.as_bytes()[..2], b"Xm");

        // One byte shorter: a copy of the bytes, and the original stays
        // the owner of its buffer.
        let short = Value::string("m".repeat(STRING_SHARE_COPY_MIN - 1));
        let copy = string_copy_inner(short);
        assert!(!copy.is_shared());
        assert!(!short.as_rstring_inner().is_shared());
        assert_ne!(copy.as_ptr(), short.as_rstring_inner().as_ptr());
    }

    /// A frozen String shares as soon as it is too long to live inline:
    /// it can never be written to, and with a spare byte in its buffer it
    /// is the root itself.
    #[test]
    fn copy_of_a_frozen_string_shares_past_the_inline_capacity() {
        let _globals = Globals::new_test();
        let src: Vec<u8> = (b'a'..=b'z').cycle().take(STRING_INLINE_CAP + 1).collect();
        let parent = frozen_string_with_spare(&src, 4);
        let copy = string_copy_inner(parent);
        assert_eq!(copy.shared_root(), Some(parent));
        assert!(!parent.as_rstring_inner().is_shared());
        assert_eq!(copy.as_bytes(), &src[..]);

        // With no spare byte the buffer moves to a hidden root (#2410).
        let parent = frozen_string_with_spare(&src, 0);
        let copy = string_copy_inner(parent);
        let root = copy.shared_root().unwrap();
        assert_ne!(root, parent);
        assert_eq!(parent.as_rstring_inner().shared_root(), Some(root));
        assert_eq!(copy.as_bytes(), &src[..]);

        // ...unless it is an fstring, which never becomes a view (#2559):
        // that one is copied.
        let mut fstr = frozen_string_with_spare(&src, 0);
        fstr.rvalue_mut().set_fstr();
        let copy = string_copy_inner(fstr);
        assert!(!copy.is_shared());
        assert!(!fstr.as_rstring_inner().is_shared());
        assert_eq!(copy.as_bytes(), &src[..]);

        // A String that fits inline is copied, frozen or not.
        let mut tiny = Value::string("t".repeat(STRING_INLINE_CAP));
        tiny.set_frozen();
        assert!(!string_copy_inner(tiny).is_shared());
    }

    #[test]
    fn concat_uses_final_storage() {
        let globals = Globals::new_test();
        let store = &globals.store;
        let suffix = RStringInner::from_str("!");
        for len in [STRING_INLINE_CAP - 1, STRING_INLINE_CAP, 1000] {
            let src = "a".repeat(len);
            let left = RStringInner::from_str(&src);
            let result = left.concat(&suffix, store).unwrap();
            assert_eq!(result.as_bytes(), format!("{src}!").as_bytes());
            assert_eq!(result.owned_capacity(), len + 1);
            assert_eq!(result.owned_spilled(), len >= STRING_INLINE_CAP);
        }

        let parent = Value::string("v".repeat(1000));
        let view = string_substring(parent, 10, 910);
        let left = view.as_rstring_inner();
        assert!(left.is_shared());
        let result = left.concat(left, store).unwrap();
        assert_eq!(result.as_bytes(), "v".repeat(1800).as_bytes());
        assert_eq!(result.owned_capacity(), 1800);
        assert!(left.is_shared());
        let empty = RStringInner::from_str("");
        assert!(left.concat(&empty, store).unwrap().is_shared());
    }

    /// A view that is appended to is detached into a buffer with the room
    /// `SmallVec` would have grown an exact-fit copy to: one allocation,
    /// not two.
    #[test]
    fn appending_to_a_view_detaches_with_room() {
        let _globals = Globals::new_test();
        let store = &_globals.store;
        let src = "v".repeat(1000);
        let parent = Value::string(src.clone());
        let mut view = string_substring(parent, 0, 1000);
        assert!(view.as_rstring_inner().is_shared());
        let tail = RStringInner::from_str("!");
        view.as_rstring_inner_mut().extend(&tail, store).unwrap();
        let inner = view.as_rstring_inner();
        assert!(!inner.is_shared());
        assert_eq!(inner.len(), 1001);
        assert_eq!(inner.owned_capacity(), 1024);
        assert_eq!(parent.as_rstring_inner().as_bytes(), src.as_bytes());

        // The inline `String#<<` asks for room before it retries.
        let mut view = string_substring(parent, 0, 1000);
        view.as_rstring_inner_mut().detach_for_append();
        assert!(!view.as_rstring_inner().is_shared());
        assert_eq!(view.as_rstring_inner().owned_capacity(), 1024);
        assert_eq!(view.as_rstring_inner().as_bytes(), src.as_bytes());
        // Nothing to do for a String that owns its buffer.
        let ptr = view.as_rstring_inner().as_ptr();
        view.as_rstring_inner_mut().detach_for_append();
        assert_eq!(view.as_rstring_inner().as_ptr(), ptr);
    }

    /// `encode` to an encoding that reads the same bytes re-tags them.
    #[test]
    fn retag_under_keeps_the_code_range_where_it_holds() {
        let mut s = RStringInner::from_str("abc");
        assert_eq!(s.code_range(), CodeRange::SevenBit);
        s.retag_under(Encoding::UsAscii);
        assert_eq!(s.encoding(), Encoding::UsAscii);
        assert_eq!(s.cr.get(), CodeRange::SevenBit);
        let mut s = RStringInner::from_str("é");
        assert_eq!(s.code_range(), CodeRange::Valid);
        let enc = s.encoding();
        s.retag_under(enc);
        assert_eq!(s.cr.get(), CodeRange::Valid);
        s.retag_under(Encoding::Ascii8);
        assert_eq!(s.cr.get(), CodeRange::Unknown);
        // No byte is 7-bit in UTF-16.
        let mut s = RStringInner::from_str("abc");
        let _ = s.code_range();
        s.retag_under(Encoding::Utf16Le);
        assert_eq!(s.cr.get(), CodeRange::Unknown);
    }

    #[test]
    fn clone_of_sharer_is_cheap_and_isolated() {
        let _globals = Globals::new_test();
        let src = "x".repeat(150);
        let parent = Value::string(src.clone());
        let child = string_substring(parent, 0, 150);
        assert!(child.as_rstring_inner().is_shared());
        let cloned = child.as_rstring_inner().clone();
        assert!(cloned.is_shared());
        assert_eq!(cloned.as_ptr(), child.as_rstring_inner().as_ptr());
        assert_eq!(cloned.as_bytes(), src.as_bytes());
    }
}

/// Whether `b` begins a character of UTF-8: any byte but a continuation
/// byte (`0b10xx_xxxx`). As a signed byte, the continuation bytes are
/// exactly those below -0x40.
#[inline(always)]
pub(crate) fn is_utf8_char_head(b: u8) -> bool {
    (b as i8) >= -0x40
}

/// The number of characters of valid UTF-8 `bytes`: the bytes that are
/// not continuation bytes, counted eight at a time.
pub(crate) fn utf8_char_count(bytes: &[u8]) -> usize {
    // A continuation byte has bit 7 set and bit 6 clear; with each
    // byte's bit 6 shifted up into bit 7, `cont` keeps bit 7 of exactly
    // the continuation bytes.
    const HIGH: u64 = 0x8080_8080_8080_8080;
    let words = bytes.chunks_exact(8);
    let rest = words.remainder();
    let mut cont = 0usize;
    for w in words {
        let w = u64::from_le_bytes(w.try_into().unwrap());
        cont += (w & !(w << 1) & HIGH).count_ones() as usize;
    }
    let tail = rest.iter().filter(|&&b| !is_utf8_char_head(b)).count();
    bytes.len() - cont - tail
}

/// The byte offset at which character `n` (counted from 0) of valid
/// UTF-8 `bytes` starts: `bytes.len()` when `bytes` has exactly `n`
/// characters, `None` when it has fewer.
///
/// CRuby's `str_utf8_nth` counts character heads a machine word at a
/// time; this counts them a 64-byte chunk at a time (a loop the
/// compiler vectorizes), skipping whole chunks while the count stays
/// at or below `n`, and walks bytes only inside the chunk where
/// character `n` starts.
pub(crate) fn utf8_nth_char_offset(bytes: &[u8], n: usize) -> Option<usize> {
    const CHUNK: usize = 64;
    let mut seen = 0usize;
    let mut off = 0usize;
    for chunk in bytes.chunks_exact(CHUNK) {
        let heads = utf8_char_count(chunk);
        if seen + heads > n {
            break;
        }
        seen += heads;
        off += CHUNK;
    }
    for (i, &b) in bytes[off..].iter().enumerate() {
        if is_utf8_char_head(b) {
            if seen == n {
                return Some(off + i);
            }
            seen += 1;
        }
    }
    (seen == n).then_some(bytes.len())
}

#[cfg(test)]
mod utf8_char_offset_tests {
    use super::{utf8_char_count, utf8_nth_char_offset};

    /// Valid UTF-8 mixing 1- to 4-byte characters, long enough to cross
    /// several 8-byte words and 64-byte chunks at every alignment.
    fn sample() -> String {
        "ab\u{e9}c\u{3042}d\u{1F600}e".repeat(23) + "xyz"
    }

    #[test]
    fn count_matches_chars() {
        let s = sample();
        for start in 0..s.len() {
            for end in start..=s.len() {
                if s.is_char_boundary(start) && s.is_char_boundary(end) {
                    let sub = &s[start..end];
                    assert_eq!(utf8_char_count(sub.as_bytes()), sub.chars().count());
                }
            }
        }
        assert_eq!(utf8_char_count(b""), 0);
    }

    #[test]
    fn nth_offset_matches_char_indices() {
        for s in [
            sample(),
            String::new(),
            "x".into(),
            "\u{1F600}".into(),
            "a".repeat(130),
        ] {
            let bytes = s.as_bytes();
            let n = s.chars().count();
            for (i, (off, _)) in s.char_indices().enumerate() {
                assert_eq!(utf8_nth_char_offset(bytes, i), Some(off), "{s:?} {i}");
            }
            assert_eq!(utf8_nth_char_offset(bytes, n), Some(bytes.len()));
            assert_eq!(utf8_nth_char_offset(bytes, n + 1), None);
            assert_eq!(utf8_nth_char_offset(bytes, n + 100), None);
        }
    }
}
