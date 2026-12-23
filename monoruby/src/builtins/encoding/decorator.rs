//! The decorators of an `Encoding::Converter`: `xml:` and the newline
//! ones (#2682).
//!
//! In CRuby a decorator is a transcoder of its own, put after the hops
//! of the conversion — or in front of the last one, when that one
//! writes text a byte-wise rewrite cannot read (the code units of
//! UTF-16 / UTF-32, the escape sequences of ISO-2022-JP). Either way
//! it sees the *converted* text, a character at a time, and keeps what
//! a chunk left it in the middle of: a CR that may be the first half
//! of a CRLF, a quote that is open.
//!
//! Here the conversion is one call ([`stream_convert`]) and the
//! decorators run over what it wrote, reading it the way the
//! destination lays it out ([`Layout`]). What the converter *inserts*
//! — a replacement, the `&#x3042;` of an undefined character — is not
//! decorated in CRuby (`rb_econv_insert_output` writes behind the
//! decorators), so the conversion runs without `invalid:` / `undef:`
//! and the errors it stops on are answered here, between two runs of
//! decorated text.

use super::*;
use crate::value::Encoding;
use crate::value::rvalue::{ConverterInner, DecoratorState};
use std::borrow::Cow;

/// How a decorator finds the ASCII characters in the destination's
/// text.
#[derive(Debug, Clone, Copy)]
enum Layout {
    /// One byte each, and no other character has such a byte where it
    /// matters: every ASCII-compatible encoding.
    Bytes,
    /// As `Bytes`, while the designation is ASCII's.
    Iso2022,
    /// One byte each, but not ASCII's: IBM037.
    Ebcdic,
    /// A code unit of `width` bytes.
    Wide { width: usize, big: bool },
}

/// The decorators of one converter.
#[derive(Debug, Clone, Copy)]
pub(super) struct Decorators {
    flags: i64,
    layout: Layout,
}

impl Decorators {
    /// The decorators `conv` was opened with, over text of `dst` (the
    /// concrete encoding the stream writes); `None` when it has none.
    pub(super) fn of(conv: &ConverterInner, dst: Encoding) -> Option<Self> {
        let flags = conv.flags().decorators();
        // `UNDEF_HEX_CHARREF` asked for on its own is answered the
        // same way, with nothing to decorate, and so are `invalid:
        // :replace` and `undef: :replace`: the stream reports each
        // error and the loop writes the converter's replacement,
        // whichever branch of the stream the pair runs through
        // (#2941). Between two ISO-2022-JP encodings the stream keeps
        // doing it itself: the loop has one designation to carry from
        // run to run, and there it would need the reader's and the
        // writer's.
        let replaces = (conv.flags().invalid_replace() || conv.flags().undef_replace())
            && !(jis_wrapper(conv.src()).is_some() && jis_wrapper(dst).is_some());
        let answers = conv.flags().undef_hex_charref() || replaces;
        if flags == 0 && !answers {
            return None;
        }
        let layout = match dst {
            Encoding::Utf16Le => Layout::Wide {
                width: 2,
                big: false,
            },
            Encoding::Utf16Be => Layout::Wide {
                width: 2,
                big: true,
            },
            Encoding::Utf32Le => Layout::Wide {
                width: 4,
                big: false,
            },
            Encoding::Utf32Be => Layout::Wide {
                width: 4,
                big: true,
            },
            _ if jis_wrapper(dst).is_some() => Layout::Iso2022,
            _ if is_ibm037(dst) => Layout::Ebcdic,
            _ => Layout::Bytes,
        };
        Some(Self { flags, layout })
    }

    /// Whether there is anything to decorate with. A converter that
    /// only replaces has nothing: its loop writes what the stream
    /// wrote.
    pub(super) fn decorates(&self) -> bool {
        self.flags != 0
    }

    fn has(&self, bit: i64) -> bool {
        self.flags & bit != 0
    }

    /// Whether the conversion's last step is one that is asked at
    /// the end of the input and may have nothing to write (a `finish`
    /// function, in CRuby's transcoders; `xml_attr_quote` always
    /// writes). The decorators are the last steps only where the
    /// destination is ASCII-compatible; in front of a hop into
    /// UTF-16 / UTF-32 or IBM037 it is that hop that ends, and it has
    /// nothing to do there, while the ISO-2022-JP writers close their
    /// designation.
    pub(super) fn ends_with_a_step(&self) -> bool {
        match self.layout {
            Layout::Bytes => self.has(ECONV_UNIVERSAL_NEWLINE | ECONV_LF_NEWLINE),
            Layout::Iso2022 => true,
            Layout::Ebcdic | Layout::Wide { .. } => false,
        }
    }

    /// One ASCII character, as the destination spells it.
    fn emit(&self, out: &mut Vec<u8>, c: u8) {
        match self.layout {
            Layout::Wide { width, big } => {
                let at = out.len();
                out.resize(at + width, 0);
                out[if big { at + width - 1 } else { at }] = c;
            }
            Layout::Ebcdic => out.extend(latin1_bytes_to_ibm037(&[c])),
            _ => out.push(c),
        }
    }

    /// The newline decorator, the last in the line.
    fn newline(&self, st: &mut DecoratorState, c: u8, out: &mut Vec<u8>) {
        if self.has(ECONV_UNIVERSAL_NEWLINE | ECONV_LF_NEWLINE) {
            // CR and CRLF are LF, so a CR waits for what follows it.
            if st.cr_held {
                st.cr_held = false;
                self.emit(out, b'\n');
                if c == b'\n' {
                    return;
                }
            }
            if c == b'\r' {
                st.cr_held = true;
                return;
            }
            self.emit(out, c);
        } else if c == b'\n' && self.has(ECONV_CRLF_NEWLINE) {
            self.emit(out, b'\r');
            self.emit(out, b'\n');
        } else if c == b'\n' && self.has(ECONV_CR_NEWLINE) {
            self.emit(out, b'\r');
        } else {
            self.emit(out, c);
        }
    }

    /// `xml_attr_quote` opens with the first thing that reaches it.
    fn open(&self, st: &mut DecoratorState, out: &mut Vec<u8>) {
        if self.has(ECONV_XML_ATTR_QUOTE) && !st.quote_open {
            st.quote_open = true;
            self.newline(st, b'"', out);
        }
    }

    /// An ASCII character of the converted text.
    fn ascii(&self, st: &mut DecoratorState, c: u8, out: &mut Vec<u8>) {
        self.open(st, out);
        let escaped: &[u8] = match c {
            b'&' if self.has(ECONV_XML_TEXT | ECONV_XML_ATTR_CONTENT) => b"&amp;",
            b'<' if self.has(ECONV_XML_TEXT | ECONV_XML_ATTR_CONTENT) => b"&lt;",
            b'>' if self.has(ECONV_XML_TEXT | ECONV_XML_ATTR_CONTENT) => b"&gt;",
            b'"' if self.has(ECONV_XML_ATTR_CONTENT) => b"&quot;",
            b'\'' if self.has(ECONV_XML_ATTR_CONTENT) => b"&apos;",
            _ => {
                self.newline(st, c, out);
                return;
            }
        };
        for &c in escaped {
            self.newline(st, c, out);
        }
    }

    /// Anything else: it goes through as it is, behind whatever the
    /// decorators were holding.
    fn other(&self, st: &mut DecoratorState, bytes: &[u8], out: &mut Vec<u8>) {
        self.open(st, out);
        if st.cr_held {
            st.cr_held = false;
            self.emit(out, b'\n');
        }
        out.extend_from_slice(bytes);
    }

    /// Write `bytes`, text of the destination, to `out`: decorated, or
    /// (`inserted`) as it is — a replacement, a character reference,
    /// an escape sequence.
    pub(super) fn feed(
        &self,
        st: &mut DecoratorState,
        bytes: &[u8],
        out: &mut Vec<u8>,
        inserted: bool,
    ) {
        if !self.decorates() {
            out.extend_from_slice(bytes);
            return;
        }
        match self.layout {
            Layout::Bytes => {
                if inserted {
                    if !bytes.is_empty() {
                        self.other(st, bytes, out);
                    }
                    return;
                }
                for &b in bytes {
                    if b < 0x80 {
                        self.ascii(st, b, out);
                    } else {
                        self.other(st, &[b], out);
                    }
                }
            }
            Layout::Ebcdic => {
                if inserted {
                    if !bytes.is_empty() {
                        self.other(st, bytes, out);
                    }
                    return;
                }
                for &b in bytes {
                    match ibm037_to_utf8(&[b]).chars().next() {
                        Some(c) if c.is_ascii() => self.ascii(st, c as u8, out),
                        _ => self.other(st, &[b], out),
                    }
                }
            }
            Layout::Wide { width, big } => {
                if inserted {
                    if !bytes.is_empty() {
                        self.other(st, bytes, out);
                    }
                    return;
                }
                for unit in bytes.chunks(width) {
                    let (low, high) = match (unit.len() == width, big) {
                        (false, _) => (0x80, &unit[..0]),
                        (true, true) => (unit[width - 1], &unit[..width - 1]),
                        (true, false) => (unit[0], &unit[1..]),
                    };
                    if low < 0x80 && high.iter().all(|b| *b == 0) {
                        self.ascii(st, low, out);
                    } else {
                        self.other(st, unit, out);
                    }
                }
            }
            Layout::Iso2022 => {
                for &b in bytes {
                    if st.escape_len > 0 {
                        // Inside an escape sequence: `ESC ( F`,
                        // `ESC $ F` or `ESC $ ( F`.
                        let n = st.escape_len as usize;
                        st.escape[n] = b;
                        st.escape_len += 1;
                        let seq = &st.escape[..n + 1];
                        let done = match seq {
                            [_, b'('] | [_, b'$'] | [_, b'$', b'('] => false,
                            _ => true,
                        };
                        if done {
                            st.designated = !matches!(seq, [_, b'(', b'B']);
                            out.extend_from_slice(seq);
                            st.escape_len = 0;
                        }
                    } else if b == 0x1b {
                        // What the decorators hold is ASCII, and has
                        // to be written while the designation still
                        // is.
                        self.other(st, &[], out);
                        st.escape[0] = b;
                        st.escape_len = 1;
                    } else if st.designated {
                        out.push(b);
                    } else if b < 0x80 && !inserted {
                        self.ascii(st, b, out);
                    } else {
                        self.other(st, &[b], out);
                    }
                }
            }
        }
    }

    /// The end of the input: the closing quote, and a CR nothing
    /// followed.
    pub(super) fn close(&self, st: &mut DecoratorState, out: &mut Vec<u8>) {
        if st.closed {
            return;
        }
        st.closed = true;
        if matches!(self.layout, Layout::Iso2022) && st.designated {
            self.feed(st, b"\x1b(B", out, true);
        }
        self.open(st, out);
        if self.has(ECONV_XML_ATTR_QUOTE) {
            self.newline(st, b'"', out);
        }
        if st.cr_held {
            st.cr_held = false;
            self.emit(out, b'\n');
        }
    }

    /// The closing escape of an ISO-2022-JP destination, written by
    /// `#finish` rather than by the stream.
    pub(super) fn designate_ascii(&self, st: &mut DecoratorState, out: &mut Vec<u8>) {
        self.feed(st, b"\x1b(B", out, true);
    }
}

/// `&#x3042;` for the character an `:undefined_conversion` stopped on
/// — or `None` when the bytes it names are not a character at all (a
/// source byte with no Unicode meaning), which stays the error it is.
fn hex_charref(meta: &ErrMeta, src: Encoding, dst: Encoding, store: &Store) -> Option<String> {
    // The bytes are in the encoding of the hop that gave up: the
    // UTF-8 pivot for most pairs, the source where it has no pivot.
    let stage = match &meta.stage {
        Some((from, _)) => from.clone(),
        None => error_stage_names(src, dst, meta.decode_stage).0,
    };
    let text = match Encoding::try_from_str(&stage) {
        Ok(enc) if !enc.is_utf8_compatible() => String::from_utf8(
            transcode_bytes_with_opts(
                &meta.error_bytes,
                enc,
                Encoding::UTF8,
                &TranscodeOpts::DEFAULT,
                store,
            )
            .ok()?,
        )
        .ok()?,
        _ => std::str::from_utf8(&meta.error_bytes).ok()?.to_string(),
    };
    if text.is_empty() {
        return None;
    }
    Some(
        text.chars()
            .map(|c| format!("&#x{:X};", c as u32))
            .collect(),
    )
}

/// [`stream_convert`] for a converter with decorators.
///
/// The conversion is run strictly; an error the converter's flags
/// answer (`invalid: :replace`, `undef: :replace`, the character
/// reference `xml:` asks for) is answered here and the run goes on
/// behind it, so that only converted text is decorated. `close` says
/// the input ends with this call: a run that reaches its end then
/// writes what the decorators end with.
///
/// The count is of `input`, as `stream_convert`'s is.
///
/// `max_dst_bytes` is for a converter that only replaces, which stops
/// where the stream alone would: at the character the destination has
/// no room for. What is written past it is the end of a replacement,
/// for the caller to hold. A converter with decorators is given no cap
/// and the caller holds back what its own does not take.
#[allow(clippy::too_many_arguments)]
pub(super) fn decorated_stream(
    conv: &mut ConverterInner,
    deco: &Decorators,
    input: &[u8],
    src: Encoding,
    dst: Encoding,
    max_dst_bytes: Option<usize>,
    partial_input: bool,
    close: bool,
    opts: &TranscodeOpts,
    store: &Store,
) -> (StreamConvertResult, usize, Vec<u8>, ErrMeta) {
    debug_assert!(max_dst_bytes.is_none() || !deco.decorates());
    let mut st = conv.decorators();
    let hex = conv.flags().undef_hex_charref();
    let mut strict = opts.clone();
    strict.invalid_replace = false;
    strict.undef_replace = false;
    // The replacement is the converter's own (`#replacement`), which
    // is not always what the destination would choose: `?` for a
    // `UTF8-MAC` source into UTF-8.
    let with_default;
    let opts = if opts.replace.is_none() {
        let text = inserted_replacement(insert_encoding(conv.src(), conv.dst()));
        with_default = TranscodeOpts {
            replace: Some(text.to_string()),
            ..opts.clone()
        };
        &with_default
    } else {
        opts
    };
    // `held` and then `input[pos..]` is what is left to read. `held` is
    // what the decoder had read and not written when it met bytes that
    // are no character: the last character of a `UTF8-MAC` source, in
    // case a mark followed.
    let mut pos = 0usize;
    let mut held: Vec<u8> = vec![];
    // How much of the input a run is given. The first gets all of it;
    // once an error has cut one short the next ones get about as much
    // as that one got through, and more again while nothing is wrong,
    // or a long text with many replacements would be decoded to its end
    // for each of them.
    const SHORTEST_RUN: usize = if cfg!(test) { 4 } else { 16 };
    // Two ISO-2022-JP encodings have to be given it all: a run hands on
    // one designation, and the next would need the reader's and the
    // writer's.
    let two_designations = jis_wrapper(src).is_some() && jis_wrapper(dst).is_some();
    let mut run = usize::MAX;
    let mut out: Vec<u8> = vec![];
    let mut src = src;
    loop {
        // A dummy `UTF-16` / `UTF-32` source is the dummy up to its
        // BOM, and what the BOM named from there on.
        let settled = dummy_wide_source(src, &input[pos..]).map(|(wide, _)| wide);
        let end = pos.saturating_add(run).min(input.len());
        let last = end == input.len();
        let left = if held.is_empty() {
            Cow::Borrowed(&input[pos..end])
        } else {
            Cow::Owned([held.as_slice(), &input[pos..end]].concat())
        };
        let (result, consumed, converted, mut meta) = stream_convert(
            &left,
            src,
            dst,
            max_dst_bytes.map(|max| max.saturating_sub(out.len())),
            partial_input || !last,
            &strict,
            store,
        );
        if let Some(wide) = settled
            && consumed > 0
        {
            src = wide;
        }
        // The character a capped destination stopped at is converted,
        // so it is not held any more though it does not count as
        // consumed.
        let (consumed, consumed_of_held) = if meta.dst_full_out.is_empty() {
            (consumed, consumed)
        } else {
            let through = consumed + meta.dst_full_extra;
            let from = consumed.max(held.len());
            meta.dst_full_extra = through.saturating_sub(from);
            (from, through)
        };
        let consumed = if consumed_of_held < held.len() {
            // What is still held is the converter's to keep: it is not
            // in the caller's source any more.
            meta.hold_src.extend_from_slice(&held[consumed_of_held..]);
            0
        } else {
            consumed - held.len()
        };
        let unread = held.len() + input.len() - pos;
        strict.iso_state = meta.iso_state_out;
        deco.feed(&mut st, &converted, &mut out, false);
        if !last
            && matches!(
                result,
                StreamConvertResult::Finished | StreamConvertResult::SourceBufferEmpty
            )
        {
            held = meta.hold_src;
            pos += consumed;
            run = run.saturating_mul(4);
            continue;
        }
        // What goes in for the error, as an option set whose
        // replacement it is.
        let insertion = match result {
            StreamConvertResult::UndefinedConversion if hex => hex_charref(&meta, src, dst, store)
                .map(|refs| {
                    Cow::Owned(TranscodeOpts {
                        replace: Some(refs),
                        ..TranscodeOpts::default()
                    })
                }),
            StreamConvertResult::UndefinedConversion if opts.undef_replace => {
                Some(Cow::Borrowed(opts))
            }
            StreamConvertResult::InvalidByteSequence | StreamConvertResult::IncompleteInput
                if opts.invalid_replace =>
            {
                Some(Cow::Borrowed(opts))
            }
            _ => None,
        };
        let Some(insertion) = insertion else {
            if close
                && deco.decorates()
                && matches!(result, StreamConvertResult::Finished)
                && !st.closed
            {
                // What the conversion's last step writes at the end:
                // the escape back to ASCII of an ISO-2022-JP writer
                // (the stream's own, or the one `close` adds), the
                // line feed for a CR the last newline decorator held.
                // A closing quote comes from a step in front of it,
                // and is what takes an ISO-2022-JP writer back to
                // ASCII, or what ends the wait for a LF.
                let quoted = deco.has(ECONV_XML_ATTR_QUOTE);
                st.close_wrote = !quoted
                    && match deco.layout {
                        Layout::Iso2022 => st.designated || converted.ends_with(b"\x1b(B"),
                        Layout::Bytes => st.cr_held,
                        Layout::Ebcdic | Layout::Wide { .. } => false,
                    };
                deco.close(&mut st, &mut out);
            }
            conv.set_decorators(st);
            meta.iso_state_out = strict.iso_state;
            return (result, pos + consumed, out, meta);
        };
        // The insertion goes in ahead of what the decoder is holding
        // when there is another step to insert in front of (CRuby's
        // `rb_econv_insert_output`), and behind it otherwise. What is
        // held is read again before the rest.
        held = std::mem::take(&mut meta.hold_src);
        if !held.is_empty() && !mac_replacement_leads(dst) {
            let (_, _, text, _) = stream_convert(
                &std::mem::take(&mut held),
                src,
                dst,
                None,
                false,
                &strict,
                store,
            );
            deco.feed(&mut st, &text, &mut out, false);
        }
        // CRuby inserts in front of the hop that writes the escape
        // sequences, so the insertion is written in the designation
        // the text is in, as that hop would.
        let stateful = jis_wrapper(dst).and_then(|w| {
            (w.write)(
                &insertion.replace_bytes(w.inner, store),
                strict.iso_state,
                false,
            )
            .ok()
        });
        let insertion = match stateful {
            Some((bytes, state)) => {
                strict.iso_state = state;
                bytes
            }
            None => insertion.replace_bytes(dst, store),
        };
        deco.feed(&mut st, &insertion, &mut out, true);
        let next = if matches!(result, StreamConvertResult::IncompleteInput) {
            // The tail that was half a character is what the
            // insertion stands for.
            input.len()
        } else {
            // The read-again bytes are read again.
            (pos + consumed).saturating_sub(meta.readagain_bytes.len())
        };
        if max_dst_bytes.is_some_and(|max| out.len() > max) {
            // The replacement is what the destination has no room for.
            // The read-again bytes stay the converter's.
            conv.set_decorators(st);
            let meta = ErrMeta {
                iso_state_out: strict.iso_state,
                hold_src: held,
                dst_full_extra: (pos + consumed).saturating_sub(next),
                ..ErrMeta::default()
            };
            return (StreamConvertResult::DestinationBufferFull, next, out, meta);
        }
        if held.len() + input.len() - next >= unread && unread > 0 {
            // An error that took nothing cannot be stepped over; it
            // is the answer.
            conv.set_decorators(st);
            meta.iso_state_out = strict.iso_state;
            meta.hold_src = held;
            return (result, pos, out, meta);
        }
        if !two_designations {
            run = SHORTEST_RUN.max(2 * next.saturating_sub(pos));
        }
        pos = next;
    }
}
