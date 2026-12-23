//! What a write stream's converter carries from one write to the next.
//!
//! CRuby keeps one converter per stream (`fptr->writeconv`), feeds it
//! every write as partial input and finishes it when the stream is
//! closed. The conversion itself is `builtins::io::bytes_for_write`'s, a
//! one-shot conversion per write; [`WriteConv`] is the state that makes
//! those pieces one text: the ISO-2022-JP character set in effect, the
//! byte order mark already written, the kana CP50220 waits with, and the
//! opening quote of `xml: :attr`.

const ESC: u8 = 0x1b;
/// The designation of ASCII, which ends an ISO-2022-JP text.
const TO_ASCII: &[u8] = b"\x1b(B";

/// The state of a stream's write converter. One lives in the stream's
/// write buffer from the first converted write until the stream is
/// closed or given other encodings.
#[derive(Debug, Clone, Default)]
pub(crate) struct WriteConv {
    /// The opening quote of `xml: :attr` has been written.
    pub(crate) quoted: bool,
    /// The escape sequence of the character set in effect; empty for
    /// ASCII.
    designation: Vec<u8>,
    /// The byte order mark has been written.
    bom_written: bool,
    /// Text read and not written yet, in the encoding the last step
    /// reads: a half-width kana that a sound mark could follow, which
    /// CP50220 writes as one character with the mark.
    pub(crate) held: Vec<u8>,
    /// What closing the stream writes behind everything else.
    pub(crate) end: Vec<u8>,
}

impl WriteConv {
    /// `out`, a whole ISO-2022-JP text (it starts and ends in ASCII), as
    /// the continuation of what has been written: the escape sequence it
    /// starts with is left out when it names the character set in
    /// effect, and the one that ends it is left for the next write, or
    /// for the end of the stream.
    pub(crate) fn continue_escapes(&mut self, mut out: Vec<u8>) -> Vec<u8> {
        if out.is_empty() {
            return out;
        }
        if out[0] != ESC {
            if !self.designation.is_empty() {
                out.splice(0..0, TO_ASCII.iter().copied());
            }
        } else if !self.designation.is_empty() && out.starts_with(&self.designation) {
            out.drain(..self.designation.len());
        }
        if out.ends_with(TO_ASCII) {
            out.truncate(out.len() - TO_ASCII.len());
            // Without another escape in it, the text is the rest of the
            // character set it continues.
            if let Some(at) = out.iter().rposition(|&b| b == ESC) {
                self.designation = out[at..at + escape_len(&out[at..])].to_vec();
            }
        } else {
            self.designation.clear();
        }
        out
    }

    /// `out`, a whole ISO-2022-JP text, as the last one of the stream:
    /// [`Self::continue_escapes`] and the return to ASCII.
    pub(crate) fn finish_escapes(&self, out: Vec<u8>) -> Vec<u8> {
        let mut last = self.clone();
        let mut out = last.continue_escapes(out);
        if !last.designation.is_empty() {
            out.extend_from_slice(TO_ASCII);
        }
        out
    }

    /// `out`, a whole text that starts with the byte order mark `bom`,
    /// without the mark when the stream has one already.
    pub(crate) fn continue_bom(&mut self, mut out: Vec<u8>, bom: &[u8]) -> Vec<u8> {
        if out.starts_with(bom) {
            if self.bom_written {
                out.drain(..bom.len());
            }
            self.bom_written = true;
        }
        out
    }
}

/// The length of the escape sequence `text` starts with: `ESC $ ( D` has
/// four bytes, the others (`ESC $ B`, `ESC ( I`, …) three.
fn escape_len(text: &[u8]) -> usize {
    let len = if text.get(1..3) == Some(b"$(") { 4 } else { 3 };
    len.min(text.len())
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn escapes_continue_across_writes() {
        let mut conv = WriteConv::default();
        let mut write = |s: &[u8]| conv.continue_escapes(s.to_vec());
        assert_eq!(write(b""), b"");
        assert_eq!(write(b"a"), b"a");
        assert_eq!(write(b"\x1b$B$\"\x1b(B"), b"\x1b$B$\"");
        assert_eq!(write(b"\x1b$B$$\x1b(B"), b"$$");
        assert_eq!(write(b"a"), b"\x1b(Ba");
        assert_eq!(write(b"a\x1b(I6\x1b(B"), b"a\x1b(I6");
        assert_eq!(write(b"\x1b$(D+1\x1b(B"), b"\x1b$(D+1");
        assert_eq!(write(b"\x1b$(D+1\x1b(B"), b"+1");
        assert_eq!(write(b"\x1b$(D+1\x1b(Bb"), b"+1\x1b(Bb");
        assert_eq!(conv.finish_escapes(vec![]), b"");
        conv.continue_escapes(b"\x1b$B$\"\x1b(B".to_vec());
        assert_eq!(conv.finish_escapes(vec![]), b"\x1b(B");
        assert_eq!(conv.finish_escapes(b"\"".to_vec()), b"\x1b(B\"");
        assert_eq!(
            conv.finish_escapes(b"\x1b$B%+\x1b(B".to_vec()),
            b"%+\x1b(B"
        );
    }

    #[test]
    fn one_byte_order_mark() {
        let mut conv = WriteConv::default();
        assert_eq!(conv.continue_bom(vec![], b"\xfe\xff"), b"");
        assert_eq!(
            conv.continue_bom(b"\xfe\xff\0a".to_vec(), b"\xfe\xff"),
            b"\xfe\xff\0a"
        );
        assert_eq!(conv.continue_bom(b"\xfe\xff\0b".to_vec(), b"\xfe\xff"), b"\0b");
    }
}
