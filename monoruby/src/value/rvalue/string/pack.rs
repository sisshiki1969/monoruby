use super::*;

#[derive(Debug)]
struct TemplateNode {
    template: Template,
    endian: Endianness,
    /// repeat times. None for repeat until end.
    repeat: Option<usize>,
    /// whether a count was explicitly given (vs. default of 1)
    explicit_count: bool,
}

#[derive(Debug, Clone, Copy)]
enum Template {
    Ascii,
    AsciiTrim,
    CString,
    BitString,
    Hex,
    I8,
    U8,
    I16,
    U16,
    I32,
    U32,
    I64,
    U64,
    F32,
    F64,
    Utf8,
    Null,
    Back,
    AtPos,
    Base64,
    QuotedPrintable,
    UuEncoded,
    BerCompressedInt,
    /// 'p' — pointer to null-terminated string
    Pointer,
    /// 'P' — pointer to fixed-length string
    PointerFixed,
    /// 'R' — ULEB128 unsigned variable-length integer (Ruby 4.1+)
    UlebUnsigned,
    /// 'r' — SLEB128 signed variable-length integer (Ruby 4.1+)
    SlebSigned,
    /// '^' — current byte offset since the start of unpacking
    /// (Ruby 4.1+)
    Offset,
}

#[derive(Debug, Clone, Copy)]
enum Endianness {
    Big,
    Little,
}

struct ByteIter<'a> {
    slice: &'a [u8],
    i: usize,
}

impl<'a> ByteIter<'a> {
    fn new(slice: &'a [u8]) -> Self {
        ByteIter { slice, i: 0 }
    }

    fn next(&mut self) -> Option<u8> {
        if self.i < self.slice.len() {
            let b = self.slice[self.i];
            self.i += 1;
            Some(b)
        } else {
            None
        }
    }

    fn is_empty(&self) -> bool {
        self.i >= self.slice.len()
    }

    fn remaining(&self) -> &'a [u8] {
        &self.slice[self.i..]
    }

    fn advance(&mut self, n: usize) {
        self.i = (self.i + n).min(self.slice.len());
    }

    fn take(&mut self, n: usize) -> &'a [u8] {
        let end = (self.i + n).min(self.slice.len());
        let slice = &self.slice[self.i..end];
        self.i = end;
        slice
    }

    fn back(&mut self) -> Option<()> {
        if self.i > 0 {
            self.i -= 1;
            Some(())
        } else {
            None
        }
    }

    fn next_chunk<const N: usize>(&mut self) -> Option<&[u8; N]> {
        if self.i + N <= self.slice.len() {
            let chunk: &[u8; N] =
                unsafe { &*(&self.slice[self.i..self.i + N] as *const _ as *const [u8; N]) };
            self.i += N;
            Some(chunk)
        } else {
            None
        }
    }
}

/// `unpack1` of one fixed-width numeric directive, the mirror of
/// [`pack_single_numeric`]. A string too short for the directive yields
/// `nil`, as the general path does.
fn unpack1_single_numeric(packed: &[u8], template: &str) -> Option<Value> {
    let (dir, width, big) = single_numeric_directive(template)?;
    if packed.len() < width {
        return Some(Value::nil());
    }
    let b = &packed[..width];
    let mut raw = [0u8; 8];
    if big {
        raw[8 - width..].copy_from_slice(b);
    } else {
        raw[..width].copy_from_slice(b);
    }
    let bits = if big {
        u64::from_be_bytes(raw)
    } else {
        u64::from_le_bytes(raw)
    };
    Some(match dir {
        b'c' => Value::integer(bits as u8 as i8 as i64),
        b'C' => Value::integer(bits as u8 as i64),
        b's' => Value::integer(bits as u16 as i16 as i64),
        b'S' | b'v' | b'n' => Value::integer(bits as u16 as i64),
        b'i' | b'l' => Value::integer(bits as u32 as i32 as i64),
        b'I' | b'L' | b'V' | b'N' => Value::integer(bits as u32 as i64),
        b'q' | b'j' => Value::integer(bits as i64),
        b'Q' | b'J' => Value::integer_from_u64(bits),
        b'e' | b'f' | b'F' | b'g' => Value::float(f32::from_bits(bits as u32) as f64),
        _ => Value::float(f64::from_bits(bits)),
    })
}

/// `packed` is the whole string; unpacking starts at `base_offset`
/// (`offset:`), and `@n` positions are absolute in `packed`.
/// The hidden ivar under which `pack('p'/'P')` records the String
/// objects whose data pointers it wrote (CRuby's `str_associate`). A
/// `/`-prefixed name is an internal slot: invisible to
/// `#instance_variables`, Marshal and inspection, but copied by `dup` —
/// which is exactly why `packed.dup.unpack("P5")` works and
/// `packed.to_sym.to_s.unpack("P5")` raises.
pub(crate) fn associated_ivar() -> IdentId {
    IdentId::_PACKED_POINTERS
}

pub(crate) fn unpack(
    packed: &[u8],
    template: &str,
    once: bool,
    base_offset: usize,
    associated: Option<Value>,
) -> Result<Value> {
    if once
        && let Some(value) = unpack1_single_numeric(&packed[base_offset..], template)
    {
        return Ok(value);
    }
    let mut template = parse_template(template, true)?;
    if once {
        // `unpack1` yields the first *value*: the position directives
        // (`@`, `x`, `X`) ahead of it produce none and must stay, so
        // `"…".unpack1("@3E")` reads the double at byte 3 rather than
        // stopping at the `@` with nothing (ActiveSupport's cache
        // coder addresses every field of its header that way).
        let first_value = template
            .iter()
            .position(|n| !matches!(n.template, Template::AtPos | Template::Null | Template::Back))
            .map_or(template.len(), |i| i + 1);
        template.truncate(first_value);
    }

    let mut b = ByteIter::new(packed);
    b.i = base_offset;
    let mut ary = Vec::new();

    macro_rules! unpack {
        ($size: expr, $type: ident, $repeat: expr, $big_endian: expr) => {
            unpack!($size, $type, $repeat, $big_endian, |i: $type| Value::integer(
                i as i64
            ))
        };
        ($size: expr, $type: ident, $repeat: expr, $big_endian: expr, $to_value: expr) => {
            if let Some(repeat) = $repeat {
                for _ in 0..repeat {
                    if let Some(chunk) = b.next_chunk::<$size>() {
                        let i = if $big_endian {
                            $type::from_be_bytes(chunk.clone())
                        } else {
                            $type::from_ne_bytes(chunk.clone())
                        };
                        ary.push(($to_value)(i));
                    } else {
                        ary.push(Value::nil());
                    }
                }
            } else {
                while let Some(chunk) = b.next_chunk::<$size>() {
                    let i = if $big_endian {
                        $type::from_be_bytes(chunk.clone())
                    } else {
                        $type::from_ne_bytes(chunk.clone())
                    };
                    ary.push(($to_value)(i));
                }
            }
        };
    }

    for template in template {
        let repeat = template.repeat;
        let endian = matches!(template.endian, Endianness::Big);
        match template.template {
            Template::I64 => unpack!(8, i64, repeat, endian),
            Template::U64 => unpack!(8, u64, repeat, endian, |i: u64| {
                Value::integer_from_u64(i)
            }),
            Template::I32 => unpack!(4, i32, repeat, endian),
            Template::U32 => unpack!(4, u32, repeat, endian),
            Template::I16 => unpack!(2, i16, repeat, endian),
            Template::U16 => unpack!(2, u16, repeat, endian),
            Template::I8 => unpack!(1, i8, repeat, endian),
            Template::U8 => unpack!(1, u8, repeat, endian),
            Template::F64 => {
                if let Some(repeat) = repeat {
                    for _ in 0..repeat {
                        if let Some(chunk) = b.next_chunk::<8>() {
                            let f = if endian {
                                f64::from_be_bytes(chunk.clone())
                            } else {
                                f64::from_le_bytes(chunk.clone())
                            };
                            ary.push(Value::float(f));
                        } else {
                            ary.push(Value::nil());
                        }
                    }
                } else {
                    while let Some(chunk) = b.next_chunk::<8>() {
                        let f = if endian {
                            f64::from_be_bytes(chunk.clone())
                        } else {
                            f64::from_le_bytes(chunk.clone())
                        };
                        ary.push(Value::float(f));
                    }
                }
            }
            Template::F32 => {
                if let Some(repeat) = repeat {
                    for _ in 0..repeat {
                        if let Some(chunk) = b.next_chunk::<4>() {
                            let f = if endian {
                                f32::from_be_bytes(chunk.clone()) as f64
                            } else {
                                f32::from_le_bytes(chunk.clone()) as f64
                            };
                            ary.push(Value::float(f));
                        } else {
                            ary.push(Value::nil());
                        }
                    }
                } else {
                    while let Some(chunk) = b.next_chunk::<4>() {
                        let f = if endian {
                            f32::from_be_bytes(chunk.clone()) as f64
                        } else {
                            f32::from_le_bytes(chunk.clone()) as f64
                        };
                        ary.push(Value::float(f));
                    }
                }
            }
            Template::Hex => {
                const HEX: &[u8; 16] = b"0123456789abcdef";
                // Write the digits straight into one pre-sized buffer: a
                // `format!` per byte made a temporary String (and grew `s`)
                // for every input byte — `unpack1("H*")` of a 32-byte digest
                // was 64 mallocs.
                let avail = b.remaining().len() * 2;
                let mut s: Vec<u8> = Vec::with_capacity(match repeat {
                    Some(r) => r.min(avail),
                    None => avail,
                });
                if let Some(mut repeat) = repeat {
                    while repeat > 0 {
                        if let Some(chunk) = b.next() {
                            let u = if endian {
                                chunk
                            } else {
                                chunk << 4 | chunk >> 4
                            };
                            if repeat >= 2 {
                                s.push(HEX[(u >> 4) as usize]);
                                s.push(HEX[(u & 0xf) as usize]);
                                repeat -= 2;
                            } else if repeat == 1 {
                                s.push(HEX[(u >> 4) as usize]);
                                repeat -= 1;
                            }
                        } else {
                            break;
                        }
                    }
                } else {
                    while let Some(chunk) = b.next() {
                        let u = if endian {
                            chunk
                        } else {
                            chunk << 4 | chunk >> 4
                        };
                        s.push(HEX[(u >> 4) as usize]);
                        s.push(HEX[(u & 0xf) as usize]);
                    }
                }
                ary.push(Value::string_from_inner(
                    crate::value::rvalue::string::RStringInner::from_encoding_scanned(
                        &s,
                        crate::value::Encoding::UsAscii,
                    ),
                ));
            }
            Template::Null => {
                if let Some(repeat) = repeat {
                    for _ in 0..repeat {
                        if b.next().is_none() {
                            return Err(MonorubyErr::argumenterr("x outside of string"));
                        }
                    }
                } else {
                    while b.next().is_some() {}
                }
            }
            Template::Back => {
                // `X*` moves back by the number of bytes still unread
                // (CRuby's pack.c: `len = send - s`), which is an error
                // when that is further back than the string's start.
                let count = match repeat {
                    Some(n) => n,
                    None => b.slice.len() - b.i,
                };
                for _ in 0..count {
                    if b.back().is_none() {
                        return Err(MonorubyErr::argumenterr("X outside of string"));
                    }
                }
            }
            Template::AtPos => {
                // '@' — move to an absolute position. A bare `@` is
                // position 0; `@*` leaves the position alone (CRuby
                // reads the count as "the rest", i.e. no move).
                if !template.explicit_count {
                    b.i = 0;
                } else if let Some(pos) = repeat {
                    if pos > b.slice.len() {
                        return Err(MonorubyErr::argumenterr("@ outside of string"));
                    }
                    b.i = pos;
                }
            }
            Template::Ascii => {
                // 'a' — arbitrary binary string (null padded on pack, raw bytes on unpack)
                if let Some(count) = repeat {
                    let bytes = b.take(count);
                    ary.push(Value::bytes(bytes.to_vec()));
                } else {
                    let bytes = b.remaining().to_vec();
                    b.advance(bytes.len());
                    ary.push(Value::bytes(bytes));
                }
            }
            Template::AsciiTrim => {
                // 'A' — arbitrary binary string (space padded on pack, trailing spaces/nulls stripped on unpack)
                if let Some(count) = repeat {
                    let bytes = b.take(count);
                    let mut end = bytes.len();
                    while end > 0 && (bytes[end - 1] == b' ' || bytes[end - 1] == 0) {
                        end -= 1;
                    }
                    ary.push(Value::bytes(bytes[..end].to_vec()));
                } else {
                    let bytes = b.remaining();
                    let mut end = bytes.len();
                    while end > 0 && (bytes[end - 1] == b' ' || bytes[end - 1] == 0) {
                        end -= 1;
                    }
                    let result = bytes[..end].to_vec();
                    b.advance(bytes.len());
                    ary.push(Value::bytes(result));
                }
            }
            Template::CString => {
                // 'Z' — null-terminated string (on unpack, strips after first null)
                if let Some(count) = repeat {
                    let bytes = b.take(count);
                    let end = bytes.iter().position(|&x| x == 0).unwrap_or(bytes.len());
                    ary.push(Value::bytes(bytes[..end].to_vec()));
                } else {
                    // Z* — up to the first null, which is consumed with
                    // it: a following 'Z*' resumes after the terminator
                    // rather than at the end of the buffer. With no null
                    // left, the rest of the buffer is the last field.
                    let bytes = b.remaining();
                    let end = bytes.iter().position(|&x| x == 0);
                    let result = bytes[..end.unwrap_or(bytes.len())].to_vec();
                    let consumed = end.map(|e| e + 1).unwrap_or(bytes.len());
                    b.advance(consumed);
                    ary.push(Value::bytes(result));
                }
            }
            Template::Base64 => {
                // 'm' — Base64 decode. `m0` is CRuby's *strict* mode:
                // the input must be exactly padded base64 with nothing
                // else in it, not even a newline. `m`, `mN` and `m*`
                // skip anything they do not recognise.
                let data = b.remaining().to_vec();
                b.advance(data.len());
                let decoded = if template.explicit_count && repeat == Some(0) {
                    base64_decode_strict(&data)?
                } else {
                    base64_decode(&data)
                };
                ary.push(Value::bytes(decoded));
            }
            Template::QuotedPrintable => {
                // 'M' — MIME quoted-printable decode
                let data = b.remaining().to_vec();
                b.advance(data.len());
                let decoded = qp_decode(&data);
                ary.push(Value::bytes(decoded));
            }
            Template::UuEncoded => {
                // 'u' — UU decode
                let data = b.remaining().to_vec();
                b.advance(data.len());
                let decoded = uu_decode(&data);
                ary.push(Value::bytes(decoded));
            }
            Template::BitString => {
                // 'b' (little-endian) / 'B' (big-endian) — bit string
                let big = endian;
                let mut s = String::new();
                if let Some(count) = repeat {
                    let mut bits_left = count;
                    while bits_left > 0 {
                        if let Some(byte) = b.next() {
                            let take = bits_left.min(8);
                            for bit_i in 0..take {
                                let bit = if big {
                                    // MSB first
                                    (byte >> (7 - bit_i)) & 1
                                } else {
                                    // LSB first
                                    (byte >> bit_i) & 1
                                };
                                s.push(if bit == 1 { '1' } else { '0' });
                            }
                            bits_left -= take;
                        } else {
                            break;
                        }
                    }
                } else {
                    while let Some(byte) = b.next() {
                        for bit_i in 0..8 {
                            let bit = if big {
                                (byte >> (7 - bit_i)) & 1
                            } else {
                                (byte >> bit_i) & 1
                            };
                            s.push(if bit == 1 { '1' } else { '0' });
                        }
                    }
                }
                ary.push(Value::string_from_inner(
                    crate::value::rvalue::string::RStringInner::from_encoding_scanned(
                        s.as_bytes(),
                        crate::value::Encoding::UsAscii,
                    ),
                ));
            }
            Template::Utf8 => {
                // 'U' — UTF-8 characters to codepoints
                if let Some(count) = repeat {
                    for _ in 0..count {
                        if b.is_empty() {
                            break;
                        }
                        let cp = utf8_decode_one(&mut b)?;
                        ary.push(Value::integer(cp as i64));
                    }
                } else {
                    while !b.is_empty() {
                        let cp = utf8_decode_one(&mut b)?;
                        ary.push(Value::integer(cp as i64));
                    }
                }
            }
            Template::BerCompressedInt => {
                // 'w' — BER compressed integer
                if let Some(count) = repeat {
                    for _ in 0..count {
                        if b.is_empty() {
                            break;
                        }
                        let val = ber_decode(&mut b)?;
                        ary.push(val);
                    }
                } else {
                    while !b.is_empty() {
                        let val = ber_decode(&mut b)?;
                        ary.push(val);
                    }
                }
            }
            Template::Pointer => {
                // 'p' — a pointer written by a previous `pack('p')`. The
                // pointer is never dereferenced: it is looked up among the
                // String objects that `pack` associated with this string,
                // and the matching object itself is what comes back. A
                // string that carries no association (or one whose bytes
                // merely look like a pointer) raises rather than reading
                // whatever that address happens to hold.
                let count = repeat.unwrap_or(1);
                for _ in 0..count {
                    if let Some(chunk) = b.next_chunk::<8>() {
                        let ptr = usize::from_ne_bytes(chunk.clone());
                        if ptr == 0 {
                            ary.push(Value::nil());
                        } else {
                            ary.push(lookup_associated(associated, ptr)?);
                        }
                    } else {
                        break;
                    }
                }
            }
            Template::PointerFixed => {
                // 'P' — as 'p', but the count is the number of bytes to
                // read: a count shorter than the associated string yields
                // a BINARY prefix of it, anything longer the whole object.
                let length = repeat.unwrap_or(1);
                if let Some(chunk) = b.next_chunk::<8>() {
                    let ptr = usize::from_ne_bytes(chunk.clone());
                    if ptr == 0 {
                        ary.push(Value::nil());
                    } else {
                        let target = lookup_associated(associated, ptr)?;
                        let inner = target.as_rstring_inner();
                        if length < inner.len() {
                            ary.push(Value::bytes(inner.as_bytes()[..length].to_vec()));
                        } else {
                            ary.push(target);
                        }
                    }
                }
            }
            Template::UlebUnsigned => {
                // 'R' — ULEB128 unsigned variable-length integer.
                // Each byte contributes 7 bits; bit 7 (MSB) signals
                // continuation. CRuby returns `nil` for the requested
                // count when there's no complete encoding left, but
                // skips the slot under '*' when only an incomplete
                // tail remains.
                // `repeat.is_none()` is only true for the '*' suffix
                // (see `parse_template`); a bare directive parses as
                // `Some(1)`. The `explicit_count` field is *also*
                // true under '*', so AND-ing it would defeat the
                // detection.
                let star = repeat.is_none();
                let count = repeat.unwrap_or(usize::MAX);
                for _ in 0..count {
                    match unpack_uleb128(&mut b) {
                        UlebOutcome::Value(v) => ary.push(Value::integer_from_u64(v)),
                        UlebOutcome::Incomplete => {
                            if !star {
                                ary.push(Value::nil());
                            }
                            break;
                        }
                        UlebOutcome::End => break,
                    }
                }
            }
            Template::SlebSigned => {
                // 'r' — SLEB128 signed variable-length integer. Same
                // 7-bit-per-byte layout, but bit 6 of the final byte
                // is sign-extended.
                // `repeat.is_none()` is only true for the '*' suffix
                // (see `parse_template`); a bare directive parses as
                // `Some(1)`. The `explicit_count` field is *also*
                // true under '*', so AND-ing it would defeat the
                // detection.
                let star = repeat.is_none();
                let count = repeat.unwrap_or(usize::MAX);
                for _ in 0..count {
                    match unpack_sleb128(&mut b) {
                        SlebOutcome::Value(v) => ary.push(Value::integer(v)),
                        SlebOutcome::Incomplete => {
                            if !star {
                                ary.push(Value::nil());
                            }
                            break;
                        }
                        SlebOutcome::End => break,
                    }
                }
            }
            Template::Offset => {
                // '^' — the current byte offset, absolute in the string
                // (the cursor starts at the `offset:` keyword's position,
                // so `"abc".unpack("^", offset: 1)` returns `[1]`).
                ary.push(Value::integer(b.i as i64));
            }
        };
    }

    Ok(if once {
        if ary.is_empty() { Value::nil() } else { ary[0] }
    } else {
        Value::array_from_vec(ary)
    })
}

/// The width and byte order of a single fixed-width numeric directive,
/// or `None` if the template is anything else. `<` / `>` override the
/// directive's own order where CRuby allows the modifier; a template
/// carrying one where it does not is left to the general path, which
/// raises for it.
fn single_numeric_directive(template: &str) -> Option<(u8, usize, bool)> {
    let b = template.as_bytes();
    let (dir, modifier) = match b {
        [d] => (*d, None),
        [d, m @ (b'<' | b'>')] => (*d, Some(*m)),
        _ => return None,
    };
    let (width, big) = match dir {
        b'c' | b'C' => (1, false),
        b's' | b'S' | b'v' => (2, false),
        b'n' => (2, true),
        b'i' | b'I' | b'l' | b'L' | b'V' => (4, false),
        b'N' => (4, true),
        b'q' | b'Q' | b'j' | b'J' => (8, false),
        b'e' | b'f' | b'F' => (4, false),
        b'g' => (4, true),
        b'E' | b'd' | b'D' => (8, false),
        b'G' => (8, true),
        _ => return None,
    };
    let big = match modifier {
        None => big,
        // `c` / `C` reject the modifier; everything else here accepts it.
        Some(_) if dir == b'c' || dir == b'C' => return None,
        Some(m) => m == b'>',
    };
    Some((dir, width, big))
}

/// One fixed-width numeric directive, one value, no `buffer:` — what
/// binary encoders and dewasm-generated code use for every value they
/// write. The general path's cost per directive is an order of magnitude
/// above the work itself, so this answers the shape directly.
///
/// Shape is decided before anything can raise or run Ruby code, so
/// declining here costs the general path nothing.
fn pack_single_numeric(
    vm: &mut Executor,
    globals: &mut Globals,
    ary: &[Value],
    template: &str,
) -> Option<Result<Value>> {
    if ary.len() != 1 {
        return None;
    }
    let (dir, width, big) = single_numeric_directive(template)?;
    let mut buf = StringBuf::new();
    let is_float = matches!(dir, b'e' | b'f' | b'F' | b'g' | b'E' | b'd' | b'D' | b'G');
    if is_float {
        let f = match coerce_to_pack_f64(vm, globals, &ary[0]) {
            Ok(f) => f,
            Err(err) => return Some(Err(err)),
        };
        match (width, big) {
            (4, false) => buf.extend_from_slice(&f32::to_le_bytes(f as f32)),
            (4, true) => buf.extend_from_slice(&f32::to_be_bytes(f as f32)),
            (8, false) => buf.extend_from_slice(&f64::to_le_bytes(f)),
            _ => buf.extend_from_slice(&f64::to_be_bytes(f)),
        }
    } else {
        let i = match ary[0].coerce_to_pack_u64(vm, globals) {
            Ok(i) => i,
            Err(err) => return Some(Err(err)),
        };
        let bytes = if big {
            u64::to_be_bytes(i)
        } else {
            u64::to_le_bytes(i)
        };
        // A big-endian value's bytes are the *last* `width` of the u64's
        // eight; a little-endian value's are the first.
        if big {
            buf.extend_from_slice(&bytes[8 - width..]);
        } else {
            buf.extend_from_slice(&bytes[..width]);
        }
    }
    let cr = Encoding::Ascii8.classify(&buf);
    Some(Ok(Value::string_from_inner(RStringInner::from_buf_cr(
        buf,
        Encoding::Ascii8,
        cr,
    ))))
}

/// `pack("C*")` / `pack("c*")` of an Array that holds only Fixnums: how a
/// program turns bytes it computed one by one into a String (a frame
/// buffer, a decoded image, a checksum's input), often tens of thousands
/// at a time. Each element is its low eight bits, as the general path's
/// `coerce_to_pack_u64` makes of a Fixnum, but that path pays a coercion
/// and a slice append per element (9 ns natively, and far more for an
/// emulated CPU) where a byte store will do.
///
/// Declines, having raised nothing and run no Ruby code, when an element
/// is anything else (a Float, a bignum, an object with `to_int`, `nil`
/// for the TypeError), and the general path starts over.
fn pack_bytes(ary: &[Value], template: &str) -> Option<Value> {
    if !matches!(template, "C*" | "c*") {
        return None;
    }
    if !ary.iter().all(|v| v.is_fixnum()) {
        return None;
    }
    // Two passes, each a loop the compiler can vectorize, where one with
    // an early exit and a checked push is neither.
    let bytes: Vec<u8> = ary
        .iter()
        .map(|v| v.try_fixnum().map_or(0, |i| i as u8))
        .collect();
    let buf = StringBuf::from_vec(bytes);
    let cr = Encoding::Ascii8.classify(&buf);
    Some(Value::string_from_inner(RStringInner::from_buf_cr(
        buf,
        Encoding::Ascii8,
        cr,
    )))
}

/// A run of padding longer than this (`x`, `@`) is asked of the
/// allocator before it is written.
const PAD_PROBE: usize = 1 << 24;

/// Whether `len + add` bytes can be had: the padding of `x<count>` /
/// `@<pos>` is the one part of a packed String whose size comes from the
/// template alone, so `[0].pack("x#{2**40}")` is CRuby's NoMemoryError
/// here and not an abort in the allocator. A total past a C `long` is
/// `rb_str_modify_expand`'s ArgumentError.
#[cold]
fn pad_available(len: usize, add: usize) -> Result<()> {
    if add >= (i64::MAX as usize).saturating_sub(len) {
        return Err(MonorubyErr::argumenterr("string size too big"));
    }
    let n = len + add;
    if !crate::alloc::may_allocate(n) || Vec::<u8>::new().try_reserve_exact(n).is_err()
    {
        return Err(MonorubyErr::nomemoryerr());
    }
    Ok(())
}

pub(crate) fn pack(
    vm: &mut Executor,
    globals: &mut Globals,
    ary: &[Value],
    template: &str,
    buffer: Option<Value>,
) -> Result<Value> {
    // `buffer: nil` is the keyword's default.
    let buffer = buffer.filter(|b| !b.is_nil());
    if buffer.is_none() {
        // A single unwrapped Base64 directive consumes just the first
        // String. Leave coercion, missing arguments and buffers to pack.
        if template == "m0"
            && let Some(s) = ary.first().and_then(Value::is_rstring_inner)
        {
            let bytes = base64_encode(s.as_bytes(), 0).into_bytes();
            return Ok(Value::string_from_inner(RStringInner::from_vec_cr(
                bytes,
                Encoding::UsAscii,
                CodeRange::SevenBit,
            )));
        }
        if let Some(result) = pack_single_numeric(vm, globals, ary, template) {
            return result;
        }
        if let Some(result) = pack_bytes(ary, template) {
            return Ok(result);
        }
    }
    let template = parse_template(template, false)?;
    // Validate the `buffer:` keyword. pack writes *into* the buffer
    // (appending at the end, or overwriting from an `@` offset), then the
    // buffer's whole content becomes the result. `@`/`X` (with a count)
    // are the only directives that can reach back into bytes that were
    // already in the buffer, so only they force working on a full copy of
    // it (`seed_buffer`). For every other template, `packed` holds just
    // the freshly packed bytes, appended to the buffer at the end —
    // protobuf-style encoders call `pack("E", buffer: buff)` on an
    // ever-growing buffer, and copying + re-scanning the whole buffer per
    // call made encoding quadratic in the message size.
    let seed_buffer = buffer.is_some()
        && template.iter().any(|t| match t.template {
            // `X*` is a no-op (CRuby: `*` is count 0 for `X`); `@` always
            // repositions — `@*` means `@0`.
            Template::Back => t.repeat.is_some(),
            Template::AtPos => true,
            _ => false,
        });
    // Built in the String's own representation so the finished bytes move
    // into the result with no copy, and a short result never reaches the heap.
    let mut packed = StringBuf::new();
    // Strings whose addresses `'p'` / `'P'` wrote into `packed`; attached
    // to the result so `unpack` can resolve those addresses back, and so
    // the strings outlive the pointers. Each is also rooted on the temp
    // stack (the caller wraps this in a temp scope), since a later
    // directive can allocate before the association is attached.
    let mut associates: Vec<Value> = vec![];
    if let Some(buf_val) = buffer {
        // The type check comes first: a frozen non-String is a TypeError.
        if buf_val.is_rstring_inner().is_some() {
            buf_val.ensure_not_frozen(&globals.store)?;
        }
        match buf_val.is_rstring_inner() {
            Some(inner) => {
                if seed_buffer {
                    packed.extend_from_slice(inner.as_bytes());
                }
            }
            None => {
                return Err(MonorubyErr::typeerr(format!(
                    "buffer must be String, not {}",
                    buf_val.get_real_class_name(&globals.store)
                ))
                .quoting(&globals.store, buf_val));
            }
        }
    }
    let template_is_empty = template.is_empty();
    let mut iter = ary.iter();

    // Track the encoding of the produced string. CRuby's rule:
    //   * binary-oriented directives (`a`, `A`, `Z`, `B`, `b`, `H`,
    //     `h`, `c`, `C`, `i`, `l`, `q`, `s`, …) keep / introduce
    //     ASCII-8BIT;
    //   * `M` (quoted-printable), `m` (Base64), `u` (uuencode)
    //     produce text — US-ASCII;
    //   * `U` produces UTF-8.
    // When binary directives are mixed with text directives, the
    // result must be ASCII-8BIT (the only encoding both sides can
    // represent — there's no compatible non-binary encoding for
    // an arbitrary byte sequence concatenated with US-ASCII or
    // UTF-8 text). Pure-binary or pure-text templates use their
    // natural encoding.
    let mut text_encoding: Option<Encoding> = None;
    let mut has_binary_dir = false;
    let promote_text = |cur: Option<Encoding>, new: Encoding| -> Option<Encoding> {
        let rank = |e: Encoding| match e {
            Encoding::UsAscii => 1,
            Encoding::Utf8(_) => 2,
            _ => 0,
        };
        match cur {
            None => Some(new),
            Some(c) if rank(new) > rank(c) => Some(new),
            other => other,
        }
    };

    macro_rules! pack {
        ($size: expr, $type: ident, $repeat: expr, $big_endian: expr) => {
            if let Some(repeat) = $repeat {
                for _ in 0..repeat {
                    if let Some(value) = iter.next() {
                        let i = value.coerce_to_pack_u64(vm, globals)?;
                        let bytes = if $big_endian {
                            $type::to_be_bytes(i as $type)
                        } else {
                            $type::to_le_bytes(i as $type)
                        };
                        packed.extend_from_slice(&bytes);
                    } else {
                        return Err(MonorubyErr::argumenterr("too few arguments"));
                    }
                }
            } else {
                while let Some(value) = iter.next() {
                    let i = value.coerce_to_pack_u64(vm, globals)?;
                    let bytes = if $big_endian {
                        $type::to_be_bytes(i as $type)
                    } else {
                        $type::to_le_bytes(i as $type)
                    };
                    packed.extend_from_slice(&bytes);
                }
            }
        };
    }

    for template in template {
        let endianness = matches!(template.endian, Endianness::Big);
        let repeat = template.repeat;
        // Mark "binary-output" directives. Anything that puts raw
        // bytes into `packed` taints the result encoding to
        // ASCII-8BIT when mixed with `M` / `m` / `u` / `U`.
        // `Null` (just a 0 byte), `Back` (`X`), `AtPos` (`@`) and
        // `Offset` (`^`) reposition the cursor without producing
        // user data, so they don't taint.
        match template.template {
            Template::Null
            | Template::Back
            | Template::AtPos
            | Template::Offset
            | Template::Base64
            | Template::QuotedPrintable
            | Template::UuEncoded
            | Template::Utf8 => {}
            _ => has_binary_dir = true,
        }
        match template.template {
            Template::I64 => pack!(8, i64, repeat, endianness),
            Template::U64 => pack!(8, u64, repeat, endianness),
            Template::I32 => pack!(4, i32, repeat, endianness),
            Template::U32 => pack!(4, u32, repeat, endianness),
            Template::I16 => pack!(2, i16, repeat, endianness),
            Template::U16 => pack!(2, u16, repeat, endianness),
            Template::I8 => pack!(1, i8, repeat, endianness),
            Template::U8 => pack!(1, u8, repeat, endianness),
            Template::F64 => {
                let mut process = |repeat: Option<usize>| -> Result<()> {
                    if let Some(repeat) = repeat {
                        for _ in 0..repeat {
                            if let Some(value) = iter.next() {
                                let f = coerce_to_pack_f64(vm, globals, value)?;
                                let bytes = if endianness {
                                    f64::to_be_bytes(f)
                                } else {
                                    f64::to_le_bytes(f)
                                };
                                packed.extend_from_slice(&bytes);
                            } else {
                                return Err(MonorubyErr::argumenterr("too few arguments"));
                            }
                        }
                    } else {
                        while let Some(value) = iter.next() {
                            let f = coerce_to_pack_f64(vm, globals, value)?;
                            let bytes = if endianness {
                                f64::to_be_bytes(f)
                            } else {
                                f64::to_le_bytes(f)
                            };
                            packed.extend_from_slice(&bytes);
                        }
                    }
                    Ok(())
                };
                process(repeat)?;
            }
            Template::F32 => {
                let mut process = |repeat: Option<usize>| -> Result<()> {
                    if let Some(repeat) = repeat {
                        for _ in 0..repeat {
                            if let Some(value) = iter.next() {
                                let f = coerce_to_pack_f64(vm, globals, value)? as f32;
                                let bytes = if endianness {
                                    f32::to_be_bytes(f)
                                } else {
                                    f32::to_le_bytes(f)
                                };
                                packed.extend_from_slice(&bytes);
                            } else {
                                return Err(MonorubyErr::argumenterr("too few arguments"));
                            }
                        }
                    } else {
                        while let Some(value) = iter.next() {
                            let f = coerce_to_pack_f64(vm, globals, value)? as f32;
                            let bytes = if endianness {
                                f32::to_be_bytes(f)
                            } else {
                                f32::to_le_bytes(f)
                            };
                            packed.extend_from_slice(&bytes);
                        }
                    }
                    Ok(())
                };
                process(repeat)?;
            }
            Template::Null => {
                if let Some(repeat) = repeat {
                    if repeat > PAD_PROBE {
                        pad_available(packed.len(), repeat)?;
                    }
                    for _ in 0..repeat {
                        packed.push(0);
                    }
                } else {
                    // do nothing
                }
            }
            Template::Back => {
                // `X*` (`repeat == None`) is a no-op in CRuby, unlike other
                // directives where `*` means "all"; only `X`/`Xn` (a count)
                // removes bytes.
                if let Some(count) = repeat {
                    for _ in 0..count {
                        if packed.pop().is_none() {
                            return Err(MonorubyErr::argumenterr("X outside of string"));
                        }
                    }
                }
            }
            Template::AtPos => {
                // '@' — move to absolute position, padding with nulls if
                // needed. CRuby (pack.c) treats `*` as count 0 for
                // `@`/`X`/`x`, so `@*` rewinds to position 0.
                let pos = repeat.unwrap_or(0);
                if pos > packed.len() {
                    if pos > PAD_PROBE {
                        pad_available(0, pos)?;
                    }
                    packed.resize(pos, 0);
                } else {
                    packed.truncate(pos);
                }
            }
            Template::Hex => {
                // 'h' (low nibble first) / 'H' (high nibble first) — hex string
                let high = endianness; // Big = H (high nibble first)
                if let Some(value) = iter.next() {
                    let s = get_pack_string(vm, globals, *value)?;
                    let count = if let Some(count) = repeat {
                        count
                    } else {
                        s.len()
                    };
                    let mut byte: u8 = 0;
                    let mut nibble_i = 0;
                    for i in 0..count {
                        let nibble = if i < s.len() {
                            // CRuby (pack.c): an ASCII letter contributes
                            // `(c + 9) & 0x0F` — so the hex digits a-f/A-F
                            // map to 10-15, and any other letter (g-z, G-Z,
                            // e.g. `H` ⇒ 1) wraps the same way. Every
                            // non-letter (digits and punctuation) uses its
                            // low nibble `c & 0x0F` directly.
                            let c = s[i];
                            if c.is_ascii_alphabetic() {
                                c.wrapping_add(9) & 0x0F
                            } else {
                                c & 0x0F
                            }
                        } else {
                            0
                        };
                        if high {
                            if nibble_i == 0 {
                                byte = nibble << 4;
                            } else {
                                byte |= nibble;
                            }
                        } else {
                            if nibble_i == 0 {
                                byte = nibble;
                            } else {
                                byte |= nibble << 4;
                            }
                        }
                        nibble_i += 1;
                        if nibble_i == 2 {
                            packed.push(byte);
                            byte = 0;
                            nibble_i = 0;
                        }
                    }
                    if nibble_i > 0 {
                        packed.push(byte);
                    }
                } else {
                    return Err(MonorubyErr::argumenterr("too few arguments"));
                }
            }
            Template::Ascii => {
                // 'a' — arbitrary binary string (null padded)
                if let Some(value) = iter.next() {
                    let s = get_pack_string(vm, globals, *value)?;
                    if let Some(count) = repeat {
                        if s.len() >= count {
                            packed.extend_from_slice(&s[..count]);
                        } else {
                            packed.extend_from_slice(&s);
                            packed.resize(packed.len() + count - s.len(), 0);
                        }
                    } else {
                        // a* — pack entire string
                        packed.extend_from_slice(&s);
                    }
                } else {
                    return Err(MonorubyErr::argumenterr("too few arguments"));
                }
            }
            Template::AsciiTrim => {
                // 'A' — arbitrary binary string (space padded)
                if let Some(value) = iter.next() {
                    let s = get_pack_string(vm, globals, *value)?;
                    if let Some(count) = repeat {
                        if s.len() >= count {
                            packed.extend_from_slice(&s[..count]);
                        } else {
                            packed.extend_from_slice(&s);
                            packed.resize(packed.len() + count - s.len(), b' ');
                        }
                    } else {
                        // A* — pack entire string
                        packed.extend_from_slice(&s);
                    }
                } else {
                    return Err(MonorubyErr::argumenterr("too few arguments"));
                }
            }
            Template::CString => {
                // 'Z' — null-terminated string
                if let Some(value) = iter.next() {
                    let s = get_pack_string(vm, globals, *value)?;
                    if let Some(count) = repeat {
                        // Zn — like 'a' but null-padded (same as 'a')
                        if s.len() >= count {
                            packed.extend_from_slice(&s[..count]);
                        } else {
                            packed.extend_from_slice(&s);
                            packed.resize(packed.len() + count - s.len(), 0);
                        }
                    } else {
                        // Z* — string + null terminator
                        packed.extend_from_slice(&s);
                        packed.push(0);
                    }
                } else {
                    return Err(MonorubyErr::argumenterr("too few arguments"));
                }
            }
            Template::Base64 => {
                // 'm' — Base64 encode (US-ASCII output).
                if let Some(value) = iter.next() {
                    let s = get_pack_string_strict(vm, globals, *value)?;
                    // Count `0` ⇒ no line breaks (Base64 spec). Counts
                    // `1` and `2` are below the 3-byte Base64 grouping
                    // boundary and are clamped to the default 45 by
                    // CRuby; only `>= 3` is honoured verbatim. `*` /
                    // missing also default to 45.
                    let line_len = if template.explicit_count {
                        match repeat {
                            Some(0) => 0,
                            Some(n) if n >= 3 => n,
                            _ => 45,
                        }
                    } else {
                        45
                    };
                    let encoded = base64_encode(&s, line_len);
                    packed.extend_from_slice(encoded.as_bytes());
                    text_encoding = promote_text(text_encoding, Encoding::UsAscii);
                } else {
                    return Err(MonorubyErr::argumenterr("too few arguments"));
                }
            }
            Template::QuotedPrintable => {
                // 'M' — MIME quoted-printable encode (US-ASCII output).
                // M uses #to_s (not #to_str) for conversion.
                if let Some(value) = iter.next() {
                    let s = get_pack_string_for_m(vm, globals, *value)?;
                    let line_len = if template.explicit_count {
                        repeat.unwrap_or(72)
                    } else {
                        72
                    };
                    let encoded = qp_encode(&s, line_len);
                    packed.extend_from_slice(encoded.as_bytes());
                    text_encoding = promote_text(text_encoding, Encoding::UsAscii);
                } else {
                    return Err(MonorubyErr::argumenterr("too few arguments"));
                }
            }
            Template::UuEncoded => {
                // 'u' — UU encode (US-ASCII output).
                if let Some(value) = iter.next() {
                    let s = get_pack_string_strict(vm, globals, *value)?;
                    // Same `>= 3` rule as Base64: smaller counts get
                    // clamped to the default 45 because uuencode also
                    // packs 3 input bytes per 4 output chars.
                    let line_len = if template.explicit_count {
                        match repeat {
                            Some(0) => 0,
                            Some(n) if n >= 3 => n,
                            _ => 45,
                        }
                    } else {
                        45
                    };
                    let encoded = uu_encode(&s, line_len);
                    packed.extend_from_slice(encoded.as_bytes());
                    text_encoding = promote_text(text_encoding, Encoding::UsAscii);
                } else {
                    return Err(MonorubyErr::argumenterr("too few arguments"));
                }
            }
            Template::BitString => {
                // 'b' (little-endian) / 'B' (big-endian) — bit string
                let big = endianness;
                if let Some(value) = iter.next() {
                    let s = get_pack_string(vm, globals, *value)?;
                    let count = if let Some(count) = repeat {
                        count
                    } else {
                        s.len()
                    };
                    let mut byte: u8 = 0;
                    let mut bit_i = 0;
                    for i in 0..count {
                        let bit = if i < s.len() { s[i] & 1 } else { 0u8 };
                        if big {
                            byte |= bit << (7 - bit_i);
                        } else {
                            byte |= bit << bit_i;
                        }
                        bit_i += 1;
                        if bit_i == 8 {
                            packed.push(byte);
                            byte = 0;
                            bit_i = 0;
                        }
                    }
                    if bit_i > 0 {
                        packed.push(byte);
                    }
                } else {
                    return Err(MonorubyErr::argumenterr("too few arguments"));
                }
            }
            Template::Utf8 => {
                // 'U' — UTF-8 characters from codepoints (UTF-8 output).
                // CRuby raises `RangeError` for negative input or for
                // values that don't fit in an unsigned 32-bit integer
                // — both as RangeError, not ArgumentError.
                let mut emit = |val: Value| -> Result<()> {
                    let i = val.coerce_to_int_i64(vm, globals)?;
                    if i < 0 {
                        return Err(MonorubyErr::rangeerr("pack(U): value out of range"));
                    }
                    // The six-byte form tops out at `0x7FFFFFFF`.
                    if i > 0x7FFF_FFFF {
                        return Err(MonorubyErr::rangeerr("pack(U): value out of range"));
                    }
                    utf8_encode_one(&mut packed, i as u32);
                    Ok(())
                };
                if let Some(count) = repeat {
                    for _ in 0..count {
                        if let Some(value) = iter.next() {
                            emit(*value)?;
                        } else {
                            return Err(MonorubyErr::argumenterr("too few arguments"));
                        }
                    }
                } else {
                    while let Some(value) = iter.next() {
                        emit(*value)?;
                    }
                }
                text_encoding = promote_text(text_encoding, Encoding::UTF8);
            }
            Template::BerCompressedInt => {
                // 'w' — BER compressed integer (handles Bignums too).
                if let Some(count) = repeat {
                    for _ in 0..count {
                        if let Some(value) = iter.next() {
                            ber_encode_value(&mut packed, vm, globals, *value)?;
                        } else {
                            return Err(MonorubyErr::argumenterr("too few arguments"));
                        }
                    }
                } else {
                    while let Some(value) = iter.next() {
                        ber_encode_value(&mut packed, vm, globals, *value)?;
                    }
                }
            }
            Template::Pointer => {
                // 'p' — the address of the string's own bytes, with the
                // string associated with the result so it (and so the
                // address) stays alive. The old code leaked a fresh
                // `CString` per directive instead, and `unpack` then read
                // whatever the address held.
                let count = repeat.unwrap_or(1);
                for _ in 0..count {
                    if let Some(value) = iter.next() {
                        let (target, ptr) = pack_pointer_target(vm, globals, *value)?;
                        vm.temp_push(target);
                        associates.push(target);
                        packed.extend_from_slice(&(ptr as u64).to_ne_bytes());
                    } else {
                        return Err(MonorubyErr::argumenterr("too few arguments"));
                    }
                }
            }
            Template::PointerFixed => {
                // 'P' — as 'p'; the count is the length of the data
                // pointed at, not a repeat count.
                if let Some(value) = iter.next() {
                    let (target, ptr) = pack_pointer_target(vm, globals, *value)?;
                    vm.temp_push(target);
                    associates.push(target);
                    packed.extend_from_slice(&(ptr as u64).to_ne_bytes());
                } else {
                    return Err(MonorubyErr::argumenterr("too few arguments"));
                }
            }
            Template::UlebUnsigned => {
                // 'R' — pack one or more values as ULEB128. Under
                // '*' (`repeat == None`) consume all remaining
                // arguments, matching the macro-driven directives.
                if let Some(count) = repeat {
                    for _ in 0..count {
                        if let Some(value) = iter.next() {
                            let i = value.coerce_to_pack_u64(vm, globals)?;
                            encode_uleb128(&mut packed, i);
                        } else {
                            return Err(MonorubyErr::argumenterr("too few arguments"));
                        }
                    }
                } else {
                    while let Some(value) = iter.next() {
                        let i = value.coerce_to_pack_u64(vm, globals)?;
                        encode_uleb128(&mut packed, i);
                    }
                }
            }
            Template::SlebSigned => {
                // 'r' — pack one or more values as SLEB128. Same
                // '*' handling as `R`.
                if let Some(count) = repeat {
                    for _ in 0..count {
                        if let Some(value) = iter.next() {
                            let i = value.coerce_to_int_i64(vm, globals)?;
                            encode_sleb128(&mut packed, i);
                        } else {
                            return Err(MonorubyErr::argumenterr("too few arguments"));
                        }
                    }
                } else {
                    while let Some(value) = iter.next() {
                        let i = value.coerce_to_int_i64(vm, globals)?;
                        encode_sleb128(&mut packed, i);
                    }
                }
            }
            Template::Offset => {
                // '^' is unpack-only — pack treats it as no-op.
            }
        };
    }
    if let Some(mut buf_val) = buffer {
        if seed_buffer {
            // `packed` was seeded with the buffer's original bytes and then
            // written into (possibly rewound by `@`), so it is the full
            // desired content. Write it back in place, preserving the
            // buffer's identity and encoding.
            let enc = buf_val.as_rstring_inner().encoding();
            let orig_len = buf_val.as_rstring_inner().len();
            let repl = RStringInner::from_encoding_scanned(&packed, enc);
            buf_val
                .as_rstring_inner_mut()
                .bytesplice_with(0, orig_len, &repl, &globals.store)?;
        } else {
            // No `@`/`X` in the template: everything in `packed` is new
            // output that belongs after the buffer's existing bytes.
            buf_val
                .as_rstring_inner_mut()
                .extend_from_slice_merge_cr(&packed);
        }
        attach_associates(globals, buf_val, associates)?;
        Ok(buf_val)
    } else if template_is_empty && packed.is_empty() {
        // Empty format string produces US-ASCII encoded empty string.
        Ok(Value::string_from_inner(RStringInner::from_encoding(
            b"",
            Encoding::UsAscii,
        )))
    } else {
        // Resolve final encoding:
        //   * Mixed binary + text: BINARY (only encoding compatible
        //     with arbitrary bytes).
        //   * Text-only: pick the strongest text encoding seen.
        //   * Binary-only / no directive: BINARY.
        let result_encoding = match (has_binary_dir, text_encoding) {
            (true, Some(_)) => Encoding::Ascii8,
            (false, Some(enc)) => enc,
            (_, None) => Encoding::Ascii8,
        };
        let cr = result_encoding.classify(&packed);
        let res = Value::string_from_inner(RStringInner::from_buf_cr(
            packed,
            result_encoding,
            cr,
        ));
        attach_associates(globals, res, associates)?;
        Ok(res)
    }
}

/// Record the `'p'` / `'P'` targets on the packed string (CRuby's
/// `str_associate`), merging with whatever a previous `pack` already
/// attached to a reused `buffer:`.
fn attach_associates(globals: &mut Globals, res: Value, associates: Vec<Value>) -> Result<()> {
    if associates.is_empty() {
        return Ok(());
    }
    let id = associated_ivar();
    let list = match globals.store.get_ivar(res, id) {
        Some(prev) if prev.is_array_ty() => prev,
        _ => Value::array_from_vec(vec![]),
    };
    for v in associates {
        list.as_array().push(v);
    }
    globals.store.set_ivar(res, id, list)
}

type TemplateNodes = SmallVec<[TemplateNode; 4]>;

fn parse_template(template: &str, is_unpack: bool) -> Result<TemplateNodes> {
    let mut temp = TemplateNodes::new();
    let mut iter = template.chars().peekable();
    while let Some(ch) = iter.next() {
        // Skip whitespace between directives (space, tab, newline, vertical tab, form feed, carriage return)
        if ch == ' ' || ch == '\t' || ch == '\n' || ch == '\x0B' || ch == '\x0C' || ch == '\r' {
            continue;
        }
        // '#' starts a comment until end of line
        if ch == '#' {
            while let Some(&c) = iter.peek() {
                iter.next();
                if c == '\n' {
                    break;
                }
            }
            continue;
        }
        let (template, mut endian) = match ch {
            'a' => (Template::Ascii, Endianness::Little),
            'A' => (Template::AsciiTrim, Endianness::Little),
            'Z' => (Template::CString, Endianness::Little),
            'b' => (Template::BitString, Endianness::Little),
            'B' => (Template::BitString, Endianness::Big),
            'h' => (Template::Hex, Endianness::Little),
            'H' => (Template::Hex, Endianness::Big),
            'c' => (Template::I8, Endianness::Little),
            'C' => (Template::U8, Endianness::Little),
            's' => (Template::I16, Endianness::Little),
            'S' => (Template::U16, Endianness::Little),
            'i' => (Template::I32, Endianness::Little),
            'I' => (Template::U32, Endianness::Little),
            'l' => (Template::I32, Endianness::Little),
            'L' => (Template::U32, Endianness::Little),
            'q' => (Template::I64, Endianness::Little),
            'Q' => (Template::U64, Endianness::Little),
            'j' => (Template::I64, Endianness::Little), // intptr_t = i64 on x86-64
            'J' => (Template::U64, Endianness::Little), // uintptr_t = u64 on x86-64
            'v' => (Template::U16, Endianness::Little),
            'V' => (Template::U32, Endianness::Little),
            'n' => (Template::U16, Endianness::Big),
            'N' => (Template::U32, Endianness::Big),
            'd' | 'D' => (Template::F64, Endianness::Little),
            'f' | 'F' => (Template::F32, Endianness::Little),
            'e' => (Template::F32, Endianness::Little),
            'E' => (Template::F64, Endianness::Little),
            'g' => (Template::F32, Endianness::Big),
            'G' => (Template::F64, Endianness::Big),
            'U' => (Template::Utf8, Endianness::Little),
            'x' => (Template::Null, Endianness::Little),
            'X' => (Template::Back, Endianness::Little),
            '@' => (Template::AtPos, Endianness::Little),
            'm' => (Template::Base64, Endianness::Little),
            'M' => (Template::QuotedPrintable, Endianness::Little),
            'u' => (Template::UuEncoded, Endianness::Little),
            'w' => (Template::BerCompressedInt, Endianness::Little),
            'p' => (Template::Pointer, Endianness::Little),
            'P' => (Template::PointerFixed, Endianness::Little),
            'R' => (Template::UlebUnsigned, Endianness::Little),
            'r' => (Template::SlebSigned, Endianness::Little),
            '^' => (Template::Offset, Endianness::Little),
            _ => {
                let kind = if is_unpack { "unpack" } else { "pack" };
                return Err(MonorubyErr::argumenterr(format!(
                    "unknown {kind} directive '{ch}' in '{template}'",
                )));
            }
        };
        // Parse modifiers: '!' or '_' (native size), '>' (big-endian), '<' (little-endian).
        // These can appear in any order before the count.
        let mut native_modifier = None;
        let mut endian_modifier = None;
        loop {
            if let Some(&c) = iter.peek() {
                if c == '!' || c == '_' {
                    if native_modifier.is_none() {
                        native_modifier = Some(c);
                    }
                    iter.next();
                } else if c == '>' {
                    endian = Endianness::Big;
                    endian_modifier = Some(c);
                    iter.next();
                } else if c == '<' {
                    endian = Endianness::Little;
                    endian_modifier = Some(c);
                    iter.next();
                } else {
                    break;
                }
            } else {
                break;
            }
        }
        let has_native = native_modifier.is_some();
        // '!' and '_' modifiers are only valid for s/S/i/I/l/L/q/Q/j/J
        if let Some(modifier) = native_modifier {
            match ch {
                's' | 'S' | 'i' | 'I' | 'l' | 'L' | 'q' | 'Q' | 'j' | 'J' => {}
                _ => {
                    return Err(MonorubyErr::argumenterr(format!(
                        "'{modifier}' allowed only after types sSiIlLqQjJ"
                    )));
                }
            }
        }
        // '<' and '>' endian modifiers are only valid for integer/float formats.
        if let Some(modifier) = endian_modifier {
            match ch {
                's' | 'S' | 'i' | 'I' | 'l' | 'L' | 'q' | 'Q' | 'j' | 'J' | 'n' | 'N' | 'v'
                | 'V' | 'd' | 'D' | 'e' | 'E' | 'f' | 'F' | 'g' | 'G' => {}
                _ => {
                    return Err(MonorubyErr::argumenterr(format!(
                        "'{modifier}' allowed only after types sSiIlLqQjJ"
                    )));
                }
            }
        }
        // Apply native size modifier on x86-64 Linux:
        //   s!/S! = short = 2 bytes (same as default)
        //   i!/I! = int = 4 bytes (same as default)
        //   l!/L! = long = 8 bytes (upgrade from 4 to 8)
        //   q!/Q!/j!/J! = already 8 bytes
        let template = if has_native && ch == 'l' {
            Template::I64
        } else if has_native && ch == 'L' {
            Template::U64
        } else {
            template
        };
        if iter.next_if(|c| c == &'*').is_some() {
            temp.push(TemplateNode {
                template,
                endian,
                repeat: None,
                explicit_count: true,
            });
        } else if let Some(d1) = iter.next_if(|c| c.is_ascii_digit()) {
            // Accumulate the count with checked arithmetic capped at
            // i64::MAX (CRuby uses a C `long`): an overflowing count like
            // "@99999999999999999999999999" raises RangeError "pack length
            // too big" in CRuby. The unchecked version overflowed usize and
            // panicked (non-unwinding -> process abort) in debug builds.
            let too_big = || MonorubyErr::rangeerr("pack length too big");
            let mut count = (d1 as u32 - '0' as u32) as i64;
            while let Some(d) = iter.next_if(|c| c.is_ascii_digit()) {
                count = count
                    .checked_mul(10)
                    .and_then(|c| c.checked_add((d as u32 - '0' as u32) as i64))
                    .ok_or_else(too_big)?;
            }
            let count = count as usize;
            temp.push(TemplateNode {
                template,
                endian,
                repeat: Some(count),
                explicit_count: true,
            });
        } else {
            temp.push(TemplateNode {
                template,
                endian,
                repeat: Some(1),
                explicit_count: false,
            });
        }
    }
    Ok(temp)
}

/// Get bytes from a Value for pack string templates (a/A/Z/m/M/u).
/// Calls `#to_str` if the value is not already a String.
/// Convert a value to f64 for pack float formats (D/d/E/e/F/f/G/g).
/// Rejects nil, String, and non-Numeric objects with TypeError.
/// Calls #to_f for Numeric objects that aren't directly Float/Fixnum/BigInt.
fn coerce_to_pack_f64(vm: &mut Executor, globals: &mut Globals, value: &Value) -> Result<f64> {
    match value.unpack() {
        RV::Fixnum(i) => Ok(i as f64),
        RV::Float(f) => Ok(f),
        RV::BigInt(b) => b
            .to_f64()
            .ok_or_else(|| MonorubyErr::rangeerr("bignum too big to convert into Float")),
        _ => {
            // Reject nil, true, false, String, Symbol, and non-Numeric types.
            if value.is_nil() || value.is_packed_value() || value.is_str().is_some() {
                return Err(MonorubyErr::cant_convert_into_float(globals, *value));
            }
            // Try #to_f for Numeric subclasses (Rational, Complex, etc.)
            if let Some(result) = crate::coerce::check_funcall(vm, globals, *value, IdentId::TO_F)?
            {
                match result.unpack() {
                    RV::Float(f) => Ok(f),
                    RV::Fixnum(i) => Ok(i as f64),
                    _ => Err(MonorubyErr::cant_convert_error_f(globals, *value, result)),
                }
            } else {
                Err(MonorubyErr::cant_convert_into_float(globals, *value))
            }
        }
    }
}

/// Resolve a pointer written by `pack('p'/'P')` back to the String it
/// came from, among the objects `pack` associated with the string being
/// unpacked. CRuby's `str_associated` / "no associated pointer" checks.
fn lookup_associated(associated: Option<Value>, ptr: usize) -> Result<Value> {
    let Some(list) = associated else {
        return Err(MonorubyErr::argumenterr("no associated pointer"));
    };
    for v in list.as_array().iter() {
        if let Some(inner) = v.is_rstring_inner()
            && inner.as_bytes().as_ptr() as usize == ptr
        {
            return Ok(*v);
        }
    }
    Err(MonorubyErr::argumenterr("non associated pointer"))
}

/// The String a `pack('p'/'P')` directive points at, and the address of
/// its bytes. `nil` packs a null pointer. The String itself is what gets
/// associated with the result, which both keeps it (and so the address)
/// alive and lets `unpack` hand the very same object back.
fn pack_pointer_target(
    vm: &mut Executor,
    globals: &mut Globals,
    value: Value,
) -> Result<(Value, usize)> {
    if value.is_nil() {
        return Ok((value, 0));
    }
    let target = if value.is_rstring_inner().is_some() {
        value
    } else {
        value.coerce_to_rstring(vm, globals)?.as_val()
    };
    let ptr = target.as_rstring_inner().as_bytes().as_ptr() as usize;
    Ok((target, ptr))
}

fn get_pack_string(vm: &mut Executor, globals: &mut Globals, value: Value) -> Result<Vec<u8>> {
    if value.is_nil() {
        return Ok(Vec::new());
    }
    if let Some(s) = value.is_rstring_inner() {
        Ok(s.as_bytes().to_vec())
    } else {
        let rstr = value.coerce_to_rstring(vm, globals)?;
        Ok(rstr.as_bytes().to_vec())
    }
}

/// Strict variant for directives where nil is *not* a free pass to
/// an empty string. CRuby's `pack("m")` and `pack("u")` raise
/// `TypeError: no implicit conversion of nil into String` instead
/// of treating nil as `""`.
fn get_pack_string_strict(
    vm: &mut Executor,
    globals: &mut Globals,
    value: Value,
) -> Result<Vec<u8>> {
    if let Some(s) = value.is_rstring_inner() {
        Ok(s.as_bytes().to_vec())
    } else {
        let rstr = value.coerce_to_rstring(vm, globals)?;
        Ok(rstr.as_bytes().to_vec())
    }
}

/// Get string for 'M' (quoted-printable) format.
/// M uses #to_s (not #to_str) and converts nil, Symbol, Integer, Float, etc.
fn get_pack_string_for_m(
    vm: &mut Executor,
    globals: &mut Globals,
    value: Value,
) -> Result<Vec<u8>> {
    if value.is_nil() {
        return Ok(Vec::new());
    }
    if let Some(s) = value.is_rstring_inner() {
        return Ok(s.as_bytes().to_vec());
    }
    // Call #to_s on the value.
    let to_s_id = IdentId::TO_S;
    let result = vm.invoke_method_inner(globals, to_s_id, value, &[], None, None)?;
    if let Some(s) = result.is_rstring_inner() {
        Ok(s.as_bytes().to_vec())
    } else {
        // If #to_s doesn't return a String, use default string representation.
        let s = value.to_s(&globals.store);
        Ok(s.into_bytes())
    }
}

// --- Base64 encoding/decoding ---

const BASE64_CHARS: &[u8] = b"ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";

fn base64_encode(data: &[u8], line_len: usize) -> String {
    let mut col = 0;
    // line_len is the number of input bytes per line (default 45 -> 60 output chars)
    let chars_per_line = if line_len == 0 {
        0
    } else {
        (line_len / 3) * 4 + if line_len % 3 != 0 { 4 } else { 0 }
    };
    // Size the output once (4 chars per 3 bytes, plus the line breaks)
    // instead of growing it by doubling from empty.
    let quads = data.len().div_ceil(3) * 4;
    let newlines = if chars_per_line > 0 {
        quads.div_ceil(chars_per_line)
    } else {
        0
    };
    let mut result = String::with_capacity(quads + newlines);

    for chunk in data.chunks(3) {
        let b0 = chunk[0] as u32;
        let b1 = if chunk.len() > 1 { chunk[1] as u32 } else { 0 };
        let b2 = if chunk.len() > 2 { chunk[2] as u32 } else { 0 };
        let triple = (b0 << 16) | (b1 << 8) | b2;

        result.push(BASE64_CHARS[((triple >> 18) & 0x3F) as usize] as char);
        result.push(BASE64_CHARS[((triple >> 12) & 0x3F) as usize] as char);
        if chunk.len() > 1 {
            result.push(BASE64_CHARS[((triple >> 6) & 0x3F) as usize] as char);
        } else {
            result.push('=');
        }
        if chunk.len() > 2 {
            result.push(BASE64_CHARS[(triple & 0x3F) as usize] as char);
        } else {
            result.push('=');
        }
        col += 4;

        if chars_per_line > 0 && col >= chars_per_line {
            result.push('\n');
            col = 0;
        }
    }

    // If line_len > 0 and we haven't ended with a newline, add one
    if chars_per_line > 0 && col > 0 {
        result.push('\n');
    }
    // If data is empty, no output

    result
}

fn base64_decode_char(c: u8) -> Option<u8> {
    match c {
        b'A'..=b'Z' => Some(c - b'A'),
        b'a'..=b'z' => Some(c - b'a' + 26),
        b'0'..=b'9' => Some(c - b'0' + 52),
        b'+' => Some(62),
        b'/' => Some(63),
        _ => None,
    }
}

/// CRuby's `unpack("m0")`: every byte must be part of a well-formed,
/// correctly padded base64 stream — no whitespace, no stray bytes, and
/// a length that is a multiple of four.
fn base64_decode_strict(data: &[u8]) -> Result<Vec<u8>> {
    let invalid = || MonorubyErr::argumenterr("invalid base64");
    if data.len() % 4 != 0 {
        return Err(invalid());
    }
    let mut result = Vec::with_capacity(data.len() / 4 * 3);
    let last = data.len() / 4;
    for (group, quad) in data.chunks(4).enumerate() {
        let pad = quad.iter().rev().take_while(|&&c| c == b'=').count();
        // Padding is only legal, and at most two bytes wide, in the
        // final group.
        if pad > 2 || (pad > 0 && group + 1 != last) {
            return Err(invalid());
        }
        let mut vals = [0u8; 4];
        for (i, &c) in quad.iter().take(4 - pad).enumerate() {
            vals[i] = base64_decode_char(c).ok_or_else(invalid)?;
        }
        let triple = (vals[0] as u32) << 18
            | (vals[1] as u32) << 12
            | (vals[2] as u32) << 6
            | vals[3] as u32;
        result.push((triple >> 16) as u8);
        if pad < 2 {
            result.push((triple >> 8) as u8);
        }
        if pad < 1 {
            result.push(triple as u8);
        }
    }
    Ok(result)
}

/// CRuby's lenient `unpack("m")` (pack.c): bytes outside the alphabet
/// are skipped, a `=` ends the stream once two sextets of a group have
/// been read, and a trailing partial group yields the bytes its sextets
/// complete (so missing padding decodes like present padding).
fn base64_decode(data: &[u8]) -> Vec<u8> {
    let mut result = Vec::with_capacity(data.len() / 4 * 3 + 2);
    let len = data.len();
    let at = |i: usize| -> Option<u8> { data.get(i).and_then(|&c| base64_decode_char(c)) };
    let is_pad = |i: usize| data.get(i) == Some(&b'=');
    let mut s = 0;
    let (mut a, mut b, mut c): (Option<u8>, Option<u8>, Option<u8>);
    loop {
        a = None;
        b = None;
        c = None;
        while s < len && at(s).is_none() {
            s += 1;
        }
        if s >= len {
            break;
        }
        a = at(s);
        s += 1;
        while s < len && at(s).is_none() {
            s += 1;
        }
        if s >= len {
            break;
        }
        b = at(s);
        s += 1;
        while s < len && at(s).is_none() && !is_pad(s) {
            s += 1;
        }
        if s >= len || is_pad(s) {
            break;
        }
        c = at(s);
        s += 1;
        while s < len && at(s).is_none() && !is_pad(s) {
            s += 1;
        }
        if s >= len || is_pad(s) {
            break;
        }
        let d = at(s).unwrap();
        s += 1;
        let (a, b, c) = (a.unwrap(), b.unwrap(), c.unwrap());
        result.push(a << 2 | b >> 4);
        result.push(b << 4 | c >> 2);
        result.push(c << 6 | d);
    }
    if let (Some(a), Some(b)) = (a, b) {
        result.push(a << 2 | b >> 4);
        if let Some(c) = c {
            result.push(b << 4 | c >> 2);
        }
    }
    result
}

// --- MIME Quoted-Printable encoding/decoding ---

fn qp_encode(data: &[u8], line_len: usize) -> String {
    if data.is_empty() {
        return String::new();
    }

    let mut result = String::new();
    let mut col: usize = 0;
    // CRuby: soft break when col > line_len (before adding next char).
    // For line_len <= 1, use default 72.
    let limit = if line_len > 1 { line_len } else { 72 };

    for &byte in data.iter() {
        if byte == b'\n' {
            // If the previous character on this line was tab or space,
            // insert a soft break before the hard newline.
            if col > 0 {
                let prev = result.as_bytes()[result.len() - 1];
                if prev == b'\t' || prev == b' ' {
                    result.push('=');
                    result.push('\n');
                }
            }
            result.push('\n');
            col = 0;
            continue;
        }

        // Check if we should emit a soft break before adding this character.
        if col > limit {
            result.push('=');
            result.push('\n');
            col = 0;
        }

        if byte == b'\t' || byte == b' ' || (byte >= 33 && byte <= 126 && byte != b'=') {
            result.push(byte as char);
            col += 1;
        } else {
            result.push_str(&format!("={:02X}", byte));
            col += 3;
        }
    }

    // Always end with soft line break if not already ending with newline.
    if !result.ends_with('\n') {
        result.push('=');
        result.push('\n');
    }

    result
}

fn qp_decode(data: &[u8]) -> Vec<u8> {
    let mut result = Vec::new();
    let mut i = 0;
    while i < data.len() {
        if data[i] == b'=' {
            if i + 2 < data.len() {
                if data[i + 1] == b'\n'
                    || (data[i + 1] == b'\r' && i + 2 < data.len() && data[i + 2] == b'\n')
                {
                    // soft line break
                    if data[i + 1] == b'\r' {
                        i += 3;
                    } else {
                        i += 2;
                    }
                    continue;
                }
                let hi = hex_val(data[i + 1]);
                let lo = hex_val(data[i + 2]);
                if let (Some(h), Some(l)) = (hi, lo) {
                    result.push((h << 4) | l);
                    i += 3;
                    continue;
                }
            } else if i + 1 < data.len() && data[i + 1] == b'\n' {
                i += 2;
                continue;
            }
            result.push(data[i]);
            i += 1;
        } else {
            result.push(data[i]);
            i += 1;
        }
    }
    result
}

fn hex_val(c: u8) -> Option<u8> {
    match c {
        b'0'..=b'9' => Some(c - b'0'),
        b'A'..=b'F' => Some(c - b'A' + 10),
        b'a'..=b'f' => Some(c - b'a' + 10),
        _ => None,
    }
}

// --- UU encoding/decoding ---

fn uu_encode(data: &[u8], line_len: usize) -> String {
    let mut result = String::new();
    // uuencode emits 4 output chars per 3 input bytes, so the per-line
    // input count is floored to a multiple of 3 (CRuby: `u7` ⇒ 6 bytes
    // per line, `u5` ⇒ 3). A count of 0 means the default 45.
    let bytes_per_line = if line_len == 0 {
        45
    } else {
        (line_len.min(45) / 3) * 3
    };

    for chunk in data.chunks(bytes_per_line) {
        // length byte
        result.push((chunk.len() as u8 + 32) as char);

        for triple in chunk.chunks(3) {
            let b0 = triple[0] as u32;
            let b1 = if triple.len() > 1 {
                triple[1] as u32
            } else {
                0
            };
            let b2 = if triple.len() > 2 {
                triple[2] as u32
            } else {
                0
            };
            let val = (b0 << 16) | (b1 << 8) | b2;

            result.push(uu_char((val >> 18) & 0x3F));
            result.push(uu_char((val >> 12) & 0x3F));
            result.push(uu_char((val >> 6) & 0x3F));
            result.push(uu_char(val & 0x3F));
        }

        result.push('\n');
    }

    result
}

fn uu_char(val: u32) -> char {
    if val == 0 {
        '`'
    } else {
        (val as u8 + 32) as char
    }
}

fn uu_decode(data: &[u8]) -> Vec<u8> {
    let mut result = Vec::new();

    for line in data.split(|&b| b == b'\n') {
        if line.is_empty() {
            continue;
        }
        let len_byte = line[0];
        let expected_len = if len_byte >= 32 {
            (len_byte - 32) as usize
        } else {
            continue;
        };
        if expected_len == 0 {
            continue;
        }

        let encoded = &line[1..];
        let mut decoded_line = Vec::new();
        let mut i = 0;

        while i + 3 < encoded.len() {
            let c0 = uu_decode_char(encoded[i]);
            let c1 = uu_decode_char(encoded[i + 1]);
            let c2 = uu_decode_char(encoded[i + 2]);
            let c3 = uu_decode_char(encoded[i + 3]);
            let val = (c0 << 18) | (c1 << 12) | (c2 << 6) | c3;
            decoded_line.push((val >> 16) as u8);
            decoded_line.push((val >> 8) as u8);
            decoded_line.push(val as u8);
            i += 4;
        }

        decoded_line.truncate(expected_len);
        result.extend_from_slice(&decoded_line);
    }

    result
}

fn uu_decode_char(c: u8) -> u32 {
    if c == b'`' {
        0
    } else if c >= 32 {
        (c - 32) as u32 & 0x3F
    } else {
        0
    }
}

// --- ULEB128 / SLEB128 (DWARF-style variable-length integers) ---
//
// Used by the Ruby 4.1+ `R` (unsigned) and `r` (signed) directives.
// Each byte stores 7 bits; bit 7 (the MSB) signals "more bytes
// follow." For SLEB128 the final byte is sign-extended from bit 6.

fn encode_uleb128(buf: &mut StringBuf, mut val: u64) {
    loop {
        let mut byte = (val & 0x7F) as u8;
        val >>= 7;
        if val != 0 {
            byte |= 0x80;
            buf.push(byte);
        } else {
            buf.push(byte);
            break;
        }
    }
}

fn encode_sleb128(buf: &mut StringBuf, mut val: i64) {
    loop {
        let byte = (val & 0x7F) as u8;
        // `val` arithmetically shifts (sign-extends) since it's i64.
        val >>= 7;
        // The terminator condition is: the remaining bits are all
        // sign bits, AND bit 6 of the emitted byte already encodes
        // that sign. Otherwise we still need a continuation byte.
        let sign_bit = (byte & 0x40) != 0;
        if (val == 0 && !sign_bit) || (val == -1 && sign_bit) {
            buf.push(byte);
            break;
        }
        buf.push(byte | 0x80);
    }
}

enum UlebOutcome {
    Value(u64),
    /// The next byte had its continuation bit set but the source ran
    /// out before reaching a terminating byte. Decoded bytes are
    /// discarded.
    Incomplete,
    /// No bytes left to decode at all.
    End,
}

fn unpack_uleb128(b: &mut ByteIter) -> UlebOutcome {
    if b.is_empty() {
        return UlebOutcome::End;
    }
    let mut result: u64 = 0;
    let mut shift: u32 = 0;
    loop {
        let byte = match b.next() {
            Some(byte) => byte,
            None => return UlebOutcome::Incomplete,
        };
        // 64-bit ceiling: 9 full payload bytes + a 10th byte whose
        // top bit can carry exactly the high bit of the result. If
        // shift exceeds 63, the remaining bits would overflow; CRuby
        // truncates by dropping them, which we do via wrapping shifts.
        let payload = (byte & 0x7F) as u64;
        if shift < 64 {
            result |= payload.wrapping_shl(shift);
        }
        if byte & 0x80 == 0 {
            return UlebOutcome::Value(result);
        }
        shift += 7;
    }
}

enum SlebOutcome {
    Value(i64),
    Incomplete,
    End,
}

fn unpack_sleb128(b: &mut ByteIter) -> SlebOutcome {
    if b.is_empty() {
        return SlebOutcome::End;
    }
    let mut result: i64 = 0;
    let mut shift: u32 = 0;
    loop {
        let byte = match b.next() {
            Some(byte) => byte,
            None => return SlebOutcome::Incomplete,
        };
        let payload = (byte & 0x7F) as i64;
        if shift < 64 {
            result |= payload.wrapping_shl(shift);
        }
        shift += 7;
        if byte & 0x80 == 0 {
            // Sign-extend from bit 6 of the final byte.
            if shift < 64 && (byte & 0x40) != 0 {
                result |= (-1i64).wrapping_shl(shift);
            }
            return SlebOutcome::Value(result);
        }
    }
}

// --- BER compressed integer encoding/decoding ---

/// BER-compress one `w` argument. Uses the arbitrary-precision path for a
/// Bignum (which doesn't fit a `u64`); otherwise coerces via `#to_int`.
fn ber_encode_value(
    buf: &mut StringBuf,
    vm: &mut Executor,
    globals: &mut Globals,
    value: Value,
) -> Result<()> {
    if let RV::BigInt(big) = value.unpack() {
        use num::Signed;
        if big.is_negative() {
            return Err(MonorubyErr::argumenterr("can't compress negative numbers"));
        }
        ber_encode_bigint(buf, big);
    } else {
        let i = value.coerce_to_int_i64(vm, globals)?;
        if i < 0 {
            return Err(MonorubyErr::argumenterr("can't compress negative numbers"));
        }
        ber_encode(buf, i as u64);
    }
    Ok(())
}

/// BER-compress a non-negative arbitrary-precision integer: base-128,
/// big-endian, with the high bit set on every group but the last.
fn ber_encode_bigint(buf: &mut StringBuf, val: &num::BigInt) {
    use num::{ToPrimitive, Zero};
    let mask = num::BigInt::from(0x7Fu8);
    let mut v = val.clone();
    let mut tmp = Vec::new();
    tmp.push((&v & &mask).to_u8().unwrap());
    v >>= 7u32;
    while !v.is_zero() {
        tmp.push((&v & &mask).to_u8().unwrap() | 0x80);
        v >>= 7u32;
    }
    tmp.reverse();
    buf.extend_from_slice(&tmp);
}

fn ber_encode(buf: &mut StringBuf, mut val: u64) {
    if val == 0 {
        buf.push(0);
        return;
    }
    // Encode in reverse, then push
    let mut tmp = Vec::new();
    tmp.push((val & 0x7F) as u8);
    val >>= 7;
    while val > 0 {
        tmp.push((val & 0x7F) as u8 | 0x80);
        val >>= 7;
    }
    tmp.reverse();
    buf.extend_from_slice(&tmp);
}

// --- UTF-8 encoding/decoding ---

fn utf8_encode_one(buf: &mut StringBuf, cp: u32) {
    // CRuby's `pack("U")` extends past the strict Unicode range:
    // codepoints up to 0x1FFFFF produce 4-byte sequences (above
    // U+10FFFF, technically invalid Unicode but valid 4-byte UTF-8
    // bit-patterns), and 5- / 6-byte forms cover up to 2^31 - 1
    // and 2^32 - 1 respectively. Caller is responsible for the
    // negative-value / >2^32 RangeError checks.
    if cp <= 0x7F {
        buf.push(cp as u8);
    } else if cp <= 0x7FF {
        buf.push((0xC0 | (cp >> 6)) as u8);
        buf.push((0x80 | (cp & 0x3F)) as u8);
    } else if cp <= 0xFFFF {
        buf.push((0xE0 | (cp >> 12)) as u8);
        buf.push((0x80 | ((cp >> 6) & 0x3F)) as u8);
        buf.push((0x80 | (cp & 0x3F)) as u8);
    } else if cp <= 0x1F_FFFF {
        buf.push((0xF0 | (cp >> 18)) as u8);
        buf.push((0x80 | ((cp >> 12) & 0x3F)) as u8);
        buf.push((0x80 | ((cp >> 6) & 0x3F)) as u8);
        buf.push((0x80 | (cp & 0x3F)) as u8);
    } else if cp <= 0x3FF_FFFF {
        buf.push((0xF8 | (cp >> 24)) as u8);
        buf.push((0x80 | ((cp >> 18) & 0x3F)) as u8);
        buf.push((0x80 | ((cp >> 12) & 0x3F)) as u8);
        buf.push((0x80 | ((cp >> 6) & 0x3F)) as u8);
        buf.push((0x80 | (cp & 0x3F)) as u8);
    } else {
        buf.push((0xFC | (cp >> 30)) as u8);
        buf.push((0x80 | ((cp >> 24) & 0x3F)) as u8);
        buf.push((0x80 | ((cp >> 18) & 0x3F)) as u8);
        buf.push((0x80 | ((cp >> 12) & 0x3F)) as u8);
        buf.push((0x80 | ((cp >> 6) & 0x3F)) as u8);
        buf.push((0x80 | (cp & 0x3F)) as u8);
    }
}

/// CRuby's `utf8_to_uv`: one character of the original (pre-2003)
/// UTF-8, up to six bytes and `0x7FFFFFFF`, surrogates included. A
/// lead byte with fewer bytes after it than it announces says how many
/// it wanted; a continuation byte that is none, or a byte that leads
/// nothing, is plainly malformed; and a sequence longer than its value
/// needs is redundant.
fn utf8_decode_one(b: &mut ByteIter) -> Result<u32> {
    let malformed = || MonorubyErr::argumenterr("malformed UTF-8 character");
    let given = b.remaining().len();
    let first = b.next().ok_or_else(malformed)?;
    if first & 0x80 == 0 {
        return Ok(first as u32);
    }
    let (n, mut uv) = if first & 0x40 == 0 {
        return Err(malformed());
    } else if first & 0x20 == 0 {
        (2, first as u32 & 0x1F)
    } else if first & 0x10 == 0 {
        (3, first as u32 & 0x0F)
    } else if first & 0x08 == 0 {
        (4, first as u32 & 0x07)
    } else if first & 0x04 == 0 {
        (5, first as u32 & 0x03)
    } else if first & 0x02 == 0 {
        (6, first as u32 & 0x01)
    } else {
        return Err(malformed());
    };
    if n > given {
        return Err(MonorubyErr::argumenterr(format!(
            "malformed UTF-8 character (expected {n} bytes, given {given} bytes)"
        )));
    }
    for _ in 1..n {
        let c = b.next().ok_or_else(malformed)?;
        if c & 0xC0 != 0x80 {
            return Err(malformed());
        }
        uv = (uv << 6) | (c as u32 & 0x3F);
    }
    const LIMITS: [u32; 7] = [0, 0x80, 0x800, 0x10000, 0x200000, 0x4000000, 0x80000000];
    if uv < LIMITS[n - 1] {
        return Err(MonorubyErr::argumenterr("redundant UTF-8 sequence"));
    }
    Ok(uv)
}

fn ber_decode(b: &mut ByteIter) -> Result<Value> {
    // Accumulate in a `u64` while it fits and spill to a BigInt once the
    // next group would overflow — a BER group can encode any width
    // (`"\x84\x80\x80\x80\x80\x80\x80\x80\x80\x00"` is 2**65).
    let mut val: u64 = 0;
    let mut big: Option<num::BigInt> = None;
    loop {
        let Some(byte) = b.next() else {
            return Err(MonorubyErr::argumenterr("malformed BER compressed integer"));
        };
        let group = (byte & 0x7F) as u64;
        match &mut big {
            Some(acc) => {
                *acc <<= 7u32;
                *acc += group;
            }
            None => match val.checked_shl(7).filter(|v| v >> 7 == val) {
                Some(shifted) => val = shifted | group,
                None => {
                    let mut acc = num::BigInt::from(val);
                    acc <<= 7u32;
                    acc += group;
                    big = Some(acc);
                }
            },
        }
        if byte & 0x80 == 0 {
            return Ok(match big {
                Some(acc) => Value::bigint(acc),
                None => Value::integer_from_u64(val),
            });
        }
    }
}
