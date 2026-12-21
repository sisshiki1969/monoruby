//! The positions of a window that can begin a match, as bit masks.
//!
//! A search over a window used to leave a byte loop at each candidate,
//! call the code and come back: where candidates are close (`abcX` for
//! `abc[0-9]`, a space every few bytes for `\s+\d`) that exit is
//! mispredicted once per candidate, which cost more than the try. A mask
//! of 64 positions is built without a data-dependent branch, and its set
//! bits are taken in turn.
//!
//! With SSSE3 the mask of 16 bytes is two `pshufb` lookups: the 256-entry
//! table is 16 rows (the high nibble) of 16 bits (the low nibble), and
//! rows with the same bits share one of up to eight buckets, so that a
//! byte is in the set when `lo[low] & hi[high]` is not zero. A table with
//! more than eight distinct rows, or a CPU without SSSE3, takes the
//! scalar loop.

use std::arch::x86_64::*;

pub(super) struct Mask {
    nibbles: Option<Nibbles>,
}

struct Nibbles {
    lo: [u8; 16],
    hi: [u8; 16],
}

impl Mask {
    pub(super) fn new(table: &[bool; 257]) -> Self {
        let nibbles = if std::arch::is_x86_feature_detected!("ssse3") {
            Nibbles::new(table)
        } else {
            None
        };
        Self { nibbles }
    }

    /// Bit `k` is set when `chunk[k]` is in the table. At most 64 bytes.
    #[inline]
    pub(super) fn of(&self, table: &[bool; 257], chunk: &[u8]) -> u64 {
        debug_assert!(chunk.len() <= 64);
        match &self.nibbles {
            // SAFETY: `nibbles` is only made where SSSE3 was detected.
            Some(n) => unsafe { n.of(table, chunk) },
            None => scalar(table, chunk, 0),
        }
    }

    #[cfg(test)]
    pub(super) fn is_simd(&self) -> bool {
        self.nibbles.is_some()
    }
}

#[inline]
fn scalar(table: &[bool; 257], chunk: &[u8], from: usize) -> u64 {
    let mut mask = 0u64;
    for (k, &b) in chunk.iter().enumerate().skip(from) {
        mask |= (table[b as usize] as u64) << k;
    }
    mask
}

impl Nibbles {
    fn new(table: &[bool; 257]) -> Option<Self> {
        let mut rows = [0u16; 16];
        for (b, &set) in table[..256].iter().enumerate() {
            rows[b >> 4] |= (set as u16) << (b & 15);
        }
        let mut buckets: Vec<u16> = Vec::new();
        let (mut lo, mut hi) = ([0u8; 16], [0u8; 16]);
        for (h, &row) in rows.iter().enumerate() {
            if row == 0 {
                continue;
            }
            let i = match buckets.iter().position(|&r| r == row) {
                Some(i) => i,
                None if buckets.len() < 8 => {
                    buckets.push(row);
                    buckets.len() - 1
                }
                None => return None,
            };
            hi[h] = 1 << i;
        }
        for (i, &row) in buckets.iter().enumerate() {
            for (l, e) in lo.iter_mut().enumerate() {
                *e |= (((row >> l) & 1) as u8) << i;
            }
        }
        Some(Self { lo, hi })
    }

    /// # Safety
    /// The CPU has SSSE3.
    #[target_feature(enable = "ssse3")]
    unsafe fn of(&self, table: &[bool; 257], chunk: &[u8]) -> u64 {
        // SAFETY: the loads are unaligned, of 16 bytes inside the arrays
        // and inside `chunk` (`at + 16 <= len`).
        unsafe {
            let lo_table = _mm_loadu_si128(self.lo.as_ptr().cast());
            let hi_table = _mm_loadu_si128(self.hi.as_ptr().cast());
            let low = _mm_set1_epi8(0x0f);
            let mut mask = 0u64;
            let mut at = 0;
            while at + 16 <= chunk.len() {
                let v = _mm_loadu_si128(chunk.as_ptr().add(at).cast());
                let lo = _mm_shuffle_epi8(lo_table, _mm_and_si128(v, low));
                let hi = _mm_shuffle_epi8(hi_table, _mm_and_si128(_mm_srli_epi16(v, 4), low));
                let none = _mm_cmpeq_epi8(_mm_and_si128(lo, hi), _mm_setzero_si128());
                let bits = !(_mm_movemask_epi8(none) as u32) & 0xffff;
                mask |= (bits as u64) << at;
                at += 16;
            }
            mask | scalar(table, chunk, at)
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn table(f: impl Fn(u8) -> bool) -> [bool; 257] {
        let mut t = [false; 257];
        for b in 0..=255u8 {
            t[b as usize] = f(b);
        }
        t
    }

    #[test]
    fn simd_mask_agrees_with_the_table() {
        let tables = [
            table(|b| b == b'a' || b == b'd'),
            table(|b| b.is_ascii_whitespace()),
            table(|b| b.is_ascii_lowercase()),
            table(|b| b.is_ascii_alphanumeric() || b == b'_'),
            table(|b| b >= 0xc2),
            table(|b| b < 0x20 || b == b'"' || b == b'\\'),
            table(|_| true),
            table(|_| false),
            // More than eight distinct rows: the scalar loop.
            table(|b| (b as u32).wrapping_mul(2654435761) >> 28 < 5),
        ];
        let mut x = 0x9e3779b97f4a7c15u64;
        let mut bytes = [0u8; 256];
        for b in &mut bytes {
            x ^= x << 13;
            x ^= x >> 7;
            x ^= x << 17;
            *b = x as u8;
        }
        for (i, t) in tables.iter().enumerate() {
            let m = Mask::new(t);
            if std::arch::is_x86_feature_detected!("ssse3") {
                assert_eq!(m.is_simd(), i != 8, "table {i}");
            }
            for start in 0..192 {
                for len in 0..=64 {
                    let chunk = &bytes[start..start + len];
                    assert_eq!(
                        m.of(t, chunk),
                        scalar(t, chunk, 0),
                        "table {i} {start}+{len}"
                    );
                }
            }
        }
    }
}
