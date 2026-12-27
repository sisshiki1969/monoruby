//! Searches of the programs that begin with `^`. A match begins at the
//! start of a line, so the tries are there and nowhere else: a mask of the
//! newlines finds them.
//!
//! Most of these programs also have a *needle*, which every match has (it
//! is what naraku's prefilter searches): ` = ` in `^(\w+) = (.*)$`. A *look*
//! for the next needle tells the first line that can still match, or that
//! there is none. It is worth it where the needle is rare and a waste
//! where most lines have one, so the search tries the lines and looks in
//! between, as often as the looks before have paid ([`Record`]).
use super::*;
use std::sync::atomic::{AtomicI64, Ordering::Relaxed};

pub(super) struct Needle {
    /// `needle_body` of the view.
    body: *const std::ffi::c_void,
    before: Before,
    /// The most bytes between the start of a match and its needle.
    max_distance: usize,
    record: Record,
}

/// The bytes a match can have before its needle.
enum Before {
    Any,
    /// All but the newline.
    Line,
    These(Box<[bool; 256]>),
}

impl Needle {
    pub(super) fn new(view: &View, info: &naraku_regex_jit_info) -> Option<Self> {
        if info.needle_body.is_null() {
            return None;
        }
        Some(Self {
            body: info.needle_body,
            before: before(view, info.needle_str),
            max_distance: match info.needle_max_distance {
                u32::MAX => usize::MAX,
                n => n as usize,
            },
            record: Record::default(),
        })
    }

    /// A position from which the search can go on: no match begins at a
    /// line between `from` and it. `None`: nor at any line after `from`.
    fn next(&self, s: &[u8], from: usize) -> Option<usize> {
        // SAFETY: the body lives as long as the program, and the code does
        // not outlive that.
        let at = unsafe { naraku_regex_jit_needle_find(self.body, s.as_ptr(), s.len(), from) };
        if at == usize::MAX {
            return None;
        }
        // A match from before `at` has its needle there or later, so all
        // that is between its start and `at` are bytes of `before`.
        let low = from.max(at.saturating_sub(self.max_distance));
        let run = match &self.before {
            Before::Any => return Some(low),
            Before::Line => {
                let mut end = at;
                loop {
                    let begin = end.saturating_sub(64).max(low);
                    let mask = newlines(s, begin, end);
                    if mask != 0 {
                        break begin + 64 - mask.leading_zeros() as usize;
                    }
                    if begin == low {
                        break low;
                    }
                    end = begin;
                }
            }
            Before::These(set) => {
                let near = &s[low..at][(at - low).saturating_sub(MAX_RUN)..];
                let run = near.iter().rev().take_while(|b| set[**b as usize]);
                match run.count() {
                    MAX_RUN => return Some(low),
                    n if set[b'\n' as usize] => return Some(at - n),
                    n => at - n,
                }
            }
        };
        if run == 0 || s[run - 1] == b'\n' {
            Some(run)
        } else {
            // No line begins between `run` and `at`.
            Some(at + 1)
        }
    }
}

/// How far back from a needle the bytes of [`Before::These`] are read.
const MAX_RUN: usize = 1024;

/// The bytes read on the ways from the start of the program to the string
/// `needle`, or to the end of the program.
fn before(view: &View, needle: u32) -> Before {
    let mut set = Box::new([false; 256]);
    let mut seen = vec![false; view.insns.len()];
    let mut ways = vec![0];
    while let Some(i) = ways.pop() {
        if std::mem::replace(&mut seen[i], true) {
            continue;
        }
        let insn = &view.insns[i];
        match insn.op {
            NARAKU_JIT_MATCH | NARAKU_JIT_FAIL => continue,
            NARAKU_JIT_NOP
            | NARAKU_JIT_CAPTURE_BEGIN
            | NARAKU_JIT_CAPTURE_END
            | NARAKU_JIT_ATOMIC_BEGIN
            | NARAKU_JIT_ATOMIC_END
            | NARAKU_JIT_REPEAT_INIT
            | NARAKU_JIT_LOOP_ENTER
            | NARAKU_JIT_PEEK
            | NARAKU_JIT_BEGIN_LINE
            | NARAKU_JIT_END_LINE
            | NARAKU_JIT_BEGIN_STRING
            | NARAKU_JIT_END_STRING
            | NARAKU_JIT_END_STRING_LOOSE
            | NARAKU_JIT_END_PREVIOUS_MATCH
            | NARAKU_JIT_WORD_BOUNDARY
            | NARAKU_JIT_NOT_WORD_BOUNDARY => {}
            NARAKU_JIT_JUMP => {
                ways.push(insn.a as usize);
                continue;
            }
            NARAKU_JIT_PUSH | NARAKU_JIT_SPLIT_PEEK | NARAKU_JIT_LOOP_PEEK => {
                ways.push(insn.a as usize)
            }
            NARAKU_JIT_JUMP_IF_SET
            | NARAKU_JIT_REPEAT_GREEDY
            | NARAKU_JIT_REPEAT_RELUCTANT
            | NARAKU_JIT_REPEAT_END => ways.push(insn.b as usize),
            NARAKU_JIT_STR if insn.a == needle => continue,
            NARAKU_JIT_STR => view
                .str(insn.a)
                .iter()
                .for_each(|&b| set[b as usize] = true),
            NARAKU_JIT_STR_FOLD => {
                let codes = view.fold_str(insn.a, insn.b);
                codes.iter().flatten().for_each(|&b| set[b as usize] = true);
                set[128..].fill(true);
            }
            NARAKU_JIT_SET | NARAKU_JIT_LOOP_SET => {
                let ascii = view.set(insn.a);
                (0..128).for_each(|c| set[c] |= ascii[c] != 0);
                if view.set_high(insn.a) {
                    set[128..].fill(true);
                }
            }
            NARAKU_JIT_ANY_BUT_NEWLINE => {
                (0..256).for_each(|c| set[c] |= c != b'\n' as usize);
            }
            // Among others the lookarounds, which read ahead.
            _ => return Before::Any,
        }
        ways.push(i + 1);
    }
    let mut others = (0..256).filter(|&c| !set[c]);
    match (others.next(), others.next()) {
        (None, _) => Before::Any,
        (Some(10), None) => Before::Line,
        _ => Before::These(set),
    }
}

/// How the looks for a needle have fared in the searches of a program. The
/// unit of work is a step of the code, or [`READ`] bytes read to find the
/// lines: about a nanosecond. The numbers decide when to look and nothing
/// else, so it does no harm that searches of two threads mix them up.
#[derive(Default)]
struct Record {
    /// The work to do before the next look.
    due: AtomicI64,
    /// The work to do between two looks: none while they pay.
    gap: AtomicI64,
    /// What it took to try the lines of the last so many bytes.
    work: AtomicI64,
    bytes: AtomicI64,
}

const READ: usize = 16;
/// What a look costs.
const LOOK: i64 = 24;
/// The longest gap, so that the looks that do not pay take a few percent.
const MAX_GAP: i64 = 1024;

impl Record {
    /// Whether to try the lines of `n` bytes takes more than `work`.
    fn exceeds(&self, n: usize, work: i64) -> bool {
        n as i64 * self.work.load(Relaxed) > work * self.bytes.load(Relaxed)
    }

    /// A look has been made, and `n` bytes skipped. The new `due`.
    fn looked(&self, n: usize) -> i64 {
        let gap = self.gap.load(Relaxed);
        let gap = if self.exceeds(n, LOOK) {
            gap / 2
        } else {
            (2 * gap + 16).min(MAX_GAP)
        };
        self.gap.store(gap, Relaxed);
        self.due.store(gap, Relaxed);
        gap
    }

    /// The lines of `n` bytes have been tried in `steps`. The new `due`.
    fn tried(&self, due: i64, n: usize, steps: i64) -> i64 {
        let work = steps + (n / READ) as i64;
        let mean = |all: &AtomicI64, new: i64| {
            let old = all.load(Relaxed);
            all.store(old - old / 4 + new, Relaxed);
        };
        mean(&self.work, work);
        mean(&self.bytes, n as i64);
        self.due.store(due - work, Relaxed);
        due - work
    }
}

impl Code {
    /// A search of a program that begins with `^`. `table` drops the lines
    /// that what follows the `^` cannot begin at.
    pub(super) fn search_lines(
        &self,
        table: Option<&[bool; 257]>,
        ctx: *mut Ctx,
        s: &[u8],
        start: usize,
        caps: *mut usize,
    ) -> Outcome {
        let len = s.len();
        let Some(needle) = &self.needle else {
            return self.try_lines(table, ctx, s, start, len, caps);
        };
        // SAFETY: the context is live, and the code is not running.
        let budget = || unsafe { (*ctx).budget };
        let record = &needle.record;
        let mut due = record.due.load(Relaxed);
        let mut head = start;
        loop {
            let rest = len - head;
            // The bytes whose lines are tried before the next question
            // whether to look: all that are left if that takes no more than
            // the work that is due, and few when a look will be due soon.
            let leg = match due {
                ..=0 if record.exceeds(rest, LOOK) => {
                    let next = needle.next(s, head);
                    due = record.looked(next.unwrap_or(len) - head);
                    match next {
                        None => return Outcome::NoMatch,
                        Some(at) => head = at,
                    }
                    64
                }
                1.. if !record.exceeds(rest, due) => rest,
                1..=64 => 64,
                _ => 512,
            };
            let stop = len.min(head.max(1).saturating_add(leg));
            let left = budget();
            let out = self.try_lines(table, ctx, s, head, stop, caps);
            let read = match out {
                Outcome::NoMatch => stop - head,
                // A match nearby leaves nothing to skip, and nothing to
                // learn.
                Outcome::Match(at) if at - head >= 64 => at - head,
                _ => return out,
            };
            due = record.tried(due, read, left - budget());
            if stop == len || matches!(out, Outcome::Match(_)) {
                return out;
            }
            head = stop;
        }
    }

    /// Tests: where a look for the needle goes on from `from`, if the
    /// program has one.
    #[cfg(test)]
    pub(crate) fn look(&self, s: &[u8], from: usize) -> Option<Option<usize>> {
        self.needle.as_ref().map(|needle| needle.next(s, from))
    }

    /// Tries the lines that begin in `start..stop`.
    #[inline(always)]
    pub(super) fn try_lines(
        &self,
        table: Option<&[bool; 257]>,
        ctx: *mut Ctx,
        s: &[u8],
        start: usize,
        stop: usize,
        caps: *mut usize,
    ) -> Outcome {
        let (base, len) = (s.as_ptr(), s.len());
        let try_at = |i: usize| {
            let c = if i < len { s[i] as usize } else { 256 };
            if table.is_some_and(|t| !t[c]) {
                return None;
            }
            match (self.entry)(ctx.cast(), base, len, i, caps) {
                1 => Some(Outcome::Match(i)),
                0 => None,
                _ => Some(Outcome::Bail),
            }
        };
        if start == 0
            && let Some(r) = try_at(0)
        {
            return r;
        }
        // The newlines before the positions at or after `start`, other
        // than the last byte: a newline that ends the subject begins no
        // line.
        let end = stop.saturating_sub(1);
        let mut from = start.max(1) - 1;
        while from < end {
            let to = end.min(from + 64);
            let mut mask = newlines(s, from, to);
            while mask != 0 {
                let at = from + mask.trailing_zeros() as usize + 1;
                mask &= mask - 1;
                if let Some(r) = try_at(at) {
                    return r;
                }
            }
            from = to;
        }
        Outcome::NoMatch
    }
}

/// Bit `k` is set when `s[from + k]` is a newline, for the bytes before
/// `to`, which are at most 64.
#[inline(always)]
fn newlines(s: &[u8], from: usize, to: usize) -> u64 {
    use std::arch::x86_64::*;
    let sixteen = |at: usize| {
        let bytes: &[u8; 16] = s[at..at + 16].try_into().unwrap();
        // SAFETY: SSE2 is part of x86-64, and 16 bytes are there.
        unsafe {
            let bytes = _mm_loadu_si128(bytes.as_ptr().cast());
            _mm_movemask_epi8(_mm_cmpeq_epi8(bytes, _mm_set1_epi8(b'\n' as i8))) as u32
        }
    };
    let thirty_two = |at: usize| (sixteen(at) | sixteen(at + 16) << 16) as u64;
    let n = to - from;
    if n == 64 {
        return thirty_two(from) | thirty_two(from + 32) << 32;
    }
    // The last 16 bytes, also those of them that are before `from`.
    let last = match to {
        16.. => sixteen(to - 16) as u64,
        _ => newlines_bytewise(&s[..to]) << (16 - to),
    };
    if n < 16 {
        return last >> (16 - n);
    }
    let mut mask = last << (n - 16);
    let mut k = 0;
    while k + 16 < n {
        mask |= (sixteen(from + k) as u64) << k;
        k += 16;
    }
    mask
}

/// Out of line: inlined, it is vectorized, and every search loads the
/// constants of that.
#[cold]
#[inline(never)]
fn newlines_bytewise(s: &[u8]) -> u64 {
    s.iter()
        .rev()
        .fold(0, |mask, &b| mask << 1 | (b == b'\n') as u64)
}
