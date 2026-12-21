//! A JIT for naraku's backtracking VM (x86-64).
//!
//! A program that a [`Matcher`](crate::matcher::Matcher) runs often enough
//! is compiled to native code here: naraku's own instructions, one by one,
//! with the same semantics as its VM (`naraku/src/engine/vm.c`). The code
//! reads the subject as ASCII and gives up — *bails* — when that is not
//! enough; the matcher then runs the same call in naraku from scratch, so a
//! bail costs only the work done before it. The code bails
//!
//! - on a byte >= 0x80 that it would have to read as a character (one that
//!   is only compared, as in a literal or a peek table, is fine),
//! - when its step budget runs out (a match that backtracks a lot belongs
//!   to naraku, whose memoization keeps it linear), and
//! - when its backtrack stack is full.
//!
//! Only the instructions of [`naraku_regex_jit_op`] are compiled (the
//! common core, with literals under `/i` where the subject is ASCII;
//! lookaround, back references, repeats with counters, case-folded
//! back references and the rest leave a program to naraku), only for an
//! ASCII-compatible encoding. Tiny searches retain the inline byte filter;
//! longer searches first probe a short ASCII prefix (with a few steps
//! only where the prefilter is one cheap literal), then let naraku's
//! prefilter skip to the first position that can begin a match, pick the
//! candidates of a window after it with the byte filter again, and past
//! the window take turns: the prefilter while its candidates are far
//! apart, the byte filter where they are close (and all along where the
//! prefilter is a weak Teddy). The tries share the same budget, and a
//! search whose failed tries took more steps than naraku's DFA would
//! have counts as a bail.
//!
//! ## The code
//!
//! `extern "C" fn(ctx: *mut Ctx, s: *const u8, len: usize, start: usize,
//! caps: *mut usize) -> i64` tries one start position: 1 with the groups in
//! `caps` (2 × (groups + 1) entries), 0 for no match from there, -1 to hand
//! the call to naraku. A search calls it for each position that can begin
//! a match (the prefilter or [`Filter`]); the budget in `Ctx` is shared
//! by the tries. A null `caps` requests only a boolean. The instruction
//! whitelist in jit_view.c excludes all reads of captured text (including
//! backreferences), so this also skips capture undo records.
//!
//! Registers: `rdi` the `Ctx`, `r8` the subject, `r9` its length, `rdx` the
//! position, `r10` the top of the backtrack stack, `r11` the groups; `rax`,
//! `rcx` and `rsi` are scratch. Nothing callee-saved is used.
//!
//! The backtrack stack (in the `Ctx`) holds entries of four words, the
//! first the address to resume at; a failure pops one, loads its words into
//! `rdx`, `rcx` and `rax` and jumps there. A choice resumes at an
//! instruction with the position in `rdx`. An undo entry restores groups
//! (the address is a stub that writes them back and fails again). A greedy
//! run of a `LOOP_SET` pushes one entry for all its exits (the first and
//! the last position, `rdx` and `rcx`), whose stub resumes at the last and
//! pushes the rest again, rather than one choice per character as the VM
//! does (`PUSH_EXITS`).
//!
//! The code is stateless, so anchored and tiny searches run outside the
//! matcher's lock. It lives in one code area for the process (the test
//! harness shares compiled regexes between interpreters). It is never freed: a program is compiled
//! once it is hot, and the area stops taking code at [`MAX_CODE_BYTES`].

#[path = "jit_mask.rs"]
mod mask;
#[path = "jit_predicate.rs"]
mod predicate;
pub(crate) use predicate::STACK_BYTES;

use crate::*;
use monoasm::*;
use monoasm_macro::monoasm;
use std::mem::{MaybeUninit, offset_of};
use std::sync::Mutex;

/// The groups a compiled program may have, the whole match included.
pub(crate) const MAX_GROUPS: usize = 32;
/// The entries of the backtrack stack.
const STACK_ENTRIES: usize = 256;
/// The instructions a compiled program may have.
const MAX_INSNS: usize = 1024;
/// What the code area takes before it stops compiling.
const MAX_CODE_BYTES: usize = 64 << 20;
/// Avoid the program lock and C call for truly tiny searches. Larger
/// searches use naraku's prefilter, with no length limit.
pub(crate) const TINY_SEARCH: usize = 32;
/// How many anchored tries the byte filter of a prefilter-assisted
/// search picks before the search looks at how close they are: with
/// one position in three or more tried, it hands the call to naraku,
/// whose DFA and memo table handle a dense run of false candidates
/// better.
const PREFILTER_TRIES: usize = 64;
/// How far past the prefilter's first candidate the byte filter picks
/// the candidates: the prefilter searches its needle again after each
/// failed try, which costs more than the filter over a short distance.
const PREFILTER_WINDOW: usize = 1024;
/// The window after a run the prefilter skipped, and the longest one:
/// a window doubles while the prefilter's next candidate is close to
/// its end, so that a text of close candidates asks it rarely.
const PREFILTER_WINDOW_FIRST: usize = 256;
const PREFILTER_WINDOW_MIN: usize = 64;
const PREFILTER_WINDOW_MAX: usize = 4096;
/// A prefilter candidate less than this many bytes after the last try
/// is close: the byte filter scans that far for less than the
/// prefilter's next candidate costs.
/// The steps of the probe before a prefilter of one literal.
const PROBE_STEPS: i64 = 16;
/// A search that took more steps than this, and more than two for
/// three bytes it covered, counts as a bail in the decision to turn the
/// route off: naraku would have been faster (a step costs 2.5 ns or so
/// with its share of a try, a byte in naraku's DFA 1.6 to 2).
const COSTLY_STEPS: usize = 64;
const PREFILTER_NEAR: usize = 32;

/// `naraku_regex_jit_prefilter_*` results (`csrc/jit_view.h`).
const PF_UNSUPPORTED: i32 = -2;
const PF_NONE: i32 = 0;
const PF_FOUND: i32 = 1;
const PF_DENSE: i32 = 2;

/// What a compiled program works in, on the caller's stack.
#[repr(C)]
pub(crate) struct Ctx {
    /// Steps left: a failure, a backward jump, a character of a run.
    budget: i64,
    /// Where the try began (the match's start).
    start: usize,
    /// Where the search began (`\G`).
    gstart: usize,
    /// The end of `stack`.
    limit: *mut u64,
    /// Scratch for a `LOOP_SET` run.
    run_start: usize,
    run_last: usize,
    /// Where each group open now began (the VM's `starts`).
    starts: [usize; MAX_GROUPS],
    stack: [[u64; 4]; STACK_ENTRIES],
}

const BUDGET: i32 = offset_of!(Ctx, budget) as i32;
const START: i32 = offset_of!(Ctx, start) as i32;
const GSTART: i32 = offset_of!(Ctx, gstart) as i32;
const LIMIT: i32 = offset_of!(Ctx, limit) as i32;
const RUN_START: i32 = offset_of!(Ctx, run_start) as i32;
const RUN_LAST: i32 = offset_of!(Ctx, run_last) as i32;
const STARTS: i32 = offset_of!(Ctx, starts) as i32;
const STACK: i32 = offset_of!(Ctx, stack) as i32;

type Entry = extern "C" fn(*mut std::ffi::c_void, *const u8, usize, usize, *mut usize) -> i64;

/// Which positions can begin a match, from the first instruction that
/// reads: a search calls the code only there.
enum Filter {
    /// Any position.
    Any,
    /// Only the start of the subject (`\A`).
    BeginString,
    /// Only the start of a line (`^`): the start of the subject and the
    /// positions after a newline; of those, the ones whose byte (or the
    /// end, 256) is set when what follows the `^` has such a table.
    BeginLine(Option<Box<[bool; 257]>>),
    /// A position whose byte (or the end, 256) is set.
    Table(Box<[bool; 257]>),
}

/// A compiled program.
pub(crate) struct Code {
    entry: Entry,
    pub(crate) predicate: predicate::Predicate,
    filter: Filter,
    /// The filter table as a mask of a window (see jit_mask.rs).
    mask: Option<mask::Mask>,
    /// Skip a byte 0x80..0xBF (UTF-8 and its kin) in a search.
    heads_only: bool,
    /// The program reads where the search began (`\G`): a try cannot be
    /// handed to naraku alone, which would begin a search there.
    gstart: bool,
    /// The prefilter was a search of several literals when the code was
    /// compiled (a hint: the body may have been replaced since).
    literals: bool,
    /// That search is slow where its literals' first bytes are frequent
    /// (the same kind of hint).
    weak: bool,
    /// The program begins with a run (`\w+@`, which is one character
    /// and a run): a try that fails can be as long as the subject.
    run_first: bool,
    /// Check every result against naraku (`MONORUBY_REGEXP_JIT_VERIFY`).
    pub(crate) verify: bool,
}

/// The outcome of a call.
pub(crate) enum Outcome {
    /// A match that began here (the groups are written).
    Match(usize),
    NoMatch,
    /// Hand the call to naraku.
    Bail,
    /// The program's search mode cannot be driven by the prefilter route
    /// (it depends on the body alone): hand this and every later long
    /// search to naraku.
    Unsupported,
}

/// Bit `k` is set when `chunk[k]` is a newline. At most 64 bytes.
fn newlines(chunk: &[u8]) -> u64 {
    use std::arch::x86_64::*;
    let mut mask = 0u64;
    let mut k = 0;
    while k + 16 <= chunk.len() {
        // SAFETY: SSE2 is part of x86-64, and 16 bytes are there.
        let m = unsafe {
            let v = _mm_loadu_si128(chunk.as_ptr().add(k).cast());
            _mm_movemask_epi8(_mm_cmpeq_epi8(v, _mm_set1_epi8(10)))
        };
        mask |= (m as u32 as u64) << k;
        k += 16;
    }
    for (i, &b) in chunk.iter().enumerate().skip(k) {
        mask |= ((b == 10) as u64) << i;
    }
    mask
}

impl Code {
    fn new_ctx(len: usize, start: usize, ctx: &mut MaybeUninit<Ctx>) -> *mut Ctx {
        let p = ctx.as_mut_ptr();
        let rest = (len - start).min(1 << 13) as i64;
        // SAFETY: the fields are written before the code reads them; the
        // rest of the `Ctx` (the stack, the starts) the code writes first.
        unsafe {
            (*p).budget = (256 + 16 * rest).min(1 << 17);
            (*p).gstart = start;
            (*p).limit = ((*p).stack.as_mut_ptr() as *mut u64).add(STACK_ENTRIES * 4);
        }
        p
    }

    /// An anchored match at `start`.
    pub(crate) fn match_at(&self, s: &[u8], start: usize, caps: *mut usize) -> Outcome {
        let mut ctx = MaybeUninit::<Ctx>::uninit();
        let ctx = Self::new_ctx(s.len(), start, &mut ctx);
        match (self.entry)(ctx.cast(), s.as_ptr(), s.len(), start, caps) {
            1 => Outcome::Match(start),
            0 => Outcome::NoMatch,
            _ => Outcome::Bail,
        }
    }

    /// A search of a program that begins with `^`: the tries are at the
    /// starts of the lines from `start` on, which a mask of the newlines
    /// of 64 bytes at a time finds, rather than at every position, where
    /// the first instruction would fail. `table` drops the lines that
    /// what follows the `^` cannot begin at.
    fn search_lines(
        &self,
        table: Option<&[bool; 257]>,
        ctx: *mut Ctx,
        s: &[u8],
        start: usize,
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
        // The newlines before a position at or after `start`, other than
        // the last byte: a newline that ends the subject begins no line.
        let end = len.saturating_sub(1);
        let mut from = start.max(1) - 1;
        while from < end {
            let n = (end - from).min(64);
            let mut mask = newlines(&s[from..from + n]);
            while mask != 0 {
                let at = from + mask.trailing_zeros() as usize + 1;
                mask &= mask - 1;
                if let Some(r) = try_at(at) {
                    return r;
                }
            }
            from += n;
        }
        Outcome::NoMatch
    }

    /// A tiny search, for which the Rust filter avoids a lock and FFI call.
    pub(crate) fn search_small(&self, s: &[u8], start: usize, caps: *mut usize) -> Outcome {
        let mut ctx = MaybeUninit::<Ctx>::uninit();
        let ctx = Self::new_ctx(s.len(), start, &mut ctx);
        let len = s.len();
        let try_at = |i: usize| match (self.entry)(ctx.cast(), s.as_ptr(), len, i, caps) {
            1 => Some(Outcome::Match(i)),
            0 => None,
            _ => Some(Outcome::Bail),
        };
        // The start itself is the caller's, whatever byte it is at.
        let head = |i: usize| !(self.heads_only && i < len && s[i] & 0xc0 == 0x80);
        match &self.filter {
            Filter::Any => {
                for i in start..=len {
                    if (i == start || head(i))
                        && let Some(r) = try_at(i)
                    {
                        return r;
                    }
                }
            }
            Filter::BeginString => {
                if start == 0
                    && let Some(r) = try_at(0)
                {
                    return r;
                }
            }
            Filter::BeginLine(t) => return self.search_lines(t.as_deref(), ctx, s, start, caps),
            Filter::Table(t) => {
                for i in start..=len {
                    let c = if i < len { s[i] as usize } else { 256 };
                    if t[c]
                        && (i == start || head(i))
                        && let Some(r) = try_at(i)
                    {
                        return r;
                    }
                }
            }
        }
        Outcome::NoMatch
    }

    /// A long search first speculates on a few ASCII positions, then asks
    /// naraku's prefilter for the first position that can begin a match,
    /// tries the positions after it with the byte filter over a window,
    /// and past the window lets the prefilter pick the candidates while
    /// they are far apart. The common case of a match near the beginning
    /// needs neither a C call nor the program lock, the prefilter skips a
    /// long run that cannot match in one pass, and the per-candidate cost
    /// of the prefilter (it searches its needle again after each failed
    /// try) is paid only for candidates far from each other. The tries
    /// are bounded by the budget, and by [`PREFILTER_TRIES`] where most
    /// positions are tried. The whole subject, not a
    /// truncated slice, is passed to the entry, so anchors and matches
    /// crossing the probe are intact.
    pub(crate) fn search_hybrid<H>(
        &self,
        program: *const nk_program_t,
        s: &[u8],
        start: usize,
        caps: *mut usize,
        lock: impl Fn() -> H,
        naraku_at: impl Fn(usize) -> Option<bool>,
        costly: &mut bool,
    ) -> Outcome {
        let mut ctx = MaybeUninit::<Ctx>::uninit();
        let ctx = Self::new_ctx(s.len(), start, &mut ctx);
        // SAFETY: new_ctx wrote the budget, and the code keeps it valid.
        let full = unsafe { (*ctx).budget };
        let mut alone = false;
        let r = self.hybrid(program, ctx, s, start, caps, &lock, &naraku_at, &mut alone);
        // What the tries that failed spent against what the search
        // covered: naraku's DFA takes 2 ns a byte or so whatever the
        // pattern, while each position costs this code a try (`\d+\z`
        // in a log, `[a-z]+@` among words: every letter of a word begins
        // a run to its end). The try that matched is left out: `.*foo`
        // runs over a whole line once, and three times faster here.
        // SAFETY: as above.
        let (used, covered) = unsafe {
            let covered = match r {
                Outcome::Match(at) => at - start + 1,
                Outcome::NoMatch => s.len() - start,
                _ => return r,
            };
            ((full - (*ctx).budget) as usize, covered)
        };
        // Where the probe is all there is, naraku is no DFA either
        // (`.*foo` takes it three times as long), and behind a weak
        // prefilter it is slower than any number of tries (`\s+\d` in
        // indented code: 5 ns a byte).
        *costly = !alone
            && !self.weak
            && used > COSTLY_STEPS
            && used.saturating_mul(3) > covered.saturating_mul(2);
        r
    }

    fn hybrid<H>(
        &self,
        program: *const nk_program_t,
        ctx: *mut Ctx,
        s: &[u8],
        start: usize,
        caps: *mut usize,
        lock: &impl Fn() -> H,
        naraku_at: &impl Fn(usize) -> Option<bool>,
        alone: &mut bool,
    ) -> Outcome {
        let (entry, base, len) = (self.entry, s.as_ptr(), s.len());
        let try_at = move |i: usize| entry(ctx.cast(), base, len, i, caps);
        let table = match &self.filter {
            Filter::BeginString => {
                if start != 0 {
                    return Outcome::NoMatch;
                }
                return match try_at(start) {
                    1 => Outcome::Match(start),
                    0 => Outcome::NoMatch,
                    _ => Outcome::Bail,
                };
            }
            // The lines' starts are all the candidates there are, and
            // finding them needs neither the prefilter nor its lock.
            Filter::BeginLine(t) => {
                *alone = true;
                return self.search_lines(t.as_deref(), ctx, s, start, caps);
            }
            Filter::Table(t) => Some(&**t),
            Filter::Any => None,
        };
        // Do not scan an arbitrary dense sequence of candidate positions
        // before the prefilter. Its mandatory needle can rule out all of
        // them in one pass. The probe is limited to 16 ASCII positions,
        // so that where it stops is a character boundary.
        //
        // A prefilter of one literal is cheap and precise, and a try can
        // be long before it fails (`\w+@` runs to the end of a word at
        // each position): the probe gets a few steps only there, enough
        // for a match that begins at once, and the prefilter is asked
        // when they run out. A run is not cut short by the steps, so a
        // program that begins with one is not probed at all.
        let end = s.len().min(start.saturating_add(16));
        let mut from = start;
        let mut seen = 0;
        let mut cut = !self.literals && self.run_first;
        let probe_end = if cut { start } else { end };
        // SAFETY: the context is live and the code is not running.
        let full = unsafe { (*ctx).budget };
        if !self.literals {
            unsafe { (*ctx).budget = PROBE_STEPS };
        }
        let restore = move || {
            if !self.literals {
                // SAFETY: as above.
                unsafe { (*ctx).budget = full - (PROBE_STEPS - (*ctx).budget) };
            }
        };
        while from < probe_end {
            let b = s[from];
            if b >= 0x80 {
                break;
            }
            if table.is_none_or(|t| t[b as usize]) {
                // SAFETY: as above.
                let before = unsafe { (*ctx).budget };
                match try_at(from) {
                    1 => {
                        // The try that matched is not charged: see
                        // search_hybrid.
                        unsafe { (*ctx).budget = before };
                        restore();
                        return Outcome::Match(from);
                    }
                    0 => seen += 1,
                    _ if self.literals => return Outcome::Bail,
                    _ => {
                        cut = true;
                        break;
                    }
                }
            }
            from += 1;
        }
        restore();
        // The positions before `from` are tried; the search goes on from
        // there with the original start, for the prefilter's anchor
        // semantics. Where the byte filter let the probe try more than
        // one position, such positions are close together here, and a
        // prefilter of several literals stops at each of them (`\s+\d`
        // in a text is 10 times slower through it): the byte filter
        // picks the candidates of the first window by itself. A search
        // of one literal is asked all the same: it is cheap, and it may
        // know better than the first byte (`[a-z_]+\(` looks for `(`).
        let dense = table.is_some() && seen >= 2 && self.literals;
        let r = self
            .search_prefiltered_from(program, ctx, s, start, from, dense, caps, lock, naraku_at);
        if !cut || !matches!(r, Outcome::Unsupported) {
            return r;
        }
        // The body's search cannot be driven from here (`.*foo`, which
        // naraku searches by skipping): the probe is all there is, with
        // all the steps this time.
        *alone = true;
        while from < end {
            let b = s[from];
            if b >= 0x80 {
                break;
            }
            if table.is_none_or(|t| t[b as usize]) {
                match try_at(from) {
                    1 => return Outcome::Match(from),
                    0 => {}
                    _ => return Outcome::Bail,
                }
            }
            from += 1;
        }
        Outcome::Unsupported
    }

    /// The prefilter route alone (no probe), used by the differential
    /// tests independently of the speculative probe in search_hybrid.
    #[cfg(test)]
    pub(crate) fn search_prefiltered<H>(
        &self,
        program: *const nk_program_t,
        s: &[u8],
        start: usize,
        caps: *mut usize,
        lock: impl Fn() -> H,
        naraku_at: impl Fn(usize) -> Option<bool>,
    ) -> Outcome {
        let mut ctx = MaybeUninit::<Ctx>::uninit();
        let ctx = Self::new_ctx(s.len(), start, &mut ctx);
        self.search_prefiltered_from(
            program, ctx, s, start, start, false, caps, &lock, &naraku_at,
        )
    }

    /// The search from `from` (a character boundary at or after `start`)
    /// on: the prefilter's first candidate (`from` itself when `dense`,
    /// or when the prefilter is slow among close candidates and one is
    /// near), then in turns the byte filter over a window and the
    /// prefilter's candidates. The lock is held around each use of the
    /// program's body, which can be replaced on the fast-to-full
    /// compilation upgrade.
    fn search_prefiltered_from<H>(
        &self,
        program: *const nk_program_t,
        ctx: *mut Ctx,
        s: &[u8],
        start: usize,
        from: usize,
        dense: bool,
        caps: *mut usize,
        lock: &impl Fn() -> H,
        naraku_at: &impl Fn(usize) -> Option<bool>,
    ) -> Outcome {
        let len = s.len();
        let cand = if dense {
            from
        } else {
            let mut first = 0;
            let _held = lock();
            // SAFETY: the body is stable under the lock; `from` is a
            // character boundary within the subject.
            let result = unsafe {
                let table = match &self.filter {
                    Filter::Table(t) => t.as_ptr().cast::<u8>(),
                    _ => std::ptr::null(),
                };
                naraku_regex_jit_prefilter_first(
                    program,
                    s.as_ptr(),
                    len,
                    start,
                    from,
                    table,
                    &mut first,
                )
            };
            match result {
                PF_FOUND | PF_DENSE => first,
                PF_NONE => return Outcome::NoMatch,
                PF_UNSUPPORTED => return Outcome::Unsupported,
                _ => return Outcome::Bail,
            }
        };
        // No position before `cand` can begin a match. The search goes
        // on in turns: the byte filter over a window, then the prefilter
        // for as long as its candidates are far apart, then the byte
        // filter again from the first close one.
        //
        // In a window, past [`PREFILTER_TRIES`] tries the search goes on
        // only while fewer than one position in three is tried: a failed
        // try is cheap then, and the code is faster than naraku
        // (candidates four bytes apart: 1.4 ns a byte against 2.1), while
        // with most positions tried (`[a-z]+[0-9]` in a text) naraku's
        // DFA is twice as fast.
        let mut cand = cand;
        let table = match &self.filter {
            Filter::Table(t) => Some(&**t),
            _ => None,
        };
        // Behind a weak prefilter the byte filter is the better of the
        // two all along. Otherwise it is a guess that candidates are
        // close here, and it scans slower than the prefilter where they
        // are not: a short window first, which grows where they are.
        let mut window = if self.weak {
            PREFILTER_WINDOW
        } else {
            PREFILTER_WINDOW_FIRST
        };
        let mut tried = 0;
        let mut scanned = 0;
        let mut handed = 0;
        loop {
            let tried_before = tried;
            let mut wend = cand.saturating_add(window).min(len);
            if self.heads_only {
                while wend < len && s[wend] & 0xc0 == 0x80 {
                    wend += 1;
                }
            }
            let last = if wend == len { len + 1 } else { wend };
            // The candidates of 64 bytes at a time as a bit mask, built
            // without a branch: a loop that leaves at each candidate
            // byte mispredicts once per candidate where they are close.
            let scan_end = wend.min(len);
            let mut base = cand;
            loop {
                let n;
                let mut mask: u64;
                if base < scan_end {
                    n = (scan_end - base).min(64);
                    mask = match (table, &self.mask) {
                        (Some(t), Some(m)) => m.of(t, &s[base..base + n]),
                        _ => !0u64 >> (64 - n),
                    };
                } else if base < last {
                    n = 1;
                    mask = table.is_none_or(|t| t[256]) as u64;
                } else {
                    break;
                }
                while mask != 0 {
                    let i = base + mask.trailing_zeros() as usize;
                    mask &= mask - 1;
                    let c = if i < len { s[i] as usize } else { 256 };
                    if i != cand && self.heads_only && c & 0x1c0 == 0x80 {
                        continue;
                    }
                    if tried >= PREFILTER_TRIES && tried * 3 > scanned + (i - cand) {
                        return Outcome::Bail;
                    }
                    tried += 1;
                    // SAFETY: the context is live and the code is not running.
                    let before = unsafe { (*ctx).budget };
                    match (self.entry)(ctx.cast(), s.as_ptr(), len, i, caps) {
                        1 => {
                            unsafe { (*ctx).budget = before };
                            return Outcome::Match(i);
                        }
                        0 => {}
                        _ => {
                            // The code gave this try up (a character >= 0x80
                            // to read, as at each `—` for `\s`). naraku makes
                            // this one try, at 100 ns or so, and the search
                            // goes on: a few of them cost less than the
                            // whole search in naraku.
                            handed += 1;
                            if self.gstart || handed * 64 > scanned + (i - cand) + 256 {
                                return Outcome::Bail;
                            }
                            match naraku_at(i) {
                                Some(true) => return Outcome::Match(i),
                                Some(false) => {}
                                None => return Outcome::Bail,
                            }
                        }
                    }
                }
                base += n;
            }
            if wend == len {
                return Outcome::NoMatch;
            }
            // One byte in 64 or more passed the filter in this window.
            let dense = matches!(self.filter, Filter::Table(_))
                && (tried - tried_before) * 64 >= wend - cand;
            scanned += wend - cand;
            // Past the window the prefilter picks the candidates, which
            // skips a run that cannot match in one pass but costs 20 to
            // 50 ns for each candidate. It hands one that is close to the
            // last try back to the byte filter.
            let mut at = 0;
            // SAFETY: as above.
            let before = unsafe { (*ctx).budget };
            let result = {
                let _held = lock();
                // SAFETY: program's body is stable under the lock; the
                // entry and context have the C ABI, and caps fits all the
                // groups or is null for a predicate (the prefilter only
                // forwards it); `wend` is a character boundary.
                unsafe {
                    naraku_regex_jit_prefilter_search(
                        program,
                        Some(self.entry),
                        ctx.cast(),
                        s.as_ptr(),
                        len,
                        start,
                        wend,
                        PREFILTER_NEAR,
                        dense,
                        caps,
                        &mut at,
                    )
                }
            };
            match result {
                PF_FOUND => {
                    // The few far tries before the match go with it.
                    unsafe { (*ctx).budget = before };
                    return Outcome::Match(at);
                }
                PF_NONE => return Outcome::NoMatch,
                PF_UNSUPPORTED => return Outcome::Unsupported,
                PF_DENSE => {}
                _ => return Outcome::Bail,
            }
            // Where the candidates stayed close (the prefilter tried
            // none), it is asked again only after a longer window; after
            // a run it skipped, a short window sees whether they are
            // close only here.
            window = if at - wend < PREFILTER_NEAR {
                (window * 2).min(PREFILTER_WINDOW_MAX)
            } else {
                PREFILTER_WINDOW_MIN
            };
            cand = at;
        }
    }
}

/// The process's code area.
struct Area {
    jit: JitMemory,
    bytes: usize,
}

// SAFETY: the area is only touched under `AREA`'s lock; the code in it is
// position-independent of any thread.
unsafe impl Send for Area {}

static AREA: Mutex<Option<Area>> = Mutex::new(None);

/// The program's current body as the JIT sees it.
struct View {
    prog: *const nk_program_t,
    insns: Vec<naraku_regex_jit_insn>,
    groups: usize,
}

impl View {
    fn set(&self, set: u32) -> [u8; 128] {
        let mut out = [0u8; 128];
        // SAFETY: the program is live and `set` is one of its sets.
        unsafe { naraku_regex_jit_set(self.prog, set, out.as_mut_ptr()) };
        out
    }

    /// Whether the set has a character >= 0x80. Without one, a byte >=
    /// 0x80 is not in the set whatever character it is part of (the
    /// encodings compiled here give such a byte to no ASCII character),
    /// and the code need not read that character.
    fn set_high(&self, set: u32) -> bool {
        // SAFETY: the program is live and `set` is one of its sets.
        unsafe { naraku_regex_jit_set_high(self.prog, set) }
    }

    fn peek(&self, str: u32) -> [u8; 257] {
        let mut out = [0u8; 257];
        // SAFETY: the program is live and `str` is one of its peek tables.
        unsafe { naraku_regex_jit_peek(self.prog, str, out.as_mut_ptr()) };
        out
    }

    /// For each code of folded string `str` (a `STR_FOLD`), the bytes <
    /// 0x80 that case folding `fold` turns into it: a character < 0x80
    /// folds to one code, so only one of these reads that code. A
    /// character >= 0x80 may fold to it too, or to several of the codes
    /// (`K` U+212A to `k`, `ß` to `ss`): the code leaves those to naraku.
    fn fold_str(&self, str: u32, fold: u32) -> Vec<Vec<u8>> {
        let mut ascii = [0u32; 128];
        let mut len = 0usize;
        // SAFETY: the program is live, `str` and `fold` are its own, and
        // the codes live as long as the body, which outlives the compile.
        let codes = unsafe {
            naraku_regex_jit_fold_ascii(self.prog, fold, ascii.as_mut_ptr());
            let p = naraku_regex_jit_fold_str(self.prog, str, &mut len);
            std::slice::from_raw_parts(p, len)
        };
        codes
            .iter()
            .map(|&code| (0..128u8).filter(|&b| ascii[b as usize] == code).collect())
            .collect()
    }

    fn str(&self, str: u32) -> &[u8] {
        let mut len = 0usize;
        // SAFETY: the program is live and `str` is one of its strings; the
        // bytes live as long as the body, which outlives the compile.
        unsafe {
            let p = naraku_regex_jit_str(self.prog, str, &mut len);
            std::slice::from_raw_parts(p, len)
        }
    }
}

/// Compiles the program's current body. `allow_fast`: compile the fast
/// compile too (naraku upgrades a program to its full compile, with the
/// peek tables the code is best at, after a while). The caller holds the
/// matcher's lock. On failure, a short reason.
pub(crate) fn compile(
    prog: *const nk_program_t,
    allow_fast: bool,
    verify: bool,
) -> Result<Code, &'static str> {
    let mut info = naraku_regex_jit_info::default();
    // SAFETY: the program is live; `cap` 0 writes no instructions.
    let why = unsafe { naraku_regex_jit_view(prog, &mut info, std::ptr::null_mut(), 0) };
    if !why.is_null() {
        // SAFETY: the reasons are static C strings.
        return Err(unsafe { reason(why) });
    }
    if info.fast_compile && !allow_fast {
        return Err("fast");
    }
    if info.num_captures + 1 > MAX_GROUPS {
        return Err("groups");
    }
    if info.num_insns == 0 || info.num_insns > MAX_INSNS {
        return Err("size");
    }
    let mut insns = vec![naraku_regex_jit_insn::default(); info.num_insns];
    // SAFETY: `insns` has room for every instruction.
    let why = unsafe { naraku_regex_jit_view(prog, &mut info, insns.as_mut_ptr(), insns.len()) };
    if !why.is_null() {
        // SAFETY: as above.
        return Err(unsafe { reason(why) });
    }
    let view = View {
        prog,
        insns,
        groups: info.num_captures,
    };
    let filter = filter(&view);
    // A search tries only the heads of characters after its start (a byte
    // 0x80..0xBF continues a UTF-8 one).
    let heads_only = !info.single_byte;
    let gstart = view
        .insns
        .iter()
        .any(|insn| insn.op == NARAKU_JIT_END_PREVIOUS_MATCH);
    // SAFETY: the program is live, and the caller holds its lock.
    let literals = unsafe { naraku_regex_jit_prefilter_literals(prog) };
    let run_first = view
        .insns
        .iter()
        .filter(|insn| !matches!(insn.op, NARAKU_JIT_NOP | NARAKU_JIT_CAPTURE_BEGIN))
        .take(3)
        .any(|insn| insn.op == NARAKU_JIT_LOOP_SET);
    // SAFETY: as above.
    let weak = unsafe { naraku_regex_jit_prefilter_weak(prog) };
    let mut area = AREA.lock().unwrap_or_else(|e| e.into_inner());
    let area = area.get_or_insert_with(|| Area {
        jit: JitMemory::new(),
        bytes: 0,
    });
    if area.bytes >= MAX_CODE_BYTES {
        return Err("full");
    }
    let before = area.jit.get_current();
    let entry = Gen::new(&mut area.jit, &view).emit();
    let predicate = predicate::emit(&mut area.jit, entry.clone(), &filter);
    area.jit.finalize();
    area.bytes += area.jit.get_current().saturating_sub(before);
    let addr = area.jit.get_label_address(&entry);
    // SAFETY: `entry` is the prologue just finalized, of this signature.
    let entry = unsafe { std::mem::transmute::<*mut u8, Entry>(addr.as_ptr()) };
    let addr = area.jit.get_label_address(&predicate);
    // SAFETY: the wrapper emitted above implements this SysV signature.
    let predicate = unsafe { std::mem::transmute::<*mut u8, predicate::Predicate>(addr.as_ptr()) };
    let mask = match &filter {
        Filter::Table(t) => Some(mask::Mask::new(t)),
        _ => None,
    };
    Ok(Code {
        entry,
        predicate,
        filter,
        mask,
        heads_only,
        gstart,
        literals,
        weak,
        run_first,
        verify,
    })
}

/// # Safety
/// `why` is a NUL-terminated static string.
unsafe fn reason(why: *const std::ffi::c_char) -> &'static str {
    // SAFETY: the caller's.
    unsafe { std::ffi::CStr::from_ptr(why) }
        .to_str()
        .unwrap_or("?")
}

fn filter(view: &View) -> Filter {
    filter_from(view, 0)
}

fn filter_from(view: &View, from: usize) -> Filter {
    for (i, insn) in view.insns.iter().enumerate().skip(from) {
        let table = |f: &dyn Fn(usize) -> bool| {
            let mut t = Box::new([false; 257]);
            for (c, e) in t.iter_mut().enumerate() {
                *e = f(c);
            }
            Filter::Table(t)
        };
        return match insn.op {
            NARAKU_JIT_NOP | NARAKU_JIT_CAPTURE_BEGIN => continue,
            NARAKU_JIT_BEGIN_STRING => Filter::BeginString,
            NARAKU_JIT_BEGIN_LINE => match filter_from(view, i + 1) {
                Filter::Table(t) => Filter::BeginLine(Some(t)),
                _ => Filter::BeginLine(None),
            },
            NARAKU_JIT_STR => {
                let b = view.str(insn.a)[0] as usize;
                table(&|c| c == b)
            }
            NARAKU_JIT_STR_FOLD => {
                // Any character >= 0x80 may fold to the first code.
                let first = view.fold_str(insn.a, insn.b).swap_remove(0);
                table(&|c| (128..256).contains(&c) || c < 128 && first.contains(&(c as u8)))
            }
            NARAKU_JIT_SET => {
                let high = view.set_high(insn.a);
                let set = view.set(insn.a);
                table(&|c| high && c >= 128 && c < 256 || c < 128 && set[c] != 0)
            }
            NARAKU_JIT_LOOP_SET => {
                // As the run's own table: a byte the set cannot take
                // begins a match only where the run may stop before it.
                let high = view.set_high(insn.a);
                let set = view.set(insn.a);
                let peek = view.peek(insn.b);
                table(&|c| {
                    let take = if c < 128 {
                        set[c] != 0
                    } else {
                        high && c < 256
                    };
                    peek[c] & 2 != 0 || peek[c] & 1 != 0 && take
                })
            }
            NARAKU_JIT_SPLIT_PEEK | NARAKU_JIT_LOOP_PEEK => {
                let peek = view.peek(insn.b);
                table(&|c| peek[c] & 3 != 0)
            }
            NARAKU_JIT_PEEK => {
                let peek = view.peek(insn.a);
                table(&|c| peek[c] & 1 != 0)
            }
            _ => Filter::Any,
        };
    }
    Filter::Any
}

/// The emitter of one program.
struct Gen<'a> {
    jit: &'a mut JitMemory,
    view: &'a View,
    /// The start of each instruction, and one past the last.
    labels: Vec<DestLabel>,
    /// Where a choice for each `SPLIT_PEEK` is pushed before going on, for
    /// the dispatch tables of the others.
    pushes: Vec<DestLabel>,
    fail: DestLabel,
    /// A failure that costs no step (after an undo).
    fail_free: DestLabel,
    bail: DestLabel,
    no_match: DestLabel,
    /// The undo stubs of each group: the `CAPTURE_BEGIN` one (both ends
    /// and the start) and the `CAPTURE_END` one (both ends).
    undo_begin: Vec<Option<DestLabel>>,
    undo_end: Vec<Option<DestLabel>>,
    /// The tables to emit after the code.
    tables: Vec<(DestLabel, Vec<u8>)>,
    /// The resume stubs of the `LOOP_SET`s: (stub, table, instruction).
    runs: Vec<(DestLabel, DestLabel, usize)>,
    /// The peek table of each `SPLIT_PEEK`, read once.
    split_peeks: Vec<Option<Box<[u8; 257]>>>,
}

impl<'a> Gen<'a> {
    fn new(jit: &'a mut JitMemory, view: &'a View) -> Self {
        let n = view.insns.len();
        let labels = (0..=n).map(|_| jit.label()).collect();
        let pushes = (0..n).map(|_| jit.label()).collect();
        let groups = view.groups + 1;
        Self {
            fail: jit.label(),
            fail_free: jit.label(),
            bail: jit.label(),
            no_match: jit.label(),
            jit,
            view,
            labels,
            pushes,
            undo_begin: vec![None; groups],
            undo_end: vec![None; groups],
            tables: vec![],
            runs: vec![],
            split_peeks: view
                .insns
                .iter()
                .map(|x| (x.op == NARAKU_JIT_SPLIT_PEEK).then(|| Box::new(view.peek(x.b))))
                .collect(),
        }
    }

    fn table(&mut self, bytes: Vec<u8>) -> DestLabel {
        let label = self.jit.label();
        self.tables.push((label.clone(), bytes));
        label
    }

    /// A table of 256 bytes for a set read as a character: 1 in the set,
    /// 0 not, 2 a byte >= 0x80 of a set that has such characters (bail).
    fn char_table(&mut self, set: u32) -> DestLabel {
        let high = if self.view.set_high(set) { 2 } else { 0 };
        let set = self.view.set(set);
        let bytes = (0..256)
            .map(|c| if c >= 128 { high } else { set[c] })
            .collect();
        self.table(bytes)
    }

    fn peek_table(&mut self, str: u32) -> DestLabel {
        let peek = self.view.peek(str);
        self.table(peek.to_vec())
    }

    fn emit(mut self) -> DestLabel {
        let entry = self.jit.label();
        let (fail, fail_free, bail, no_match) = (
            self.fail.clone(),
            self.fail_free.clone(),
            self.bail.clone(),
            self.no_match.clone(),
        );
        self.jit.bind_label(entry.clone());
        monoasm! { &mut self.jit,
            movq r11, r8;
            movq r8, rsi;
            movq r9, rdx;
            movq rdx, rcx;
            movq [rdi + (START)], rdx;
            lea  r10, [rdi + (STACK)];
        }
        if self.view.groups != 0 {
            let first = self.labels[0].clone();
            monoasm! { &mut self.jit,
                testq r11, r11;
                je    first;
            }
        }
        for g in 1..=self.view.groups {
            let at = (16 * g) as i32;
            monoasm! { &mut self.jit,
                movq [r11 + (at)], (-1);
                movq [r11 + (at + 8)], (-1);
            }
        }
        for i in 0..self.view.insns.len() {
            let l = self.labels[i].clone();
            self.jit.bind_label(l);
            self.insn(i);
        }
        // Off the end (a body ends with MATCH or a jump; this is a guard).
        let end = self.labels[self.view.insns.len()].clone();
        monoasm! { &mut self.jit,
        end:
            jmp fail;
        }
        self.stubs();
        monoasm! { &mut self.jit,
        fail:
            subq [rdi + (BUDGET)], 1;
            js   bail;
        fail_free:
            lea  rax, [rdi + (STACK)];
            cmpq r10, rax;
            je   no_match;
            subq r10, 32;
            movq rdx, [r10 + 8];
            movq rcx, [r10 + 16];
            movq rax, [r10 + 24];
            jmp  [r10];
        no_match:
            xorq rax, rax;
            ret;
        bail:
            movq rax, (-1);
            ret;
        }
        for (label, bytes) in std::mem::take(&mut self.tables) {
            self.jit.bind_label(label);
            self.jit.emit(&bytes);
        }
        entry
    }

    /// `rcx` = the byte at the position, or 256 at the end.
    fn load_peek_index(&mut self) {
        let skip = self.jit.label();
        monoasm! { &mut self.jit,
            movq rcx, (256);
            cmpq rdx, r9;
            jae  skip;
            movzxb rcx, [r8 + rdx];
        skip:
        }
    }

    /// One step of the budget, for a backward jump.
    fn tick(&mut self) {
        let bail = self.bail.clone();
        monoasm! { &mut self.jit,
            subq [rdi + (BUDGET)], 1;
            js   bail;
        }
    }

    /// Pushes a choice to resume at instruction `target`; uses `rax`.
    fn push_choice(&mut self, target: usize) {
        let bail = self.bail.clone();
        let l = self.labels[target].clone();
        monoasm! { &mut self.jit,
            cmpq r10, [rdi + (LIMIT)];
            jae  bail;
            lea  rax, [rip + l];
            movq [r10], rax;
            movq [r10 + 8], rdx;
            addq r10, 32;
        }
    }

    /// Jumps to instruction `target` (from `i`), ticking when backward.
    fn goto(&mut self, i: usize, target: usize) {
        if target <= i {
            self.tick();
        }
        if target != i + 1 {
            let l = self.labels[target].clone();
            monoasm! { &mut self.jit,
                jmp l;
            }
        }
    }

    fn insn(&mut self, i: usize) {
        let insn = self.view.insns[i];
        let fail = self.fail.clone();
        let bail = self.bail.clone();
        let next = self.labels[i + 1].clone();
        match insn.op {
            NARAKU_JIT_MATCH => {
                let matched = self.jit.label();
                monoasm! { &mut self.jit,
                    testq r11, r11;
                    je    matched;
                    movq rax, [rdi + (START)];
                    movq [r11], rax;
                    movq [r11 + 8], rdx;
                matched:
                    movq rax, 1;
                    ret;
                }
            }
            NARAKU_JIT_FAIL => {
                monoasm! { &mut self.jit,
                    jmp fail;
                }
            }
            NARAKU_JIT_JUMP => self.goto(i, insn.a as usize),
            NARAKU_JIT_PUSH => self.push_choice(insn.a as usize),
            NARAKU_JIT_NOP => {}
            NARAKU_JIT_LOOP_SET => self.loop_set(i, insn.a, insn.b),
            NARAKU_JIT_SPLIT_PEEK => self.split_peek(i),
            NARAKU_JIT_LOOP_PEEK => {
                // ways: 3 = both (the exit pushed), 2 = exit, 1 = body, 0 = fail.
                let peek = self.peek_table(insn.b);
                let body = self.jit.label();
                self.load_peek_index();
                monoasm! { &mut self.jit,
                    lea  rsi, [rip + peek];
                    movzxb rcx, [rsi + rcx];
                    cmpq rcx, 2;
                    je   next;
                    testq rcx, rcx;
                    jz   fail;
                    cmpq rcx, 3;
                    jne  body;
                }
                self.push_choice(i + 1);
                self.jit.bind_label(body);
                self.tick();
                let target = self.labels[insn.a as usize].clone();
                monoasm! { &mut self.jit,
                    jmp target;
                }
            }
            NARAKU_JIT_STR => self.str(insn.a),
            NARAKU_JIT_STR_FOLD => self.str_fold(insn.a, insn.b),
            NARAKU_JIT_SET => {
                let table = self.char_table(insn.a);
                monoasm! { &mut self.jit,
                    cmpq rdx, r9;
                    jae  fail;
                    movzxb rcx, [r8 + rdx];
                    lea  rsi, [rip + table];
                    movzxb rcx, [rsi + rcx];
                    testq rcx, rcx;
                    jz   fail;
                    cmpq rcx, 2;
                    je   bail;
                    addq rdx, 1;
                }
            }
            NARAKU_JIT_ANY | NARAKU_JIT_ANY_BUT_NEWLINE => {
                monoasm! { &mut self.jit,
                    cmpq rdx, r9;
                    jae  fail;
                    movzxb rcx, [r8 + rdx];
                }
                if insn.op == NARAKU_JIT_ANY_BUT_NEWLINE {
                    monoasm! { &mut self.jit,
                        cmpq rcx, 10;
                        je   fail;
                    }
                }
                monoasm! { &mut self.jit,
                    cmpq rcx, 0x80;
                    jae  bail;
                    addq rdx, 1;
                }
            }
            NARAKU_JIT_BEGIN_LINE => {
                // A newline that ends the string begins no line.
                monoasm! { &mut self.jit,
                    testq rdx, rdx;
                    jz   next;
                    cmpq rdx, r9;
                    je   fail;
                    cmpb [r8 + rdx - 1], 10;
                    jne  fail;
                }
            }
            NARAKU_JIT_END_LINE => {
                monoasm! { &mut self.jit,
                    cmpq rdx, r9;
                    je   next;
                    cmpb [r8 + rdx], 10;
                    jne  fail;
                }
            }
            NARAKU_JIT_BEGIN_STRING => {
                monoasm! { &mut self.jit,
                    testq rdx, rdx;
                    jnz  fail;
                }
            }
            NARAKU_JIT_END_STRING => {
                monoasm! { &mut self.jit,
                    cmpq rdx, r9;
                    jne  fail;
                }
            }
            NARAKU_JIT_END_STRING_LOOSE => {
                monoasm! { &mut self.jit,
                    cmpq rdx, r9;
                    je   next;
                    lea  rax, [rdx + 1];
                    cmpq rax, r9;
                    jne  fail;
                    cmpb [r8 + rdx], 10;
                    jne  fail;
                }
            }
            NARAKU_JIT_END_PREVIOUS_MATCH => {
                monoasm! { &mut self.jit,
                    cmpq rdx, [rdi + (GSTART)];
                    jne  fail;
                }
            }
            NARAKU_JIT_PEEK => {
                let peek = self.peek_table(insn.a);
                self.load_peek_index();
                monoasm! { &mut self.jit,
                    lea  rsi, [rip + peek];
                    testb [rsi + rcx], 1;
                    jz   fail;
                }
            }
            NARAKU_JIT_WORD_BOUNDARY | NARAKU_JIT_NOT_WORD_BOUNDARY => {
                let table = self.char_table(insn.a);
                let (before, after) = (self.jit.label(), self.jit.label());
                monoasm! { &mut self.jit,
                    lea  rsi, [rip + table];
                    xorq rax, rax;
                    testq rdx, rdx;
                    jz   before;
                    movzxb rcx, [r8 + rdx - 1];
                    movzxb rax, [rsi + rcx];
                before:
                    xorq rcx, rcx;
                    cmpq rdx, r9;
                    jae  after;
                    movzxb rcx, [r8 + rdx];
                    movzxb rcx, [rsi + rcx];
                after:
                    movq rsi, rax;
                    orq  rsi, rcx;
                    testq rsi, 2;
                    jnz  bail;
                    cmpq rax, rcx;
                }
                if insn.op == NARAKU_JIT_WORD_BOUNDARY {
                    monoasm! { &mut self.jit,
                        je  fail;
                    }
                } else {
                    monoasm! { &mut self.jit,
                        jne fail;
                    }
                }
            }
            NARAKU_JIT_CAPTURE_BEGIN => {
                monoasm! { &mut self.jit,
                    testq r11, r11;
                    je    next;
                }
                let g = insn.a as usize;
                let undo = self.undo_begin[g]
                    .get_or_insert_with(|| self.jit.label())
                    .clone();
                let at = (16 * g) as i32;
                let st = STARTS + (8 * g) as i32;
                let skip = self.jit.label();
                // No undo when nothing can be resumed: a failure then ends
                // the try, and the next try starts the groups afresh.
                monoasm! { &mut self.jit,
                    lea  rax, [rdi + (STACK)];
                    cmpq r10, rax;
                    je   skip;
                    cmpq r10, [rdi + (LIMIT)];
                    jae  bail;
                    movq rax, [r11 + (at)];
                    movq [r10 + 8], rax;
                    movq rax, [r11 + (at + 8)];
                    movq [r10 + 16], rax;
                    movq rax, [rdi + (st)];
                    movq [r10 + 24], rax;
                    lea  rax, [rip + undo];
                    movq [r10], rax;
                    addq r10, 32;
                skip:
                    movq [r11 + (at)], (-1);
                    movq [r11 + (at + 8)], (-1);
                    movq [rdi + (st)], rdx;
                }
            }
            NARAKU_JIT_CAPTURE_END => {
                monoasm! { &mut self.jit,
                    testq r11, r11;
                    je    next;
                }
                let g = insn.a as usize;
                let undo = self.undo_end[g]
                    .get_or_insert_with(|| self.jit.label())
                    .clone();
                let at = (16 * g) as i32;
                let st = STARTS + (8 * g) as i32;
                let skip = self.jit.label();
                monoasm! { &mut self.jit,
                    lea  rax, [rdi + (STACK)];
                    cmpq r10, rax;
                    je   skip;
                    cmpq r10, [rdi + (LIMIT)];
                    jae  bail;
                    movq rax, [r11 + (at)];
                    movq [r10 + 8], rax;
                    movq rax, [r11 + (at + 8)];
                    movq [r10 + 16], rax;
                    lea  rax, [rip + undo];
                    movq [r10], rax;
                    addq r10, 32;
                skip:
                    movq rax, [rdi + (st)];
                    movq [r11 + (at)], rax;
                    movq [r11 + (at + 8)], rdx;
                }
            }
            _ => unreachable!("op {} outside the view", insn.op),
        }
    }

    /// A literal: compared eight bytes at a time, then byte by byte.
    /// `STR_FOLD`: the VM reads characters and compares their case
    /// foldings with the codes, one code for a character < 0x80. Here
    /// each code is a byte < 0x80 of the few that fold to it; a byte >=
    /// 0x80 where a code is due bails, since its character may fold to
    /// this code or to several (see [`View::fold_str`]).
    fn str_fold(&mut self, str: u32, fold: u32) {
        let codes = self.view.fold_str(str, fold);
        let (fail, bail) = (self.fail.clone(), self.bail.clone());
        let n = codes.len() as i32;
        let (short, short_loop, mismatch, done) = (
            self.jit.label(),
            self.jit.label(),
            self.jit.label(),
            self.jit.label(),
        );
        monoasm! { &mut self.jit,
            movq rax, r9;
            subq rax, rdx;
            cmpq rax, (n);
            jb   short;
            lea  rsi, [r8 + rdx];
        }
        for (k, bytes) in codes.iter().enumerate() {
            let at = k as i32;
            monoasm! { &mut self.jit,
                movzxb rcx, [rsi + (at)];
            }
            match bytes[..] {
                // No byte < 0x80 folds to this code.
                [] => {
                    monoasm! { &mut self.jit,
                        jmp  mismatch;
                    }
                    break;
                }
                [b] => {
                    monoasm! { &mut self.jit,
                        cmpq rcx, (b as i32);
                        jne  mismatch;
                    }
                }
                // A letter in its two cases: one comparison. The byte
                // is < 0x80 where it is equal, 0x20 being all that is set.
                [upper, lower] if upper | 0x20 == lower && upper != lower => {
                    monoasm! { &mut self.jit,
                        movq rax, rcx;
                        orq  rax, 0x20;
                        cmpq rax, (lower as i32);
                        jne  mismatch;
                    }
                }
                _ => {
                    let next = self.jit.label();
                    for &b in bytes {
                        monoasm! { &mut self.jit,
                            cmpq rcx, (b as i32);
                            je   next;
                        }
                    }
                    monoasm! { &mut self.jit,
                        jmp  mismatch;
                    next:
                    }
                }
            }
        }
        monoasm! { &mut self.jit,
            addq rdx, (n);
            jmp  done;
        // The byte in `rcx` is not one of a code's.
        mismatch:
            cmpq rcx, 0x80;
            jae  bail;
            jmp  fail;
        // Fewer bytes than codes are left: no match if they are all <
        // 0x80, one code each; a character >= 0x80 may fold to several.
        short:
            movq rcx, rdx;
        short_loop:
            cmpq rcx, r9;
            jae  fail;
            cmpb [r8 + rcx], 0;
            js   bail;
            addq rcx, 1;
            jmp  short_loop;
        done:
        }
    }

    fn str(&mut self, str: u32) {
        let bytes = self.view.str(str).to_vec();
        let fail = self.fail.clone();
        let n = bytes.len() as i32;
        monoasm! { &mut self.jit,
            movq rax, r9;
            subq rax, rdx;
            cmpq rax, (n);
            jb   fail;
            lea  rsi, [r8 + rdx];
        }
        let mut k = 0usize;
        while k + 8 <= bytes.len() {
            let word = u64::from_le_bytes(bytes[k..k + 8].try_into().unwrap());
            let at = k as i32;
            monoasm! { &mut self.jit,
                movq rax, [rsi + (at)];
                movq rcx, (word as i64);
                cmpq rax, rcx;
                jne  fail;
            }
            k += 8;
        }
        while k < bytes.len() {
            let (at, b) = (k as i32, bytes[k] as i8 as i32);
            monoasm! { &mut self.jit,
                cmpb [rsi + (at)], (b);
                jne  fail;
            }
            k += 1;
        }
        monoasm! { &mut self.jit,
            addq rdx, (n);
        }
    }

    /// A greedy run over a set (see the module comment for its exits).
    ///
    /// The table has one byte for each byte and one for the end: bit 0 to
    /// take the character and go on, bit 1 when the run may stop before it
    /// (an exit), bit 3 to bail (a character >= 0x80 the VM would read,
    /// for a set that has such characters).
    fn loop_set(&mut self, i: usize, set: u32, peek: u32) {
        let high = self.view.set_high(set);
        let set = self.view.set(set);
        let peek = self.view.peek(peek);
        let mut bytes = vec![0u8; 257];
        for c in 0..256 {
            let ways = peek[c] & 3;
            bytes[c] = if c < 128 {
                (ways & 2) | u8::from(ways & 1 != 0 && set[c] != 0)
            } else if ways & 1 != 0 && high {
                8
            } else {
                ways & 2
            };
        }
        bytes[256] = peek[256] & 2;
        let table = self.table(bytes);
        let stub = self.jit.label();
        self.runs.push((stub.clone(), table.clone(), i));
        let (fail, bail) = (self.fail.clone(), self.bail.clone());
        let (top, at_end, stop, no_exit, last, no_push) = (
            self.jit.label(),
            self.jit.label(),
            self.jit.label(),
            self.jit.label(),
            self.jit.label(),
            self.jit.label(),
        );
        monoasm! { &mut self.jit,
            movq [rdi + (RUN_START)], rdx;
            movq rax, (-1);
            lea  rsi, [rip + table];
        top:
            cmpq rdx, r9;
            jae  at_end;
            movzxb rcx, [r8 + rdx];
            movzxb rcx, [rsi + rcx];
            testq rcx, 1;
            jz   stop;
            testq rcx, 2;
            jz   no_exit;
            cmpq rax, (-1);
            jne  last;
            movq rax, rdx;
        last:
            movq [rdi + (RUN_LAST)], rdx;
        no_exit:
            addq rdx, 1;
            jmp  top;
        at_end:
            movzxb rcx, [rsi + 256];
        stop:
            testq rcx, 8;
            jnz  bail;
            movq rsi, rdx;
            subq rsi, [rdi + (RUN_START)];
            subq [rdi + (BUDGET)], rsi;
            js   bail;
            cmpq rax, (-1);
            je   no_push;
            cmpq r10, [rdi + (LIMIT)];
            jae  bail;
            movq rsi, [rdi + (RUN_LAST)];
            movq [r10 + 8], rax;
            movq [r10 + 16], rsi;
            lea  rax, [rip + stub];
            movq [r10], rax;
            addq r10, 32;
        no_push:
            testq rcx, 2;
            jz   fail;
        }
    }

    /// The ways of the peek table at the position: 3 = both (the target
    /// pushed), 1 = on, 2 = the target, 0 = fail. A chain of them, as an
    /// alternation of literals compiles to, is one table lookup and an
    /// indirect jump: for each byte, the first of the chain that does not
    /// just pass it on to the next.
    fn split_peek(&mut self, i: usize) {
        let insn = self.view.insns[i];
        let target = insn.a as usize;
        let fail = self.fail.clone();
        let next = self.labels[i + 1].clone();
        let push = self.pushes[i].clone();
        // For each byte, where it goes: the instruction reached after the
        // passes, and its ways there (None: not a SPLIT_PEEK).
        let mut dests = Vec::with_capacity(257);
        let mut chained = false;
        let mut backward = false;
        for c in 0..257 {
            let mut cur = i;
            let mut ways: Option<u8>;
            let mut hops = 0;
            loop {
                let x = self.view.insns[cur];
                if x.op != NARAKU_JIT_SPLIT_PEEK || hops > self.view.insns.len() {
                    ways = None;
                    break;
                }
                let w = self.split_peeks[cur].as_ref().unwrap()[c] & 3;
                ways = Some(w);
                if w != 2 {
                    break;
                }
                if x.a as usize <= cur {
                    backward = true;
                }
                cur = x.a as usize;
                hops += 1;
            }
            if cur != i && cur != target {
                chained = true;
            }
            dests.push((cur, ways));
        }
        if chained && !backward {
            // dest -> slot of the jump table.
            let mut slots: Vec<DestLabel> = vec![];
            let mut keys: Vec<(usize, Option<u8>)> = vec![];
            let mut class = vec![0u8; 257];
            for (c, &(cur, ways)) in dests.iter().enumerate() {
                let key = (cur, ways);
                let k = match keys.iter().position(|k| *k == key) {
                    Some(k) => k,
                    None => {
                        keys.push(key);
                        slots.push(match ways {
                            None => self.labels[cur].clone(),
                            Some(0) => self.fail.clone(),
                            Some(1) => self.labels[cur + 1].clone(),
                            Some(_) => self.pushes[cur].clone(),
                        });
                        keys.len() - 1
                    }
                };
                class[c] = k as u8;
            }
            let class = self.table(class);
            // A run of absolute addresses in the constant pool, the first
            // label its start (monoasm lays out consecutive constants in
            // order, 8-byte aligned).
            let jumps = slots
                .into_iter()
                .map(|l| self.jit.abs_address(l))
                .collect::<Vec<_>>();
            let jumps = jumps[0].clone();
            self.load_peek_index();
            monoasm! { &mut self.jit,
                lea  rsi, [rip + class];
                movzxb rcx, [rsi + rcx];
                lea  rsi, [rip + jumps];
                jmp  [rsi + rcx * 8];
            }
        } else {
            let peek = self.table(self.split_peeks[i].as_ref().unwrap().to_vec());
            let other = self.jit.label();
            self.load_peek_index();
            monoasm! { &mut self.jit,
                lea  rsi, [rip + peek];
                movzxb rcx, [rsi + rcx];
                cmpq rcx, 1;
                je   next;
                cmpq rcx, 3;
                jne  other;
            }
            self.jit.bind_label(push.clone());
            self.push_choice(target);
            monoasm! { &mut self.jit,
                jmp  next;
            other:
                testq rcx, rcx;
                jz   fail;
            }
            self.goto(i, target);
            return;
        }
        self.jit.bind_label(push);
        self.push_choice(target);
        monoasm! { &mut self.jit,
            jmp  next;
        }
    }

    /// The undo stubs of the groups and the resume stubs of the runs.
    fn stubs(&mut self) {
        let fail_free = self.fail_free.clone();
        for g in 0..self.undo_begin.len() {
            let at = (16 * g) as i32;
            let st = STARTS + (8 * g) as i32;
            if let Some(undo) = self.undo_begin[g].clone() {
                monoasm! { &mut self.jit,
                undo:
                    movq [r11 + (at)], rdx;
                    movq [r11 + (at + 8)], rcx;
                    movq [rdi + (st)], rax;
                    jmp  fail_free;
                }
            }
            if let Some(undo) = self.undo_end[g].clone() {
                monoasm! { &mut self.jit,
                undo:
                    movq [r11 + (at)], rdx;
                    movq [r11 + (at + 8)], rcx;
                    jmp  fail_free;
                }
            }
        }
        // A run's entry: rdx = its first exit, rcx = its last. Resume at
        // the last; push the exits before it again if there are any.
        for (stub, table, i) in std::mem::take(&mut self.runs) {
            let (single, find) = (self.jit.label(), self.jit.label());
            let next = self.labels[i + 1].clone();
            let stub2 = stub.clone();
            monoasm! { &mut self.jit,
            stub:
                movq [rdi + (RUN_START)], rcx;
                cmpq rcx, rdx;
                je   single;
                movq rax, rcx;
                lea  rsi, [rip + table];
            find:
                subq rax, 1;
                movzxb rcx, [r8 + rax];
                movzxb rcx, [rsi + rcx];
                testq rcx, 2;
                jz   find;
                movq [r10 + 8], rdx;
                movq [r10 + 16], rax;
                lea  rcx, [rip + stub2];
                movq [r10], rcx;
                addq r10, 32;
            single:
                movq rdx, [rdi + (RUN_START)];
                jmp  next;
            }
        }
    }
}
