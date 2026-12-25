//! monoruby's regular expression engine: [naraku], a Ruby regexp engine
//! written by Hiroya Fujinami, pinned to one commit as the git submodule
//! `naraku/` (see `build.rs`).
//!
//! The Rust API is the one the `onigmo-regex` crate gave monoruby when
//! Onigmo was the engine (`Regex`, `Region`, `Captures`, `OnigmoEncoding`,
//! `OnigmoError`, `set_timeout`, …), so the interpreter's call sites did
//! not have to change shape. Underneath, every match goes through naraku's
//! *native* API (`naraku/engine.h`) rather than its Onigmo-compatible one:
//! that layer is built for C extensions that match one regex from several
//! threads at once, so it fully compiles every pattern up front and makes a
//! new match state for each call, which costs about five times the
//! matching itself on a short subject. Here a [`Regex`] keeps one match
//! state for its program, used under a lock (see [`Matcher`]), and the
//! program is compiled in naraku's tiers (fast first, upgraded when a
//! subject is long or a match runs long).
//!
//! The Onigmo-compatible C API (`naraku_onigmo.h`) is linked too, and its
//! items (`regex_t`, `onig_new`, `onig_search`, `OnigRegion`, …) are
//! re-exported for the C extension layer (`monoruby/src/ext.rs`), whose
//! `rb_reg_prepare_re` hands extensions a `regex_t`.
//!
//! Messages: naraku's own error and warning texts differ from Onigmo's,
//! which CRuby (and so ruby/spec and monoruby's tests) shows. The
//! [`messages`] module translates them to Onigmo's wording where Onigmo has
//! a counterpart. Where naraku fixes a documented Onigmo bug (its
//! `docs/en/spec/onigmo_bugs/`), the behaviour is naraku's.
//!
//! [naraku]: https://github.com/makenowjust/naraku

#![allow(non_upper_case_globals)]
#![allow(non_camel_case_types)]
#![allow(non_snake_case)]
#![allow(dead_code)]
#![allow(clippy::all)]

include!(concat!(env!("OUT_DIR"), "/bindings.rs"));

mod byteclass;
mod captures;
mod error;
#[cfg(target_arch = "x86_64")]
mod jit;
mod matcher;
pub mod messages;
mod region;
mod timeout;

pub use byteclass::ByteRun;
pub use captures::{Captures, CapturesBytes, Match, SubCaptures};
pub use error::OnigmoError;
pub use region::Region;
pub use timeout::{DeadlineGuard, deadline, set_deadline, set_timeout};

use matcher::Matcher;
#[cfg(target_arch = "x86_64")]
pub use matcher::PredicateSite;

pub mod OnigmoOption {
    pub const None: u32 = crate::ONIG_OPTION_NONE;
    pub const IgnoreCase: u32 = crate::ONIG_OPTION_IGNORECASE;
    pub const FreeFormat: u32 = crate::ONIG_OPTION_EXTEND;
    pub const DotAll: u32 = crate::ONIG_OPTION_MULTILINE;
}

/// The position naraku writes for a group that did not take part.
pub(crate) const UNSET: usize = usize::MAX;

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum OnigmoEncoding {
    UTF8,
    /// ASCII-8BIT (BINARY), Onigmo's `ONIG_ENCODING_ASCII`.
    ASCII,
    UTF16BE,
    UTF16LE,
    UTF32BE,
    UTF32LE,
    EUC_JP,
    EUC_CN,
    EUC_KR,
    EUC_TW,
    Shift_JIS,
    Windows_31J,
    Big5,
    GB18030,
    KOI8_R,
    KOI8_U,
    ISO_8859_1,
    ISO_8859_2,
    ISO_8859_3,
    ISO_8859_4,
    ISO_8859_5,
    ISO_8859_6,
    ISO_8859_7,
    ISO_8859_8,
    ISO_8859_9,
    ISO_8859_10,
    ISO_8859_11,
    ISO_8859_13,
    ISO_8859_14,
    ISO_8859_15,
    ISO_8859_16,
    Windows_1250,
    Windows_1251,
    Windows_1252,
    Windows_1253,
    Windows_1254,
    Windows_1257,
    GBK,
    CP949,
    Big5_HKSCS,
    Big5_UAO,
    Emacs_Mule,
    CESU_8,
}

// Encodings naraku's Onigmo layer defines but `naraku_onigmo.h` does not
// declare (Onigmo's own header did not either; CRuby registers them by
// name). They live in `src/onigmo/generated/encoding_*.c`.
unsafe extern "C" {
    static OnigEncodingGBK: OnigEncodingType;
    static OnigEncodingCP949: OnigEncodingType;
    static OnigEncodingBig5_HKSCS: OnigEncodingType;
    static OnigEncodingBig5_UAO: OnigEncodingType;
    static OnigEncodingEmacs_Mule: OnigEncodingType;
    static OnigEncodingCESU_8: OnigEncodingType;
}

/// The Unicode version of naraku's property, case-folding and
/// grapheme tables (`NK_UNICODE_VERSION`), as
/// `RbConfig::CONFIG["UNICODE_VERSION"]` spells it.
pub const UNICODE_VERSION: &str = "18.0.0";
/// The Unicode Emoji version of the emoji properties, which follows
/// the Unicode version since Emoji 11.0.
pub const UNICODE_EMOJI_VERSION: &str = "18.0";

impl OnigmoEncoding {
    /// The encoding of naraku's Onigmo-compatible API, for `onig_new`.
    pub fn as_type(&self) -> OnigEncoding {
        // Taking the address of an extern static is safe; the statics are
        // immutable data of the linked library.
        {
            match self {
                OnigmoEncoding::UTF8 => &raw const OnigEncodingUTF_8,
                OnigmoEncoding::ASCII => &raw const OnigEncodingASCII,
                OnigmoEncoding::UTF16BE => &raw const OnigEncodingUTF_16BE,
                OnigmoEncoding::UTF16LE => &raw const OnigEncodingUTF_16LE,
                OnigmoEncoding::UTF32BE => &raw const OnigEncodingUTF_32BE,
                OnigmoEncoding::UTF32LE => &raw const OnigEncodingUTF_32LE,
                OnigmoEncoding::EUC_JP => &raw const OnigEncodingEUC_JP,
                OnigmoEncoding::EUC_CN => &raw const OnigEncodingEUC_CN,
                OnigmoEncoding::EUC_KR => &raw const OnigEncodingEUC_KR,
                OnigmoEncoding::EUC_TW => &raw const OnigEncodingEUC_TW,
                OnigmoEncoding::Shift_JIS => &raw const OnigEncodingShift_JIS,
                OnigmoEncoding::Windows_31J => &raw const OnigEncodingWindows_31J,
                OnigmoEncoding::Big5 => &raw const OnigEncodingBIG5,
                OnigmoEncoding::GB18030 => &raw const OnigEncodingGB18030,
                OnigmoEncoding::KOI8_R => &raw const OnigEncodingKOI8_R,
                OnigmoEncoding::KOI8_U => &raw const OnigEncodingKOI8_U,
                OnigmoEncoding::ISO_8859_1 => &raw const OnigEncodingISO_8859_1,
                OnigmoEncoding::ISO_8859_2 => &raw const OnigEncodingISO_8859_2,
                OnigmoEncoding::ISO_8859_3 => &raw const OnigEncodingISO_8859_3,
                OnigmoEncoding::ISO_8859_4 => &raw const OnigEncodingISO_8859_4,
                OnigmoEncoding::ISO_8859_5 => &raw const OnigEncodingISO_8859_5,
                OnigmoEncoding::ISO_8859_6 => &raw const OnigEncodingISO_8859_6,
                OnigmoEncoding::ISO_8859_7 => &raw const OnigEncodingISO_8859_7,
                OnigmoEncoding::ISO_8859_8 => &raw const OnigEncodingISO_8859_8,
                OnigmoEncoding::ISO_8859_9 => &raw const OnigEncodingISO_8859_9,
                OnigmoEncoding::ISO_8859_10 => &raw const OnigEncodingISO_8859_10,
                OnigmoEncoding::ISO_8859_11 => &raw const OnigEncodingISO_8859_11,
                OnigmoEncoding::ISO_8859_13 => &raw const OnigEncodingISO_8859_13,
                OnigmoEncoding::ISO_8859_14 => &raw const OnigEncodingISO_8859_14,
                OnigmoEncoding::ISO_8859_15 => &raw const OnigEncodingISO_8859_15,
                OnigmoEncoding::ISO_8859_16 => &raw const OnigEncodingISO_8859_16,
                OnigmoEncoding::Windows_1250 => &raw const OnigEncodingWindows_1250,
                OnigmoEncoding::Windows_1251 => &raw const OnigEncodingWindows_1251,
                OnigmoEncoding::Windows_1252 => &raw const OnigEncodingWindows_1252,
                OnigmoEncoding::Windows_1253 => &raw const OnigEncodingWindows_1253,
                OnigmoEncoding::Windows_1254 => &raw const OnigEncodingWindows_1254,
                OnigmoEncoding::Windows_1257 => &raw const OnigEncodingWindows_1257,
                OnigmoEncoding::GBK => &raw const OnigEncodingGBK,
                OnigmoEncoding::CP949 => &raw const OnigEncodingCP949,
                OnigmoEncoding::Big5_HKSCS => &raw const OnigEncodingBig5_HKSCS,
                OnigmoEncoding::Big5_UAO => &raw const OnigEncodingBig5_UAO,
                OnigmoEncoding::Emacs_Mule => &raw const OnigEncodingEmacs_Mule,
                OnigmoEncoding::CESU_8 => &raw const OnigEncodingCESU_8,
            }
        }
    }

    /// naraku's own encoding behind [`Self::as_type`].
    pub(crate) fn naraku(&self) -> *const nk_encoding_t {
        // SAFETY: every encoding of the Onigmo layer points to its naraku
        // encoding.
        unsafe { (*self.as_type()).naraku_encoding }
    }

    /// Whether every character of the encoding is one byte.
    pub(crate) fn is_single_byte(&self) -> bool {
        use OnigmoEncoding::*;
        matches!(
            self,
            ASCII
                | KOI8_R
                | KOI8_U
                | ISO_8859_1
                | ISO_8859_2
                | ISO_8859_3
                | ISO_8859_4
                | ISO_8859_5
                | ISO_8859_6
                | ISO_8859_7
                | ISO_8859_8
                | ISO_8859_9
                | ISO_8859_10
                | ISO_8859_11
                | ISO_8859_13
                | ISO_8859_14
                | ISO_8859_15
                | ISO_8859_16
                | Windows_1250
                | Windows_1251
                | Windows_1252
                | Windows_1253
                | Windows_1254
                | Windows_1257
        )
    }

    /// Whether a byte below 0x80 is always a character of its own, never
    /// a byte inside a multibyte one (not so in Shift_JIS, Big5, GBK, …,
    /// whose trail bytes reach into ASCII).
    pub(crate) fn has_whole_ascii(&self) -> bool {
        use OnigmoEncoding::*;
        self.is_single_byte() || matches!(self, UTF8 | EUC_JP | EUC_CN | EUC_KR | EUC_TW | CESU_8)
    }

    /// Whether ASCII is encoded as itself (not UTF-16/32).
    pub(crate) fn is_ascii_compatible(&self) -> bool {
        use OnigmoEncoding::*;
        !matches!(self, UTF16BE | UTF16LE | UTF32BE | UTF32LE)
    }

    /// The bytes of the character that starts at `p` in `s`, at least 1.
    pub(crate) fn char_len(&self, s: &[u8], p: usize) -> usize {
        if p >= s.len() {
            return 1;
        }
        // SAFETY: `s[p..]` is a live byte slice.
        let len =
            unsafe { nk_scheme_length((*self.naraku()).scheme, s.as_ptr().add(p), s.len() - p) };
        if len > 0 { len as usize } else { 1 }
    }
}

/// A per-thread encoding cache: naraku builds the tables a matching or a
/// compile needs for an encoding (case folding, property sets, …) into one,
/// and without it builds them into a temporary cache it frees again, every
/// call.
struct EncodingCache(*mut nk_encoding_cache_t);

impl Drop for EncodingCache {
    fn drop(&mut self) {
        if !self.0.is_null() {
            // SAFETY: made by `nk_encoding_cache_new`, used by this thread only.
            unsafe { nk_encoding_cache_free(self.0) }
        }
    }
}

thread_local! {
    static ENCODING_CACHE: EncodingCache =
        // SAFETY: plain allocation; null on failure, which naraku accepts.
        EncodingCache(unsafe { nk_encoding_cache_new() });
}

/// This thread's encoding cache, or null (naraku then uses a temporary
/// one) while the thread is being torn down.
pub(crate) fn encoding_cache() -> *mut nk_encoding_cache_t {
    ENCODING_CACHE
        .try_with(|c| c.0)
        .unwrap_or(std::ptr::null_mut())
}

/// The default options of a pattern (`nk_pattern_options_default`).
fn default_pattern_options() -> nk_pattern_options_t {
    let mut options = nk_pattern_options_t::default();
    // SAFETY: writes the struct.
    unsafe { naraku_regex_pattern_options_default(&mut options) };
    options
}

/// What a matching does.
#[derive(Clone, Copy, Debug)]
pub(crate) enum Search {
    /// Search forward, trying the start positions `start..=last`.
    Forward { last: usize },
    /// Search backward, trying the start positions from `start` down to
    /// `last`, with `\G` at `start` (`String#rindex`).
    Backward { last: usize },
    /// Match only at `start`.
    At,
}

/// The bytes naraku holds on the C heap, process-wide: the compiled
/// patterns, their match states and the encodings' tables. naraku
/// allocates with libc's `malloc`, so none of this goes through Rust's
/// global allocator (`csrc/naraku_xallocator.h` counts it).
pub fn heap_bytes() -> usize {
    // SAFETY: an atomic load.
    unsafe { naraku_regex_heap_bytes() }
}

/// Report every change of [`heap_bytes`] to `hook` from now on, as the
/// bytes allocated or (negative) freed, and return the count it starts
/// from. For a host whose garbage collector runs on the memory its
/// objects hold: a Regexp's compiled pattern is naraku's, and would
/// count as nothing.
///
/// The hook runs on naraku's C stack, on whichever thread allocates or
/// frees, so it must not unwind.
pub fn set_heap_hook(hook: unsafe extern "C" fn(delta: isize)) -> usize {
    // SAFETY: the hook is stored atomically, and has the signature the C
    // side calls it with (`ptrdiff_t` is `isize`).
    unsafe { naraku_regex_set_heap_hook(Some(hook)) }
}

/// A compiled regular expression.
pub struct Regex {
    /// The pattern bytes as compiled.
    pattern: Vec<u8>,
    option: u32,
    encoding: OnigmoEncoding,
    /// Diagnostics for this pattern in CRuby's wording
    /// (`messages::warning`), each ending in `: /<source>/`.
    warnings: Vec<String>,
    /// The capture groups, not counting the whole match.
    num_captures: usize,
    /// The group names in the order of their first groups, each with its
    /// group numbers in ascending order.
    names: Vec<(Vec<u8>, Vec<u32>)>,
    linear_time: std::sync::OnceLock<bool>,
    /// The pattern is one ASCII byte class, or one repeated with `+`,
    /// matched without the engine while the subject reads ASCII (in an
    /// ASCII-compatible encoding).
    byte_run: Option<ByteRun>,
    /// The C heap the compiled program takes ([`Regex::memsize`]).
    program_size: usize,
    matcher: Matcher,
}

impl std::fmt::Debug for Regex {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Regex")
            .field("pattern", &String::from_utf8_lossy(&self.pattern))
            .field("option", &self.option)
            .field("encoding", &self.encoding)
            .finish()
    }
}

impl Regex {
    /// Parse and compile a regex with default options.
    pub fn new(pattern: &str) -> Result<Self, OnigmoError> {
        Self::new_with_option(pattern, OnigmoOption::None)
    }

    /// Parse and compile a regex with given options.
    pub fn new_with_option(pattern: &str, option: u32) -> Result<Self, OnigmoError> {
        Self::new_with_option_and_encoding(pattern, option, OnigmoEncoding::UTF8)
    }

    /// Parse and compile a regex with given options and encoding.
    pub fn new_with_option_and_encoding(
        pattern: &str,
        option: u32,
        encoding: OnigmoEncoding,
    ) -> Result<Self, OnigmoError> {
        Self::new_bytes_with_encoding(pattern.as_bytes(), option, encoding)
    }

    /// Parse and compile a regex from arbitrary bytes under the given
    /// [`OnigmoEncoding`]. `option` is Onigmo's option bits; only
    /// `IGNORECASE`, `EXTEND` and `MULTILINE` (Ruby's `i`, `x` and `m`)
    /// mean anything to the engine.
    pub fn new_bytes_with_encoding(
        pattern: &[u8],
        option: u32,
        encoding: OnigmoEncoding,
    ) -> Result<Self, OnigmoError> {
        // SAFETY: reads a thread-local.
        let heap_before = unsafe { naraku_regex_thread_heap_bytes() };
        let enc = encoding.naraku();
        let mut options = default_pattern_options();
        options.parser_options.ignore_case = option & ONIG_OPTION_IGNORECASE != 0;
        options.parser_options.extended_mode = option & ONIG_OPTION_EXTEND != 0;
        options.parser_options.dot_allows_newline = option & ONIG_OPTION_MULTILINE != 0;
        // The encoding is the regexp's own: Ruby decides it (and any
        // promotion by an escape) before the engine sees the source.
        options.fixed_encoding = true;
        // Onigmo's `DEFAULT_PARSE_DEPTH_LIMIT`, which CRuby keeps; naraku's
        // own default is 1000.
        options.parser_options.limits.max_parse_depth = 4096;
        let cache = encoding_cache();
        let mut perr = nk_parser_error_t::default();
        let mut compiled: *mut nk_pattern_t = std::ptr::null_mut();
        let mut program: *mut nk_program_t = std::ptr::null_mut();
        // SAFETY: the source is a live slice; the out-pointers are locals.
        let err = unsafe {
            nk_pattern_new(
                pattern.as_ptr(),
                pattern.len(),
                enc,
                options,
                cache,
                &mut perr,
                &mut compiled,
                &mut program,
            )
        };
        if err != NK_SUCCESS {
            return Err(messages::compile_error(err, &perr, pattern, encoding));
        }
        // SAFETY: `compiled` is the pattern just made; it is freed below
        // once what is kept of it has been copied out (its programs live on).
        unsafe {
            if program.is_null() {
                let penc = if nk_pattern_fixed_encoding(compiled) {
                    nk_pattern_encoding(compiled)
                } else {
                    enc
                };
                let err = nk_program_new(compiled, penc, cache, &mut perr, &mut program);
                if err != NK_SUCCESS {
                    nk_pattern_free(compiled);
                    return Err(messages::compile_error(err, &perr, pattern, encoding));
                }
            }
            let names = {
                let mut len = 0;
                let list = nk_pattern_group_names(compiled, &mut len);
                (0..len)
                    .map(|i| {
                        let n = &*list.add(i);
                        let name = std::slice::from_raw_parts(n.name, n.name_len).to_vec();
                        let groups =
                            std::slice::from_raw_parts(n.group_nums, n.num_groups).to_vec();
                        (name, groups)
                    })
                    .collect()
            };
            let warnings = {
                let mut len = 0;
                let list = nk_pattern_warnings(compiled, &mut len);
                let list = if len == 0 {
                    &[][..]
                } else {
                    std::slice::from_raw_parts(list, len)
                };
                messages::warnings(list, pattern, encoding)
            };
            nk_pattern_free(compiled);
            Ok(Self {
                pattern: pattern.to_vec(),
                option,
                encoding,
                warnings,
                num_captures: nk_program_num_captures(program),
                names,
                linear_time: std::sync::OnceLock::new(),
                byte_run: if encoding.is_ascii_compatible() {
                    ByteRun::of(pattern, option)
                        .map(|r| r.with_encoding(encoding.has_whole_ascii()))
                } else {
                    None
                },
                program_size: (naraku_regex_thread_heap_bytes() - heap_before).max(0) as usize,
                matcher: Matcher::new(program),
            })
        }
    }

    /// The bytes this regex takes outside of itself, as it was compiled:
    /// the program, the pattern and the group names. The state of its
    /// matches and the machine code of a hot one come later and are not in
    /// it.
    pub fn memsize(&self) -> usize {
        let names: usize = self
            .names
            .iter()
            .map(|(name, groups)| name.capacity() + groups.capacity() * std::mem::size_of::<u32>())
            .sum();
        self.program_size
            + self.pattern.capacity()
            + self.names.capacity() * std::mem::size_of::<(Vec<u8>, Vec<u32>)>()
            + names
    }

    /// Diagnostics for this pattern in CRuby's wording, e.g. `character
    /// class has duplicated range: /[aa]/`. Empty for clean patterns.
    /// Which of them CRuby shows only under `-W2` is the caller's call
    /// (`Unknown escape` and `duplicated range` are).
    pub fn warnings(&self) -> &[String] {
        &self.warnings
    }

    /// Returns the pattern bytes as compiled.
    pub fn as_bytes(&self) -> &[u8] {
        &self.pattern
    }

    /// Returns the compile-time option bits (`ONIG_OPTION_*`).
    pub fn option(&self) -> u32 {
        self.option
    }

    /// Returns the encoding this regex was compiled under.
    pub fn encoding(&self) -> OnigmoEncoding {
        self.encoding
    }

    /// Whether a match runs in time linear in the subject however it is
    /// chosen (`Regexp.linear_time?`): naraku memoizes at every branch or
    /// does not backtrack at all. Computed on first use: it needs the
    /// fully compiled program, which naraku otherwise builds lazily.
    pub fn is_linear_time(&self) -> bool {
        *self.linear_time.get_or_init(|| self.matcher.linear_time())
    }

    /// The one place this crate matches: run `search` from `start` over
    /// `heystack`, writing the groups to `region` (sized to the groups
    /// first). Returns where the matching began (Onigmo's search result;
    /// for [`Search::At`], `start`).
    #[inline(always)]
    fn run(
        &self,
        heystack: &[u8],
        start: usize,
        search: Search,
        region: &mut Region,
    ) -> Result<Option<usize>, OnigmoError> {
        region.prepare(self.num_captures + 1);
        if start > heystack.len() {
            return Ok(None);
        }
        if let Some(run) = &self.byte_run
            && let Some(found) = run.find(heystack, start, search)
        {
            return Ok(found.map(|(begin, end)| {
                region.set_whole(begin, end);
                begin
            }));
        }
        self.matcher
            .run(heystack, start, search, region.as_mut_ptr())
    }

    /// The pattern as a byte class (or a run of one), if it is one.
    pub fn byte_run(&self) -> Option<&ByteRun> {
        self.byte_run.as_ref()
    }

    /// A stable call site for code specialized to this pattern. Simple
    /// byte classes have their own path and need not warm a JIT slot.
    #[cfg(target_arch = "x86_64")]
    pub fn predicate_site(&self) -> Option<PredicateSite<'_>> {
        self.byte_run.is_none().then_some(PredicateSite(&self.matcher))
    }

    /// Whether there is a match starting at or after `from`, without the
    /// groups (`Regexp#match?`; naraku's `nk_search_exists`, which may
    /// answer from its DFA without running the backtracker).
    pub fn is_match_from(&self, heystack: &[u8], from: usize) -> Result<bool, OnigmoError> {
        if from > heystack.len() {
            return Ok(false);
        }
        let search = Search::Forward {
            last: heystack.len(),
        };
        if let Some(found) = self
            .byte_run
            .as_ref()
            .and_then(|r| r.find(heystack, from, search))
        {
            return Ok(found.is_some());
        }
        self.matcher.exists(heystack, from)
    }

    /// Returns the capture groups for the first match in `heystack`.
    pub fn captures<'h>(&self, heystack: &'h str) -> Result<Option<Captures<'h>>, OnigmoError> {
        self.captures_from_pos(heystack, 0)
    }

    /// Returns the capture groups for the first match in `heystack` that
    /// starts at or after the byte position `pos`.
    pub fn captures_from_pos<'h>(
        &self,
        heystack: &'h str,
        pos: usize,
    ) -> Result<Option<Captures<'h>>, OnigmoError> {
        let mut region = Region::new();
        let len = heystack.len();
        let r = self.run(
            heystack.as_bytes(),
            pos,
            Search::Forward { last: len },
            &mut region,
        )?;
        Ok(r.map(|start| Captures::new(heystack, region, start)))
    }

    /// Anchored match: try the pattern exactly at `heystack[at..]` and
    /// record the groups into the caller-owned, reusable `region`.
    /// Returns the byte offset (into `heystack`) of the match end.
    pub fn match_at_with_region(
        &self,
        heystack: &[u8],
        at: usize,
        region: &mut Region,
    ) -> Result<Option<usize>, OnigmoError> {
        Ok(self
            .run(heystack, at, Search::At, region)?
            .map(|_| region.pos(0).map_or(at, |(_, e)| e)))
    }

    /// Forward search from `heystack[from..]` recording the groups into
    /// the caller-owned, reusable `region`. Returns where the matching
    /// began (the match start, unless `\K` moved it).
    pub fn search_with_region(
        &self,
        heystack: &[u8],
        from: usize,
        region: &mut Region,
    ) -> Result<Option<usize>, OnigmoError> {
        let len = heystack.len();
        self.run(heystack, from, Search::Forward { last: len }, region)
    }

    /// Backward search, as `String#rindex` does: tries the character
    /// boundaries from the last one not after `start` down to 0, with `\G`
    /// at `start`, and records the first match into `region`. Returns where
    /// that matching began.
    pub fn search_backward_with_region(
        &self,
        heystack: &[u8],
        start: usize,
        region: &mut Region,
    ) -> Result<Option<usize>, OnigmoError> {
        self.run(heystack, start, Search::Backward { last: 0 }, region)
    }

    /// [`Regex::search_backward_with_region`] as [`Captures`]: the match
    /// `String#rindex` / `#byterindex` report for the start `start`.
    pub fn rcaptures_from_pos<'h>(
        &self,
        heystack: &'h str,
        start: usize,
    ) -> Result<Option<Captures<'h>>, OnigmoError> {
        let mut region = Region::new();
        let r = self.run(
            heystack.as_bytes(),
            start,
            Search::Backward { last: 0 },
            &mut region,
        )?;
        Ok(r.map(|at| Captures::new(heystack, region, at)))
    }

    /// Byte-slice analogue of [`Regex::rcaptures_from_pos`].
    pub fn rcaptures_bytes_from_pos<'h>(
        &self,
        heystack: &'h [u8],
        start: usize,
    ) -> Result<Option<CapturesBytes<'h>>, OnigmoError> {
        let mut region = Region::new();
        let r = self.run(heystack, start, Search::Backward { last: 0 }, &mut region)?;
        Ok(r.map(|at| CapturesBytes::new(heystack, region, at)))
    }

    /// Byte-slice analogue of [`Regex::captures`] for non-UTF-8 subjects.
    pub fn captures_bytes<'h>(
        &self,
        heystack: &'h [u8],
    ) -> Result<Option<CapturesBytes<'h>>, OnigmoError> {
        self.captures_bytes_from_pos(heystack, 0)
    }

    /// Byte-slice analogue of [`Regex::captures_from_pos`].
    pub fn captures_bytes_from_pos<'h>(
        &self,
        heystack: &'h [u8],
        pos: usize,
    ) -> Result<Option<CapturesBytes<'h>>, OnigmoError> {
        let mut region = Region::new();
        let len = heystack.len();
        let r = self.run(heystack, pos, Search::Forward { last: len }, &mut region)?;
        Ok(r.map(|start| CapturesBytes::new(heystack, region, start)))
    }

    /// Search for a match starting between `from` and `to` (both
    /// included): forward when `from <= to`, backward otherwise. Without a
    /// `region` the groups are not kept.
    pub fn search_bytes(
        &self,
        heystack: &[u8],
        from: usize,
        to: usize,
        region: Option<&mut Region>,
    ) -> Result<Option<usize>, OnigmoError> {
        let len = heystack.len();
        if from > len {
            return Err(OnigmoError::new("Start of match should be before end"));
        }
        if to > len {
            return Err(OnigmoError::new("Limit of match should be before end"));
        }
        let search = if to < from {
            Search::Backward { last: to }
        } else {
            Search::Forward { last: to }
        };
        match region {
            Some(region) => self.run(heystack, from, search, region),
            None => self.run_without_region(heystack, from, search),
        }
    }

    /// [`Regex::run`] for a caller that wants no groups back: a small
    /// pattern's groups go to a buffer on the stack rather than to a
    /// region allocated for the call and dropped.
    fn run_without_region(
        &self,
        heystack: &[u8],
        start: usize,
        search: Search,
    ) -> Result<Option<usize>, OnigmoError> {
        const INLINE: usize = 16;
        let n = 2 * (self.num_captures + 1);
        if n > INLINE {
            let mut region = Region::new();
            return self.run(heystack, start, search, &mut region);
        }
        if start > heystack.len() {
            return Ok(None);
        }
        if let Some(found) = self
            .byte_run
            .as_ref()
            .and_then(|r| r.find(heystack, start, search))
        {
            return Ok(found.map(|(begin, _)| begin));
        }
        let mut captures = [UNSET; INLINE];
        self.matcher
            .run(heystack, start, search, captures.as_mut_ptr())
    }

    /// [`Regex::search_bytes`] over a `&str`.
    pub fn search(
        &self,
        heystack: &str,
        from: usize,
        to: usize,
        region: Option<&mut Region>,
    ) -> Result<Option<usize>, OnigmoError> {
        self.search_bytes(heystack.as_bytes(), from, to, region)
    }

    /// The start and end of the first match in `heystack`.
    pub fn find(&self, heystack: &str) -> Result<Option<(usize, usize)>, OnigmoError> {
        let mut region = Region::new();
        let len = heystack.len();
        Ok(self
            .search(heystack, 0, len, Some(&mut region))?
            .and_then(|_| region.pos(0)))
    }

    /// [`Regex::capture_names`] as the bytes of the pattern.
    pub fn capture_name_bytes(&self) -> Vec<Vec<u8>> {
        if self.names.is_empty() {
            return vec![];
        }
        let mut v = vec![vec![]; self.num_captures];
        for (name, groups) in &self.names {
            for &g in groups {
                if let Some(slot) = v.get_mut(g as usize - 1) {
                    *slot = name.clone();
                }
            }
        }
        v
    }
}

#[cfg(all(test, target_arch = "x86_64"))]
mod jit_tests;
#[cfg(test)]
mod tests;
