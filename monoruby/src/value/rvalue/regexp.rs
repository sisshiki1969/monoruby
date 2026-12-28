use super::*;
use naraku_regex::{Captures, OnigmoEncoding, Regex};
use crate::fork::{ForkGuard, ForkableRwLock};
use std::sync::{Arc, Weak};

/// The compile cache: a `Regexp.new` of a source some live Regexp was
/// built from is a lookup, not a compile. See [`CompileCache`] for what
/// it keeps alive (nearly nothing).
///
/// Process-global like the identifier table, and taken for writing by
/// every compile that misses, so a `fork(2)` on one OS thread can catch
/// another thread inside it; the forking thread takes it first
/// ([`prepare_fork`]) and the child replaces it (`crate::fork`).
static REGEX_CACHE: ForkableRwLock<RegexCache> = ForkableRwLock::new(RegexCache::default);

/// The native-encoding compile cache (see [`RegexpInner::native_regex`]):
/// the regular [`REGEX_CACHE`] is keyed on the UTF-8-view pattern, native
/// compiles use the raw source bytes, so they get their own.
type NativeRegexCache = CompileCache<(Vec<u8>, u32, OnigmoEncoding), Regex>;
static NATIVE_CACHE: ForkableRwLock<NativeRegexCache> =
    ForkableRwLock::new(NativeRegexCache::default);

/// A cache of compiled patterns that does not own them.
///
/// The table holds `Weak`s: a compiled pattern lives as long as some
/// `RegexpInner` holds it, and is freed with the last one, as CRuby
/// frees a pattern with its Regexp. A table of `Arc`s kept every pattern
/// a process ever compiled, so one that builds regexps from its input
/// (`Regexp.new(line)`, `/#{word}/`, `str.match?(word)`) grew without
/// bound (#2578).
///
/// The last [`Self::RECENT`] compiles are held strongly as well, in a
/// ring. Without it a pattern compiled for a single call and dropped
/// when the call returns (the regexp a String pattern is turned into,
/// which never becomes an object) would be compiled again by the next
/// call; CRuby keeps one such pattern (`rb_reg_regcomp`'s `reg_cache`).
#[derive(Debug)]
struct CompileCache<K, V> {
    table: HashMap<K, Weak<V>>,
    /// The most recent compiles, oldest overwritten first.
    recent: Vec<Arc<V>>,
    /// The slot of `recent` the next compile takes, once it is full.
    next: usize,
    /// The table size at which its dead entries are removed next: twice
    /// what the last removal left, so the walks stay amortized O(1) per
    /// insert and the table stays within twice the live entries.
    prune_at: usize,
}

impl<K, V> Default for CompileCache<K, V> {
    fn default() -> Self {
        Self {
            table: HashMap::default(),
            recent: Vec::new(),
            next: 0,
            prune_at: Self::PRUNE_MIN,
        }
    }
}

impl<K, V> CompileCache<K, V> {
    /// How many of the latest compiles the cache itself keeps alive.
    const RECENT: usize = 64;
    /// The table is not walked for dead entries below this size.
    const PRUNE_MIN: usize = 1024;
}

impl<K: std::hash::Hash + Eq, V> CompileCache<K, V> {
    /// The compiled pattern for `key`, if anything still holds it.
    fn get(&self, key: &K) -> Option<Arc<V>> {
        self.table.get(key)?.upgrade()
    }

    /// Record a fresh compile.
    fn insert(&mut self, key: K, compiled: &Arc<V>) {
        if self.table.len() >= self.prune_at {
            self.table.retain(|_, entry| entry.strong_count() != 0);
            self.prune_at = (self.table.len() * 2).max(Self::PRUNE_MIN);
        }
        self.table.insert(key, Arc::downgrade(compiled));
        if self.recent.len() < Self::RECENT {
            self.recent.push(compiled.clone());
        } else {
            self.recent[self.next] = compiled.clone();
            self.next = (self.next + 1) % Self::RECENT;
        }
    }

    #[cfg(test)]
    fn len(&self) -> usize {
        self.table.len()
    }
}

/// Both compile caches' locks, held across a `fork(2)` — see
/// [`crate::fork`].
pub(crate) struct ForkLocks {
    cache: ForkGuard<RegexCache>,
    native: ForkGuard<NativeRegexCache>,
}

/// Take both caches' locks for a `fork(2)` — see [`ForkLocks`].
pub(crate) fn prepare_fork() -> ForkLocks {
    ForkLocks {
        cache: REGEX_CACHE.prepare_fork(),
        native: NATIVE_CACHE.prepare_fork(),
    }
}

impl ForkLocks {
    /// The child's side — see [`ForkGuard::reset_child`].
    pub(crate) fn reset_child(self) {
        self.cache.reset_child();
        self.native.reset_child();
    }
}

thread_local! {
    /// Compile-time diagnostics Onigmo reported for regexps built
    /// since the last [`RegexpInner::drain_pending_warnings`] call.
    /// Compilation can happen with no `Executor` in reach (bytecodegen
    /// compiles literals), so constructors queue here: a literal moves
    /// its own into `Store::compile_warnings` with its location, and the
    /// run-time builders (`Regexp.new`, an interpolated literal) emit
    /// theirs through the Ruby warning mechanism at once.
    static PENDING_REGEXP_WARNINGS: std::cell::RefCell<Vec<String>> =
        const { std::cell::RefCell::new(Vec::new()) };
}

/// Compile *pattern* with the machine stack naraku can take for it.
///
/// Its parser and the passes over what it parsed are recursive C that
/// cannot be made to check the stack; what stops them is the parse depth
/// limit (4,096, Onigmo's: "parse depth limit over"). At that limit they
/// are megabytes deep, where a fiber's stack is one in all, so a pattern
/// that does not surely fit what is left is compiled on a stack mapped
/// for the call (`machine_stack::with_room`). A level of nesting takes a
/// byte of the pattern at least, so a short pattern is compiled in place.
fn compile_regex(
    pattern: &[u8],
    option: u32,
    encoding: OnigmoEncoding,
) -> std::result::Result<Regex, naraku_regex::OnigmoError> {
    /// The limit `Regex::new_bytes_with_encoding` sets.
    const PARSE_DEPTH_LIMIT: usize = 4096;
    /// What one level takes: 650 bytes measured on x86-64 Linux for
    /// groups, look-arounds and nested character classes. With a margin.
    const FRAME: usize = 896;
    let depth = pattern.len().saturating_add(16).min(PARSE_DEPTH_LIMIT + 16);
    crate::machine_stack::with_room(depth * FRAME, || {
        Regex::new_bytes_with_encoding(pattern, option, encoding)
    })
}

fn queue_regexp_warnings(regex: &Regex) {
    if regex.warnings().is_empty() {
        return;
    }
    PENDING_REGEXP_WARNINGS.with(|w| {
        let mut w = w.borrow_mut();
        for msg in regex.warnings() {
            // Onigmo's onig_syntax_warn already appends the offending
            // pattern (`...: /<source>/`), so the message is complete.
            w.push(format!("warning: {msg}"));
        }
    });
}

type RegexCache = CompileCache<(String, u32, OnigmoEncoding), CachedRegex>;

/// A compiled pattern as the cache holds it, shared by every
/// `RegexpInner` built from the same (pattern, option, encoding), with
/// what is decided once per compiled pattern alongside it. Derefs to
/// the engine.
#[derive(Debug)]
struct CachedRegex {
    engine: Regex,
    /// The group names, one per group in group order (empty for an
    /// unnamed group), as the bytes Onigmo registered them under — in
    /// the pattern's encoding, which need not be UTF-8 (see
    /// [`RegexpInner::capture_names`]).
    names: std::sync::OnceLock<Vec<Vec<u8>>>,
}

impl CachedRegex {
    fn new(engine: Regex) -> Self {
        Self {
            engine,
            names: std::sync::OnceLock::new(),
        }
    }

    fn names(&self) -> &[Vec<u8>] {
        self.names
            // As bytes: a name need not be UTF-8 (a Windows-31J
            // `(?<n\x87]>…)`).
            .get_or_init(|| self.engine.capture_name_bytes())
    }
}

impl std::ops::Deref for CachedRegex {
    type Target = Regex;
    fn deref(&self) -> &Regex {
        &self.engine
    }
}

#[monoruby_object]
pub struct Regexp(Value);

#[derive(Clone, Debug)]
pub struct RegexpInner {
    regex: Arc<CachedRegex>,
    /// The original regex *source* bytes, exactly as supplied (before
    /// `\u{}` expansion and without any escaping of non-UTF-8 input),
    /// in `declared_encoding`. The matching engine (`regex`) only ever
    /// sees a UTF-8/ASCII view, but `Regexp#source` / `#==` / `#hash` /
    /// `#inspect` / `#to_s` reflect these bytes so non-UTF-8 sources
    /// (Shift_JIS / EUC-JP / binary) round-trip faithfully. `Arc` keeps
    /// `RegexpInner::clone` cheap.
    source: Arc<[u8]>,
    /// The encoding the matching engine runs under
    /// (`UTF8` / `ASCII`). Onigmo only exposes those two; richer
    /// encodings (EUC-JP, Shift_JIS, ISO-8859-*) fall through to
    /// either UTF-8 (ASCII-compatible multi-byte) or ASCII
    /// (BINARY) for the actual scan.
    encoding: OnigmoEncoding,
    /// CRuby-visible source encoding. Tracks the declared encoding
    /// of the regex (set by the source-string encoding plus the
    /// `n`/`u`/`e`/`s` modifiers); rendered by `Regexp#encoding`,
    /// `Regexp#fixed_encoding?`, and used by `Regexp.union`'s
    /// compatibility check.
    declared_encoding: crate::value::Encoding,
    /// True if the encoding was *pinned* by either an explicit
    /// `u`/`e`/`s`/`n` modifier or by non-ASCII content in the
    /// source. Returned by `Regexp#fixed_encoding?`.
    fixed_encoding: bool,
    /// Whether the `n` modifier (or the `NOENCODING` option) was given
    /// at construction. CRuby's `ARG_ENCODING_NONE` is a property of
    /// how the regexp was *written*, not of the encoding it ended up
    /// with: `Regexp.new("\xff".b)` is ASCII-8BIT without it, and
    /// `Regexp.new("ab", Regexp::NOENCODING)` carries it while staying
    /// US-ASCII (#1516).
    ///
    /// `None` when it was not. Else the encoding the regexp was last
    /// matched in, US-ASCII to begin with, to warn once about a String it
    /// reads as bytes ([`reads_as_binary`](Self::reads_as_binary)).
    noencoding: std::cell::Cell<Option<Encoding>>,
    /// The source bytes compiled under a native (non-UTF-8) Onigmo codec
    /// (`native_enc`) for byte matching against a subject in that
    /// encoding, cached per regexp so the per-match lookup is a pointer
    /// compare rather than a hash of the source (the global
    /// `NATIVE_CACHE` still dedups across regexps). One slot, filled by
    /// the first native encoding met (a regexp rarely meets two), sized
    /// to keep the payload within the RValue cell.
    native: std::cell::OnceCell<Arc<Regex>>,
    native_enc: std::cell::Cell<OnigmoEncoding>,
    /// Two facts in a byte, to fit the payload within the RValue cell.
    ///
    /// Bit 0 ([`Self::UNINITIALIZED`]) is set for the empty pattern
    /// handed out by `Regexp.allocate` (never run through `Regexp.new` /
    /// literal construction). CRuby raises `TypeError` when
    /// methods that need the source (`#match`, etc.) are called on
    /// the unallocated form.
    ///
    /// Bits 2–3, settled lazily: whether the source can
    /// read differently in another encoding (see
    /// [`source_reads_bytes`](Self::source_reads_bytes)): 0 = not decided
    /// yet, [`Self::SRC_PLAIN`], [`Self::SRC_BYTES`].
    flags: std::cell::Cell<u8>,
    /// This regexp's own `Regexp.new(src, timeout:)`, in nanoseconds;
    /// 0 when it has none and the global `Regexp.timeout` applies
    /// instead. It lives here rather than in an ivar because the
    /// matcher is what needs it, and the matcher only ever holds a
    /// `RegexpInner`. Per *object*, not per compiled pattern: the
    /// `Regex` behind `regex` is shared through `REGEX_CACHE`, so two
    /// regexps with the same source and different timeouts must not
    /// see each other's.
    timeout: u64,
}

/// The global `Regexp.timeout`, in nanoseconds (0 = unset). Read at
/// every match, written by `Regexp.timeout=`; per interpreter because
/// CRuby's is per-ractor and one interpreter is the closest thing.
pub(crate) use crate::vm::REGEXP_GLOBAL_TIMEOUT;

impl PartialEq for RegexpInner {
    fn eq(&self, other: &Self) -> bool {
        if Arc::ptr_eq(&self.regex, &other.regex) {
            return true;
        }
        self.source == other.source
            && self.encoding == other.encoding
            && self.declared_encoding == other.declared_encoding
    }
}

/// The error of a search that Onigmo refused (a start position past the
/// end, an internal limit); the positions computed above keep it from
/// happening, so this is not reachable in-test.
#[coverage(off)]
fn search_failed(err: naraku_regex::OnigmoError) -> MonorubyErr {
    if let Some(e) = match_timed_out(&err) {
        return e;
    }
    MonorubyErr::regexerr(format!("Search failed. {:?}", err))
}

/// A match the deadline cut short is `Regexp::TimeoutError`, not the
/// `RegexpError` every other engine failure becomes: it says nothing is
/// wrong with the pattern or the subject, only that this run was given
/// a bound and reached it. CRuby's message is the bare "regexp match
/// timeout", which is also what Onigmo's own `ONIGERR_TIMEOUT` string
/// says, so it passes straight through.
///
/// Every `map_err` over an engine result goes through this, so a
/// timeout cannot be mistaken for a pattern error anywhere.
fn match_timed_out(err: &naraku_regex::OnigmoError) -> Option<MonorubyErr> {
    err.is_timeout()
        .then(|| MonorubyErr::regex_timeout_err(err.message()))
}

/// [`search_failed`] for the capture-reading paths, which word it
/// differently but must classify a timeout the same way.
fn capture_failed(err: naraku_regex::OnigmoError) -> MonorubyErr {
    if let Some(e) = match_timed_out(&err) {
        return e;
    }
    MonorubyErr::regexerr(format!("Capture failed. {:?}", err))
}

impl RegexpInner {
    /// Ruby's Regexp::NOENCODING constant (value 32).
    /// When set in options, the regexp uses ASCII-8BIT (binary) encoding.
    pub const NOENCODING: u32 = 32;

    /// Ruby's Regexp::FIXEDENCODING constant (value 16).
    pub const FIXEDENCODING: u32 = 16;

    // Internal-only flag bits monoruby uses to encode the kcode
    // letter (`u`/`e`/`s`) the user wrote in the literal (`/.../e`)
    // or as a string flag-arg (`Regexp.new("...", "e")`). They sit
    // outside the Onigmo bit range (0x000F), the public Ruby range
    // (NOENCODING|FIXEDENCODING = 0x0030), and the internal
    // ARG_ENCODING_NONE (0x40) so the existing option-mask
    // strip in `regexp_new` still works after we add them.
    pub const KCODE_UTF8: u32 = 1 << 8;
    pub const KCODE_EUCJP: u32 = 1 << 9;
    pub const KCODE_SJIS: u32 = 1 << 10;
    pub const KCODE_MASK: u32 = Self::KCODE_UTF8 | Self::KCODE_EUCJP | Self::KCODE_SJIS;

    /// The onigmo matching pattern (UTF-8/ASCII view, with `\u{}`
    /// expanded). Use [`source_bytes`](Self::source_bytes) for the
    /// CRuby-visible `Regexp#source`.
    /// The compiled pattern as text: its own bytes when they are UTF-8,
    /// else — a pattern compiled from raw Shift_JIS, EUC-KR or UTF-16
    /// bytes — the `\xHH` rendering of them, as `String#to_str` gives
    /// it, so that a caller that only wants to look at the ASCII
    /// structure of the pattern (an empty source, a lone space) sees
    /// the same thing it always has.
    pub fn as_str(&self) -> std::borrow::Cow<'_, str> {
        let bytes = self.regex.as_bytes();
        match std::str::from_utf8(bytes) {
            Ok(s) => std::borrow::Cow::Borrowed(s),
            Err(_) => {
                let mut res = String::with_capacity(bytes.len() * 2);
                for &b in bytes {
                    if b.is_ascii() {
                        res.push(b as char);
                    } else {
                        res += &format!("\\x{b:02X}");
                    }
                }
                std::borrow::Cow::Owned(res)
            }
        }
    }

    /// The original source bytes (CRuby `Regexp#source`), in
    /// `declared_encoding`.
    pub fn source_bytes(&self) -> &[u8] {
        &self.source
    }

    /// The source rendered as a `String` for display (`#inspect` /
    /// `#to_s`). Valid-UTF-8 sources pass through unchanged; non-UTF-8
    /// bytes are shown lossily (a rare edge for exotic-encoding regexps).
    pub fn source_string(&self) -> std::borrow::Cow<'_, str> {
        String::from_utf8_lossy(&self.source)
    }

    pub fn encoding(&self) -> OnigmoEncoding {
        self.encoding
    }

    /// CRuby-visible source encoding (set at construction time
    /// from source-string encoding + `n`/`u`/`e`/`s` modifiers).
    pub fn declared_encoding(&self) -> crate::value::Encoding {
        self.declared_encoding
    }

    /// `rb_enc_associate` on a Regexp (CRuby's `ENCODING_SET`): the
    /// encoding it reports changes, and nothing else.
    pub(crate) fn set_declared_encoding(&mut self, enc: crate::value::Encoding) {
        self.declared_encoding = enc;
    }

    /// This regexp's own timeout in nanoseconds, 0 when it has none.
    pub fn timeout_nanos(&self) -> u64 {
        self.timeout
    }

    /// Record a `Regexp.new(src, timeout:)`. A timeout that quantized to
    /// nothing is no timeout.
    pub fn set_timeout_nanos(&mut self, nanos: u64) {
        self.timeout = nanos;
    }

    /// The deadline this match runs under: the regexp's own timeout when
    /// it has one, else the global `Regexp.timeout`, else none. CRuby
    /// consults them in that order.
    ///
    /// The guard must outlive the search — it is what the engine's
    /// interrupt hook reads — so every caller binds it to a local rather
    /// than dropping it on the spot.
    #[must_use = "the deadline only applies while the guard is alive"]
    fn deadline(&self) -> naraku_regex::DeadlineGuard {
        let nanos = match self.timeout {
            0 => REGEXP_GLOBAL_TIMEOUT.with(|t| t.get()),
            own => own,
        };
        naraku_regex::set_timeout(match nanos {
            0 => None,
            n => Some(std::time::Duration::from_nanos(n)),
        })
    }

    /// Whether a match of this regexp is bounded by the engine's match
    /// cache, and so runs in time linear in the subject length.
    ///
    /// This asks Onigmo, which walks the compiled program: the answer is
    /// about what the cache can memoize across, not about how the source
    /// is spelled. It is a property of the compiled pattern, so it is
    /// shared with every regexp in the cache entry.
    pub fn is_linear_time(&self) -> bool {
        self.regex.is_linear_time()
    }

    /// Whether the source encoding was pinned (`u`/`e`/`s`/`n`
    /// modifier set, or non-ASCII content in the source).
    pub fn fixed_encoding(&self) -> bool {
        self.fixed_encoding
    }

    /// True for any `RegexpInner` produced by the normal
    /// construction path; false for the empty placeholder
    /// returned by `Regexp.allocate`.
    pub fn initialized(&self) -> bool {
        self.flags.get() & Self::UNINITIALIZED == 0
    }

    /// What `Regexp.allocate` holds: no pattern. The empty one stands in
    /// for it, so whatever reads a pattern asks [`check`](Self::check)
    /// first.
    pub(crate) fn uninitialized() -> Self {
        let re = Self::with_option("", 0).expect("empty regexp compile cannot fail");
        re.flags.set(re.flags.get() | Self::UNINITIALIZED);
        re
    }

    /// CRuby's `rb_reg_check`: a TypeError for an uninitialized regexp.
    #[inline]
    pub(crate) fn check(&self) -> Result<()> {
        #[cold]
        #[inline(never)]
        fn uninitialized() -> MonorubyErr {
            MonorubyErr::typeerr("uninitialized Regexp")
        }
        if self.initialized() {
            Ok(())
        } else {
            Err(uninitialized())
        }
    }

    pub fn option(&self) -> u32 {
        let mut opt = self.regex.option();
        if self.noencoding.get().is_some() {
            opt |= Self::NOENCODING;
        }
        if self.fixed_encoding {
            // `Regexp#options` exposes FIXEDENCODING for a regexp whose
            // encoding is pinned (the `u`/`e`/`s` modifiers, or a source
            // with non-ASCII bytes). `raw_option`/`#==`/`#hash` are
            // unaffected — they intentionally ignore the encoding flags.
            opt |= Self::FIXEDENCODING;
        }
        opt
    }

    fn noencoding_state(noencoding: bool) -> std::cell::Cell<Option<Encoding>> {
        std::cell::Cell::new(noencoding.then_some(Encoding::UsAscii))
    }

    /// Whether a match of this regexp against *subject* is CRuby's
    /// "historical binary regexp match": a `/n` regexp on a String that is
    /// neither ASCII only nor BINARY. CRuby keeps the pattern compiled for
    /// the encoding it last met, and says so only when it compiles it
    /// again, so this is false for the next such String.
    pub(crate) fn reads_as_binary(&self, subject: &RStringInner) -> bool {
        let Some(last) = self.noencoding.get() else {
            return false;
        };
        let encoding = subject.encoding();
        let ascii_only = subject.is_ascii_only();
        if encoding == last || (ascii_only && last == Encoding::UsAscii) {
            return false;
        }
        self.noencoding.set(Some(encoding));
        !ascii_only && encoding != Encoding::Ascii8
    }

    /// Returns the raw onigmo option without Ruby encoding flags.
    pub fn raw_option(&self) -> u32 {
        self.regex.option()
    }

    /// What Onigmo compiles for a match on `subject` — the pattern
    /// bytes, options and codec that `find_spans` would run under — so
    /// the C API layer can build the same `regex_t` for an extension
    /// (`rb_reg_prepare_re`): the raw source under the subject's own
    /// codec when the subject is matched on its bytes, the UTF-8
    /// engine's expanded pattern otherwise. Checks the encodings as a
    /// match does.
    pub(crate) fn capi_compile_key(
        &self,
        store: &Store,
        subject: &RStringInner,
    ) -> Result<(&[u8], u32, OnigmoEncoding)> {
        crate::builtins::check_match_encoding(store, self, subject)?;
        Ok(match Self::native_codec_for(subject) {
            Some(enc) => (&self.source, self.regex.option(), enc),
            None => self.capi_engine_key(),
        })
    }

    /// [`Self::capi_compile_key`] for the regexp's own engine, with no
    /// subject in hand (`RREGEXP_PTR`).
    pub(crate) fn capi_engine_key(&self) -> (&[u8], u32, OnigmoEncoding) {
        let engine = &self.regex.engine;
        (engine.as_bytes(), engine.option(), engine.encoding())
    }

    pub fn option_string(&self) -> String {
        let mut res = String::new();
        let option = self.option();
        if option & naraku_regex::ONIG_OPTION_MULTILINE != 0 {
            res.push('m');
        }
        if option & naraku_regex::ONIG_OPTION_IGNORECASE != 0 {
            res.push('i');
        }
        if option & naraku_regex::ONIG_OPTION_EXTEND != 0 {
            res.push('x');
        }
        // CRuby's `Regexp#inspect` includes the `n` (NOENCODING /
        // ASCII-8BIT) flag but not `u`/`e`/`s` (which are normalised
        // away). Order is m-i-x-n.
        if option & Self::NOENCODING != 0 {
            res.push('n');
        }
        res
    }

    /// Escape `text` so the result can be embedded as a literal in
    /// a regex source. Mirrors CRuby's `Regexp.escape`/`Regexp.quote`,
    /// which extends the standard regex-meta set with `' '` (space)
    /// and `\t`/`\n`/`\r`/`\f`/`\v` whitespace so they survive
    /// unchanged when the result is later compiled with the `x`
    /// modifier. The `regex` crate's `escape` covers the meta set
    /// but skips whitespace, so we layer the whitespace handling on
    /// top.
    pub fn escape(text: &str) -> String {
        // SAFETY: `escape_bytes` only inserts ASCII backslashes
        // before ASCII metacharacters and passes every other byte
        // through unchanged, so a valid-UTF-8 input stays valid.
        String::from_utf8(Self::escape_bytes(text.as_bytes())).unwrap()
    }

    /// `rb_reg_quote` in the string's own encoding: a metacharacter is
    /// escaped as a character of that encoding (the backslash before a
    /// `[` in UTF-16 is two bytes), and a multibyte character is copied
    /// whole — a Shift_JIS one whose trail byte happens to be `[`
    /// included, where the byte-wise walk below would break it.
    pub fn escape_in(bytes: &[u8], enc: crate::value::Encoding) -> Vec<u8> {
        if !enc.is_wide() && crate::value::mbc_walker(enc).is_none() {
            // Single-byte encodings, and UTF-8, whose continuation
            // bytes are never ASCII: the byte walk is the character
            // walk.
            return Self::escape_bytes(bytes);
        }
        let put = |out: &mut Vec<u8>, c: u8| match crate::value::enc_mbcput(enc, c as u32) {
            Ok(b) => out.extend_from_slice(&b),
            Err(_) => out.push(c),
        };
        let mut out = Vec::with_capacity(bytes.len() + 8);
        let mut pos = 0;
        while pos < bytes.len() {
            let n = match crate::value::precise_mbclen(enc, bytes, pos) {
                PreciseLen::Char(n) => n,
                // A byte that starts no character is copied as it is
                // (`rb_enc_ascget` answers -1 and the walk moves on).
                _ => {
                    out.push(bytes[pos]);
                    pos += 1;
                    continue;
                }
            };
            let ch = &bytes[pos..pos + n];
            pos += n;
            let ascii = if enc.is_wide() {
                crate::value::enc_codepoint(enc, ch)
                    .filter(|&c| c < 0x80)
                    .map(|c| c as u8)
            } else if n == 1 && ch[0] < 0x80 {
                Some(ch[0])
            } else {
                None
            };
            let Some(b) = ascii else {
                out.extend_from_slice(ch);
                continue;
            };
            match b {
                b'[' | b']' | b'{' | b'}' | b'(' | b')' | b'|' | b'-' | b'*' | b'.'
                | b'\\' | b'?' | b'+' | b'^' | b'$' | b'#' | b' ' => {
                    put(&mut out, b'\\');
                    put(&mut out, b);
                }
                b'\n' => {
                    put(&mut out, b'\\');
                    put(&mut out, b'n');
                }
                b'\r' => {
                    put(&mut out, b'\\');
                    put(&mut out, b'r');
                }
                b'\x0c' => {
                    put(&mut out, b'\\');
                    put(&mut out, b'f');
                }
                b'\x0b' => {
                    put(&mut out, b'\\');
                    put(&mut out, b'v');
                }
                b'\t' => {
                    put(&mut out, b'\\');
                    put(&mut out, b't');
                }
                other => put(&mut out, other),
            }
        }
        out
    }

    /// Byte-wise `Regexp.escape` / `Regexp.quote`, mirroring CRuby's
    /// `rb_reg_quote`. Escapes the regex metacharacters with a
    /// backslash, rewrites the ASCII whitespace controls to their
    /// `\n` / `\t` … forms, and passes every other byte through
    /// verbatim — including bytes that don't form valid UTF-8, so it
    /// works on "broken" strings.
    pub fn escape_bytes(bytes: &[u8]) -> Vec<u8> {
        let mut out = Vec::with_capacity(bytes.len());
        for &b in bytes {
            match b {
                b'[' | b']' | b'{' | b'}' | b'(' | b')' | b'|' | b'-' | b'*' | b'.'
                | b'\\' | b'?' | b'+' | b'^' | b'$' | b'#' | b' ' => {
                    out.push(b'\\');
                    out.push(b);
                }
                b'\n' => out.extend_from_slice(b"\\n"),
                b'\r' => out.extend_from_slice(b"\\r"),
                b'\x0c' => out.extend_from_slice(b"\\f"),
                b'\x0b' => out.extend_from_slice(b"\\v"),
                b'\t' => out.extend_from_slice(b"\\t"),
                other => out.push(other),
            }
        }
        out
    }
}

/// The encoding `rb_enc_reg_error_desc` quotes a regexp source for:
/// `Encoding.default_internal`, else `default_external`. A character
/// it cannot show is escaped by value, so under a locale that is not
/// UTF-8 a UTF-8 source's `あ` is `\u3042` (#2248).
pub(crate) fn message_resenc() -> crate::value::Encoding {
    crate::vm::REGEXP_MESSAGE_RESENC
        .get()
        .unwrap_or(crate::value::Encoding::UTF8)
}

/// A UTF-8 regexp source as an error message quotes it: as
/// `rb_reg_expr_str` renders it against [`message_resenc`], so a bare
/// `/` takes a backslash and a non-ASCII character is escaped by value
/// unless the whole source can be shown as it is.
fn message_source(src: &str) -> String {
    String::from_utf8_lossy(&crate::builtins::string::regexp_source_desc_bytes(
        src.as_bytes(),
        crate::value::Encoding::UTF8,
        Some(message_resenc()),
    ))
    .into_owned()
}

/// The flag letters `rb_enc_reg_error_desc` appends to the source it
/// renders in an error message (`option_to_str`: `m`, `i`, `x`).
fn option_letters(option: u32) -> &'static str {
    let m = option & naraku_regex::ONIG_OPTION_MULTILINE != 0;
    let i = option & naraku_regex::ONIG_OPTION_IGNORECASE != 0;
    let x = option & naraku_regex::ONIG_OPTION_EXTEND != 0;
    match (m, i, x) {
        (false, false, false) => "",
        (true, false, false) => "m",
        (false, true, false) => "i",
        (false, false, true) => "x",
        (true, true, false) => "mi",
        (true, false, true) => "mx",
        (false, true, true) => "ix",
        (true, true, true) => "mix",
    }
}

/// Onigmo says "too short multibyte code string"
/// (`ONIGERR_TOO_SHORT_MULTI_BYTE_STRING`) about a lead byte with too
/// few trail bytes behind it. CRuby never lets that wording out, and
/// which of its own it uses depends on where the byte came from:
///
///   - Written **raw** in the source, `rb_reg_preprocess` walks the
///     pattern in its own encoding and refuses it before Onigmo is
///     reached at all — "invalid multibyte character". That is
///     `builtins::regexp::check_regexp_source_valid`, which runs ahead
///     of this.
///   - Written as a **`\xHH` escape**, preprocessing copies the escape
///     through and Onigmo is the one that finds the truncation. CRuby
///     renames it there: `read_escaped_byte` reports "too short escaped
///     multibyte character", which is what `Regexp.new("\\xa4"
///     .force_encoding("EUC-JP"))` raises.
///
/// Only the second reaches here, so that is the name to give it.
fn normalize_onigmo_message(msg: String) -> String {
    msg.replacen(
        "too short multibyte code string",
        "too short escaped multibyte character",
        1,
    )
}

/// Expand Ruby's `\u{XXXX}` / `\u{XX YY ZZ}` regex-literal escapes into the
/// forms Onigmo understands (`\uHHHH` for BMP, raw UTF-8 for supplementary).
///
/// Pre-validate the regex source for the escape-shape errors
/// CRuby surfaces with a `: /<source>/` suffix. Returns
/// the input unchanged on success — the caller still needs to
/// run `expand_unicode_braces` for the `\u{...}` rewrite.
///
/// Errors covered:
///   - **trailing backslash** (`\` at end-of-string with no
///     following char) → `"too short escape sequence: /\\/"`.
///   - **`\x` with 0 hex digits** (`\x` followed by nothing or by
///     a non-hex character) → `"invalid hex escape: /\\xY/"`.
fn pre_validate_regex(src: &str) -> Result<()> {
    let bytes = src.as_bytes();
    let mut i = 0;
    while i < bytes.len() {
        if bytes[i] != b'\\' {
            i += utf8_char_len(bytes[i]);
            continue;
        }
        // `\` at end-of-string. CRuby raises
        // "too short escape sequence: /<src>/".
        if i + 1 >= bytes.len() {
            return Err(MonorubyErr::regexerr(format!(
                "too short escape sequence: /{}/",
                message_source(src)
            )));
        }
        let next = bytes[i + 1];
        if next == b'x' {
            // `\x` must be followed by 1-2 hex digits. Onigmo
            // accepts even zero digits silently when the next
            // byte happens to terminate the regex; CRuby always
            // raises `invalid hex escape`. We only flag the
            // zero-digit case here (Onigmo handles 1-2 digit
            // prefixes correctly on its own).
            if i + 2 >= bytes.len() || !bytes[i + 2].is_ascii_hexdigit() {
                return Err(MonorubyErr::regexerr(format!(
                    "invalid hex escape: /{}/",
                    message_source(src)
                )));
            }
        }
        // Skip the `\` plus the escaped char.
        i += 2;
    }
    Ok(())
}

/// The name CRuby's error quotes for a `\p{` / `\P{` property that
/// does not close, or `None` when every one does.
///
/// Onigmo leaves such a property to its caller; CRuby's copy
/// (`fetch_char_property_to_ctype`) reads characters after the `{` (and
/// an optional `^`) until a `}`, and refuses the property when it meets
/// `(`, `)`, `{` or `|` first, or the end of the pattern. Its message
/// then quotes what lies between the start of the name and the last
/// character it fetched, that one excluded: `\p{Foo` is `{Fo}`, `\p{`
/// and `\p{L` are `{}` (#2254).
fn unclosed_property_name(bytes: &[u8], enc: crate::value::Encoding) -> Option<Vec<u8>> {
    // Most patterns have no property at all: no need to cut them up.
    if !bytes
        .windows(3)
        .any(|w| w[0] == b'\\' && (w[1] | 0x20) == b'p' && w[2] == b'{')
    {
        return None;
    }
    let pieces = crate::builtins::string::pattern_pieces(enc, bytes);
    let ascii = |k: usize| match pieces.get(k) {
        Some(&(s, 1, true)) => Some(bytes[s]),
        _ => None,
    };
    let mut k = 0;
    while k < pieces.len() {
        if ascii(k) != Some(b'\\') {
            k += 1;
            continue;
        }
        if !matches!(ascii(k + 1), Some(b'p' | b'P')) || ascii(k + 2) != Some(b'{') {
            // A backslash makes the next character literal.
            k += 2;
            continue;
        }
        let mut j = k + 3;
        if ascii(j) == Some(b'^') {
            j += 1;
        }
        let start = pieces.get(j).map_or(bytes.len(), |p| p.0);
        let mut prev = start;
        loop {
            let Some(&(s, _, _)) = pieces.get(j) else {
                return Some(bytes[start..prev].to_vec());
            };
            prev = s;
            match ascii(j) {
                Some(b'}') => break,
                Some(b'(' | b')' | b'{' | b'|') => return Some(bytes[start..s].to_vec()),
                _ => j += 1,
            }
        }
        k = j + 1;
    }
    None
}

/// The RegexpError for a property [`unclosed_property_name`] refuses,
/// with the source as `desc` renders it.
fn unclosed_property_error(name: &[u8], desc: &[u8], option: u32) -> MonorubyErr {
    MonorubyErr::regexerr(format!(
        "invalid character property name {{{}}}: /{}/{}",
        String::from_utf8_lossy(name),
        String::from_utf8_lossy(desc),
        option_letters(option)
    ))
}

/// What CRuby's `rb_reg_preprocess` makes of a regexp source: the
/// pattern handed to Onigmo (`buf`) and the encoding the source's
/// content pins the regexp to (`fixed`, `None` when it leaves it open).
pub(crate) struct RegPreprocessed {
    pub buf: Vec<u8>,
    pub fixed: Option<crate::value::Encoding>,
}

/// `rb_reg_preprocess` (`unescape_nonascii` and its helpers in re.c),
/// ported as it stands: walk `source` in `enc` and
///
///   - copy a raw non-ASCII character through, pinning `enc` — so does
///     a `\` followed by a multibyte character; a `\` followed by a
///     single high byte of a single-byte encoding is an ordinary
///     escaped character and pins nothing;
///   - read a byte escape that spells a non-ASCII byte (`\xHH`, an
///     octal escape above `\177`, `\0…`, `\cX`, `\C-X`, `\M-X`) together
///     with the byte escapes after it, in any mix, as one character of
///     `enc`, and write that character raw (Onigmo under a multibyte
///     codec reads the escapes as one only when it sees the bytes),
///     pinning `enc`; an ASCII byte is written `\xHH`;
///   - rewrite a `\u` escape: an ASCII codepoint as `\xHH`, any other as
///     raw UTF-8, pinning UTF-8;
///   - note a `\p` / `\P` property, which pins `enc` once the walk ends
///     with nothing else pinned;
///   - drop comments — an extended-mode `# …` line and `(?#…)` — without
///     reading their escapes (only a raw non-ASCII byte in one, in a
///     UTF-8 source, pins UTF-8).
///
/// A UTF-16 / UTF-32 source is pinned to its encoding and returned as
/// is: monoruby compiles it under its own codec unchanged. Errors are
/// CRuby's bare messages; the caller appends the `: /src/` part.
pub(crate) fn reg_preprocess(
    source: &[u8],
    enc: crate::value::Encoding,
    extended: bool,
) -> std::result::Result<RegPreprocessed, &'static str> {
    if !enc.is_ascii_compatible() {
        return Ok(RegPreprocessed {
            buf: source.to_vec(),
            fixed: Some(enc),
        });
    }
    let mut pre = Preprocess {
        src: source,
        enc,
        buf: Vec::with_capacity(source.len()),
        fixed: None,
        has_property: false,
    };
    let mut p = 0;
    pre.unescape_nonascii(&mut p, extended, false)?;
    let Preprocess {
        buf,
        mut fixed,
        has_property,
        ..
    } = pre;
    if has_property && fixed.is_none() {
        fixed = Some(enc);
    }
    Ok(RegPreprocessed { buf, fixed })
}

/// The encoding [`reg_preprocess`] pins `source` to. A source it
/// refuses falls back to its raw bytes (any byte above `0x7F` pins
/// `enc`): whoever compiles it reports the error.
pub(crate) fn reg_content_fixed_encoding(
    source: &[u8],
    enc: crate::value::Encoding,
    extended: bool,
) -> Option<crate::value::Encoding> {
    match reg_preprocess(source, enc, extended) {
        Ok(pre) => pre.fixed,
        Err(_) => (!source.is_ascii()).then_some(enc),
    }
}

struct Preprocess<'a> {
    src: &'a [u8],
    enc: crate::value::Encoding,
    buf: Vec<u8>,
    fixed: Option<crate::value::Encoding>,
    has_property: bool,
}

type PreResult<T> = std::result::Result<T, &'static str>;

impl Preprocess<'_> {
    /// `rb_enc_precise_mbclen` at `p`, as the width of a found character.
    fn char_len(&self, p: usize) -> PreResult<usize> {
        // An ASCII byte is a character of its own in every
        // ASCII-compatible encoding (the only kind walked here).
        if self.src.get(p).is_some_and(|b| b.is_ascii()) {
            return Ok(1);
        }
        match crate::value::precise_mbclen(self.enc, self.src, p) {
            super::string::PreciseLen::Char(n) => Ok(n),
            _ => Err("invalid multibyte character"),
        }
    }

    /// Pin `enc` (`*encp = enc`), or refuse when something else is
    /// pinned already.
    fn pin(&mut self, enc: crate::value::Encoding, msg: &'static str) -> PreResult<()> {
        match self.fixed {
            None => {
                self.fixed = Some(enc);
                Ok(())
            }
            Some(e) if e == enc => Ok(()),
            Some(_) => Err(msg),
        }
    }

    fn is_utf8(&self) -> bool {
        self.enc == crate::value::Encoding::UTF8
    }

    /// `unescape_nonascii0`. With `recurse`, the walk is the body of a
    /// `(?x:…)` / `(?-x:…)` group and returns after its `)`.
    fn unescape_nonascii(&mut self, pp: &mut usize, mut extended: bool, recurse: bool) -> PreResult<()> {
        let src = self.src;
        let end = src.len();
        let mut p = *pp;
        let mut in_char_class = 0usize;
        let mut parens = 1usize;
        while p < end {
            let chlen = self.char_len(p)?;
            if chlen > 1 || src[p] & 0x80 != 0 {
                self.buf.extend_from_slice(&src[p..p + chlen]);
                p += chlen;
                self.pin(self.enc, "non ASCII character in UTF-8 regexp")?;
                continue;
            }
            let c = src[p];
            p += 1;
            match c {
                b'\\' => {
                    if p == end {
                        return Err("too short escape sequence");
                    }
                    let chlen = self.char_len(p)?;
                    if chlen > 1 {
                        // The backslash goes with the character.
                        self.buf.extend_from_slice(&src[p - 1..p + chlen]);
                        p += chlen;
                        self.pin(self.enc, "non ASCII character in UTF-8 regexp")?;
                        continue;
                    }
                    let c = src[p];
                    p += 1;
                    match c {
                        // A backreference or a 7-bit octal escape: kept as
                        // written (re-escaping could break a backreference).
                        b'1'..=b'7' if scan_oct(src, p - 1, 3).0 <= 0o177 => {
                            self.buf.extend_from_slice(&[b'\\', c]);
                        }
                        b'0'..=b'7' | b'x' | b'c' | b'C' | b'M' => {
                            p -= 2;
                            if self.enc == crate::value::Encoding::UsAscii {
                                let pbeg = p;
                                read_escaped_byte(src, &mut p)?;
                                self.buf.extend_from_slice(&src[pbeg..p]);
                            } else {
                                self.unescape_escaped_nonascii(&mut p)?;
                            }
                        }
                        b'u' => {
                            if p == end {
                                return Err("too short escape sequence");
                            }
                            if src[p] == b'{' {
                                p += 1;
                                self.unescape_unicode_list(&mut p)?;
                                if p == end || src[p] != b'}' {
                                    return Err("invalid Unicode list");
                                }
                                p += 1;
                            } else {
                                self.unescape_unicode_bmp(&mut p)?;
                            }
                        }
                        b'p' | b'P' => {
                            if self.fixed.is_none() {
                                self.has_property = true;
                            }
                            self.buf.extend_from_slice(&[b'\\', c]);
                        }
                        _ => self.buf.extend_from_slice(&[b'\\', c]),
                    }
                }
                b'#' if extended && in_char_class == 0 => {
                    // A comment to the end of the line, dropped unread.
                    while p < end {
                        let c = src[p];
                        p += 1;
                        if c == b'\n' {
                            break;
                        }
                        if c & 0x80 != 0 && self.fixed.is_none() && self.is_utf8() {
                            self.fixed = Some(self.enc);
                        }
                    }
                }
                b'[' => {
                    in_char_class += 1;
                    self.buf.push(c);
                }
                b']' => {
                    in_char_class = in_char_class.saturating_sub(1);
                    self.buf.push(c);
                }
                b')' => {
                    self.buf.push(c);
                    if in_char_class == 0 && recurse {
                        parens -= 1;
                        if parens == 0 {
                            *pp = p;
                            return Ok(());
                        }
                    }
                }
                b'(' if in_char_class == 0 && p + 1 < end && src[p] == b'?' => {
                    if src[p + 1] == b'#' {
                        // `(?#…)`: a comment in any pattern, dropped unread.
                        let orig_p = p;
                        let mut cont = true;
                        while cont && p < end {
                            let c = src[p];
                            p += 1;
                            match c {
                                b')' => cont = false,
                                b'\\' => p += self.char_len(p)?,
                                c if c & 0x80 != 0 => {
                                    if self.fixed.is_none() && self.is_utf8() {
                                        self.fixed = Some(self.enc);
                                    }
                                    p -= 1;
                                    p += self.char_len(p)?;
                                }
                                _ => {}
                            }
                        }
                        if cont {
                            // Unterminated: left for Onigmo to refuse.
                            p = orig_p;
                            self.buf.push(b'(');
                        }
                        continue;
                    }
                    // `(?x…:` / `(?-x…:` changes the extended flag for the
                    // group's body, `(?x…)` / `(?-x…)` for the rest of this
                    // one.
                    if recurse {
                        parens += 1;
                    }
                    let mut invert = false;
                    let mut local_extend = 0i8;
                    let mut recursed = false;
                    let mut s = p + 1;
                    while s < end {
                        match src[s] {
                            b'x' => local_extend = if invert { -1 } else { 1 },
                            b'-' => invert = true,
                            d @ (b':' | b')') => {
                                if local_extend == 0
                                    || (local_extend == -1 && !extended)
                                    || (local_extend == 1 && extended)
                                {
                                    // No change to the extended flag.
                                    break;
                                }
                                if d == b')' {
                                    extended = local_extend == 1;
                                    break;
                                }
                                self.buf.push(c);
                                self.unescape_nonascii(&mut p, local_extend == 1, true)?;
                                recursed = true;
                                break;
                            }
                            // Other option letters.
                            b'i' | b'm' | b'a' | b'd' | b'u' => {}
                            _ => break,
                        }
                        s += 1;
                    }
                    if recursed {
                        continue;
                    }
                    self.buf.push(c);
                }
                b'(' => {
                    if in_char_class == 0 && recurse {
                        parens += 1;
                    }
                    self.buf.push(c);
                }
                _ => self.buf.push(c),
            }
        }
        if recurse {
            *pp = p;
        }
        Ok(())
    }

    /// `unescape_escaped_nonascii`: the byte escapes at `p` read as one
    /// character of `enc`.
    fn unescape_escaped_nonascii(&mut self, pp: &mut usize) -> PreResult<()> {
        let src = self.src;
        let mut p = *pp;
        let maxlen = match super::string::mbc_walker(self.enc) {
            Some((max, _)) => max,
            None if matches!(self.enc, crate::value::Encoding::Utf8(_)) => 4,
            None => 1,
        };
        let mut area = vec![read_escaped_byte(src, &mut p)?];
        while area.len() < maxlen
            && matches!(
                crate::value::precise_mbclen(self.enc, &area, 0),
                super::string::PreciseLen::NeedMore
            )
        {
            area.push(read_escaped_byte(src, &mut p)?);
        }
        if matches!(
            crate::value::precise_mbclen(self.enc, &area, 0),
            super::string::PreciseLen::Invalid
        ) {
            return Err("invalid multibyte escape");
        }
        if area.len() > 1 || area[0] & 0x80 != 0 {
            self.buf.extend_from_slice(&area);
            self.pin(self.enc, "escaped non ASCII character in UTF-8 regexp")?;
        } else {
            push_hex_escape(&mut self.buf, area[0]);
        }
        *pp = p;
        Ok(())
    }

    /// `append_utf8`.
    fn append_utf8(&mut self, cp: u64) -> PreResult<()> {
        if (0xd800..=0xdfff).contains(&cp) || cp > 0x10ffff {
            return Err("invalid Unicode range");
        }
        if cp < 0x80 {
            push_hex_escape(&mut self.buf, cp as u8);
            return Ok(());
        }
        // A scalar value: the range was checked above.
        let ch = char::from_u32(cp as u32).unwrap();
        let mut utf8 = [0u8; 4];
        self.buf.extend_from_slice(ch.encode_utf8(&mut utf8).as_bytes());
        self.pin(crate::value::Encoding::UTF8, "UTF-8 character in non UTF-8 regexp")
    }

    /// `unescape_unicode_list`: the codepoints of `\u{…}`, from just
    /// after the `{` up to (not including) the `}`.
    fn unescape_unicode_list(&mut self, pp: &mut usize) -> PreResult<()> {
        let src = self.src;
        let is_space = |b: u8| matches!(b, b' ' | b'\t' | b'\n' | 0x0b | 0x0c | b'\r');
        let mut p = *pp;
        let mut any = false;
        while p < src.len() && is_space(src[p]) {
            p += 1;
        }
        loop {
            let (code, len) = scan_hex(src, p, usize::MAX);
            if len == 0 {
                break;
            }
            if len > 6 {
                return Err("invalid Unicode range");
            }
            p += len;
            self.append_utf8(code)?;
            any = true;
            while p < src.len() && is_space(src[p]) {
                p += 1;
            }
        }
        if !any {
            return Err("invalid Unicode list");
        }
        *pp = p;
        Ok(())
    }

    /// `unescape_unicode_bmp`: the four digits of `\uHHHH`.
    fn unescape_unicode_bmp(&mut self, pp: &mut usize) -> PreResult<()> {
        let (code, len) = scan_hex(self.src, *pp, 4);
        if len != 4 {
            return Err("invalid Unicode escape");
        }
        self.append_utf8(code)?;
        *pp += 4;
        Ok(())
    }
}

/// `\xHH`, as `unescape_escaped_nonascii` / `append_utf8` write an ASCII
/// byte (`"\\x%02X"`).
fn push_hex_escape(buf: &mut Vec<u8>, b: u8) {
    const HEX: &[u8; 16] = b"0123456789ABCDEF";
    buf.extend_from_slice(&[b'\\', b'x', HEX[(b >> 4) as usize], HEX[(b & 0xf) as usize]]);
}

/// `ruby_scan_hex` over at most `max` bytes from `p`: the value and the
/// number of digits read.
fn scan_hex(src: &[u8], p: usize, max: usize) -> (u64, usize) {
    let mut val: u64 = 0;
    let mut len = 0;
    while len < max
        && let Some(d) = src.get(p + len).and_then(|b| (*b as char).to_digit(16))
    {
        val = val.saturating_mul(16).saturating_add(d as u64);
        len += 1;
    }
    (val, len)
}

/// `ruby_scan_oct` over at most `max` bytes from `p`.
fn scan_oct(src: &[u8], p: usize, max: usize) -> (u32, usize) {
    let mut val = 0;
    let mut len = 0;
    while len < max && let Some(&b @ b'0'..=b'7') = src.get(p + len) {
        val = val * 8 + (b - b'0') as u32;
        len += 1;
    }
    (val, len)
}

/// `read_escaped_byte`: the byte the escape at `p` (its `\`) spells.
fn read_escaped_byte(src: &[u8], pp: &mut usize) -> PreResult<u8> {
    let end = src.len();
    let mut p = *pp;
    if p == end || src[p] != b'\\' {
        return Err("too short escaped multibyte character");
    }
    p += 1;
    let mut meta = false;
    let mut ctrl = false;
    let code: u32 = loop {
        if p == end {
            return Err("too short escape sequence");
        }
        let c = src[p];
        p += 1;
        match c {
            b'\\' => break b'\\' as u32,
            b'n' => break b'\n' as u32,
            b't' => break b'\t' as u32,
            b'r' => break b'\r' as u32,
            b'f' => break 0x0c,
            b'v' => break 0x0b,
            b'a' => break 0x07,
            b'e' => break 0x1b,
            b'0'..=b'7' => {
                let (val, len) = scan_oct(src, p - 1, 3);
                p += len - 1;
                break val;
            }
            b'x' => {
                let (val, len) = scan_hex(src, p, 2);
                if len < 1 {
                    return Err("invalid hex escape");
                }
                p += len;
                break val as u32;
            }
            b'M' => {
                if meta {
                    return Err("duplicate meta escape");
                }
                meta = true;
                if p + 1 < end && src[p] == b'-' && src[p + 1] & 0x80 == 0 {
                    p += 1;
                    if src[p] == b'\\' {
                        p += 1;
                        continue;
                    }
                    p += 1;
                    break src[p - 1] as u32;
                }
                return Err("too short meta escape");
            }
            b'C' | b'c' => {
                if c == b'C' {
                    if p == end || src[p] != b'-' {
                        return Err("too short control escape");
                    }
                    p += 1;
                }
                if ctrl {
                    return Err("duplicate control escape");
                }
                ctrl = true;
                if p < end && src[p] & 0x80 == 0 {
                    if src[p] == b'\\' {
                        p += 1;
                        continue;
                    }
                    p += 1;
                    break src[p - 1] as u32;
                }
                return Err("too short control escape");
            }
            _ => return Err("unexpected escape sequence"),
        }
    };
    if code > 0xff {
        return Err("invalid escape code");
    }
    let mut code = code as u8;
    if ctrl {
        code &= 0x1f;
    }
    if meta {
        code |= 0x80;
    }
    *pp = p;
    Ok(code)
}

/// Onigmo's `\u` handler only accepts exactly four hex digits, so the
/// Ruby-level brace form must be normalized before the source is handed off.
/// Leaves every other escape (including `\\u{...}`) untouched.
fn expand_unicode_braces(src: &str) -> Result<String> {
    if !src.contains("\\u") {
        return Ok(src.to_string());
    }
    let bytes = src.as_bytes();
    let mut out = String::with_capacity(src.len());
    let mut i = 0;
    while i < bytes.len() {
        if bytes[i] == b'\\' {
            if i + 2 < bytes.len() && bytes[i + 1] == b'u' && bytes[i + 2] == b'{' {
                let content_start = i + 3;
                if let Some(rel_end) = bytes[content_start..].iter().position(|&b| b == b'}') {
                    let content = std::str::from_utf8(&bytes[content_start..content_start + rel_end])
                        .map_err(|_| MonorubyErr::regexerr("invalid utf-8 in \\u{...}"))?;
                    let raw =
                        std::str::from_utf8(&bytes[i..content_start + rel_end + 1]).unwrap_or("");
                    let mut buf = String::new();
                    let mut empty = true;
                    let mut bad_token: Option<&str> = None;
                    let mut out_of_range: Option<&str> = None;
                    for tok in content.split_ascii_whitespace() {
                        empty = false;
                        if tok.is_empty() || !tok.bytes().all(|b| b.is_ascii_hexdigit()) {
                            bad_token = Some(tok);
                            break;
                        }
                        if tok.len() > 6 {
                            out_of_range = Some(tok);
                            break;
                        }
                        match u32::from_str_radix(tok, 16) {
                            // A surrogate names no character, so CRuby
                            // refuses it the same way it refuses one
                            // past `U+10FFFF` (#1522).
                            Ok(0xd800..=0xdfff) => {
                                out_of_range = Some(tok);
                                break;
                            }
                            Ok(cp) if cp <= 0x10FFFF => {
                                if cp <= 0xFFFF {
                                    use std::fmt::Write;
                                    let _ = write!(buf, "\\u{:04X}", cp);
                                } else if let Some(ch) = char::from_u32(cp) {
                                    buf.push(ch);
                                } else {
                                    out_of_range = Some(tok);
                                    break;
                                }
                            }
                            _ => {
                                out_of_range = Some(tok);
                                break;
                            }
                        }
                    }
                    if bad_token.is_none() && out_of_range.is_none() && !empty {
                        out.push_str(&buf);
                        i = content_start + rel_end + 1;
                        continue;
                    }
                    // Match CRuby's error wording so spec tests
                    // that pattern-match the message pass:
                    //   - empty / non-hex digits → "invalid Unicode list"
                    //   - codepoint > 0x10FFFF or >6 hex digits →
                    //     "invalid Unicode range"
                    let kind = if out_of_range.is_some() {
                        "invalid Unicode range"
                    } else {
                        "invalid Unicode list"
                    };
                    return Err(MonorubyErr::regexerr(format!("{kind}: /{raw}/")));
                }
                return Err(MonorubyErr::regexerr(format!(
                    "invalid Unicode list: /{}/",
                    std::str::from_utf8(&bytes[i..]).unwrap_or("\\u{")
                )));
            }
            // `\uXXXX` (no braces): CRuby requires *exactly* four hex
            // digits and raises `invalid Unicode escape: /\uXYZ/`
            // when fewer are present (or `\u` is followed by a non-
            // hex char). Onigmo would otherwise accept the prefix
            // and silently mis-parse the regex, so we surface the
            // error before handing the pattern over.
            if i + 1 < bytes.len() && bytes[i + 1] == b'u' {
                let after_u = i + 2;
                let hex_end = bytes[after_u..]
                    .iter()
                    .take(4)
                    .take_while(|b| b.is_ascii_hexdigit())
                    .count();
                if hex_end < 4 {
                    let frag_end = (after_u + hex_end).min(bytes.len());
                    let frag = std::str::from_utf8(&bytes[i..frag_end]).unwrap_or("\\u");
                    return Err(MonorubyErr::regexerr(format!(
                        "invalid Unicode escape: /{frag}/"
                    )));
                }
                // Four digits that name a surrogate name no character,
                // as in the braced form above (#1522).
                if let Ok(cp) = u32::from_str_radix(&src[after_u..after_u + 4], 16)
                    && (0xd800..=0xdfff).contains(&cp)
                {
                    return Err(MonorubyErr::regexerr(format!(
                        "invalid Unicode range: /{src}/"
                    )));
                }
                // Fall through: 4 valid hex digits, copy through to
                // Onigmo verbatim.
            }
            // Copy the backslash and the following character (if any) verbatim
            // so standard escapes (e.g. `\\`, `\n`, `\x{...}`) survive the rewrite untouched.
            out.push('\\');
            i += 1;
            if i < bytes.len() {
                let ch_len = utf8_char_len(bytes[i]);
                out.push_str(&src[i..i + ch_len]);
                i += ch_len;
            }
            continue;
        }
        // Copy one UTF-8 scalar verbatim.
        let ch_len = utf8_char_len(bytes[i]);
        out.push_str(&src[i..i + ch_len]);
        i += ch_len;
    }
    Ok(out)
}

/// Resolve the declared (CRuby-visible) encoding for a regex
/// from its source bytes, options, and optional `kcode` flag.
/// Returns `(encoding, fixed_encoding)`.
///
/// CRuby's resolution order:
///   1. `n` modifier or `NOENCODING` flag → BINARY (fixed).
///   2. `u`/`e`/`s` modifier → UTF-8 / EUC-JP / Windows-31J (fixed).
///   3. `FIXEDENCODING` flag → keep the source encoding, pinned.
///   4. The content pins an encoding (`content_fixed`, from
///      [`reg_content_fixed_encoding`]: a non-ASCII character, raw or
///      spelled by byte escapes, or a `\p{…}` → the source's encoding;
///      a non-ASCII `\u` escape → UTF-8; comments pin nothing) → that
///      encoding, pinned.
///   5. Otherwise (pure 7-bit content, no modifier) → `US-ASCII`,
///      *not* pinned. Such regexps freely combine with strings
///      of any ASCII-compatible encoding.
pub(crate) fn resolve_declared_encoding(
    source: &[u8],
    option: u32,
    kcode: Option<u32>,
    source_encoding: Option<crate::value::Encoding>,
    content_fixed: Option<crate::value::Encoding>,
) -> (crate::value::Encoding, bool) {
    use crate::value::Encoding;
    // Non-ASCII is decided on the *raw source* bytes (which may be
    // non-UTF-8, e.g. a Shift_JIS pattern), not the escaped UTF-8 view
    // the matching engine sees.
    let has_non_ascii = !source.is_ascii();
    if option & RegexpInner::NOENCODING != 0 {
        // `/.../n` (NOENCODING): BINARY when the source carries
        // non-ASCII content — either raw bytes >= 0x80 or a `\xHH`
        // escape decoding to one (`/\xc2\xa1/n` is BINARY) — US-ASCII
        // otherwise. CRuby's regex parser only pins to ASCII-8BIT when
        // there's actual binary content; pure-ASCII patterns stay
        // re-tag-free.
        if has_non_ascii || has_non_ascii_hex_escape(source) {
            return (Encoding::Ascii8, true);
        }
        return (Encoding::UsAscii, false);
    }
    if let Some(kc) = kcode {
        let enc = if kc & RegexpInner::KCODE_UTF8 != 0 {
            Encoding::UTF8
        } else if kc & RegexpInner::KCODE_EUCJP != 0 {
            Encoding::EUC_JP
        } else if kc & RegexpInner::KCODE_SJIS != 0 {
            // CRuby's `/.../s` modifier sets Windows-31J (CP932),
            // not canonical Shift_JIS. Use Sjis(1) so that
            // `/abc/s.encoding.name == "Windows-31J"`.
            Encoding::Sjis(1)
        } else {
            // Bit set but unknown — fall through to source-encoding logic.
            return source_encoding_fallback(source_encoding, content_fixed, option);
        };
        return (enc, true);
    }
    source_encoding_fallback(source_encoding, content_fixed, option)
}

/// Steps 3–5 of [`resolve_declared_encoding`]. `content_fixed` is what
/// the source's content pins ([`reg_content_fixed_encoding`]): its own
/// encoding for a non-ASCII character, raw or escaped, or a `\p{…}`;
/// UTF-8 for a non-ASCII `\u` escape. As in `rb_reg_initialize`, that
/// wins over the source string's encoding.
fn source_encoding_fallback(
    source_encoding: Option<crate::value::Encoding>,
    content_fixed: Option<crate::value::Encoding>,
    option: u32,
) -> (crate::value::Encoding, bool) {
    use crate::value::Encoding;
    let fixed_flag = option & RegexpInner::FIXEDENCODING != 0;
    if let Some(enc) = content_fixed {
        return (enc, true);
    }
    match source_encoding {
        // An ASCII-incompatible source encoding (UTF-16/32) is pinned
        // even when the content is all 7-bit: such a string can never be
        // re-interpreted as US-ASCII.
        Some(src) if !src.is_ascii_compatible() => (src, true),
        Some(src) if fixed_flag => (src, true),
        Some(_) => (Encoding::UsAscii, false),
        None => (Encoding::UsAscii, fixed_flag),
    }
}

/// Scan `source` for a `\xHH` hexadecimal escape whose byte value is
/// non-ASCII (>= 0x80), e.g. `\xc2` or `\xFF`. Used by the `/.../n`
/// (NOENCODING) path to pin the encoding to BINARY when the pattern
/// embeds high bytes via escapes (`/\xc2\xa1/n.encoding == BINARY`).
/// A literal escaped backslash (`\\`) is skipped so `\\xFF` is not
/// mistaken for a high-byte escape.
pub(crate) fn has_non_ascii_hex_escape(source: &[u8]) -> bool {
    let mut i = 0;
    while i + 1 < source.len() {
        if source[i] != b'\\' {
            i += 1;
            continue;
        }
        match source[i + 1] {
            b'x' => {
                let mut j = i + 2;
                let mut val: u32 = 0;
                let mut n = 0;
                while j < source.len() && n < 2 && source[j].is_ascii_hexdigit() {
                    val = val * 16 + (source[j] as char).to_digit(16).unwrap();
                    j += 1;
                    n += 1;
                }
                if n > 0 && val >= 0x80 {
                    return true;
                }
                i = j;
            }
            // Any other escaped char (incl. `\\`) consumes both bytes,
            // so an escaped backslash can't start a spurious `\x`.
            _ => i += 2,
        }
    }
    false
}

/// The encoding one piece of an interpolated Regexp source pins the
/// whole pattern to, as CRuby's `rb_reg_preprocess` reports it per piece
/// (`fixed_enc`) inside `rb_reg_preprocess_dregexp`: an
/// ASCII-incompatible encoding always, else what the piece's content
/// pins ([`reg_content_fixed_encoding`]: its own encoding for non-ASCII
/// text, raw or spelled by byte escapes, or a `\p{…}`; UTF-8 for a `\u`
/// escape of a non-ASCII codepoint). `None` for a piece that leaves the
/// encoding open (7-bit text, ASCII escapes, comments).
///
/// Malformed escapes are not judged here: the source is compiled as a
/// whole afterwards, which refuses them with the usual messages.
pub(crate) fn dregexp_fixed_encoding(
    bytes: &[u8],
    enc: crate::value::Encoding,
    extended: bool,
) -> Option<crate::value::Encoding> {
    if !enc.is_ascii_compatible() {
        return Some(enc);
    }
    reg_content_fixed_encoding(bytes, enc, extended)
}

/// Whether `src` has a backslash escape whose letter is one of `letters`
/// (`\\` pairs are stepped over, so an escaped backslash before a `p`
/// does not count).
fn has_escape(src: &[u8], letters: &[u8]) -> bool {
    let mut i = 0;
    while i + 1 < src.len() {
        if src[i] == b'\\' {
            if letters.contains(&src[i + 1]) {
                return true;
            }
            i += 2;
        } else {
            i += 1;
        }
    }
    false
}

fn utf8_char_len(b: u8) -> usize {
    if b < 0x80 {
        1
    } else if b < 0xC0 {
        1 // continuation byte (should not be seen as a leader, but avoid panic)
    } else if b < 0xE0 {
        2
    } else if b < 0xF0 {
        3
    } else {
        4
    }
}

impl RegexpInner {

    /// Take (and clear) the compile-time diagnostics queued by regexp
    /// constructions on this thread, each prefixed with *location*
    /// (`"file:line"`: the literal, or the `Regexp.new` call) as CRuby's
    /// `rb_reg_warn` prefixes it, and paired with whether it is
    /// verbose-only.
    ///
    /// CRuby routes them through `rb_warn`, but Onigmo itself gates
    /// two of them on `RTEST(ruby_verbose)` (`CC_DUP_WARN`'s duplicated
    /// range and `UNKNOWN_ESC_WARN`'s unknown escape), so those are
    /// verbose-only: `-w` / `$VERBOSE = true` shows them, the default
    /// does not. The rest — "without escape", a `\p` with no property
    /// name, an invalid back reference or subexp call, the nested
    /// repeats — are not gated and print by default (#2259).
    pub fn drain_pending_warnings(location: Option<&str>) -> Vec<(String, bool)> {
        PENDING_REGEXP_WARNINGS
            .with(|w| std::mem::take(&mut *w.borrow_mut()))
            .into_iter()
            .map(|m| {
                let verbose_only = m.starts_with("warning: character class has duplicated range")
                    || m.starts_with("warning: Unknown escape ");
                let m = match location {
                    Some(loc) => format!("{loc}: {m}"),
                    None => m,
                };
                (m, verbose_only)
            })
            .collect()
    }

    /// Whether a regexp construction on this thread queued a diagnostic
    /// that has not been drained yet.
    pub fn has_pending_warnings() -> bool {
        PENDING_REGEXP_WARNINGS.with(|w| !w.borrow().is_empty())
    }

    /// Create `RegexpInfo` from `escaped_str` escaping all meta characters.
    pub fn from_escaped(text: &str) -> Result<Self> {
        RegexpInner::with_option_and_encoding(Self::escape(text), 0, OnigmoEncoding::UTF8)
    }

    /// Create `RegexpInfo` from `reg_str` with `option`. Defaults
    /// to a UTF-8-tagged regex.
    pub fn with_option(reg_str: impl Into<String>, option: u32) -> Result<Self> {
        Self::with_option_and_encoding(reg_str, option, OnigmoEncoding::UTF8)
    }

    /// Create `RegexpInfo` from `reg_str` with `option` and the given
    /// matching engine. The declared (CRuby-visible) encoding is
    /// inferred from the source content alone:
    ///   - `OnigmoEncoding::ASCII` → BINARY (with non-ASCII bytes)
    ///     or US-ASCII (purely 7-bit).
    ///   - `OnigmoEncoding::UTF8` → UTF-8 (with non-ASCII bytes) or
    ///     US-ASCII (purely 7-bit).
    ///
    /// Callers that need the richer "modifier-pinned encoding"
    /// behaviour (`/.../e` → EUC-JP, `/.../s` → Shift_JIS, etc.)
    /// should go through `with_option_kcode` instead.
    pub fn with_option_and_encoding(
        reg_str: impl Into<String>,
        option: u32,
        encoding: OnigmoEncoding,
    ) -> Result<Self> {
        Self::with_option_kcode(reg_str, option, encoding, None, None)
    }

    /// Full-fidelity construction. `kcode` is the
    /// `KCODE_UTF8`/`KCODE_EUCJP`/`KCODE_SJIS` bit set by an
    /// explicit `n`/`u`/`e`/`s` modifier (or a corresponding string-
    /// flag arg to `Regexp.new`); `source_encoding` is the
    /// encoding tag of the source-string the user passed in, used
    /// when no kcode modifier is set and we fall back to the
    /// source's encoding for non-ASCII content.
    pub fn with_option_kcode(
        reg_str: impl Into<String>,
        option: u32,
        encoding: OnigmoEncoding,
        kcode: Option<u32>,
        source_encoding: Option<crate::value::Encoding>,
    ) -> Result<Self> {
        Self::with_option_kcode_source(reg_str, option, encoding, kcode, source_encoding, None)
    }

    /// As [`with_option_kcode`](Self::with_option_kcode) but with an
    /// explicit raw `source` byte sequence (CRuby `Regexp#source`).
    /// When `None`, the source is taken from `reg_str`'s bytes (the
    /// common case — a UTF-8/ASCII pattern that *is* its own source).
    /// `Regexp.new` on a non-UTF-8 String passes the original bytes here
    /// so they survive instead of being escaped away.
    pub fn with_option_kcode_source(
        reg_str: impl Into<String>,
        option: u32,
        encoding: OnigmoEncoding,
        kcode: Option<u32>,
        source_encoding: Option<crate::value::Encoding>,
        source: Option<Vec<u8>>,
    ) -> Result<Self> {
        Self::with_preprocessed(reg_str, option, encoding, kcode, source_encoding, source, None)
    }

    /// [`with_option_kcode_source`](Self::with_option_kcode_source) for a
    /// caller that has run [`reg_preprocess`] on `source` already, in
    /// `source_encoding` under `option`'s extended flag (`pre`), so the
    /// walk is not repeated.
    pub(crate) fn with_preprocessed(
        reg_str: impl Into<String>,
        option: u32,
        encoding: OnigmoEncoding,
        kcode: Option<u32>,
        source_encoding: Option<crate::value::Encoding>,
        source: Option<Vec<u8>>,
        pre: Option<RegPreprocessed>,
    ) -> Result<Self> {
        let reg_str: String = reg_str.into();
        if !matches!(encoding, OnigmoEncoding::UTF8 | OnigmoEncoding::ASCII) {
            return Self::compile_native(
                reg_str,
                option,
                encoding,
                kcode,
                source_encoding,
                source,
                pre,
            );
        }
        // Capture the source as written (before `\u{}` expansion); the
        // caller may override with the true raw bytes for non-UTF-8 input.
        let source: Arc<[u8]> =
            source.map_or_else(|| Arc::from(reg_str.as_bytes()), Arc::from);
        // What the content pins, as `rb_reg_preprocess` reads it: a
        // non-ASCII character (raw, or spelled by byte escapes) its own
        // encoding, a `\u` escape of a non-ASCII codepoint UTF-8
        // (`/\u{1234}/.fixed_encoding?` is `true`), a `\p{…}` property
        // the source's encoding (`/\p{Alpha}/` is UTF-8 and pinned);
        // nothing inside a comment. The `n`/`u`/`e`/`s` modifiers and the
        // `NOENCODING` flag override this.
        let pre = if option & Self::NOENCODING == 0 {
            Some(pre.map_or_else(
                || {
                    reg_preprocess(
                        &source,
                        source_encoding.unwrap_or(crate::value::Encoding::UTF8),
                        option & naraku_regex::ONIG_OPTION_EXTEND != 0,
                    )
                },
                Ok,
            ))
        } else {
            None
        };
        let content_fixed = match &pre {
            Some(Ok(pre)) => pre.fixed,
            // Refused: whoever compiles it reports the error.
            Some(Err(_)) => (!source.is_ascii())
                .then(|| source_encoding.unwrap_or(crate::value::Encoding::UTF8)),
            None => None,
        };
        let (declared_encoding, fixed_encoding) =
            resolve_declared_encoding(&source, option, kcode, source_encoding, content_fixed);
        // A source that is broken in its own encoding is refused
        // before Onigmo sees it, with the message CRuby's
        // `rb_reg_initialize` gives: Onigmo's own wording is its
        // internal reading of the byte ("too short multibyte code
        // string"), and monoruby's UTF-8 pre-check raised a bare
        // `RuntimeError` (#1522).
        // Strip Ruby-only bits (`NOENCODING`, `FIXEDENCODING`,
        // `KCODE_*`) before handing the option mask to Onigmo —
        // those bits sit in the same word but Onigmo only understands
        // its own option bits (`IGNORECASE`/`MULTILINE`/`EXTEND`/...).
        let onigmo_option = option
            & !(Self::NOENCODING | Self::FIXEDENCODING | Self::KCODE_MASK);
        let noencoding = option & Self::NOENCODING != 0;
        // Surface the escape-shape errors that CRuby formats with
        // `": /<src>/"` *before* `expand_unicode_braces` rewrites
        // the source — once the `\u{...}` has been replaced with
        // `\uXXXX`, the original source isn't recoverable for the
        // error message.
        pre_validate_regex(&reg_str)?;
        if let Some(name) = unclosed_property_name(
            &source,
            source_encoding.unwrap_or(crate::value::Encoding::UTF8),
        ) {
            return Err(unclosed_property_error(
                &name,
                message_source(&reg_str).as_bytes(),
                option,
            ));
        }
        // The UTF-8 engine gets the preprocessed source when it is UTF-8
        // text, as CRuby hands it over: a character spelled by byte
        // escapes (`\xE3\201\202`, `\M-c\x81\x82`) is then read as one
        // even inside a class, `\u` escapes are expanded and comments are
        // gone. `expand_unicode_braces` is the fallback for a source the
        // walk refuses (the callers that check sources have reported it
        // by now).
        let pattern = if encoding == OnigmoEncoding::UTF8
            && let Some(Ok(pre)) = pre
            && let Ok(text) = String::from_utf8(pre.buf)
        {
            text
        } else {
            expand_unicode_braces(&reg_str)?
        };
        let key = (pattern, onigmo_option, encoding);
        // (The guard is a temporary: the lock is not held over the
        // compile, nor when the cached pattern is dropped.)
        let cached = REGEX_CACHE.read().unwrap().get(&key);
        match cached {
            Some(regex) => {
                // The cached Regex still carries its compile-time
                // diagnostics; CRuby re-warns on every compile of the
                // same pattern, so re-queue on cache hits too.
                queue_regexp_warnings(&regex);
                Ok(RegexpInner {
                    regex,
                    source,
                    encoding,
                    declared_encoding,
                    fixed_encoding,
                    noencoding: Self::noencoding_state(noencoding),
                    native: Default::default(),
                    native_enc: std::cell::Cell::new(OnigmoEncoding::UTF8),
                    flags: std::cell::Cell::new(0),
                    timeout: 0,
                })
            }
            None => {
                let pattern = &key.0;
                crate::alloc::count_regexp_heap();
                let compiled =
                    compile_regex(pattern.as_bytes(), onigmo_option, encoding).or_else(|err| {
                        // An unpinned US-ASCII pattern whose byte escapes
                        // spell no UTF-8 (`\xff`): CRuby compiles it under
                        // the US-ASCII codec, which takes the byte as it
                        // is, and reads it again in a non-ASCII subject's
                        // encoding when it is matched (a UTF-8 one then
                        // refuses it). naraku's UTF-8 refuses it here, so
                        // the 7-bit engine stands in for the UTF-8 one.
                        if encoding == OnigmoEncoding::UTF8
                            && declared_encoding == crate::value::Encoding::UsAscii
                            && !fixed_encoding
                            && source.is_ascii()
                        {
                            compile_regex(pattern.as_bytes(), onigmo_option, OnigmoEncoding::ASCII)
                                .map_err(|_| err)
                        } else {
                            Err(err)
                        }
                    });
                match compiled {
                    Ok(regexp) => {
                        queue_regexp_warnings(&regexp);
                        let regex = Arc::new(CachedRegex::new(regexp));
                        REGEX_CACHE.write().unwrap().insert(key, &regex);
                        Ok(RegexpInner {
                            regex,
                            source,
                            encoding,
                            declared_encoding,
                            fixed_encoding,
                            noencoding: Self::noencoding_state(noencoding),
                            native: Default::default(),
                    native_enc: std::cell::Cell::new(OnigmoEncoding::UTF8),
                    flags: std::cell::Cell::new(0),
                    timeout: 0,
                        })
                    }
                    Err(err) => {
                        // Onigmo's error message doesn't include
                        // the offending source — CRuby
                        // appends `: /<source>/` so the spec
                        // tests can pattern-match. Match that
                        // format unless the message already
                        // carries a `:` (which means we already
                        // formatted it ourselves in a pre-pass).
                        let raw_msg = normalize_onigmo_message(err.to_string());
                        let formatted = if raw_msg.contains(':') {
                            raw_msg
                        } else {
                            format!(
                                "{raw_msg}: /{}/{}",
                                message_source(&reg_str),
                                option_letters(option)
                            )
                        };
                        Err(MonorubyErr::regexerr(formatted))
                    }
                }
            }
        }
    }

    /// A pattern in an encoding other than UTF-8 / BINARY, compiled from
    /// its own bytes under its own codec, as CRuby hands them to Onigmo.
    /// The UTF-8 text the other constructors read cannot spell UTF-16,
    /// and is the wrong thing for a Shift_JIS pattern too: the `\xHH`
    /// escapes it writes for the high bytes leave a raw trail byte
    /// after an escaped lead (`\x83g`), which Onigmo refuses as "too
    /// short multibyte code string" where the raw pair is one
    /// character. The escape pre-passes and `\u{}` expansion work on
    /// that text, so they do not apply here.
    fn compile_native(
        reg_str: String,
        option: u32,
        encoding: OnigmoEncoding,
        kcode: Option<u32>,
        source_encoding: Option<crate::value::Encoding>,
        source: Option<Vec<u8>>,
        pre: Option<RegPreprocessed>,
    ) -> Result<Self> {
        let source: Arc<[u8]> =
            source.map_or_else(|| Arc::from(reg_str.as_bytes()), Arc::from);
        let onigmo_option = option & !(Self::NOENCODING | Self::FIXEDENCODING | Self::KCODE_MASK);
        let noencoding = option & Self::NOENCODING != 0;
        // Onigmo gets the preprocessed pattern, as CRuby hands it over:
        // under a non-UTF-8 codec it reads no `\u{…}` list and no Unicode
        // codepoint at all (`Regexp.new("\\u{41}あ".encode("EUC-JP"))`),
        // and it reads a multibyte character spelled by byte escapes as
        // one only when it gets the bytes (`\xA4\242`).
        let source_enc = source_encoding.unwrap_or(crate::value::Encoding::UTF8);
        let pre = pre.map_or_else(
            || {
                reg_preprocess(
                    &source,
                    source_enc,
                    onigmo_option & naraku_regex::ONIG_OPTION_EXTEND != 0,
                )
            },
            Ok,
        )
        .map_err(|msg| {
            let desc = crate::builtins::string::regexp_source_desc_bytes(&source, source_enc, None);
            MonorubyErr::regexerr(format!(
                "{msg}: /{}/{}",
                String::from_utf8_lossy(&desc),
                option_letters(option)
            ))
        })?;
        if let Some(name) = unclosed_property_name(&source, source_enc) {
            let desc = crate::builtins::string::regexp_source_desc_bytes(&source, source_enc, None);
            return Err(unclosed_property_error(&name, &desc, option));
        }
        let content_fixed = if noencoding { None } else { pre.fixed };
        let (declared_encoding, fixed_encoding) =
            resolve_declared_encoding(&source, option, kcode, source_encoding, content_fixed);
        let pattern: &[u8] = &pre.buf;
        // The cache is keyed by text; the byte image (one scalar per
        // byte) is that text here, and is lossless.
        let key = (
            crate::value::map_bytes_to_utf8(pattern),
            onigmo_option,
            encoding,
        );
        let cached = REGEX_CACHE.read().unwrap().get(&key);
        let regex = match cached {
            Some(re) => {
                queue_regexp_warnings(&re);
                re
            }
            None => match {
                crate::alloc::count_regexp_heap();
                compile_regex(pattern, onigmo_option, encoding)
            } {
                Ok(regexp) => {
                    queue_regexp_warnings(&regexp);
                    let re = Arc::new(CachedRegex::new(regexp));
                    REGEX_CACHE.write().unwrap().insert(key, &re);
                    re
                }
                Err(err) => {
                    let raw_msg = normalize_onigmo_message(err.to_string());
                    let formatted = if raw_msg.contains(':') {
                        raw_msg
                    } else {
                        let desc = crate::builtins::string::regexp_source_desc_bytes(
                            &source,
                            declared_encoding,
                            None,
                        );
                        format!(
                            "{raw_msg}: /{}/{}",
                            String::from_utf8_lossy(&desc),
                            option_letters(option)
                        )
                    };
                    return Err(MonorubyErr::regexerr(formatted));
                }
            },
        };
        Ok(RegexpInner {
            regex,
            source,
            encoding,
            declared_encoding,
            fixed_encoding,
            noencoding: Self::noencoding_state(noencoding),
            native: Default::default(),
            native_enc: std::cell::Cell::new(OnigmoEncoding::UTF8),
            flags: std::cell::Cell::new(0),
            timeout: 0,
        })
    }

    /// The groups named `name` (its bytes, as written), in group order.
    pub fn get_group_members(&self, name: &[u8]) -> Vec<i32> {
        self.capture_names()
            .iter()
            .enumerate()
            .filter(|(_, n)| !n.is_empty() && n.as_slice() == name)
            .map(|(i, _)| i as i32 + 1)
            .collect()
    }

    /// The group names, one per group (empty for an unnamed group; no
    /// entries at all when the pattern names none), as bytes in the
    /// pattern's encoding: CRuby looks a name up by its bytes, so a
    /// Windows-31J `(?<n\x87]>…)` is `:n\x87]` of a Windows-31J source.
    pub fn capture_names(&self) -> &[Vec<u8>] {
        self.regex.names()
    }

    /// The names of [`Self::capture_names`], each once, in order of
    /// first appearance.
    pub fn unique_capture_names(&self) -> Vec<&[u8]> {
        let mut unique: Vec<&[u8]> = vec![];
        for n in self.capture_names() {
            if !n.is_empty() && !unique.contains(&n.as_slice()) {
                unique.push(n);
            }
        }
        unique
    }

    /// A group name as CRuby hands it out: a String in the pattern's
    /// encoding.
    pub fn name_string(&self, name: &[u8]) -> Value {
        Value::string_from_inner(RStringInner::from_encoding(name, self.declared_encoding))
    }

    /// A group name as a Symbol (`MatchData#deconstruct_keys`): the
    /// UTF-8 / ASCII symbol of the name, or one interned per (bytes,
    /// encoding) for a name in another encoding.
    pub fn name_symbol(&self, name: &[u8]) -> Value {
        let enc = self.declared_encoding;
        match std::str::from_utf8(name) {
            Ok(s) if s.is_ascii() || matches!(enc, crate::value::Encoding::Utf8(_)) => {
                Value::symbol_from_str(s)
            }
            _ => Value::symbol(IdentId::get_id_from_bytes(name.to_vec(), enc)),
        }
    }

    pub fn captures<'a>(
        &self,
        given: &'a str,
        vm: &mut Executor,
        origin: MatchOrigin,
    ) -> Result<Option<Captures<'a>>> {
        self.captures_from_pos(given, 0, vm, origin)
    }

    /// The engine for the UTF-8-view subject `given`: the UTF-8 one.
    ///
    /// Under Onigmo a 7-bit subject went to a second, US-ASCII compile
    /// of the pattern, as CRuby's `rb_reg_prepare_enc` does: Onigmo's
    /// UTF-8 codec was several times slower per character on 7-bit data.
    /// naraku's UTF-8 engine is not, and the second compile (and its
    /// match state) cost more than it saved, so every UTF-8-view subject
    /// takes the one engine. The parameters stay for the callers that
    /// know the code range.
    fn engine_for(&self, _given: &str, _known_ascii: Option<bool>) -> &Regex {
        &self.regex.engine
    }

    const UNINITIALIZED: u8 = 0b0001;
    const SRC_PLAIN: u8 = 0b0100;
    const SRC_BYTES: u8 = 0b1000;

    /// Whether reading the source in another encoding could fail where
    /// reading it in its own did not: it has a non-ASCII byte (an
    /// unpinned regexp keeps one only as an escaped single-byte
    /// character, or in a comment) or a byte escape (`\xHH`, `\OOO`,
    /// `\cX`, `\C-X`, `\M-X`), whose value is a character in one
    /// encoding and none in another. Settled once per regexp.
    #[inline]
    pub(crate) fn source_reads_bytes(&self) -> bool {
        let state = self.flags.get();
        match state & (Self::SRC_PLAIN | Self::SRC_BYTES) {
            Self::SRC_PLAIN => false,
            Self::SRC_BYTES => true,
            _ => {
                let bytes = !self.source.is_ascii() || has_escape(&self.source, b"x01234567cCM");
                self.flags
                    .set(state | if bytes { Self::SRC_BYTES } else { Self::SRC_PLAIN });
                bytes
            }
        }
    }

    /// `rb_reg_prepare_re` for a subject in `enc`, which is not this
    /// unpinned regexp's own encoding: CRuby reads the source again in
    /// `enc` (with no options) to recompile it, and a source that does
    /// not read there is an `ArgumentError`. A US-ASCII regexp whose
    /// source is `\é` in ISO-8859-1 cannot match a non-ASCII UTF-8
    /// string; neither can `\xA4` read in UTF-8. Only a source that
    /// [reads bytes](Self::source_reads_bytes) can fail.
    pub(crate) fn check_reread(&self, enc: crate::value::Encoding) -> Result<()> {
        match reg_preprocess(&self.source, enc, false) {
            Ok(_) => Ok(()),
            Err(msg) => Err(MonorubyErr::argumenterr(format!(
                "regexp preprocess failed: {msg}"
            ))),
        }
    }

    pub fn captures_from_pos<'a>(
        &self,
        given: &'a str,
        pos: usize,
        vm: &mut Executor,
        origin: MatchOrigin,
    ) -> Result<Option<Captures<'a>>> {
        self.captures_from_pos_with(self.engine_for(given, None), given, pos, vm, origin)
    }

    /// The match `String#rindex` / `#byterindex` report: the start
    /// positions are tried from `start` down to 0 (one backward search,
    /// with `\G` at `start`; the match may end past it), and `$~` is set
    /// to the first that matches, or cleared.
    pub fn rcaptures_from_pos<'a>(
        &self,
        given: &'a str,
        start: usize,
        vm: &mut Executor,
        origin: MatchOrigin,
    ) -> Result<Option<Captures<'a>>> {
        let _deadline = self.deadline();
        match self
            .engine_for(given, None)
            .rcaptures_from_pos(given, start)
        {
            Ok(res) => {
                if let Some(captures) = &res {
                    vm.save_capture_special_variables(captures, given, origin)
                } else {
                    vm.clear_capture_special_variables();
                }
                Ok(res)
            }
            Err(err) => Err(capture_failed(err)),
        }
    }

    /// [`captures_from_pos`](Self::captures_from_pos) on an engine the
    /// caller picked once (`engine_for`) for a whole walk over `given`.
    fn captures_from_pos_with<'a>(
        &self,
        engine: &Regex,
        given: &'a str,
        pos: usize,
        vm: &mut Executor,
        origin: MatchOrigin,
    ) -> Result<Option<Captures<'a>>> {
        let _deadline = self.deadline();
        match engine.captures_from_pos(given, pos) {
            Ok(res) => {
                if let Some(captures) = &res {
                    vm.save_capture_special_variables(captures, given, origin)
                } else {
                    vm.clear_capture_special_variables();
                }
                Ok(res)
            }
            Err(err) => Err(capture_failed(err)),
        }
    }

    /// The byte set of a pattern that matches exactly one ASCII
    /// character from a fixed set — an alternation of single characters
    /// (`>|<|&`), one bracket class (`[^*\-.0-9A-Z_a-z]`, `['&"<>]`),
    /// or one literal character — as 256 bits, so that an ASCII-only
    /// subject can be scanned with a table lookup per byte instead of
    /// an `onig_search` per match. Decided once per regexp; anything
    /// the classifier does not understand is "no", never a guess (see
    /// [`naraku_regex::ByteRun::of`], which the engine classifies the
    /// pattern with once, when it compiles it).
    pub(crate) fn single_byte_class(&self) -> Option<&[u64; 4]> {
        self.regex
            .engine
            .byte_run()
            .filter(|r| !r.repeat)
            .map(|r| &r.set)
    }

    /// The `OnigmoEncoding` for a subject of Ruby encoding `enc`, or
    /// `None` when Onigmo has no native codec (fall back to the
    /// UTF-8-view path).
    /// The Onigmo codec a subject is matched under on its own bytes,
    /// or `None` when it is read through the UTF-8 view instead: a
    /// byte-oriented string with 8-bit content, or a UTF-16 / UTF-32
    /// one, in an encoding Onigmo has a codec for.
    pub fn native_codec_for(inner: &RStringInner) -> Option<OnigmoEncoding> {
        if inner.needs_byte_mapping() || inner.encoding().is_wide() {
            Self::onigmo_encoding_for(inner.encoding())
        } else {
            None
        }
    }

    pub fn onigmo_encoding_for(enc: crate::value::Encoding) -> Option<OnigmoEncoding> {
        use crate::value::Encoding as E;
        Some(match enc {
            // BINARY: one char per byte, matched on the raw bytes. The
            // `\xNN` escapes of a `/n` pattern denote those bytes, and an
            // ASCII-only pattern is byte-transparent; a pattern pinned to
            // another encoding is refused by `check_match_encoding` first.
            E::Ascii8 => OnigmoEncoding::ASCII,
            E::Utf16Le => OnigmoEncoding::UTF16LE,
            E::Utf16Be => OnigmoEncoding::UTF16BE,
            E::Utf32Le => OnigmoEncoding::UTF32LE,
            E::Utf32Be => OnigmoEncoding::UTF32BE,
            E::EucJp(_) => OnigmoEncoding::EUC_JP,
            // Ruby treats Shift_JIS / Windows-31J as one codec family;
            // Windows_31J is the superset CRuby actually pins for /s.
            E::Sjis(_) => OnigmoEncoding::Windows_31J,
            E::Iso8859(n) => match n {
                1 => OnigmoEncoding::ISO_8859_1,
                2 => OnigmoEncoding::ISO_8859_2,
                3 => OnigmoEncoding::ISO_8859_3,
                4 => OnigmoEncoding::ISO_8859_4,
                5 => OnigmoEncoding::ISO_8859_5,
                6 => OnigmoEncoding::ISO_8859_6,
                7 => OnigmoEncoding::ISO_8859_7,
                8 => OnigmoEncoding::ISO_8859_8,
                9 => OnigmoEncoding::ISO_8859_9,
                10 => OnigmoEncoding::ISO_8859_10,
                11 => OnigmoEncoding::ISO_8859_11,
                13 => OnigmoEncoding::ISO_8859_13,
                14 => OnigmoEncoding::ISO_8859_14,
                15 => OnigmoEncoding::ISO_8859_15,
                16 => OnigmoEncoding::ISO_8859_16,
                _ => return None,
            },
            // The name-preserved encodings Onigmo has a codec for: the
            // single-byte code pages, and the CJK multibyte sets, whose
            // walkers (`mbc_walker`) agree with Onigmo's character
            // boundaries, so a MatchData's offsets and the chunks cut
            // from the subject are whole characters. Replicas take
            // their original's codec (GB2312 / GB12345 are EUC-KR's
            // byte structure, CP950 is Big5's, CP951 is Big5-HKSCS's,
            // stateless-ISO-2022-JP is Emacs-Mule's).
            E::NamedByte(_) => match enc.name() {
                "EUC-KR" | "GB2312" | "GB12345" => OnigmoEncoding::EUC_KR,
                "EUC-TW" => OnigmoEncoding::EUC_TW,
                "Big5" | "CP950" => OnigmoEncoding::Big5,
                "Big5-HKSCS" | "CP951" => OnigmoEncoding::Big5_HKSCS,
                "Big5-UAO" => OnigmoEncoding::Big5_UAO,
                "GB18030" => OnigmoEncoding::GB18030,
                "GBK" => OnigmoEncoding::GBK,
                "CP949" => OnigmoEncoding::CP949,
                "Emacs-Mule" | "stateless-ISO-2022-JP" | "stateless-ISO-2022-JP-KDDI" => {
                    OnigmoEncoding::Emacs_Mule
                }
                // CRuby's own `enc/cesu_8.c`: a surrogate pair is one
                // six-byte character standing for the astral scalar
                // (#1975).
                "CESU-8" => OnigmoEncoding::CESU_8,
                "KOI8-R" => OnigmoEncoding::KOI8_R,
                "KOI8-U" => OnigmoEncoding::KOI8_U,
                "Windows-1250" => OnigmoEncoding::Windows_1250,
                "Windows-1251" => OnigmoEncoding::Windows_1251,
                "Windows-1252" => OnigmoEncoding::Windows_1252,
                "Windows-1253" => OnigmoEncoding::Windows_1253,
                "Windows-1254" => OnigmoEncoding::Windows_1254,
                "Windows-1257" => OnigmoEncoding::Windows_1257,
                // The code pages CRuby has no codec of their own for
                // either, and defines as replicas of one it has
                // (`ENC_REPLICATE` in `enc/*.c`): the Thai pages of
                // ISO-8859-11, Windows-1255 of ISO-8859-8, Windows-1256
                // of ISO-8859-6, and the DOS and Macintosh pages of
                // ASCII-8BIT — one character per byte, of which only the
                // ASCII ones have a type or a case (`"\xE9"` in IBM437
                // is no `\w`). Without an entry here such a string was
                // matched through its byte ↔ `U+00XX` surrogate image:
                // `$~` came out as UTF-8 text over other bytes, and a
                // pattern with a high byte of its own did not compile
                // (#1959).
                "TIS-620" | "Windows-874" => OnigmoEncoding::ISO_8859_11,
                "Windows-1255" => OnigmoEncoding::ISO_8859_8,
                "Windows-1256" => OnigmoEncoding::ISO_8859_6,
                "IBM437" | "IBM720" | "IBM737" | "IBM775" | "CP850" | "IBM852" | "CP852"
                | "IBM855" | "CP855" | "IBM857" | "IBM860" | "IBM861" | "IBM862" | "IBM863"
                | "IBM864" | "IBM865" | "IBM866" | "IBM869" | "Windows-1258" | "GB1988"
                | "macCentEuro" | "macCroatian" | "macCyrillic" | "macGreek" | "macIceland"
                | "macRoman" | "macRomania" | "macThai" | "macTurkish" | "macUkraine" => {
                    OnigmoEncoding::ASCII
                }
                _ => return None,
            },
            _ => None?,
        })
    }

    /// Compile (with caching) the *source bytes* of this regex under
    /// `enc` for a native-encoding byte match, through [`NATIVE_CACHE`].
    fn native_regex(&self, enc: OnigmoEncoding) -> Result<Arc<Regex>> {
        if let Some(re) = self.native.get()
            && self.native_enc.get() == enc
        {
            return Ok(re.clone());
        }
        let option = self.regex.option();
        // A codec other than UTF-8 reads no `\u` escape, and a character
        // spelled by byte escapes only as bytes: hand it the preprocessed
        // pattern, as `compile_native` does. A pattern that cannot be
        // preprocessed that way is pinned to UTF-8 and never gets here
        // with a subject it could match, so its source is kept as is.
        // An unpinned pattern is read a byte at a time when its own
        // encoding cannot read it: a US-ASCII regexp whose only high byte
        // is escaped (`\é` in an ISO-8859-1 source pins nothing).
        let extended = option & naraku_regex::ONIG_OPTION_EXTEND != 0;
        let rewritten =
            if enc != OnigmoEncoding::UTF8 && self.declared_encoding.is_ascii_compatible() {
                reg_preprocess(&self.source, self.declared_encoding, extended)
                    .or_else(|err| {
                        if self.fixed_encoding {
                            Err(err)
                        } else {
                            reg_preprocess(&self.source, crate::value::Encoding::Ascii8, extended)
                        }
                    })
                    .ok()
                    .map(|pre| pre.buf)
            } else {
                None
            };
        let pattern: &[u8] = rewritten.as_deref().unwrap_or(&self.source);
        let key = (pattern.to_vec(), option, enc);
        let cached = NATIVE_CACHE.read().unwrap().get(&key);
        let re = if let Some(re) = cached {
            re
        } else {
            crate::alloc::count_regexp_heap();
            match compile_regex(pattern, option, enc) {
                Ok(re) => {
                    let re = Arc::new(re);
                    NATIVE_CACHE.write().unwrap().insert(key, &re);
                    re
                }
                Err(err) => return Err(MonorubyErr::regexerr(err.to_string())),
            }
        };
        if self.native.get().is_none() {
            self.native_enc.set(enc);
            let _ = self.native.set(re.clone());
        }
        Ok(re)
    }

    /// Byte-oriented match against a non-UTF-8 subject. `given` must
    /// be `given_value`'s raw bytes (the coordinate system for the
    /// resulting MatchData), and `enc` the Onigmo codec matching the
    /// subject's Ruby encoding. Saves `$~` exactly like
    /// [`captures_from_pos`](Self::captures_from_pos).
    pub fn captures_bytes_from_pos<'a>(
        &self,
        given: &'a [u8],
        given_value: Value,
        enc: OnigmoEncoding,
        pos: usize,
        vm: &mut Executor,
        origin: MatchOrigin,
    ) -> Result<Option<naraku_regex::CapturesBytes<'a>>> {
        let native = self.native_regex(enc)?;
        match native.captures_bytes_from_pos(given, pos) {
            Ok(res) => {
                if let Some(captures) = &res {
                    vm.save_capture_special_variables_bytes(captures, given_value, origin);
                } else {
                    vm.clear_capture_special_variables();
                }
                Ok(res)
            }
            Err(err) => Err(capture_failed(err)),
        }
    }

    /// [`rcaptures_from_pos`](Self::rcaptures_from_pos) on the bytes of
    /// a subject matched under its own codec `enc`.
    pub fn rcaptures_bytes_from_pos<'a>(
        &self,
        given: &'a [u8],
        given_value: Value,
        enc: OnigmoEncoding,
        start: usize,
        vm: &mut Executor,
        origin: MatchOrigin,
    ) -> Result<Option<naraku_regex::CapturesBytes<'a>>> {
        let native = self.native_regex(enc)?;
        let _deadline = self.deadline();
        match native.rcaptures_bytes_from_pos(given, start) {
            Ok(res) => {
                if let Some(captures) = &res {
                    vm.save_capture_special_variables_bytes(captures, given_value, origin);
                } else {
                    vm.clear_capture_special_variables();
                }
                Ok(res)
            }
            Err(err) => Err(capture_failed(err)),
        }
    }

    /// Find the leftmost-first match for `given`.
    /// Returns `Match`s.
    pub fn find_one<'a>(
        &self,
        vm: &mut Executor,
        given: &'a str,
        origin: MatchOrigin,
    ) -> Result<Option<std::ops::Range<usize>>> {
        match self.captures(given, vm, origin)? {
            None => Ok(None),
            Some(captures) => Ok(captures.get(0).map(|m| m.range())),
        }
    }

    pub fn tos(&self) -> String {
        String::from_utf8_lossy(&self.tos_bytes()).into_owned()
    }

    /// CRuby `rb_reg_to_s` as the bytes it writes, in the pattern's own
    /// encoding. Byte-oriented because a pattern that is not UTF-8 has
    /// to come back out as the bytes that went in, which a Rust
    /// `String` cannot carry (#1516).
    pub fn tos_bytes(&self) -> Vec<u8> {
        let option = self.option();
        if self.declared_encoding().is_wide() {
            // The wrapper is spelled in the pattern's own encoding, a
            // unit per character; the source is copied as it is.
            let enc = self.declared_encoding();
            let m = option & naraku_regex::ONIG_OPTION_MULTILINE != 0;
            let i = option & naraku_regex::ONIG_OPTION_IGNORECASE != 0;
            let x = option & naraku_regex::ONIG_OPTION_EXTEND != 0;
            let head = format!(
                "(?{}{}{}{}{}{}{}:",
                if m { "m" } else { "" },
                if i { "i" } else { "" },
                if x { "x" } else { "" },
                if m && i && x { "" } else { "-" },
                if !m { "m" } else { "" },
                if !i { "i" } else { "" },
                if !x { "x" } else { "" },
            );
            let mut out = Vec::with_capacity(self.source.len() + 4 * head.len() + 4);
            let put = |out: &mut Vec<u8>, c: u8| match crate::value::enc_mbcput(enc, c as u32) {
                Ok(b) => out.extend_from_slice(&b),
                Err(_) => out.push(c),
            };
            head.bytes().for_each(|c| put(&mut out, c));
            // `rb_reg_expr_str` renders the source, in its own encoding:
            // a control character as `\xHH`, a `/` behind a backslash.
            out.extend_from_slice(&crate::builtins::string::regexp_source_desc_bytes(
                &self.source,
                enc,
                Some(enc),
            ));
            put(&mut out, b')');
            return out;
        }
        let mut m = option & naraku_regex::ONIG_OPTION_MULTILINE != 0;
        let mut i = option & naraku_regex::ONIG_OPTION_IGNORECASE != 0;
        let mut x = option & naraku_regex::ONIG_OPTION_EXTEND != 0;
        // CRuby `rb_reg_to_s`: while the whole pattern is a single
        // wrapping option group `(?on-off:body)` (or `(?:body)`), fold
        // its flags into the displayed options and recurse on `body`.
        let mut src: &[u8] = &self.source;
        loop {
            let b = src;
            if b.len() < 4 || b[0] != b'(' || b[1] != b'?' {
                break;
            }
            let mut p = 2;
            let (mut on_m, mut on_i, mut on_x) = (false, false, false);
            while p < b.len() {
                match b[p] {
                    b'm' => on_m = true,
                    b'i' => on_i = true,
                    b'x' => on_x = true,
                    _ => break,
                }
                p += 1;
            }
            let (mut off_m, mut off_i, mut off_x) = (false, false, false);
            if p < b.len() && b[p] == b'-' {
                p += 1;
                while p < b.len() {
                    match b[p] {
                        b'm' => off_m = true,
                        b'i' => off_i = true,
                        b'x' => off_x = true,
                        _ => break,
                    }
                    p += 1;
                }
            }
            // Must be an option group (`...:`), not `(?=`, `(?<`, `(?#`,
            // `(?>`, a named or capturing group, etc.
            if p >= b.len() || b[p] != b':' {
                break;
            }
            // The opening paren must match the final character, i.e. the
            // group spans the entire pattern.
            if regexp_matching_close(b, 0) != Some(b.len() - 1) {
                break;
            }
            // CRuby applies the `on` set then the `off` set.
            if on_m {
                m = true;
            }
            if on_i {
                i = true;
            }
            if on_x {
                x = true;
            }
            if off_m {
                m = false;
            }
            if off_i {
                i = false;
            }
            if off_x {
                x = false;
            }
            src = &src[p + 1..src.len() - 1];
        }
        // `(?on-off:`, written byte by byte: `format!` would be most of
        // the cost of a short pattern's `to_s`.
        let mut out = Vec::with_capacity(src.len() + 10);
        out.extend_from_slice(b"(?");
        for (on, c) in [(m, b'm'), (i, b'i'), (x, b'x')] {
            if on {
                out.push(c);
            }
        }
        if !(m && i && x) {
            out.push(b'-');
        }
        for (on, c) in [(m, b'm'), (i, b'i'), (x, b'x')] {
            if !on {
                out.push(c);
            }
        }
        out.push(b':');
        // `rb_reg_expr_str` with no result encoding: a bare `/` and a
        // control character are escaped, every character copied (#2255).
        crate::builtins::string::regexp_to_s_source_bytes(&mut out, src, self.declared_encoding());
        out.push(b')');
        out
    }

    pub fn inspect(&self) -> String {
        format!(
            "/{}/{}",
            escape_unescaped_slashes(&self.source_string()),
            self.option_string()
        )
    }

    /// CRuby `rb_reg_desc`: `/source/flags`, as the bytes it writes.
    /// `resenc` is the encoding the answer will be read in — what it
    /// cannot show is escaped by value, so a pattern in that same
    /// encoding comes back raw and any other comes back as `\x{…}`
    /// escapes rather than replacement characters (#1516).
    pub fn desc_bytes(&self, resenc: crate::value::Encoding) -> Vec<u8> {
        let mut out = vec![b'/'];
        out.extend_from_slice(&crate::builtins::string::regexp_source_desc_bytes(
            &self.source,
            self.declared_encoding(),
            Some(resenc),
        ));
        out.push(b'/');
        out.extend_from_slice(self.option_string().as_bytes());
        out
    }
}

/// Index of the `)` matching the `(` at `open`, or `None` if
/// unbalanced. Skips backslash escapes and `[...]` character classes
/// (where `(`/`)` are literal).
fn regexp_matching_close(b: &[u8], open: usize) -> Option<usize> {
    if open >= b.len() || b[open] != b'(' {
        return None;
    }
    let mut depth = 0usize;
    let mut k = open;
    let mut in_class = false;
    while k < b.len() {
        match b[k] {
            b'\\' => {
                k += 2;
                continue;
            }
            b'[' if !in_class => in_class = true,
            b']' if in_class => in_class = false,
            b'(' if !in_class => depth += 1,
            b')' if !in_class => {
                depth -= 1;
                if depth == 0 {
                    return Some(k);
                }
            }
            _ => {}
        }
        k += 1;
    }
    None
}

/// Escape forward slashes that aren't already escaped, leaving every
/// other backslash sequence intact. Used by `Regexp#inspect` so that
/// `Regexp.new("/foo/bar").inspect` is `"/\\/foo\\/bar/"` (matching
/// CRuby) without double-escaping `Regexp.new('\\\/')` to
/// `"/\\\\\\\\\\//"` etc.
fn escape_unescaped_slashes(src: &str) -> String {
    let mut out = String::with_capacity(src.len() + 4);
    let mut chars = src.chars();
    while let Some(c) = chars.next() {
        match c {
            '\\' => {
                // Pass through the backslash and whatever it escapes
                // (single char) verbatim, so existing `\/`/`\\`/`\n`/
                // ... aren't double-escaped.
                out.push('\\');
                if let Some(next) = chars.next() {
                    out.push(next);
                }
            }
            '/' => {
                out.push('\\');
                out.push('/');
            }
            other => out.push(other),
        }
    }
    out
}

/// Slice a match range out of a regex haystack view, tolerating
/// ranges that fall inside a UTF-8 character. An `/n` (byte-class)
/// pattern can match a partial character of the surrogate-space
/// view; decode such a range byte-wise instead of panicking.
fn view_slice(given: &str, range: std::ops::Range<usize>) -> std::borrow::Cow<'_, str> {
    match given.get(range.clone()) {
        Some(s) => std::borrow::Cow::Borrowed(s),
        None => std::borrow::Cow::Owned(
            String::from_utf8_lossy(&given.as_bytes()[range]).into_owned(),
        ),
    }
}

/// The group spans of one match: byte offsets into the subject.
pub(crate) type Spans = smallvec::SmallVec<[Option<(usize, usize)>; 4]>;

/// What the iterating and slicing pattern operations (`scan`, `split`,
/// `sub` / `gsub`, `slice`, `index`, …) walk: the bytes the engine sees
/// and the coordinate system every span is in.
///
/// - Text: a UTF-8 `&str` — the subject's own bytes (UTF-8 / US-ASCII /
///   ASCII-only content), or, for a byte-oriented encoding Onigmo has
///   no codec for, `regex_view`'s surrogate image (`mapped`), which the
///   caller decodes back to bytes with `from_mapped_utf8`.
/// - Bytes: the raw bytes of a byte-oriented subject with 8-bit content
///   (BINARY, Shift_JIS, EUC-JP, ISO-8859-x, …), matched by the source
///   compiled under Onigmo's codec for that encoding (`native_regex`),
///   so `/[^a-z]/n` over `"a\xffb".b` matches the one byte 0xFF and a
///   span is a byte range of the subject itself (#1377). The same path
///   `String#match` takes.
pub(crate) struct Subject<'a> {
    bytes: &'a [u8],
    text: Option<&'a str>,
    /// The subject's own encoding — what the chunks cut from it carry.
    enc: crate::value::Encoding,
    /// A text subject that is the surrogate image of a byte-oriented
    /// subject without a codec.
    mapped: bool,
    native: Option<OnigmoEncoding>,
    ascii: bool,
}

impl<'a> Subject<'a> {
    /// A text subject of a string in encoding `enc`; `mapped` when `s`
    /// is its surrogate image rather than its own bytes.
    pub(crate) fn text(s: &'a str, enc: crate::value::Encoding, mapped: bool) -> Self {
        Subject {
            bytes: s.as_bytes(),
            text: Some(s),
            enc,
            mapped,
            native: None,
            ascii: s.is_ascii(),
        }
    }

    /// A text subject that is `inner`'s own bytes (`view` borrows them,
    /// `check_utf8`) or their surrogate image (`regex_view`). Whether it
    /// is ASCII is read off `inner`'s cached code range instead of a
    /// scan of `view`: a surrogate image has a scalar above U+007F for
    /// the high byte that made `inner` need one, and otherwise the view
    /// is the bytes themselves — `SevenBit` says they are ASCII, and any
    /// other range of an ASCII-compatible encoding means a high byte,
    /// since `classify` answers `SevenBit` for ASCII-only bytes there.
    pub(crate) fn of(view: &'a str, inner: &RStringInner) -> Self {
        let mapped = inner.needs_byte_mapping();
        let ascii = !mapped
            && match inner.code_range() {
                crate::value::CodeRange::SevenBit => true,
                _ if inner.encoding().is_ascii_compatible() => false,
                _ => view.is_ascii(),
            };
        Subject {
            bytes: view.as_bytes(),
            text: Some(view),
            enc: inner.encoding(),
            mapped,
            native: None,
            ascii,
        }
    }

    /// The raw bytes of `inner`, to be matched under `native`.
    pub(crate) fn bytes(inner: &'a RStringInner, native: OnigmoEncoding) -> Self {
        Subject {
            bytes: inner.as_bytes(),
            text: None,
            enc: inner.encoding(),
            mapped: false,
            native: Some(native),
            ascii: false,
        }
    }

    pub(crate) fn as_bytes(&self) -> &'a [u8] {
        self.bytes
    }

    pub(crate) fn len(&self) -> usize {
        self.bytes.len()
    }

    pub(crate) fn is_ascii(&self) -> bool {
        self.ascii
    }

    /// The text of a text subject.
    pub(crate) fn as_text(&self) -> Option<&'a str> {
        self.text
    }

    /// Surrogate image of a byte-oriented subject without a codec.
    pub(crate) fn mapped(&self) -> bool {
        self.mapped
    }

    /// The encoding of the subject's own bytes.
    pub(crate) fn encoding(&self) -> crate::value::Encoding {
        self.enc
    }

    /// The encoding the walked bytes are in: UTF-8 for a surrogate
    /// image, which really is UTF-8 text standing in for bytes that are
    /// decoded back afterwards; the subject's own for everything else.
    ///
    /// A text subject that is not a surrogate image *is* the subject's
    /// own bytes, so its own encoding is what the splice must negotiate
    /// against. Answering UTF-8 there made a `UTF8-MAC` receiver look
    /// like a UTF-8 one to `splice_all`, which then merged a UTF-8
    /// replacement into it that CRuby refuses (#1572).
    pub(crate) fn view_encoding(&self) -> crate::value::Encoding {
        if self.mapped {
            crate::value::Encoding::UTF8
        } else {
            self.enc
        }
    }

    /// The byte index just past the character at `pos` (`pos < len`):
    /// how a walk steps over an empty match.
    pub(crate) fn next_char_boundary(&self, pos: usize) -> usize {
        match self.text {
            Some(s) => {
                let mut next = pos + 1;
                while next < s.len() && !s.is_char_boundary(next) {
                    next += 1;
                }
                next
            }
            None => pos + crate::value::rvalue::char_width_at(self.enc, self.bytes, pos),
        }
    }

    /// Where a `gsub` walk looks for its next match after the match
    /// `start..end` (CRuby's `str_gsub`): at the end of a match that
    /// took something, one character past an empty one — past the end
    /// of the subject when the empty match was there, which ends the
    /// walk. An empty match right at the end of the previous match is
    /// therefore a match: `"ab".gsub(/b?/, "-")` is `"-a--"`.
    pub(crate) fn after_match(&self, start: usize, end: usize) -> usize {
        if end > start {
            end
        } else if start >= self.len() {
            self.len() + 1
        } else {
            self.next_char_boundary(start)
        }
    }

    /// The byte offset every character starts at.
    pub(crate) fn char_boundaries(&self) -> Vec<usize> {
        match self.text {
            Some(s) => s.char_indices().map(|(b, _)| b).collect(),
            None => {
                let mut v = vec![];
                let mut off = 0;
                while off < self.bytes.len() {
                    v.push(off);
                    off += crate::value::rvalue::char_width_at(self.enc, self.bytes, off);
                }
                v
            }
        }
    }

    /// The number of characters in `bytes[..pos]`: `pos` itself for an
    /// ASCII text, or for raw bytes in a byte-indexed encoding (#2535).
    pub(crate) fn char_index(&self, pos: usize) -> usize {
        match self.text {
            _ if self.ascii => pos,
            Some(s) => s[..pos].chars().count(),
            None if self.enc.is_byte_indexed() => pos,
            None => crate::value::rvalue::char_count(self.enc, &self.bytes[..pos]),
        }
    }

    /// The byte offset of character index `cp`, clamped to the end.
    pub(crate) fn byte_offset(&self, cp: usize) -> usize {
        match self.text {
            Some(s) => s.char_indices().nth(cp).map_or(s.len(), |(b, _)| b),
            None => {
                let mut off = 0;
                for _ in 0..cp {
                    if off >= self.bytes.len() {
                        break;
                    }
                    off += crate::value::rvalue::char_width_at(self.enc, self.bytes, off);
                }
                off.min(self.bytes.len())
            }
        }
    }

    /// `bytes[range]` as a String of the subject's own encoding: a
    /// shared view of `owner` (the Value whose buffer `bytes` is, when
    /// it is stable) or a copy; a surrogate image is decoded back.
    pub(crate) fn chunk(&self, owner: Option<Value>, range: std::ops::Range<usize>) -> Value {
        if self.mapped() {
            let s = self.text.unwrap();
            return Value::string_from_inner(RStringInner::from_mapped_utf8(
                &view_slice(s, range),
                self.enc,
            ));
        }
        match owner {
            Some(v) => string_substring(v, range.start, range.end),
            None => Value::string_from_inner(RStringInner::from_encoding(
                &self.bytes[range],
                self.enc,
            )),
        }
    }

    /// The walked bytes as a fresh string, in `view_encoding`. A subject
    /// known to be ASCII under an ASCII-compatible encoding is `SevenBit`
    /// without a scan — the no-match return of `gsub`.
    pub(crate) fn to_inner(&self) -> RStringInner {
        let enc = self.view_encoding();
        let cr = if self.ascii && enc.is_ascii_compatible() {
            crate::value::CodeRange::SevenBit
        } else {
            enc.classify(self.bytes)
        };
        RStringInner::from_buf_cr(StringBuf::from_slice(self.bytes), enc, cr)
    }
}

/// An Onigmo register set borrowed from a small per-thread pool and
/// returned to it on drop. A fresh `Region` costs three mallocs (the
/// struct, then `beg` / `end` on the first match) and three frees per
/// `sub` / `gsub` / `split` / `scan` call; a pooled one has already grown
/// to the patterns it has seen, and `onig_search` resizes and clears it
/// itself, so a match allocates nothing. A walk that re-enters (a block
/// running another `gsub`) simply takes a second one.
pub(crate) struct ScratchRegion(std::mem::ManuallyDrop<naraku_regex::Region>);

thread_local! {
    static REGION_POOL: std::cell::RefCell<Vec<naraku_regex::Region>> =
        const { std::cell::RefCell::new(Vec::new()) };
}

impl ScratchRegion {
    /// Regions kept per thread: enough for a few levels of nesting.
    const POOL_MAX: usize = 4;

    pub(crate) fn take() -> Self {
        let pooled = REGION_POOL
            .try_with(|p| p.borrow_mut().pop())
            .ok()
            .flatten();
        Self(std::mem::ManuallyDrop::new(
            pooled.unwrap_or_else(naraku_regex::Region::new),
        ))
    }
}

impl Drop for ScratchRegion {
    fn drop(&mut self) {
        // SAFETY: `self.0` is taken exactly once, here.
        let region = unsafe { std::mem::ManuallyDrop::take(&mut self.0) };
        let _ = REGION_POOL.try_with(|p| {
            if let Ok(mut pool) = p.try_borrow_mut()
                && pool.len() < Self::POOL_MAX
            {
                pool.push(region);
            }
        });
    }
}

impl std::ops::Deref for ScratchRegion {
    type Target = naraku_regex::Region;
    fn deref(&self) -> &naraku_regex::Region {
        &self.0
    }
}

impl std::ops::DerefMut for ScratchRegion {
    fn deref_mut(&mut self) -> &mut naraku_regex::Region {
        &mut self.0
    }
}

/// The group spans in `region` after a successful search.
pub(crate) fn spans_of(region: &naraku_regex::Region) -> Spans {
    (0..region.len()).map(|i| region.pos(i)).collect()
}

/// The bytes `sub` / `sub!` splice the replacement into, once the block
/// or the hash lookup has run. `sub` works on a copy of the receiver
/// (`before`, taken before any Ruby ran), so it answers for that copy
/// whatever the receiver became. `sub!` first runs CRuby's
/// `str_mod_check` against `snap`, the receiver as it was before the
/// Ruby ran — any change to it is `RuntimeError: string modified` — and
/// so splices into bytes that are still `before`'s.
fn sub_haystack(owner: Value, snap: Option<StrSnapshot>, before: Vec<u8>) -> Result<Vec<u8>> {
    if let Some(snap) = snap {
        snap.check(owner)?;
    }
    Ok(before)
}

/// Save `spans` (a match over `subject`) as `$~`; `owner` is the String
/// Value whose bytes `subject` walks — a byte subject's raw bytes, or
/// the string a text view was cut from. `origin` is the Regexp that
/// matched, or says that a String pattern did.
pub(crate) fn save_spans(
    vm: &mut Executor,
    subject: &Subject,
    spans: &[Option<(usize, usize)>],
    owner: Value,
    origin: MatchOrigin,
) {
    match subject.as_text() {
        Some(s) if subject.mapped() => match owner.is_rstring_inner() {
            // A surrogate image has one character per byte of the
            // string it stands for, so a character count is a byte
            // offset there: `$~` is over the string itself, not over
            // its image (`$~.pre_match` in the receiver's encoding).
            Some(raw) if raw.len() == s.chars().count() => {
                let at = |pos: usize| s[..pos].chars().count();
                let spans: Spans = spans
                    .iter()
                    .map(|span| span.map(|(start, end)| (at(start), at(end))))
                    .collect();
                vm.save_capture_spans_bytes(&spans, owner, origin)
            }
            _ => vm.save_capture_spans_in(spans, s, owner, origin),
        },
        Some(s) => vm.save_capture_spans_in(spans, s, owner, origin),
        None => vm.save_capture_spans_bytes(spans, owner, origin),
    }
}

/// `$~` over the turns of a block walk (`gsub` with a block): the
/// MatchData of one turn is the next turn's too, with the new spans
/// written into it, unless Ruby took it as an object in between — the
/// block read `$~`, or another walk's match replaced it and something
/// read that. CRuby's `rb_reg_search_set_match` reuses the backref the
/// same way while it is not `MATCH_BUSY`. A block that reads only `$1`
/// / `$&` / `Regexp.last_match(1)`, or nothing at all, then costs no
/// MatchData and no haystack view per match.
///
/// The walk's MatchData lives in a temp-stack slot of its own (pushed
/// by [`new`](Self::new), popped with the caller's temp scope): the
/// block may have put a match of its own in `$~`, and the walk still
/// has to put its last one back when it is over.
pub(crate) struct WalkBackref {
    slot: usize,
    /// Where `$~` goes from the frame the walk runs in.
    container: Option<Value>,
}

impl WalkBackref {
    pub(crate) fn new(vm: &mut Executor) -> Self {
        let slot = vm.temp_len();
        vm.temp_push(Value::nil());
        WalkBackref {
            slot,
            container: vm.backref_container(),
        }
    }

    /// The previous turn's MatchData, when this turn may rewrite it.
    #[inline]
    fn reusable(&self, vm: &Executor) -> Option<Value> {
        let md = vm.temp_at(self.slot);
        (!md.is_nil() && md.as_match_data().is_walk_owned()).then_some(md)
    }

    #[inline]
    fn set(&self, md: Value) {
        if let Some(container) = self.container {
            Executor::set_backref_in(container, md);
        }
    }

    /// A MatchData the walk has just allocated becomes its own.
    fn adopt(&self, vm: &mut Executor, mut md: Value, reuse: bool) {
        md.as_match_data_mut().set_walk_owned(reuse);
        vm.temp_set(self.slot, md);
        self.set(md);
    }

    /// Make the match in `region` (over `subject`, whose bytes are
    /// `owner`'s) `$~`. `direct`: the registers are the spans `$~`
    /// holds, so a reused MatchData takes them as they are.
    fn save_region(
        &self,
        vm: &mut Executor,
        subject: &Subject,
        region: &naraku_regex::Region,
        owner: Value,
        origin: MatchOrigin,
        direct: bool,
    ) {
        if direct && let Some(mut md) = self.reusable(vm) {
            md.as_match_data_mut().reset_from_region(region);
            self.set(md);
            return;
        }
        let spans = spans_of(region);
        save_spans(vm, subject, &spans, owner, origin);
        if let Some(md) = vm.current_match_data() {
            self.adopt(vm, md, direct);
        }
    }

    /// Make the substring match `start..end` of `owner` `$~`.
    // Not inlined into the walk in `builtins/string.rs`: the accessors
    // it uses are inlined here and are calls from there.
    #[inline(never)]
    pub(crate) fn save_span(&self, vm: &mut Executor, owner: Value, start: usize, end: usize) {
        if let Some(mut md) = self.reusable(vm) {
            md.as_match_data_mut().reset_span(start, end);
            self.set(md);
            return;
        }
        self.save_new_span(vm, owner, start, end);
    }

    #[cold]
    fn save_new_span(&self, vm: &mut Executor, owner: Value, start: usize, end: usize) {
        let md = MatchDataInner::from_byte_span(owner, start, end);
        let md = vm.new_match(md, MatchOrigin::Substring);
        self.adopt(vm, md, true);
    }

    /// The walk is over: its last match is `$~`, whatever the block
    /// left there, and is nobody's to rewrite any more. When Ruby took
    /// that MatchData — the block read `$~` in the last turn — `$~` is
    /// a second one like it, as after CRuby's `str_gsub`, which searches
    /// the last match once more to set the backref and gets a new
    /// object when the old one is busy.
    pub(crate) fn finish(&self, vm: &mut Executor) {
        let mut md = vm.temp_at(self.slot);
        if md.is_nil() {
            return;
        }
        if md.as_match_data().is_walk_owned() {
            md.as_match_data_mut().set_walk_owned(false);
        } else {
            // `md` stays in its slot, and holds everything the copy
            // refers to, while the copy is allocated.
            md = RValue::new_match_data_from_inner(md.as_match_data().clone()).pack();
        }
        self.set(md);
    }
}

/// Append one turn of a block walk to `buf`: the `stretch` of the
/// receiver since the previous match (its bytes, their encoding and
/// whether they are known to be 7-bit), then what the block answered.
/// The answer's `to_s`, when it is no String, runs before either is
/// appended. A String answer is appended from where it is, uncopied.
pub(crate) fn append_block_result(
    vm: &mut Executor,
    globals: &mut Globals,
    buf: &mut EncBuf,
    stretch: (&[u8], crate::value::Encoding, bool),
    result: Value,
    mapped: bool,
) -> Result<()> {
    let (piece, enc, seven_bit) = stretch;
    if !mapped && let Some(replace) = result.is_rstring_inner() {
        // Nothing below runs Ruby or allocates on the GC heap, so the
        // borrow of the block's result holds.
        buf.append_stretch(&globals.store, piece, enc, seven_bit)?;
        return buf.append_inner(&globals.store, replace);
    }
    let replace = block_result_to_inner(vm, globals, result, mapped)?;
    buf.append_stretch(&globals.store, piece, enc, seven_bit)?;
    buf.append_inner(&globals.store, &replace)
}

impl RegexpInner {
    /// The byte subject for `inner` when it is a byte-oriented string
    /// with 8-bit content and Onigmo has a codec for its encoding (after
    /// the regexp/subject encoding check); `None` when the text path
    /// (`regex_view`) applies.
    ///
    /// Only a real Regexp takes this path (`regexp_pattern`): a pattern
    /// coerced from a String was escaped from the String's surrogate
    /// view, so its source is not the raw bytes a native compile needs.
    pub(crate) fn native_subject<'a>(
        &self,
        vm: &mut Executor,
        globals: &mut Globals,
        inner: &'a RStringInner,
        regexp_pattern: bool,
    ) -> Result<Option<Subject<'a>>> {
        if !regexp_pattern {
            return Ok(None);
        }
        // Every subject's encoding is checked against the pattern's,
        // not only the ones that need a byte view of their own: a
        // `UTF8_VARIANTS` member other than UTF-8 holds UTF-8 bytes,
        // so it reads through the `&str` path below while CRuby
        // refuses to match a UTF-8 regexp against it (#1562).
        crate::builtins::prepare_match(vm, globals, self, inner)?;
        let Some(native) = Self::native_codec_for(inner) else {
            return Ok(None);
        };
        // CRuby refuses a regexp search over a broken string
        // (`rb_reg_prepare_re`: "invalid byte sequence").
        if !inner.is_valid_encoding() {
            return Err(MonorubyErr::argumenterr(format!(
                "invalid byte sequence in {}",
                inner.encoding().name()
            )));
        }
        Ok(Some(Subject::bytes(inner, native)))
    }

    /// Only for loops that never yield to Ruby. The caller owns storage
    /// and drops the cursor before any block can re-enter this regexp.
    pub(crate) fn begin_walk<'a>(
        &'a self,
        subject: &'a Subject<'_>,
        storage: &'a mut naraku_regex::MatchStorage,
    ) -> Option<naraku_regex::MatchIter<'a>> {
        let text = subject.as_text()?;
        let re = self.engine_for(text, Some(subject.is_ascii()));
        if re.prefer_iter(text.len()) {
            re.match_iter(text, storage)
        } else {
            None
        }
    }

    /// After a nonempty match Ruby and Naraku both resume at its end.
    /// After an empty match Ruby controls the next position (split may
    /// retry), and `\K` can separate the span from the attempted start.
    /// Drop the cursor, releasing its lock, before any manual continuation.
    pub(crate) fn walk_spans(
        &self,
        subject: &Subject,
        pos: usize,
        region: &mut naraku_regex::Region,
        walk: &mut Option<naraku_regex::MatchIter<'_>>,
    ) -> Result<bool> {
        let Some(iter) = walk else {
            return self.find_spans(subject, pos, region);
        };
        let _deadline = self.deadline();
        let Some(at) = iter.next_with_region(region).map_err(search_failed)? else {
            return Ok(false);
        };
        let (begin, end) = region.pos(0).unwrap();
        if begin >= end || begin != at {
            *walk = None;
        }
        Ok(true)
    }

    /// Search `subject` from byte offset `pos`, recording the match's
    /// registers into `region`. Never touches `$~`.
    pub(crate) fn find_spans(
        &self,
        subject: &Subject,
        pos: usize,
        region: &mut naraku_regex::Region,
    ) -> Result<bool> {
        let _deadline = self.deadline();
        let r = match (subject.as_text(), subject.native) {
            (Some(s), _) => self
                .engine_for(s, Some(subject.is_ascii()))
                .search_with_region(s.as_bytes(), pos, region),
            (None, Some(enc)) => self.native_regex(enc)?.search_bytes(
                subject.as_bytes(),
                pos,
                subject.len(),
                Some(region),
            ),
            (None, None) => unreachable!("a byte subject always has a codec"),
        };
        r.map(|r| r.is_some()).map_err(search_failed)
    }

    /// An anchored match at `pos` (`rb_reg_start_with_p`'s `onig_match`):
    /// only a match that begins exactly there counts, and nothing past
    /// `pos` is searched. Records the registers into `region`. Never
    /// touches `$~`.
    pub(crate) fn find_spans_at(
        &self,
        subject: &Subject,
        pos: usize,
        region: &mut naraku_regex::Region,
    ) -> Result<bool> {
        let _deadline = self.deadline();
        let r = match (subject.as_text(), subject.native) {
            (Some(s), _) => self
                .engine_for(s, Some(subject.is_ascii()))
                .match_at_with_region(s.as_bytes(), pos, region),
            (None, Some(enc)) => {
                self.native_regex(enc)?
                    .match_at_with_region(subject.as_bytes(), pos, region)
            }
            (None, None) => unreachable!("a byte subject always has a codec"),
        };
        r.map(|r| r.is_some()).map_err(search_failed)
    }

    /// The search `String#rindex` makes: the start positions from `start`
    /// down to 0 are tried in turn (one backward search, `\G` at `start`;
    /// the match may end past it), and the first match's registers are
    /// recorded into `region`. Never touches `$~`.
    pub(crate) fn find_spans_backward(
        &self,
        subject: &Subject,
        start: usize,
        region: &mut naraku_regex::Region,
    ) -> Result<bool> {
        let _deadline = self.deadline();
        let r = match (subject.as_text(), subject.native) {
            (Some(s), _) => self
                .engine_for(s, Some(subject.is_ascii()))
                .search_backward_with_region(s.as_bytes(), start, region),
            (None, Some(enc)) => {
                self.native_regex(enc)?
                    .search_bytes(subject.as_bytes(), start, 0, Some(region))
            }
            (None, None) => unreachable!("a byte subject always has a codec"),
        };
        r.map(|r| r.is_some()).map_err(search_failed)
    }

    /// The position a walk continues from after the match `start..end`
    /// found from `pos`: past a non-empty match, one character past an
    /// empty one (past the end to terminate).
    fn next_walk_pos(subject: &Subject, start: usize, end: usize) -> usize {
        if end > start {
            end
        } else if start >= subject.len() {
            subject.len() + 1
        } else {
            subject.next_char_boundary(start)
        }
    }
}

// Utility methods

impl RegexpInner {
    /// Resolve `re_val` to a `RegexpInner` and run `f` on it. Accepts:
    ///   - an existing `Regexp` (used in place);
    ///   - a `String` (treated as a regexp source, escaped via
    ///     `from_escaped`);
    ///   - any other object that responds to `to_str` (the returned
    ///     String is then treated as a regexp source).
    /// All `replace_*` entry points share this dispatch — keep it in
    /// one place so the to_str-coercion semantics stay consistent.
    fn with_coerced_regexp<R>(
        vm: &mut Executor,
        globals: &mut Globals,
        re_val: Value,
        f: impl FnOnce(&RegexpInner, &mut Executor, &mut Globals) -> Result<R>,
    ) -> Result<R> {
        if let Some(re) = re_val.is_regex() {
            return f(&re, vm, globals);
        }
        let s_owned;
        let view;
        let s: &str = if let Some(inner) = re_val.is_rstring_inner() {
            // `regex_view` instead of a plain UTF-8 read: a String
            // pattern in a byte-oriented encoding (ISO-8859-1,
            // BINARY, …) is matched through the same byte↔U+00XX
            // surrogate space as the haystack, so its 8-bit bytes
            // line up with the mapped haystack characters.
            view = inner.regex_view()?;
            &view
        } else {
            s_owned = re_val.coerce_to_pattern_str(vm, globals)?;
            &s_owned
        };
        let re = Self::from_escaped(s)?;
        f(&re, vm, globals)
    }

    /// Replaces the leftmost-first match with `replace`. `owner` is the
    /// String Value `subject` walks (for `$~`).
    pub(crate) fn replace_one(
        vm: &mut Executor,
        globals: &mut Globals,
        re_val: Value,
        subject: &Subject,
        owner: Value,
        replace: &RStringInner,
    ) -> Result<(RStringInner, bool)> {
        Self::with_coerced_regexp(vm, globals, re_val, |re, vm, globals| {
            re.replace_once(
                vm,
                &globals.store,
                subject,
                owner,
                replace,
                MatchOrigin::of(re_val),
            )
        })
    }

    /// Replaces the leftmost-first match with what the block answers for
    /// it. `owner` is the String Value `subject` walks (for `$~`); the
    /// matched chunk handed to the block is a copy, since the block may
    /// mutate the receiver.
    /// One replacement driven by a block. `bang` selects `sub!`'s
    /// contract over `sub`'s: CRuby's `sub!` runs `str_mod_check` after
    /// the yield and raises `RuntimeError: "string modified"` when the
    /// block changed the receiver at all (the snapshot of
    /// ruby/ruby#20626), while `sub` works from a copy and reports
    /// whatever the copy says.
    ///
    /// The splice always runs over bytes copied out before the yield:
    /// `subject` borrows the receiver's live buffer, which a block that
    /// mutates the receiver may reallocate. Once `sub!`'s check has
    /// passed, those bytes are still the receiver's.
    pub(crate) fn replace_one_block(
        vm: &mut Executor,
        globals: &mut Globals,
        re_val: Value,
        subject: &Subject,
        owner: Value,
        bh: BlockHandler,
        bang: bool,
    ) -> Result<(RStringInner, bool)> {
        Self::with_coerced_regexp(vm, globals, re_val, |re, vm, globals| {
            let mut region = ScratchRegion::take();
            if !re.find_spans(subject, 0, &mut region)? {
                vm.clear_capture_special_variables();
                return Ok((subject.to_inner(), false));
            }
            let spans = spans_of(&region);
            let (start, end) = spans[0].unwrap();
            save_spans(vm, subject, &spans, owner, MatchOrigin::of(re_val));
            let matched = subject.chunk(None, start..end);
            let before = subject.as_bytes().to_vec();
            let (view_enc, is_ascii, mapped) = (
                subject.view_encoding(),
                subject.is_ascii(),
                subject.mapped(),
            );
            let (rep_inner, haystack) = vm.with_temp_scope(|vm| {
                let snap = bang.then(|| take_str_snapshot(vm, owner));
                let result = vm.invoke_block_once(globals, bh, &[matched])?;
                // The answer's `to_s` runs before the receiver is checked
                // (`rb_obj_as_string`, then `str_mod_check`): it is Ruby
                // too, and may change the receiver as the block may.
                let rep_inner = block_result_to_inner(vm, globals, result, mapped)?;
                Ok::<_, MonorubyErr>((rep_inner, sub_haystack(owner, snap, before)?))
            })?;
            let res = RStringInner::sub_splice(
                &globals.store,
                &haystack,
                view_enc,
                is_ascii,
                start..end,
                &rep_inner,
            )?;
            Ok((res, true))
        })
    }

    /// Replaces all non-overlapping matches in `subject` with `replace`.
    /// `owner` is the String Value `subject` walks (for `$~`).
    pub(crate) fn replace_all(
        vm: &mut Executor,
        globals: &mut Globals,
        regexp: Value,
        subject: &Subject,
        owner: Value,
        replace: &RStringInner,
    ) -> Result<(RStringInner, bool)> {
        Self::with_coerced_regexp(vm, globals, regexp, |re, vm, globals| {
            re.replace_repeat(
                vm,
                &globals.store,
                subject,
                owner,
                replace,
                MatchOrigin::of(regexp),
            )
        })
    }

    /// Replaces all non-overlapping matches in `recv` with the result of
    /// calling `bh` for each match.
    ///
    /// Matching and splicing run against a frozen snapshot of `recv`, so
    /// they cannot read freed memory if the block reallocates the
    /// receiver (no use-after-free). The live `recv` is checked against
    /// the snapshot after each block call (`str_mod_check`, as
    /// ruby/ruby#20626 has it): any change raises `RuntimeError: "string
    /// modified"`.
    pub(crate) fn replace_all_block(
        vm: &mut Executor,
        globals: &mut Globals,
        re_val: Value,
        recv: Value,
        bh: BlockHandler,
    ) -> Result<(RStringInner, bool)> {
        Self::with_coerced_regexp(vm, globals, re_val, |re, vm, globals| {
            // Probe the live receiver first. Until the first match no
            // block runs, so nothing can reallocate the buffer under the
            // view, and a miss — the common case for a normalizing
            // `gsub(/[^allowed]/) { … }` — then costs one copy of the
            // receiver instead of a frozen snapshot plus a splice.
            vm.clear_capture_special_variables();
            let regexp_pattern = re_val.is_regex().is_some();
            let first = {
                let inner = recv.as_rstring_inner();
                let view;
                let subject = match re.native_subject(vm, globals, inner, regexp_pattern)? {
                    Some(subject) => subject,
                    None => {
                        view = inner.regex_view()?;
                        Subject::of(&view, inner)
                    }
                };
                let mut region = ScratchRegion::take();
                if !re.find_spans(&subject, 0, &mut region)? {
                    // What `splice_all` with no replacements would build.
                    return Ok((subject.to_inner(), false));
                }
                // Nothing matches before this position, so the real
                // walk over the snapshot can start here instead of
                // repeating the scan from the beginning.
                region.pos(0).unwrap().0
            };
            let snapshot = string_snapshot(recv);
            let tmp = vm.temp_len();
            vm.temp_push(snapshot);
            // The walk's view borrows the snapshot, so `$~` is cut from
            // it — in the receiver's encoding — rather than copied out
            // of the view as UTF-8.
            vm.set_match_haystack(snapshot);
            // Every `$~` the walk saves names this Regexp (`$~.names`,
            // `$~[:name]` inside the block) — `re_val` itself, which the
            // caller's frame roots — or is a substring match, for a
            // String pattern.
            let origin = MatchOrigin::of(re_val);
            let res = re.replace_all_block_inner(
                vm,
                globals,
                snapshot,
                recv,
                bh,
                first,
                regexp_pattern,
                origin,
            );
            vm.temp_clear(tmp);
            res
        })
    }

    fn replace_all_block_inner(
        &self,
        vm: &mut Executor,
        globals: &mut Globals,
        snapshot: Value,
        recv: Value,
        bh: BlockHandler,
        first: usize,
        regexp_pattern: bool,
        origin: MatchOrigin,
    ) -> Result<(RStringInner, bool)> {
        // `snapshot` is frozen and temp-rooted by the caller, so the
        // subject and the matched views stay valid across `invoke_block`.
        let inner = snapshot.as_rstring_inner();
        let view;
        let subject = match self.native_subject(vm, globals, inner, regexp_pattern)? {
            Some(subject) => subject,
            None => {
                view = inner.regex_view()?;
                Subject::of(&view, inner)
            }
        };
        let snap = StrSnapshot::new(recv, snapshot);
        let data = vm.get_block_data(globals, bh)?;
        // The result is built as CRuby's `str_gsub` builds it: after
        // each yield, the stretch since the previous match and then
        // what the block answered are appended, and the encoding settles
        // as they come (`EncBuf`) — so a piece the result cannot take is
        // refused right after the yield that produced it, or the one
        // after it for a stretch of the receiver, not once the walk is
        // over.
        let (bytes, enc, seven_bit) = (
            subject.as_bytes(),
            subject.view_encoding(),
            subject.is_ascii(),
        );
        let mut buf = EncBuf::with_capacity(enc, bytes.len());
        let mut copied = 0usize;

        vm.clear_capture_special_variables();
        // The non-overlapping walk of `str_gsub`, started at `first`
        // (the caller's probe found nothing before it): the search
        // resumes where a match ended, and one character further on
        // after an empty one (`Subject::after_match`).
        let mut region = ScratchRegion::take();
        let mut pos = first;
        let mut changed = false;
        let backref = WalkBackref::new(vm);
        // A surrogate image that reads one character per byte has its
        // spans turned into byte offsets of the string it stands for
        // (`save_spans`), so the registers are not what `$~` holds.
        let direct = !(subject.mapped()
            && subject
                .as_text()
                .is_some_and(|s| s.chars().count() == inner.len()));
        while pos <= subject.len() {
            if !self.find_spans(&subject, pos, &mut region)? {
                break;
            }
            let (start, end) = region.pos(0).unwrap();
            pos = subject.after_match(start, end);
            changed = true;

            backref.save_region(vm, &subject, &region, snapshot, origin, direct);
            let matched = subject.chunk(Some(snapshot), start..end);
            let result = vm.invoke_block(globals, &data, &[matched])?;
            // The answer's `to_s` is Ruby as the block is, and runs
            // before the receiver is checked (`rb_obj_as_string`, then
            // `str_mod_check`).
            let result = vm.obj_as_string(globals, result)?;
            snap.check(recv)?;
            append_block_result(
                vm,
                globals,
                &mut buf,
                (&bytes[copied..start], enc, seven_bit),
                result,
                subject.mapped(),
            )?;
            copied = end;
        }

        // CRuby's `str_gsub` sets `$~` to *its* last match once the walk
        // is over, so a block that matched something of its own does not
        // leave that behind as the caller's backref.
        backref.finish(vm);
        buf.append_stretch(&globals.store, &bytes[copied..], enc, seven_bit)?;
        Ok((buf.finish(), changed))
    }

    /// Replaces the first match in `subject` using hash lookup. The
    /// matched text is looked up as a key in the hash via `Hash#[]` so
    /// that any user-defined `default` / `default_proc` fires; values
    /// are coerced via `to_s`. `owner` is the String Value `subject`
    /// walks (for `$~`).
    ///
    /// The lookup can run Ruby (a default proc, a redefined `default`,
    /// the value's `to_s`) that changes the receiver `subject` borrows,
    /// so the splice runs over a copy of its bytes, as
    /// [`Self::replace_one_block`]'s does, and `sub!` checks the
    /// receiver the way it checks it after a block.
    pub(crate) fn replace_one_hash(
        vm: &mut Executor,
        globals: &mut Globals,
        re_val: Value,
        subject: &Subject,
        owner: Value,
        hash_val: Value,
        bang: bool,
    ) -> Result<(RStringInner, bool)> {
        Self::with_coerced_regexp(vm, globals, re_val, |re, vm, globals| {
            let mut region = ScratchRegion::take();
            if !re.find_spans(subject, 0, &mut region)? {
                vm.clear_capture_special_variables();
                return Ok((subject.to_inner(), false));
            }
            let spans = spans_of(&region);
            let (start, end) = spans[0].unwrap();
            save_spans(vm, subject, &spans, owner, MatchOrigin::of(re_val));
            let key = subject.chunk(None, start..end);
            let before = subject.as_bytes().to_vec();
            let (view_enc, is_ascii, mapped) = (
                subject.view_encoding(),
                subject.is_ascii(),
                subject.mapped(),
            );
            let (rep_inner, haystack) = vm.with_temp_scope(|vm| {
                let snap = bang.then(|| take_str_snapshot(vm, owner));
                let rep_inner = lookup_hash_replacement(vm, globals, hash_val, key, mapped)?;
                Ok::<_, MonorubyErr>((rep_inner, sub_haystack(owner, snap, before)?))
            })?;
            let res = RStringInner::sub_splice(
                &globals.store,
                &haystack,
                view_enc,
                is_ascii,
                start..end,
                &rep_inner,
            )?;
            Ok((res, true))
        })
    }

    /// Replaces all non-overlapping matches in `recv` using hash lookup.
    /// Like `replace_all_block`: matches against a frozen snapshot (no
    /// use-after-free if a hash `default_proc` mutates the receiver) and
    /// raises "string modified" on any change to the receiver after each
    /// lookup (`str_mod_check`, as ruby/ruby#20626 has it).
    pub(crate) fn replace_all_hash(
        vm: &mut Executor,
        globals: &mut Globals,
        re_val: Value,
        recv: Value,
        hash_val: Value,
    ) -> Result<(RStringInner, bool)> {
        Self::with_coerced_regexp(vm, globals, re_val, |re, vm, globals| {
            if let Some(res) = re.replace_all_hash_plain(vm, globals, re_val, recv, hash_val)? {
                return Ok(res);
            }
            let subject = string_snapshot(recv);
            let tmp = vm.temp_len();
            vm.temp_push(subject);
            vm.set_match_haystack(subject);
            let res = re.replace_all_hash_inner(vm, globals, re_val, subject, recv, hash_val);
            vm.temp_clear(tmp);
            res
        })
    }

    /// `gsub(regex, hash)` when nothing between two matches can run
    /// Ruby: the hash's `default` is still the builtin and it has no
    /// default proc (see [`lookup_hash_replacement`] for what a miss
    /// runs), and every replacement it yields is a String or nil (a
    /// miss answers the stored default, nil unless `Hash.new(x)`). Then
    /// the receiver cannot change under the scan, so it is matched in
    /// place with no snapshot and no per-match length check; one onigmo
    /// `Region` serves every match instead of one allocated and freed
    /// per match; and `$~` is built once, for the last match, which is
    /// all a caller can observe. `None` when the shape does not qualify
    /// (the subject is byte-mapped, or a value would need `to_s`):
    /// nothing observable has happened by then, so the generic path
    /// starts over.
    fn replace_all_hash_plain(
        &self,
        vm: &mut Executor,
        globals: &mut Globals,
        re_val: Value,
        recv: Value,
        hash_val: Value,
    ) -> Result<Option<(RStringInner, bool)>> {
        let hash = Hashmap::new(hash_val);
        if hash.defalut_proc().is_some()
            || !crate::builtins::hash::hash_default_is_builtin(&globals.store, hash_val.class())
        {
            return Ok(None);
        }
        let miss = hash.defalut_value().unwrap_or_default();
        if !miss.is_nil() && miss.is_rstring_inner().is_none() {
            return Ok(None);
        }
        let recv_inner = recv.as_rstring_inner();
        if recv_inner.needs_byte_mapping() || recv_inner.encoding().is_wide() {
            return Ok(None);
        }
        let given: &str = recv_inner.check_utf8()?;
        // The replacement a hash value stands for: nil is the empty
        // string, a String is itself, anything else would need `to_s`
        // (`None`: the generic path's business).
        let inner_of = |value: Value| -> Option<RStringInner> {
            if value.is_nil() {
                Some(RStringInner::from_str_scanned(""))
            } else {
                value.is_rstring_inner().cloned()
            }
        };

        let mut replacements: Vec<(std::ops::Range<usize>, RStringInner)> = vec![];
        // The groups of the last match: the region below is cleared by
        // the search that finds nothing more, so they are copied out.
        let mut last: smallvec::SmallVec<[Option<(usize, usize)>; 2]> = smallvec::SmallVec::new();
        vm.clear_capture_special_variables();

        if let Some(set) = self.single_byte_class()
            && recv_inner.is_ascii_only()
        {
            // A single-byte class over an ASCII-only subject: every
            // match is one byte, found by a table lookup; the engine is
            // not entered at all. One key is looked up per distinct
            // byte — the map cannot change under the scan, so the
            // value is the same for every occurrence.
            let bytes = given.as_bytes();
            let mut seen: smallvec::SmallVec<[(u8, RStringInner); 8]> = smallvec::SmallVec::new();
            for (i, &b) in bytes.iter().enumerate() {
                if set[(b >> 6) as usize] & (1u64 << (b & 63)) == 0 {
                    continue;
                }
                let rep = match seen.iter().find(|(sb, _)| *sb == b) {
                    Some((_, rep)) => rep.clone(),
                    None => {
                        let key = string_substring(recv, i, i + 1);
                        let Some(rep) = inner_of(hash.get(key, vm, globals)?.unwrap_or(miss)) else {
                            return Ok(None);
                        };
                        seen.push((b, rep.clone()));
                        rep
                    }
                };
                replacements.push((i..i + 1, rep));
            }
            if let Some((range, _)) = replacements.last() {
                last.push(Some((range.start, range.end)));
            }
            let is_empty = replacements.is_empty();
            let res = RStringInner::splice_all(
                &globals.store,
                given.as_bytes(),
                recv_inner.encoding(),
                recv_inner.is_ascii_only(),
                &replacements,
            )?;
            if !is_empty {
                vm.save_capture_spans(&last, given, MatchOrigin::of(re_val));
            }
            return Ok(Some((res, !is_empty)));
        }

        // Same walk as `replace_repeat`: past a non-empty match, and by
        // one Unicode scalar past an empty one (past EOS to terminate),
        // so the zero-width matches CRuby yields are all seen.
        let engine = self.engine_for(given, Some(given.is_ascii()));
        let _deadline = self.deadline();
        let mut region = ScratchRegion::take();
        let mut pos = 0usize;
        while pos <= given.len() {
            let found = engine
                .search_with_region(given.as_bytes(), pos, &mut region)
                .map_err(|err| {
                    match_timed_out(&err).unwrap_or_else(|| MonorubyErr::regexerr(format!("{err}")))
                })?;
            if found.is_none() {
                break;
            }
            let (start, end) = region.pos(0).unwrap();
            // A String key probes vm-free (`HashRef::get`), so no Ruby
            // runs here either. `hash_val` may be a subclass instance or
            // carry a singleton `[]`: the probe is what CRuby's
            // `rb_hash_aref` does regardless.
            let key = string_substring(recv, start, end);
            let Some(rep) = inner_of(hash.get(key, vm, globals)?.unwrap_or(miss)) else {
                return Ok(None);
            };
            replacements.push((start..end, rep));
            last.clear();
            last.extend((0..region.len()).map(|i| region.pos(i)));
            pos = if end > start {
                end
            } else if start >= given.len() {
                given.len() + 1
            } else {
                let mut next = start + 1;
                while next < given.len() && !given.is_char_boundary(next) {
                    next += 1;
                }
                next
            };
        }

        let is_empty = replacements.is_empty();
        let res = RStringInner::splice_all(
            &globals.store,
            given.as_bytes(),
            recv_inner.encoding(),
            recv_inner.is_ascii_only(),
            &replacements,
        )?;
        if !is_empty {
            vm.save_capture_spans(&last, given, MatchOrigin::of(re_val));
        }
        Ok(Some((res, !is_empty)))
    }

    fn replace_all_hash_inner(
        &self,
        vm: &mut Executor,
        globals: &mut Globals,
        re_val: Value,
        snapshot: Value,
        recv: Value,
        hash_val: Value,
    ) -> Result<(RStringInner, bool)> {
        let inner = snapshot.as_rstring_inner();
        let view;
        let regexp_pattern = re_val.is_regex().is_some();
        let subject = match self.native_subject(vm, globals, inner, regexp_pattern)? {
            Some(subject) => subject,
            None => {
                view = inner.regex_view()?;
                Subject::of(&view, inner)
            }
        };
        let snap = StrSnapshot::new(recv, snapshot);
        // Built as `replace_all_block_inner` builds its result: appended
        // after each lookup, which may run Ruby (a default proc).
        let (bytes, enc, seven_bit) = (
            subject.as_bytes(),
            subject.view_encoding(),
            subject.is_ascii(),
        );
        let mut buf = EncBuf::with_capacity(enc, bytes.len());
        let mut copied = 0usize;
        let mut is_empty = true;

        vm.clear_capture_special_variables();
        let mut region = ScratchRegion::take();
        let mut pos = 0usize;
        while pos <= subject.len() {
            if !self.find_spans(&subject, pos, &mut region)? {
                break;
            }
            let spans = spans_of(&region);
            let (start, end) = spans[0].unwrap();
            pos = subject.after_match(start, end);

            let key = subject.chunk(Some(snapshot), start..end);
            save_spans(vm, &subject, &spans, snapshot, MatchOrigin::of(re_val));
            let replacement =
                lookup_hash_replacement(vm, globals, hash_val, key, subject.mapped())?;
            snap.check(recv)?;
            buf.append_stretch(&globals.store, &bytes[copied..start], enc, seven_bit)?;
            buf.append_inner(&globals.store, &replacement)?;
            copied = end;
            is_empty = false;
        }

        buf.append_stretch(&globals.store, &bytes[copied..], enc, seven_bit)?;
        Ok((buf.finish(), !is_empty))
    }

    /// `byte_pos` is a byte offset into `given`, already converted from
    /// the caller's character position and clamped to a char boundary
    /// (see `String#match`, which does the conversion against the
    /// subject's cached code range).
    pub(crate) fn match_one(
        vm: &mut Executor,
        globals: &mut Globals,
        re: Regexp,
        given: &str,
        block: Option<BlockHandler>,
        byte_pos: usize,
    ) -> Result<Value> {
        match re.captures_from_pos(given, byte_pos, vm, MatchOrigin::Regexp(re.as_val()))? {
            None => Ok(Value::nil()),
            Some(captures) => {
                // `captures_from_pos` has just saved this match as `$~`
                // (with the Regexp attached), and
                // that object *is* the result — `str.match(re).equal?($~)`
                // holds in CRuby — so hand it back rather than building
                // a second MatchData with a second haystack view. A
                // builtin always runs inside a Ruby frame, so the svar
                // container the save went to exists.
                let _ = captures;
                let match_data = vm
                    .current_match_data()
                    .expect("`$~` was saved by captures_from_pos");
                if let Some(bh) = block {
                    vm.invoke_block_once(globals, bh, &[match_data])
                } else {
                    Ok(match_data)
                }
            }
        }
    }

    /// `StringScanner` primitive: match `sub` (the byte suffix at the scan
    /// position, already a valid engine view) either anchored at its start
    /// (`onig_match`) or as a forward search (`onig_search`), recording the
    /// registers into the caller's reusable `region`. Returns whether it
    /// matched; the caller reads the offsets (relative to `sub`) from the
    /// region. Never touches `$~`. `ascii` is the subject's cached code
    /// range (7-bit or not) — the scanner calls this once per token on
    /// an ever-shorter suffix, so it must not be probed here.
    pub(crate) fn strscan_match(
        &self,
        sub: &str,
        anchored: bool,
        ascii: bool,
        region: &mut naraku_regex::Region,
    ) -> Result<bool> {
        let engine = self.engine_for(sub, Some(ascii));
        let _deadline = self.deadline();
        let r = if anchored {
            engine.match_at_with_region(sub.as_bytes(), 0, region)
        } else {
            engine.search_with_region(sub.as_bytes(), 0, region)
        };
        r.map(|r| r.is_some()).map_err(capture_failed)
    }

    /// [`strscan_match`](Self::strscan_match) for a non-UTF-8 subject
    /// with a native Onigmo codec (`enc`, from `onigmo_encoding_for`):
    /// `sub` is the raw byte suffix at the scan position, matched by the
    /// source bytes compiled under that codec, so the registers are raw
    /// byte offsets into `sub`.
    pub(crate) fn strscan_match_bytes(
        &self,
        sub: &[u8],
        anchored: bool,
        enc: OnigmoEncoding,
        region: &mut naraku_regex::Region,
    ) -> Result<bool> {
        let native = self.native_regex(enc)?;
        let _deadline = self.deadline();
        let r = if anchored {
            native.match_at_with_region(sub, 0, region)
        } else {
            native.search_with_region(sub, 0, region)
        };
        r.map(|r| r.is_some()).map_err(capture_failed)
    }

    /// Byte-oriented twin of [`match_pred`](Self::match_pred): whether the
    /// source bytes compiled under `enc` match `bytes` at or after
    /// `byte_pos`. Does NOT set `$~`.
    pub(crate) fn match_pred_bytes(
        &self,
        bytes: &[u8],
        enc: OnigmoEncoding,
        byte_pos: usize,
    ) -> Result<bool> {
        let native = self.native_regex(enc)?;
        let _deadline = self.deadline();
        // A predicate needs no capture groups: naraku's existence search,
        // which may answer from its DFA without the backtracker.
        native.is_match_from(bytes, byte_pos).map_err(search_failed)
    }

    /// A seven-bit subject in UTF-8, US-ASCII or BINARY takes this
    /// engine without conversion or a source re-read. Exclude /n even
    /// on ASCII: the slow path for a later non-ASCII operand must not
    /// invoke a Ruby warning handler from the frameless inline.
    #[cfg(target_arch = "x86_64")]
    pub(crate) fn predicate_site(&self) -> Option<naraku_regex::PredicateSite<'_>> {
        use crate::value::Encoding;
        if !self.initialized()
            || self.timeout != 0
            || self.option() & Self::NOENCODING != 0
            || self.encoding != OnigmoEncoding::UTF8
            || !(self.declared_encoding == Encoding::UsAscii
                || (self.fixed_encoding && self.declared_encoding == Encoding::UTF8))
        {
            return None;
        }
        self.regex.predicate_site()
    }

    #[cfg(target_arch = "x86_64")]
    pub(crate) fn finish_predicate(&self, bytes: &[u8], result: i64) -> Result<bool> {
        let _deadline = self.deadline();
        self.regex
            .predicate_site()
            .expect("inlined regexp")
            .finish(bytes, result)
            .map_err(search_failed)
    }

    /// Like `match_one` but returns only a boolean and does NOT set `$~`.
    pub(crate) fn match_pred(
        re: &RegexpInner,
        given: &str,
        char_pos: usize,
    ) -> Result<bool> {
        // `char_pos == given.chars().count()` (the end-of-string
        // anchor position) is a legal starting point in CRuby —
        // `/\Az/.match?("", 0)` finds the zero-width match at byte
        // 0. `nth` returns `None` for that boundary, so handle it
        // explicitly before falling through.
        let byte_pos = if char_pos == 0 {
            0
        } else {
            match given.char_indices().nth(char_pos) {
                Some((pos, _)) => pos,
                None if char_pos == given.chars().count() => given.len(),
                None => return Ok(false),
            }
        };
        // A predicate needs no capture groups: naraku's existence search,
        // which may answer from its DFA without the backtracker.
        let _deadline = re.deadline();
        re.engine_for(given, None)
            .is_match_from(given.as_bytes(), byte_pos)
            .map_err(search_failed)
    }

    /// `String#scan` without a block over `subject` (the walk of
    /// `snapshot`, a frozen copy of the receiver): the matches, or the
    /// groups of each. `$~` is left at the last match.
    pub(crate) fn scan(
        &self,
        vm: &mut Executor,
        snapshot: Value,
        subject: &Subject,
        origin: MatchOrigin,
    ) -> Result<Vec<Value>> {
        let mut ary = vec![];
        let mut last: Option<Spans> = None;
        vm.clear_capture_special_variables();
        let mut storage = naraku_regex::MatchStorage::default();
        let mut walk = self.begin_walk(subject, &mut storage);
        let mut region = ScratchRegion::take();
        let mut pos = 0usize;
        while pos <= subject.len() {
            if !self.walk_spans(subject, pos, &mut region, &mut walk)? {
                break;
            }
            let spans = spans_of(&region);
            let (start, end) = spans[0].unwrap();
            match spans.len() {
                0 => unreachable!(),
                1 => ary.push(subject.chunk(Some(snapshot), start..end)),
                len => {
                    let mut vec = vec![];
                    for &span in &spans[1..len] {
                        match span {
                            Some((s, e)) => vec.push(subject.chunk(Some(snapshot), s..e)),
                            None => vec.push(Value::nil()),
                        }
                    }
                    ary.push(Value::array_from_vec(vec));
                }
            }
            last = Some(spans);
            pos = Self::next_walk_pos(subject, start, end);
        }
        drop(walk);

        if let Some(spans) = last {
            save_spans(vm, subject, &spans, snapshot, origin);
        }
        Ok(ary)
    }
}

impl RegexpInner {
    /// Replace all matches for `self` in `subject` with `replace`.
    ///
    /// ### return
    /// `(replaced: RStringInner, is_replaced?: bool)`. The result is in
    /// `subject.view_encoding()` unless a replacement's non-ASCII content
    /// settled another (`splice_all`).
    fn replace_repeat(
        &self,
        vm: &mut Executor,
        store: &Store,
        subject: &Subject,
        owner: Value,
        replace: &RStringInner,
        origin: MatchOrigin,
    ) -> Result<(RStringInner, bool)> {
        // The result is built in one forward pass, as CRuby's `str_gsub`
        // builds it: the stretch up to each match and the match's
        // expansion appended in turn, and the encoding settled as they
        // come (`EncBuf`).
        let (bytes, enc, seven_bit) = (
            subject.as_bytes(),
            subject.view_encoding(),
            subject.is_ascii(),
        );
        let mut buf = EncBuf::with_capacity(enc, bytes.len());
        let mut copied = 0usize;
        vm.clear_capture_special_variables();
        let mut last: Option<Spans> = None;
        let mut storage = naraku_regex::MatchStorage::default();
        let mut walk = self.begin_walk(subject, &mut storage);
        let mut region = ScratchRegion::take();
        let mut pos = 0usize;
        while pos <= subject.len() {
            if !self.walk_spans(subject, pos, &mut region, &mut walk)? {
                break;
            }
            let spans = spans_of(&region);
            let (start, end) = spans[0].unwrap();
            let rep = self.expand_backref(store, replace, subject, &spans)?;
            buf.append_stretch(store, &bytes[copied..start], enc, seven_bit)?;
            buf.append_inner(store, &rep)?;
            copied = end;
            last = Some(spans);
            pos = Self::next_walk_pos(subject, start, end);
        }
        drop(walk);
        let is_empty = last.is_none();
        buf.append_stretch(store, &bytes[copied..], enc, seven_bit)?;
        let res = buf.finish();

        if let Some(spans) = last {
            save_spans(vm, subject, &spans, owner, origin);
        }

        Ok((res, !is_empty))
    }

    /// Expand backreference sequences in `replace` (the raw bytes of the
    /// replacement template, in whatever encoding it carries) using
    /// `captures` against `subject` (the original haystack). Recognises:
    ///
    /// - `\0`, `\1`-`\9`: numbered captures (`\0` is the full match).
    /// - `\&`: same as `\0` (full match).
    /// - `` \` ``: pre-match (everything before the match).
    /// - `\'`: post-match (everything after the match).
    /// - `\+`: highest-numbered participating capture.
    /// - `\k<name>`: named capture by `<name>`.
    /// - `\\`: literal backslash.
    /// - Trailing `\` is left as a literal backslash.
    /// - Other `\X` sequences are passed through verbatim.
    ///
    /// This is CRuby's `rb_reg_regsub`, its encoding included: a template
    /// with no escape in it is the replacement as it is, and one with an
    /// escape is rebuilt in an [`EncBuf`] that starts empty and BINARY,
    /// the template's stretches appended in the template's encoding and
    /// the captured text in the subject's — so `"x".b + "\\1"` over
    /// `"é"` comes out UTF-8, and the first non-ASCII stretch decides
    /// which of the two a later one of the other encoding cannot join
    /// (`Encoding::CompatibilityError`, the buffer's encoding named
    /// first).
    fn expand_backref(
        &self,
        store: &Store,
        replace: &RStringInner,
        subject: &Subject,
        spans: &[Option<(usize, usize)>],
    ) -> Result<RStringInner> {
        if replace.encoding().is_wide() {
            return self.expand_backref_wide(store, replace, subject, spans);
        }
        let given = subject.as_bytes();
        let given_enc = subject.view_encoding();
        let given_7bit = subject.is_ascii();
        let bytes = replace.as_bytes();
        let enc = replace.encoding();
        let mut val = Expansion::new(bytes.len());
        let group = |i: usize| -> Option<&[u8]> {
            spans.get(i).copied().flatten().map(|(s, e)| &given[s..e])
        };
        let mut i = 0;
        while i < bytes.len() {
            if bytes[i] != b'\\' {
                // Skip the run up to the next backslash; it is copied as
                // a stretch of the template when an escape follows.
                let run = bytes[i..]
                    .iter()
                    .position(|&b| b == b'\\')
                    .unwrap_or(bytes.len() - i);
                i += run;
                continue;
            }
            if i + 1 >= bytes.len() {
                // Trailing backslash: copied verbatim (CRuby leaves it).
                i += 1;
                continue;
            }
            // The template up to the backslash, in its own encoding.
            val.stretch(store, bytes, i, enc)?;
            let next = bytes[i + 1];
            match next {
                b'0'..=b'9' => {
                    if let Some(m) = group((next - b'0') as usize) {
                        val.captured(store, m, given_enc, given_7bit)?;
                    }
                    i += 2;
                }
                b'&' => {
                    if let Some(m) = group(0) {
                        val.captured(store, m, given_enc, given_7bit)?;
                    }
                    i += 2;
                }
                b'`' => {
                    if let Some((start, _)) = spans.first().copied().flatten() {
                        val.captured(store, &given[..start], given_enc, given_7bit)?;
                    }
                    i += 2;
                }
                b'\'' => {
                    if let Some((_, end)) = spans.first().copied().flatten() {
                        val.captured(store, &given[end..], given_enc, given_7bit)?;
                    }
                    i += 2;
                }
                b'+' => {
                    // Highest-numbered participating capture *group*
                    // (1..). If the regex has no capture groups —
                    // even when there's a full match — `\+` expands
                    // to the empty string, matching CRuby.
                    let mut idx = spans.len();
                    while idx > 1 {
                        idx -= 1;
                        if let Some(m) = group(idx) {
                            val.captured(store, m, given_enc, given_7bit)?;
                            break;
                        }
                    }
                    i += 2;
                }
                b'\\' => {
                    val.template(store, &bytes[i + 1..i + 2], enc)?;
                    i += 2;
                }
                b'k' => {
                    // `\k<name>` — named backreference.
                    if i + 2 < bytes.len() && bytes[i + 2] == b'<' {
                        if let Some(end_off) = bytes[i + 3..].iter().position(|&b| b == b'>') {
                            let name_start = i + 3;
                            let name_end = name_start + end_off;
                            let name = &bytes[name_start..name_end];
                            // Onigmo allows multiple groups to share
                            // a name; pick the highest-numbered one
                            // that participated, matching CRuby.
                            let members = self.get_group_members(name);
                            let mut chosen: Option<usize> = None;
                            for &m_idx in members.iter() {
                                if group(m_idx as usize).is_some() {
                                    chosen = Some(m_idx as usize);
                                }
                            }
                            if let Some(m) = chosen.and_then(group) {
                                val.captured(store, m, given_enc, given_7bit)?;
                            }
                            i = name_end + 1;
                            val.skip_to(i);
                            continue;
                        }
                    }
                    // Malformed `\k…`: copied verbatim.
                    val.template(store, &bytes[i..i + 2], enc)?;
                    i += 2;
                }
                _ => {
                    // Unknown `\X`: kept as-is (preserves e.g. `\d`); the
                    // rest of a multibyte X is copied by the next run.
                    val.template(store, &bytes[i..i + 2], enc)?;
                    i += 2;
                }
            }
            val.skip_to(i);
        }
        val.finish(store, replace)
    }

    /// [`expand_backref`](Self::expand_backref) for a UTF-16 / UTF-32
    /// template, whose backslash and digits are code units rather than
    /// bytes; the captured text is the subject's own bytes, in the same
    /// encoding.
    fn expand_backref_wide(
        &self,
        store: &Store,
        replace: &RStringInner,
        subject: &Subject,
        spans: &[Option<(usize, usize)>],
    ) -> Result<RStringInner> {
        let given = subject.as_bytes();
        let given_enc = subject.view_encoding();
        let given_7bit = subject.is_ascii();
        let enc = replace.encoding();
        let w = enc.unit_width();
        let bytes = replace.as_bytes();
        let unit = |i: usize| -> Option<u32> {
            bytes
                .get(i..i + w)
                .and_then(|u| crate::value::enc_codepoint(enc, u))
        };
        let mut val = Expansion::new(bytes.len());
        let group = |i: usize| -> Option<&[u8]> {
            spans.get(i).copied().flatten().map(|(s, e)| &given[s..e])
        };
        let mut i = 0;
        while i < bytes.len() {
            let Some(next) = unit(i).filter(|&c| c == b'\\' as u32).and(unit(i + w)) else {
                i = (i + w).min(bytes.len());
                continue;
            };
            val.stretch(store, bytes, i, enc)?;
            let mut consumed = 2 * w;
            match u8::try_from(next).unwrap_or(0) {
                d @ b'0'..=b'9' => {
                    if let Some(m) = group((d - b'0') as usize) {
                        val.captured(store, m, given_enc, given_7bit)?;
                    }
                }
                b'&' => {
                    if let Some(m) = group(0) {
                        val.captured(store, m, given_enc, given_7bit)?;
                    }
                }
                b'`' => {
                    if let Some((start, _)) = spans.first().copied().flatten() {
                        val.captured(store, &given[..start], given_enc, given_7bit)?;
                    }
                }
                b'\'' => {
                    if let Some((_, end)) = spans.first().copied().flatten() {
                        val.captured(store, &given[end..], given_enc, given_7bit)?;
                    }
                }
                b'+' => {
                    let mut idx = spans.len();
                    while idx > 1 {
                        idx -= 1;
                        if let Some(m) = group(idx) {
                            val.captured(store, m, given_enc, given_7bit)?;
                            break;
                        }
                    }
                }
                b'\\' => val.template(store, &bytes[i + w..i + 2 * w], enc)?,
                b'k' if unit(i + 2 * w) == Some(b'<' as u32) => {
                    // `\k<name>`: the name's units up to `>`, looked up
                    // as the bytes Onigmo registered them under.
                    let name_start = i + 3 * w;
                    let mut j = name_start;
                    while j + w <= bytes.len() && unit(j) != Some(b'>' as u32) {
                        j += w;
                    }
                    if j + w <= bytes.len() {
                        let name = &bytes[name_start..j];
                        let mut chosen: Option<usize> = None;
                        for &m_idx in self.get_group_members(name).iter() {
                            if group(m_idx as usize).is_some() {
                                chosen = Some(m_idx as usize);
                            }
                        }
                        if let Some(m) = chosen.and_then(group) {
                            val.captured(store, m, given_enc, given_7bit)?;
                        }
                        consumed = j + w - i;
                    } else {
                        val.template(store, &bytes[i..i + 2 * w], enc)?;
                    }
                }
                _ => val.template(store, &bytes[i..i + 2 * w], enc)?,
            }
            i += consumed;
            val.skip_to(i);
        }
        val.finish(store, replace)
    }

    /// Replaces the leftmost-first match for `self` in `subject` with
    /// `replace`.
    fn replace_once(
        &self,
        vm: &mut Executor,
        store: &Store,
        subject: &Subject,
        owner: Value,
        replace: &RStringInner,
        origin: MatchOrigin,
    ) -> Result<(RStringInner, bool)> {
        let mut region = ScratchRegion::take();
        if !self.find_spans(subject, 0, &mut region)? {
            vm.clear_capture_special_variables();
            return Ok((subject.to_inner(), false));
        }
        let spans = spans_of(&region);
        let (start, end) = spans[0].unwrap();
        let rep = self.expand_backref(store, replace, subject, &spans)?;
        let res = RStringInner::sub_splice(
            store,
            subject.as_bytes(),
            subject.view_encoding(),
            subject.is_ascii(),
            start..end,
            &rep,
        )?;
        save_spans(vm, subject, &spans, owner, origin);
        Ok((res, true))
    }
}

/// Coerce the result of a `String#sub`/`#gsub` block (or the value a
/// Hash replacement answered) to an `RStringInner`, as CRuby's
/// `rb_obj_as_string` does: the object's `to_s`, and the default
/// `#<Class:0x…>` rendering of the object when that answers something
/// else than a String. Returns the `RStringInner` directly so callers
/// don't have to round-trip through `String` and re-classify.
///
/// A String (the result itself, or what its `to_s` answered) is taken
/// as it is — its bytes under its own encoding — so a BINARY value with
/// 8-bit content splices as those bytes and `splice_all` settles the
/// result's encoding from it (#1378). Callers (e.g. `replace_all_block`)
/// layer their own `Encoding::CompatibilityError` checks on top.
fn block_result_to_inner(
    vm: &mut Executor,
    globals: &mut Globals,
    v: Value,
    mapped: bool,
) -> Result<RStringInner> {
    // When the surrounding replace runs in surrogate space (`mapped`),
    // a String result must be forward-mapped so its 8-bit bytes splice
    // as U+00XX characters and survive the caller's final decode.
    let as_replacement = |inner: &RStringInner| {
        if mapped {
            RStringInner::from_string_scanned(map_bytes_to_utf8(inner.as_bytes()))
        } else {
            inner.clone()
        }
    };
    // A `to_s` that answers something else than a String is replaced by
    // the default rendering of the value, not by a rendering of what it
    // answered (#2730).
    let s = vm.obj_as_string(globals, v)?;
    Ok(as_replacement(s.as_rstring_inner()))
}

/// The buffer `rb_reg_regsub` builds a replacement template's expansion
/// in: created at the first escape (a template with none is returned as
/// it is), empty and BINARY, and appended to in order — the template's
/// stretches in the template's encoding, the captured text in the
/// subject's — so that its encoding settles as [`EncBuf`] settles it.
struct Expansion {
    buf: Option<EncBuf>,
    /// Where the template stretch not yet appended starts.
    p: usize,
    cap: usize,
}

impl Expansion {
    fn new(cap: usize) -> Self {
        Expansion {
            buf: None,
            p: 0,
            cap,
        }
    }

    /// The template's bytes from the last escape up to `at` (the start
    /// of the next one), creating the buffer at the first escape.
    fn stretch(
        &mut self,
        store: &Store,
        template: &[u8],
        at: usize,
        enc: crate::value::Encoding,
    ) -> Result<()> {
        let cap = self.cap;
        let buf = self
            .buf
            .get_or_insert_with(|| EncBuf::with_capacity(crate::value::Encoding::Ascii8, cap));
        buf.append(store, &template[self.p..at], enc, false)
    }

    /// A piece of the template that stands for itself (`\\`, an
    /// unknown `\X`).
    fn template(&mut self, store: &Store, piece: &[u8], enc: crate::value::Encoding) -> Result<()> {
        self.buf.as_mut().unwrap().append(store, piece, enc, false)
    }

    /// Captured text: the subject's own bytes.
    fn captured(
        &mut self,
        store: &Store,
        piece: &[u8],
        enc: crate::value::Encoding,
        known_7bit: bool,
    ) -> Result<()> {
        self.buf
            .as_mut()
            .unwrap()
            .append(store, piece, enc, known_7bit)
    }

    /// The escape just handled ends at `i`; the next stretch starts there.
    fn skip_to(&mut self, i: usize) {
        self.p = i;
    }

    /// The expansion: the template itself when it held no escape, else
    /// the buffer with the template's tail appended.
    fn finish(self, store: &Store, template: &RStringInner) -> Result<RStringInner> {
        match self.buf {
            None => Ok(template.clone()),
            Some(mut buf) => {
                buf.append(
                    store,
                    &template.as_bytes()[self.p..],
                    template.encoding(),
                    false,
                )?;
                Ok(buf.finish())
            }
        }
    }
}

/// What `hash_val` yields for the matched text `key`: CRuby's
/// `rb_hash_aref`, see [`lookup_hash_replacement`].
pub(crate) fn hash_replacement_value(
    vm: &mut Executor,
    globals: &mut Globals,
    hash_val: Value,
    key: Value,
) -> Result<Value> {
    let hash = Hashmap::new(hash_val);
    match hash.get(key, vm, globals)? {
        Some(v) => Ok(v),
        None => {
            if crate::builtins::hash::hash_default_is_builtin(&globals.store, hash_val.class()) {
                if let Some(proc) = hash.defalut_proc() {
                    vm.invoke_proc(globals, &proc, &[hash_val, key])
                } else {
                    Ok(hash.defalut_value().unwrap_or_default())
                }
            } else {
                vm.invoke_method_inner(globals, IdentId::DEFAULT, hash_val, &[key], None, None)
            }
        }
    }
}

/// The replacement `hash_val` yields for the matched text `key`: CRuby's
/// `rb_hash_aref` followed by `rb_obj_as_string`. `rb_hash_aref` reads
/// the map directly — a redefined `Hash#[]`, on a subclass, a singleton
/// or `Hash` itself, is not consulted — and on a miss runs the hash's
/// `default`: the stored value or the default proc while that is still
/// the builtin (`rb_hash_default_value`), the redefinition otherwise.
fn lookup_hash_replacement(
    vm: &mut Executor,
    globals: &mut Globals,
    hash_val: Value,
    key: Value,
    mapped: bool,
) -> Result<RStringInner> {
    let v = hash_replacement_value(vm, globals, hash_val, key)?;
    if v.is_nil() {
        Ok(RStringInner::from_str_scanned(""))
    } else {
        // CRuby coerces a non-String hash value with `rb_obj_as_string`.
        block_result_to_inner(vm, globals, v, mapped)
    }
}

#[test]
fn test_regexp() {
    let re = Regex::new(r#"(?:(?m)\A(?:(?m)/)?\z)"#).unwrap();
    assert!(re.find("").unwrap().is_some());
    assert!(re.find("/").unwrap().is_some());
    assert!(!re.find("a").unwrap().is_some());
}

impl RegexpInner {
    /// The bytes of the source and the compiled pattern. Regexps of one
    /// source share both; each is charged with them.
    pub(super) fn memsize(&self) -> usize {
        self.source.len()
            + std::mem::size_of::<CachedRegex>()
            + self.regex.engine.memsize()
    }
}

#[cfg(test)]
mod expand_unicode_braces_tests {
    use super::expand_unicode_braces;

    fn ok(input: &str) -> String {
        expand_unicode_braces(input).expect("expected success")
    }

    #[test]
    fn passthrough_when_no_brace() {
        assert_eq!(ok(""), "");
        assert_eq!(ok("abc"), "abc");
        assert_eq!(ok("\\uFFFF"), "\\uFFFF");
        assert_eq!(ok("\\x{20}"), "\\x{20}");
        assert_eq!(ok("\\n\\t"), "\\n\\t");
    }

    #[test]
    fn bmp_codepoint_is_zero_padded() {
        assert_eq!(ok("\\u{20}"), "\\u0020");
        assert_eq!(ok("\\u{7e}"), "\\u007E");
        assert_eq!(ok("\\u{0041}"), "\\u0041");
        assert_eq!(ok("\\u{FFFF}"), "\\uFFFF");
    }

    #[test]
    fn range_with_braces() {
        assert_eq!(ok("[\\u{20}-\\u{7e}]"), "[\\u0020-\\u007E]");
    }

    #[test]
    fn supplementary_plane_emits_raw_utf8() {
        // U+1F600 😀 => 4-byte UTF-8 sequence
        assert_eq!(ok("\\u{1F600}"), "😀");
    }

    #[test]
    fn multi_codepoint_brace() {
        assert_eq!(ok("\\u{20 7e}"), "\\u0020\\u007E");
        assert_eq!(ok("\\u{41 42 43}"), "\\u0041\\u0042\\u0043");
    }

    #[test]
    fn escaped_backslash_is_preserved() {
        // `\\u{20}` => literal backslash followed by `u{20}` characters
        assert_eq!(ok("\\\\u{20}"), "\\\\u{20}");
    }

    #[test]
    fn mixed_with_surrounding_regex_syntax() {
        assert_eq!(ok("^(\\u{41})+$"), "^(\\u0041)+$");
    }

    #[test]
    fn rejects_invalid_hex() {
        assert!(expand_unicode_braces("\\u{xyz}").is_err());
    }

    #[test]
    fn rejects_empty_braces() {
        assert!(expand_unicode_braces("\\u{}").is_err());
    }

    #[test]
    fn rejects_out_of_range() {
        assert!(expand_unicode_braces("\\u{110000}").is_err());
    }

    #[test]
    fn rejects_a_surrogate() {
        // A surrogate is in the BMP range but names no character, so
        // CRuby refuses it as it refuses one past `U+10FFFF`:
        // `Regexp.new("\\u{D800}")` is `RegexpError: invalid Unicode
        // range`, and a *literal* `/\u{D800}/` does not even parse
        // (#1522). Onigmo accepts the four digits, so the check has to
        // be here.
        assert!(expand_unicode_braces("\\u{D800}").is_err());
        assert!(expand_unicode_braces("\\uD800").is_err());
        assert!(expand_unicode_braces("\\u{DFFF}").is_err());
        assert_eq!(ok("\\u{D7FF}"), "\\uD7FF");
        assert_eq!(ok("\\uE000"), "\\uE000");
    }

    #[test]
    fn preserves_non_ascii_after_backslash() {
        assert_eq!(ok("\\あ"), "\\あ");
    }

    #[test]
    fn unterminated_brace_raises_invalid_unicode_list() {
        // CRuby surfaces a `RegexpError("invalid Unicode list:
        // /<src>/")` for an unterminated `\u{` rather than letting
        // Onigmo see the bytes — matching that here keeps the
        // error message under our control (and consistent with
        // the empty / non-hex / out-of-range cases above).
        assert!(expand_unicode_braces("\\u{20").is_err());
    }
}

#[cfg(test)]
mod regex_cache_tests {
    use super::*;
    use naraku_regex::OnigmoEncoding;

    /// `Subject::of` answers `is_ascii` from the receiver's cached code
    /// range; it must agree with the scan `Subject::text` runs on the view.
    #[test]
    fn subject_of_agrees_with_a_scan_of_the_view() {
        use crate::value::Encoding;
        let cases: [(&[u8], Encoding); 7] = [
            (b"", Encoding::UTF8),
            (b"abc", Encoding::UTF8),
            ("\u{e9}".as_bytes(), Encoding::UTF8),
            (b"abc", Encoding::Ascii8),
            (b"a\xff", Encoding::Ascii8),
            (b"abc", Encoding::EUC_JP),
            (b"a\x00b\x00", Encoding::Utf16Le),
        ];
        for (bytes, enc) in cases {
            let inner = RStringInner::from_encoding(bytes, enc);
            let view = inner.regex_view().unwrap();
            let of = Subject::of(&view, &inner);
            let text = Subject::text(&view, inner.encoding(), inner.needs_byte_mapping());
            assert_eq!(of.is_ascii(), text.is_ascii(), "{bytes:?} {enc:?}");
            assert_eq!(of.mapped(), text.mapped(), "{bytes:?} {enc:?}");
            assert_eq!(of.view_encoding(), text.view_encoding(), "{bytes:?} {enc:?}");
            let back = of.to_inner();
            assert_eq!(back.as_bytes(), view.as_bytes(), "{bytes:?} {enc:?}");
            assert_eq!(back.code_range(), of.view_encoding().classify(view.as_bytes()));
        }
    }

    // Use a distinctive source per test so we don't depend on whether
    // some other test in the suite already populated REGEX_CACHE for
    // this key — REGEX_CACHE is a process-wide static.
    const SRC_HIT: &str = "regex_cache_tests::cache_hit_returns_same_arc";
    const SRC_MISS_A: &str = "regex_cache_tests::cache_miss_a";
    const SRC_MISS_B: &str = "regex_cache_tests::cache_miss_b";

    #[test]
    fn cache_hit_returns_same_arc() {
        // The first call compiles and records the pattern; the second
        // finds it, since `r1` holds it.
        let r1 = RegexpInner::with_option_and_encoding(SRC_HIT, 0, OnigmoEncoding::UTF8)
            .expect("first compile");
        let r2 = RegexpInner::with_option_and_encoding(SRC_HIT, 0, OnigmoEncoding::UTF8)
            .expect("second compile");
        assert!(
            Arc::ptr_eq(&r1.regex, &r2.regex),
            "second compile should reuse the cached Arc<CachedRegex>",
        );
    }

    /// A pattern nothing holds any more is freed, where the cache used
    /// to keep every pattern for the life of the process (#2578). The
    /// cache itself holds the latest compiles, so the pattern goes once
    /// that many others have been compiled after it.
    #[test]
    fn cache_frees_a_pattern_with_its_last_holder() {
        let src = "regex_cache_tests::cache_frees_a_pattern_with_its_last_holder";
        let re = RegexpInner::with_option_and_encoding(src, 0, OnigmoEncoding::UTF8).unwrap();
        let held = Arc::downgrade(&re.regex);
        let other = |i: usize| {
            RegexpInner::with_option_and_encoding(format!("{src}/{i}"), 0, OnigmoEncoding::UTF8)
                .unwrap()
        };
        // Held by `re`: however many compiles follow, it is the cached
        // one. (Other tests compile too, which changes nothing here.)
        for i in 0..RegexCache::RECENT + 1 {
            other(i);
        }
        let again = RegexpInner::with_option_and_encoding(src, 0, OnigmoEncoding::UTF8).unwrap();
        assert!(Arc::ptr_eq(&re.regex, &again.regex));
        drop((re, again));
        assert!(
            held.upgrade().is_none(),
            "the cache kept a dropped pattern alive"
        );
        // And it compiles again.
        RegexpInner::with_option_and_encoding(src, 0, OnigmoEncoding::UTF8).unwrap();
    }

    /// The same for the native-encoding compiles.
    #[test]
    fn native_cache_frees_a_pattern_with_its_last_holder() {
        let compile = |src: &str| {
            let re = RegexpInner::with_option_and_encoding(src, 0, OnigmoEncoding::UTF8).unwrap();
            let native = re.native_regex(OnigmoEncoding::EUC_JP).unwrap();
            assert!(Arc::ptr_eq(
                &native,
                &re.native_regex(OnigmoEncoding::EUC_JP).unwrap()
            ));
            native
        };
        let src = "regex_cache_tests::native_cache_frees_a_pattern_with_its_last_holder";
        let held = Arc::downgrade(&compile(src));
        for i in 0..NativeRegexCache::RECENT + 1 {
            compile(&format!("{src}/{i}"));
        }
        assert!(
            held.upgrade().is_none(),
            "the cache kept a dropped pattern alive"
        );
    }

    /// A pattern dropped right after its use is still there for the next
    /// use: the regexp a String pattern is compiled to for one call.
    #[test]
    fn compile_cache_holds_the_latest_compiles() {
        type Cache = CompileCache<usize, usize>;
        let mut cache = Cache::default();
        cache.insert(0, &Arc::new(0));
        for i in 1..Cache::RECENT {
            cache.insert(i, &Arc::new(i));
            assert_eq!(cache.get(&0).as_deref(), Some(&0), "after {i} more");
        }
        cache.insert(Cache::RECENT, &Arc::new(Cache::RECENT));
        assert_eq!(cache.get(&0), None);
        // The ring keeps going round: each compile drops the oldest.
        for i in 1..=Cache::RECENT * 3 {
            assert_eq!(cache.get(&i).as_deref(), Some(&i));
            let next = Cache::RECENT + i;
            cache.insert(next, &Arc::new(next));
            assert_eq!(cache.get(&i), None);
            assert_eq!(cache.get(&next).as_deref(), Some(&next));
        }
        // What something else holds stays, whatever its age.
        let kept = Arc::new(usize::MAX);
        cache.insert(usize::MAX, &kept);
        for i in 0..Cache::RECENT * 2 {
            cache.insert(1_000_000 + i, &Arc::new(i));
        }
        assert!(Arc::ptr_eq(&cache.get(&usize::MAX).unwrap(), &kept));
    }

    /// The table does not grow with the patterns that have come and
    /// gone: their entries are removed, at most twice the live ones
    /// (and `PRUNE_MIN`) staying behind.
    #[test]
    fn compile_cache_forgets_dead_entries() {
        type Cache = CompileCache<usize, usize>;
        let mut cache = Cache::default();
        let kept: Vec<_> = (0..100).map(Arc::new).collect();
        for (i, v) in kept.iter().enumerate() {
            cache.insert(i, v);
        }
        for i in 100..100_000 {
            cache.insert(i, &Arc::new(i));
            assert!(
                cache.len() <= Cache::PRUNE_MIN,
                "{} entries after {i}",
                cache.len()
            );
        }
        for (i, v) in kept.iter().enumerate() {
            assert!(Arc::ptr_eq(&cache.get(&i).unwrap(), v));
        }
    }

    #[test]
    fn cache_miss_for_different_source() {
        // Distinct source strings hash to distinct cache keys, so each
        // gets its own Arc<CachedRegex>.
        let r1 = RegexpInner::with_option_and_encoding(SRC_MISS_A, 0, OnigmoEncoding::UTF8)
            .expect("compile A");
        let r2 = RegexpInner::with_option_and_encoding(SRC_MISS_B, 0, OnigmoEncoding::UTF8)
            .expect("compile B");
        assert!(!Arc::ptr_eq(&r1.regex, &r2.regex));
    }

    #[test]
    fn cache_keyed_on_encoding() {
        // Same source + same option but different encoding → distinct
        // cache entries (the Onigmo regex is encoding-bound).
        let src = "regex_cache_tests::cache_keyed_on_encoding";
        let r_utf8 = RegexpInner::with_option_and_encoding(src, 0, OnigmoEncoding::UTF8)
            .expect("UTF-8 compile");
        let r_ascii = RegexpInner::with_option_and_encoding(src, 0, OnigmoEncoding::ASCII)
            .expect("ASCII compile");
        assert!(!Arc::ptr_eq(&r_utf8.regex, &r_ascii.regex));
    }

    #[test]
    fn ruby_only_option_bits_dont_split_cache() {
        // NOENCODING / FIXEDENCODING / KCODE_* are stripped from the
        // option mask before the cache key is built, so toggling any
        // of them shouldn't produce a new entry.
        let src = "regex_cache_tests::ruby_only_option_bits_dont_split_cache";
        let plain =
            RegexpInner::with_option_and_encoding(src, 0, OnigmoEncoding::UTF8)
                .expect("plain compile");
        let with_ruby_bits = RegexpInner::with_option_and_encoding(
            src,
            RegexpInner::NOENCODING | RegexpInner::FIXEDENCODING,
            OnigmoEncoding::UTF8,
        )
        .expect("compile with Ruby-only bits set");
        assert!(
            Arc::ptr_eq(&plain.regex, &with_ruby_bits.regex),
            "Ruby-only option bits must be masked out of the cache key",
        );
    }

    #[test]
    fn invalid_source_returns_regexerr_with_formatted_source() {
        // The Vacant branch's error path: Onigmo rejects the source
        // (unbalanced bracket here), and we re-format the message with
        // a `: /<source>/` suffix matching CRuby spec expectations.
        let err = RegexpInner::with_option_and_encoding("[", 0, OnigmoEncoding::UTF8)
            .expect_err("unbalanced [ should fail to compile");
        let msg = err.message().to_string();
        assert!(msg.contains('['), "expected source in message, got: {msg}");
    }
}
