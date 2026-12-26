//!
//! The special variables `$~` and `$_` and their frame-local storage.
//!

use super::*;

impl Executor {
    /// The MFP for the current `$~` / `$_` scope.
    ///
    /// Native (`#[monoruby_builtin]`) frames don't introduce an svar
    /// scope — they mirror CRuby C-functions, whose `vm_push_frame`
    /// reuses the caller's EP. Walk the dynamic CFP chain back past
    /// any native frames to the Ruby caller, then `Lfp::mfp` walks
    /// that frame's lexical `outer` chain to the method frame (so a
    /// match performed inside a block updates the enclosing method's
    /// `$~`). Returns `None` outside Ruby execution (no CFP set).
    ///
    /// Core builtins monoruby writes in Ruby (`builtins/*.rb`) are
    /// skipped for the same reason: CRuby implements those same
    /// methods in C, so `"wawa".to_enum(:scan, /./).map { $& }` must
    /// see the match `scan` performed even though monoruby's
    /// `Enumerable#map` is a Ruby frame standing between the two.
    pub(super) fn current_mfp(&self) -> Option<Lfp> {
        let mut cfp = self.cfp?;
        while {
            let lfp = cfp.lfp();
            let meta = lfp.meta();
            meta.is_native() || meta.is_internal_builtin()
        } {
            cfp = cfp.prev()?;
        }
        Some(cfp.lfp().mfp())
    }

    /// Whether an svar lookup resolving to `mfp` must use this
    /// context's own container instead of the frame slot — i.e. `mfp`
    /// is the LEP the thread / fiber was started on. See
    /// [`root_lep`](Self::root_lep).
    pub(super) fn is_root_svar_scope(&self, mfp: Lfp) -> bool {
        self.root_lep == Some(mfp)
    }

    /// Read the svar container for `mfp`: this context's own container
    /// when `mfp` is the root LEP, otherwise the frame's `LFP_SVAR`
    /// slot. `None` when nothing has been allocated yet — the slot
    /// starts as the zero sentinel and is lazily filled with a
    /// 2-element Array `[$~, $_]` on the first write.
    pub(super) fn svar_container_of(&self, mfp: Lfp) -> Option<Value> {
        if self.is_root_svar_scope(mfp) {
            self.root_svar
        } else {
            mfp.svar()
        }
    }

    /// [`svar_container_of`](Self::svar_container_of), allocating a
    /// fresh `[nil, nil]` container into the right home if absent.
    pub(super) fn svar_container_of_create(&mut self, mfp: Lfp) -> Value {
        if let Some(v) = self.svar_container_of(mfp) {
            return v;
        }
        let arr = Value::array2(Value::nil(), Value::nil());
        if self.is_root_svar_scope(mfp) {
            self.root_svar = Some(arr);
        } else {
            mfp.set_svar_slot_value(arr);
        }
        arr
    }

    /// Read the svar container Array for the current MFP, if one has
    /// been allocated.
    pub(super) fn svar_container(&self) -> Option<Value> {
        self.svar_container_of(self.current_mfp()?)
    }

    /// Get the svar container for the current MFP, allocating one if
    /// absent. Returns `None` only outside Ruby execution (no MFP).
    pub(super) fn svar_container_create(&mut self) -> Option<Value> {
        let mfp = self.current_mfp()?;
        Some(self.svar_container_of_create(mfp))
    }

    /// Enter a new *root* svar scope: the body about to run on this
    /// (thread / fiber) context owns its `$~` / `$_` rather than
    /// sharing the container of the frame that created the block.
    ///
    /// `lep` is the started proc's outer frame; passing `None` (or an
    /// outer-less proc) leaves the context resolving frame-locally,
    /// which is what the enumerator-internal fibers need in order to
    /// keep sharing with their creator, as they do in CRuby.
    pub(crate) fn enter_root_svar_scope(&mut self, lep: Option<Lfp>) {
        self.root_lep = lep.map(|o| o.mfp());
        self.root_svar = None;
    }

    /// Park a consumer block, bound to the object that stands for the
    /// enumerator call. See [`adapter_blocks`](Self::adapter_blocks).
    ///
    /// `None` is a call that got no block: the generator body runs all
    /// the same, and only its use of the yielder is the error.
    pub(crate) fn push_adapter_block(&mut self, key: Value, data: Option<ProcData>) {
        let cfp = self.cfp();
        self.adapter_blocks.push((key, data, cfp));
    }

    /// The block of the running `Generator#each` is about to be kept past
    /// that call. It may hold the yielder of a `Generator#each` further
    /// out (`Enumerator.new { |y| inner.each { |v| y << v } }`), which has
    /// to outlive its call then: *keep* is called with every such yielder
    /// and a Proc of its block.
    pub(crate) fn keep_adapter_blocks(
        &mut self,
        globals: &mut Globals,
        pc: BytecodePtr,
        mut keep: impl FnMut(&mut Globals, Value, Proc),
    ) -> Result<()> {
        for i in 0..self.adapter_blocks.len() {
            let (key, _, cfp) = self.adapter_blocks[i];
            if let Some(bh) = cfp.lfp().block() {
                let proc = self.generate_proc_inner(globals, cfp, bh, pc)?;
                self.adapter_blocks[i].1 = Some(ProcData::from_proc(&proc));
                keep(globals, key, proc);
            }
        }
        Ok(())
    }

    pub(crate) fn pop_adapter_block(&mut self) {
        self.adapter_blocks.pop();
    }

    /// The consumer block bound to `key`. Innermost first, so a nested
    /// enumerator call finds its own. `Some(None)`: the call `key` stands
    /// for is running, without a block.
    pub(crate) fn adapter_block(&self, key: Value) -> Option<Option<ProcData>> {
        self.adapter_blocks
            .iter()
            .rev()
            .find(|(k, ..)| k.id() == key.id())
            .map(|(_, data, _)| data.clone())
    }

    /// Read the MatchData `Value` (`$~`) from the current MFP's svar
    /// container, or `None` when unset / nil.
    pub(crate) fn current_match_data(&self) -> Option<Value> {
        let c = self.svar_container()?;
        let v = c.as_array()[SVAR_BACKREF];
        if v.is_nil() { None } else { Some(v) }
    }

    /// Write `$~` (a MatchData `Value` or nil) into the current MFP's
    /// svar container.
    pub(crate) fn set_backref(&mut self, val: Value) {
        if let Some(c) = self.svar_container_create() {
            c.as_array()[SVAR_BACKREF] = val;
        }
    }

    pub(crate) fn clear_capture_special_variables(&mut self) {
        // CRuby's `$~ = nil` clears only the backref; `$_` is
        // untouched. Skip silently before the first CFP exists
        // (bootstrap), and don't bother allocating a container just
        // to store nil.
        if let Some(c) = self.svar_container() {
            c.as_array()[SVAR_BACKREF] = Value::nil();
        }
    }

    /// Allocate `md` as the current scope's `$~`, with the Regexp
    /// `origin` names attached, or marked as a substring search's.
    pub(super) fn store_match(&mut self, md: MatchDataInner, origin: MatchOrigin) {
        let md_val = self.new_match(md, origin);
        self.set_backref(md_val);
    }

    //pub(crate) fn push_break_barrier(&mut self, cfp: Cfp) {
    //    self.break_barriers.push(cfp);
    //}

    //pub(crate) fn pop_break_barrier(&mut self) {
    //    self.break_barriers.pop();
    //}

    pub(crate) fn break_barrier(&self) -> Option<Cfp> {
        self.break_barriers.last().copied()
    }

    /// Stash the subject String `Value` about to be matched, enabling
    /// zero-copy haystack snapshots (see the `sp_match_haystack` field
    /// docs). Non-String values are ignored.
    pub(crate) fn set_match_haystack(&mut self, subject: Value) {
        if subject.is_rstring().is_some() {
            self.sp_match_haystack = Some(subject);
        }
    }

    /// If `s` borrows from the stashed subject's byte buffer, return
    /// `(subject, byte offset of s within it)`. The pointer-containment
    /// check makes a stale or unrelated stash harmless: it simply
    /// resolves to `None` and the caller copies the haystack as before.
    pub(crate) fn resolve_haystack(&self, s: &str) -> Option<(Value, usize)> {
        Self::haystack_offset(self.sp_match_haystack?, s)
    }

    /// `(subject, byte offset of s within it)` when `s` borrows from the
    /// String `subject`'s byte buffer, by pointer containment.
    pub(super) fn haystack_offset(subject: Value, s: &str) -> Option<(Value, usize)> {
        let rs = subject.is_rstring()?;
        let bytes = rs.as_bytes();
        let base = bytes.as_ptr() as usize;
        let p = s.as_ptr() as usize;
        if p >= base && p + s.len() <= base + bytes.len() {
            Some((subject, p - base))
        } else {
            None
        }
    }

    ///
    /// Build a `MatchData` from `captures` + `haystack` and store it as
    /// the current scope's `$~` on the LEP's svar container. `origin`
    /// is the Regexp that matched (what `$~.regexp`, the group names
    /// and `$~[:name]` read), or says that a String pattern did.
    ///
    pub(crate) fn save_capture_special_variables<'h>(
        &mut self,
        captures: &naraku_regex::Captures<'h>,
        haystack: &str,
        origin: MatchOrigin,
    ) {
        let md =
            MatchDataInner::from_captures_snap(captures, haystack, self.resolve_haystack(haystack));
        self.store_match(md, origin);
    }

    /// As [`save_capture_special_variables`], from the group spans of a
    /// match read out of a caller-owned onigmo `Region` (a scan that
    /// reuses one region across matches and saves `$~` once, at the end).
    pub(crate) fn save_capture_spans(
        &mut self,
        spans: &[Option<(usize, usize)>],
        haystack: &str,
        origin: MatchOrigin,
    ) {
        let resolved = self.resolve_haystack(haystack);
        self.save_capture_spans_resolved(spans, haystack, resolved, origin);
    }

    /// As [`save_capture_spans`] for a `haystack` that borrows the bytes
    /// of the String `owner` — the snapshot a `gsub` / `scan` walk cut
    /// its view from — so the zero-copy snapshot is resolved against
    /// `owner` and not against the stash, which a match run by the
    /// block (a `gsub` inside a `gsub` block) has pointed at its own
    /// subject by now. A stale stash made every later `$~` copy the
    /// whole haystack and every `$1` classify the copy. A view that is
    /// not `owner`'s bytes (a surrogate image) still copies.
    pub(crate) fn save_capture_spans_in(
        &mut self,
        spans: &[Option<(usize, usize)>],
        haystack: &str,
        owner: Value,
        origin: MatchOrigin,
    ) {
        let resolved =
            Self::haystack_offset(owner, haystack).or_else(|| self.resolve_haystack(haystack));
        self.save_capture_spans_resolved(spans, haystack, resolved, origin);
    }

    pub(super) fn save_capture_spans_resolved(
        &mut self,
        spans: &[Option<(usize, usize)>],
        haystack: &str,
        resolved: Option<(Value, usize)>,
        origin: MatchOrigin,
    ) {
        let md = MatchDataInner::from_spans(spans, haystack, resolved);
        self.store_match(md, origin);
    }

    /// As [`save_capture_spans`], for a byte-oriented match against a
    /// non-UTF-8 subject: `haystack` is the String Value whose raw bytes
    /// the spans index.
    pub(crate) fn save_capture_spans_bytes(
        &mut self,
        spans: &[Option<(usize, usize)>],
        haystack: Value,
        origin: MatchOrigin,
    ) {
        let md = MatchDataInner::from_spans_bytes(spans, haystack);
        self.store_match(md, origin);
    }

    /// As [`save_capture_special_variables`], for byte-oriented
    /// matches against non-UTF-8 subjects. `haystack` is the String
    /// Value whose raw bytes the byte offsets in `captures` index.
    pub(crate) fn save_capture_special_variables_bytes(
        &mut self,
        captures: &naraku_regex::CapturesBytes,
        haystack: Value,
        origin: MatchOrigin,
    ) {
        let md = MatchDataInner::from_captures_bytes(captures, haystack);
        self.store_match(md, origin);
    }

    /// As [`save_capture_special_variables`], for a match found by a
    /// plain substring search for a String pattern: the whole-match
    /// byte range `start..end` of `haystack` (the String Value
    /// searched), no groups.
    pub(crate) fn save_capture_span(&mut self, haystack: Value, start: usize, end: usize) {
        // No Regexp belongs to a substring search; `$~.regexp` builds
        // one from the matched text on demand.
        let md = MatchDataInner::from_byte_span(haystack, start, end);
        let md_val = RValue::new_match_data_from_inner(md).pack();
        self.set_backref(md_val);
    }

    /// `$_` reader — the last line read by `gets` / `readline` in the
    /// current scope (frame-local, like `$~`). `nil` when unset.
    pub(crate) fn get_last_read_line(&self) -> Value {
        match self.svar_container() {
            Some(c) => c.as_array()[SVAR_LASTLINE],
            None => Value::nil(),
        }
    }

    /// `$_` writer.
    pub(crate) fn set_last_read_line(&mut self, val: Value) {
        if let Some(c) = self.svar_container_create() {
            c.as_array()[SVAR_LASTLINE] = val;
        }
    }

    /// `MatchData#[]` semantics for `$n` access (0 = full match,
    /// 1..N = captures, negative = from the end of *captures only*).
    pub(crate) fn get_special_matches(&self, mut nth: i64) -> Option<Value> {
        let v = self.current_match_data()?;
        let md = v.as_match_data();
        let len = md.len();
        if nth < 0 {
            // Negative indices count back through captures (excluding
            // $0). For `(\w)(\w)(\w)` matched against "abc",
            // `last_match(-3)` is "a" but `last_match(-4)` is nil
            // even though `to_a` has 4 entries.
            let captures_len = len as i64 - 1;
            if -nth > captures_len {
                return None;
            }
            nth += len as i64;
        }
        if nth >= 0 {
            let idx = nth as usize;
            if idx < len {
                return md.at_value(idx);
            }
        }
        None
    }

    /// `$+` reader — the last (highest-numbered) capture group that
    /// actually matched, or `None` when there is no current match / no
    /// group matched. Mirrors CRuby's `last_paren_match_getter`.
    pub(crate) fn sp_last_paren_match(&self) -> Option<Value> {
        let v = self.current_match_data()?;
        let md = v.as_match_data();
        let len = md.len();
        // Walk the captures ($1..$N) from the end and return the last
        // one that participated in the match.
        for idx in (1..len).rev() {
            if let Some(v) = md.at_value(idx) {
                return Some(v);
            }
        }
        None
    }

    /// `$~` reader — returns the MatchData `Value` from the current
    /// LEP, or `nil` if no match has been recorded in this scope.
    ///
    /// This is where `$~` leaves the interpreter as an object (`$~`,
    /// `Regexp.last_match`, the C API's `rb_backref_get`), so a
    /// MatchData a `gsub` walk was going to reuse for its next match is
    /// taken from the walk here (CRuby's `rb_match_busy`).
    pub(crate) fn get_last_matchdata(&self) -> Value {
        match self.current_match_data() {
            Some(mut md) => {
                md.as_match_data_mut().set_walk_owned(false);
                md
            }
            None => Value::nil(),
        }
    }

    /// The container `$~` is written to from the frame that is running
    /// (see [`set_backref`](Self::set_backref)), made if the frame has
    /// none yet, for a walk that saves one match after another from the
    /// same native frame: the container is the frame's for good, so
    /// [`set_backref_in`](Self::set_backref_in) on it is `set_backref`
    /// without the walk up the frames. `None` outside Ruby execution.
    pub(crate) fn backref_container(&mut self) -> Option<Value> {
        self.svar_container_create()
    }

    /// Write `$~` into `container`, which
    /// [`backref_container`](Self::backref_container) answered.
    #[inline]
    pub(crate) fn set_backref_in(container: Value, val: Value) {
        container.as_array()[SVAR_BACKREF] = val;
    }

    /// Allocate `md` as a MatchData with the Regexp `origin` names
    /// attached, or marked as a substring search's, without making it
    /// `$~`.
    pub(crate) fn new_match(&mut self, md: MatchDataInner, origin: MatchOrigin) -> Value {
        let md = match origin {
            MatchOrigin::Regexp(regex_val) => match regex_val.is_regex() {
                Some(regex) => md.with_regex(regex),
                None => md,
            },
            MatchOrigin::Substring => md.as_substring_match(),
        };
        // The allocation can collect, and nothing else may be holding
        // the Regexp.
        self.sp_match_regex = Some(origin);
        let md_val = RValue::new_match_data_from_inner(md).pack();
        self.sp_match_regex = None;
        md_val
    }
}
