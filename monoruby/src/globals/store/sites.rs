//!
//! Call sites, constant sites and `case` dispatch tables: their records,
//! their inline caches, and the `Store` methods that create them.
//!

use super::*;

impl Store {
    /// Record that a `const_missing` hook answered *site_id* (see
    /// [`ConstSiteInfo::uncacheable`]).
    pub(crate) fn set_const_site_uncacheable(&mut self, site_id: ConstSiteId) {
        self.constsite_info[site_id.0 as usize].uncacheable = true;
    }

    ///
    /// Populate a const site's inline cache, keeping the GC's side index of
    /// cache-holding sites in step. The only way a cache is created.
    ///
    pub(crate) fn set_const_cache(&mut self, site_id: ConstSiteId, cache: ConstCache) {
        let site = &mut self.constsite_info[site_id.0 as usize];
        site.cache = Some(cache);
        if !site.indexed {
            site.indexed = true;
            self.cached_constsites.push(site_id);
            let site = &self.constsite_info[site_id.0 as usize];
            let names = site.prefix.iter().chain(std::iter::once(&site.name));
            self.classes.register_const_site(site_id, names);
        } else {
            self.classes.clear_const_site_stale(site_id);
        }
    }

    /// The inline cache of const site *site_id*, unless a constant its
    /// resolution involves has changed since it was filled (see
    /// `ClassInfoTable::const_name_changed`). Every reader of a const
    /// site's cache goes through here.
    pub(crate) fn const_cache(&self, site_id: ConstSiteId) -> Option<&ConstCache> {
        if self.classes.const_site_stale(site_id) {
            return None;
        }
        self.constsite_info[site_id.0 as usize].cache.as_ref()
    }

    pub(crate) fn new_callsite(
        &mut self,
        name: Option<IdentId>,
        bc_pos: BcIndex,
        pos_num: usize,
        kw_pos: SlotId,
        kw_args: indexmap::IndexMap<IdentId, usize>,
        splat_pos: Vec<usize>,
        hash_splat_pos: Vec<SlotId>,
        kw_order: Vec<KwElem>,
        block_fid: Option<FuncId>,
        block_arg: Option<SlotId>,
        args: SlotId,
        recv: SlotId,
        dst: Option<SlotId>,
        forwarding: bool,
        bypass_visibility: bool,
        vcall: bool,
    ) -> CallSiteId {
        let id = CallSiteId(self.callsite_info.len() as u32);
        // `kw_order` describes the keyword window register by register,
        // so its `Splat` entries must be exactly `hash_splat_pos`.
        debug_assert!(
            kw_order
                .iter()
                .enumerate()
                .filter(|(_, e)| matches!(e, KwElem::Splat))
                .map(|(i, _)| kw_pos + i)
                .eq(hash_splat_pos.iter().copied())
        );
        let extra = if splat_pos.is_empty() && kw_args.is_empty() && hash_splat_pos.is_empty() {
            None
        } else {
            Some(Box::new(CallSiteExtra {
                splat_pos,
                kw_args,
                hash_splat_pos,
                kw_order,
            }))
        };
        self.callsite_info.push(CallSiteInfo {
            name,
            bc_pos,
            pos_num,
            kw_pos,
            extra,
            block_fid,
            block_arg,
            args,
            recv,
            dst,
            forwarding,
            bypass_visibility,
            vcall,
            pmc: PolyCache::default(),
            no_expand: false,
            newarray_recv: false,
            send_profile: false,
            cold: None,
        });
        id
    }

    /// Attach the direct-call twin of a literal-name `send` site — see
    /// [`CallSiteInfo::send_direct`].
    pub(crate) fn set_send_direct(&mut self, callid: CallSiteId, name: IdentId) {
        let direct = self.new_send_twin(callid, name);
        self.callsite_info[callid.0 as usize].cold_mut().send_direct = Some(direct);
    }

    /// A JIT-only call site for the target of `send`. The positionals
    /// after the name are contiguous, and private targets are accessible.
    /// A trailing splat and a `&blk` of the `send` are the twin's too
    /// (the name is never the splat: [`CallSiteInfo::send_twin_shape`]).
    ///
    /// The twin of `send(name, ...)` is a forwarding site itself,
    /// `target(...)`: the forwarded rest is its splat, and the `**kwrest`
    /// of the `send` (a register outside the positionals, which the twin
    /// shares) is its keyword window.
    fn new_send_twin(&mut self, callid: CallSiteId, name: IdentId) -> CallSiteId {
        let cs = &self[callid];
        let count = cs.pos_num - 1;
        let splat_pos = cs.splat_pos().iter().map(|p| p - 1).collect();
        let block_arg = cs.block_arg;
        let (kw_pos, hash_splat_pos, kw_order) = if cs.forwarding {
            (
                cs.kw_pos,
                cs.hash_splat_pos().to_vec(),
                cs.kw_order().to_vec(),
            )
        } else {
            (SlotId(0), vec![], vec![])
        };
        self.new_callsite(
            Some(name),
            cs.bc_pos,
            count,
            kw_pos,
            indexmap::IndexMap::default(),
            splat_pos,
            hash_splat_pos,
            kw_order,
            cs.block_fid,
            block_arg,
            if count == 0 {
                cs.recv
            } else {
                cs.args + 1usize
            },
            cs.recv,
            cs.dst,
            cs.forwarding,
            true,
            false,
        )
    }

    ///
    /// The call of *callid* was answered by `method_missing`: give the
    /// site its twin, `method_missing(:name, ...)`, once.
    ///
    /// The name goes in front of arguments that are already in place, in
    /// the registers `args ..`, and no register there is free: the one
    /// before them is the receiver or one of the caller's locals. The twin
    /// counts that register as its first argument all the same, so that
    /// every other argument keeps its position and the arity is the real
    /// one, and says in [`CallSiteInfo::lead`] what the first one is.
    ///
    /// Not for a site whose arguments are only counted at run time or that
    /// passes keywords, nor for a `super`, which is missing under the name
    /// of the running method.
    ///
    pub(crate) fn note_method_missing(&mut self, callid: CallSiteId) {
        let cs = &self[callid];
        let Some(name) = cs.name else { return };
        let style = cs.method_missing_style();
        if cs.missing_twin().is_some() || cs.forwarding || cs.has_splat() || cs.kw_may_exists() {
            return;
        }
        let args = if cs.pos_num == 0 {
            // Any register of the frame will do.
            cs.recv
        } else {
            SlotId(cs.args.0 - 1)
        };
        let twin = self.new_callsite(
            Some(IdentId::METHOD_MISSING),
            cs.bc_pos,
            cs.pos_num + 1,
            SlotId(0),
            indexmap::IndexMap::default(),
            vec![],
            vec![],
            vec![],
            cs.block_fid,
            cs.block_arg,
            args,
            cs.recv,
            cs.dst,
            false,
            // `method_missing` is private by convention.
            true,
            cs.vcall,
        );
        self.callsite_info[twin.0 as usize].cold_mut().lead = Some((name, style));
        self.callsite_info[callid.0 as usize]
            .cold_mut()
            .missing_twin = Some(twin);
    }

    ///
    /// Give *callid* its block-form twin when it is a site one could
    /// apply to: `recv.max { .. }` — a literal block, no argument — with
    /// a name some builtin has a block form under
    /// ([`Store::block_form_name`]). See [`CallSiteInfo::block_form`].
    ///
    pub(crate) fn open_block_form(&mut self, callid: CallSiteId) {
        let cs = &self[callid];
        if cs.block_fid.is_none() || cs.pos_num != 0 || !cs.is_simple() || cs.forwarding {
            return;
        }
        let Some(form) = cs.name.and_then(|name| self.block_form_name(name)) else {
            return;
        };
        let cs = &self[callid];
        let twin = self.new_callsite(
            Some(form),
            cs.bc_pos,
            0,
            SlotId(0),
            indexmap::IndexMap::default(),
            vec![],
            vec![],
            vec![],
            cs.block_fid,
            None,
            cs.args,
            cs.recv,
            cs.dst,
            false,
            true,
            false,
        );
        self.callsite_info[callid.0 as usize].cold_mut().block_form = Some(twin);
    }

    /// Open a `send(name, ..)` site whose name is not a literal for
    /// [`Store::note_symbol_send`]. Everything that rules a site out is
    /// known when it is compiled, so the builtin tests one flag per call.
    pub(crate) fn open_send_profile(&mut self, callid: CallSiteId) {
        let cs = &mut self.callsite_info[callid.0 as usize];
        if cs.send_direct().is_none()
            && cs.send_twin_shape()
            && cs.block_fid.is_none()
            && cs.name.is_some_and(|id| {
                id == IdentId::get_id("send") || id == IdentId::get_id("__send__")
            })
        {
            cs.send_profile = true;
        }
    }

    /// The JIT compiles against a shared `Store` and cannot make a call
    /// site, so the builtin `send` prepares the direct-call twin of each
    /// name a site is interpreted with (a bounded number of them), as
    /// `yield` to a `&:sym` block does. A twin records no assumption about
    /// the name a later call brings: the JIT uses one only where it has
    /// proven the name itself.
    pub(crate) fn note_symbol_send(&mut self, callid: CallSiteId, name: IdentId) {
        let cs = &mut self.callsite_info[callid.0 as usize];
        if !cs.send_profile {
            return;
        }
        if let Some(i) = cs.send_twins().iter().position(|&(n, _)| n == name) {
            let counts = &mut cs.cold_mut().send_twin_counts;
            counts[i] += 1;
            if counts[i] >= SEND_PROFILE_MAX_COUNT {
                // Enough to rank the names by: later calls stop at the flag.
                cs.send_profile = false;
            }
            return;
        }
        if cs.send_twins().len() >= SEND_TWINS_MAX {
            // The names seen so far keep counting; a new one is not
            // learned.
            return;
        }
        let twin = self.new_send_twin(callid, name);
        let cold = self.callsite_info[callid.0 as usize].cold_mut();
        cold.send_twins.push((name, twin));
        cold.send_twin_counts.push(1);
    }

    /// Can this `send` site still learn a name it has not been interpreted
    /// with? (A JIT name dispatch then leaves such a name to the
    /// interpreter, to be learned, rather than to the ordinary `send`.)
    pub(crate) fn send_profile_can_learn(&self, callid: CallSiteId) -> bool {
        let cs = &self[callid];
        cs.send_profile && cs.send_twins().len() < SEND_TWINS_MAX
    }

    /// The names this `send` site has been interpreted with, each with its
    /// direct-call twin and how often it came, most frequent first.
    pub(crate) fn send_twins_by_count(
        &self,
        callid: CallSiteId,
    ) -> Vec<(IdentId, CallSiteId, u32)> {
        let cs = &self[callid];
        let mut v: Vec<_> = cs
            .send_twins()
            .iter()
            .zip(cs.send_twin_counts().iter())
            .map(|(&(n, t), &c)| (n, t, c))
            .collect();
        v.sort_by(|a, b| b.2.cmp(&a.2));
        v
    }

    /// The twin of this `send` site for *name*, when the site has been
    /// interpreted with it. The caller must have proven the name from its
    /// own abstract state.
    pub(crate) fn send_twin(&self, callid: CallSiteId, name: IdentId) -> Option<CallSiteId> {
        self[callid]
            .send_twins()
            .iter()
            .find(|&&(n, _)| n == name)
            .map(|&(_, twin)| twin)
    }

    /// Attach the `initialize` twin of a `recv.new(args)` site — see
    /// [`CallSiteInfo::class_new_init`].
    pub(crate) fn set_class_new_init(&mut self, callid: CallSiteId, init: CallSiteId) {
        self.callsite_info[callid.0 as usize]
            .cold_mut()
            .class_new_init = Some(init);
    }

    /// Attach the expanded twin of a `yield [e1, .., en]` site — see
    /// [`CallSiteInfo::yield_expanded`].
    /// Attach the scalar twin of a `yield x` site — see
    /// [`CallSiteInfo::yield_scalar`].
    pub(crate) fn set_yield_scalar(&mut self, callid: CallSiteId, twin: CallSiteId) {
        self.callsite_info[twin.0 as usize].no_expand = true;
        self.callsite_info[callid.0 as usize]
            .cold_mut()
            .yield_scalar = Some(twin);
    }

    pub(crate) fn set_yield_expanded(&mut self, callid: CallSiteId, expanded: CallSiteId) {
        self.callsite_info[callid.0 as usize]
            .cold_mut()
            .yield_expanded = Some(expanded);
    }

    /// Mark a `[e1, .., en].min` / `.max` site — see
    /// [`CallSiteInfo::newarray_recv`].
    pub(crate) fn set_newarray_recv(&mut self, callid: CallSiteId) {
        self.callsite_info[callid.0 as usize].newarray_recv = true;
    }

    ///
    /// A `yield x` at *callid* reached a `&:symbol` block with an *x* of
    /// *class*: keep the site's [`SymbolTwin`] for the symbol up to date,
    /// making it on the first visit.
    ///
    /// Called when the site's yield misses the one-entry `&:sym` cache,
    /// and the first time it hits an entry another site put there
    /// (`Globals::note_symbol_yield_miss`), so a site that keeps yielding
    /// to one symbol and one class pays for this once.
    ///
    #[inline]
    pub(crate) fn note_symbol_yield(
        &mut self,
        callid: CallSiteId,
        symbol: IdentId,
        class: ClassId,
    ) {
        if let Some(t) = self.callsite_info[callid.0 as usize].symbol_twins().first()
            && t.symbol == symbol
            && t.class == class
        {
            return;
        }
        self.note_symbol_yield_slow(callid, symbol, class)
    }

    #[inline(never)]
    fn note_symbol_yield_slow(&mut self, callid: CallSiteId, symbol: IdentId, class: ClassId) {
        let cs = &mut self.callsite_info[callid.0 as usize];
        if let Some(i) = cs.symbol_twins().iter().position(|t| t.symbol == symbol) {
            let twins = &mut cs.cold_mut().symbol_twins;
            twins[i].class = class;
            twins[..=i].rotate_right(1);
            return;
        }
        if cs.symbol_twins().len() >= SYMBOL_TWINS_MAX || !cs.is_simple() || cs.pos_num != 1 {
            return;
        }
        let (bc_pos, recv, dst) = (cs.bc_pos, cs.args, cs.dst);
        let twin = self.new_callsite(
            Some(symbol),
            bc_pos,
            0,
            recv,
            indexmap::IndexMap::default(),
            vec![],
            vec![],
            vec![],
            None,
            None,
            recv,
            recv,
            dst,
            false,
            false,
            false,
        );
        self.callsite_info[callid.0 as usize]
            .cold_mut()
            .symbol_twins
            .insert(
                0,
                SymbolTwin {
                    symbol,
                    twin,
                    class,
                },
            );
    }

    /// The [`SymbolTwin`] of the `yield` site *callid* for *symbol*.
    pub(crate) fn symbol_twin(&self, callid: CallSiteId, symbol: IdentId) -> Option<&SymbolTwin> {
        self.callsite_info[callid.0 as usize]
            .symbol_twins()
            .iter()
            .find(|t| t.symbol == symbol)
    }

    pub(crate) fn new_constsite(
        &mut self,
        base: Option<SlotId>,
        name: IdentId,
        prefix: Vec<IdentId>,
        toplevel: bool,
    ) -> ConstSiteId {
        self.new_constsite_with_loc(base, name, prefix, toplevel, None)
    }

    pub(crate) fn new_constsite_with_loc(
        &mut self,
        base: Option<SlotId>,
        name: IdentId,
        prefix: Vec<IdentId>,
        toplevel: bool,
        source_loc: Option<ConstLoc>,
    ) -> ConstSiteId {
        let info = ConstSiteInfo {
            name,
            base,
            prefix,
            toplevel,
            source_loc,
            cache: None,
            uncacheable: false,
            indexed: false,
        };
        let id = self.constsite_info.len();
        self.constsite_info.push(info);
        ConstSiteId(id as u32)
    }

    pub(crate) fn new_optcase(
        &mut self,
        min: u16,
        max: u16,
        branch_table: Vec<u32>,
        offsets: Vec<u32>,
    ) -> OptCaseId {
        let id = self.optcase_info.len();
        let branch_table = branch_table.into_boxed_slice();
        self.optcase_info.push(OptCaseInfo {
            min,
            max,
            branch_table,
            offsets,
        });
        OptCaseId::from(id as u32)
    }

    pub(crate) fn new_callsite_map_entry(
        &mut self,
        iseq_id: ISeqId,
        bc_pos: BcIndex,
        callsite_id: CallSiteId,
    ) {
        self[iseq_id].callsite_map.insert(bc_pos, callsite_id);
    }

    pub(crate) fn get_callsite_id(&self, iseq_id: ISeqId, bc_pos: BcIndex) -> Option<CallSiteId> {
        self[iseq_id].callsite_map.get(bc_pos)
    }
}

#[derive(Debug, Clone)]
pub struct ConstCache {
    pub version: usize,
    pub base_class: Option<Value>,
    /// `Some` when the resolution depended on the receiver (the frame's
    /// `self` had a singleton class — a `def` in a `class << obj` body
    /// resolves constants against the *runtime* singleton cref, see
    /// `Executor::substitute_singleton_cref`). The cache only hits for
    /// the same self class.
    pub self_class: Option<ClassId>,
    pub value: Value,
}

impl alloc::GC<RValue> for ConstCache {
    fn mark(&self, alloc: &mut alloc::Allocator<RValue>) {
        if let Some(v) = &self.base_class {
            v.mark(alloc)
        }
        self.value.mark(alloc);
    }
}

#[derive(Debug, Clone)]
pub struct ConstSiteInfo {
    /// Name of constants.
    pub name: IdentId,
    /// The slot of base object.
    pub(crate) base: Option<SlotId>,
    /// Qualifier.
    pub prefix: Vec<IdentId>,
    /// Is toplevel?. (e.g. ::Foo)
    pub toplevel: bool,
    /// Source location captured at compile time, used by
    /// `Module#const_source_location` for stores. `None` for load sites
    /// and for stores whose location is not tracked.
    pub source_loc: Option<ConstLoc>,
    /// Inline constant cache.
    pub cache: Option<ConstCache>, //(version, base_class, value)
    /// A `const_missing` hook has answered (some segment of) this
    /// reference. Its answer is never cached — CRuby calls the hook on
    /// every evaluation (`vm_ic_update` drops the entry when
    /// `ruby_vm_const_missing_count` moved) — so the JIT compiles the
    /// site to a call of the runtime resolver instead of a folded value.
    pub uncacheable: bool,
    /// The site is in `Store::cached_constsites` and
    /// `ClassInfoTable::const_name_sites` (it has had a cache at least
    /// once).
    indexed: bool,
}

impl alloc::GC<RValue> for ConstSiteInfo {
    fn mark(&self, alloc: &mut alloc::Allocator<RValue>) {
        if let Some(cache) = &self.cache {
            cache.mark(alloc);
        }
    }
}

impl ConstSiteInfo {
    pub fn format(&self) -> String {
        let ConstSiteInfo {
            name,
            base,
            prefix,
            toplevel,
            ..
        } = self;
        let mut const_name = if *toplevel { "::" } else { "" }.to_string();
        for c in prefix {
            const_name += &format!("{:?}::", c);
        }
        const_name += &format!("{:?}", name);
        format!(
            "{}{}",
            if let Some(base) = base {
                format!("{:?}::", base)
            } else {
                "".to_string()
            },
            const_name
        )
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(transparent)]
pub struct ConstSiteId(pub u32);

/// Number of ways a call site's polymorphic method cache keeps before it
/// counts further keys as megamorphic overflow.
pub const PMC_WAYS: usize = 4;

/// One observed key of a call site's polymorphic method cache.
#[derive(Debug, Clone)]
pub struct PolyCacheEntry {
    /// The receiver's class (`class_for_ic`-unified for method calls, so
    /// `true`/`false` share a way when their method is unified).
    pub recv: CachedClass,
    /// The first argument's class — recorded for the pair-keyed sites
    /// (BinOp / Cmp / Index / StoreIndex), `None` for method calls and
    /// unary operators.
    pub arg: Option<CachedClass>,
    /// The resolved method — method-call sites only; the operator/index
    /// sites re-resolve from the class at JIT compile time.
    pub fid: Option<FuncId>,
    /// How many times the slow path (re-)observed this key. Not a call
    /// count: the fast paths never record, so steady-state monomorphic
    /// traffic does not bump this.
    pub count: u32,
}

/// Polymorphic method cache of a call site: the receiver(-pair) classes
/// the VM observed on its slow paths, up to [`PMC_WAYS`] of them.
/// The JIT reads it to pick a polymorphic inline cache's arms
/// (`compile/pic.rs`) and to tell a key-polymorphic `Hash#[]` site
/// (`builtins/hash.rs`); recording is described in
/// `doc/polymorphic_call.md` §7. Dump it with the `profile` feature.
///
/// One pointer wide, and null until the first recording: a call site that
/// never ran, or never left its fast path, has nothing here.
#[derive(Debug, Clone, Default)]
pub struct PolyCache(Option<Box<PolyCacheInner>>);

#[derive(Debug, Clone, Default)]
struct PolyCacheInner {
    entries: Vec<PolyCacheEntry>,
    /// Recordings that arrived with a fifth distinct key: the site is
    /// megamorphic and a consumer should give up on way dispatch.
    overflow: u32,
}

impl PolyCache {
    pub fn record(&mut self, recv: CachedClass, arg: Option<CachedClass>, fid: Option<FuncId>) {
        self.0.get_or_insert_default().record(recv, arg, fid)
    }

    pub fn entries(&self) -> &[PolyCacheEntry] {
        self.0.as_deref().map_or(&[], |inner| &inner.entries)
    }

    pub fn overflow(&self) -> u32 {
        self.0.as_deref().map_or(0, |inner| inner.overflow)
    }
}

impl PolyCacheInner {
    fn record(&mut self, recv: CachedClass, arg: Option<CachedClass>, fid: Option<FuncId>) {
        for e in self.entries.iter_mut() {
            if e.recv == recv && e.arg == arg {
                e.count += 1;
                if fid.is_some() {
                    // A later resolution wins: a redefinition changed the
                    // target while the key stayed the same.
                    e.fid = fid;
                }
                return;
            }
        }
        if self.entries.len() < PMC_WAYS {
            self.entries.push(PolyCacheEntry {
                recv,
                arg,
                fid,
                count: 1,
            });
        } else {
            self.overflow += 1;
        }
    }
}

impl PolyCache {
    ///
    /// Every slow-path observation this site made, the megamorphic overflow
    /// included. A way's `count` divided by this is its **share** of the
    /// site's misses — the signal a consumer needs to tell "two classes in
    /// steady alternation" from "one class plus a rare tail", which the way
    /// count alone cannot distinguish.
    ///
    /// Like [`PolyCacheEntry::count`] this is a miss count, not a call
    /// count, so it says nothing about how hot the site is — only about how
    /// the misses are distributed across the classes.
    ///
    pub fn observations(&self) -> u32 {
        self.entries()
            .iter()
            .fold(self.overflow(), |acc, e| acc.saturating_add(e.count))
    }

    /// Two or more ways (or an overflow) were observed.
    pub fn is_polymorphic(&self) -> bool {
        self.entries().len() >= 2 || self.overflow() != 0
    }
}

///
/// What the JIT keeps about a megamorphic call site from one compilation
/// to the next (`Store::megamorphic_sites`; `doc/polymorphic_call.md`).
///
#[derive(Default)]
pub(crate) struct MegamorphicSite {
    /// The caches of the site's generic send, once one was compiled: one
    /// per call site (`None`), so that every compilation of it (a
    /// recompile, a copy inlined into another caller) probes and fills the
    /// same table, and the hit counts add up; and one per class of the
    /// caller's `self` for a site that calls a protected method
    /// (`Store::generic_send_key`). Heap-leaked: compiled code holds their
    /// addresses.
    caches: Vec<(
        Option<ClassId>,
        std::ptr::NonNull<crate::codegen::runtime::GenericSendCache>,
    )>,
    /// The classes the site's class-set guard was last compiled with, in
    /// guard order.
    set_members: Vec<CachedClass>,
    /// The tables of answers of a `respond_to?` site
    /// (`Store::respond_to_cache`), one per question: a site inlined into
    /// several callers may ask about a name each of them passes.
    /// Heap-leaked, like the caches.
    respond_to: Vec<(
        (IdentId, bool),
        std::ptr::NonNull<crate::codegen::runtime::GenericSendCache>,
    )>,
}

impl MegamorphicSite {
    fn cache(
        &self,
        key: Option<ClassId>,
    ) -> Option<std::ptr::NonNull<crate::codegen::runtime::GenericSendCache>> {
        self.caches
            .iter()
            .find_map(|(k, cache)| (*k == key).then_some(*cache))
    }
}

impl Store {
    ///
    /// Which cache the generic send of *callid* uses in code compiled for
    /// a `self` of class *caller*: the one of that class when the site has
    /// called a protected method through a receiver ([`ProtectedTarget`]:
    /// the class of `self` decides whether it may), the site's shared one
    /// otherwise.
    ///
    fn generic_send_key(&self, callid: CallSiteId, caller: ClassId) -> Option<ClassId> {
        self[callid].protected_target().map(|_| caller)
    }

    ///
    /// The cache of *callid*'s generic send in code compiled for a `self`
    /// of class *caller*, by address. Allocated on the first compile that
    /// emits one and never freed.
    ///
    pub(crate) fn generic_send_cache(&self, callid: CallSiteId, caller: ClassId) -> u64 {
        let key = self.generic_send_key(callid, caller);
        let mut sites = self.megamorphic_sites.borrow_mut();
        let site = sites.entry(callid).or_default();
        let cache = site.cache(key).unwrap_or_else(|| {
            let cache = std::ptr::NonNull::from(Box::leak(Box::new(
                crate::codegen::runtime::GenericSendCache::new(key),
            )));
            site.caches.push((key, cache));
            cache
        });
        cache.as_ptr() as u64
    }

    ///
    /// The table with what `respond_to?(name, include_all)` at *callid*
    /// answers for the classes seen there (`runtime::jit_respond_to`), by
    /// address. Allocated on the first compile that reads it and never
    /// freed.
    ///
    pub(crate) fn respond_to_cache(
        &self,
        callid: CallSiteId,
        name: IdentId,
        include_all: bool,
    ) -> u64 {
        let mut sites = self.megamorphic_sites.borrow_mut();
        let tables = &mut sites.entry(callid).or_default().respond_to;
        let question = (name, include_all);
        let cache = match tables.iter().find(|(q, _)| *q == question) {
            Some((_, cache)) => *cache,
            None => {
                let cache = std::ptr::NonNull::from(Box::leak(Box::new(
                    crate::codegen::runtime::GenericSendCache::new(None),
                )));
                tables.push((question, cache));
                cache
            }
        };
        cache.as_ptr() as u64
    }

    ///
    /// How often each receiver class went through *callid*'s generic send
    /// in code compiled for a `self` of class *caller*: the entries of its
    /// cache with their hit counts. Empty when the site never compiled one.
    ///
    /// A class is listed under the key the compiled probe uses, which is
    /// the PMC's tag except that every Integer is `Integer` here. The
    /// counts are of the classes the table holds *now*: a class another
    /// one displaced from its entry starts over.
    ///
    pub(crate) fn generic_send_hits(
        &self,
        callid: CallSiteId,
        caller: ClassId,
    ) -> Vec<(CachedClass, u32)> {
        let key = self.generic_send_key(callid, caller);
        let sites = self.megamorphic_sites.borrow();
        let Some(cache) = sites.get(&callid).and_then(|site| site.cache(key)) else {
            return vec![];
        };
        // SAFETY: the cache is leaked, so the pointer is valid; compiled
        // code and `jit_generic_send_check` write it only while running,
        // under the GVL this thread holds, and none of them runs during
        // this read.
        let cache = unsafe { cache.as_ref() };
        cache
            .ways
            .iter()
            .filter_map(|way| {
                ClassId::from(way.class).map(|class| (CachedClass::from_class(class), way.hits))
            })
            .collect()
    }

    ///
    /// What the receivers that went through *callid*'s generic send, in
    /// code compiled for a `self` of class *caller*, resolved its name to:
    /// the entries of its cache, each as its class
    /// (the key the compiled probe uses), its target and its hit count.
    /// Empty when the site never compiled one. An entry resolved under an
    /// older class version is listed too: this is a hint of where the
    /// traffic goes, and no proof of anything.
    ///
    pub(crate) fn generic_send_targets(
        &self,
        callid: CallSiteId,
        caller: ClassId,
    ) -> Vec<(CachedClass, FuncId, u32)> {
        let key = self.generic_send_key(callid, caller);
        let sites = self.megamorphic_sites.borrow();
        let Some(cache) = sites.get(&callid).and_then(|site| site.cache(key)) else {
            return vec![];
        };
        // SAFETY: as in `generic_send_hits`.
        let cache = unsafe { cache.as_ref() };
        cache
            .ways
            .iter()
            .filter_map(|way| {
                let class = CachedClass::from_class(ClassId::from(way.class)?);
                Some((class, FuncId::new(way.fid), way.hits))
            })
            .collect()
    }

    /// The classes *callid*'s class-set guard was last compiled with.
    pub(crate) fn set_guard_members(&self, callid: CallSiteId) -> Vec<CachedClass> {
        self.megamorphic_sites
            .borrow()
            .get(&callid)
            .map(|site| site.set_members.clone())
            .unwrap_or_default()
    }

    /// Record the classes *callid*'s class-set guard is being compiled with.
    pub(crate) fn remember_set_guard(&self, callid: CallSiteId, members: &[CachedClass]) {
        let mut sites = self.megamorphic_sites.borrow_mut();
        let site = sites.entry(callid).or_default();
        if site.set_members != members {
            site.set_members = members.to_vec();
        }
    }
}

///
/// The argument shapes only a small minority of call sites have.
///
/// A site with none of them is the overwhelming majority — 99.8% of the
/// call sites in a definition-heavy file, 98% among the builtins loaded
/// at startup (`MONORUBY_STORE_STATS=1` counts them). Inline, the three
/// empty containers cost 120 bytes at every one of those sites; behind
/// one pointer they cost eight.
///
#[derive(Debug, Clone, Default)]
pub struct CallSiteExtra {
    /// Positions of splat arguments.
    pub splat_pos: Vec<usize>,
    /// Names and positions of keyword arguments.
    pub kw_args: indexmap::IndexMap<IdentId, usize>,
    /// Position of hash splat arguments.
    pub hash_splat_pos: Vec<SlotId>,
    /// What each register of the keyword window holds, in source order.
    pub kw_order: Vec<KwElem>,
}

///
/// One register of a call site's keyword window.
///
/// `kw_order[i]` describes the register at `kw_pos + i`, and the vector
/// is in source order — which is what neither `kw_args` nor
/// `hash_splat_pos` records on its own. The interleaving decides which
/// value wins when a key appears on both sides (`f(**defaults, key:
/// override)`) and the key order of a materialized keyword hash, so
/// every site that builds one walks this list rather than concatenating
/// the two containers (#1407).
///
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum KwElem {
    /// A literal `k: v` pair, by key; its value is in this register.
    Kw(IdentId),
    /// A `**hash` splat; its operand is in this register.
    Splat,
}

/// The empty map `CallSiteInfo::kw_args` hands out for a site with no
/// keyword arguments. `IndexMap::new` does not allocate, so this is one
/// shared, empty header.
static NO_KW_ARGS: std::sync::LazyLock<indexmap::IndexMap<IdentId, usize>> =
    std::sync::LazyLock::new(indexmap::IndexMap::new);

///
/// What only a minority of call sites has: the alternate call sites
/// (*twins*) the JIT compiles in place of a `send`, a `Class#new`, a
/// `yield` or a missing method, the names and Symbols a site was reached
/// with, and the protected methods it resolved.
///
/// Inline these were 144 bytes of `None`s and empty `Vec`s at every site;
/// allocated on the first write they are eight.
///
#[derive(Debug, Clone, Default)]
pub(crate) struct CallSiteCold {
    /// For `recv.send(:name, ...)` / `recv.__send__(:name, ...)` written
    /// with a literal Symbol: an alternate call site describing the direct
    /// call `recv.name(...)` — same receiver, the arguments past the name,
    /// the same result slot, and `bypass_visibility` (a `send` reaches
    /// private methods). Prepared by bytecodegen and never executed by the
    /// VM; the JIT compiles it in place of the name lookup once it has
    /// established that this site still resolves to the builtin `send`
    /// (a redefinition moves the class version, which retires the code).
    pub(crate) send_direct: Option<CallSiteId>,
    /// For `recv.new(args)` with plain positionals and no block: an
    /// alternate call site describing `obj.initialize(args)` — the
    /// receiver is this site's result slot (where the new object lands),
    /// the arguments are this site's, the result is discarded, and
    /// `bypass_visibility` is set as for the Ruby `Class#new`'s
    /// `__builtin_initialize__`. Prepared by bytecodegen and never
    /// executed by the VM; the JIT's inline `Class#new` compiles the
    /// constructor through it as a frameless callee of the allocating
    /// site (`inline_class_new`).
    pub(crate) class_new_init: Option<CallSiteId>,
    /// For `yield [e1, .., en]` (n >= 2, no splat): an alternate call site
    /// describing `yield e1, .., en` — the elements are the temporaries
    /// the Array literal is built from (this site's argument slot + 1 ..),
    /// with the same result slot. A block that auto-splats a lone Array
    /// argument (`FuncInfo::single_arg_expand`) binds its parameters the
    /// same either way, so the JIT yields through this twin and never
    /// builds the Array (`JitContext::yield_expanded_for`). Prepared by
    /// bytecodegen and never executed by the VM.
    pub(crate) yield_expanded: Option<CallSiteId>,
    /// For `yield x` (one plain positional, no keyword): an alternate call
    /// site describing the same yield with [`Self::no_expand`] set — `x`
    /// is bound as one value, never auto-splatted. A block that auto-splats
    /// a lone argument (`FuncInfo::single_arg_expand`) binds an `x` that
    /// is neither an Array nor answers `to_ary` exactly so, and the JIT
    /// yields through this twin when it has proved that of `x`'s class
    /// (`JitContext::yield_scalar_for`): the site is then a simple call
    /// (`Store::is_simple_call`), with everything that follows from one.
    /// Prepared by bytecodegen and never executed by the VM.
    pub(crate) yield_scalar: Option<CallSiteId>,
    /// For `recv.max { .. }` — a literal block and no argument, under a
    /// name some native builtin has a *block form* for
    /// ([`Store::block_form_name`]): an alternate call site naming that
    /// form (`__max_block`), with the same receiver, block and result
    /// slot, and `bypass_visibility` (the forms are private). When the
    /// site resolves to that native, the interpreter runs the form in
    /// its place (`runtime::find_method`) and the JIT compiles this twin
    /// in place of the call (`JitContext::compile_method_call`), whose
    /// inline-cache entry then says what was really assumed: that the
    /// form's name resolves to the form.
    pub(crate) block_form: Option<CallSiteId>,
    /// For a site whose method was found missing: an alternate call site
    /// describing the call of `method_missing(:name, ...)` it amounts to —
    /// see [`Store::note_method_missing`]. The JIT compiles it in place of
    /// the runtime dispatch (`JitContext::compile_method_missing`); the VM
    /// never executes it.
    pub(crate) missing_twin: Option<CallSiteId>,
    /// This site is the [`Self::missing_twin`] of a call of the method
    /// named here: its first positional, register `args`, is that Symbol.
    /// No register holds it. What `args` holds is the caller's own, and the
    /// compiler takes the constant instead wherever it reads an argument
    /// (`AbstractFrame::arg_mode`). With it goes how that call is written,
    /// for the default `method_missing` should the program's one reach it.
    pub(crate) lead: Option<(IdentId, MethodMissingStyle)>,
    /// For a `yield x` site: the call `x.sym` it amounts to for each
    /// `&:sym` block it has been reached with — see [`SymbolTwin`]. The
    /// one answered last comes first.
    pub(crate) symbol_twins: Vec<SymbolTwin>,
    /// For such a site: each name it has been interpreted with and the
    /// direct call it amounts to under that name.
    pub(crate) send_twins: Vec<(IdentId, CallSiteId)>,
    /// How many times the site has been interpreted with each name of
    /// `send_twins` (same order), for the JIT's name dispatch
    /// (`JitContext::compile_send_name_dispatch`) to order its arms by.
    pub(crate) send_twin_counts: Vec<u32>,
    /// The protected methods this site called last through a receiver,
    /// the latest first — see [`ProtectedTarget`]. (Boxed: few sites
    /// have one.)
    pub(crate) protected_targets: Option<Box<[ProtectedTarget; PROTECTED_TARGETS]>>,
}

/// Infomation for a call site.
#[derive(Debug, Clone)]
pub struct CallSiteInfo {
    /// Name of method. (None for *super*)
    pub name: Option<IdentId>,
    /// Position of the callsite in bytecode.
    pub(crate) bc_pos: BcIndex,
    /// Position of the receiver.
    pub(crate) recv: SlotId,
    /// Position of the first argument.
    pub(crate) args: SlotId,
    /// Number of positional arguments.
    pub pos_num: usize,
    /// Splat / keyword / hash-splat arguments, or `None` when the site
    /// passes none — see [`CallSiteExtra`].
    extra: Option<Box<CallSiteExtra>>,
    /// *FuncId* of passed block.
    pub block_fid: Option<FuncId>,
    /// Position of block argument.
    pub(crate) block_arg: Option<SlotId>,
    /// Postion of keyword arguments.
    pub(crate) kw_pos: SlotId,
    /// Position where the result is to be stored to.
    pub(crate) dst: Option<SlotId>,
    pub(crate) forwarding: bool,
    /// Treat this call as a function call for visibility purposes
    /// (bypass `private`), regardless of whether the receiver is
    /// `self`. Set for the privileged `recv.__builtin_initialize__(...)`
    /// intrinsic spelling so `Class#new` can drive a class's private
    /// `initialize` while keeping the natural forwarding-call shape
    /// (which the D1 forwarding-rest deferral can specialize).
    pub(crate) bypass_visibility: bool,
    /// A "variable call" (bare identifier, no receiver / args /
    /// parens): a failed lookup raises NameError instead of
    /// NoMethodError.
    pub(crate) vcall: bool,
    /// Polymorphic method cache — the receiver(-pair) classes the VM
    /// observed at this site. See [`PolyCache`].
    pub pmc: PolyCache,
    /// This site is the [`Self::yield_scalar`] twin of a `yield`: its one
    /// argument is not expanded, whatever the block's parameters.
    pub(crate) no_expand: bool,
    /// `[e1, .., en].min` / `.max` written on a non-constant Array literal
    /// itself, with no argument and no block — the shape CRuby compiles
    /// to `opt_newarray_send`, which never builds the Array and compares
    /// *each element with the running extreme* (`v <=> best`), where
    /// `Array#min` / `#max` called on an Array compare the running extreme
    /// with each element (`best <=> v`). The two differ in the receiver a
    /// user-defined `<=>` sees and in the operands a failed comparison
    /// names: `[x, "a"].min` is "comparison of String with 1 failed",
    /// `a = [x, "a"]; a.min` "comparison of Integer with String failed".
    /// The builtin (`array::newarray_send`) and the JIT's elided form
    /// (`runtime::opt_newarray_min`) read the flag.
    pub(crate) newarray_recv: bool,
    /// A `send(name, ..)` site still collecting the names it is reached
    /// with — see [`Store::open_send_profile`].
    send_profile: bool,
    /// The twins and profiles few sites have — see [`CallSiteCold`].
    cold: Option<Box<CallSiteCold>>,
}

/// How many [`ProtectedTarget`]s a call site keeps: as many as its PMC
/// has ways.
const PROTECTED_TARGETS: usize = 4;

impl CallSiteInfo {
    #[inline]
    fn cold(&self) -> Option<&CallSiteCold> {
        self.cold.as_deref()
    }

    /// The site's [`CallSiteCold`], allocated now if it had none.
    #[inline]
    pub(crate) fn cold_mut(&mut self) -> &mut CallSiteCold {
        self.cold.get_or_insert_default()
    }

    /// Does the site have a [`CallSiteCold`]? (For the memory report.)
    pub(crate) fn has_cold(&self) -> bool {
        self.cold.is_some()
    }

    /// See [`CallSiteCold::send_direct`].
    #[inline]
    pub(crate) fn send_direct(&self) -> Option<CallSiteId> {
        self.cold()?.send_direct
    }

    /// See [`CallSiteCold::class_new_init`].
    #[inline]
    pub(crate) fn class_new_init(&self) -> Option<CallSiteId> {
        self.cold()?.class_new_init
    }

    /// See [`CallSiteCold::yield_expanded`].
    #[inline]
    pub(crate) fn yield_expanded(&self) -> Option<CallSiteId> {
        self.cold()?.yield_expanded
    }

    /// See [`CallSiteCold::yield_scalar`].
    #[inline]
    pub(crate) fn yield_scalar(&self) -> Option<CallSiteId> {
        self.cold()?.yield_scalar
    }

    /// See [`CallSiteCold::block_form`].
    #[inline]
    pub(crate) fn block_form(&self) -> Option<CallSiteId> {
        self.cold()?.block_form
    }

    /// See [`CallSiteCold::missing_twin`].
    #[inline]
    pub(crate) fn missing_twin(&self) -> Option<CallSiteId> {
        self.cold()?.missing_twin
    }

    /// See [`CallSiteCold::lead`].
    #[inline]
    pub(crate) fn lead(&self) -> Option<(IdentId, MethodMissingStyle)> {
        self.cold()?.lead
    }

    #[inline]
    fn symbol_twins(&self) -> &[SymbolTwin] {
        self.cold().map_or(&[], |c| &c.symbol_twins)
    }

    #[inline]
    fn send_twins(&self) -> &[(IdentId, CallSiteId)] {
        self.cold().map_or(&[], |c| &c.send_twins)
    }

    #[inline]
    fn send_twin_counts(&self) -> &[u32] {
        self.cold().map_or(&[], |c| &c.send_twin_counts)
    }

    /// The protected method this site called last through a receiver.
    pub(crate) fn protected_target(&self) -> Option<ProtectedTarget> {
        self.cold()?.protected_targets.as_ref().map(|t| t[0])
    }

    /// What the site calls for a receiver of class *recv* when the
    /// caller's `self` is of class *caller*, if it has resolved that pair
    /// under the class version *version* to a protected method.
    #[inline]
    pub(crate) fn protected_target_for(
        &self,
        recv: ClassId,
        caller: ClassId,
        version: u32,
    ) -> Option<FuncId> {
        self.cold()?
            .protected_targets
            .as_ref()?
            .iter()
            .find_map(|t| {
                (t.version == version && t.recv.id() == recv && t.caller == caller).then_some(t.fid)
            })
    }

    /// Note such a resolution.
    pub(crate) fn set_protected_target(&mut self, target: ProtectedTarget) {
        let cold = self.cold_mut();
        match &mut cold.protected_targets {
            Some(targets) => {
                targets.rotate_right(1);
                targets[0] = target;
            }
            None => cold.protected_targets = Some(Box::new([target; PROTECTED_TARGETS])),
        }
    }
}

///
/// What a call site `recv.name` resolved to when *name* is a protected
/// method of *recv*: whether such a call is allowed is decided by the
/// `self` of the calling frame (`Executor::protected_callable_from`), so
/// the answer is good for one class of receiver *and* one class of caller.
///
/// The site's inline cache is keyed by the receiver's class alone and
/// one site is run by callers of several classes (a method of a module,
/// or of a common superclass), so such a resolution never goes there
/// (#2666): the interpreter comes back to `runtime::find_method` on every
/// execution, which answers from here, and the JIT, whose units are
/// compiled for one class of `self`, resolves the receiver class named
/// here under its own (`JitContext::jit_visibility_blocks`). A site
/// keeps the last four, for the method of a superclass that instances of
/// several subclasses run, or call on, in turns. The generic send of such
/// a site has a cache per class of `self` (`Store::generic_send_key`),
/// where an allowed target gets an entry like any other.
///
#[derive(Debug, Clone, Copy)]
pub(crate) struct ProtectedTarget {
    /// The receiver's class, as an inline cache names it.
    pub(crate) recv: CachedClass,
    /// The class of the caller's `self` the call was allowed for.
    pub(crate) caller: ClassId,
    /// The class version the answer was made under.
    pub(crate) version: u32,
    pub(crate) fid: FuncId,
}

///
/// `yield x` to a `&:sym` block is the call `x.sym`. A method specialized
/// for a call site that passes `&:sym` compiles its `yield` as that call
/// (`JitContext::symbol_yield`), and a call needs a call site with the
/// method's name on it: this is one, made the first time the yield site
/// runs with that symbol, with the yielded value as the receiver and the
/// yield's destination.
///
/// The yield bytecode has no inline cache to say what class the receiver
/// was, so the run-time helpers note the last one here.
///
#[derive(Debug, Clone)]
pub(crate) struct SymbolTwin {
    pub(crate) symbol: IdentId,
    /// The call site of `x.sym`.
    pub(crate) twin: CallSiteId,
    /// The class of the value yielded last.
    pub(crate) class: ClassId,
}

/// How many symbols one `yield` site keeps a [`SymbolTwin`] for.
const SYMBOL_TWINS_MAX: usize = 8;

/// How many names one `send(name, ..)` site keeps a twin for.
const SEND_TWINS_MAX: usize = 16;

/// A `send` site stops counting once one of its names has come this often.
const SEND_PROFILE_MAX_COUNT: u32 = 1 << 16;

impl CallSiteInfo {
    /// Positions of splat arguments; empty when the site has none.
    pub fn splat_pos(&self) -> &[usize] {
        self.extra.as_ref().map_or(&[], |e| &e.splat_pos)
    }

    /// Names and positions of keyword arguments; empty when the site
    /// has none.
    pub fn kw_args(&self) -> &indexmap::IndexMap<IdentId, usize> {
        self.extra.as_ref().map_or(&NO_KW_ARGS, |e| &e.kw_args)
    }

    /// Positions of hash splat arguments; empty when the site has none.
    pub fn hash_splat_pos(&self) -> &[SlotId] {
        self.extra.as_ref().map_or(&[], |e| &e.hash_splat_pos)
    }

    ///
    /// The keyword window register by register, in source order:
    /// `kw_order()[i]` describes `kw_pos + i`. Empty when the site
    /// passes no keywords.
    ///
    pub fn kw_order(&self) -> &[KwElem] {
        self.extra.as_ref().map_or(&[], |e| &e.kw_order)
    }

    ///
    /// Whether the literal `k: v` pair in window register `i` leaves no
    /// trace at all, because the site writes the same key again later
    /// *and* builds its keyword hash statically.
    ///
    /// Without a `**hash` splat CRuby's compiler folds the whole keyword
    /// list into one hash, so an overwritten pair is simply dropped and
    /// the key ends up in the *later* pair's place:
    /// `f(a: 1, b: 2, a: 3)` passes `{b: 2, a: 3}`. Add a splat anywhere
    /// and the list is merged at run time instead, where the key keeps
    /// the first place it was given: `f(a: 1, b: 2, a: 3, **{})` passes
    /// `{a: 3, b: 2}`. Both are observable, so both are reproduced here.
    ///
    pub fn kw_overwritten_literal(&self, i: usize) -> bool {
        if !self.hash_splat_pos().is_empty() {
            return false;
        }
        let order = self.kw_order();
        match order[i] {
            KwElem::Kw(name) => order[i + 1..].contains(&KwElem::Kw(name)),
            KwElem::Splat => false,
        }
    }

    /// No splat, no keyword and no `**hash` at this site.
    pub(crate) fn positional_only(&self) -> bool {
        self.extra.is_none()
    }

    /// The keywords of a site that passes literal `k: v` pairs and
    /// nothing else out of the ordinary: no splat and no `**hash`.
    pub(crate) fn literal_keywords(&self) -> Option<&CallSiteExtra> {
        self.extra
            .as_deref()
            .filter(|e| e.splat_pos.is_empty() && e.hash_splat_pos.is_empty())
    }

    pub fn kw_may_exists(&self) -> bool {
        !self.kw_args().is_empty() || !self.hash_splat_pos().is_empty()
    }

    pub fn has_splat(&self) -> bool {
        !self.splat_pos().is_empty()
    }

    pub fn has_hash_splat(&self) -> bool {
        !self.hash_splat_pos().is_empty()
    }

    ///
    /// The size of the keyword window — one register per keyword source,
    /// which is *not* `kw_args().len() + hash_splat_pos().len()`: a key
    /// written twice (`f(a: 1, a: 2)`) holds two registers but one
    /// `kw_args` entry.
    ///
    pub fn kw_len(&self) -> usize {
        self.kw_order().len()
    }

    pub fn is_func_call(&self) -> bool {
        self.recv.is_self() || self.bypass_visibility
    }

    pub fn block_handler(&self, lfp: Lfp) -> Option<BlockHandler> {
        if let Some(block_fid) = self.block_fid {
            let bh = BlockHandler::from_caller(block_fid);
            Some(bh)
        } else if let Some(block_arg) = self.block_arg {
            match lfp.register(block_arg) {
                Some(v) => Some(BlockHandler::new(v)),
                None => None,
            }
        } else {
            None
        }
    }

    ///
    /// How this site's call is written, for the `method_missing` it falls
    /// back to.
    ///
    pub(crate) fn method_missing_style(&self) -> MethodMissingStyle {
        if self.name.is_none() {
            MethodMissingStyle::Super
        } else if self.vcall {
            MethodMissingStyle::VCall
        } else if self.is_func_call() {
            MethodMissingStyle::FCall
        } else {
            MethodMissingStyle::Plain
        }
    }

    ///
    /// The constant this site passes in place of what register *slot*
    /// holds ([`Self::lead`]).
    ///
    pub(crate) fn lead_at(&self, slot: SlotId) -> Option<Value> {
        self.lead()
            .filter(|_| slot == self.args)
            .map(|(name, _)| Value::symbol(name))
    }

    ///
    /// Append the positional arguments this site holds in `lfp` to `args`,
    /// every splat expanded. The operand of a splat is an Array by now;
    /// anything else is passed as it is.
    ///
    pub(crate) fn extend_positionals(&self, lfp: Lfp, args: &mut smallvec::SmallVec<[Value; 8]>) {
        let splat_pos = self.splat_pos();
        for i in 0..self.pos_num {
            let v = lfp.register(self.args + i).unwrap();
            if splat_pos.contains(&i)
                && let Some(ary) = v.try_array_ty()
            {
                args.extend_from_slice(&ary);
            } else {
                args.push(v);
            }
        }
    }

    ///
    /// This call site has no keyword arguments, no splat arguments, no hash splat arguments, and no block argument.
    ///
    pub fn is_simple(&self) -> bool {
        self.kw_len() == 0 && !self.has_splat() && self.block_arg.is_none()
    }

    ///
    /// The arguments of a `send` whose target can be called directly
    /// through a twin site ([`CallSiteInfo::send_direct`],
    /// [`Store::note_symbol_send`]): the name in a register of its own,
    /// then plain positionals and at most one splat, the last
    /// (`send(name, x, *rest)`), with or without a `&blk`. No keywords,
    /// but for the ones a `send(name, x, ...)` passes on: there the
    /// splat is the forwarded rest and the one keyword source the
    /// forwarded `**kwrest`, and the twin forwards the same
    /// ([`Store::new_send_twin`]).
    ///
    pub(crate) fn send_twin_shape(&self) -> bool {
        let keywords = if self.forwarding {
            self.kw_args().is_empty() && self.hash_splat_pos().len() == 1
        } else {
            !self.kw_may_exists()
        };
        keywords
            && match self.splat_pos() {
                [] => self.pos_num >= 1 && !self.forwarding,
                [pos] => self.pos_num >= 2 && *pos == self.pos_num - 1,
                _ => false,
            }
    }

    pub(crate) fn object_send_single_splat(&self) -> bool {
        self.splat_pos().len() == 1 && self.pos_num == 1 && !self.kw_may_exists()
    }

    pub fn format_args(&self) -> String {
        let splat_pos = self.splat_pos();
        let CallSiteInfo {
            pos_num,
            kw_pos,
            block_arg,
            block_fid,
            args,
            ..
        } = self;
        let mut s = String::new();
        if *pos_num > 0 {
            for i in 0..*pos_num {
                if i > 0 {
                    s += ",";
                }
                if splat_pos.contains(&i) {
                    s += "*";
                }
                s += &format!("{:?}", *args + i);
            }
        }
        // The keyword window in source order, which is the order it was
        // written in.
        for (i, elem) in self.kw_order().iter().enumerate() {
            if !s.is_empty() {
                s += ",";
            }
            let reg = *kw_pos + i;
            s += &match elem {
                KwElem::Kw(name) => format!("{name}:{reg:?}"),
                KwElem::Splat => format!("**{reg:?}"),
            };
        }
        if let Some(block_arg) = block_arg {
            if s.len() > 0 {
                s += ",";
            }
            s += &format!("&{:?}", block_arg);
        }
        s = format!("({})", s);
        if let Some(block_fid) = block_fid {
            s += &format!(" {{ {:?} }}", block_fid);
        }
        s
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[repr(transparent)]
pub struct CallSiteId(pub u32);

impl std::convert::From<u32> for CallSiteId {
    fn from(id: u32) -> Self {
        Self(id)
    }
}

impl CallSiteId {
    pub fn get(&self) -> u32 {
        self.0
    }
}

#[derive(Debug, Clone)]
pub struct OptCaseInfo {
    pub min: u16,
    pub max: u16,
    pub branch_table: Box<[u32]>,
    pub offsets: Vec<u32>,
}

impl OptCaseInfo {
    /// The branch for the key *idx*, as CRuby's `opt_case_dispatch` looks
    /// a `case` whose `when` values are all Integer literals up: a Fixnum
    /// or an integral Float by value, any other number, special constant
    /// or String to the `else` body (`offsets[1]`). Any other key is
    /// matched by calling `===` on each `when` value, in the fallback
    /// chain (`offsets[0]`).
    pub(crate) fn find(&self, idx: Value) -> u32 {
        let int = if let Some(i) = idx.try_fixnum() {
            Some(i)
        } else if let Some(f) = idx.try_float() {
            (f.fract() == 0.0 && f.abs() < 65536.0).then_some(f as i64)
        } else if idx.is_packed_value()
            || matches!(idx.unpack(), RV::BigInt(_))
            || idx.is_rstring_inner().is_some()
        {
            None
        } else {
            return self.offsets[0];
        };
        if let Some(i) = int
            && let Ok(i) = u16::try_from(i)
            && i >= self.min
            && i <= self.max
        {
            return self.branch_table[(i - self.min) as usize];
        }
        self.offsets[1]
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(transparent)]
pub struct OptCaseId(pub u32);

impl std::convert::From<u32> for OptCaseId {
    fn from(id: u32) -> Self {
        Self(id)
    }
}

impl OptCaseId {
    pub fn get(&self) -> u32 {
        self.0
    }
}

#[cfg(test)]
mod tests {
    use crate::Globals;

    ///
    /// `extra` is allocated for exactly the call sites that pass a splat,
    /// a keyword or a hash splat — the invariant `is_simple` and the
    /// accessors rest on.
    ///
    #[test]
    fn only_the_unusual_call_sites_allocate_extra() {
        let mut globals = Globals::new_test();
        globals
            .run(
                "def m(*a, **k) = [a, k]\nm(1)\nm(*[1, 2])\nm(k: 1)\nm(**{k: 1})\n",
                std::path::Path::new("test.rb"),
            )
            .expect("run");
        let with_extra = globals
            .store
            .callsite_info
            .iter()
            .filter(|c| c.extra.is_some())
            .count();
        let unusual = globals
            .store
            .callsite_info
            .iter()
            .filter(|c| {
                !c.splat_pos().is_empty()
                    || !c.kw_args().is_empty()
                    || !c.hash_splat_pos().is_empty()
            })
            .count();
        assert_eq!(with_extra, unusual, "extra allocated for a plain call site");
        assert!(unusual >= 3, "expected the splat / kw / hash-splat sites");

        // A site with no extra reports empty, not a panic, through every
        // accessor — the empty map included.
        let plain = globals
            .store
            .callsite_info
            .iter()
            .find(|c| c.extra.is_none())
            .expect("a plain call site");
        assert!(plain.splat_pos().is_empty());
        assert!(plain.kw_args().is_empty());
        assert!(plain.hash_splat_pos().is_empty());
        assert_eq!(plain.kw_len(), 0);
        assert!(!plain.has_splat());
        assert!(!plain.has_hash_splat());
        assert!(!plain.kw_may_exists());
    }

    ///
    /// The dump helpers (`--features emit-bc` / `dump-traceir`) render
    /// every shape of const site and call site.
    ///
    #[test]
    fn const_and_call_sites_format_their_operands() {
        let mut globals = Globals::new_test();
        globals
            .run(
                r#"
                module SitesA; module SitesB; C = 1; end; end
                SitesA::SitesB::C
                ::SitesA
                m = SitesA
                m::SitesB
                def sm(*a, k: 0, **kw, &b) = [a, k, kw, b]
                pr = proc {}
                sm(1, *[2], k: 3, **{z: 4}, &pr)
                sm(**{}, k: 1)
                sm { 5 }
                "#,
                std::path::Path::new("test.rb"),
            )
            .expect("run");
        let consts: Vec<String> = globals
            .store
            .constsite_info
            .iter()
            .map(|c| c.format())
            .collect();
        assert!(consts.iter().any(|c| c.starts_with("::")), "{consts:?}");
        assert!(consts.iter().any(|c| c.contains("::")), "{consts:?}");
        let calls: Vec<String> = globals
            .store
            .callsite_info
            .iter()
            .map(|c| c.format_args())
            .collect();
        assert!(calls.iter().any(|c| c.contains('*')), "{calls:?}");
        assert!(calls.iter().any(|c| c.contains("**")), "{calls:?}");
        assert!(calls.iter().any(|c| c.contains('&')), "{calls:?}");
        assert!(calls.iter().any(|c| c.contains('{')), "{calls:?}");
        assert!(calls.iter().any(|c| c.contains(':')), "{calls:?}");
    }
}
