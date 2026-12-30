use super::*;

/// Diagnostics: cumulative count / bytes of heap-frame promotions
/// (`MONORUBY_FRAME_STATS=1` prints them at exit). The buffers are no
/// longer leaked — they are registered with the GC and reclaimed by
/// `Allocator::sweep_heap_frames` once unreachable.
pub(crate) static FRAME_PROMOTIONS: std::sync::atomic::AtomicU64 =
    std::sync::atomic::AtomicU64::new(0);
pub(crate) static FRAME_LEAK_BYTES: std::sync::atomic::AtomicU64 =
    std::sync::atomic::AtomicU64::new(0);

/// Wrap frame contents (`locals.., SELF, BLOCK, SVAR, META, OUTER` in
/// ascending memory order) into a heap buffer owned by an
/// `ObjTy::FRAME` arena wrapper, and return the frame's LFP.
///
/// The buffer gets one extra trailing word holding the wrapper's
/// `Value` bits: `Lfp::mark` follows it (at `lfp + 8`, one past
/// LFP_OUTER) to mark the wrapper through the ordinary page bitmap,
/// and the ordinary sweep reclaims the buffer via the wrapper's
/// `free()` once the frame is unreachable — no side table.
///
/// Wrapper allocation uses `try_borrow_mut` so this is a safe fallback
/// (the trailing word stays 0 and the frame is simply never reclaimed,
/// as the old registry-skip path behaved) if the allocator is already
/// borrowed — promotion never runs during a GC cycle, so this is
/// purely defensive.
#[inline]
///
/// `contents` should have room for one more word: the back-pointer slot is
/// pushed here, and a full Vec would be reallocated (and the boxed slice
/// shrunk again) on every promotion.
fn wrap_promoted_frame(mut contents: Vec<u64>) -> Lfp {
    use std::sync::atomic::Ordering::Relaxed;
    FRAME_PROMOTIONS.fetch_add(1, Relaxed);
    FRAME_LEAK_BYTES.fetch_add((contents.len() * 8) as u64, Relaxed);
    contents.push(0); // the wrapper back-pointer slot
    let v: Box<[u64]> = contents.into_boxed_slice();
    let len = v.len();
    let base = Box::into_raw(v) as *mut u64;
    let allocatable = alloc::ALLOC
        .try_with(|a| a.try_borrow_mut().is_ok())
        .unwrap_or(false);
    if allocatable {
        let wrapper = Value::new_frame(base, len);
        // SAFETY: `base` points at the freshly leaked `len`-word buffer.
        unsafe { *base.add(len - 1) = wrapper.id() };
    }
    // SAFETY: the buffer outlives this call (leaked above); LFP_OUTER is
    // the word below the back-pointer slot.
    unsafe { Lfp::from_heap_buffer(base, len) }
}

/// `(count, bytes)` of heap frames promoted so far (diagnostics).
pub fn frame_leak_stats() -> (u64, u64) {
    use std::sync::atomic::Ordering::Relaxed;
    (
        FRAME_PROMOTIONS.load(Relaxed),
        FRAME_LEAK_BYTES.load(Relaxed),
    )
}

///
/// Control frame pointer.
///
/// CFP points to a control frame which corresponds to an each function call.
/// The control frame contains a CFP of the previous control frame, LFP, and a base pointer.
///
#[derive(Debug, Clone, Copy, PartialEq, PartialOrd)]
#[repr(transparent)]
pub struct Cfp(std::ptr::NonNull<Option<Cfp>>);

impl Cfp {
    ///
    /// Create new CFP from a raw pointer.
    ///
    /// ### safety
    /// This function is extremely dangerous. Programmer must ensure that *ptr* is a valid pointer which pointes to a control frame.
    ///
    unsafe fn new(ptr: *mut u8) -> Self {
        Cfp(std::ptr::NonNull::new(ptr as *mut Option<Cfp>).unwrap())
    }

    ///
    /// Get inner raw pointer.
    ///
    pub(crate) fn as_ptr(&self) -> *const Option<Cfp> {
        self.0.as_ptr()
    }

    ///
    /// Get a previous control frame of *self*.
    ///
    pub fn prev(&self) -> Option<Self> {
        unsafe { *self.as_ptr() }
    }

    ///
    /// The machine return address this frame will `ret` to.
    ///
    /// Read-only: chain deopt *overwrites* this slot to redirect a suspended
    /// JIT frame's return into the VM's shared post-call continuation stub,
    /// but it does so from the site's compiled conversion stub, not from Rust
    /// (`doc/chain_deopt.md` §8).
    ///
    /// ### safety
    /// *self* must be a live control frame of the current thread's stack.
    ///
    pub unsafe fn return_addr(&self) -> Option<monoasm::CodePtr> {
        unsafe { *(self.as_ptr() as *const Option<monoasm::CodePtr>).add(1 + BP_CFP as usize / 8) }
    }

    ///
    /// The machine frame pointer (`rbp`/`x29`) of the frame owning this CFP:
    /// every frame — VM, JIT, or native wrapper — establishes
    /// `bp == cfp + BP_CFP` in its prologue, so the address itself is the
    /// register's value and `[bp]` is the saved caller bp.
    ///
    pub(crate) fn frame_bp(&self) -> *mut u64 {
        unsafe { (self.as_ptr() as *mut u64).add(BP_CFP as usize / 8) }
    }

    ///
    /// The caller's suspended *pc*, read from the cont-frame slot the
    /// caller wrote just before calling into this frame (CFP+24: the
    /// VM's `push_cont_frame` `pushq r13`, the JIT's equivalent store,
    /// or a zero sentinel from the invoker). This is the raw slot —
    /// consumers must range-validate the value against the caller
    /// frame's bytecode span before trusting it, since not every
    /// dispatch path writes it.
    ///
    /// The other half of the 16-byte cont frame — the *pad* slot at CFP+32 —
    /// is reserved by every caller and read by nothing on the normal return
    /// path; chain deopt reuses it for the converted call's per-site
    /// continuation word, written by the site's compiled conversion stub and
    /// read by `gen_chain_cont_stub` after this frame's `ret`
    /// (`doc/chain_deopt.md` §9.3).
    ///
    pub(crate) fn caller_pc_slot(&self) -> u64 {
        unsafe { *(self.as_ptr() as *const u64).add(3) }
    }

    /// The pad slot of the cont frame, next to [`Self::caller_pc_slot`].
    /// Meaningful only where the pc slot says so
    /// ([`LEAF_CALL_PC_TAG`](crate::executor::LEAF_CALL_PC_TAG)).
    pub(crate) fn caller_pad_slot(&self) -> u64 {
        unsafe { *(self.as_ptr() as *const u64).add(4) }
    }

    ///
    /// Get LFP.
    ///
    pub(crate) fn lfp(&self) -> Lfp {
        unsafe { *(self.as_ptr().sub(CFP_LFP as usize / 8) as *mut Lfp) }
    }

    ///
    /// Get outermost LFP.
    ///
    pub(crate) fn outermost_lfp(&self) -> Lfp {
        self.lfp().outermost().0
    }

    ///
    /// Get outermost LFP and the depth.
    ///
    pub(crate) fn outermost_lfp_depth(&self) -> (Lfp, usize) {
        self.lfp().outermost()
    }

    pub(crate) fn block_given(&self) -> bool {
        self.lfp().yield_home().block().is_some()
    }

    ///
    /// Set LFP.
    ///
    pub unsafe fn set_lfp(&mut self, lfp: Lfp) {
        unsafe { *(self.as_ptr().sub(CFP_LFP as usize / 8) as *mut Lfp) = lfp };
    }

    ///
    /// Get *FuncId* of a current method / classdef.
    ///
    pub fn method_func_id(&self) -> FuncId {
        self.outermost_lfp().func_id()
    }

    pub fn method_func_id_depth(&self) -> (FuncId, usize) {
        let (lfp, depth) = self.outermost_lfp_depth();
        (lfp.func_id(), depth)
    }

    ///
    /// Get *FuncId* of a current position in the source code.
    ///
    pub fn get_source_pos(&self) -> FuncId {
        let mut cfp = Some(*self);
        while let Some(inner_cfp) = cfp {
            if !inner_cfp.lfp().meta().is_native() {
                return inner_cfp.lfp().func_id();
            }
            cfp = inner_cfp.prev();
        }
        unreachable!("get_source_pos: non-native method not found.")
    }

    ///
    /// Walk outwards to the nearest Ruby frame, `self` included.
    ///
    /// `Kernel#eval` / `Module#class_eval` / `BasicObject#instance_eval`
    /// may be reached through builtin frames (`send`, a Rust-written
    /// helper, mspec, …), and the eval body has to be anchored to the
    /// Ruby scope that wrote the call — its locals, its lexical nesting
    /// — not to the builtin that happens to sit in between.
    ///
    pub(crate) fn nearest_ruby_frame(&self) -> Cfp {
        let mut cfp = Some(*self);
        while let Some(inner_cfp) = cfp {
            if !inner_cfp.lfp().meta().is_native() {
                return inner_cfp;
            }
            cfp = inner_cfp.prev();
        }
        // No Ruby frame anywhere below: keep the frame we were given, so
        // the caller reports its own error rather than panicking here.
        *self
    }
}

impl Executor {
    ///
    /// Get *BlockHandler* of a current method / classdef.
    ///
    pub fn get_block(&self) -> Option<BlockHandler> {
        let cfp = self.cfp();
        let lfp = cfp.lfp().yield_home();
        let bh = lfp.block()?;
        Some(match bh.0.try_fixnum() {
            Some(mut i) => {
                i = Self::traverse_cfp(self, cfp, lfp, i)?;
                BlockHandler::new(Value::integer(i))
            }
            None => bh,
        })
    }

    // TODO: this does not support nested fibers.
    pub fn prev_cfp(vm: &Executor, cfp: Cfp) -> (&Executor, Cfp) {
        match cfp.prev() {
            Some(prev) => (vm, prev),
            None => {
                // SAFETY: parent_fiber is set when a fiber is resumed.
                let vm = unsafe { vm.parent_fiber.unwrap().as_ref() };
                (vm, vm.cfp())
            }
        }
    }

    /// Try to get the previous CFP, returning `None` if there is no previous
    /// frame and no parent fiber (i.e. the Proc's enclosing method has already
    /// returned — "detached context").
    pub(crate) fn try_prev_cfp(vm: &Executor, cfp: Cfp) -> Option<(&Executor, Cfp)> {
        match cfp.prev() {
            Some(prev) => Some((vm, prev)),
            None => {
                // SAFETY: parent_fiber is set when a fiber is resumed.
                let parent = unsafe { vm.parent_fiber?.as_ref() };
                Some((parent, parent.cfp()))
            }
        }
    }

    /// Traverse the CFP chain to find the target LFP.
    /// Returns `None` if the CFP chain is exhausted before finding the target
    /// (detached Proc context — the enclosing method has already returned).
    fn traverse_cfp(mut vm: &Executor, mut cfp: Cfp, lfp: Lfp, mut i: i64) -> Option<i64> {
        loop {
            if cfp.lfp() == lfp {
                return Some(i);
            }
            i += 1;
            (vm, cfp) = Self::try_prev_cfp(vm, cfp)?;
        }
    }

    /// Whether `target` is the LFP of a frame still live on the current
    /// control-frame chain (walking parent fibers too). Used to decide
    /// whether a `MethodReturn` escaping a `Proc#call` can still unwind
    /// to its creation-site method (a non-local return) or whether that
    /// method has already returned — in which case the return is a
    /// `LocalJumpError`. A promoted (heap) home frame is matched because
    /// `move_frame_to_heap` redirects its on-stack `cfp.lfp()` to the
    /// heap copy.
    pub(crate) fn is_frame_on_stack(&self, target: Lfp) -> bool {
        let mut vm: &Executor = self;
        let mut cfp = self.cfp();
        loop {
            if cfp.lfp() == target {
                return true;
            }
            match Self::try_prev_cfp(vm, cfp) {
                Some((v, prev)) => (vm, cfp) = (v, prev),
                None => return false,
            }
        }
    }
}

///
/// Local frame pointer.
///
/// the LFP points a local frame which contains self value, local variables, given block, and meta data which correspond to an each function call.
/// Most local frames are on the stack, but some local frames are placed on the heap in such situations like closures.
///
#[derive(Debug, Clone, Copy, PartialEq, PartialOrd)]
#[repr(transparent)]
pub struct Lfp(std::ptr::NonNull<u8>);

impl std::ops::Deref for Lfp {
    type Target = std::ptr::NonNull<u8>;
    fn deref(&self) -> &Self::Target {
        &self.0
    }
}

impl std::cmp::PartialEq<Cfp> for Lfp {
    fn eq(&self, other: &Cfp) -> bool {
        self.as_ptr() == other.as_ptr() as _
    }
}

impl std::cmp::PartialOrd<Cfp> for Lfp {
    fn partial_cmp(&self, other: &Cfp) -> Option<std::cmp::Ordering> {
        self.as_ptr().partial_cmp(&(other.as_ptr() as _))
    }
}

impl alloc::GC<RValue> for Lfp {
    fn mark(&self, alloc: &mut alloc::Allocator<RValue>) {
        // A reachable heap frame: mark its `ObjTy::FRAME` wrapper via the
        // back-pointer word at `lfp + 8` (one past LFP_OUTER, the top of
        // the promoted buffer). The page bitmap both records the frame
        // live this cycle and cuts off re-walks (the outer chain is a
        // DAG — marking stays O(n) and cycle-safe); the wrapper's
        // `mark_children` walks the contents below. A zero word is a
        // frame whose wrapper allocation was skipped (allocator
        // unavailable at promotion — purely defensive): walk it directly;
        // it is never reclaimed, as before.
        if let Some(wrapper) = self.wrapper() {
            wrapper.mark(alloc);
            return;
        }
        self.mark_contents(alloc, self.meta().regs());
    }
}

impl Lfp {
    /// The `ObjTy::FRAME` wrapper of a heap frame (`None` for a frame on
    /// the stack, and for a heap frame promoted without one).
    fn wrapper(&self) -> Option<Value> {
        if self.on_stack() {
            return None;
        }
        // SAFETY: every heap frame is a `wrap_promoted_frame` buffer,
        // whose back-pointer slot sits at `lfp + 8`.
        unsafe { *((self.0.as_ptr() as usize + 8) as *const Option<Value>) }
    }

    /// Mark the frame of an activation that is still running: one found
    /// on a control-frame chain.
    ///
    /// For a frame on the stack this is `mark`. A heap frame is marked
    /// through its wrapper, which keeps what outlives the activation
    /// (`mark_captured`), and its temporaries are marked here on top:
    /// the interpreter runs on the heap copy from the moment the frame
    /// is captured, so they hold the operands of the expression being
    /// evaluated.
    pub(crate) fn mark_running(&self, alloc: &mut alloc::Allocator<RValue>) {
        use alloc::GC;
        self.mark(alloc);
        if self.wrapper().is_some() {
            for r in self.meta().temp_regs() {
                if let Some(v) = self.register(r) {
                    v.mark(alloc);
                }
            }
        }
    }

    /// Walk the contents of a promoted frame for its wrapper's
    /// `mark_children` — the wrapper's page bitmap has already
    /// de-duplicated the visit.
    ///
    /// Only what a Proc, a block or a Binding made in the frame can read
    /// is walked: `self`, the parameters and the local variables, not
    /// the temporaries. Those belong to the activation; while it runs
    /// the walk of its control frame marks them (`mark_running`), and
    /// once it has returned nothing reads them again — but they still
    /// hold whatever the last expressions left there, such as the
    /// arguments of the call the capturing Proc was made for, which
    /// would live as long as the Proc does (#2696). CRuby's captured
    /// environment has no such slots at all.
    pub(crate) fn mark_captured(&self, alloc: &mut alloc::Allocator<RValue>) {
        self.mark_contents(alloc, self.meta().persistent_regs());
    }

    /// Mark the registers `regs` of this frame and the rest of its
    /// contents (block, svar slot, outer chain).
    fn mark_contents(&self, alloc: &mut alloc::Allocator<RValue>, regs: std::ops::Range<SlotId>) {
        use alloc::GC;
        for r in regs {
            if let Some(v) = self.register(r) {
                v.mark(alloc);
            }
        }
        if let Some(v) = self.block() {
            v.0.mark(alloc)
        };
        // Mark the LFP_SVAR slot if this frame owns one (LEP-style
        // frames lazily allocate a container `Value` here on first
        // `$~ = ...`; zero is the "unset" sentinel). Block-style
        // frames have zero or a `ScopeWord`, a Fixnum — they read/write
        // `$~` through their outer-chain LEP, which the recursive
        // `outer.mark` below reaches separately.
        if let Some(v) = self.svar_slot() {
            v.mark(alloc);
        }
        if let Some(outer) = self.outer() {
            outer.mark(alloc);
        }
    }
}

impl Lfp {
    ///
    /// Create LFP from a raw pointer.
    ///
    /// This function is extremely dangerous. Programmer must ensure that *ptr* is a valid pointer which points to a local frame.
    ///
    pub(crate) unsafe fn new(ptr: *mut u8) -> Self {
        Self(std::ptr::NonNull::new(ptr).unwrap())
    }

    ///
    /// The LFP of a promoted heap-frame buffer (`base`/`len` as recorded
    /// by `wrap_promoted_frame`: the top word is the wrapper
    /// back-pointer, LFP_OUTER sits below it).
    ///
    /// ### safety
    /// `base` must point at a live `len`-word promoted-frame buffer.
    ///
    pub(crate) unsafe fn from_heap_buffer(base: *mut u64, len: usize) -> Self {
        unsafe { Self::new((base as usize + (len - 1) * 8 - 8) as _) }
    }

    ///
    /// Get CFP.
    ///
    /// ### safety
    ///
    /// *self* must be on the stack. otherwise, panic.
    ///
    fn cfp(&self) -> Cfp {
        assert!(self.on_stack());
        unsafe { Cfp::new(self.as_ptr().add(16) as _) }
    }

    ///
    /// Get CFP without checking `on_stack`. Used in the invalidated
    /// stack path of `move_frame_to_heap`, where the LFP pointer is
    /// still a valid stack address (we're within the owner frame's
    /// stack extent) but the meta's on_stack bit has been flipped.
    ///
    /// ### safety
    ///
    /// *self* must point at a valid (possibly invalidated) stack
    /// frame with a well-formed CFP at `self + 16`.
    unsafe fn cfp_unchecked(&self) -> Cfp {
        unsafe { Cfp::new(self.as_ptr().add(16) as _) }
    }

    ///
    /// Get the *FuncId* of the current frame.
    ///
    pub fn func_id(&self) -> FuncId {
        self.meta().func_id()
    }

    ///
    /// Get outer LFP.
    ///
    pub fn outer(self) -> Option<Lfp> {
        unsafe { *(self.0.as_ptr() as *mut Option<Lfp>) }
    }

    ///
    /// Walk the outer chain up to the *Method Frame Pointer* —
    /// the nearest method-introducing frame.
    ///
    /// CRuby's `vm_svar` lives on the MFP, and every frame-local
    /// global (`$~`, `$_`, and the BACK_REF / NTH_REF family derived
    /// from `$~`) reads/writes through it. The walking rule:
    ///
    /// * **Block-style** frames (block literal `{ }` / `do … end`
    ///   and `Proc.new`) `share` their lexical parent's MFP — follow
    ///   `outer` upward.
    /// * **Lambdas** (`-> {}` / `lambda {}`) are method-style for
    ///   `return`/arity purposes, but for svar they behave like blocks:
    ///   a `$~`/`$1` set before the lambda was created is visible inside
    ///   it (CRuby shares the defining scope's svar). They close over a
    ///   lexical `outer`, so follow it upward too.
    /// * **Method-style** frames that own their MFP — stop here:
    ///   * `def`, class/module body, toplevel script: method-style with
    ///     no lexical `outer`.
    ///   * `define_method`-installed Proc bodies, tagged
    ///     `is_proc_method`: a true method boundary even though they
    ///     close over an `outer`.
    ///
    /// The chain is guaranteed to terminate (the toplevel script body
    /// is method-style with no outer), so this loop always returns a
    /// real Mfp.
    pub(crate) fn mfp(self) -> Lfp {
        let mut lfp = self;
        loop {
            let meta = lfp.meta();
            // `define_method` body: a method boundary that nonetheless
            // closes over an outer env — stop before walking past it.
            if meta.is_proc_method() {
                return lfp;
            }
            // `def` / class-body / toplevel: method-style frames that
            // never capture a lexical outer, so they own their svar.
            // A method-style frame *with* an outer is a lambda, which
            // shares its definer's svar — fall through and walk.
            if !meta.is_block_style() && lfp.outer().is_none() {
                return lfp;
            }
            match lfp.outer() {
                Some(outer) => lfp = outer,
                None => return lfp,
            }
        }
    }

    ///
    /// Read this frame's `LFP_SVAR` slot **without** walking the
    /// outer chain. Returns `None` when the slot still carries the
    /// zero sentinel.
    ///
    /// The slot has the `$~` / `$_` container, which only a LEP owns
    /// (block-style frames resolve `$~` through `Lfp::svar`), or the
    /// frame's [`ScopeWord`], a Fixnum, or both, the word as the
    /// container's third element. Use this raw accessor only for the GC
    /// mark walker and for the accessors below.
    fn svar_slot(self) -> Option<Value> {
        let raw = unsafe { *(self.sub(LFP_SVAR as _) as *const u64) };
        if raw == 0 {
            None
        } else {
            Some(Value::from_u64(raw))
        }
    }

    fn set_svar_slot(self, val: Value) {
        unsafe { *(self.sub(LFP_SVAR as _) as *mut u64) = val.id() }
    }

    /// Write the svar container `Value` directly into **this**
    /// frame's `LFP_SVAR` slot (no outer-chain walk). The caller
    /// (`Executor::current_lep`) has already resolved the LEP.
    pub(crate) fn set_svar_slot_value(self, val: Value) {
        if let Some(word) = self.scope_word() {
            val.as_array().push(word.as_value());
        }
        self.set_svar_slot(val);
    }

    /// The [`ScopeWord`] of this very frame, if it has one.
    pub(crate) fn scope_word(self) -> Option<ScopeWord> {
        let slot = self.svar_slot()?;
        let word = match slot.try_array_ty() {
            Some(container) => *container.get(SVAR_SCOPE)?,
            None => slot,
        };
        ScopeWord::from_value(word)
    }

    pub(crate) fn set_scope_word(self, word: ScopeWord) {
        let word = word.as_value();
        match self.svar_slot().and_then(|v| v.try_array_ty()) {
            Some(mut container) if container.len() > SVAR_SCOPE => container[SVAR_SCOPE] = word,
            Some(mut container) => container.push(word),
            None => self.set_svar_slot(word),
        }
    }

    /// The method entry this very frame was dispatched through, if it was
    /// recorded (`runtime::record_super_position`).
    pub(crate) fn super_entry(self) -> Option<Value> {
        let container = self.svar_slot()?.try_array_ty()?;
        container.get(SVAR_SUPER).copied().filter(|v| !v.is_nil())
    }

    pub(crate) fn set_super_entry(self, entry: Value) {
        self.set_svar_element(SVAR_SUPER, entry);
    }

    /// The name this very frame's method was called by, if it was recorded
    /// (`runtime::record_callee_name`): it is not the method's own then.
    pub(crate) fn callee_name(self) -> Option<IdentId> {
        let container = self.svar_slot()?.try_array_ty()?;
        container.get(SVAR_CALLEE)?.try_symbol()
    }

    pub(crate) fn set_callee_name(self, name: IdentId) {
        self.set_svar_element(SVAR_CALLEE, Value::symbol(name));
    }

    /// Set the element *index*, past the ones the container always has.
    fn set_svar_element(self, index: usize, val: Value) {
        let mut container = match self.svar_slot() {
            Some(slot) => match slot.try_array_ty() {
                Some(container) => container,
                None => Value::array_from_vec(vec![Value::nil(), Value::nil(), slot]).as_array(),
            },
            None => Value::array_from_vec(vec![Value::nil(); 3]).as_array(),
        };
        while container.len() <= index {
            container.push(Value::nil());
        }
        container[index] = val;
        self.set_svar_slot(container.into());
    }

    ///
    /// Read the **LEP's** `LFP_SVAR` slot — the `$~`/`$_` container
    /// (or `None` if no container has been allocated yet).
    ///
    /// Walks the outer chain to the LEP first; calling on a block
    /// frame transparently returns the enclosing method's slot.
    ///
    /// Note: this only follows the *lexical* `outer` chain, so it is
    /// correct when called on a Ruby (iseq) frame. Native builtin
    /// frames must first be skipped via the dynamic CFP chain — see
    /// `Executor::current_lep`, which is the canonical entry point.
    pub(crate) fn svar(self) -> Option<Value> {
        self.mfp().svar_slot().filter(|v| v.try_fixnum().is_none())
    }

    ///
    /// Get the outermost LFP and the depth.
    ///
    /// A frame tagged with `is_proc_method` (the `define_method`-installed
    /// proc body) is its own outermost — even though it has an `outer`
    /// pointer for closure variable access, semantically it's a method
    /// boundary. Stopping there lets `method_func_id` return the actual
    /// method's `FuncId` instead of the enclosing toplevel/class iseq's,
    /// so `super` inside `define_method { ... }` looks up the right name.
    pub(crate) fn outermost(&self) -> (Lfp, usize) {
        let mut lfp = *self;
        let mut depth = 0;
        if lfp.meta().is_proc_method() {
            return (lfp, depth);
        }
        while let Some(outer) = lfp.outer() {
            lfp = outer;
            depth += 1;
            if lfp.meta().is_proc_method() {
                break;
            }
        }
        (lfp, depth)
    }

    pub(crate) fn method_func_id(&self) -> FuncId {
        self.outermost().0.func_id()
    }

    ///
    /// The method (or `define_method` body) this frame is written in:
    /// the frame that owns the method's body, and its name. `None` when
    /// there is no method at all, where `__method__` and `__callee__` are
    /// `nil` and `super` is an error.
    ///
    pub(crate) fn enclosing_method(&self, store: &Store) -> Option<(Lfp, IdentId)> {
        let outer = self.outermost().0;
        let fid = outer.func_id();
        // A `define_method` body is a Proc-typed function (not
        // `FuncType::Method`) but runs in a frame tagged `proc_method` and
        // carries the installed method name, so accept those too.
        if !store[fid].is_method() && !outer.meta().is_proc_method() {
            return None;
        }
        // The main script's body carries the internal `/main` label (and,
        // running inside TOPLEVEL_BINDING, a proc_method-tagged frame) —
        // but the top level is not a method, as in CRuby.
        let name = store[fid].name().filter(|sym| *sym != IdentId::_MAIN)?;
        Some((outer, name))
    }

    ///
    /// Walk the outer chain to the frame whose block `yield` /
    /// `block_given?` refer to. Unlike [`Self::outermost`], this does
    /// NOT stop at a `define_method` proc-method boundary: a
    /// define_method body keeps block semantics for yield — it refers
    /// to the block of the method whose frame it captured, and the
    /// block passed at its own call site is ignored (CRuby).
    ///
    pub(crate) fn yield_home(&self) -> Lfp {
        let mut lfp = *self;
        while let Some(outer) = lfp.outer() {
            lfp = outer;
        }
        lfp
    }

    ///
    /// Set outer.
    ///
    pub(crate) fn set_outer(&mut self, outer: Option<Lfp>) {
        unsafe { *(self.0.as_ptr() as *mut Option<Lfp>) = outer }
    }

    fn sub(self, count: i64) -> *mut u8 {
        unsafe { self.as_ptr().sub(count as usize) }
    }

    pub fn on_stack(self) -> bool {
        self.meta().on_stack()
    }

    ///
    /// The heap copy of this stack frame, if `move_frame_to_heap` has
    /// promoted it since this pointer was taken: the stack slot is left
    /// as an invalidated tombstone whose control frame points at the
    /// copy.
    ///
    /// ### safety
    ///
    /// *self* must be a frame that has not returned yet.
    ///
    pub(crate) unsafe fn promoted(self) -> Option<Lfp> {
        if self.on_stack() && self.meta().invalidated() {
            // SAFETY: a live stack frame has its CFP at `self + 16`.
            Some(unsafe { self.cfp_unchecked().lfp() })
        } else {
            None
        }
    }

    fn frame_bytes(self) -> usize {
        LFP_SELF as usize + 8 * self.meta().reg_num() as usize
    }

    ///
    /// Returns an iterator over the arguments of a natve function.
    ///
    /// The iterator yields all values from start to end.
    ///
    /// ### safety
    ///
    /// *self* must be native function. otherwise, panic.
    ///
    fn iter_inner(&self) -> impl DoubleEndedIterator<Item = &Value> {
        let len = self.arg_len();
        unsafe {
            let data = if len == 0 {
                self.0.as_ptr().sub(LFP_ARG0 as usize)
            } else {
                self.0.as_ptr().sub(LFP_ARG0 as usize + len * 8 - 8)
            };
            std::slice::from_raw_parts(data as *const Value, len).iter()
        }
    }

    ///
    /// Move the frame to heap.
    ///
    /// If the frame is already on the heap, do nothing.
    ///
    /// ### args
    /// - *lfp*: the address of the frame to move.
    ///
    /// ### return
    /// - the frame moved to the heap.
    ///
    pub fn move_frame_to_heap(mut self) -> Self {
        if !self.on_stack() {
            return self;
        }
        // Already copied to heap: a caller is holding a stale stack
        // pointer (e.g. `Kernel#loop` cached ProcData.outer before
        // another capture promoted this frame). Forward to the heap
        // copy via `cfp.lfp()`, which was redirected at promotion.
        if self.meta().invalidated() {
            return unsafe { self.cfp_unchecked().lfp() };
        }
        unsafe {
            let mut cfp = self.cfp();
            let len = self.frame_bytes();
            // `frame_bytes` is always a multiple of 8 (LFP_SELF plus
            // 8*reg_num), so copy the frame as a `Box<[u64]>` — uniform
            // with `heap_frame`/`dummy_*` so the GC can reclaim every
            // promoted buffer through its `ObjTy::FRAME` wrapper.
            let n = len / 8;
            let src =
                std::slice::from_raw_parts((self.0.as_ptr() as usize + 8 - len) as *const u64, n);
            let mut v = Vec::with_capacity(n + 1);
            v.extend_from_slice(src);
            let mut heap_lfp = wrap_promoted_frame(v);
            heap_lfp.meta_mut().set_on_heap();
            cfp.set_lfp(heap_lfp);
            // Mark the stack slot as a tombstone so any future reader
            // (this function's recursive step, ProcData.outer lookups
            // at block invocation, etc.) forwards to the heap copy
            // instead of re-copying.
            self.meta_mut().set_invalidated();
            if let Some(outer_lfp) = heap_lfp.outer() {
                let outer = outer_lfp.move_frame_to_heap();
                heap_lfp.set_outer(Some(outer));
            }
            assert!(!heap_lfp.on_stack());
            heap_lfp
        }
    }

    pub fn heap_frame(self_val: Value, mut meta: Meta) -> Self {
        let local_len = meta.reg_num() as usize - 1;
        meta.set_on_heap();
        // + the 5 header words below + the wrapper back-pointer slot.
        let mut v = Vec::with_capacity(local_len + 6);
        v.resize(local_len, Value::nil().id());
        // The heap-allocated frame must mirror the stack layout
        // exactly: lfp_addr (= base + len - 8) points at LFP_OUTER,
        // and each LFP_xxx offset reads memory at lfp_addr - LFP_xxx.
        // Push slots in **ascending memory order**, finishing with
        // LFP_OUTER at the highest index = lfp_addr.
        // Order: locals[0..N], self (LFP_SELF), block (LFP_BLOCK),
        // svar (LFP_SVAR), meta (LFP_META), outer (LFP_OUTER).
        v.push(self_val.id()); // -> LFP_SELF
        v.push(0); //               -> LFP_BLOCK
        v.push(0); //               -> LFP_SVAR (unused; zero sentinel)
        v.push(meta.get()); //      -> LFP_META
        v.push(0); //               -> LFP_OUTER (no outer)
        let heap_lfp = wrap_promoted_frame(v);
        assert!(!heap_lfp.on_stack());
        heap_lfp
    }

    pub fn dummy_heap_frame_with_self(self_val: Value) -> Self {
        // Same slot order as `heap_frame` (locals.., self, block,
        // svar, meta, outer) with zero locals. Over-allocated with
        // padding so the LFP layout stays self-consistent with the
        // header size (LFP_SELF).
        let mut v: Vec<u64> = Vec::with_capacity(8);
        v.extend_from_slice(&[
            0,             // padding (matches the historical extra slot)
            0,             // padding
            self_val.id(), // LFP_SELF
            0,             // LFP_BLOCK
            0,             // LFP_SVAR
            0,             // LFP_META — set via `set_reg_num` below
            0,             // LFP_OUTER
        ]);
        let mut heap_lfp = wrap_promoted_frame(v);
        heap_lfp.meta_mut().set_on_heap();
        heap_lfp.meta_mut().set_reg_num(1);
        assert!(!heap_lfp.on_stack());
        heap_lfp
    }

    ///
    /// Get Meta.
    ///
    pub(crate) fn meta(&self) -> &Meta {
        unsafe { &*(self.sub(LFP_META as _) as *const Meta) }
    }

    fn meta_mut(&mut self) -> &mut Meta {
        unsafe { &mut *(self.sub(LFP_META as _) as *mut Meta) }
    }

    /// Note on this method frame that CRuby has made a Proc of the block
    /// it holds: a block written in it was given to a function that
    /// makes a Proc of its block in CRuby (`rb_block_proc`), which moves
    /// the frame to the heap there (`vm_make_env_each`), and which
    /// monoruby's version does without (`Enumerator::Chain#each`). A
    /// method that hands the block on with `&b` passes a Proc in CRuby
    /// from then on (`kernel::yields_pair_as_values`).
    pub(crate) fn set_block_made_proc(&mut self) {
        self.meta_mut().set_block_made_proc();
    }

    /// Give the frame of a method whose body has just been compiled
    /// (`runtime::lazy_compile_entry`) the body's register count.
    pub(crate) fn set_reg_num(&mut self, reg_num: u16) {
        self.meta_mut().set_reg_num(reg_num);
    }

    ///
    /// Turn this frame into the frame of another function: for a native
    /// method that runs a second native method of the same shape (same
    /// receiver, same arguments) in its own frame instead of pushing one.
    /// Until the caller puts its own `Meta` back the frame is the second
    /// method's — in a backtrace, and for a native that looks itself up
    /// through the frame.
    ///
    pub(crate) fn become_frame_of(&mut self, meta: Meta) {
        *self.meta_mut() = meta;
    }

    ///
    /// Get block.
    ///
    pub fn block(&self) -> Option<BlockHandler> {
        let block: Option<BlockHandler> = unsafe { *(self.sub(LFP_BLOCK as _) as *const _) };
        if let Some(BlockHandler(v)) = block
            && v.is_nil()
        {
            return None;
        }
        block
    }

    ///
    /// Set block.
    ///
    pub fn set_block(&self, bh: Option<BlockHandler>) {
        unsafe { *(self.sub(LFP_BLOCK as _) as *mut _) = bh }
    }

    pub fn register_ptr(&self, index: SlotId) -> *mut Option<Value> {
        self.sub(LFP_SELF as i64 + 8 * index.0 as i64) as _
    }

    ///
    /// Get a value of a register slot *index*.
    ///
    pub fn register(&self, index: SlotId) -> Option<Value> {
        unsafe { std::ptr::read(self.register_ptr(index)) }
    }

    pub fn locals(&self, len: usize) -> Vec<Value> {
        let mut v = vec![];
        for i in SlotId(1)..SlotId(1) + len {
            if let Some(val) = self.register(i) {
                v.push(val);
            }
        }
        v
    }

    ///
    /// Set a value to a register *index*.
    ///
    pub(crate) unsafe fn set_register(&mut self, index: SlotId, val: Option<Value>) {
        unsafe { std::ptr::write(self.register_ptr(index), val) };
    }

    pub(crate) unsafe fn args_to_vec(&self, args: SlotId, args_len: usize) -> Vec<Value> {
        let p = self.register_ptr(args) as *const Value;
        let p = if args_len == 0 {
            p
        } else {
            unsafe { p.sub(args_len - 1) }
        };
        let mut v = unsafe { std::slice::from_raw_parts(p, args_len).to_vec() };
        v.reverse();
        v
    }
}

// APIs for native methods.
impl Lfp {
    ///
    /// Get the length of arguments for a native function.
    ///
    /// ### safety
    ///
    /// *self* must be native function. otherwise, panic.
    ///
    pub fn arg_len(&self) -> usize {
        assert!(self.meta().is_native());
        self.meta().reg_num() as usize - 1
    }

    ///
    /// Get *self*.
    ///
    pub fn self_val(&self) -> Value {
        unsafe { *(self.sub(LFP_SELF as _) as *const _) }
    }

    ///
    /// Get the given block.
    ///
    /// If none, return Err.
    ///
    pub fn expect_block(&self) -> Result<BlockHandler> {
        if let Some(block) = self.block() {
            Ok(block)
        } else {
            Err(MonorubyErr::need_block())
        }
    }

    ///
    /// Ensure a block was not given.
    ///
    /// If given, return Err.
    ///
    pub fn expect_no_block(&self) -> Result<()> {
        if self.block().is_none() {
            Ok(())
        } else {
            Err(MonorubyErr::runtimeerr(
                "Currently, calling with block is not supported.",
            ))
        }
    }

    pub fn to_vec(&self) -> Vec<Value> {
        self.iter().collect()
    }

    pub fn iter(&self) -> impl DoubleEndedIterator<Item = Value> + '_ {
        self.iter_inner().rev().cloned()
    }

    pub fn rev(&self) -> impl Iterator<Item = Value> + '_ {
        self.iter_inner().cloned()
    }

    /*pub fn slice(&self, start_pos: usize, len: usize) -> impl DoubleEndedIterator<Item = Value> {
        unsafe {
            let ptr = self.register_ptr(start_pos + len);
            std::slice::from_raw_parts(ptr, len)
                .iter()
                .rev()
                .map(|v| v.unwrap())
        }
    }*/

    pub fn arg(&self, i: usize) -> Value {
        self.try_arg(i).unwrap()
    }

    pub fn try_arg(&self, i: usize) -> Option<Value> {
        let v = unsafe { *((self.0.as_ptr().sub(LFP_ARG0 as usize + i * 8)) as *const u64) };
        if v == 0 {
            None
        } else {
            Some(Value::from_u64(v))
        }
    }

    pub fn args_count(&self, max: usize) -> usize {
        for i in 0..max {
            if self.try_arg(i).is_none() {
                return i;
            }
        }
        max
    }

    /// The positional arguments of a variadic native
    /// (`BuiltinDef::variadic`): the leading ones sit in the
    /// `VARIADIC_CAP` fixed slots (`None` past the last one passed), and
    /// only when more were passed does slot `VARIADIC_CAP` hold an Array
    /// with the overflow — so a call within the cap allocates nothing.
    /// The values are copied out (an inline `SmallVec` up to the cap);
    /// they stay rooted by this frame for the call.
    pub fn variadic_args(&self) -> smallvec::SmallVec<[Value; VARIADIC_CAP]> {
        let mut args = smallvec::SmallVec::new();
        for i in 0..VARIADIC_CAP {
            match self.try_arg(i) {
                Some(v) => args.push(v),
                None => return args,
            }
        }
        if let Some(rest) = self.try_arg(VARIADIC_CAP) {
            args.extend(rest.as_array().iter().cloned());
        }
        args
    }

    /// The `**kwrest` slot of a variadic native declared with keyword
    /// rest: the slot after the overflow slot.
    pub fn variadic_kw(&self) -> Option<Value> {
        self.try_arg(VARIADIC_CAP + 1)
    }
}

/// Fixed argument slots of a variadic native (`Lfp::variadic_args`).
pub const VARIADIC_CAP: usize = 8;

#[cfg(test)]
mod tests {
    use crate::tests::*;

    #[test]
    fn heap_frame_reclaim_correctness() {
        // Exercise the promote → register → mark → sweep → free path.
        // `run_test_once` keeps it cheap under the instrumented CI
        // (llvm-cov + gc-stress + nextest); gc-stress GCs on every
        // allocation regardless of run count, so even small loops
        // promote and reclaim many frames. Result must be
        // byte-identical to CRuby (reclamation never frees a
        // still-reachable frame).
        run_test_once(
            r#"
            def mk(n) = ->{ n += 1 }
            fs = (1..150).map { |i| mk(i) }
            fs.map { |f| f.call + f.call }.sum
            "#,
        );
        run_test_once(
            r#"
            r = []
            60.times do |i|
              x = i
              b = binding
              b.local_variable_set(:y, i * 2)
              r << b.eval("x + y")
            end
            r.sum
            "#,
        );
        run_test_once(
            r#"
            def outer(n) = ->{ ->{ n } }
            (1..80).map { |i| outer(i).call.call }.sum
            "#,
        );
    }
}
