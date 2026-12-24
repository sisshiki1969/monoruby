use super::*;

#[monoruby_object]
pub struct Enumerator(Value);

/// How an Enumerator answers `#size`.
#[derive(Debug, Clone, Copy)]
pub(crate) enum EnumSize {
    /// No size was given: nil.
    Unknown,
    /// What `to_enum { }`, `Enumerator.new(size)` or a builtin written in
    /// Rust gave: called when it answers `call`, the size itself when it
    /// does not.
    Given(Value),
    /// The size itself, never called (`Kernel#__sized_enum` with a value).
    Fixed(Value),
    /// A method of the receiver, called without arguments when the size
    /// is asked for (`Kernel#__sized_enum` with a Symbol). This is how the
    /// iterators written in Ruby say `to_enum(:each) { size }` without a
    /// block: no Proc, and their frame stays on the stack.
    Method(IdentId),
    /// The same, called with the Enumerator's arguments
    /// (`Kernel#__sized_enum_by_args`), as CRuby's size functions are.
    MethodWithArgs(IdentId),
}

impl From<Option<Value>> for EnumSize {
    fn from(size: Option<Value>) -> Self {
        match size {
            Some(v) => EnumSize::Given(v),
            None => EnumSize::Unknown,
        }
    }
}

#[derive(Debug)]
pub struct EnumeratorInner {
    pub obj: Value,
    pub method: IdentId,
    internal: Option<Fiber>,
    /// Whether `#initialize` (or a builtin that makes an Enumerator) has
    /// filled this in.
    ///
    /// `Enumerator.allocate` (and `Enumerator::Lazy.allocate`) hand back
    /// an ENUMERATOR-typed RValue with `false` here, matching CRuby's
    /// uninitialized enumerator: the object exists and carries the right
    /// class, but every method that would iterate raises
    /// `ArgumentError: uninitialized enumerator` until `#initialize`
    /// fills it in. Allocating with the payload already in place (rather
    /// than converting a plain OBJECT in `#initialize`) keeps the ivar
    /// layout stable — an OBJECT keeps its first `OBJECT_INLINE_IVAR`
    /// ivars inside the union, so a late type change would strand them.
    initialized: bool,
    /// The pc the making builtin was handed, which the Proc driving
    /// external iteration (`#next`, `#peek`) is made with. That Proc and
    /// the heap frame it closes over are only made when external
    /// iteration starts ([`Enumerator::rewind`]): an Enumerator that is
    /// only ever iterated with a block, which is most of them, never
    /// needs them.
    ///
    /// Written when `initialized` is set. Not an `Option<BytecodePtr>`: a
    /// native reached through `send` is handed a null pc, which the
    /// niche would read back as `None` (`"a b".send(:each_line, " ")`).
    yielder_pc: std::mem::MaybeUninit<BytecodePtr>,
    pub args: Vec<Value>,
    /// Keyword arguments captured at enumerator-creation time, replayed
    /// when the enumerator re-invokes `method` (e.g. `chomp:` for
    /// `String#each_line`). `None` when the source method took no
    /// keywords. See issue #742.
    pub kw_args: Option<Hashmap>,
    buffer: Option<Array>,
    /// Value parked by `#feed`, delivered as the return value of the
    /// producer's *pending* `yield` on the next `#next` / `#peek`.
    /// `Some` until the producer actually resumes past that yield, which
    /// is why a second `#feed` before then is a TypeError.
    feed: Option<Value>,
    /// Set when the producer ran to completion, holding its return value
    /// (surfaced by `StopIteration#result`). Sticky: every later `#next`
    /// re-raises StopIteration until `#rewind`, which is CRuby's
    /// `e->stop_exc`. A producer that died from an *exception* leaves it
    /// unset, so the next `#next` restarts the iteration instead.
    stop_result: Option<Value>,
    /// The producer died by an exception, and nothing has restarted it
    /// yet. CRuby keeps the dead fiber in that case (only a producer that
    /// *finished* lets go of it), so the enumerator is still not
    /// copyable (#1624); the next `#next` restarts the iteration either
    /// way.
    producer_raised: bool,
    /// The size associated with the Enumerator, resolved when `#size` is
    /// called.
    size: EnumSize,
}

// An Enumerator is made per block-less iterator call, and its payload is
// a `malloc` of its own. One word more than this (112 bytes) cost 110
// instructions per Enumerator in the allocator (#2649), so a field added
// here should come with a look at that.
#[cfg(target_pointer_width = "64")]
const _: () = assert!(std::mem::size_of::<EnumeratorInner>() <= 104);

impl alloc::GC<RValue> for EnumeratorInner {
    fn mark(&self, alloc: &mut alloc::Allocator<RValue>) {
        self.obj.mark(alloc);
        if let Some(internal) = self.internal {
            internal.mark(alloc);
        }
        self.args.iter().for_each(|v| v.mark(alloc));
        if let Some(kw) = self.kw_args {
            kw.mark(alloc);
        }
        if let Some(buf) = self.buffer {
            buf.mark(alloc)
        }
        if let Some(feed) = self.feed {
            feed.mark(alloc);
        }
        if let Some(result) = self.stop_result {
            result.mark(alloc);
        }
        if let EnumSize::Given(size) | EnumSize::Fixed(size) = self.size {
            size.mark(alloc);
        }
    }
}

impl EnumeratorInner {
    pub(crate) fn new(
        obj: Value,
        method: IdentId,
        pc: BytecodePtr,
        args: Vec<Value>,
        kw_args: Option<Hashmap>,
        size: EnumSize,
    ) -> Self {
        Self {
            obj,
            method,
            internal: None,
            initialized: true,
            yielder_pc: std::mem::MaybeUninit::new(pc),
            args,
            kw_args,
            buffer: None,
            feed: None,
            stop_result: None,
            producer_raised: false,
            size,
        }
    }

    /// The state `Enumerator.allocate` leaves behind: an ENUMERATOR-typed
    /// payload that has not been given a source yet. See
    /// [`Self::initialized`].
    pub(crate) fn new_uninit() -> Self {
        Self {
            obj: Value::nil(),
            method: IdentId::EACH,
            internal: None,
            initialized: false,
            yielder_pc: std::mem::MaybeUninit::uninit(),
            args: vec![],
            kw_args: None,
            buffer: None,
            feed: None,
            stop_result: None,
            producer_raised: false,
            size: EnumSize::Unknown,
        }
    }

    pub(crate) fn is_initialized(&self) -> bool {
        self.initialized
    }

    /// Whether external iteration is part way through: a producer that
    /// has been resumed and has not finished. CRuby cannot copy the
    /// fiber behind it, so such an enumerator is not copyable (`can't
    /// copy execution context`); one that has not started, was rewound,
    /// or ran to its end is (#1624).
    pub(crate) fn has_execution_context(&self) -> bool {
        self.producer_raised
            || self
                .internal
                .is_some_and(|f| f.state() == FiberState::Suspended)
    }

    /// `Enumerator#initialize_copy`: take `other`'s source — receiver,
    /// method, arguments, size — and none of its iteration state, so the
    /// copy starts from the beginning (#1624).
    pub(crate) fn copy_from(&mut self, other: &EnumeratorInner) {
        self.obj = other.obj;
        self.method = other.method;
        self.initialized = other.initialized;
        self.yielder_pc = other.yielder_pc;
        self.args = other.args.clone();
        self.kw_args = other.kw_args;
        self.size = other.size;
        self.internal = None;
        self.buffer = None;
        self.feed = None;
        self.stop_result = None;
        self.producer_raised = false;
    }

    /// `Enumerator#initialize`: fill in (or replace) the source. Any
    /// external-iteration state from a previous initialization is
    /// dropped, so re-initializing rewinds.
    pub(crate) fn initialize(
        &mut self,
        obj: Value,
        method: IdentId,
        pc: BytecodePtr,
        args: Vec<Value>,
        kw_args: Option<Hashmap>,
        size: EnumSize,
    ) {
        self.obj = obj;
        self.method = method;
        self.internal = None;
        self.initialized = true;
        self.yielder_pc = std::mem::MaybeUninit::new(pc);
        self.args = args;
        self.kw_args = kw_args;
        self.buffer = None;
        self.feed = None;
        self.stop_result = None;
        self.producer_raised = false;
        self.size = size;
    }

    /// The stored size, before it is resolved.
    pub(crate) fn size(&self) -> EnumSize {
        self.size
    }
}

impl Enumerator {
    pub(crate) fn new(val: Value) -> Self {
        assert_eq!(val.ty(), Some(ObjTy::ENUMERATOR));
        Self(val)
    }

    pub(crate) fn try_new(val: Value) -> Option<Self> {
        if val.ty() == Some(ObjTy::ENUMERATOR) {
            Some(Self(val))
        } else {
            None
        }
    }

    /// The receiver as an *initialized* Enumerator, or the error CRuby
    /// raises for `Enumerator.allocate.each` and friends.
    pub(crate) fn expect_initialized(val: Value) -> Result<Self> {
        match Self::try_new(val) {
            Some(e) if e.is_initialized() => Ok(e),
            Some(_) => Err(MonorubyErr::argumenterr("uninitialized enumerator")),
            None => Err(MonorubyErr::typeerr("not an Enumerator")),
        }
    }

    /// Restart external iteration. Only reachable once `#initialize`
    /// has run — every builtin entry point rejects an uninitialized
    /// enumerator first (`Enumerator::expect_initialized`).
    pub fn rewind(&mut self) {
        assert!(self.initialized, "uninitialized enumerator");
        // SAFETY: `initialized` is set only together with `yielder_pc`
        // (`EnumeratorInner::new` / `initialize` / `copy_from`).
        let pc = unsafe { self.yielder_pc.assume_init() };
        // The producer: `enum_yielder` run on a fiber, with the
        // Enumerator as `self` (`Fiber::enum_yield_values`). Nothing
        // else reads the Proc, so each restart makes its own.
        let outer_lfp = Lfp::dummy_heap_frame_with_self(self.obj);
        let proc = Proc::from_outer(outer_lfp, ENUM_YIELDER_FUNCID, pc);
        self.internal = Some(Fiber::from(proc));
        self.buffer = None;
        self.stop_result = None;
        self.producer_raised = false;
    }

    /// `Enumerator#rewind`: as [`Self::rewind`], but also drops a parked
    /// `#feed` value. Kept separate because `rewind` is *also* the lazy
    /// "start the producer" path, which must leave a value fed before
    /// the first `#next` in place.
    pub fn rewind_external(&mut self) {
        self.rewind();
        self.feed = None;
    }

    /// `Enumerator#feed`: park a value for the producer's pending yield.
    pub(crate) fn set_feed(&mut self, val: Value) -> Result<()> {
        if self.feed.is_some() {
            return Err(MonorubyErr::typeerr("feed value already set"));
        }
        self.feed = Some(val);
        Ok(())
    }
}

impl Enumerator {
    ///
    /// Peek next yield value from the enumerator.
    ///
    pub fn peek(&mut self, vm: &mut Executor, globals: &mut Globals) -> Result<Value> {
        if let Some(ary) = self.buffer {
            Ok(ary.peel())
        } else {
            let ary = self.yield_next_values(vm, globals)?;
            self.buffer = Some(ary);
            Ok(ary.peel())
        }
    }

    ///
    /// Peek the next yield's values as an Array, without advancing the
    /// position. Multi-arg yields stay as arrays; a single-value yield
    /// becomes `[value]` (do NOT peel — that's what distinguishes
    /// `peek_values` from `peek`).
    ///
    pub fn peek_values(&mut self, vm: &mut Executor, globals: &mut Globals) -> Result<Array> {
        if let Some(ary) = self.buffer {
            Ok(ary)
        } else {
            let ary = self.yield_next_values(vm, globals)?;
            self.buffer = Some(ary);
            Ok(ary)
        }
    }

    ///
    /// Get next yield value from the enumerator.
    ///
    pub fn next(&mut self, vm: &mut Executor, globals: &mut Globals) -> Result<Value> {
        let v = self.next_values(vm, globals)?.peel();
        Ok(v)
    }

    ///
    /// Get next yield value from the enumerator.
    ///
    pub fn next_values(&mut self, vm: &mut Executor, globals: &mut Globals) -> Result<Array> {
        if let Some(ary) = std::mem::take(&mut self.buffer) {
            Ok(ary)
        } else {
            self.yield_next_values(vm, globals)
        }
    }

    ///
    /// Yield next value from the enumerator.
    ///
    /// If the enumerator has been exhausted, return StopIteration error.
    ///
    fn yield_next_values(&mut self, vm: &mut Executor, globals: &mut Globals) -> Result<Array> {
        // A producer that already finished keeps reporting StopIteration
        // (with its return value) until an explicit `#rewind`.
        if let Some(result) = self.stop_result {
            return Err(MonorubyErr::stopiterationerr_with_result(
                "iteration reached an end".to_string(),
                result,
            ));
        }
        if self.internal.is_none() {
            self.rewind();
        }
        let mut internal = self.internal.unwrap();
        // A fed value is the return value of the producer's *pending*
        // yield, so it is only handed over when the fiber is suspended at
        // one. A not-yet-started fiber ignores its start argument, and
        // CRuby likewise leaves `feedvalue` in place until the producer
        // resumes past a yield — which is what makes `feed; next; feed`
        // a TypeError.
        let feed = if internal.state() == FiberState::Suspended {
            self.feed.take().unwrap_or_default()
        } else {
            Value::nil()
        };
        let v = match internal.enum_yield_values(vm, globals, *self, feed) {
            Ok(v) => v,
            Err(err) => {
                // The producer blew up, leaving its fiber dead. CRuby
                // drops the fiber here so a later `#next` restarts the
                // iteration from the beginning rather than reporting
                // StopIteration forever.
                self.internal = None;
                self.buffer = None;
                self.producer_raised = true;
                return Err(err);
            }
        };
        if internal.is_terminated() {
            // `v` is the iterated method's own return value here —
            // surfaced by `StopIteration#result`.
            self.stop_result = Some(v);
            return Err(MonorubyErr::stopiterationerr_with_result(
                "iteration reached an end".to_string(),
                v,
            ));
        }
        Ok(v.as_array())
    }
}

#[monoruby_object]
pub struct Generator(Value);

impl Generator {
    pub(crate) fn new(val: Value) -> Self {
        assert_eq!(val.ty(), Some(ObjTy::GENERATOR));
        Self(val)
    }

    /// The generator body (the block `Enumerator.new` was given).
    pub(crate) fn body(&self) -> Proc {
        self.proc
    }
}

#[derive(Debug)]
pub struct GeneratorInner {
    internal: Fiber,
    proc: Proc,
    yielder: Value,
}

impl alloc::GC<RValue> for GeneratorInner {
    fn mark(&self, alloc: &mut alloc::Allocator<RValue>) {
        self.internal.mark(alloc);
        self.proc.mark(alloc);
        self.yielder.mark(alloc);
    }
}

impl GeneratorInner {
    pub fn new(proc: Proc) -> Self {
        let internal = Fiber::from(proc);
        Self {
            internal,
            proc,
            yielder: Value::yielder_object(),
        }
    }

    pub fn create_internal(&self) -> Fiber {
        Fiber::from(self.proc)
    }

    /// A copy: the same body, with a fiber of its own that has not run
    /// (CRuby's `generator_init_copy` copies only the proc).
    pub(crate) fn dup(&self) -> Self {
        Self::new(self.proc)
    }

    pub fn yielder(&self) -> Value {
        self.yielder
    }

    pub fn rewind(&mut self) {
        self.internal = self.create_internal();
    }
}

impl EnumeratorInner {
    pub(super) fn memsize(&self) -> usize {
        std::mem::size_of::<Self>() + self.args.capacity() * std::mem::size_of::<Value>()
    }
}
