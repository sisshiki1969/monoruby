use super::*;

pub(crate) const FUNCDATA_CODEPTR: u64 = std::mem::offset_of!(FuncData, codeptr) as _;
pub(crate) const FUNCDATA_META: u64 = std::mem::offset_of!(FuncData, meta) as _;
//pub(crate) const FUNCDATA_REGNUM: u64 = FUNCDATA_META + META_REGNUM;
pub(crate) const FUNCDATA_PC: u64 = std::mem::offset_of!(FuncData, pc) as _;
pub(crate) const FUNCDATA_OFS: u64 = std::mem::offset_of!(FuncData, ofs) as _;
pub(crate) const FUNCDATA_MIN: u64 = std::mem::offset_of!(FuncData, min) as _;
pub(crate) const FUNCDATA_MAX: u64 = std::mem::offset_of!(FuncData, max) as _;
pub(crate) const FUNCDATA_INL_MIN: u64 = std::mem::offset_of!(FuncData, inl_min) as _;
pub(crate) const FUNCDATA_INL_FILL: u64 = std::mem::offset_of!(FuncData, inl_fill) as _;

pub(crate) const META_FUNCID: u64 = std::mem::offset_of!(Meta, func_id) as _;
pub(crate) const META_REGNUM: u64 = std::mem::offset_of!(Meta, reg_num) as _;
pub(crate) const META_KIND: u64 = std::mem::offset_of!(Meta, kind) as _;

///
/// ID of function.
///
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
#[repr(transparent)]
pub struct FuncId(std::num::NonZeroU32);

impl From<FuncId> for u32 {
    fn from(id: FuncId) -> u32 {
        id.0.get()
    }
}

impl FuncId {
    pub const fn new(id: u32) -> Self {
        Self(std::num::NonZeroU32::new(id).unwrap())
    }

    pub fn get(&self) -> u32 {
        self.0.get()
    }

    pub fn lexical_class(self, store: &Store) -> ClassId {
        if let Some(iseq) = store[self].is_iseq() {
            store[iseq]
                .lexical_context
                .last()
                .cloned()
                .unwrap_or(OBJECT_CLASS)
        } else {
            store[self]
                .owner_class()
                .get(0)
                .cloned()
                .unwrap_or(OBJECT_CLASS)
        }
    }
}

#[derive(Debug, Clone, PartialEq, Default)]
#[repr(C)]
pub(crate) struct FuncData {
    /// address of function.
    codeptr: Option<monoasm::CodePtr>,
    /// metadata of this function.
    meta: Meta,
    /// the address of program counter
    pc: Option<BytecodePtrBase>,
    ofs: u16,
    min: u16,
    max: u16,
    /// The fewest positional arguments the interpreter binds in line
    /// for a call site that passes positional arguments only
    /// (`vm_call`): the required count of a method or native function
    /// that has no rest, post, required-keyword or `**` parameter,
    /// `u16::MAX` (no count reaches it) for every other function. The
    /// most is `max`.
    inl_min: u16,
    /// For such a function, the last parameter slot the in-line binding
    /// leaves unset (`None`): the optional positionals not passed and
    /// every keyword.
    inl_fill: u16,
}

impl FuncData {
    pub fn pc(&self) -> Option<BytecodePtrBase> {
        self.pc
    }

    pub(super) fn set_pc(&mut self, pc: BytecodePtrBase) {
        self.pc = Some(pc);
    }

    pub fn set_reg_num(&mut self, reg_num: u16) {
        self.meta.set_reg_num(reg_num);
        self.set_offset(reg_num);
    }

    fn set_local_num(&mut self, local_num: usize) {
        self.meta.set_local_num(local_num);
    }

    fn set_offset(&mut self, reg_num: u16) {
        self.ofs =
            ((reg_num as usize * 8 + (RSP_LOCAL_FRAME + LFP_SELF) as usize + 31) / 16) as u16;
    }

    pub(in crate::globals) fn set_codeptr(&mut self, codeptr: monoasm::CodePtr) {
        self.codeptr = Some(codeptr);
    }

    /*pub fn stack_offset(&self) -> u16 {
        self.ofs
    }*/

    pub fn meta(&self) -> Meta {
        self.meta
    }

    pub fn codeptr(&self) -> Option<monoasm::CodePtr> {
        self.codeptr
    }
}

///
/// Metadata.
///
/// ~~~text
///   7   6   5   4    3   2    1    0
/// +-------+-------+---------+----+----+
/// |    FuncId     | reg_num |temp|kind|
/// +-------+-------+---------+----+----+
/// ~~~
///
#[derive(Clone, Copy, PartialEq, Eq)]
#[repr(C)]
pub struct Meta {
    func_id: FuncId,
    reg_num: u16,
    /// The first temporary register of a Ruby frame: the registers below
    /// it are `self`, the parameters and the local variables, the ones
    /// from it up to `reg_num` are the expression temporaries. `0` when
    /// not known (a native function, a body with more locals than the
    /// byte can say): every register then counts as a local. Read by the
    /// collector alone, see `Lfp::mark_captured`.
    temp_start: u8,
    /// bit 7:  0:on_stack 1:on_heap
    /// bit 6:  1:svar-transparent frame (a core builtin written in
    ///         Ruby; it stands in for a CRuby C function, which owns
    ///         no `$~` / `$_` scope — see `Executor::current_mfp`)
    /// bit 5:  1:proc-method frame (ISeq body wrapped as a method via
    ///         `Module#define_method`; a set `MethodReturn` must be
    ///         absorbed at this frame so `return` has lambda-like
    ///         method-return semantics)
    /// bit 4:  1:simple (no optional, no rest, no keyword, no block)
    /// bit 3:  1:invalidated (stack LFP whose content has been copied
    ///         to heap via `move_frame_to_heap`; subsequent readers
    ///         must forward to the heap copy via `cfp.lfp()`)
    /// bit 2:  0:method_style arg 1:block_style arg
    /// bit 1:  0:Ruby 1:native
    /// bit 0:  1:CRuby has made a Proc of the block this frame holds,
    ///         where monoruby has not (`Lfp::set_block_made_proc`)
    kind: u8,
}

impl std::default::Default for Meta {
    fn default() -> Self {
        Self {
            func_id: FuncId::new(1),
            reg_num: 0,
            temp_start: 0,
            kind: 0,
        }
    }
}

impl std::fmt::Debug for Meta {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "{:?} {}{}{} reg_num:{}",
            self.func_id(),
            if self.is_native() { "NATIVE " } else { "" },
            if self.is_simple() { "SIMPLE " } else { "" },
            if self.on_stack() { "stack" } else { "heap" },
            self.reg_num()
        )
    }
}

impl Meta {
    pub fn new(
        func_id: FuncId,
        reg_num: u16,
        is_simple: bool,
        is_native: bool,
        is_block_style: bool,
    ) -> Self {
        Self {
            func_id,
            reg_num,
            temp_start: 0,
            kind: (is_simple as u8) << 4 | (is_block_style as u8) << 2 | (is_native as u8) << 1,
        }
    }

    pub fn get(&self) -> u64 {
        unsafe { std::mem::transmute(*self) }
    }

    /// u64 bit mask for the `is_proc_method` flag (bit 5 of the `kind`
    /// byte). Used by the `define_method` wrapper to tag the proc body's
    /// `LFP_META` so that `handle_error` can recognize the frame.
    pub(crate) const PROC_METHOD_MASK: u64 = 1 << 61;

    fn vm_method(func_id: FuncId, reg_num: u16, is_block_style: bool, is_simple: bool) -> Self {
        Self::new(func_id, reg_num, is_simple, false, is_block_style)
    }

    fn vm_classdef(func_id: FuncId, reg_num: u16) -> Self {
        Self::new(func_id, reg_num, true, false, false)
    }

    fn proc(func_id: FuncId, reg_num: u16, is_simple: bool, is_block_style: bool) -> Self {
        Self::new(func_id, reg_num, is_simple, false, is_block_style)
    }

    fn native(func_id: FuncId, reg_num: usize, is_simple: bool) -> Self {
        Self::new(func_id, reg_num as u16, is_simple, true, false)
    }

    pub fn func_id(&self) -> FuncId {
        self.func_id
    }

    pub fn reg_num(&self) -> u16 {
        self.reg_num
    }

    pub fn regs(&self) -> std::ops::Range<SlotId> {
        SlotId(0)..SlotId(self.reg_num)
    }

    ///
    /// The registers that outlive the activation of the frame: `self`,
    /// the parameters and the local variables, which a block, a Proc or
    /// a Binding made in the frame can still read once it has returned.
    /// Every register where the frame does not say which ones are
    /// temporaries (`temp_start`).
    ///
    pub(crate) fn persistent_regs(&self) -> std::ops::Range<SlotId> {
        SlotId(0)..SlotId(self.first_temp())
    }

    ///
    /// The expression temporaries of the frame: live only while the
    /// frame's activation runs, and never read after it.
    ///
    pub(crate) fn temp_regs(&self) -> std::ops::Range<SlotId> {
        SlotId(self.first_temp())..SlotId(self.reg_num)
    }

    fn first_temp(&self) -> u16 {
        match self.temp_start {
            0 => self.reg_num,
            t => (t as u16).min(self.reg_num),
        }
    }

    ///
    /// Record that a Ruby body has `local_num` parameters and local
    /// variables (`self` not counted), so that its registers past them
    /// are temporaries.
    ///
    fn set_local_num(&mut self, local_num: usize) {
        self.temp_start = u8::try_from(local_num + 1).unwrap_or(0);
    }

    ///
    /// If `self` is "simple", return true.
    ///
    /// "simple" means that the function has no optional, rest, keyword, keyword rest, and block parameters.
    ///
    pub(crate) fn is_simple(&self) -> bool {
        (self.kind & 0b1_0000) != 0
    }

    pub(crate) fn is_block_style(&self) -> bool {
        (self.kind & 0b100) != 0
    }

    fn set_method_style(&mut self) {
        self.kind &= !0b100
    }

    /// Set the `is_proc_method` bit of the function's own word, for a
    /// body that only ever runs as a method (the main script). The body
    /// `define_method` made a method of is not one: see
    /// [`Self::as_proc_method`].
    fn set_proc_method(&mut self) {
        self.kind |= 0b0010_0000
    }

    ///
    /// The word of a frame that runs this block as the body of the method
    /// `define_method` made of it.
    ///
    /// The bit belongs to the frame, not to the function: the same Proc
    /// can still be called as the block it is (#3154), and that frame has
    /// the function's own word. Whoever enters the body for the method
    /// sets it: the wrapper of the `FuncKind::Proc` (`PROC_METHOD_MASK`)
    /// and the compiled calls that go past the wrapper.
    ///
    pub(crate) fn as_proc_method(mut self) -> Self {
        self.set_proc_method();
        self
    }

    /// True when this frame is a define_method proc-method entry;
    /// `handle_error` treats it as the target for `MethodReturn`.
    pub(crate) fn is_proc_method(&self) -> bool {
        (self.kind & 0b0010_0000) != 0
    }

    pub fn is_native(&self) -> bool {
        (self.kind & 0b10) != 0
    }

    /// Mark this frame as one of the core builtins monoruby implements in
    /// Ruby (`builtins/*.rb`) — the methods CRuby implements in C. The bit
    /// says "behave as the C frame would", and two things follow from it:
    ///
    /// 1. **It owns no `$~` / `$_` scope.** A C frame is skipped by
    ///    `vm_svar_lep`, so a match performed under one of these lands in
    ///    the *caller's* container. Without this, a `$~` set inside e.g.
    ///    `Enumerable#map`'s `each` call would be invisible to the user
    ///    block map yields to.
    /// 2. **Its basic operators are bound to the builtin.** A C
    ///    implementation's `i + 1` is `rb_int_plus`; it cannot see a
    ///    redefinition of `Integer#+`, so neither may `Integer#times`'s
    ///    loop counter (issue #1135). See `Executor::in_internal_builtin`.
    fn set_internal_builtin(&mut self) {
        self.kind |= 0b0100_0000
    }

    /// See [`Self::set_internal_builtin`].
    pub(crate) fn is_internal_builtin(&self) -> bool {
        (self.kind & 0b0100_0000) != 0
    }

    pub fn on_stack(&self) -> bool {
        self.kind & 0b1000_0000 == 0
    }

    pub fn set_on_heap(&mut self) {
        self.kind |= 0b1000_0000;
    }

    /// True if this LFP's content has been copied to heap by
    /// `move_frame_to_heap` — the stack slot address is now a dead
    /// tombstone and any reader must forward via `cfp.lfp()` to find
    /// the live heap copy.
    pub fn invalidated(&self) -> bool {
        self.kind & 0b0000_1000 != 0
    }

    pub fn set_invalidated(&mut self) {
        self.kind |= 0b0000_1000;
    }

    /// See [`Lfp::set_block_made_proc`].
    pub(crate) fn block_made_proc(&self) -> bool {
        self.kind & 0b0000_0001 != 0
    }

    pub(crate) fn set_block_made_proc(&mut self) {
        self.kind |= 0b0000_0001;
    }

    ///
    /// Set the number of registers in Meta.
    ///
    pub fn set_reg_num(&mut self, reg_num: u16) {
        self.reg_num = reg_num;
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn meta_test() {
        let meta = Meta::vm_method(FuncId::new(12), 42, false, false);
        assert_eq!(FuncId::new(12), meta.func_id());
        assert_eq!(42, meta.reg_num());
        let mut meta = Meta::vm_method(FuncId::new(42), 1, false, false);
        assert_eq!(FuncId::new(42), meta.func_id());
        assert_eq!(1, meta.reg_num());
        meta.set_reg_num(12);
        assert_eq!(FuncId::new(42), meta.func_id());
        assert_eq!(12, meta.reg_num());
        let mut meta = Meta::vm_classdef(FuncId::new(12), 42);
        meta.set_reg_num(12);
        assert_eq!(8, std::mem::size_of::<i64>());
        assert_eq!(8, std::mem::size_of::<Option<monoasm::CodePtr>>());
        assert_eq!(8, std::mem::size_of::<BytecodePtr>());
        assert_eq!(8, std::mem::size_of::<Meta>());
    }

    // #920: a native func registered with many keyword names must reserve
    // stack (`ofs`) for the whole callee frame — `reg_num` slots — not just
    // the positional args. `ofs` derived from `max` (positional only)
    // under-reserved the frame, so the argument-setup call overran it and
    // clobbered the return address (jump to null before the builtin body).
    #[test]
    fn native_kw_frame_offset_covers_reg_num() {
        // Never invoked — only used as a fn pointer to construct the
        // `FuncInfo`. Kept on one line so the uncovered body is a single
        // region.
        #[rustfmt::skip]
        extern "C" fn dummy(_: &mut Executor, _: &mut Globals, _: Lfp, _: BytecodePtr) -> Option<Value> { None }
        // min=1, max=3, 9 keyword names, kw_rest → reg_num = 1 + 3 + 9 + 1 = 14.
        let info = FuncInfo::new_native(
            FuncId::new(1),
            "readlines".to_string(),
            dummy,
            1,
            3,
            false,
            &[
                "chomp",
                "mode",
                "encoding",
                "external_encoding",
                "internal_encoding",
                "binmode",
                "textmode",
                "autoclose",
                "open_args",
            ],
            true,
        );
        let reg_num = info.data.meta.reg_num();
        assert_eq!(14, reg_num);
        // `ofs` must be the value derived from `reg_num` (not from `max`,
        // which would be 3 and under-reserve the frame).
        let mut expected = FuncData::default();
        expected.set_offset(reg_num);
        assert_eq!(expected.ofs, info.data.ofs);
        // The reserved stack (see `push_stack_offset`: `ofs * 16 + 8`) must
        // span the whole frame down to the last register slot.
        let reserved = info.data.ofs as usize * 16 + 8;
        let needed = reg_num as usize * 8 + (RSP_LOCAL_FRAME + LFP_SELF) as usize;
        assert!(
            reserved >= needed,
            "reserved {reserved} < needed {needed} (reg_num {reg_num})"
        );
    }
}

pub(crate) struct Funcs {
    pub(in crate::globals) info: MonoVec<FuncInfo>,
    ///
    /// The `FuncKind::Proc` entries — the only `FuncInfo`s that hold a
    /// `Value` (the `define_method` block's `Proc`, with its captured outer
    /// frame). Every other kind marks nothing, so the GC walks this list
    /// rather than the whole table: activerecord has 3k of these among 29k
    /// functions. A function's kind is fixed at creation, so the list needs
    /// no maintenance beyond the one push in `new_proc_method`.
    ///
    proc_fids: Vec<FuncId>,
}

impl std::ops::Index<FuncId> for Funcs {
    type Output = FuncInfo;
    fn index(&self, index: FuncId) -> &FuncInfo {
        &self.info[u32::from(index) as usize]
    }
}

impl std::ops::IndexMut<FuncId> for Funcs {
    fn index_mut(&mut self, index: FuncId) -> &mut FuncInfo {
        &mut self.info[u32::from(index) as usize]
    }
}

impl std::default::Default for Funcs {
    fn default() -> Self {
        let mut info = MonoVec::with_capacity(8192);
        info.push(FuncInfo::default());
        Self {
            info,
            proc_fids: vec![],
        }
    }
}

impl alloc::GC<RValue> for Funcs {
    fn mark(&self, alloc: &mut alloc::Allocator<RValue>) {
        self.proc_fids.iter().for_each(|&fid| self[fid].mark(alloc));
    }
}

///
/// Pre-assigned FuncId for `enum_yielder`, the proc body that drives the
/// external iteration of an Enumerator with an `each` of its own, by
/// calling that with a fresh yielder.
///
pub(crate) const ENUM_YIELDER_FUNCID: FuncId = FuncId::new(1);

///
/// Pre-assigned FuncId for `yielder`, the proc body invoked via a
/// `BlockHandler::from_current` from `enum_yielder` to suspend the fiber
/// with a value.
///
pub(crate) const YIELDER_FUNCID: FuncId = FuncId::new(2);

///
/// Pre-assigned FuncId for the shared body of `Symbol#to_proc`.
///
/// Registered up-front in `Globals::new` (together with `enum_yielder` /
/// `yielder`) so the FuncId is compile-time constant and can be used
/// directly by `Symbol#to_proc` (to build a Proc) and by `Proc#call`
/// (to detect symbol-to-proc procs for the block-forwarding fast path).
///
pub(crate) const SYMBOL_TO_PROC_BODY_FUNCID: FuncId = FuncId::new(3);

///
/// Pre-assigned FuncId for the shared body of `Method#to_proc` /
/// `UnboundMethod`-bound `Method#to_proc`.
///
/// Like `Symbol#to_proc`, the Method object lives on the proc's
/// `outer_lfp`; the body reads it there (so `instance_exec` rebinding
/// the block's self is ignored, matching CRuby's lambda semantics) and
/// invokes the bound method with the forwarded args and block.
///
pub(crate) const METHOD_TO_PROC_BODY_FUNCID: FuncId = FuncId::new(4);

///
/// Pre-assigned FuncId for the shared body of the procs produced by
/// `Proc#curry` / `Method#curry`. The curry state — `[orig, collected,
/// arity, lambda?]` — lives on the proc's `outer_lfp` self; the body
/// (`crate::builtins::proc::proc_curry_body`) reads it, appends the call
/// args, and either invokes `orig` or returns a further-curried proc.
/// A constant FuncId lets `#lambda?` / `#binding` recognise curry procs.
///
pub(crate) const PROC_CURRY_BODY_FUNCID: FuncId = FuncId::new(5);

///
/// Block body for `Enumerator#with_index`.
///
/// Mirrors CRuby's `enumerator_with_index_i`: it is the block handed to
/// the *source* method, so the source runs on the caller's stack with
/// no fiber. `outer_lfp`'s self is a two-slot Array holding the running
/// index and the consumer block, so the adapter carries everything it
/// needs and keeps working if it outlives the `#with_index` call that
/// built it. Each call packs the source yield (`rb_enum_values_pack`)
/// and yields `(packed, index)`.
///
pub(crate) const WITH_INDEX_ADAPTER_FUNCID: FuncId = FuncId::new(6);

///
/// Block body for `Enumerator#with_object`; as
/// [`WITH_INDEX_ADAPTER_FUNCID`] but slot 0 of the state Array holds the
/// memo, which is passed unchanged to every call.
///
pub(crate) const WITH_OBJECT_ADAPTER_FUNCID: FuncId = FuncId::new(7);

/// Pack a source yield the way CRuby's `rb_enum_values_pack` does:
/// nothing -> nil, one value -> itself, several -> an Array.
///
/// The adapters are variadic natives (`Lfp::variadic_args`), so the
/// values a source yields sit in the frame's fixed slots: a yield of one
/// value — nearly every yield there is — is read straight out of slot 0
/// and builds nothing. They were rest natives once, and the Array the
/// binder made for each element (only to be peeled again here) was 40% of
/// what `enum.with_index { }` cost per element (#2020).
#[inline]
fn pack_source_yield(lfp: Lfp) -> Value {
    match (lfp.try_arg(0), lfp.try_arg(1)) {
        (None, _) => Value::nil(),
        (Some(v), None) => v,
        _ => Value::array_from_slice(&lfp.variadic_args()),
    }
}

/// The two slots of an adapter's state Array (see `enum_adapter_call`):
/// the running index or the memo, and the user block.
#[inline]
fn adapter_state(lfp: Lfp) -> Result<(Array, ProcData)> {
    let state = lfp.self_val().as_array();
    let proc = state[1]
        .is_proc()
        .ok_or_else(|| MonorubyErr::runtimeerr("enumerator adapter lost its block"))?;
    Ok((state, ProcData::from_proc(&proc)))
}

#[monoruby_builtin]
pub(crate) fn with_index_adapter(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let packed = pack_source_yield(lfp);
    let (mut state, data) = adapter_state(lfp)?;
    let idx = state[0];
    state[0] = match idx.try_fixnum() {
        // `Value::integer` promotes past the Fixnum range.
        Some(i) => Value::integer(i + 1),
        None => match idx.unpack() {
            RV::BigInt(i) => Value::bigint(i + 1),
            _ => return Err(MonorubyErr::runtimeerr("with_index counter is not an Integer")),
        },
    };
    vm.invoke_block(globals, &data, &[packed, idx])
}

#[monoruby_builtin]
pub(crate) fn with_object_adapter(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let packed = pack_source_yield(lfp);
    let (state, data) = adapter_state(lfp)?;
    let memo = state[0];
    vm.invoke_block(globals, &data, &[packed, memo])
}

///
/// The body of the Fiber an Enumerator iterates on for `next`, when `each`
/// of the Enumerator is the builtin `Enumerator#each`
/// (`Store::enumerator_producer`): that method, for a block that suspends
/// the Fiber with each value. It is a function of its own, named as the
/// method is, so that the first frame of the Fiber reads
/// `Enumerator#each` as CRuby's does, with none of the method's argument
/// handling.
///
#[monoruby_builtin]
pub(crate) fn enum_each_producer(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let e = Enumerator::new(lfp.self_val());
    vm.invoke_method_inner(
        globals,
        e.method,
        e.obj,
        &e.args,
        Some(BlockHandler::from_current(YIELDER_FUNCID)),
        e.kw_args,
    )
}

///
/// The same when the Enumerator has an `each` of its own (a subclass's, a
/// singleton method): `each` is called on it, as CRuby's `next_i` does
/// (`rb_block_call(obj, id_each, ..)`), so that method is what `next`
/// iterates. This function has no frame in a backtrace.
///
#[monoruby_builtin]
pub(crate) fn enum_yielder(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    vm.invoke_method_inner(
        globals,
        IdentId::EACH,
        lfp.self_val(),
        &[],
        Some(BlockHandler::from_current(YIELDER_FUNCID)),
        None,
    )
}

#[monoruby_builtin]
pub(crate) fn yielder(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    vm.yield_fiber(globals, lfp.arg(0))
}

///
/// Shared body for procs returned by `Symbol#to_proc`.
///
/// Invoked via the block-invoker path (for `&:sym` usage in e.g.
/// `map(&:to_s)`) and via the proc-method wrapper path when the proc
/// is installed with `define_method(:foo, &sym.to_proc)`. The symbol
/// lives on the proc's `outer_lfp` (set up by `sym_to_proc`); reading
/// it there rather than from `lfp.self_val()` works for both paths —
/// the block invoker copies `outer_lfp.self` into the inner frame's
/// self, but `define_method`'s wrapper keeps the receiver as self.
/// `arg(0)` is the receiver, and `arg(1)` is the rest array.
///
#[monoruby_builtin]
pub(crate) fn symbol_to_proc_body(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let outer = lfp
        .outer()
        .expect("symbol_to_proc_body called without outer_lfp");
    let symbol_val = outer.self_val();
    let symbol = symbol_val
        .try_symbol()
        .expect("symbol_to_proc_body invoked with non-symbol outer self");
    // `(recv, *args)` in the variadic slots: a yield of one value (the
    // `ary.map(&:to_s)` shape) allocates nothing here.
    let args = lfp.variadic_args();
    let Some((recv, rest)) = args.split_first() else {
        return Err(MonorubyErr::argumenterr("no receiver given"));
    };
    let bh = lfp.block();
    vm.dispatch_symbol_proc(globals, symbol, outer, *recv, rest, bh, None)
}

///
/// Shared body for procs returned by `Method#to_proc`.
///
/// The Method object lives on the proc's `outer_lfp` (set up by
/// `Method#to_proc`); reading it there — not from `lfp.self_val()` —
/// means `instance_exec`/`instance_eval` rebinding the block's self is
/// ignored, matching CRuby's lambda-from-method semantics. `arg(0)` is
/// the rest array of call arguments; any block is forwarded.
///
#[monoruby_builtin]
pub(crate) fn method_to_proc_body(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let method_val = lfp
        .outer()
        .expect("method_to_proc_body called without outer_lfp")
        .self_val();
    let method = method_val.as_method();
    let receiver = method.receiver();
    let func_id = method.func_id();
    let args = lfp.variadic_args();
    let bh = lfp.block();
    let kw = lfp
        .variadic_kw()
        .and_then(|v| v.try_hash_ty())
        .filter(|h| !h.is_empty());
    if let Some(target) = method.method_missing_name() {
        // Mirror `Method#call`: dispatch `receiver.method_missing(name, …)`
        // by name so a later `method_missing` redefinition is honored.
        vm.reset_method_missing_vcall();
        let mut mm_args = vec![Value::symbol(target)];
        mm_args.extend(args);
        return vm.invoke_method_inner(
            globals,
            IdentId::METHOD_MISSING,
            receiver,
            &mm_args,
            bh,
            kw,
        );
    }
    let found = (method.lookup_name(&globals.store), method.place());
    vm.invoke_method_object_func(globals, func_id, found, receiver, &args, bh, kw)
}

impl Funcs {
    pub(super) fn functions(&self) -> &[FuncInfo] {
        &self.info
    }

    pub(super) fn function_len(&self) -> usize {
        self.info.len()
    }

    pub(super) fn new_proc_method(&mut self, proc: Proc) -> FuncId {
        let func_id = self.next_func_id();
        let is_block_style = self[proc.func_id()].is_block_style();
        let reg_num = self[proc.func_id()].meta().reg_num();
        let params = self[proc.func_id()].params();
        self.info.push(FuncInfo::new_proc(
            func_id,
            "proc".to_string(),
            proc,
            params,
            reg_num,
            is_block_style,
        ));
        self.proc_fids.push(func_id);
        func_id
    }

    pub(super) fn new_native_func(
        &mut self,
        name: String,
        address: BuiltinFn,
        min: usize,
        max: usize,
        rest: bool,
        kw_names: &[&str],
        kw_rest: bool,
    ) -> FuncId {
        let id = self.next_func_id();
        self.info.push(FuncInfo::new_native(
            id, name, address, min, max, rest, kw_names, kw_rest,
        ));
        id
    }

    pub(super) fn new_native_basic_op(
        &mut self,
        name: String,
        address: BuiltinFn,
        min: usize,
        max: usize,
        rest: bool,
    ) -> FuncId {
        let id = self.next_func_id();
        self.info.push(FuncInfo::new_native(
            id,
            name,
            address,
            min,
            max,
            rest,
            &[],
            false,
        ));
        id
    }

    pub(super) fn new_native_func_with_effect(
        &mut self,
        name: String,
        address: BuiltinFn,
        min: usize,
        max: usize,
        rest: bool,
        kw: &[&str],
        kw_rest: bool,
        effect: Effect,
    ) -> FuncId {
        let id = self.next_func_id();
        self.info.push(FuncInfo::new_native_with_effect(
            id, name, address, min, max, rest, kw, kw_rest, effect,
        ));
        id
    }

    pub(super) fn new_attr_reader(&mut self, name: IdentId, ivar_name: IdentId) -> FuncId {
        let id = self.next_func_id();
        let info = FuncInfo::new_attr_reader(id, name, ivar_name);
        self.info.push(info);
        id
    }

    pub(super) fn new_attr_writer(&mut self, name: IdentId, ivar_name: IdentId) -> FuncId {
        let id = self.next_func_id();
        let info = FuncInfo::new_attr_writer(id, name, ivar_name);
        self.info.push(info);
        id
    }

    pub(super) fn new_struct_reader(
        &mut self,
        name: IdentId,
        slot_index: u16,
        inline: bool,
    ) -> FuncId {
        let id = self.next_func_id();
        let info = FuncInfo::new_struct_reader(id, name, slot_index, inline);
        self.info.push(info);
        id
    }

    pub(super) fn new_struct_writer(
        &mut self,
        name: IdentId,
        slot_index: u16,
        inline: bool,
    ) -> FuncId {
        let id = self.next_func_id();
        let info = FuncInfo::new_struct_writer(id, name, slot_index, inline);
        self.info.push(info);
        id
    }

    pub(super) fn next_func_id(&self) -> FuncId {
        FuncId::new(self.info.len() as u32)
    }
}

#[derive(Debug, Clone)]
pub(crate) enum FuncKind {
    ISeq(ISeqId),
    Proc(Proc),
    Builtin { abs_address: u64 },
    AttrReader { ivar_name: IdentId },
    AttrWriter { ivar_name: IdentId },
    /// `Struct` member reader. The slot index is fixed at class
    /// definition time (the position in `/members`); `inline` is
    /// `true` when the class has at most `STRUCT_INLINE_SLOTS`
    /// members (the slot vector lives directly in the RValue's
    /// `kind` union, no heap allocation). The JIT and the wrapper
    /// pick a 1-mov vs. 2-mov code variant accordingly.
    StructReader { slot_index: u16, inline: bool },
    /// `Struct` member writer. Counterpart to `StructReader`; writes
    /// to slot `slot_index` of the per-instance `StructInner`.
    StructWriter { slot_index: u16, inline: bool },
}

impl std::default::Default for FuncKind {
    fn default() -> Self {
        Self::Builtin { abs_address: 0 }
    }
}

impl alloc::GC<RValue> for FuncKind {
    fn mark(&self, alloc: &mut alloc::Allocator<RValue>) {
        match self {
            FuncKind::Proc(proc) => proc.mark(alloc),
            _ => {}
        }
    }
}

pub const FUNCINFO_DATA: usize = std::mem::offset_of!(FuncInfo, data);

#[derive(Debug, Clone, PartialEq, Default)]
enum FuncType {
    /// Top-level.
    TopLevel,
    /// Method.
    #[default]
    Method,
    /// Block.
    Block,
    /// Class Definition.
    ClassDef,
}

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub(crate) struct Effect(u64);

impl std::ops::BitOr for Effect {
    type Output = Self;
    fn bitor(self, rhs: Self) -> Self::Output {
        Self(self.0 | rhs.0)
    }
}

impl std::ops::BitAnd for Effect {
    type Output = Self;
    fn bitand(self, rhs: Self) -> Self::Output {
        Self(self.0 & rhs.0)
    }
}

impl Effect {
    pub(crate) const NONE: Self = Self(0);
    pub(crate) const EVAL: Self = Self(1 << 0);
    pub(crate) const CAPTURE: Self = Self(1 << 1);
    pub(crate) const BINDING: Self = Self(1 << 2);

    pub(crate) fn is_eval(self) -> bool {
        self & Self::EVAL != Self::NONE
    }

    pub(crate) fn is_binding(self) -> bool {
        self & Self::BINDING != Self::NONE
    }
}

#[derive(Debug, Clone, Default)]
struct FuncExt {
    /// name of this function.
    name: Option<IdentId>,
    /// type of this function.
    ty: FuncType,
    /// class id which this function belongs to.
    owner: Vec<ClassId>,
    /// The names `define_method` gave this function, taken from a Method or
    /// UnboundMethod, besides its own. Each is a method of the class it was
    /// defined in, where `super` starts from
    /// (`ClassInfoTable::super_occurrences`). An alias is not one: it
    /// belongs to the class it was made from.
    other_names: Vec<IdentId>,
    /// `Module#module_function` copied this method to the singleton class.
    /// The two are one definition from then on: CRuby gives no "method
    /// redefined" for either.
    module_function: bool,
    /// See [`FuncInfo::is_proc_method_body`].
    proc_method_body: bool,
    /// See [`FuncInfo::has_several_proc_methods`].
    several_proc_methods: bool,
    /// `DestLabel` of entry site.
    entry: Option<DestLabel>,
    /// parameter information of this function.
    /// Shared with the body's [`ISeqInfo::args`] when the function has one.
    params: std::rc::Rc<ParamsInfo>,
    /// the `Effect`` of this function.
    effect: Effect,
    /// Marked by `Module#ruby2_keywords` / `Proc#ruby2_keywords`: the
    /// method's `*rest` packs any passed keywords as a trailing Hash
    /// carrying the ruby2_keywords flag, so a later `*rest` splat can
    /// turn them back into keywords.
    ruby2_keywords: bool,
    /// A function this platform does not have (CRuby's
    /// `rb_f_notimplement`, `VM_METHOD_TYPE_NOTIMPLEMENTED`): the method
    /// exists and raises NotImplementedError when called, but
    /// `respond_to?` and `method_defined?` answer false for it, and it
    /// reports no parameters.
    not_implemented: bool,
    /// Where an `attr_reader` / `attr_writer` / `attr_accessor` call
    /// that defined this method was written.
    ///
    /// An attribute method has no bytecode of its own, so nothing else
    /// on it remembers a source location — but CRuby's does
    /// (`VM_METHOD_TYPE_IVAR` / `ATTRSET` carry the `attr_*` call site),
    /// and both `#source_location` and `#inspect` report it (#1517).
    /// `None` for every other kind of function, whose location comes
    /// from its iseq.
    def_site: Option<(SourceInfoRef, Loc)>,
    #[cfg(feature = "perf")]
    wrapper: Option<(monoasm::CodePtr, usize, monoasm::CodePtr, usize)>,
}

///
/// The callee's `*rest` `Array` in a D1 source-routed forwarding call:
/// build it from `len` values starting at the caller's argument slot
/// `src + src_offset`, and store it in positional slot `pos`.
///
#[derive(Debug, Clone, Copy)]
pub(crate) struct RestBuild {
    /// Rest-parameter index among the callee's positional params.
    pub pos: u16,
    /// Offset into the caller's forwarded argument window.
    pub src_offset: usize,
    /// Number of elements (0 for an empty rest).
    pub len: usize,
}

///
/// Static callee-frame layout of a D1 source-routed forwarding call.
/// See `FuncInfo::forwarded_deferred_layout`.
///
#[derive(Debug, Clone, Copy)]
pub(crate) struct ForwardedLayout {
    /// Values copied from the caller's slots into req/opt slots (the
    /// `lead_num` leading args fill the positions before these).
    pub from_src: usize,
    /// Trailing optional slots left uncovered; they get the `None`
    /// sentinel so the callee prologue runs their default expressions.
    pub none_fill: usize,
    /// The callee's `*rest`, when it declares one.
    pub rest: Option<RestBuild>,
    /// The callee's bare `**kwrest` slot, initialized to `nil`.
    pub kw_rest: Option<SlotId>,
}

///
/// Callee-frame layout of a call whose last positional argument is a
/// splat `Array` of a length only known at run time. See
/// `FuncInfo::splat_layout`.
///
#[derive(Debug, Clone, Copy)]
pub(crate) struct SplatLayout {
    /// The fewest elements the splat must supply: the required
    /// parameters the leading arguments do not cover.
    pub min: usize,
    /// The most elements the required and optional parameters take.
    /// Anything past it goes to `rest`.
    pub max: usize,
    /// The callee's `*rest`: its positional slot, and whether an empty
    /// one is the `None` sentinel instead of an empty `Array` (a
    /// variadic native).
    pub rest: Option<(u16, bool)>,
    /// The callee's keyword parameters (first register, count). The
    /// site passes no keyword, so every one is left unbound for the
    /// callee prologue to default.
    pub kw: (SlotId, usize),
    /// The callee's bare `**kwrest` slot, initialized to `nil`.
    pub kw_rest: Option<SlotId>,
}

impl SplatLayout {
    /// Does the callee take a fixed number of elements and nothing
    /// else? Then the bind is a copy of that many values.
    pub(crate) fn is_exact(&self) -> bool {
        self.min == self.max && self.rest.is_none() && self.kw.1 == 0 && self.kw_rest.is_none()
    }
}

#[derive(Debug, Clone, Default)]
pub struct FuncInfo {
    /// function data.
    data: FuncData,
    pub(crate) kind: FuncKind,
    ext: Box<FuncExt>,
}

impl alloc::GC<RValue> for FuncInfo {
    fn mark(&self, alloc: &mut alloc::Allocator<RValue>) {
        if let FuncKind::Proc(proc) = &self.kind {
            proc.mark(alloc);
        }
    }
}

impl FuncInfo {
    /// The body a proc-based `define_method` wraps (`FuncKind::Proc`),
    /// `None` for every other kind.
    pub(crate) fn proc_method_body(&self) -> Option<FuncId> {
        match &self.kind {
            FuncKind::Proc(proc) => Some(proc.func_id()),
            _ => None,
        }
    }

    fn new(
        name: impl Into<Option<IdentId>>,
        kind: FuncKind,
        ty: FuncType,
        meta: Meta,
        params: impl Into<std::rc::Rc<ParamsInfo>>,
    ) -> Self {
        Self::new_with_effect(name, kind, ty, meta, Effect::NONE, params)
    }

    fn new_with_effect(
        name: impl Into<Option<IdentId>>,
        kind: FuncKind,
        ty: FuncType,
        meta: Meta,
        effect: Effect,
        params: impl Into<std::rc::Rc<ParamsInfo>>,
    ) -> Self {
        let name = name.into();
        let params = params.into();
        let min = params.req_num() as u16;
        let max = params.max_positional_args() as u16;
        let inline_bind = !meta.is_block_style()
            && params.is_rest().is_none()
            && params.post_num() == 0
            && params.kw_rest.is_none()
            && !params.forbid_keyword()
            && params.required_kw_num() == 0;
        let mut data = FuncData {
            codeptr: None,
            pc: None,
            meta,
            ofs: 0,
            min,
            max,
            inl_min: if inline_bind { min } else { u16::MAX },
            inl_fill: max + params.kw_names.len() as u16,
        };
        // The stack reservation (`ofs`) must cover the *whole* callee
        // frame — `reg_num` slots — not just the positional args. For a
        // native func `meta.reg_num` is already final here (it counts
        // self + positional + keyword names + kw_rest), and unlike an
        // ISeq it is never re-set later via `set_reg_num`. Deriving `ofs`
        // from `max` (positional only) under-reserved the frame for a
        // native registered with many keyword names, so the argument
        // setup call (`vm_handle_arguments`) overlapped and clobbered the
        // keyword slots / return address, jumping to a null address
        // before the builtin body ran (#920). For an ISeq `reg_num` is 0
        // here and `set_reg_num` recomputes `ofs` after compilation, so
        // `max` remains the placeholder in that case.
        data.set_offset(max.max(meta.reg_num()));
        Self {
            data,
            kind,
            ext: Box::new(FuncExt {
                name,
                ty,
                owner: vec![],
                other_names: Vec::new(),
                module_function: false,
                proc_method_body: false,
                several_proc_methods: false,
                entry: None,
                params,
                effect,
                ruby2_keywords: false,
                not_implemented: false,
                def_site: None,
                #[cfg(feature = "perf")]
                wrapper: None,
            }),
        }
    }

    pub(super) fn new_method_iseq(
        name: impl Into<Option<IdentId>>,
        func_id: FuncId,
        iseq: ISeqId,
        params: std::rc::Rc<ParamsInfo>,
        top_level: bool,
    ) -> Self {
        let name = name.into();
        Self::new(
            name,
            FuncKind::ISeq(iseq),
            if top_level {
                FuncType::TopLevel
            } else {
                FuncType::Method
            },
            Meta::vm_method(func_id, 0, false, params.is_simple()),
            params,
        )
    }

    pub(super) fn new_block_iseq(
        func_id: FuncId,
        iseq: ISeqId,
        params: std::rc::Rc<ParamsInfo>,
        is_block_style: bool,
    ) -> Self {
        Self::new(
            None,
            FuncKind::ISeq(iseq),
            FuncType::Block,
            Meta::vm_method(func_id, 0, is_block_style, params.is_simple()),
            params,
        )
    }

    pub(super) fn new_classdef_iseq(name: Option<IdentId>, func_id: FuncId, iseq: ISeqId) -> Self {
        Self::new(
            name,
            FuncKind::ISeq(iseq),
            FuncType::ClassDef,
            Meta::vm_classdef(func_id, 0),
            ParamsInfo::default(),
        )
    }

    fn new_native(
        func_id: FuncId,
        name: String,
        address: BuiltinFn,
        min: usize,
        max: usize,
        rest: bool,
        kw_names: &[&str],
        kw_rest: bool,
    ) -> Self {
        let kw_names = kw_names.iter().map(|s| IdentId::get_id(s)).collect();
        let params = ParamsInfo::new_native(min, max, rest, kw_names, kw_rest);
        let reg_num = params.total_args() + 1;
        Self::new(
            IdentId::get_id_from_string(name),
            FuncKind::Builtin {
                abs_address: address as *const u8 as u64,
            },
            FuncType::Method,
            Meta::native(func_id, reg_num, params.is_simple()),
            params,
        )
    }

    fn new_proc(
        func_id: FuncId,
        name: String,
        proc: Proc,
        params: ParamsInfo,
        reg_num: u16,
        is_block_style: bool,
    ) -> Self {
        Self::new(
            IdentId::get_id_from_string(name),
            FuncKind::Proc(proc),
            FuncType::Method,
            Meta::proc(func_id, reg_num, params.is_simple(), is_block_style),
            params,
        )
    }

    fn new_native_with_effect(
        func_id: FuncId,
        name: String,
        address: BuiltinFn,
        min: usize,
        max: usize,
        rest: bool,
        kw_names: &[&str],
        kw_rest: bool,
        effect: Effect,
    ) -> Self {
        let kw_names = kw_names.iter().map(|s| IdentId::get_id(s)).collect();
        let params = ParamsInfo::new_native(min, max, rest, kw_names, kw_rest);
        let reg_num = params.total_args() + 1;
        Self::new_with_effect(
            IdentId::get_id_from_string(name),
            FuncKind::Builtin {
                abs_address: address as *const u8 as u64,
            },
            FuncType::Method,
            Meta::native(func_id, reg_num, params.is_simple()),
            effect,
            params,
        )
    }

    fn new_attr_reader(func_id: FuncId, name: IdentId, ivar_name: IdentId) -> Self {
        let params = ParamsInfo::new_attr_reader();
        let reg_num = params.total_args() + 1;
        Self::new(
            name,
            FuncKind::AttrReader { ivar_name },
            FuncType::Method,
            Meta::native(func_id, reg_num, true),
            params,
        )
    }

    fn new_attr_writer(func_id: FuncId, name: IdentId, ivar_name: IdentId) -> Self {
        let params = ParamsInfo::new_attr_writer();
        let reg_num = params.total_args() + 1;
        Self::new(
            name,
            FuncKind::AttrWriter { ivar_name },
            FuncType::Method,
            Meta::native(func_id, reg_num, true),
            params,
        )
    }

    fn new_struct_reader(
        func_id: FuncId,
        name: IdentId,
        slot_index: u16,
        inline: bool,
    ) -> Self {
        // Same parameter shape as AttrReader (zero positional args,
        // simple), so wrapper / call dispatch infra can reuse the
        // attribute-reader code paths.
        let params = ParamsInfo::new_attr_reader();
        let reg_num = params.total_args() + 1;
        Self::new(
            name,
            FuncKind::StructReader { slot_index, inline },
            FuncType::Method,
            Meta::native(func_id, reg_num, true),
            params,
        )
    }

    fn new_struct_writer(
        func_id: FuncId,
        name: IdentId,
        slot_index: u16,
        inline: bool,
    ) -> Self {
        let params = ParamsInfo::new_attr_writer();
        let reg_num = params.total_args() + 1;
        Self::new(
            name,
            FuncKind::StructWriter { slot_index, inline },
            FuncType::Method,
            Meta::native(func_id, reg_num, true),
            params,
        )
    }

    /*pub(crate) fn stack_offset(&self) -> u16 {
        self.data.stack_offset()
    }*/

    /// The address of a builtin method's function; `None` for anything
    /// else.
    pub(crate) fn native_address(&self) -> Option<u64> {
        match &self.kind {
            FuncKind::Builtin { abs_address } => Some(*abs_address),
            _ => None,
        }
    }

    pub(crate) fn name(&self) -> Option<IdentId> {
        self.ext.name
    }

    /// Override the function's reported name. Used by `Module#define_method`
    /// to label a proc-method with its installed method name (otherwise the
    /// FuncInfo's name remains the placeholder `"proc"`, which makes
    /// `find_super` look up the wrong identifier and surface a misleading
    /// `NoMethodError`).
    pub(crate) fn set_name(&mut self, name: IdentId) {
        self.ext.name = Some(name);
    }

    /// The names this function was defined under: its own, and those
    /// `define_method` gave it (`FuncExt::other_names`).
    pub(crate) fn names(&self) -> impl Iterator<Item = IdentId> + '_ {
        self.ext
            .name
            .into_iter()
            .chain(self.ext.other_names.iter().copied())
    }

    pub(crate) fn add_other_name(&mut self, name: IdentId) {
        if !self.names().any(|n| n == name) {
            self.ext.other_names.push(name);
        }
    }

    pub(crate) fn is_module_function(&self) -> bool {
        self.ext.module_function
    }

    pub(crate) fn set_module_function(&mut self) {
        self.ext.module_function = true;
    }

    ///
    /// Whether this function is a method.
    ///
    /// return false for top-level, block, and class definition.
    ///
    pub(crate) fn is_method(&self) -> bool {
        self.ext.ty == FuncType::Method
    }

    /// Whether this function is a top-level (a script or `require`d file body).
    pub(crate) fn is_toplevel(&self) -> bool {
        self.ext.ty == FuncType::TopLevel
    }

    /// Whether this function is a class/module definition body.
    pub(crate) fn is_classdef(&self) -> bool {
        self.ext.ty == FuncType::ClassDef
    }

    ///
    /// Whether this function is a method, a class definition, or a top-level.
    ///
    pub(crate) fn is_not_block(&self) -> bool {
        self.ext.ty != FuncType::Block
    }

    ///
    /// Whether this function possibly captures variables without block (has `Effect::EVAL` or `Effect::BINDING`).
    ///
    pub(crate) fn possibly_capture_without_block(&self) -> bool {
        self.ext.effect.clone().is_eval() || self.ext.effect.clone().is_binding()
    }

    pub(crate) fn owner_class(&self) -> &[ClassId] {
        &self.ext.owner
    }

    pub(crate) fn set_owner_class(&mut self, class: ClassId) {
        self.ext.owner.push(class);
    }

    pub(crate) fn entry_label(&self) -> DestLabel {
        self.ext.entry.clone().unwrap()
    }

    ///
    /// Get meta data (Meta) of this function.
    ///
    pub fn meta(&self) -> Meta {
        self.data.meta()
    }

    pub(crate) fn set_method_style(&mut self) {
        self.data.meta.set_method_style();
    }

    /// Every frame of this function is a method's: see
    /// [`Meta::set_proc_method`].
    pub(crate) fn set_proc_method(&mut self) {
        self.data.meta.set_proc_method();
    }

    ///
    /// Whether `define_method` made a method of this block, so that a
    /// frame of it *may* be a method's. Whether one is, its own `Meta`
    /// says (`Meta::is_proc_method`): the Proc can be called directly too.
    /// Also true for a body whose every frame is one
    /// ([`Self::set_proc_method`]).
    ///
    pub(crate) fn is_proc_method_body(&self) -> bool {
        self.ext.proc_method_body || self.meta().is_proc_method()
    }

    pub(super) fn set_proc_method_body(&mut self) {
        self.ext.proc_method_body = true;
    }

    ///
    /// Whether `define_method` installed this block under more than one
    /// name, so that [`Self::name`], the first, need not be the one of the
    /// method running.
    ///
    pub(crate) fn has_several_proc_methods(&self) -> bool {
        self.ext.several_proc_methods
    }

    ///
    /// This block is the body of the method *name* of *class_id*, made by
    /// `define_method`: a frame of the method has the block's `FuncId`,
    /// and `super` and `__method__` look the method up from it.
    ///
    pub(crate) fn add_proc_method(&mut self, name: IdentId, class_id: ClassId) {
        match self.name() {
            None => self.set_name(name),
            Some(first) => self.ext.several_proc_methods |= first != name,
        }
        // Once per class: the same Proc may be installed again and again.
        if !self.owner_class().contains(&class_id) {
            self.set_owner_class(class_id);
        }
    }

    /// Mark this function's frames as C-equivalent core builtins.
    /// See [`Meta::set_internal_builtin`].
    pub(crate) fn set_internal_builtin(&mut self) {
        self.data.meta.set_internal_builtin();
    }

    ///
    /// Get code pointer (Option<CodePtr>) of this function.
    ///
    pub(crate) fn codeptr(&self) -> Option<monoasm::CodePtr> {
        self.data.codeptr()
    }

    pub(crate) fn params(&self) -> ParamsInfo {
        (*self.ext.params).clone()
    }

    /// The number of required arguments.
    pub(crate) fn req_num(&self) -> usize {
        self.ext.params.req_num()
    }

    /// The number of optional arguments.
    pub(crate) fn opt_num(&self) -> usize {
        self.ext.params.opt_num()
    }

    /// The number of required + optional arguments.
    pub(crate) fn reqopt_num(&self) -> usize {
        self.ext.params.reqopt_num()
    }

    /// The number of post arguments.
    pub(crate) fn post_num(&self) -> usize {
        self.ext.params.post_num()
    }

    /// The posiiton of keyword arguments.
    pub(crate) fn kw_reg_pos(&self) -> SlotId {
        self.ext.params.kw_reg_pos()
    }

    pub(crate) fn kw_names(&self) -> &[IdentId] {
        &self.ext.params.kw_names
    }

    /// Whether the keyword parameter at `idx` in `kw_names` is required
    /// (has no default expression).
    pub(crate) fn kw_is_required(&self, idx: usize) -> bool {
        self.ext.params.kw_is_required(idx)
    }

    pub(crate) fn kw_rest(&self) -> Option<SlotId> {
        self.ext.params.kw_rest
    }

    pub(crate) fn no_keyword(&self) -> bool {
        self.kw_names().is_empty() && self.kw_rest().is_none()
    }

    /// See `FuncExt::ruby2_keywords`.
    pub(crate) fn ruby2_keywords(&self) -> bool {
        self.ext.ruby2_keywords
    }

    pub(crate) fn set_ruby2_keywords(&mut self) {
        self.ext.ruby2_keywords = true;
    }

    /// Take over what was said of the method *original* after its `def`: this
    /// is the function of a copy of it (`Store::copy_method_bodies`).
    pub(super) fn copy_method_flags(&mut self, original: &FuncInfo) {
        self.ext.ruby2_keywords = original.ext.ruby2_keywords;
        self.ext.module_function = original.ext.module_function;
        self.ext.other_names = original.ext.other_names.clone();
    }

    /// See `FuncExt::not_implemented`.
    pub(crate) fn is_not_implemented(&self) -> bool {
        self.ext.not_implemented
    }

    pub(crate) fn set_not_implemented(&mut self) {
        self.ext.not_implemented = true;
    }

    /// Where the `attr_*` call that defined this attribute method was
    /// written — see [`FuncExt::def_site`].
    pub(crate) fn def_site(&self) -> Option<&(SourceInfoRef, Loc)> {
        self.ext.def_site.as_ref()
    }

    pub(crate) fn set_def_site(&mut self, site: (SourceInfoRef, Loc)) {
        self.ext.def_site = Some(site);
    }

    /// `**nil` — the definition explicitly forbids keyword arguments.
    pub(crate) fn forbid_keyword(&self) -> bool {
        self.ext.params.forbid_keyword()
    }

    pub(crate) fn is_rest(&self) -> bool {
        self.ext.params.is_rest().is_some()
    }

    /// True only when the rest slot is an explicit `*name` / `*`.
    /// `|a,|` (Prism's `ImplicitRestNode`) returns false here even
    /// though `is_rest()` is true — see `ParamsInfo::is_explicit_rest`.
    pub(crate) fn is_explicit_rest(&self) -> bool {
        self.ext.params.is_explicit_rest().is_some()
    }

    pub(crate) fn rest_pos(&self) -> Option<u16> {
        self.ext.params.is_rest()
    }

    /// A variadic native whose rest slot stays `None` when nothing
    /// overflows its fixed slots (`ParamsInfo::native_rest_optional`).
    pub(crate) fn native_rest_optional(&self) -> bool {
        self.ext.params.native_rest_optional()
    }

    pub(crate) fn set_native_variadic(&mut self) {
        std::rc::Rc::make_mut(&mut self.ext.params).set_native_rest_optional();
    }

    /// The block-dependent positional arity (`BlockArity`), if this
    /// function has one.
    pub(crate) fn block_arity(&self) -> Option<BlockArity> {
        self.ext.params.block_arity()
    }

    /// Give this function a block-dependent positional arity. The
    /// union of the two ranges must be the range it was defined with,
    /// which is what the argument binder enforces, and it must have no
    /// `*rest`, which lifts the upper bound.
    pub(crate) fn set_block_arity(
        &mut self,
        with_block: std::ops::RangeInclusive<usize>,
        without_block: std::ops::RangeInclusive<usize>,
    ) -> Result<()> {
        let arity = BlockArity::new(with_block, without_block);
        let declared = (self.min_positional_args(), self.max_positional_args());
        if self.is_rest() || arity.union() != declared {
            return Err(MonorubyErr::argumenterr(format!(
                "block-dependent arity {:?} does not cover the declared range {}..{}{}",
                arity.union(),
                declared.0,
                declared.1,
                if self.is_rest() { "+" } else { "" }
            )));
        }
        std::rc::Rc::make_mut(&mut self.ext.params).set_block_arity(arity);
        Ok(())
    }

    ///
    /// Static callee-frame layout for a D1 source-routed forwarding call
    /// (`def f(...) = g(...)` whose `...` rest was deferred).
    ///
    /// `lead_num` ordinary leading args sit in `f`'s own slots and
    /// `len` forwarded positionals in the *caller's* argument slots, so
    /// the total positional count `n = lead_num + len` is a compile-time
    /// constant and the whole bind is static. The gate in
    /// `jitgen/compile/method_call.rs` guarantees `req <= n`, no post
    /// params, `reqopt >= lead_num`, and — when `n > reqopt` — an
    /// explicit `*rest` to absorb the surplus.
    ///
    /// Because the leading args always occupy the first positions and
    /// are always consumed by req/opt (`reqopt >= lead_num`), the values
    /// that land in the rest `Array` are exactly a *contiguous* tail of
    /// the caller's source slots — which is what lets the backends build
    /// it with a single `create_array` straight off the caller frame,
    /// with no intermediate.
    ///
    pub(crate) fn forwarded_deferred_layout(&self, lead_num: usize, len: usize) -> ForwardedLayout {
        let n = lead_num + len;
        let reqopt = self.reqopt_num();
        // Values bound to req/opt slots; the surplus (if any) goes to `*rest`.
        let bound = n.min(reqopt);
        ForwardedLayout {
            from_src: bound - lead_num,
            none_fill: reqopt - bound,
            rest: self
                .rest_pos()
                .map(|pos| RestBuild {
                    pos,
                    src_offset: bound - lead_num,
                    len: n - bound,
                }),
            kw_rest: self.kw_rest(),
        }
    }

    ///
    /// The layout of a bind of `lead_num` leading arguments followed by
    /// one splat `Array`, for a callee without post parameters or
    /// required keywords, at a site that passes no keyword (the gate in
    /// `jitgen/compile/method_call.rs` also guarantees
    /// `reqopt >= lead_num`).
    ///
    /// The leading arguments fill the first positional slots, so an
    /// `Array` of `len` elements binds without a look at the call site
    /// when `min <= len` and either `len <= max` or the callee has a
    /// `*rest`: its first `min(len, max)` elements go to the next
    /// required and optional slots, the optional slots it does not
    /// reach get the `None` sentinel, and the surplus becomes the rest
    /// `Array`.
    ///
    pub(crate) fn splat_layout(&self, lead_num: usize) -> SplatLayout {
        SplatLayout {
            min: self.req_num().saturating_sub(lead_num),
            max: self.reqopt_num() - lead_num,
            rest: self.rest_pos().map(|pos| (pos, self.native_rest_optional())),
            kw: (self.kw_reg_pos(), self.kw_names().len()),
            kw_rest: self.kw_rest(),
        }
    }

    pub(crate) fn is_block_style(&self) -> bool {
        self.meta().is_block_style()
    }

    pub(crate) fn total_args(&self) -> usize {
        self.ext.params.total_args()
    }

    pub(crate) fn get_offset(&self) -> usize {
        ((RSP_LOCAL_FRAME + LFP_ARG0) as usize + 8 * self.total_args() + 8) & !0xf
    }

    ///
    /// Get the minimal number of positional arguments (= required + post) of this function.
    ///
    pub(crate) fn min_positional_args(&self) -> usize {
        self.ext.params.min_positional_args()
    }

    ///
    /// Get the max number of positional arguments (= required + optional + post) of this function.
    ///
    pub(crate) fn max_positional_args(&self) -> usize {
        self.ext.params.max_positional_args()
    }

    pub(crate) fn total_positional_args(&self) -> usize {
        self.ext.params.total_positional_args()
    }

    ///
    /// Calculate Ruby arity for this function.
    ///
    /// - No optional / explicit rest: arity = required + post
    /// - Optional or explicit rest: arity = -(required + post + 1)
    ///
    /// An *implicit* trailing-comma rest (`|a,|`) doesn't shift
    /// arity to the negative form — CRuby reports `arity = 1` for
    /// `|a,|` while `|a, *|` reports `-2`, and `|a, *r|` likewise.
    ///
    /// Keyword arguments are folded into a single extra argument
    /// (per the Ruby docs): mandatory if any keyword is required,
    /// optional otherwise. A required keyword therefore adds 1 to the
    /// required count without making the signature variable, while a
    /// set of purely-optional keywords (or `**kwrest`) with no required
    /// keyword behaves like one optional argument and forces the
    /// negative form.
    ///
    /// A native builtin as CRuby's `Method#arity` / `#parameters` see a
    /// C-implemented method: `Some(n)` when it takes exactly `n`
    /// positionals and nothing else (`rb_define_method(.., n)`), `None`
    /// when it is variable (`-1`, `[[:rest]]`) — optionals, a rest and
    /// keywords all count as variable, whatever the native declares.
    /// `None` also for a Ruby-level function, and for the
    /// `Symbol#to_proc` body, which CRuby reports as `(recv, *args)`.
    pub(crate) fn native_fixed_arity(&self) -> Option<Option<usize>> {
        // Ruby-level bodies (an iseq, or the proc behind a
        // `define_method`) report their own parameters.
        if matches!(self.kind, FuncKind::ISeq(_) | FuncKind::Proc(_))
            || self.meta().func_id() == SYMBOL_TO_PROC_BODY_FUNCID
        {
            return None;
        }
        // CRuby's `rb_method_entry_arity` answers 0 for a function the
        // platform lacks, whatever it was declared with.
        if self.is_not_implemented() {
            return Some(Some(0));
        }
        let p = &self.ext.params;
        let fixed = self.opt_num() == 0
            && !self.is_rest()
            && !p.has_keyword()
            && self.kw_rest().is_none();
        Some(fixed.then(|| self.req_num()))
    }

    /// [`Self::arity`] by the rule for a proc, whatever this function
    /// is: the required count, negative only for an explicit rest. What
    /// CRuby's `rb_proc_arity` makes of the minimum and maximum a C
    /// block copied from this function (`rb_lambda_call`).
    pub(crate) fn arity_as_proc(&self) -> i64 {
        if self.native_fixed_arity().is_some() {
            return self.arity();
        }
        let has_required_kw = self.ext.params.required_kw_num() > 0;
        let req_count = self.min_positional_args() as i64 + has_required_kw as i64;
        if self.is_explicit_rest() {
            -(req_count + 1)
        } else {
            req_count
        }
    }

    pub(crate) fn arity(&self) -> i64 {
        if let Some(fixed) = self.native_fixed_arity() {
            return match fixed {
                Some(n) => n as i64,
                None => -1,
            };
        }
        let p = &self.ext.params;
        let req = self.min_positional_args() as i64;
        let has_required_kw = p.required_kw_num() > 0;
        let req_count = req + has_required_kw as i64;
        // A non-lambda proc / block goes negative only for an explicit
        // rest. Optional positionals do not make it variable — the proc
        // accepts any argument count anyway, so CRuby reports just the
        // required ones (`proc { |a, b=1| }.arity == 1`, where the
        // lambda of the same shape reports `-2`) — and purely-optional
        // keywords (or `**kwrest`) are ignored. Lambdas, named methods
        // and `define_method` bodies go negative for an optional
        // positional too, and additionally fold a no-required-keyword
        // set into one optional argument (CRuby `Method#arity`).
        let variable = if self.is_block_style() {
            self.is_explicit_rest()
        } else {
            self.opt_num() > 0
                || self.is_explicit_rest()
                || (p.has_keyword() && !has_required_kw)
        };
        if variable {
            -(req_count + 1)
        } else {
            req_count
        }
    }

    /*pub(crate) fn discard_excess_positional_args(&self) -> bool {
        self.is_block_style() && !self.is_rest()
    }*/

    /// Whether a block binds a lone Array argument (or one that answers
    /// `to_ary`) element by element (`yield [1, 2]` into `{ |a, b| }`).
    pub(crate) fn single_arg_expand(&self) -> bool {
        self.is_block_style() && self.spreads_lone_array()
    }

    ///
    /// The parameter half of [`Self::single_arg_expand`]: whether these
    /// parameters, bound the way a block's are, take a lone Array element
    /// by element.
    ///
    /// CRuby's rule (`setup_parameters_complex` and
    /// `vm_callee_setup_block_arg` in `vm_args.c` / `vm_insnhelper.c`):
    /// more than one positional parameter (a rest counts, the implicit
    /// one of `|a,|` too), of which one is required or two are optional.
    /// So `|a, b|`, `|a, *r|`, `|a,|`, `|a = 1, b = 2|` and `|*r, z|`
    /// spread, and `|a|`, `|*r|`, `|a = 1|` and `|a = 1, *r|` take the
    /// Array as it is (#2716).
    ///
    pub(crate) fn spreads_lone_array(&self) -> bool {
        self.total_positional_args() > 1
            && (self.min_positional_args() > 0 || self.opt_num() > 1)
    }

    ///
    /// Whether these parameters are required ones and nothing else
    /// (`|a, b|`, `|a,|`, `|a, (b, c)|`): no optional, rest or post
    /// parameter, no keyword, no `**nil` and no `&blk`. CRuby's
    /// `rb_simple_iseq_p`, which is what decides how a block looks for a
    /// lone Array among its arguments: such a block looks at what the
    /// call passes once its keywords have become a trailing Hash (or
    /// nothing, when there are none in them), every other block spreads
    /// nothing as soon as the call is written with keywords
    /// (`setup_parameters_complex`: `allow_autosplat = !kw_flag`).
    ///
    pub(crate) fn lead_params_only(&self) -> bool {
        self.opt_num() == 0
            && self.post_num() == 0
            && !self.is_explicit_rest()
            && self.no_keyword()
            && !self.forbid_keyword()
            && self.ext.params.block_param.is_none()
    }

    ///
    /// Given the number of positional arguments, return (required, optional, post, rest) arguments to apply.
    ///
    pub(crate) fn apply_args(
        &self,
        pos_num: usize,
    ) -> (
        std::ops::Range<usize>,
        std::ops::Range<usize>,
        std::ops::Range<usize>,
        usize,
    ) {
        let opt = self.req_num();
        let post = self.reqopt_num() + self.is_rest() as usize;
        if pos_num <= self.req_num() {
            (0..pos_num, opt..opt, post..post, 0)
        } else if pos_num <= self.min_positional_args() {
            (
                0..self.req_num(),
                opt..opt,
                post..post + pos_num - self.req_num(),
                0,
            )
        } else if pos_num > self.max_positional_args() {
            (
                0..self.req_num(),
                opt..opt + self.opt_num(),
                post..post + self.post_num(),
                if self.is_block_style() && !self.is_rest() {
                    0
                } else {
                    pos_num - self.max_positional_args()
                },
            )
        } else {
            (
                0..self.req_num(),
                opt..opt + pos_num - self.min_positional_args(),
                post..post + self.post_num(),
                0,
            )
        }
    }

    ///
    /// Set a program counter (BcPc) and the number of registers of this
    /// function, `local_num` of which (after `self`) are its parameters
    /// and local variables.
    ///
    pub(super) fn set_pc_regnum(&mut self, pc: BytecodePtrBase, reg_num: u16, local_num: usize) {
        self.data.set_pc(pc);
        self.data.set_reg_num(reg_num);
        self.data.set_local_num(local_num);
    }

    /// The register count of a method that is not compiled yet
    /// (`Store::new_lazy_method`).
    pub(super) fn set_header_reg_num(&mut self, reg_num: u16) {
        self.data.set_reg_num(reg_num);
    }

    pub(in crate::globals) fn set_entry(&mut self, entry: DestLabel, codeptr: monoasm::CodePtr) {
        self.ext.entry = Some(entry);
        self.data.set_codeptr(codeptr)
    }

    /// Replace what a call of this function jumps to, leaving the entry
    /// label (the wrapper) as it is: trace mode's detour around a
    /// frameless wrapper (`Store::trace_unhint`).
    pub(in crate::globals) fn set_codeptr(&mut self, codeptr: monoasm::CodePtr) {
        self.data.set_codeptr(codeptr)
    }

    #[cfg(feature = "perf")]
    pub(in crate::globals) fn set_wrapper_info(
        &mut self,
        info: (monoasm::CodePtr, usize, monoasm::CodePtr, usize),
    ) {
        self.ext.wrapper = Some(info);
    }

    #[cfg(feature = "perf")]
    pub(in crate::globals) fn get_wrapper_info(
        &self,
    ) -> (monoasm::CodePtr, usize, monoasm::CodePtr, usize) {
        self.ext.wrapper.clone().unwrap()
    }

    pub(crate) fn data_ref(&self) -> &FuncData {
        &self.data
    }

    pub(crate) fn get_data(&self) -> (Meta, monoasm::CodePtr, Option<BytecodePtrBase>) {
        let meta = self.data.meta();
        let codeptr = self.data.codeptr().unwrap();
        let pc = self.data.pc();
        (meta, codeptr, pc)
    }

    pub fn as_iseq(&self) -> ISeqId {
        match &self.kind {
            FuncKind::ISeq(iseq) => *iseq,
            _ => unreachable!("{:?}", self),
        }
    }

    pub(crate) fn is_iseq(&self) -> Option<ISeqId> {
        match &self.kind {
            FuncKind::ISeq(iseq) => Some(*iseq),
            _ => None,
        }
    }

    fn positional_within_range(&self, pos_num: usize) -> bool {
        let min = self.min_positional_args();
        let max = self.max_positional_args();
        min <= pos_num && pos_num <= max
    }

    ///
    /// Whether `pos_num` positional arguments bind to this function's
    /// positional parameters without raising `ArgumentError`. A block-style
    /// callee never raises on arity (surplus args are dropped, missing ones
    /// bound to nil).
    ///
    pub(crate) fn positional_arity_ok(&self, pos_num: usize) -> bool {
        self.is_block_style()
            || if self.is_rest() {
                pos_num >= self.min_positional_args()
            } else {
                self.positional_within_range(pos_num)
            }
    }
}

impl Store {
    ///
    /// Resolve `func_id` to its underlying iseq, following one level of
    /// `define_method`-from-proc indirection.
    ///
    /// A proc-based `define_method` installs a `FuncKind::Proc` wrapper
    /// whose own `kind` is not an iseq; the actual source lives in the
    /// wrapped block's func. `source_location` must see through that.
    ///
    pub(crate) fn resolve_iseq(&self, func_id: FuncId) -> Option<ISeqId> {
        match &self[func_id].kind {
            FuncKind::ISeq(iseq) => Some(*iseq),
            FuncKind::Proc(proc) => self[proc.func_id()].is_iseq(),
            _ => None,
        }
    }

    ///
    /// Check whether this function call is a *simple* call.
    ///
    /// *simple* call means that:
    /// - no splat arguments
    /// - no hash splat arguments
    /// - no single argument expansion in block call (a `yield`'s scalar
    ///   twin, `CallSiteInfo::no_expand`, is a site proved not to expand)
    /// - no extra positional argument
    /// - if method_call without a rest param, required + post <= (the number of positional arguments) <= required + optional + post
    /// - every required keyword is passed, and every keyword passed is
    ///   declared by the callee (or absorbed by its `**kwrest`)
    ///
    pub(crate) fn is_simple_call(&self, fid: FuncId, callid: CallSiteId) -> bool {
        let callsite = &self[callid];
        let info = &self[fid];
        let pos_num = callsite.pos_num;
        if pos_num == 1 && info.single_arg_expand() && !callsite.no_expand {
            return false;
        };
        if (info.no_keyword() || info.forbid_keyword()) && callsite.kw_may_exists() {
            return false;
        };
        // A callsite that statically lacks a required keyword must take
        // the generic runtime path, which raises the `missing keyword`
        // ArgumentError; the inline argument setup would silently bind
        // None. (A hash splat could still supply it, but hash-splat
        // callsites are rejected below anyway.)
        for (i, name) in info.kw_names().iter().enumerate() {
            if info.kw_is_required(i) && !callsite.kw_args().contains_key(name) {
                return false;
            }
        }
        // The converse: a literal keyword the callee declares no parameter
        // for has nowhere to go unless the callee takes `**kwrest`. The
        // inline argument setup only stores undeclared keywords into that
        // slot, so without one it would drop them silently; the generic
        // runtime path raises the `unknown keyword` ArgumentError.
        if info.kw_rest().is_none()
            && callsite.kw_args().keys().any(|name| !info.kw_names().contains(name))
        {
            return false;
        }
        !callsite.has_splat() && !callsite.has_hash_splat() && info.positional_arity_ok(pos_num)
    }

    ///
    /// Structural gate for the K1 keyword deferral and the forwarding
    /// trivial-method fold (`forward_kw_deferral`, `forwarded_trivial_pos_num`).
    ///
    /// Returns the rest-parameter local `SlotId` iff `fid` is a *pure
    /// forwarding trampoline*: `def f(...) = g(...)` — i.e. a method
    /// declared with `...` (no required/optional/post positionals),
    /// whose entire body is a single basic block containing exactly one
    /// call, and that call forwards the trailing `...` (its only splat
    /// is the rest slot). For such an `f` the synthetic rest `Array`
    /// built at the caller boundary is consumed once, by that single
    /// forwarding call, with no intervening basic-block join — the
    /// precondition for deferring the keywords' Hash. (The rest `Array`
    /// itself needs no such gate: it is an elided object the caller hands
    /// over, with its own lifetime rules — `doc/escape_analysis.md` §6.)
    ///
    /// This is the *structural* half of the gate only; the call-site
    /// half (the frame is specialized through a simple call site, no
    /// forwarded `**hash` / block arg) is checked where the deferral is
    /// actually produced.
    ///
    /// Conservative: may reject a valid trampoline, never accepts an
    /// unsound shape.
    ///
    pub(crate) fn forwarding_trampoline_rest(&self, fid: FuncId) -> Option<SlotId> {
        let info = &self[fid];
        let iseq_id = info.is_iseq()?;
        if info.req_num() != 0 || info.opt_num() != 0 || info.post_num() != 0 {
            return None;
        }
        if !info.is_rest() || !info.params().forwards() {
            return None;
        }
        let rest_idx = info.params().is_rest()?;
        let iseq = &self[iseq_id];
        // Single basic block ⇒ no join can observe the deferred kwrest
        // slot (the annotation is a frame-entry side note on it; with no
        // join it never needs merge handling). The number of forwarding
        // calls is unrestricted: each forwarding consume either routes
        // the keywords (`kw_routed`) or vetoes the caller-side skip
        // (`kw_vetoed`), so any number / mix is safe — the caller builds
        // the real `Hash` unless *every* forwarding consume routed.
        if iseq.bb_info.len() != 1 {
            return None;
        }
        Some(SlotId(rest_idx + 1))
    }

    ///
    /// Gate for the *lazy* `(...)`-forwarding calling convention.
    ///
    /// Returns the rest-parameter local `SlotId` iff `fid` is a pure
    /// forwarding trampoline (`forwarding_trampoline_rest`) whose body
    /// additionally contains no construct that could observe its own
    /// parameter slots outside a forwarding consume (`super` / `yield`
    /// / block literals — see `ISeqInfo::forwarding_no_escape`).
    ///
    /// For such a callee, a flat call site may skip materializing the
    /// rest `Array` (and the `**kwrest` stays nil): the callee's rest
    /// slot instead receives a `Fixnum(callid)` *marker*, resolved at
    /// its forwarding call by reading the original caller's argument
    /// slots directly (they stay live and GC-rooted in the caller frame
    /// for the whole call). String-`eval` / `binding` materialize any
    /// pending marker first (`runtime::materialize_lazy_forwarding`),
    /// since eval'd code compiled against a live frame could otherwise
    /// reach the raw slot.
    ///
    pub(crate) fn lazy_forwarding_rest(&self, fid: FuncId) -> Option<SlotId> {
        let iseq_id = self[fid].is_iseq()?;
        self[iseq_id].lazy_forwarding_rest
    }
}
