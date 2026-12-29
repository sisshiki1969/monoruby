use super::*;

#[monoruby_object]
pub struct Proc(Value);

impl Proc {
    pub(crate) fn new(val: Value) -> Self {
        assert_eq!(val.ty(), Some(ObjTy::PROC));
        Proc(val)
    }

    pub(crate) fn try_new(val: Value) -> Option<Self> {
        if val.ty() == Some(ObjTy::PROC) {
            Some(Proc(val))
        } else {
            None
        }
    }

    pub(crate) fn from_outer(outer_lfp: Lfp, func_id: FuncId, pc: BytecodePtr) -> Self {
        Proc(Value::new_proc(ProcInner::from_parts(
            Some(outer_lfp),
            func_id,
            outer_lfp.self_val(),
            pc,
        )))
    }

    /// A Proc of the state *inner*.
    pub(crate) fn from_inner(inner: ProcInner) -> Self {
        Proc(Value::new_proc(inner))
    }
}

/// Offsets of a Proc's outer frame and FuncId from its `RValue`, for the
/// `yield` the JIT emits (`gen_yield`).
pub(crate) const PROC_OUTER_OFFSET: usize =
    RVALUE_OFFSET_KIND + std::mem::offset_of!(ProcInner, outer_lfp);
pub(crate) const PROC_FUNCID_OFFSET: usize =
    RVALUE_OFFSET_KIND + std::mem::offset_of!(ProcInner, func_id);
// The aarch64 loads of these fields use scaled offsets.
const _: () = assert!(PROC_OUTER_OFFSET % 8 == 0 && PROC_FUNCID_OFFSET % 4 == 0);

#[derive(Debug, Clone)]
pub struct ProcInner {
    outer_lfp: Option<Lfp>,
    func_id: FuncId,
    /// The frames around the block are copies of its own
    /// (`builtins/ractor.rs`): no Binding can be made of it.
    isolated: bool,
    /// `Ractor.shareable?` answers true for it, frozen or not (`dup` of a
    /// shareable Proc is one).
    shareable: bool,
    /// A C function given as a block (`rb_proc_new`, `rb_block_call`)
    /// rather than a method of that body made into a Proc: not a lambda.
    c_function: bool,
    /// Made of a block where a frame held it, as that frame moved to the
    /// heap in a way CRuby's frames do not
    /// (`Executor::materialize_escaped_block_handlers`): the frame was
    /// given a block, not this Proc, which is what a method that asks
    /// how its block was passed has to go by
    /// (`kernel::yields_pair_as_values`).
    held_as_block: bool,
    self_value: Value,
    pc: BytecodePtr,
}

const _: () = assert!(std::mem::size_of::<ProcInner>() <= 48);

impl alloc::GC<RValue> for ProcInner {
    fn mark(&self, alloc: &mut alloc::Allocator<RValue>) {
        if let Some(outer_lfp) = &self.outer_lfp {
            outer_lfp.mark(alloc);
        }
        self.self_value.mark(alloc);
    }
}

impl ProcInner {
    pub(crate) fn from_parts(
        outer_lfp: Option<Lfp>,
        func_id: FuncId,
        self_value: Value,
        pc: BytecodePtr,
    ) -> Self {
        ProcInner {
            outer_lfp,
            func_id,
            isolated: false,
            shareable: false,
            c_function: false,
            held_as_block: false,
            self_value,
            pc,
        }
    }

    /// See `held_as_block`.
    pub(crate) fn set_held_as_block(&mut self) {
        self.held_as_block = true;
    }

    pub(crate) fn is_held_as_block(&self) -> bool {
        self.held_as_block
    }

    /// See `c_function`.
    pub(crate) fn set_c_function(&mut self) {
        self.c_function = true;
    }

    pub(crate) fn is_c_function(&self) -> bool {
        self.c_function
    }

    /// The Proc for another ractor made of this one: with *outer_lfp*,
    /// copies of the frames around it, when it is a block written in Ruby.
    pub(crate) fn for_ractor(&self, outer_lfp: Option<Lfp>, self_value: Value) -> Self {
        ProcInner {
            isolated: outer_lfp.is_some(),
            shareable: true,
            c_function: self.c_function,
            held_as_block: false,
            outer_lfp: outer_lfp.or(self.outer_lfp),
            func_id: self.func_id,
            self_value,
            pc: self.pc,
        }
    }

    pub(crate) fn is_isolated(&self) -> bool {
        self.isolated
    }

    pub(crate) fn is_shareable(&self) -> bool {
        self.shareable
    }

    pub fn func_id(&self) -> FuncId {
        self.func_id
    }

    pub fn outer_lfp(&self) -> Option<Lfp> {
        self.outer_lfp
    }

    pub fn self_val(&self) -> Value {
        self.self_value
    }

    pub(crate) fn source(&self) -> BytecodePtr {
        self.pc
    }
}
