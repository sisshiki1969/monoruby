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
            self_value,
            pc,
        }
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
