use super::*;

#[monoruby_object]
pub struct Binding(Value);

impl Binding {
    /*fn new(val: Value) -> Self {
        assert_eq!(val.ty(), Some(ObjTy::BINDING));
        Binding(val)
    }*/

    pub(crate) fn try_new(val: Value) -> Option<Self> {
        if val.ty() == Some(ObjTy::BINDING) {
            Some(Binding(val))
        } else {
            None
        }
    }

    pub fn new(outer_lfp: Lfp) -> Self {
        Binding(Value::new_binding(outer_lfp, None))
    }

    pub(crate) fn from_outer(outer_lfp: Lfp, call_site_pc: BytecodePtr) -> Self {
        Binding(Value::new_binding(outer_lfp, Some(call_site_pc)))
    }
}

#[derive(Debug, Clone)]
#[repr(C)]
pub struct BindingInner {
    binding_lfp: Option<Lfp>,
    outer_lfp: Lfp,
    pub(crate) pc: Option<BytecodePtr>,
    /// The cref of the frame the Binding was made in, which code
    /// evaluated against it runs under (`Executor::with_binding_cref`):
    /// `Some(None)` for a frame with none (the top level, a method body),
    /// `None` when it was not recorded.
    pub(crate) cref: Option<Option<Cref>>,
}

const _: () = assert!(std::mem::size_of::<BindingInner>() <= 48);

impl alloc::GC<RValue> for BindingInner {
    fn mark(&self, alloc: &mut alloc::Allocator<RValue>) {
        if let Some(binding) = self.binding_lfp {
            binding.mark(alloc)
        } else {
            self.outer_lfp.mark(alloc)
        }
        if let Some(Some(cref)) = self.cref {
            cref.mark(alloc);
        }
    }
}

impl BindingInner {
    pub(crate) fn from(outer_lfp: Lfp, pc: Option<BytecodePtr>) -> Self {
        Self {
            binding_lfp: None,
            outer_lfp,
            pc,
            cref: None,
        }
    }

    pub fn binding(&self) -> Option<Lfp> {
        self.binding_lfp
    }

    pub fn outer_lfp(&self) -> Lfp {
        self.outer_lfp
    }

    pub fn outer_fid(&self) -> FuncId {
        self.outer_lfp.func_id()
    }

    pub fn func_id(&self) -> Option<FuncId> {
        Some(self.binding_lfp?.func_id())
    }

    pub fn self_val(&self) -> Value {
        self.outer_lfp.self_val()
    }

    pub fn set_inner(&mut self, binding_lfp: Lfp) {
        self.binding_lfp = Some(binding_lfp);
    }
}
