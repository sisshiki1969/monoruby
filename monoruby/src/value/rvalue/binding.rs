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

    /// The Binding of a Proc (`Proc#binding`) whose block is the body
    /// *body*, written in the frame *outer_lfp* and made a Proc at
    /// *pc*: its place is where that block begins (CRuby's
    /// `proc_binding`: the first line of the block's iseq), wherever the
    /// Proc was made of it.
    pub(crate) fn of_block(outer_lfp: Lfp, pc: BytecodePtr, body: FuncId) -> Self {
        let mut binding = Value::new_binding(outer_lfp, Some(pc));
        binding.as_binding_inner_mut().body = Some(body);
        Binding(binding)
    }
}

#[derive(Debug, Clone)]
#[repr(C)]
pub struct BindingInner {
    binding_lfp: Option<Lfp>,
    outer_lfp: Lfp,
    pub(crate) pc: Option<BytecodePtr>,
    /// The block the Binding was made of a Proc of (`Binding::of_block`).
    pub(crate) body: Option<FuncId>,
}

const _: () = assert!(std::mem::size_of::<BindingInner>() <= 48);

impl alloc::GC<RValue> for BindingInner {
    fn mark(&self, alloc: &mut alloc::Allocator<RValue>) {
        if let Some(binding) = self.binding_lfp {
            binding.mark(alloc)
        } else {
            self.outer_lfp.mark(alloc)
        }
    }
}

impl BindingInner {
    pub(crate) fn from(outer_lfp: Lfp, pc: Option<BytecodePtr>) -> Self {
        Self {
            binding_lfp: None,
            outer_lfp,
            pc,
            body: None,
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
