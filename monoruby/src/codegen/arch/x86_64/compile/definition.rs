use super::*;

impl Codegen {
    /// Class definition
    ///
    /// ~~~text
    /// -16 -14 -12 -10  -8  -6  -4  -2
    /// +---+---+---+---++---+---+---+---+
    /// |sup|   |dst| op||  name |       |
    /// +---+---+---+---++---+---+---+---+
    ///  rsi rdi r15
    ///
    /// - sup: superclass (SlotId). If no superclass, sup is 0.
    /// - dst: destination slot (SlotId).
    /// - name: class name (IdentId)
    /// ~~~
    pub(in crate::codegen::jitgen) fn class_def(
        &mut self,
        base: Option<SlotId>,
        superclass: Option<SlotId>,
        dst: Option<SlotId>,
        name: IdentId,
        func_id: FuncId,
        is_module: bool,
        using_fpr: UsingFpr,
        error: &DestLabel,
    ) -> bool {
        self.fpr_save(using_fpr);
        // r9 <- base: Option<Value>
        if let Some(base) = base {
            monoasm! { &mut self.jit, movq r9, [rbp - (jrbp_local(base))]; }
        } else {
            monoasm! { &mut self.jit, xorq r9, r9; }
        }
        // rcx <- superclass: Option<Value>
        if let Some(superclass) = superclass {
            monoasm! { &mut self.jit, movq rcx, [rbp - (jrbp_local(superclass))]; }
        } else {
            monoasm! { &mut self.jit, xorq rcx, rcx; }
        }
        // r8 <- func_id << 1 | is_module (see `runtime::define_class`)
        let body_and_kind = (func_id.get() as u64) << 1 | is_module as u64;
        monoasm! { &mut self.jit, movq r8, (body_and_kind); }
        monoasm! { &mut self.jit,
            movl rdx, (name.get());  // rdx <- name
            movq rdi, rbx;  // &mut Interp
            movq rsi, r12;  // &mut Globals
            movq rax, (runtime::define_class);
            call rax;  // rax <- self: Value
        };
        self.handle_error(&error);
        self.jit_class_def_sub(func_id, dst, error);
        self.fpr_restore(using_fpr);
        true
    }

    pub(in crate::codegen::jitgen) fn singleton_class_def(
        &mut self,
        base: SlotId,
        dst: Option<SlotId>,
        func_id: FuncId,
        using_fpr: UsingFpr,
        error: &DestLabel,
    ) -> bool {
        self.fpr_save(using_fpr);
        monoasm! { &mut self.jit,
            movq rdx, [rbp - (jrbp_local(base))];  // rdx <- name
            movq rdi, rbx;  // &mut Interp
            movq rsi, r12;  // &mut Globals
            movq rax, (runtime::define_singleton_class);
            call rax;  // rax <- self: Value
        };
        self.handle_error(&error);
        self.jit_class_def_sub(func_id, dst, error);
        self.fpr_restore(using_fpr);
        true
    }

    pub(super) fn method_def(&mut self, name: IdentId, func_id: FuncId, using_fpr: UsingFpr) {
        self.fpr_save(using_fpr);
        monoasm!( &mut self.jit,
            movq rdi, rbx; // &mut Interp
            movq rsi, r12; // &Globals
            movq rdx, (u32::from(name)); // IdentId
            movq rcx, (u32::from(func_id)); // FuncId
            movq rax, (runtime::define_method);
            call rax;
        );
        self.fpr_restore(using_fpr);
    }

    pub(super) fn singleton_method_def(
        &mut self,
        obj: SlotId,
        name: IdentId,
        func_id: FuncId,
        using_fpr: UsingFpr,
    ) {
        self.fpr_save(using_fpr);
        monoasm!( &mut self.jit,
            movq rdi, rbx; // &mut Interp
            movq rsi, r12; // &Globals
            movq rdx, (u32::from(name)); // IdentId
            movq rcx, (u32::from(func_id)); // FuncId
            movq r8, [rbp - (jrbp_local(obj))];
            movq rax, (runtime::singleton_define_method);
            call rax;
        );
        self.fpr_restore(using_fpr);
    }

    fn jit_class_def_sub(&mut self, func_id: FuncId, dst: Option<SlotId>, error: &DestLabel) {
        let leave = self.jit.label();
        monoasm! { &mut self.jit,
            movq r15, rax; // r15 <- self
            movq rcx, rax; // rcx <- self
            movl rdx, (func_id.get());  // rdx <- func_id
            movq rdi, rbx;  // &mut Executor
            movq rsi, r12;  // &mut Globals
            movq rax, (runtime::enter_classdef);
            call rax; // rax <- Option<&FuncData>
            // None: a `:class` hook raised. Leave as a body that raised
            // does.
            testq rax, rax;
            jeq  leave;

            movq r8, rax;
            movq rdi, [r8 + (FUNCDATA_META)];
            movq [rsp - (RSP_LOCAL_FRAME + LFP_META)], rdi;
            movq [rsp - (RSP_LOCAL_FRAME + LFP_BLOCK)], 0;
            movq [rsp - (RSP_LOCAL_FRAME + LFP_SELF)], r15;
        }
        self.set_method_outer();
        monoasm! { &mut self.jit,
            movq r15 , r8;
        }
        self.call_funcdata();
        self.store_rax(dst);
        // pop class context.
        monoasm! { &mut self.jit,
        leave:
            movq rdx, rax; // the body's result, None if it raised
            movq rdi, rbx; // &mut Interp
            movq rsi, r12; // &mut Globals
            movq rax, (runtime::exit_classdef);
            call rax; // rax <- the result, None if an `:end` hook raised
        }
        self.handle_error(&error);
    }
}
