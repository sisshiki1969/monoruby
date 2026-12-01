use super::*;

impl Codegen {
    /// Class definition
    ///
    /// ~~~text
    /// -16 -14 -12 -10  -8  -6  -4  -2
    /// +---+---+---+---++---+---+---+---+
    /// |sup|bas|dst| op||  name |       |
    /// +---+---+---+---++---+---+---+---+
    ///  rsi rdi r15
    ///
    /// - sup: superclass (SlotId). If no superclass, sup is 0.
    /// - base: base class Object(SlotId). If no base class, base is 0.
    /// - dst: destination slot (SlotId).
    /// - name: class name (IdentId)
    /// ~~~
    pub(super) fn vm_class_def(&mut self, is_module: bool) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch3();
        // r8 <- func_id << 1 | is_module (see `runtime::define_class`)
        monoasm! { &mut self.jit,
            movl r8, [r13 - 4];
            shlq r8, 1;
        }
        if is_module {
            monoasm! { &mut self.jit,
                orq r8, 1;
            }
        }
        self.vm_get_slot_value_if_nonzero(GP::Rdi);
        self.vm_get_slot_value_if_nonzero(GP::Rsi);
        monoasm! { &mut self.jit,
            movq r9, rdi; // r9 <- base: Value
            movq rcx, rsi; // rcx <- superclass: Option<Value>
            movl rdx, [r13 - 8];  // rdx <- name
            movq rdi, rbx;  // &mut Interp
            movq rsi, r12;  // &mut Globals
            movq rax, (runtime::define_class);
            call rax;  // rax <- self: Value

        };
        self.class_def_sub();
        label
    }

    pub(super) fn vm_singleton_class_def(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        let super_ = self.jit.label();
        self.fetch2();
        self.vm_get_slot_value(GP::Rdi);
        monoasm! { &mut self.jit,
        super_:
            movq rdx, rdi; // rdx <- base: Value
            movq rdi, rbx;  // &mut Interp
            movq rsi, r12;  // &mut Globals
            movq rax, (runtime::define_singleton_class);
            call rax;  // rax <- self: Value
        };
        self.class_def_sub();
        label
    }

    fn class_def_sub(&mut self) {
        let leave = self.jit.label();
        self.vm_handle_error();
        // Save r15 below the pc so the cont-frame slot (CFP+24 of the
        // classdef frame created inside call_funcdata below) holds the
        // caller's pc. Class-def ops are 1-unit (16-byte) instructions
        // and r13 points one unit past at dispatch, so normalize by 16
        // to store the call-site pc (the shared slot convention).
        monoasm! { &mut self.jit,
            pushq r15;
            pushq r13;
            subq  [rsp], 16;

            movq r15, rax; // r15 <- self
            movq rcx, rax; // rcx <- self
            movl rdx, [r13 - 4];  // rdx <- func_id
            movq rdi, rbx;  // &mut Executor
            movq rsi, r12;  // &mut Globals
            movq rax, (runtime::enter_classdef);
            call rax; // rax <- Option<&FuncData>
            // None: a `:class` hook raised. Leave as a body that raised
            // does.
            testq rax, rax;
            jeq  leave;

            movq r13, rax;
            movq rdi, [r13 + (FUNCDATA_META)];
            movq [rsp - (RSP_LOCAL_FRAME + LFP_META)], rdi;
            movq [rsp - (RSP_LOCAL_FRAME + LFP_BLOCK)], 0;
            movq [rsp - (RSP_LOCAL_FRAME + LFP_SELF)], r15;
        };
        self.set_method_outer();
        monoasm! { &mut self.jit,
            movq r15, r13;
        };
        self.call_funcdata();
        // pop class context.
        monoasm!( &mut self.jit,
        leave:
            movq rdx, rax; // the body's result, None if it raised
            movq rdi, rbx; // &mut Interp
            movq rsi, r12; // &mut Globals
            movq rax, (runtime::exit_classdef);
            call rax; // rax <- the result, None if an `:end` hook raised
        );
        monoasm! { &mut self.jit,
            popq r13;
            addq r13, 16;
            popq r15;
        };
        // An `:end` hook runs Ruby, which can move this frame to the heap.
        self.restore_lfp();
        self.vm_handle_error();
        self.vm_store_r15(GP::Rax);
        self.fetch_and_dispatch();
    }
}

impl Codegen {
    /// Method definition
    ///
    /// ~~~text
    /// -16 -14 -12 -10  -8  -6  -4  -2
    /// +---+---+---+---++---+---+---+---+
    /// |   |   |   | op||  name |func_id|
    /// +---+---+---+---++---+---+---+---+
    ///
    /// - name: class name (IdentId)
    /// - func_id: (FuncId)
    /// ~~~
    pub(super) fn vm_method_def(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        let raise = self.entry_raise();
        //self.fetch2();
        monoasm! { &mut self.jit,
            movl rdx, [r13 - 8];  // name
            movl rcx, [r13 - 4];  // func_id
            movq rdi, rbx;  // &mut Interp
            movq rsi, r12;  // &mut Globals
            movq rax, (runtime::define_method);
            call rax;
            // A hook (`method_added`, `const_added`) may have moved this
            // frame to the heap.
            movq r14, [rbp - (BP_CFP + CFP_LFP)];
            testq rax, rax;
            jz   raise;
        };
        self.fetch_and_dispatch();
        label
    }

    /// Singleton method definition
    ///
    /// ~~~text
    /// -16 -14 -12 -10  -8  -6  -4  -2
    /// +---+---+---+---++---+---+---+---+
    /// |   |   |obj| op||  name |func_id|
    /// +---+---+---+---++---+---+---+---+
    ///
    /// - obj: singleton object (Value)
    /// - name: class name (IdentId)
    /// - func_id: (FuncId)
    /// ~~~
    pub(super) fn vm_singleton_method_def(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        let raise = self.entry_raise();
        self.fetch_val_r15();
        monoasm! { &mut self.jit,
            movq r8, r15;
            movl rdx, [r13 - 8];  // name
            movl rcx, [r13 - 4];  // func_id
            movq rdi, rbx;  // &mut Interp
            movq rsi, r12;  // &mut Globals
            movq rax, (runtime::singleton_define_method);
            call rax;
            // A hook (`method_added`, `const_added`) may have moved this
            // frame to the heap.
            movq r14, [rbp - (BP_CFP + CFP_LFP)];
            testq rax, rax;
            jz   raise;
        };
        self.fetch_and_dispatch();
        label
    }
}
