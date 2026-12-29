use super::*;
use crate::codegen::runtime::{vm_check_constant, vm_get_constant};


impl Codegen {
    //
    // +---+---+---+---++---+---+---+---+
    // | op|ret|constId||     Value     |
    // +---+---+---+---++---+---+---+---+
    //
    pub(super) fn vm_load_const(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        let const_version = self.const_version_label();
        self.fetch2();
        monoasm! { &mut self.jit,
            movq rdx, rdi;  // ConstSiteId
            movq rcx, [rip + const_version]; // usize
            movq rdi, rbx;  // &mut Interp
            movq rsi, r12;  // &mut Globals
            movq rax, (vm_get_constant);
            call rax;
        };
        self.vm_handle_error();
        monoasm! { &mut self.jit,
            movq [r13 + (CACHE)], rax;
        };
        self.vm_store_r15(GP::Rax);
        self.fetch_and_dispatch();
        label
    }

    //
    // +---+---+---+---++---+---+---+---+
    // | op|ret|constId||     Value     |
    // +---+---+---+---++---+---+---+---+
    //
    pub(super) fn vm_check_const(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        let const_version = self.const_version_label();
        self.fetch2();
        monoasm! { &mut self.jit,
            movq rdx, rdi;  // ConstSiteId
            movq rcx, [rip + const_version]; // usize
            movq rdi, rbx;  // &mut Interp
            movq rsi, r12;  // &mut Globals
            movq rax, (vm_check_constant);
            call rax;
        };
        self.vm_handle_error();
        monoasm! { &mut self.jit,
            movq [r13 + (CACHE)], rax;
        };
        self.vm_store_r15(GP::Rax);
        self.fetch_and_dispatch();
        label
    }

    //
    // +---+---+---+---++---+---+---+---+
    // | op|src|ConstId||               |
    // +---+---+---+---++---+---+---+---+
    //
    pub(super) fn vm_store_const(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        let raise = self.entry_raise();
        self.fetch2();
        self.vm_get_slot_value(GP::R15);
        monoasm! { &mut self.jit,
            movq rdx, rdi;  // ConstSiteId
            movq rcx, r15;  // val: Value
            movq rdi, rbx;  // &mut Interp
            movq rsi, r12;  // &mut Globals
            // `set_constant` invalidates by the constant's name.
            movq rax, (runtime::set_constant);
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

    //
    // +---+---+---+---++---+---+---+---+
    // | op|dst|identId||ClassId| IvarId|
    // +---+---+---+---++---+---+---+---+
    //
    pub(super) fn vm_load_ivar(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch2();
        monoasm! { &mut self.jit,
            movq rsi, rdi; // name: IdentId
            movq rdi, [r14 - (LFP_SELF)];  // base: Value
            movq rdx, r12; // &mut Globals
            lea rcx, [r13 + (CACHE)]; // &mut ClassId
            movq rax, (get_instance_var_with_cache);
            call rax;
        };
        self.vm_store_r15(GP::Rax);
        self.fetch_and_dispatch();
        label
    }

    //
    // +---+---+---+---++---+---+---+---+
    // | op|src|identId||ClassId| IvarId|
    // +---+---+---+---++---+---+---+---+
    //
    pub(super) fn vm_store_ivar(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch2();
        self.vm_get_slot_value(GP::R15);
        monoasm! { &mut self.jit,
            movq rcx, rdi;  // name: IdentId
            movq rdi, rbx; //&mut Executor
            movq rsi, r12; //&mut Globals
            movq rdx, [r14 - (LFP_SELF)];  // base: Value
            movq r8, r15;     // val: Value
            lea r9, [r13 + (CACHE)]; // &mut ClassId
            movq rax, (set_instance_var_with_cache);
            call rax;
        };
        self.vm_handle_error();
        self.fetch_and_dispatch();
        label
    }

    ///
    /// Load class variable
    ///
    /// ~~~text
    /// +---+---+---+---++---+---+---+---+
    /// | name  |dst| op||     cache     |
    /// +---+---+---+---++---+---+---+---+
    ///    rdi   r15
    /// ~~~
    /// - name: name of class variable (IdentId)
    /// - dst: destination slot (SlotId)
    /// - cache: the site's cache word (`Executor::find_class_variable_cached`)
    ///
    pub(super) fn vm_load_cvar(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch2();
        monoasm! { &mut self.jit,
            movl rdx, rdi; // name: IdentId
            movq rdi, rbx; // &mut Executor
            movq rsi, r12; // &mut Globals
            lea rcx, [r13 + (CACHE)]; // &mut cache word
            movq rax, (runtime::get_class_var);
            call rax;
        };
        self.vm_handle_error();
        self.vm_store_r15(GP::Rax);
        self.fetch_and_dispatch();
        label
    }

    ///
    /// Check class variable
    ///
    /// ~~~text
    /// +---+---+---+---++---+---+---+---+
    /// | name  |dst| op||     cache     |
    /// +---+---+---+---++---+---+---+---+
    ///    rdi   r15
    /// ~~~
    /// - name: name of class variable (IdentId)
    /// - dst: destination slot (SlotId)
    /// - cache: the site's cache word
    ///
    pub(super) fn vm_check_cvar(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch2();
        monoasm! { &mut self.jit,
            movl rdx, rdi; // name: IdentId
            movq rdi, rbx; // &mut Executor
            movq rsi, r12; // &mut Globals
            lea rcx, [r13 + (CACHE)]; // &mut cache word
            movq rax, (runtime::check_class_var);
            call rax;
        };
        self.vm_store_r15(GP::Rax);
        self.fetch_and_dispatch();
        label
    }

    ///
    /// Store class variable
    ///
    /// ~~~text
    /// +---+---+---+---++---+---+---+---+
    /// | name  |val| op||     cache     |
    /// +---+---+---+---++---+---+---+---+
    ///    rdi   r15
    /// ~~~
    /// - name: name of the class variable (IdentId)
    /// - val: source slot (Value)
    /// - cache: the site's cache word
    ///
    pub(super) fn vm_store_cvar(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch2();
        self.vm_get_slot_value(GP::R15);
        monoasm! { &mut self.jit,
            movl rdx, rdi; // name: IdentId
            movq rdi, rbx; // &mut Executor
            movq rsi, r12; // &mut Globals
            movq rcx, r15;  // dst: Value
            lea r8, [r13 + (CACHE)]; // &mut cache word
            movq rax, (runtime::set_class_var);
            call rax;
        };
        self.vm_handle_error();
        self.fetch_and_dispatch();
        label
    }

    ///
    /// Load global variable
    ///
    /// ~~~text
    /// +---+---+---+---++---+---+---+---+
    /// | name  |dst| op||     cache     |
    /// +---+---+---+---++---+---+---+---+
    /// ~~~
    /// - name: name of the global variable (IdentId)
    /// - dst: destination slot (SlotId)
    /// - cache: the site's cache word (`GvarTable::get_cached`)
    ///
    pub(super) fn vm_load_gvar(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch2();
        monoasm! { &mut self.jit,
            movl rdx, rdi; // name: IdentId
            movq rdi, rbx; // &mut Executor
            movq rsi, r12; // &mut Globals
            lea rcx, [r13 + (CACHE)]; // &mut cache word
            movq rax, (runtime::get_global_var);
            call rax;
        };
        self.vm_store_r15(GP::Rax);
        self.fetch_and_dispatch();
        label
    }

    ///
    /// Store global variable
    ///
    /// ~~~text
    /// +---+---+---+---++---+---+---+---+
    /// | name  |val| op||     cache     |
    /// +---+---+---+---++---+---+---+---+
    /// ~~~
    /// - name: name of the global variable (IdentId)
    /// - val: source slot (Value)
    /// - cache: the site's cache word
    ///
    pub(super) fn vm_store_gvar(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        self.fetch2();
        self.vm_get_slot_value(GP::R15);
        monoasm! { &mut self.jit,
            movl rdx, rdi;  // name: IdentId
            movq rdi, rbx;  // &mut Executor
            movq rsi, r12;  // &mut Globals
            movq rcx, r15;  // val: Value
            lea r8, [r13 + (CACHE)]; // &mut cache word
            movq rax, (runtime::set_global_var);
            call rax;
        };
        self.vm_handle_error();
        self.fetch_and_dispatch();
        label
    }

    /// Alias global variable.
    ///
    /// ~~~text
    /// +---+---+---+---++---+---+---+---+
    /// | op| 0 |  new  ||      old      |
    /// +---+---+---+---++---+---+---+---+
    /// ~~~
    ///
    /// `new` and `old` are both [`IdentId`]s. `new` lives in the
    /// `op1_l` slot of the primary instruction word; `old` lives in the
    /// extension u32 right after it.
    pub(super) fn vm_alias_gvar(&mut self) -> CodePtr {
        let label = self.jit.get_current_address();
        monoasm! { &mut self.jit,
            movl rdx, [r13 - 16];   // rdx <- new (op1_l)
            movl rcx, [r13 - 8];    // rcx <- old (extension u32)
            movq rdi, rbx;          // &mut Executor
            movq rsi, r12;          // &mut Globals
            movq rax, (runtime::alias_global_var);
            call rax;
        };
        self.vm_handle_error();
        self.fetch_and_dispatch();
        label
    }

    /// Load dynamic local variable
    ///
    /// ~~~text
    /// +---+---+---+---++---+---+---+---+
    /// |out|src|dst|op ||       |       |
    /// +---+---+---+---++---+---+---+---+
    ///  rsi rdi r15
    ///
    /// dst: destination slot (SlotId)
    /// src: source slot (SlotId)
    /// out: source outer level
    /// ~~~
    pub(super) fn vm_load_dvar(&mut self) -> CodePtr {
        // r15: dst
        // rdi: src
        // rsi: src outer
        let label = self.jit.get_current_address();
        let loop_ = self.jit.label();
        let loop_exit = self.jit.label();
        let raise = self.entry_raise();
        self.fetch3();
        monoasm! { &mut self.jit,
            movq rax, [r14];
        loop_:
            subq rsi, 1;
            jz   loop_exit;
            movq rax, [rax];
            jmp  loop_;
        loop_exit:
            negq rdi;
            testq rax, rax;
            jz   raise;
            movq rax, [rax + rdi * 8 - (LFP_SELF)];
        };
        self.vm_store_r15(GP::Rax);
        self.fetch_and_dispatch();
        label
    }

    /// Store dynamic local variable
    ///
    /// ~~~text
    /// +---+---+---+---++---+---+---+---+
    /// | op|dst|out|src||       |       |
    /// +---+---+---+---++---+---+---+---+
    ///
    /// dst: destination register
    /// out: destination outer level
    /// src: source register
    /// ~~~
    pub(super) fn vm_store_dvar(&mut self) -> CodePtr {
        // r15: dst reg
        // rdi: dst outer
        // rsi: src
        let label = self.jit.get_current_address();
        let loop_ = self.jit.label();
        let loop_exit = self.jit.label();
        self.fetch3();
        monoasm! { &mut self.jit,
            movq rax, [r14];
        loop_:
            subq rdi, 1;
            jz   loop_exit;
            movq rax, [rax];
            jmp  loop_;
        loop_exit:
            negq rsi;
            negq r15;
            movq rdi, [r14 + rsi * 8 - (LFP_SELF)];
            movq [rax + r15 * 8 - (LFP_SELF)], rdi;
        };
        self.fetch_and_dispatch();
        label
    }
}
