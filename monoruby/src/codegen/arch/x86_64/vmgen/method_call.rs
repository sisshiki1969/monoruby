use super::*;

use crate::bytecode::OPCODE_SUB_POLY;
use crate::bytecode::layout::{
    IC_CLASS, IC_FUNCID, IC_VERSION, SEND_ARG, SEND_CALLSITE_ID, SEND_POS_NUM, SEND_RECV, SEND_RET,
};

// The send instruction's fields and its inline cache, as byte offsets from
// `r13`, which points one instruction past the send (`bytecode::layout`).
const CALLSITE_ID: i64 = (SEND_CALLSITE_ID - BC_SIZE) as i64;
const RET_REG: i64 = (SEND_RET - BC_SIZE) as i64;
const POS_NUM: i64 = (SEND_POS_NUM - BC_SIZE) as i64;
const ARG_REG: i64 = (SEND_ARG - BC_SIZE) as i64;
const RECV_REG: i64 = (SEND_RECV - BC_SIZE) as i64;
const CACHED_FUNCID: i64 = (IC_FUNCID - BC_SIZE) as i64;
const CACHED_CLASS: i64 = (IC_CLASS - BC_SIZE) as i64;
const CACHED_VERSION: i64 = (IC_VERSION - BC_SIZE) as i64;

impl Codegen {
    ///
    /// Call Method
    ///
    /// ~~~text
    /// MethodCall
    /// 0   2   4   6    8   10  12  14
    /// +---+---+---+---++---+---+---+---+
    /// |callid |ret| op||pos|arg|rcv|   |
    /// +---+---+---+---++---+---+---+---+
    /// InlineCache
    /// 16  18  20  22   24  26  28  30
    /// +---+---+---+---++---+---+---+---+
    /// |  fid  |   | op|| class |version|
    /// +---+---+---+---++---+---+---+---+
    ///
    /// operands
    /// ret:  return register
    /// callid:   call site id
    /// rcv:  receiver register
    /// arg:  the start of argument registers
    /// len:  the number of argument registers
    ///
    /// inline method cache
    /// class:    a class of the receiver
    /// version:  class version
    /// fid:      FuncId
    /// ~~~
    pub(super) fn vm_send(&mut self, is_simple: bool) -> CodePtr {
        let label = self.jit.get_current_address();
        let exec = self.jit.label();
        let done = self.jit.label();
        let slow_path1 = self.jit.label();
        let slow_path2 = self.jit.label();
        let method_missing = self.jit.label();
        let class_version = self.class_version_label();
        let get_class = self.get_class.clone();
        let ic_class = self.jit.label();
        // No call-site GC/preempt poll here: the callee entry (`vm_init` /
        // JIT `InitMethod`) polls on every invocation, which covers all
        // Ruby-level callees; native callees are bounded between the
        // caller's loop-edge/entry polls. Only the stack check stays.
        self.vm_check_stack();
        self.push_cont_frame();
        monoasm! { &mut self.jit,
            // set self (= receiver)
            movzxw rdi, [r13 + (RECV_REG)];
        };
        // rdi: receiver: Value
        self.vm_get_slot_value(GP::Rdi);
        monoasm! { &mut self.jit,
            movq [rsp - (RSP_LOCAL_FRAME + LFP_SELF)], rdi;
            call get_class;
            movq rcx, rdi;
            movl r15, rax;
            // Representation refinement (see `BIGNUM_CLASS`): the cache tag
            // of a heap Integer is the Bignum tag, as `runtime::find_method`
            // records it, so fixnums and Bignums miss each other's entries.
            cmpl r15, (INTEGER_CLASS.u32());
            jne  ic_class;
            testq rdi, 0b1;
            jnz  ic_class;
            movl r15, (BIGNUM_CLASS.u32());
        ic_class:
            // r15: class of receiver: ClassId
            cmpl r15, [r13 + (CACHED_CLASS)];
            jne  slow_path1;
            movl rdi, [r13 + (CACHED_VERSION)];
            cmpl rdi, [rip + class_version];
            jne  slow_path2;
        exec:
            movl rdx, [r13 + (CACHED_FUNCID)];
            testq rdx, rdx;
            jeq  method_missing;
        };
        self.get_func_data();
        self.set_method_outer();
        self.vm_call(is_simple);
        monoasm! { &mut self.jit,
        done:
        };
        self.pop_cont_frame();
        self.vm_handle_error_no_reload();
        self.vm_store_rdi(GP::Rax);
        self.fetch_and_dispatch();

        self.slow_path(&exec, &slow_path1, &slow_path2);

        self.jit.select_page(1);
        monoasm! { &mut self.jit,
        method_missing:
            movq rdi, rbx;
            movq rsi, r12;
            movq rdx, rcx;
            movq rcx, r14;
            movl r8, [r13 + (CALLSITE_ID)];
            movq rax, (runtime::invoke_method_missing);
            call rax;
        };
        // `method_missing` may turn the block literal passed here into a
        // Proc (`def method_missing(*, &b)`), which moves this frame to the
        // heap. The invoker hands r14 back as it found it (callee-saved),
        // so it still points at the abandoned stack copy: reload it from
        // the cfp, as a regular call's `pop_frame` does.
        self.restore_lfp();
        monoasm! { &mut self.jit,
            jmp  done;
        };
        self.jit.select_page(0);

        label
    }

    /// Yield
    ///
    /// ~~~text
    /// Yield
    /// 0   2   4   6    8   10  12  14
    /// +---+---+---+---++---+---+---+---+
    /// |callid |ret| op||  fid  |   -   |
    /// +---+---+---+---++---+---+---+---+
    /// InlineCache
    /// 16  18  20  22   24  26  28  30
    /// +---+---+---+---++---+---+---+---+
    /// |pos|arg|rcv| op|| class |version|
    /// +---+---+---+---++---+---+---+---+
    /// ~~~
    pub(super) fn vm_yield(&mut self, is_simple: bool) -> CodePtr {
        let label = self.jit.get_current_address();
        let symbol = self.jit.label();
        let done = self.jit.label();
        // Stack check only — the block body's entry poll (`vm_init` / JIT
        // `InitMethod`) fires on every yield, so no call-site poll is needed.
        self.vm_check_stack();
        // A Proc or the block literal of a caller is resolved in machine
        // code (`yield_block`); the helper is for the rest, and for the
        // errors.
        let yield_block = self.yield_block.clone();
        let slow = self.jit.label();
        let resolved = self.jit.label();
        monoasm! { &mut self.jit,
            call yield_block;
            testq rax, rax;
            jz   slow;
        resolved:
        }
        self.jit.select_page(1);
        self.jit.bind_label(slow);
        self.get_proc_data();
        self.vm_handle_error_no_reload();
        monoasm! { &mut self.jit,
            jmp  resolved;
        }
        self.jit.select_page(0);
        // rax: outer, rdx: FuncId
        // `&:sym` answers no FuncId, the symbol's frame in rax: the named
        // method is called straight from this frame, with no block frame
        // between (`yield_symbol_proc`).
        monoasm! { &mut self.jit,
            testq rdx, rdx;
            jeq  symbol;
        }
        self.get_func_data();
        // rax: outer, r15: &FuncData
        self.push_cont_frame();
        self.set_block_self_outer();
        self.vm_call(is_simple);
        self.pop_cont_frame();
        monoasm! { &mut self.jit,
        done:
        }
        self.vm_handle_error_no_reload();
        self.vm_store_rdi(GP::Rax);
        self.fetch_and_dispatch();

        self.jit.select_page(1);
        monoasm! { &mut self.jit,
        symbol:
            movq r8, rax;                   // outer: the symbol's frame
            movq rdi, rbx;
            movq rsi, r12;
            movl rdx, [r13 + (CALLSITE_ID)];
            movq rcx, r14;
            movq rax, (runtime::yield_symbol_proc);
            call rax;
            // The named method runs with this frame as its caller, so it may
            // have moved the frame to the heap (`binding` / `eval`).
            movq r14, [rbp - (BP_CFP + CFP_LFP)];
            // What `pop_cont_frame` leaves behind: the ret slot in rdi,
            // r13 past the 2-unit instruction (it enters one unit in).
            movzxw rdi, [r13 + (RET_REG)];
            addq r13, 16;
            jmp  done;
        }
        self.jit.select_page(0);
        label
    }

    ///
    /// Preparation for call.
    ///
    /// ### in
    /// - r13: pc
    ///
    /// ### out
    /// - r8: CallSiteId
    /// - r9: pos_num
    /// - rdx: *const args
    ///
    fn call_prep(&mut self) {
        monoasm! { &mut self.jit,
            movl r8, [r13 + (CALLSITE_ID)]; // r8 <- CallSiteId
        }
    }

    /// Save the caller's pc in the cont-frame slot (CFP+24 of the
    /// callee frame). The stored value is the *call-site* pc: at
    /// dispatch r13 points one unit past the send's first bytecode
    /// unit (sends are 2-unit / 32-byte instructions), so normalize
    /// by 16. Readers (`Cfp::caller_pc_slot` consumers) and the
    /// aarch64 backend share this call-site convention.
    fn push_cont_frame(&mut self) {
        monoasm! { &mut self.jit,
            subq  rsp, 8;
            pushq r13;
            subq  [rsp], 16;
        };
    }

    fn pop_cont_frame(&mut self) {
        // The slot holds the call-site pc; the send's ret-reg operand
        // lives in its first unit, one unit below the old r13 position.
        const RET_REG_FROM_CALLSITE: i64 = RET_REG + 16;
        monoasm! { &mut self.jit,
            popq r13;   // pop pc (call-site)
            addq rsp, 8;
            movzxw rdi, [r13 + (RET_REG_FROM_CALLSITE)];  // rdi <- :1
            // advance past the 2-unit send
            addq r13, 32;
        };
    }

    ///
    /// Call
    ///
    /// ### in
    /// - r13: pc
    /// - r15: &FuncData
    ///
    fn vm_call(
        &mut self,
        // The call site has no keyword arguments, no splat arguments, no hash splat arguments, and no block argument.
        is_simple: bool,
    ) {
        monoasm! { &mut self.jit,
            // set meta
            movq rax, [r15 + (FUNCDATA_META)];
            movq [rsp - (RSP_LOCAL_FRAME + LFP_META)], rax;
            // SVAR: zero-fill so the GC mark walker stays sound.
            // Lazy `$~` allocation writes SVAR on first MatchData.
            movq [rsp - (RSP_LOCAL_FRAME + LFP_SVAR)], 0;
        }
        monoasm! { &mut self.jit,
            movzxw r9, [r13 + (POS_NUM)];
            movzxw rdx, [r13 + (ARG_REG)];
        }
        self.vm_get_slot_addr(GP::Rdx);
        if is_simple {
            // if callee is "simple" (has no optional parameter, no rest parameter, no keyword parameters,
            // no keyword rest parameter), no single arg expansion, and req == pos_num == req_opt,
            // we can optimize this.
            let generic = self.jit.label();
            let exit = self.jit.label();
            let loop_ = self.jit.label();
            //let opt = self.jit.label();
            // rax: Meta
            // r9: number of positional arguments passed to callee
            // rdx: *const args
            //self.guard_simple_call(GP::Rax, GP::R9, GP::Rdx, opt, generic);
            monoasm! { &mut self.jit,
            //opt:
                // check Meta. if !is_simple || is_block_style, go to generic.
                shrq rax, 56;
                testq rax, 0b1_0000;
                jz  generic;
                cmpw r9, [r15 + (FUNCDATA_MIN)];
                jne  generic;
                movq [rsp - (RSP_LOCAL_FRAME + LFP_BLOCK)], 0;
                // rdx : *args
                // r9 : len
                testq r9, r9;
                jeq  exit;
                negq r9;
            loop_:
                movq rax, [rdx + r9 * 8 + 8];
                movq [rsp + r9 * 8 - (RSP_LOCAL_FRAME + LFP_SELF)], rax;
                addq r9, 1;
                jne  loop_;
            exit:
            };
            self.jit.select_page(1);
            self.jit.bind_label(generic);
            self.vm_bind_inline(&exit);
            self.call_prep();
            self.generic_handle_arguments(runtime::vm_handle_arguments);
            self.vm_handle_error_no_reload();
            monoasm! { &mut self.jit,
                jmp exit;
            }
            self.jit.select_page(0);
        } else {
            self.call_prep();
            self.generic_handle_arguments(runtime::vm_handle_arguments);
            self.vm_handle_error_no_reload();
        }
        self.call_funcdata();
    }

    ///
    /// The second in-line binding of a call site that passes positional
    /// arguments only, for the callees the first one (required
    /// parameters only, as many values) leaves out. Falls through to
    /// the runtime binder for everything else.
    ///
    /// - A method or a native function with optional parameters, keyword
    ///   parameters that all have a default, or a `&block` parameter
    ///   (`FuncData::inl_min`): the values passed, and `None` in the
    ///   optional and keyword slots after them — what the callee's
    ///   prologue (a native function's argument reader) takes for "not
    ///   given".
    /// - A block with required parameters only that is handed another
    ///   count of values: the values that fit, nil for the parameters
    ///   left over. Not a lone value to a block with several parameters,
    ///   which may be an Array to spread, and not a call with no value.
    ///
    /// ### in
    /// - rax: the `kind` byte of the callee's `Meta`
    /// - r9: number of positional arguments
    /// - rdx: *const args
    /// - r15: &FuncData
    ///
    /// ### destroy
    /// - rax, rdi, rsi, r9
    ///
    fn vm_bind_inline(&mut self, exit: &DestLabel) {
        let block = self.jit.label();
        let block_ok = self.jit.label();
        let block_clamped = self.jit.label();
        let runtime = self.jit.label();
        let exit = exit.clone();
        let copy = |this: &mut Self, fill: u64| {
            let loop_ = this.jit.label();
            let fill_loop = this.jit.label();
            let fill_head = this.jit.label();
            monoasm! { &mut this.jit,
                // r9: the number of values to copy
                // rdi: the last slot to fill
                movq [rsp - (RSP_LOCAL_FRAME + LFP_BLOCK)], 0;
                negq rdi;
                movq rsi, r9;
                negq rsi;
                testq r9, r9;
                jeq  fill_head;
                negq r9;
            loop_:
                movq rax, [rdx + r9 * 8 + 8];
                movq [rsp + r9 * 8 - (RSP_LOCAL_FRAME + LFP_SELF)], rax;
                addq r9, 1;
                jne  loop_;
            fill_head:
                cmpq rsi, rdi;
                jeq  exit;
            fill_loop:
                subq rsi, 1;
                movq [rsp + rsi * 8 - (RSP_LOCAL_FRAME + LFP_SELF)], (fill);
                cmpq rsi, rdi;
                jne  fill_loop;
                jmp  exit;
            }
        };
        monoasm! { &mut self.jit,
            cmpw r9, [r15 + (FUNCDATA_INL_MIN)];
            jb   block;
            cmpw r9, [r15 + (FUNCDATA_MAX)];
            ja   runtime;
            movzxw rdi, [r15 + (FUNCDATA_INL_FILL)];
        }
        copy(self, 0);
        monoasm! { &mut self.jit,
        block:
            andq rax, 0b1_0100;
            cmpq rax, 0b1_0100;
            jne  runtime;
            testq r9, r9;
            jeq  runtime;
            movzxw rdi, [r15 + (FUNCDATA_MIN)];
            cmpq r9, 1;
            jne  block_ok;
            cmpq rdi, 1;
            ja   runtime;
        block_ok:
            cmpq r9, rdi;
            jbe  block_clamped;
            movq r9, rdi;
        block_clamped:
        }
        copy(self, NIL_VALUE);
        monoasm! { &mut self.jit,
        runtime:
        }
    }

    ///
    /// Generate slow path.
    ///
    /// When the receiver class is cached **and** the receiver class is different from the cached class,
    /// opcode_sub is set to 1.
    ///
    /// ### in
    /// - r15: ClassId of receiver
    /// - rcx: receiver: Value
    ///
    /// ### destroy
    /// - caller save registers
    ///
    fn slow_path(&mut self, exec: &DestLabel, slow_path1: &DestLabel, slow_path2: &DestLabel) {
        self.jit.select_page(1);
        monoasm!( &mut self.jit,
            // receiver mismatch
        slow_path1:
            movl rax, [r13 + (CACHED_FUNCID)];
            testq rax, rax;
            // if receiver class was not cached, go to slow_path2.
            je   slow_path2;
            // if the receiver class was different from cached class
            orb  [r13 + (OPCODE_SUB)], (OPCODE_SUB_POLY as i8);
            // version mismatch
        slow_path2:
            subq rsp, 1016;
            pushq rcx;
            movq rdi, rbx;
            movq rsi, r12;
            movl rdx, [r13 + (CALLSITE_ID)];  // CallSiteId
            movq rax, (runtime::find_method);
            // rax <- (ClassId to tag the cache with) << 32 | FuncId
            // (0 = method_missing). The tag differs from r15's
            // get_class result for a bool receiver whose method is not
            // unified across TrueClass/FalseClass (#713).
            call rax;
            movq r15, rax;
            shrq r15, 32;
            movl rax, rax;
            popq rcx;
            addq rsp, 1016;
        );
        //self.vm_handle_error();
        self.save_cache();
        monoasm!( &mut self.jit,
            jmp exec;
        );
        self.jit.select_page(0);
    }

    ///
    /// Save inline method cache.
    ///
    /// ### in
    /// - rax: FuncId
    /// - r15: ClassId to tag the cache with (the receiver's IC class,
    ///   or the real class for a bool receiver with a non-unified
    ///   method — see `runtime::find_method`)
    ///
    fn save_cache(&mut self) {
        let class_version = self.class_version_label();
        monoasm!( &mut self.jit,
            movl [r13 + (CACHED_FUNCID)], rax;    // FuncId
            movl [r13 + (CACHED_CLASS)], r15;    // ClassId of receiver
            movl rdi, [rip + class_version];
            movl [r13 + (CACHED_VERSION)], rdi;    // class_version
        );
    }
}

