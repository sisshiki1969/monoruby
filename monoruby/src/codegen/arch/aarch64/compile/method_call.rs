use super::*;
use monoasm_macro::monoasm_arm64;

// ---- Object#send inline symbol cache (aarch64 twin of the x86_64 copy in
// arch/x86_64/compile/method_call.rs; the two files are arch-selected so the
// duplicate definitions never collide) ----------------------------------------
const CACHE_SIZE: usize = 4;
const CACHE_METHOD: usize = std::mem::offset_of!(CacheEntry, method);
const CACHE_FID: usize = std::mem::offset_of!(CacheEntry, fid);
const CACHE_COUNTER: usize = std::mem::offset_of!(CacheEntry, counter);

#[repr(C)]
struct CacheEntry {
    method: Option<IdentId>,
    fid: Option<FuncId>,
    counter: usize,
}

#[repr(C)]
struct Cache([CacheEntry; CACHE_SIZE]);

extern "C" fn no_method_name(vm: &mut Executor) -> Option<Value> {
    let err = MonorubyErr::argumenterr("no method name given");
    vm.set_error(err);
    None
}

/// The arity error of an inlined `send` / `Method#call` whose callee
/// `callee` is a simple iseq: raised from the callee's frame, as CRuby
/// raises it, so the backtrace starts at the callee's `def` line.
extern "C" fn wrong_number_of_arg(
    vm: &mut Executor,
    globals: &Globals,
    expected: usize,
    given: usize,
    callee: FuncId,
) -> Option<Value> {
    let mut err = MonorubyErr::wrong_number_of_arg(expected, given);
    err.push_callee_trace(&globals.store, callee);
    vm.set_error(err);
    None
}

extern "C" fn find(
    vm: &mut Executor,
    globals: &mut Globals,
    recv: Value,
    func_name: IdentId,
) -> Option<FuncId> {
    // The inlined `send` has no frame of its own: the frame running is
    // the one that wrote it, whose refinements `send` honours. Not
    // `find_method_at_site`: `send(:new)` is `Class#new` the method, not
    // the `new` of a call site (`Store::site_target`).
    let set = vm.site_refinements(globals);
    vm.find_method_in(globals, recv, func_name, true, set)
        .map_err(|err| vm.set_error(err))
        .ok()
}

impl Codegen {
    /// Invalidate the `Object#send` symbol cache when the global class version
    /// moved (a method was (re)defined). aarch64 twin of x86
    /// `check_version_with_cache`: no RIP-relative addressing (bake the data
    /// addresses) and no `select_page` (the clear block is laid out inline).
    /// Does not deopt — it zeroes the 4 cache entries' `method`/`fid` words so a
    /// stale `IdentId -> FuncId` binding can't survive a redefinition.
    ///
    /// Call `method_missing` for a call site whose method does not exist,
    /// through the same runtime helper the VM uses. x86 twin:
    /// `method_missing_call`; the reasoning is in
    /// `JitContext::compile_method_missing`.
    ///
    /// ### out
    /// - x0: the call's result
    ///
    pub(crate) fn method_missing_call(
        &mut self,
        recv: SlotId,
        callid: CallSiteId,
        using_fpr: UsingFpr,
        error: &DestLabel,
    ) {
        let lfp = GP::R14.a64().0;
        self.emit_fpr_save(using_fpr, false);
        monoasm_arm64!(&mut self.jit,
            mov x0, x19;                       // vm
            mov x1, x20;                       // globals
        );
        self.a64_frame_load(2, lfp, conv(recv) as u32); // x2 = receiver
        self.a64_lfp_into(3); // this frame's LFP
        monoasm_arm64!(&mut self.jit,
            mov x4, (callid.get() as u64);     // CallSiteId
            str x30, [sp, #-16]!;
            mov x9, (crate::codegen::runtime::invoke_method_missing as *const () as u64);
            blr x9;                            // x0 = Option<Value>
            ldr x30, [sp], #16;
            // `method_missing` may have moved this frame to the heap (a
            // block literal turned into a Proc): reload the LFP from the
            // cfp, as `pop_frame` does after a regular call.
            ldur x22, [x29, #(-((BP_CFP + CFP_LFP) as i32))];
        );
        self.emit_fpr_restore(using_fpr, false);
        self.emit_handle_error(error);
    }

    /// x86 twin: `set_method_missing_call`.
    pub(crate) fn set_method_missing_call(&mut self, style: MethodMissingStyle) {
        let word = MethodMissingCall::plain_word(style);
        monoasm_arm64!(&mut self.jit,
            mov x10, (word as u64);
            str w10, [x19, #(EXECUTOR_METHOD_MISSING_CALL as u32)];
        );
    }

    ///
    /// Look the class with the id in x0 up in the table at *cache*: go on
    /// with x9 <- its entry, or leave for *miss*. x86 twin:
    /// `probe_class_table`. Clobbers x9-x11.
    ///
    fn probe_class_table(&mut self, cache: u64, miss: &DestLabel) {
        let gv_addr = self
            .jit
            .get_label_address(&self.class_version_label())
            .as_ptr() as u64;
        // The entry of the direct-mapped table the class id selects.
        let ways = crate::codegen::runtime::GENERIC_SEND_CACHE_WAYS as u32;
        monoasm_arm64!(&mut self.jit,
            mov x9, (cache);
            ldr x10, [x9, #(crate::codegen::runtime::GENERIC_SEND_CACHE_MULTIPLIER as u32)];
            mul x10, x10, x0;
            lsr x10, x10, #(crate::codegen::runtime::GENERIC_SEND_INDEX_SHIFT);
            add x9, x9, #(ways);
            add x9, x9, x10, lsl #(crate::codegen::runtime::GENERIC_SEND_WAY_SHIFT);
            ldr w11, [x9];                     // the entry's class
            cmp w0, w11;
        );
        self.jit.bcond_label(monoasm::Cond::Ne, miss);
        monoasm_arm64!(&mut self.jit,
            mov x10, (gv_addr);
            ldr w10, [x10];                    // VM class version
            ldr w11, [x9, #(crate::codegen::runtime::GENERIC_SEND_WAY_VERSION as u32)];
            cmp w10, w11;
        );
        self.jit.bcond_label(monoasm::Cond::Ne, miss);
    }

    /// See `AsmInst::GuardNativeTarget`. x86 twin:
    /// `emit_guard_native_target`; the C call is laid out in line here.
    pub(in crate::codegen::jitgen) fn emit_guard_native_target(
        &mut self,
        bit: u32,
        using_fpr: UsingFpr,
        deopt: &DestLabel,
    ) {
        let r = GP::Rdi.a64().0;
        let f = crate::codegen::runtime::jit_native_target as *const () as u64;
        let gv_addr = self
            .jit
            .get_label_address(&self.class_version_label())
            .as_ptr() as u64;
        let miss = self.jit.label();
        let exit = self.jit.label();
        let deopt = deopt.clone();
        monoasm_arm64!(&mut self.jit,
            mov x9, (0b111);
            and x9, x(r), x9;
            cbnz x9, exit;                     // an immediate
            ldr w9, [x(r), #(RVALUE_OFFSET_CLASS as u32)];
            mov x11, (GLOBALS_NATIVE_TARGETS as u64);
            add x11, x20, x11;                 // x20 = &Globals
            ldr x11, [x11];                    // table data ptr
            ldr x11, [x11, x9, lsl #3];        // the class's `NativeTargets`
            mov x10, (gv_addr);
            ldr w10, [x10];                    // VM class version
            cmp w11, w10;
        );
        self.jit.bcond_label(monoasm::Cond::Ne, &miss);
        monoasm_arm64!(&mut self.jit,
            tbnz x11, #(NativeTargets::BITS_SHIFT + bit), exit;
        miss:
            str x(r), [sp, #-16]!;
        );
        self.emit_fpr_save(using_fpr, false);
        monoasm_arm64!(&mut self.jit,
            mov x1, x(r);                      // receiver
            mov x0, x20;                       // globals
            mov x2, (bit as u64);
            str x30, [sp, #-16]!;
            mov x9, (f);
            blr x9;                            // x0 = 1, or 0
            ldr x30, [sp], #16;
        );
        self.emit_fpr_restore(using_fpr, false);
        monoasm_arm64!(&mut self.jit,
            ldr x(r), [sp], #16;
            cbz x0, deopt;
        exit:
        );
    }

    /// See `AsmInst::RespondTo`. x86 twin: `emit_respond_to`; the C call is
    /// laid out in line here.
    pub(in crate::codegen::jitgen) fn emit_respond_to(
        &mut self,
        cache: u64,
        name: IdentId,
        include_all: bool,
        using_fpr: UsingFpr,
        deopt: &DestLabel,
    ) {
        let r = GP::Rdi.a64().0;
        let f = crate::codegen::runtime::jit_respond_to as *const () as u64;
        let get_class = self.get_class.clone();
        let miss = self.jit.label();
        let exit = self.jit.label();
        let deopt = deopt.clone();
        monoasm_arm64!(&mut self.jit,
            mov x0, x(r);
            str x30, [sp, #-16]!;
        );
        self.a64_far_branch(&get_class, true); // x0 = receiver's ClassId
        monoasm_arm64!(&mut self.jit,
            ldr x30, [sp], #16;
        );
        self.probe_class_table(cache, &miss);
        monoasm_arm64!(&mut self.jit,
            ldr w0, [x9, #(crate::codegen::runtime::GENERIC_SEND_WAY_FID as u32)];
            b exit;
        miss:
        );
        self.emit_fpr_save(using_fpr, false);
        monoasm_arm64!(&mut self.jit,
            mov x1, x(r);                      // receiver
            mov x0, x20;                       // globals
            mov x2, (cache);
            mov x3, (name.get() as u64);
            mov x4, (include_all as u64);
            str x30, [sp, #-16]!;
            mov x9, (f);
            blr x9;                            // x0 = Option<Value>
            ldr x30, [sp], #16;
        );
        self.emit_fpr_restore(using_fpr, false);
        monoasm_arm64!(&mut self.jit,
            cbz x0, deopt;
        exit:
        );
    }

    ///
    /// The admission test of a generic send. x86 twin:
    /// `emit_guard_send_resolvable`, which carries the full note.
    ///
    pub(in crate::codegen::jitgen) fn emit_guard_send_resolvable(
        &mut self,
        callid: CallSiteId,
        recv: SlotId,
        using_fpr: UsingFpr,
        cache: u64,
        deopt: &DestLabel,
        split: Option<(Box<[FuncId]>, DestLabel)>,
    ) {
        let lfp = GP::R14.a64().0;
        let f = crate::codegen::runtime::jit_generic_send_check as *const () as u64;
        let get_class = self.get_class.clone();
        let miss = self.jit.label();
        let hit = self.jit.label();
        self.a64_frame_load(0, lfp, conv(recv) as u32); // x0 = receiver
        monoasm_arm64!(&mut self.jit,
            str x30, [sp, #-16]!;
        );
        self.a64_far_branch(&get_class, true); // x0 = receiver's ClassId
        monoasm_arm64!(&mut self.jit,
            ldr x30, [sp], #16;
        );
        self.probe_class_table(cache, &miss);
        // A hit: count it, and leave the target for `emit_generic_send`.
        monoasm_arm64!(&mut self.jit,
            ldr w11, [x9, #(crate::codegen::runtime::GENERIC_SEND_WAY_HITS as u32)];
            add w11, w11, #1;
            str w11, [x9, #(crate::codegen::runtime::GENERIC_SEND_WAY_HITS as u32)];
            ldr w0, [x9, #(crate::codegen::runtime::GENERIC_SEND_WAY_FID as u32)];
            mov x10, (cache);
            str w0, [x10, #(crate::codegen::runtime::GENERIC_SEND_CACHE_FID as u32)];
        );
        self.jit.b_label(&hit);
        self.jit.bind_label(miss);
        self.emit_fpr_save(using_fpr, false);
        monoasm_arm64!(&mut self.jit,
            mov x0, x19;                       // vm
            mov x1, x20;                       // globals
            mov x2, (callid.get() as u64);     // CallSiteId
            mov x4, (cache);
        );
        self.a64_frame_load(3, lfp, conv(recv) as u32); // x3 = receiver
        monoasm_arm64!(&mut self.jit,
            str x30, [sp, #-16]!;
            mov x9, (f);
            blr x9;                            // x0 = FuncId, or 0
            ldr x30, [sp], #16;
        );
        self.emit_fpr_restore(using_fpr, false);
        let deopt = deopt.clone();
        monoasm_arm64!(&mut self.jit, cbz x0, deopt;);
        self.jit.bind_label(hit);
        // Either way the admitted target is in w0.
        if let Some((fids, other)) = split {
            let same = self.jit.label();
            for fid in fids {
                monoasm_arm64!(&mut self.jit,
                    mov x10, (fid.get() as u64);
                    cmp w0, w10;
                );
                self.jit.bcond_label(monoasm::Cond::Eq, &same);
            }
            self.jit.b_label(&other);
            self.jit.bind_label(same);
        }
    }

    ///
    /// A send whose target is resolved at run time. x86 twin:
    /// `emit_generic_send`, which carries the full note; the frame build and
    /// the indirect call are `emit_yield`'s, with a method frame (no outer,
    /// `self` = the receiver) in place of a block frame.
    ///
    pub(in crate::codegen::jitgen) fn emit_generic_send(
        &mut self,
        callid: CallSiteId,
        recv: SlotId,
        cache: u64,
        simple_args: Option<(SlotId, usize)>,
        error: &DestLabel,
        evict: AsmEvict,
        pc: BytecodePtr,
    ) {
        let lfp = GP::R14.a64().0;
        let f_args = crate::codegen::runtime::vm_handle_arguments as *const () as u64;
        // The target the admission test left in the cache.
        monoasm_arm64!(&mut self.jit,
            mov x9, (cache);
            ldr w2, [x9, #(crate::codegen::runtime::GENERIC_SEND_CACHE_FID as u32)];
        );
        self.a64_get_func_data_x2(); // x9 = &FuncData (clobbers x10, x11)
        monoasm_arm64!(&mut self.jit, mov x26, x9;);
        // The method frame: no outer, fresh SVAR, no block (the argument
        // binder installs the call site's), self = the receiver, meta.
        self.a64_frame_load(12, lfp, conv(recv) as u32);
        monoasm_arm64!(&mut self.jit,
            mov x13, (0u64);
            sub x11, sp, #((RSP_LOCAL_FRAME + LFP_OUTER) as u32);
            str x13, [x11];
            sub x11, sp, #((RSP_LOCAL_FRAME + LFP_SVAR) as u32);
            str x13, [x11];
            sub x11, sp, #((RSP_LOCAL_FRAME + LFP_BLOCK) as u32);
            str x13, [x11];
            sub x11, sp, #((RSP_LOCAL_FRAME + LFP_SELF) as u32);
            str x12, [x11];
            ldr x10, [x26, #(FUNCDATA_META as u32)];
            sub x11, sp, #((RSP_LOCAL_FRAME + LFP_META) as u32);
            str x10, [x11];
        );
        if let Some((args, pos_num)) = simple_args {
            // A plain positional call site into a simple callee taking
            // exactly that many arguments: copy them into the callee frame
            // (x86 twin: `emit_generic_send`). Anything else binds through
            // the runtime.
            let generic = self.jit.label();
            let exit = self.jit.label();
            monoasm_arm64!(&mut self.jit,
                ldrb w9, [x26, #((FUNCDATA_META + META_KIND) as u32)];
                tbz w9, #(4), generic;
                ldrh w9, [x26, #(FUNCDATA_MIN as u32)];
                cmp w9, #(pos_num as u32);
            );
            self.jit.bcond_label(monoasm::Cond::Ne, &generic);
            monoasm_arm64!(&mut self.jit, sub x13, sp, #(RSP_LOCAL_FRAME as u32););
            for k in 0..pos_num {
                self.a64_frame_load(9, lfp, conv(args + k) as u32);
                self.a64_frame_store(9, 13, (LFP_ARG0 + 8 * k as i32) as u32);
            }
            monoasm_arm64!(&mut self.jit, b exit;);
            self.jit.bind_label(generic);
            self.a64_generic_handle_arguments(f_args, callid);
            self.emit_handle_error(error);
            self.jit.bind_label(exit);
        } else {
            self.a64_generic_handle_arguments(f_args, callid);
            self.emit_handle_error(error);
        }
        // call_funcdata: push the control frame, set the callee LFP/PC, call
        // the entry, restore the caller frame. x3 is the call site's
        // bytecode pointer for a with-pc builtin.
        let pc = pc.as_ptr() as u64;
        monoasm_arm64!(&mut self.jit,
            ldr x10, [x19, #(EXECUTOR_CFP as u32)];
            sub x11, sp, #(RSP_CFP as u32);
            str x10, [x11];
            str x11, [x19, #(EXECUTOR_CFP as u32)];
            sub x22, sp, #(RSP_LOCAL_FRAME as u32);
            sub x10, sp, #((RSP_CFP + CFP_LFP) as u32);
            str x22, [x10];
            mov x3, (pc);
            ldr x21, [x26, #(FUNCDATA_PC as u32)];
            ldr x10, [x26, #(FUNCDATA_CODEPTR as u32)];
            blr x10;                                 // result in x0
        );
        let return_addr = self.jit.get_current_address();
        monoasm_arm64!(&mut self.jit,
            sub x11, sp, #(RSP_CFP as u32);
            ldr x10, [x11];
            str x10, [x19, #(EXECUTOR_CFP as u32)];
            sub x10, x29, #((BP_CFP + CFP_LFP) as u32);
            ldr x22, [x10];
        );
        self.set_deopt_with_return_addr(return_addr, evict);
    }

    ///
    /// Retire the per-call-site symbol cache when its answers no longer
    /// apply: on a class-version change, and on a change of *receiver
    /// class* — the cache maps a name to a `FuncId`, which is only that
    /// class's answer. x86 twin: `check_version_with_cache`, which carries
    /// the full note.
    ///
    fn check_version_with_cache(
        &mut self,
        cache_addr: u64,
        recv: SlotId,
        recv_class: Option<ClassId>,
    ) {
        // Per-callsite version and receiver-class stamps. Heap-leaked (like
        // the wrapper's jit_slot) so their absolute addresses bake into the
        // stub — aarch64 has no RIP-relative addressing, and a fresh
        // JIT-data label is not yet resolved at emit time (only
        // `class_version_label`, allocated at startup, is).
        let cv_addr = Box::into_raw(Box::new(-1i32)) as u64;
        // 0 is never a valid ClassId, so an untouched cache misses.
        let cc_addr = Box::into_raw(Box::new(0i32)) as u64;
        let gv_addr = self
            .jit
            .get_label_address(&self.class_version_label())
            .as_ptr() as u64;
        let get_class = self.get_class.clone();
        let lfp = GP::R14.a64().0;
        let clear = self.jit.label();
        let exit = self.jit.label();
        if let Some(class) = recv_class {
            // Proven by the JIT: no call to read it.
            let class = class.u32() as u64;
            monoasm_arm64!(&mut self.jit,
                mov x13, (class);    // x13: receiver class, kept across the check
            );
        } else {
            self.a64_frame_load(0, lfp, conv(recv) as u32); // x0 = receiver
            monoasm_arm64!(&mut self.jit,
                str x30, [sp, #-16]!;
            );
            self.a64_far_branch(&get_class, true); // x0 = receiver's ClassId
            monoasm_arm64!(&mut self.jit,
                ldr x30, [sp], #16;
                mov x13, x0;             // x13: receiver class, kept across the check
            );
        }
        monoasm_arm64!(&mut self.jit,
            mov x9, (cc_addr);
            ldr w11, [x9];           // cached class stamp
            cmp w13, w11;
        );
        self.jit.bcond_label(monoasm::Cond::Ne, &clear);
        monoasm_arm64!(&mut self.jit,
            mov x9, (gv_addr);
            ldr w10, [x9];           // global class version
            mov x9, (cv_addr);
            ldr w11, [x9];           // cached version stamp
            cmp w10, w11;
        );
        self.jit.bcond_label(monoasm::Cond::Ne, &clear);
        monoasm_arm64!(&mut self.jit, b exit;); // both match -> keep the cache
        self.jit.bind_label(clear);
        monoasm_arm64!(&mut self.jit,
            mov x9, (gv_addr);
            ldr w10, [x9];
            mov x9, (cv_addr);
            str w10, [x9];           // re-stamp the cached version
            mov x9, (cc_addr);
            str w13, [x9];           // re-stamp the cached receiver class
            mov x9, (cache_addr);
            mov x12, #0;
            str x12, [x9];           // zero each entry's method+fid word
            str x12, [x9, #(16)];
            str x12, [x9, #(32)];
            str x12, [x9, #(48)];
        );
        self.jit.bind_label(exit);
    }

    /// Resolve the splat slot to an element base (x10) and length (x9).
    /// On the non-Array branch x11 holds the original value.
    fn object_send_splat_array(&mut self, args: SlotId, not_array: &DestLabel) {
        let lfp = GP::R14.a64().0;
        self.a64_frame_load(11, lfp, conv(args) as u32);
        monoasm_arm64!(&mut self.jit,
            mov x9, #7;
            and x9, x11, x9;
            cbnz x9, not_array;
            ldrb w9, [x11, #(RVALUE_OFFSET_TY as u32)];
            cmp x9, #(ObjTy::ARRAY.get() as u32);
        );
        self.jit.bcond_label(monoasm::Cond::Ne, not_array);
        monoasm_arm64!(&mut self.jit,
            ldr x9, [x11, #(RVALUE_OFFSET_ARY_CAPA as u32)];
            ldr x12, [x11, #(RVALUE_OFFSET_HEAP_LEN as u32)];
            cmp x9, #(ARRAY_INLINE_CAPA as u32);
            csel x9, x12, x9, gt;
            add x10, x11, #(RVALUE_OFFSET_INLINE as u32);
            ldr x12, [x11, #(RVALUE_OFFSET_HEAP_PTR as u32)];
            csel x10, x12, x10, gt;
        );
    }

    /// Extract the name into x11. Even a heap array can be empty.
    fn object_send_splat_arg0(&mut self, args: SlotId, error: &DestLabel) {
        let exit = self.jit.label();
        let nonempty = self.jit.label();
        self.object_send_splat_array(args, &exit);
        monoasm_arm64!(&mut self.jit,
            cbnz x9, nonempty;
            mov x0, x19;
            str x30, [sp, #-16]!;
            mov x9, (no_method_name as *const () as u64);
            blr x9;
            ldr x30, [sp], #16;
            b error;
        );
        self.jit.bind_label(nonempty);
        monoasm_arm64!(&mut self.jit, ldr x11, [x10];);
        self.jit.bind_label(exit);
    }

    /// Twin of x86 `object_send_handle_splat`. Reload after name resolution
    /// and copy ary[1..] only for a simple callee of exactly that arity.
    fn object_send_handle_splat(&mut self, args: SlotId, callid: CallSiteId, error: &DestLabel) {
        let slow = self.jit.label();
        let copy = self.jit.label();
        let done = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            ldrb w9, [x26, #((FUNCDATA_META + META_KIND) as u32)];
            tbz w9, #(4), slow;
        );
        self.object_send_splat_array(args, &slow);
        monoasm_arm64!(&mut self.jit,
            ldrh w11, [x26, #(FUNCDATA_MIN as u32)];
            sub x9, x9, #1;
            cmp x9, x11;
        );
        self.jit.bcond_label(monoasm::Cond::Ne, &slow);
        monoasm_arm64!(&mut self.jit,
            ldrb w9, [x10];
            cmp x9, #(TAG_SYMBOL as u32);
        );
        self.jit.bcond_label(monoasm::Cond::Ne, &slow);
        monoasm_arm64!(&mut self.jit,
            cbz x11, done;
            sub x12, sp, #((RSP_LOCAL_FRAME + LFP_ARG0) as u32);
        );
        self.jit.bind_label(copy.clone());
        monoasm_arm64!(&mut self.jit,
            ldr x9, [x10, #8];
            str x9, [x12];
            add x10, x10, #8;
            sub x12, x12, #8;
            sub x11, x11, #1;
            cbnz x11, copy;
            b done;
        );
        self.jit.bind_label(slow);
        self.a64_generic_handle_arguments(
            crate::runtime::jit_handle_arguments_no_block_for_send_splat as *const () as u64,
            callid,
        );
        self.emit_handle_error(error);
        self.jit.bind_label(done);
    }

    /// Resolve the `send` method name (arg0 in x11: a Symbol or String) to a
    /// FuncId in x0. Twin of x86 `object_send_inner`: an LFU symbol cache
    /// (4 entries) keyed by `IdentId`, promoting hot entries by swapping with
    /// the least-used slot; a miss calls `find`, a non-Symbol arg0 is coerced
    /// via `runtime::object_send_name`. x0 == 0 (None) on error is caught by the caller's
    /// `handle_error`. aarch64: no `select_page`, so the cold blocks are inline;
    /// `csel` replaces `cmovltq`. Regs: x11 IdentId, x12 cur, x13 min, x14/x15/x9
    /// scratch.
    ///
    /// Resolve the `send` target name (x11) to a `FuncId` in x0, through
    /// the per-call-site symbol cache.
    ///
    /// A name that resolves to nothing branches to *missing* rather than
    /// raising: that is a `method_missing` call, which this inline path
    /// cannot build. x86 twin: `object_send_inner`.
    ///
    fn object_send_inner(
        &mut self,
        recv: SlotId,
        callid: CallSiteId,
        cache_addr: u64,
        missing: &DestLabel,
        error: &DestLabel,
    ) {
        let lfp = GP::R14.a64().0;
        let not_symbol = self.jit.label();
        let l1 = self.jit.label();
        let found = self.jit.label();
        let not_found = self.jit.label();
        let loop0 = self.jit.label();
        let exit = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            mov x9, #(0xff);
            and x9, x11, x9;
            cmp x9, #(TAG_SYMBOL as u32);
        );
        self.jit.bcond_label(monoasm::Cond::Ne, &not_symbol);
        monoasm_arm64!(&mut self.jit, lsr x11, x11, #(32);); // untag Symbol -> IdentId
        self.jit.bind_label(l1.clone());
        monoasm_arm64!(&mut self.jit,
            mov x12, (cache_addr);   // cur = &Cache[0]
            mov x13, x12;            // min = &Cache[0]
            ldr w0, [x12, #(CACHE_METHOD as u32)];
            cbz x0, not_found;
            cmp w11, w0;
        );
        self.jit.bcond_label(monoasm::Cond::Eq, &found);
        monoasm_arm64!(&mut self.jit, mov x15, #((CACHE_SIZE - 1) as u64););
        self.jit.bind_label(loop0.clone());
        monoasm_arm64!(&mut self.jit,
            ldr x9, [x12, #(CACHE_COUNTER as u32)];  // cur counter
            ldr x14, [x13, #(CACHE_COUNTER as u32)]; // min counter
            cmp x9, x14;
            csel x13, x12, x13, lt;                  // min tracks the least-used
            add x12, x12, #(16);                     // next entry
            ldr w0, [x12, #(CACHE_METHOD as u32)];
            cbz x0, not_found;
            cmp w11, w0;
        );
        self.jit.bcond_label(monoasm::Cond::Eq, &found);
        monoasm_arm64!(&mut self.jit,
            sub x15, x15, #1;
            cbz x15, not_found;
            b loop0;
        );
        self.jit.bind_label(found.clone());
        monoasm_arm64!(&mut self.jit,
            ldr w0, [x12, #(CACHE_FID as u32)];      // result = fid
            ldr x9, [x12, #(CACHE_COUNTER as u32)];
            add x9, x9, #1;
            str x9, [x12, #(CACHE_COUNTER as u32)];  // bump cur counter
            ldr x14, [x13, #(CACHE_COUNTER as u32)];
            cmp x9, x14;
        );
        self.jit.bcond_label(monoasm::Cond::Le, &exit); // cur <= min -> done
        monoasm_arm64!(&mut self.jit,
            ldr x9, [x12];      ldr x14, [x13];       // swap word0 (method+fid)
            str x14, [x12];     str x9, [x13];
            ldr x9, [x12, #(8)]; ldr x14, [x13, #(8)]; // swap word1 (counter)
            str x14, [x12, #(8)]; str x9, [x13, #(8)];
            b exit;
        );
        self.jit.bind_label(not_found.clone());
        monoasm_arm64!(&mut self.jit,
            stp x11, x12, [sp, #-16]!;                // save IdentId + cur&Cache
            mov x0, x19;                              // vm
            mov x1, x20;                              // globals
        );
        self.a64_frame_load(2, lfp, conv(recv) as u32); // x2 = recv
        monoasm_arm64!(&mut self.jit,
            mov x3, x11;                              // func_name (IdentId)
            str x30, [sp, #-16]!;
            mov x9, (find as *const () as u64);
            blr x9;                                   // x0 = Option<FuncId>
            ldr x30, [sp], #16;
            ldp x11, x12, [sp], #16;
        );
        // None -> not a method: `method_missing`, not an error.
        self.jit.cbz_label(monoasm::GReg(0), missing);
        monoasm_arm64!(&mut self.jit,
            str w0, [x12, #(CACHE_FID as u32)];
            str w11, [x12, #(CACHE_METHOD as u32)];
            mov x9, #1;
            str x9, [x12, #(CACHE_COUNTER as u32)];
            b exit;
        );
        self.jit.bind_label(not_symbol.clone());
        monoasm_arm64!(&mut self.jit,
            mov x0, x19;                              // vm
            mov x1, x20;                              // globals
            mov x2, x11;                              // arg0 value
            mov x3, (callid.get() as u64);            // CallSiteId
        );
        self.a64_lfp_into(4); // caller's lfp
        monoasm_arm64!(&mut self.jit,
            str x30, [sp, #-16]!;
            mov x9, (runtime::object_send_name as *const () as u64);
            blr x9;                                   // x0 = Option<IdentId>
            ldr x30, [sp], #16;
        );
        self.emit_handle_error(error);                // x0 == 0 -> error
        monoasm_arm64!(&mut self.jit,
            mov x11, x0;                              // IdentId = result
            b l1;
        );
        self.jit.bind_label(exit);
    }

    /// C call into a `(vm, globals, caller_lfp, callee_lfp, callid)` argument
    /// marshaller (`jit_handle_arguments_no_block_for_send{,_splat}`). aarch64
    /// twin of x86 `generic_handle_arguments` + `push/pop_stack_offset`: the
    /// callee frame is reserved below sp from the *runtime* callee's
    /// `FUNCDATA_OFS` (held via `x26 = &FuncData`, callee-saved so it survives
    /// the call and the reservation is recomputed to restore sp). Result in x0.
    fn a64_generic_handle_arguments(&mut self, f: u64, callid: CallSiteId) {
        monoasm_arm64!(&mut self.jit,
            mov x0, x19;                              // vm
            mov x1, x20;                              // globals
        );
        self.a64_lfp_into(2); // caller LFP
        monoasm_arm64!(&mut self.jit,
            sub x3, sp, #(RSP_LOCAL_FRAME as u32);    // callee LFP (before reserving)
            mov x4, (callid.get() as u64);            // callid
            str x30, [sp, #-16]!;                     // save LR
            // reserve the callee frame (FUNCDATA_OFS is in 16-byte units).
            ldrh w9, [x26, #(FUNCDATA_OFS as u32)];
            lsl x9, x9, #(4);
            add x9, x9, #(16);
            mov x10, sp;
            sub x10, x10, x9;
            mov sp, x10;
            mov x9, (f);
            blr x9;                                   // x0 = Option<Value>
            // restore sp (recompute the reservation — x26 survives the call).
            ldrh w9, [x26, #(FUNCDATA_OFS as u32)];
            lsl x9, x9, #(4);
            add x9, x9, #(16);
            mov x10, sp;
            add x10, x10, x9;
            mov sp, x10;
            ldr x30, [sp], #16;                       // restore LR
        );
    }

    /// Marshal the forwarded args for a no-splat `send`, splicing out arg0 (the
    /// method name). Twin of x86 `object_send_handle_arguments`. Fast path: a
    /// "simple" iseq callee with matching arity — unrolled copy of the
    /// `pos_num - 1` positionals from `args + 1` into the callee slots. Cold
    /// (inline, no `select_page`): arity mismatch -> `wrong_number_of_arg`;
    /// non-simple callee -> the generic C marshaller. `x26` holds `&FuncData`.
    fn object_send_handle_arguments(
        &mut self,
        args: SlotId,
        pos_num: usize,
        callid: CallSiteId,
        error: &DestLabel,
    ) {
        let lfp = GP::R14.a64().0;
        let not_simple = self.jit.label();
        let arg_error = self.jit.label();
        let exit = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            ldrb w9, [x26, #((FUNCDATA_META + META_KIND) as u32)];
            tbz w9, #(4), not_simple;                 // not a simple iseq -> generic
            ldrh w9, [x26, #(FUNCDATA_MIN as u32)];    // callee min arity
            cmp w9, #((pos_num - 1) as u32);
        );
        self.jit.bcond_label(monoasm::Cond::Ne, &arg_error);
        // fast copy: splice out arg0 (source starts at args + 1).
        monoasm_arm64!(&mut self.jit, sub x13, sp, #(RSP_LOCAL_FRAME as u32);); // callee LFP base
        for k in 0..(pos_num - 1) {
            self.a64_frame_load(9, lfp, conv(args + (k + 1)) as u32);
            self.a64_frame_store(9, 13, (LFP_ARG0 + 8 * k as i32) as u32);
        }
        monoasm_arm64!(&mut self.jit, b exit;);
        // arity mismatch (inline): raise. `wrong_number_of_arg(vm, globals,
        // expected, given, callee)` matches x86: the callee's min arity is what it expects,
        // the call site's count is what it was given.
        self.jit.bind_label(arg_error);
        monoasm_arm64!(&mut self.jit,
            mov x2, x9;                               // expected (callee min arity)
            mov x0, x19;                              // vm
            mov x1, x20;                              // globals
            mov x3, #((pos_num - 1) as u64);          // given
            ldr w4, [x26, #((FUNCDATA_META + META_FUNCID) as u32)]; // callee
            str x30, [sp, #-16]!;
            mov x9, (wrong_number_of_arg as *const () as u64);
            blr x9;
            ldr x30, [sp], #16;
            b error;
        );
        // non-simple callee (inline): the generic C marshaller.
        self.jit.bind_label(not_simple);
        self.a64_generic_handle_arguments(
            crate::runtime::jit_handle_arguments_no_block_for_send as *const () as u64,
            callid,
        );
        self.emit_handle_error(error);
        monoasm_arm64!(&mut self.jit, b exit;);
        self.jit.bind_label(exit);
    }

    /// aarch64 argument transfer for an inlined `Method#call`. Twin of x86
    /// `method_object_call_handle_arguments`: the exact-arity slot copy of
    /// `object_send_handle_arguments` without the leading method-name slot
    /// to skip.
    fn method_object_call_handle_arguments(
        &mut self,
        args: SlotId,
        pos_num: usize,
        callid: CallSiteId,
        error: &DestLabel,
    ) {
        let lfp = GP::R14.a64().0;
        let not_simple = self.jit.label();
        let arg_error = self.jit.label();
        let exit = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            ldrb w9, [x26, #((FUNCDATA_META + META_KIND) as u32)];
            tbz w9, #(4), not_simple;                 // not a simple iseq -> generic
            ldrh w9, [x26, #(FUNCDATA_MIN as u32)];    // callee min arity
            cmp w9, #(pos_num as u32);
        );
        self.jit.bcond_label(monoasm::Cond::Ne, &arg_error);
        monoasm_arm64!(&mut self.jit, sub x13, sp, #(RSP_LOCAL_FRAME as u32););
        for k in 0..pos_num {
            self.a64_frame_load(9, lfp, conv(args + k) as u32);
            self.a64_frame_store(9, 13, (LFP_ARG0 + 8 * k as i32) as u32);
        }
        monoasm_arm64!(&mut self.jit, b exit;);
        self.jit.bind_label(arg_error);
        monoasm_arm64!(&mut self.jit,
            mov x2, x9;                               // expected (callee min arity)
            mov x0, x19;                              // vm
            mov x1, x20;                              // globals
            mov x3, #(pos_num as u64);                // given
            ldr w4, [x26, #((FUNCDATA_META + META_FUNCID) as u32)]; // callee
            str x30, [sp, #-16]!;
            mov x9, (wrong_number_of_arg as *const () as u64);
            blr x9;
            ldr x30, [sp], #16;
            b error;
        );
        self.jit.bind_label(not_simple);
        self.a64_generic_handle_arguments(
            crate::runtime::jit_handle_arguments_no_block_for_method_object as *const () as u64,
            callid,
        );
        self.emit_handle_error(error);
        monoasm_arm64!(&mut self.jit, b exit;);
        self.jit.bind_label(exit);
    }

    /// aarch64 inlined `Method#call`. Twin of x86
    /// `method_object_call_inline`: read the bound `FuncId` and receiver
    /// out of the `MethodInner`, build the callee frame from the resolved
    /// `&FuncData` (x26, callee-saved) and tail into its codeptr. Result in
    /// x0. A `method_missing` proxy Method leaves for
    /// `method_object_call_proxy` and rejoins at `done`.
    pub(crate) fn method_object_call_inline(
        &mut self,
        callid: CallSiteId,
        store: &Store,
        using_fpr: UsingFpr,
        error: &DestLabel,
        call_site_pc: u64,
        evict: AsmEvict,
    ) {
        let CallSiteInfo {
            recv,
            args,
            pos_num,
            block_fid,
            block_arg,
            ..
        } = store[callid];
        let lfp = GP::R14.a64().0;
        let proxy = self.jit.label();
        let done = self.jit.label();

        // Cont mode: the callee's frame gets the call-site pc (#1505).
        self.emit_fpr_save(using_fpr, true);
        self.emit_cont_frame_pc(call_site_pc, None);
        self.a64_frame_load(11, lfp, conv(recv) as u32); // x11 = the Method
        monoasm_arm64!(&mut self.jit,
            ldr w9, [x11, #(METHOD_MM_NAME_OFFSET as u32)];
            cbnz w9, proxy;
            ldr w2, [x11, #(METHOD_FUNC_ID_OFFSET as u32)];
        );
        // `Kernel#binding` refuses a caller that is not a Ruby frame, so
        // it must see `Method#call`'s own frame, which only the builtin
        // pushes (#1665) — likewise `send`, which would forward to it.
        for fid in store.method_call_inline_bails() {
            monoasm_arm64!(&mut self.jit,
                mov x9, (fid.get() as u64);
                cmp w2, w9;
            );
            self.jit.bcond_label(monoasm::Cond::Eq, &proxy);
        }
        self.a64_get_func_data_x2(); // x9 = &FuncData
        monoasm_arm64!(&mut self.jit, mov x26, x9;);
        // callee frame fields: OUTER=0, META from funcdata, SVAR=0, block, SELF.
        monoasm_arm64!(&mut self.jit, mov x9, #0;);
        self.a64_store_x9_below_sp((RSP_LOCAL_FRAME + LFP_OUTER) as u32);
        monoasm_arm64!(&mut self.jit, ldr x9, [x26, #(FUNCDATA_META as u32)];);
        self.a64_store_x9_below_sp((RSP_LOCAL_FRAME + LFP_META) as u32);
        monoasm_arm64!(&mut self.jit, mov x9, #0;);
        self.a64_store_x9_below_sp((RSP_LOCAL_FRAME + LFP_SVAR) as u32);
        self.a64_set_block(block_fid, block_arg);
        self.a64_frame_load(9, lfp, conv(recv) as u32);
        monoasm_arm64!(&mut self.jit,
            ldr x9, [x9, #(METHOD_RECEIVER_OFFSET as u32)];
        );
        self.a64_store_x9_below_sp((RSP_LOCAL_FRAME + LFP_SELF) as u32);
        self.method_object_call_handle_arguments(args, pos_num, callid, error);
        // call the resolved funcdata (x26), the shape object_send_inline uses.
        monoasm_arm64!(&mut self.jit,
            ldr x10, [x19, #(EXECUTOR_CFP as u32)];
            sub x11, sp, #(RSP_CFP as u32);
            str x10, [x11];
            str x11, [x19, #(EXECUTOR_CFP as u32)];
            sub x22, sp, #(RSP_LOCAL_FRAME as u32);       // callee LFP
            sub x10, sp, #((RSP_CFP + CFP_LFP) as u32);
            str x22, [x10];
            sub x3, x21, #(16u32);                        // call-site bc ptr
            ldr x21, [x26, #(FUNCDATA_PC as u32)];
            ldr x10, [x26, #(FUNCDATA_CODEPTR as u32)];
            blr x10;                                       // x0 = result
        );
        // Registered for chain deopt by the generator's `ChainExit`
        // (`AbstractState::inline_call_epilogue`).
        let return_addr = self.jit.get_current_address();
        self.set_deopt_with_return_addr(return_addr, evict);
        monoasm_arm64!(&mut self.jit,
            sub x11, sp, #(RSP_CFP as u32);
            ldr x10, [x11];
            str x10, [x19, #(EXECUTOR_CFP as u32)];
            sub x10, x29, #((BP_CFP + CFP_LFP) as u32);
            ldr x22, [x10];
        );
        self.jit.b_label(&done);

        // There is no cold page on aarch64 (single-page layout), so the
        // proxy path sits inline, branched around.
        self.jit.bind_label(proxy);
        monoasm_arm64!(&mut self.jit,
            mov x0, x19;                              // vm
            mov x1, x20;                              // globals
            mov x2, (callid.get() as u64);            // CallSiteId
        );
        self.a64_lfp_into(3); // caller LFP
        monoasm_arm64!(&mut self.jit,
            str x30, [sp, #-16]!;
            // In a helper that may run Ruby: `Executor::jit_helper_cfp`.
            ldr x10, [x19, #(EXECUTOR_CFP as u32)];
            str x10, [x19, #(EXECUTOR_JIT_HELPER_CFP as u32)];
            mov x9, (crate::codegen::runtime::method_object_call_proxy as *const () as u64);
            blr x9;                                   // x0 = Option<Value>
            str xzr, [x19, #(EXECUTOR_JIT_HELPER_CFP as u32)];
            ldr x30, [sp], #16;
        );

        self.jit.bind_label(done);
        self.emit_fpr_restore(using_fpr, true);
        self.emit_handle_error(error);
    }

    /// aarch64 `Object#send` / `#__send__` inline body. Twin of x86
    /// `object_send_inline`: resolve arg0 (Symbol/String) -> FuncId via the LFU
    /// symbol cache, build the callee frame from the resolved `&FuncData`
    /// (held in x26, callee-saved), marshal the args (splicing out arg0), and
    /// tail into the callee's codeptr. Result in x0. Reached from the shared
    /// `object_send` generator through `ir.inline` once this is registered with
    /// `inline_gen2!`.
    pub(crate) fn object_send_inline(
        &mut self,
        callid: CallSiteId,
        store: &Store,
        using_fpr: UsingFpr,
        error: &DestLabel,
        no_splat: bool,
        call_site_pc: u64,
        evict: AsmEvict,
        recv_class: Option<ClassId>,
    ) {
        let CallSiteInfo {
            recv,
            args,
            pos_num,
            block_fid,
            block_arg,
            ..
        } = store[callid];
        let lfp = GP::R14.a64().0;
        // Per-callsite symbol cache. Heap-leaked (64-byte zeroed region ==
        // size_of::<Cache>()) so its absolute address bakes into the stub; a
        // fresh JIT-data label is not resolved at emit time on aarch64.
        assert_eq!(std::mem::size_of::<Cache>(), 64);
        let cache_addr = Box::into_raw(Box::new([0u64; 8])) as u64;
        // Where an unresolvable name goes: `send` to a method that does
        // not exist is `method_missing`, not an error, and this inline
        // path cannot express that call — see `object_send_missing`.
        let missing = self.jit.label();
        let done = self.jit.label();
        self.check_version_with_cache(cache_addr, recv, recv_class);
        // Cont mode: the callee's frame gets the call-site pc (#1505).
        self.emit_fpr_save(using_fpr, true);
        self.emit_cont_frame_pc(call_site_pc, None);
        // resolve arg0 -> FuncId in x0
        if no_splat {
            // The generator (`builtins::object_send`) declines a site with
            // no argument to take the name from.
            assert!(pos_num >= 1);
            self.a64_frame_load(11, lfp, conv(args) as u32); // x11 = arg0
            self.object_send_inner(recv, callid, cache_addr, &missing, error);
        } else {
            self.object_send_splat_arg0(args, error);
            self.object_send_inner(recv, callid, cache_addr, &missing, error);
        }
        self.emit_handle_error(error);
        // FuncId (x0) -> &FuncData in x26 (callee-saved, survives the arg C-calls
        // and the callee call).
        monoasm_arm64!(&mut self.jit, mov x2, x0;);
        self.a64_get_func_data_x2(); // x9 = &FuncData
        monoasm_arm64!(&mut self.jit, mov x26, x9;);
        // callee frame fields: OUTER=0, META from funcdata, SVAR=0, block, SELF.
        monoasm_arm64!(&mut self.jit, mov x9, #0;);
        self.a64_store_x9_below_sp((RSP_LOCAL_FRAME + LFP_OUTER) as u32);
        monoasm_arm64!(&mut self.jit, ldr x9, [x26, #(FUNCDATA_META as u32)];);
        self.a64_store_x9_below_sp((RSP_LOCAL_FRAME + LFP_META) as u32);
        monoasm_arm64!(&mut self.jit, mov x9, #0;);
        self.a64_store_x9_below_sp((RSP_LOCAL_FRAME + LFP_SVAR) as u32);
        self.a64_set_block(block_fid, block_arg);
        self.a64_frame_load(9, lfp, conv(recv) as u32);
        self.a64_store_x9_below_sp((RSP_LOCAL_FRAME + LFP_SELF) as u32);
        // marshal arguments (splicing out arg0)
        if no_splat {
            self.object_send_handle_arguments(args, pos_num, callid, error);
        } else {
            self.object_send_handle_splat(args, callid, error);
        }
        // call the resolved funcdata (x26): push_frame + set LFP + set PC +
        // blr codeptr + pop_frame (the runtime-codeptr call shape from emit_yield).
        monoasm_arm64!(&mut self.jit,
            ldr x10, [x19, #(EXECUTOR_CFP as u32)];
            sub x11, sp, #(RSP_CFP as u32);
            str x10, [x11];
            str x11, [x19, #(EXECUTOR_CFP as u32)];
            sub x22, sp, #(RSP_LOCAL_FRAME as u32);       // callee LFP
            sub x10, sp, #((RSP_CFP + CFP_LFP) as u32);
            str x22, [x10];
            sub x3, x21, #(16u32);                        // call-site bc ptr (with-pc builtins)
            ldr x21, [x26, #(FUNCDATA_PC as u32)];         // PC <- callee pc
            ldr x10, [x26, #(FUNCDATA_CODEPTR as u32)];
            blr x10;                                       // x0 = result
        );
        // Registered for chain deopt by the generator's `ChainExit`
        // (`AbstractState::inline_call_epilogue`).
        let return_addr = self.jit.get_current_address();
        self.set_deopt_with_return_addr(return_addr, evict);
        monoasm_arm64!(&mut self.jit,
            sub x11, sp, #(RSP_CFP as u32);
            ldr x10, [x11];
            str x10, [x19, #(EXECUTOR_CFP as u32)];
            sub x10, x29, #((BP_CFP + CFP_LFP) as u32);
            ldr x22, [x10];
        );
        self.jit.b_label(&done);

        // The name resolved to nothing: hand the whole call to the
        // general dispatch, which falls back to `method_missing`. There
        // is no cold page on aarch64 (single-page layout), so this sits
        // inline, branched around, and rejoins at `done` with the result
        // in x0 — the same place the inlined call leaves it.
        self.jit.bind_label(missing);
        monoasm_arm64!(&mut self.jit,
            mov x0, x19;                              // vm
            mov x1, x20;                              // globals
            mov x2, (callid.get() as u64);            // CallSiteId
            mov x3, x11;                              // the resolved IdentId
        );
        self.a64_lfp_into(4); // caller LFP
        monoasm_arm64!(&mut self.jit,
            str x30, [sp, #-16]!;
            // In a helper that may run Ruby: `Executor::jit_helper_cfp`.
            ldr x10, [x19, #(EXECUTOR_CFP as u32)];
            str x10, [x19, #(EXECUTOR_JIT_HELPER_CFP as u32)];
            mov x9, (crate::codegen::runtime::object_send_missing as *const () as u64);
            blr x9;                                   // x0 = Option<Value>
            str xzr, [x19, #(EXECUTOR_JIT_HELPER_CFP as u32)];
            ldr x30, [sp], #16;
        );

        self.jit.bind_label(done);
        self.emit_fpr_restore(using_fpr, true);
        self.emit_handle_error(error);
    }

    /// Lower `SetupMethodFrame`: write the callee frame's outer/meta/svar
    /// and block fields at `[sp - (RSP_LOCAL_FRAME + LFP_*)]`. Mirrors x86
    /// `setup_method_frame`.
    pub(super) fn a64_setup_method_frame(
        &mut self,
        meta: Meta,
        outer_lfp: Option<Lfp>,
        block_fid: Option<FuncId>,
        block_arg: Option<SlotId>,
    ) {
        let outer = match outer_lfp {
            Some(lfp) => lfp.as_ptr() as u64,
            None => 0,
        };
        monoasm_arm64!(&mut self.jit, mov x9, (outer););
        self.a64_store_x9_below_sp((RSP_LOCAL_FRAME + LFP_OUTER) as u32);
        monoasm_arm64!(&mut self.jit, mov x9, (meta.get()););
        self.a64_store_x9_below_sp((RSP_LOCAL_FRAME + LFP_META) as u32);
        monoasm_arm64!(&mut self.jit, mov x9, (0u64););
        self.a64_store_x9_below_sp((RSP_LOCAL_FRAME + LFP_SVAR) as u32);
        self.a64_set_block(block_fid, block_arg);
    }

    /// Write the callee frame's block-handler slot. Mirrors x86 `set_block`.
    pub(super) fn a64_set_block(&mut self, block_fid: Option<FuncId>, block_arg: Option<SlotId>) {
        let block_off = (RSP_LOCAL_FRAME + LFP_BLOCK) as u32;
        if let Some(func_id) = block_fid {
            let bh = BlockHandler::from_caller(func_id);
            monoasm_arm64!(&mut self.jit, mov x9, (bh.id()););
        } else if let Some(block) = block_arg {
            let lfp = GP::R14.a64().0;
            let off = block.0 as u32 * 8 + LFP_SELF as u32;
            self.a64_frame_load(9, lfp, off);
        } else {
            monoasm_arm64!(&mut self.jit, mov x9, (0u64););
        }
        self.a64_store_x9_below_sp(block_off);
    }

    /// Lower `SetArguments`: one C call to `jit_generic_set_arguments(vm,
    /// globals, callid, callee_lfp, fid)` which massages the caller's args into
    /// the callee frame. Returns rax==0 (None) on error (followed by a
    /// HandleError in the IR). `offset` (callee frame size, 16-aligned) is
    /// reserved below sp around the call (large frames go through `a64_sp_*`).
    pub(super) fn a64_set_arguments(&mut self, callid: CallSiteId, fid: FuncId, offset: usize) {
        let f = crate::runtime::jit_generic_set_arguments as *const () as u64;
        monoasm_arm64!(&mut self.jit,
            mov x0, x19;                       // vm
            mov x1, x20;                       // globals
            mov x2, (callid.get() as u64);     // callid
            sub x3, sp, #(RSP_LOCAL_FRAME as u32); // callee_lfp (call-site sp)
            mov x4, (fid.get() as u64);        // callee fid
            str x30, [sp, #-16]!;              // save LR
        );
        self.a64_sp_sub(offset as u32);        // reserve callee scratch
        monoasm_arm64!(&mut self.jit,
            mov x9, (f);
            blr x9;
        );
        self.a64_sp_add(offset as u32);
        monoasm_arm64!(&mut self.jit,
            ldr x30, [sp], #16;                // restore LR
        );
    }

    /// Lower `YieldArrayExpand`: block-style binding of the yielded value in
    /// Rdi (x4), or of the arguments before a `*splat` and its operand in
    /// Rdi. aarch64 twin of the x86
    /// `gen_yield_array_expand` — see there for the semantics.
    ///
    /// ### destroy
    /// - x0 (Rax), x1 (Rcx), x2 (Rdx), x9, x10 (+ caller-save where
    ///   something is called)
    pub(in crate::codegen::jitgen) fn gen_yield_array_expand(
        &mut self,
        callid: CallSiteId,
        fid: FuncId,
        fill: &YieldFrameFill,
        offset: usize,
    ) {
        let slow = self.jit.label();
        let done = self.jit.label();
        let ask = self.jit.label();
        let scalar = self.jit.label();
        let spread = self.jit.label();
        let slot = |i: usize| -(LFP_ARG0 + (8 * i) as i32);
        let lead = fill.fill.lead();
        let imm_scalar = fill.fill.lone == Some(true);
        let lfp = GP::R14.a64().0; // x22
        // Where an immediate goes: straight to the scalar fill, or to the
        // question like any other value that is not an Array.
        let packed = if imm_scalar {
            self.jit.label()
        } else {
            ask.clone()
        };
        // Where an Array goes whose elements bind one for one.
        let elements = if fill.spread.is_some() {
            spread.clone()
        } else {
            slow.clone()
        };
        if fill.fill.splat.is_some() {
            // The arguments before the splat, as far as there are
            // parameters for them (they go to no rest: `yield_frame_fill`).
            let reqopt = fill.spread.map_or(0, |to| to.reqopt);
            for i in 0..lead.min(reqopt) {
                self.a64_frame_load(2, lfp, conv(fill.args + i) as u32);
                self.a64_rsp_slot_addr(slot(i), 10);
                monoasm_arm64!(&mut self.jit, str x2, [x10];);
            }
            let empty = if fill.fill.lone_lead() {
                self.jit.label()
            } else {
                elements.clone()
            };
            // x4: the operand of `*splat`. Not an Array: the runtime.
            let plain = self.jit.label();
            monoasm_arm64!(&mut self.jit,
                mov x9, (0b111u64);
                and x9, x4, x9;
                cbnz x9, slow;
                ldrb w9, [x4, #(RVALUE_OFFSET_TY as u32)];
                cmp x9, #(ObjTy::ARRAY.get() as u32);
            );
            self.jit.bcond_label(monoasm::Cond::Ne, &slow);
            monoasm_arm64!(&mut self.jit,
                ldr x0, [x4, #(RVALUE_OFFSET_ARY_CAPA as u32)];
                ldr x9, [x4, #(RVALUE_OFFSET_HEAP_LEN as u32)];
                cmp x0, #(ARRAY_INLINE_CAPA as u32);
                csel x0, x9, x0, gt;
                add x1, x4, #(RVALUE_OFFSET_INLINE as u32);
                ldr x9, [x4, #(RVALUE_OFFSET_HEAP_PTR as u32)];
                csel x1, x9, x1, gt;
                cbz x0, empty;
                // A last element that is a `ruby2_keywords` Hash is
                // keywords in flight: the runtime decides what it becomes.
                sub x9, x0, #(1);
                lsl x9, x9, #(3);
                add x9, x1, x9;
                ldr x2, [x9];
                mov x9, (0b111u64);
                and x9, x2, x9;
                cbnz x9, plain;
                ldrb w9, [x2, #(RVALUE_OFFSET_TY as u32)];
                cmp x9, #(ObjTy::HASH.get() as u32);
            );
            self.jit.bcond_label(monoasm::Cond::Ne, &plain);
            monoasm_arm64!(&mut self.jit,
                ldrb w9, [x2, #((RVALUE_OFFSET_TY + 1) as u32)];
                mov x11, #(HASH_R2K_BIT as u32);
                and x9, x9, x11;
                cbnz x9, slow;
            plain:
            );
            if fill.fill.lone_lead() {
                // Nothing in the splat: `x` is a lone argument.
                monoasm_arm64!(&mut self.jit,
                    b elements;
                empty:
                );
                self.a64_frame_load(4, lfp, conv(fill.args) as u32);
            } else if fill.fill.lone.is_some() {
                // One element stands for itself.
                monoasm_arm64!(&mut self.jit, cmp x0, #(1););
                self.jit.bcond_label(monoasm::Cond::Ne, &elements);
                monoasm_arm64!(&mut self.jit, ldr x4, [x1];);
            } else {
                monoasm_arm64!(&mut self.jit, b elements;);
            }
        }
        if fill.fill.lone.is_some() {
            // An Array before an empty splat: rare, and its elements would
            // go to other parameters than those of the splat.
            let array = if lead == 0 { elements } else { slow.clone() };
            monoasm_arm64!(&mut self.jit,
                mov x9, (0b111u64);
                and x9, x4, x9;
                cmp x9, #(0);
            );
            self.jit.bcond_label(monoasm::Cond::Ne, &packed);
            monoasm_arm64!(&mut self.jit,
                ldrb w9, [x4, #(RVALUE_OFFSET_TY as u32)];
                cmp x9, #(ObjTy::ARRAY.get() as u32);
            );
            self.jit.bcond_label(monoasm::Cond::Ne, &ask);
            monoasm_arm64!(&mut self.jit,
                // len -> x0, data ptr -> x1 (inline vs heap storage select)
                ldr x0, [x4, #(RVALUE_OFFSET_ARY_CAPA as u32)];
                ldr x9, [x4, #(RVALUE_OFFSET_HEAP_LEN as u32)];
                cmp x0, #(ARRAY_INLINE_CAPA as u32);
                csel x0, x9, x0, gt;
                add x1, x4, #(RVALUE_OFFSET_INLINE as u32);
                ldr x9, [x4, #(RVALUE_OFFSET_HEAP_PTR as u32)];
                csel x1, x9, x1, gt;
                b array;
            );
            if imm_scalar {
                self.jit.bind_label(packed);
                self.a64_rsp_slot_addr(slot(fill.value), 10);
                monoasm_arm64!(&mut self.jit,
                    str x4, [x10];
                    b scalar;
                );
            }
            // The value goes into its parameter before the question
            // (`yield_arg_is_scalar(globals, v)`), so nothing has to survive
            // the call; the callee frame is kept clear of it as in
            // `a64_set_arguments`.
            let f = crate::runtime::yield_arg_is_scalar as *const () as u64;
            self.jit.bind_label(ask);
            self.a64_rsp_slot_addr(slot(fill.value), 10);
            monoasm_arm64!(&mut self.jit,
                str x4, [x10];
                mov x0, x20;                       // globals
                mov x1, x4;                        // the value
                str x30, [sp, #-16]!;              // save LR
            );
            self.a64_sp_sub(offset as u32);        // reserve callee scratch
            monoasm_arm64!(&mut self.jit,
                mov x9, (f);
                blr x9;
            );
            self.a64_sp_add(offset as u32);
            monoasm_arm64!(&mut self.jit,
                ldr x30, [sp], #16;                // restore LR
                cmp x0, #(0);
            );
            self.jit.bcond_label(monoasm::Cond::Eq, &slow);
            monoasm_arm64!(&mut self.jit,
            scalar:
                mov x2, #(NIL_VALUE);
            );
            for i in &fill.nil {
                self.a64_rsp_slot_addr(slot(*i), 10);
                monoasm_arm64!(&mut self.jit, str x2, [x10];);
            }
            if !fill.unset.is_empty() {
                monoasm_arm64!(&mut self.jit, mov x2, (0u64););
                for i in &fill.unset {
                    self.a64_rsp_slot_addr(slot(*i), 10);
                    monoasm_arm64!(&mut self.jit, str x2, [x10];);
                }
            }
            if let Some(rest) = fill.rest {
                // An empty Array, with the stack pointer below the frame
                // being built in case the allocation goes to the runtime.
                self.a64_sp_sub(offset as u32);
                self.emit_create_array(SlotId(0), 0);
                self.a64_sp_add(offset as u32);
                self.a64_rsp_slot_addr(slot(rest), 10);
                monoasm_arm64!(&mut self.jit, str x0, [x10];);
            }
            monoasm_arm64!(&mut self.jit,
                mov x0, #(NIL_VALUE);
                b done;
            );
        }
        if let Some(to) = fill.spread {
            self.jit.bind_label(spread);
            self.bind_block_elements(to, lead, offset);
            monoasm_arm64!(&mut self.jit,
                mov x0, #(NIL_VALUE);
                b done;
            );
        }
        self.jit.bind_label(slow);
        self.a64_set_arguments(callid, fid, offset);
        self.jit.bind_label(done);
    }

    /// Bind the elements of an Array (length in x0, first element at x1)
    /// to the parameters of a block from the *lead*th on: aarch64 twin of
    /// the x86 `bind_block_elements`.
    ///
    /// ### destroy
    /// - x0, x1, x2, x9, x10 (+ caller-save for an explicit rest)
    fn bind_block_elements(&mut self, to: SpreadFill, lead: usize, offset: usize) {
        let slot = |i: usize| -(LFP_ARG0 + (8 * i) as i32);
        let fixed = to.reqopt.saturating_sub(lead);
        for i in 0..fixed {
            let short = self.jit.label();
            let store = self.jit.label();
            let missing = if lead + i < to.req { NIL_VALUE } else { 0 };
            monoasm_arm64!(&mut self.jit,
                cmp x0, #(i as u32);
            );
            self.jit.bcond_label(monoasm::Cond::Le, &short);
            monoasm_arm64!(&mut self.jit,
                ldr x2, [x1, #((8 * i) as u32)];
                b store;
            short:
                mov x2, (missing);
            store:
            );
            // x10 <- the parameter; x9 is a64_rsp_slot_addr's scratch.
            self.a64_rsp_slot_addr(slot(lead + i), 10);
            monoasm_arm64!(&mut self.jit, str x2, [x10];);
        }
        match to.rest {
            None => {}
            Some((pos, false)) => {
                self.a64_rsp_slot_addr(slot(pos), 10);
                monoasm_arm64!(&mut self.jit,
                    mov x2, #(NIL_VALUE);
                    str x2, [x10];
                );
            }
            Some((pos, true)) => {
                let f = runtime::splat_rest_array as *const () as u64;
                let empty = self.jit.label();
                let built = self.jit.label();
                monoasm_arm64!(&mut self.jit,
                    cmp x0, #(fixed as u32);
                );
                self.jit.bcond_label(monoasm::Cond::Le, &empty);
                monoasm_arm64!(&mut self.jit,
                    sub x9, x0, #(fixed as u32);
                    add x0, x1, #((8 * fixed) as u32);
                    mov x1, x9;
                    str x30, [sp, #-16]!;              // save LR
                );
                self.a64_sp_sub(offset as u32);
                monoasm_arm64!(&mut self.jit,
                    mov x9, (f);
                    blr x9;
                );
                self.a64_sp_add(offset as u32);
                monoasm_arm64!(&mut self.jit,
                    ldr x30, [sp], #16;                // restore LR
                    b built;
                empty:
                );
                self.a64_sp_sub(offset as u32);
                self.emit_create_array(SlotId(0), 0);
                self.a64_sp_add(offset as u32);
                self.jit.bind_label(built);
                self.a64_rsp_slot_addr(slot(pos), 10);
                monoasm_arm64!(&mut self.jit, str x0, [x10];);
            }
        }
    }

    /// Lower `YieldExpandWindow`: aarch64 twin of the x86
    /// `gen_yield_expand_window` — see there for the semantics. The value
    /// (or the operand of `*splat`) is in Rdi (x4); the parameters are the
    /// frame slots from *dst* down. Every conditional branch that leaves
    /// goes through one local label, so the exit itself is reached by an
    /// unconditional branch.
    ///
    /// ### destroy
    /// - x0 (Rax), x1 (Rcx), x2 (Rdx), x4 (Rdi), x9, x10, x11 (+ caller-save
    ///   where the value is asked about)
    pub(in crate::codegen::jitgen) fn gen_yield_expand_window(
        &mut self,
        dst: SlotId,
        len: usize,
        fill: YieldFill,
        using_fpr: UsingFpr,
        deopt: &DestLabel,
    ) {
        let YieldFill { splat, lone } = fill;
        let lead = fill.lead();
        let done = self.jit.label();
        let miss = self.jit.label();
        let spread = self.jit.label();
        let lfp = GP::R14.a64().0; // x22
        // `dst` descends: parameter `i` sits `i * 8` below `&dst`.
        let off = |i: usize| dst.0 as u32 * 8 + LFP_SELF as u32 + (8 * i) as u32;
        let ask = self.jit.label();
        let scalar = self.jit.label();
        let packed = match lone {
            Some(true) => self.jit.label(),
            _ => ask.clone(),
        };
        if splat.is_some() {
            let plain = self.jit.label();
            let empty = if fill.lone_lead() {
                self.jit.label()
            } else {
                spread.clone()
            };
            monoasm_arm64!(&mut self.jit,
                mov x9, (0b111u64);
                and x9, x4, x9;
                cbnz x9, miss;
                ldrb w9, [x4, #(RVALUE_OFFSET_TY as u32)];
                cmp x9, #(ObjTy::ARRAY.get() as u32);
            );
            self.jit.bcond_label(monoasm::Cond::Ne, &miss);
            monoasm_arm64!(&mut self.jit,
                ldr x0, [x4, #(RVALUE_OFFSET_ARY_CAPA as u32)];
                ldr x9, [x4, #(RVALUE_OFFSET_HEAP_LEN as u32)];
                cmp x0, #(ARRAY_INLINE_CAPA as u32);
                csel x0, x9, x0, gt;
                add x1, x4, #(RVALUE_OFFSET_INLINE as u32);
                ldr x9, [x4, #(RVALUE_OFFSET_HEAP_PTR as u32)];
                csel x1, x9, x1, gt;
                cbz x0, empty;
                // A last element that is a `ruby2_keywords` Hash is
                // keywords in flight: the runtime decides what it becomes.
                sub x9, x0, #(1);
                lsl x9, x9, #(3);
                add x9, x1, x9;
                ldr x2, [x9];
                mov x9, (0b111u64);
                and x9, x2, x9;
                cbnz x9, plain;
                ldrb w9, [x2, #(RVALUE_OFFSET_TY as u32)];
                cmp x9, #(ObjTy::HASH.get() as u32);
            );
            self.jit.bcond_label(monoasm::Cond::Ne, &plain);
            monoasm_arm64!(&mut self.jit,
                ldrb w9, [x2, #((RVALUE_OFFSET_TY + 1) as u32)];
                mov x11, #(HASH_R2K_BIT as u32);
                and x9, x9, x11;
                cbnz x9, miss;
            plain:
            );
            if fill.lone_lead() {
                self.a64_frame_store(3, lfp, off(0));
                monoasm_arm64!(&mut self.jit,
                    b spread;
                empty:
                    // Nothing in the splat: `x` (Rsi, x3) is a lone
                    // argument.
                    mov x4, x3;
                    mov x9, (0b111u64);
                    and x9, x4, x9;
                    cmp x9, #(0);
                );
                self.jit.bcond_label(monoasm::Cond::Ne, &packed);
                monoasm_arm64!(&mut self.jit,
                    ldrb w9, [x4, #(RVALUE_OFFSET_TY as u32)];
                    cmp x9, #(ObjTy::ARRAY.get() as u32);
                );
                self.jit.bcond_label(monoasm::Cond::Ne, &ask);
                monoasm_arm64!(&mut self.jit, b miss;);
            } else if lone.is_some() {
                monoasm_arm64!(&mut self.jit,
                    cmp x0, #(1);
                );
                self.jit.bcond_label(monoasm::Cond::Ne, &spread);
                monoasm_arm64!(&mut self.jit,
                    // One element stands for itself.
                    ldr x4, [x1];
                );
            }
        }
        if lone.is_some() && !fill.lone_lead() {
            monoasm_arm64!(&mut self.jit,
                mov x9, (0b111u64);
                and x9, x4, x9;
                cmp x9, #(0);
            );
            self.jit.bcond_label(monoasm::Cond::Ne, &packed);
            monoasm_arm64!(&mut self.jit,
                ldrb w9, [x4, #(RVALUE_OFFSET_TY as u32)];
                cmp x9, #(ObjTy::ARRAY.get() as u32);
            );
            self.jit.bcond_label(monoasm::Cond::Ne, &ask);
            monoasm_arm64!(&mut self.jit,
                // len -> x0, data ptr -> x1 (inline vs heap storage select)
                ldr x0, [x4, #(RVALUE_OFFSET_ARY_CAPA as u32)];
                ldr x9, [x4, #(RVALUE_OFFSET_HEAP_LEN as u32)];
                cmp x0, #(ARRAY_INLINE_CAPA as u32);
                csel x0, x9, x0, gt;
                add x1, x4, #(RVALUE_OFFSET_INLINE as u32);
                ldr x9, [x4, #(RVALUE_OFFSET_HEAP_PTR as u32)];
                csel x1, x9, x1, gt;
            );
        }
        self.jit.bind_label(spread);
        for i in 0..len.saturating_sub(lead) {
            let fill_nil = self.jit.label();
            let store = self.jit.label();
            monoasm_arm64!(&mut self.jit,
                cmp x0, #(i as u32);
            );
            self.jit.bcond_label(monoasm::Cond::Le, &fill_nil);
            monoasm_arm64!(&mut self.jit,
                ldr x2, [x1, #((8 * i) as u32)];
                b store;
            fill_nil:
                mov x2, #(NIL_VALUE);
            store:
            );
            // x10 is a64_frame_store's scratch.
            self.a64_frame_store(2, lfp, off(lead + i));
        }
        let Some(imm_scalar) = lone else {
            // The elements one for one: nothing else to tell apart.
            monoasm_arm64!(&mut self.jit,
                b done;
            miss:
            );
            self.jit.b_label(deopt);
            self.jit.bind_label(done);
            return;
        };
        monoasm_arm64!(&mut self.jit, b done;);
        if imm_scalar {
            self.jit.bind_label(packed);
            self.a64_frame_store(4, lfp, off(0));
            monoasm_arm64!(&mut self.jit, b scalar;);
        }
        // The value goes into its parameter before the question
        // (`yield_arg_is_scalar(globals, v)`), so nothing has to survive
        // the call but the FP pool, which the exit's write-back reads.
        let f = crate::runtime::yield_arg_is_scalar as *const () as u64;
        self.jit.bind_label(ask);
        self.a64_frame_store(4, lfp, off(0));
        self.emit_fpr_save(using_fpr, false);
        monoasm_arm64!(&mut self.jit,
            mov x0, x20;                       // globals
            mov x1, x4;                        // the value
            str x30, [sp, #-16]!;              // save LR
            mov x9, (f);
            blr x9;
            ldr x30, [sp], #16;                // restore LR
        );
        self.emit_fpr_restore(using_fpr, false);
        monoasm_arm64!(&mut self.jit,
            cbz x0, miss;
        scalar:
            mov x2, #(NIL_VALUE);
        );
        for i in 1..len {
            self.a64_frame_store(2, lfp, off(i));
        }
        monoasm_arm64!(&mut self.jit,
            b done;
        miss:
        );
        self.jit.b_label(deopt);
        self.jit.bind_label(done);
    }

    /// Lower the D1 source-routed `SetArgumentsForwarded` fast path (the
    /// deferred `...`-rest case). The trampoline `f`'s `...` rest `Array` was
    /// elided at frame entry, so the forwarded positionals are copied straight
    /// from the *caller* frame into the callee's argument slots — no array is
    /// ever built. A literal port of x86 `jit_set_arguments_forwarded`'s
    /// `deferred_src` branch:
    ///
    /// * `recv` and the `lead_num` leading args are `f`'s own slots
    ///   (`x22`/LFP-relative via `conv`).
    /// * The `expected_len` forwarded positionals live in the caller frame:
    ///   `f` saved the caller's frame pointer at `[x29]`, and the structural
    ///   gate guarantees the caller is exactly one (outermost, non-specialized)
    ///   level up, so the source slots are `[caller_fp - rbp_local(src + j)]`
    ///   (the fp→local displacement is arch-neutral —
    ///   `RBP_LOCAL_FRAME == (BP_CFP + CFP_LFP) + 8`, matching
    ///   `load_dyn_var_specialized`).
    /// * The `none_fill` trailing optional slots (statically not covered by the
    ///   forwarded args) get `0`, exactly as `fill_positional_args` writes for
    ///   an absent optional — the callee prologue's `CheckLocal` then runs the
    ///   defaults.
    ///
    /// Statically-bound arity and a nil forwarded `**kwrest` are gate
    /// invariants, so there is no length/kw guard and no fallback — nothing
    /// here can fail, so no success sentinel is produced and the caller emits
    /// no `HandleError`.
    /// Scratch: x9..x15 are reserved lowering temps (never GP-mapped);
    /// x10 is used internally by `a64_frame_load/store` for large offsets, so
    /// the fixed temps below avoid it.
    pub(super) fn a64_set_arguments_forwarded_deferred(
        &mut self,
        offset: usize,
        recv: SlotId,
        args: SlotId,
        lead_num: usize,
        src: SlotId,
        layout: ForwardedLayout,
        kw_route: Option<(SlotId, Box<[Option<SlotId>]>)>,
    ) {
        // Fixed lowering temps (x9..x15 are never GP-mapped; x10 is the
        // internal scratch of `a64_frame_load/store`, so it is left free):
        //   x13 = callee LFP base (sp - RSP_LOCAL_FRAME), stable across the copy
        //   x12 = value in transit
        //   x11 = caller frame pointer
        const CLFP: u32 = 13;
        const VAL: u32 = 12;
        const CALLER_FP: u32 = 11;
        debug_assert_eq!(0, fdisp(), "a frameless body has no saved fp");
        let lfp = GP::R14.a64().0; // x22: f's own LFP
        let expected_len = layout.from_src;
        // A `*rest` callee gets its `Array` built straight off the
        // caller's slots (the elements are a contiguous tail of the
        // forwarded window — see `forwarded_deferred_layout`). Emitted
        // *first*, before any callee slot is written and before `x13` is
        // taken: the call clobbers the x9..x15 temps and its LR push
        // would otherwise land in the frame under construction. `sp` is
        // lowered past the whole callee frame for the duration, as the
        // helper path does. GC-safe for the same reason the side-exit
        // materialization is: every element is still live in the
        // caller's frame slots, which are scanned.
        if let Some(rest) = layout.rest {
            monoasm_arm64!(&mut self.jit,
                str x30, [sp, #-16]!;                 // save LR
                ldr x11, [x29];                       // caller frame pointer
                mov x9, (rbp_local(src + rest.src_offset) as u64);
                sub x0, x11, x9;                      // highest-address element
                mov x1, (rest.len as u64);
            );
            self.a64_sp_sub(offset as u32);
            monoasm_arm64!(&mut self.jit,
                mov x9, (crate::runtime::create_array as *const () as u64);
                blr x9;
            );
            self.a64_sp_add(offset as u32);
            monoasm_arm64!(&mut self.jit,
                ldr x30, [sp], #16;                   // restore LR
                sub x13, sp, #(RSP_LOCAL_FRAME as u32);
                mov x12, x0;
            );
            self.a64_frame_store(VAL, CLFP, (LFP_ARG0 + 8 * rest.pos as i32) as u32);
        }
        monoasm_arm64!(&mut self.jit,
            sub x13, sp, #(RSP_LOCAL_FRAME as u32);
        );
        // A bare `**kwrest` gets `nil` — "no keyword arguments" everywhere
        // downstream, matching the runtime's `store_empty_kw_rest`.
        if let Some(kw_rest) = layout.kw_rest {
            monoasm_arm64!(&mut self.jit, mov x12, (NIL_VALUE as u64););
            self.a64_frame_store(VAL, CLFP, (LFP_SELF + 8 * kw_rest.0 as i32) as u32);
        }
        // self <- f's own recv slot
        self.a64_frame_load(VAL, lfp, conv(recv) as u32);
        self.a64_frame_store(VAL, CLFP, LFP_SELF as u32);
        // leading args (f's own slots)
        for i in 0..lead_num {
            self.a64_frame_load(VAL, lfp, conv(args + i) as u32);
            self.a64_frame_store(VAL, CLFP, (LFP_ARG0 + 8 * i as i32) as u32);
        }
        // forwarded positionals routed straight from the caller frame
        if expected_len != 0 {
            monoasm_arm64!(&mut self.jit, ldr x11, [x29];);
            for j in 0..expected_len {
                self.a64_frame_load(VAL, CALLER_FP, rbp_local(src + j) as u32);
                self.a64_frame_store(VAL, CLFP, (LFP_ARG0 + 8 * (lead_num + j) as i32) as u32);
            }
        }
        // None-fill the statically-uncovered trailing optionals (0 sentinel)
        if layout.none_fill != 0 {
            monoasm_arm64!(&mut self.jit, mov x12, (0u64););
            for j in 0..layout.none_fill {
                self.a64_frame_store(
                    VAL,
                    CLFP,
                    (LFP_ARG0 + 8 * (lead_num + expected_len + j) as i32) as u32,
                );
            }
        }
        // K1: routed literal keywords — copy each bound caller kw slot
        // into the callee's kw register; 0-fill the absent optionals
        // (their defaults run in the callee prologue, exactly as
        // `ordinary_keyword` binds None).
        if let Some((kw_reg_pos, route)) = &kw_route {
            monoasm_arm64!(&mut self.jit, ldr x11, [x29];);
            for (i, src) in route.iter().enumerate() {
                let ofs = (LFP_SELF + 8 * (kw_reg_pos.0 as i32 + i as i32)) as u32;
                match src {
                    Some(slot) => {
                        self.a64_frame_load(VAL, CALLER_FP, rbp_local(*slot) as u32);
                        self.a64_frame_store(VAL, CLFP, ofs);
                    }
                    None => {
                        monoasm_arm64!(&mut self.jit, mov x12, (0u64););
                        self.a64_frame_store(VAL, CLFP, ofs);
                    }
                }
            }
        }
    }

    /// Lower the *eager* (non-deferred) `SetArgumentsForwarded` fast path: the
    /// `...` rest `Array` was materialized in `f`'s rest slot (or is the
    /// operand of a plain `g(x.., *ary)`). Port of the x86
    /// `jit_set_arguments_forwarded`'s non-deferred branch — copy `recv`/lead
    /// from `f`'s own slots, then, if the rest slot really holds an `Array` of
    /// a length the callee takes (`splat`; exactly `splat.min` elements for a
    /// req-only callee) and no keyword is forwarded, copy its elements
    /// straight into the callee arg slots, skipping the runtime helper
    /// entirely. Any guard miss (not an Array, a length the callee does not
    /// take, a `ruby2_keywords` Hash as the last element, or a live forwarded
    /// keyword) goes to the runtime binder: `jit_forwarded_set_arguments` for
    /// a *forwarding* site, the generic one otherwise. Scratch: x9 (+ x10,
    /// used internally by `a64_frame_load/store`/`a64_field_load` for large
    /// offsets), x11 = the rest array, x12 = value, x13 = callee LFP base,
    /// x14 = element base, x15 = length.
    pub(super) fn a64_set_arguments_forwarded_eager(
        &mut self,
        callid: CallSiteId,
        fid: FuncId,
        offset: usize,
        recv: SlotId,
        args: SlotId,
        lead_num: usize,
        splat: SplatLayout,
        forwarding: bool,
        kwrest_guard: Option<SlotId>,
    ) {
        const CLFP: u32 = 13;
        const VAL: u32 = 12;
        const ARR: u32 = 11;
        const BASE: u32 = 14;
        const LEN: u32 = 15;
        let lfp = GP::R14.a64().0; // x22: f's own LFP
        let fallback = self.jit.label();
        let done = self.jit.label();
        let heap = self.jit.label();
        let got = self.jit.label();
        monoasm_arm64!(&mut self.jit,
            sub x13, sp, #(RSP_LOCAL_FRAME as u32);
        );
        // self + leading args from f's own slots
        self.a64_frame_load(VAL, lfp, conv(recv) as u32);
        self.a64_frame_store(VAL, CLFP, LFP_SELF as u32);
        for i in 0..lead_num {
            self.a64_frame_load(VAL, lfp, conv(args + i) as u32);
            self.a64_frame_store(VAL, CLFP, (LFP_ARG0 + 8 * i as i32) as u32);
        }
        // load the forwarded `...` rest slot (= args + lead_num) and guard it is
        // a heap Array (tag == 0, ty == ARRAY).
        self.a64_frame_load(ARR, lfp, conv(args + lead_num) as u32);
        monoasm_arm64!(&mut self.jit,
            mov x9, #7;
            and x9, x(ARR), x9;
            cbnz x9, fallback;                    // immediate (not a heap ptr) -> fallback
            ldrb w9, [x(ARR), #(RVALUE_OFFSET_TY as u32)];
            cmp x9, #(ObjTy::ARRAY.get() as u32);
        );
        self.jit.bcond_label(monoasm::Cond::Ne, &fallback);
        // length + element base: inline (capa <= INLINE_CAPA) vs heap.
        monoasm_arm64!(&mut self.jit,
            ldr x(LEN), [x(ARR), #(RVALUE_OFFSET_ARY_CAPA as u32)]; // capa == len when inline
            cmp x(LEN), #(ARRAY_INLINE_CAPA as u32);
        );
        self.jit.bcond_label(monoasm::Cond::Gt, &heap);
        monoasm_arm64!(&mut self.jit,
            add x(BASE), x(ARR), #(RVALUE_OFFSET_INLINE as u32);
            b got;
        );
        self.jit.bind_label(heap);
        monoasm_arm64!(&mut self.jit,
            ldr x(LEN), [x(ARR), #(RVALUE_OFFSET_HEAP_LEN as u32)];
            ldr x(BASE), [x(ARR), #(RVALUE_OFFSET_HEAP_PTR as u32)];
        );
        self.jit.bind_label(got);
        // only fast-path when no keyword is actually forwarded (nil kwrest).
        if let Some(kw) = kwrest_guard {
            self.a64_frame_load(VAL, lfp, conv(kw) as u32);
            monoasm_arm64!(&mut self.jit,
                mov x9, (NIL_VALUE as u64);
                cmp x(VAL), x9;
            );
            if forwarding {
                self.jit.bcond_label(monoasm::Cond::Ne, &fallback);
            } else {
                // The `**h` of a plain `g(x.., *ary, **h)`: its method
                // made `h` itself, so "no keywords" is an empty Hash
                // (the in-line form with no pair) as well as nil.
                let none = self.jit.label();
                self.jit.bcond_label(monoasm::Cond::Eq, &none);
                monoasm_arm64!(&mut self.jit,
                    mov x9, #7;
                    and x9, x(VAL), x9;
                    cbnz x9, fallback;
                    ldrb w9, [x(VAL), #(RVALUE_OFFSET_TY as u32)];
                    cmp x9, #(ObjTy::HASH.get() as u32);
                );
                self.jit.bcond_label(monoasm::Cond::Ne, &fallback);
                monoasm_arm64!(&mut self.jit,
                    ldrb w9, [x(VAL), #((RVALUE_OFFSET_TY + 1) as u32)];
                    mov x10, (HASH_REP_MASK as u64);
                    and x9, x9, x10;
                    cbnz x9, fallback;
                );
                self.jit.bind_label(none);
            }
        }
        if splat.is_exact() {
            let expected_len = splat.min;
            // speculative length guard (expected_len is a compile-time constant).
            monoasm_arm64!(&mut self.jit,
                mov x9, (expected_len as u64);
                cmp x(LEN), x9;
            );
            self.jit.bcond_label(monoasm::Cond::Ne, &fallback);
            if expected_len != 0 {
                // A last element that is a `ruby2_keywords` Hash is keywords
                // in flight, whatever the call site looks like: the runtime
                // hands the callee an unflagged copy (or the keywords).
                let plain = self.jit.label();
                self.a64_field_load(VAL, BASE, (8 * (expected_len - 1)) as u32);
                monoasm_arm64!(&mut self.jit,
                    mov x9, #7;
                    and x9, x(VAL), x9;
                    cbnz x9, plain;
                    ldrb w9, [x(VAL), #(RVALUE_OFFSET_TY as u32)];
                    cmp x9, #(ObjTy::HASH.get() as u32);
                );
                self.jit.bcond_label(monoasm::Cond::Ne, &plain);
                monoasm_arm64!(&mut self.jit,
                    ldrb w9, [x(VAL), #((RVALUE_OFFSET_TY + 1) as u32)];
                    mov x10, #(HASH_R2K_BIT as u32);
                    and x9, x9, x10;
                    cbnz x9, fallback;
                );
                self.jit.bind_label(plain);
            }
            // copy the `expected_len` elements into the callee arg slots.
            for j in 0..expected_len {
                self.a64_field_load(VAL, BASE, (8 * j) as u32);
                self.a64_frame_store(VAL, CLFP, (LFP_ARG0 + 8 * (lead_num + j) as i32) as u32);
            }
        } else {
            self.a64_bind_splat_of_any_length(offset, lead_num, &splat, &fallback);
        }
        monoasm_arm64!(&mut self.jit,
            mov x0, (NIL_VALUE as u64);           // success sentinel
            b done;
        );
        // guard miss: the binder the site had without the in-line fill — the
        // specialized forwarding helper for a forwarding site (it handles the
        // subtle keyword / shape cases, re-parses the call site, and hands a
        // `ruby2_keywords` Hash to a rest-taking callee as it is), the
        // generic one for a plain trailing splat.
        self.jit.bind_label(fallback);
        if forwarding {
            self.jit_set_arguments_forwarded_helper(callid, fid, offset);
        } else {
            self.a64_set_arguments(callid, fid, offset);
        }
        self.jit.bind_label(done);
    }

    /// The run-time-length half of `a64_set_arguments_forwarded_eager`: bind a
    /// splat `Array` to a callee with optional parameters, a `*rest` or
    /// keyword parameters the site passes nothing to (`SplatLayout`). Twin of
    /// the x86 `bind_splat_of_any_length`.
    ///
    /// Every check comes before the first write past the leading arguments,
    /// so *fallback* finds nothing to undo.
    ///
    /// ### in
    /// - x13: callee LFP base, x14: the Array's first element, x15: its length
    ///
    /// ### destroy
    /// - x0, x1, x2 and, when the callee has a `*rest`, every caller-save
    ///   register (the lowering temps x9..x15 included)
    fn a64_bind_splat_of_any_length(
        &mut self,
        offset: usize,
        lead_num: usize,
        splat: &SplatLayout,
        fallback: &DestLabel,
    ) {
        const CLFP: u32 = 13;
        const VAL: u32 = 12;
        // The number of elements for the fixed slots (x11 held the Array,
        // which is not read again).
        const N: u32 = 11;
        const BASE: u32 = 14;
        const LEN: u32 = 15;
        let SplatLayout { min, max, rest, kw, kw_rest } = *splat;
        let fallback = fallback.clone();
        let plain = self.jit.label();
        let copy = self.jit.label();
        let copied = self.jit.label();
        if min != 0 {
            monoasm_arm64!(&mut self.jit,
                mov x9, (min as u64);
                cmp x(LEN), x9;
            );
            self.jit.bcond_label(monoasm::Cond::Lt, &fallback);
        }
        if rest.is_none() {
            monoasm_arm64!(&mut self.jit,
                mov x9, (max as u64);
                cmp x(LEN), x9;
            );
            self.jit.bcond_label(monoasm::Cond::Gt, &fallback);
        }
        // A last element that is a `ruby2_keywords` Hash is keywords in
        // flight: the runtime's.
        monoasm_arm64!(&mut self.jit,
            cbz x(LEN), plain;
            add x9, x(BASE), x(LEN), lsl #(3);
            ldur x(VAL), [x9, #(-8)];
            mov x9, #7;
            and x9, x(VAL), x9;
            cbnz x9, plain;
            ldrb w9, [x(VAL), #(RVALUE_OFFSET_TY as u32)];
            cmp x9, #(ObjTy::HASH.get() as u32);
        );
        self.jit.bcond_label(monoasm::Cond::Ne, &plain);
        monoasm_arm64!(&mut self.jit,
            ldrb w9, [x(VAL), #((RVALUE_OFFSET_TY + 1) as u32)];
            mov x10, #(HASH_R2K_BIT as u32);
            and x9, x9, x10;
            cbnz x9, fallback;
        );
        self.jit.bind_label(plain);
        monoasm_arm64!(&mut self.jit,
            mov x(N), x(LEN);
        );
        if rest.is_some() {
            let fits = self.jit.label();
            monoasm_arm64!(&mut self.jit,
                mov x9, (max as u64);
                cmp x(N), x9;
            );
            self.jit.bcond_label(monoasm::Cond::Le, &fits);
            monoasm_arm64!(&mut self.jit,
                mov x(N), x9;
            );
            self.jit.bind_label(fits);
        }
        // src (x14) ascends, dst (x1, the callee's slots) descends
        self.a64_addr_sub(1, CLFP, (LFP_ARG0 + 8 * lead_num as i32) as u32);
        monoasm_arm64!(&mut self.jit,
            mov x2, x(N);
            cbz x2, copied;
        copy:
            ldr x(VAL), [x(BASE)];
            str x(VAL), [x1];
            add x(BASE), x(BASE), #(8);
            sub x1, x1, #(8);
            sub x2, x2, #(1);
            cbnz x2, copy;
        copied:
        );
        if max != min {
            // The optional parameters the Array does not reach: `None`, for
            // the callee's prologue to default.
            let fill = self.jit.label();
            let filled = self.jit.label();
            monoasm_arm64!(&mut self.jit,
                mov x9, (max as u64);
                sub x2, x9, x(N);
                cbz x2, filled;
                mov x(VAL), (0u64);
            fill:
                str x(VAL), [x1];
                sub x1, x1, #(8);
                sub x2, x2, #(1);
                cbnz x2, fill;
            filled:
            );
        }
        if let Some((pos, variadic)) = rest {
            // The surplus, as the rest `Array`. Its elements stay reachable
            // through the operand while it is built. `sp` is lowered past
            // the whole callee frame for the call, as the helper path does;
            // the call clobbers x13, which is derived again.
            let none = self.jit.label();
            let store = self.jit.label();
            monoasm_arm64!(&mut self.jit,
                sub x1, x(LEN), x(N);
            );
            if variadic {
                monoasm_arm64!(&mut self.jit,
                    cbz x1, none;
                );
            }
            monoasm_arm64!(&mut self.jit,
                mov x0, x(BASE);
                str x30, [sp, #-16]!;                 // save LR
            );
            self.a64_sp_sub(offset as u32);
            monoasm_arm64!(&mut self.jit,
                mov x9, (crate::runtime::splat_rest_array as *const () as u64);
                blr x9;
            );
            self.a64_sp_add(offset as u32);
            monoasm_arm64!(&mut self.jit,
                ldr x30, [sp], #16;                   // restore LR
                sub x13, sp, #(RSP_LOCAL_FRAME as u32);
                mov x(VAL), x0;
            );
            if variadic {
                monoasm_arm64!(&mut self.jit,
                    b store;
                none:
                    mov x(VAL), (0u64);
                store:
                );
            }
            self.a64_frame_store(VAL, CLFP, (LFP_ARG0 + 8 * pos as i32) as u32);
        }
        if kw.1 != 0 {
            monoasm_arm64!(&mut self.jit, mov x(VAL), (0u64););
            for i in 0..kw.1 {
                let ofs = (LFP_SELF + 8 * (kw.0.0 as i32 + i as i32)) as u32;
                self.a64_frame_store(VAL, CLFP, ofs);
            }
        }
        if let Some(slot) = kw_rest {
            monoasm_arm64!(&mut self.jit, mov x(VAL), (NIL_VALUE as u64););
            self.a64_frame_store(VAL, CLFP, (LFP_SELF + 8 * slot.0 as i32) as u32);
        }
    }

    /// Lower `SetArgumentsForwardedHelper`: same asm shape as
    /// `a64_set_arguments`, but dispatches to the specialized
    /// `jit_forwarded_set_arguments` runtime helper (forwarding `g(x.., ...)`
    /// into a no-keyword iseq with opt/post/rest). Large callee frames go
    /// through `a64_sp_*`.
    pub(in crate::codegen::jitgen) fn jit_set_arguments_forwarded_helper(
        &mut self,
        callid: CallSiteId,
        fid: FuncId,
        offset: usize,
    ) {
        let f = crate::runtime::jit_forwarded_set_arguments as *const () as u64;
        monoasm_arm64!(&mut self.jit,
            mov x0, x19;                       // vm
            mov x1, x20;                       // globals
            mov x2, (callid.get() as u64);     // callid
            sub x3, sp, #(RSP_LOCAL_FRAME as u32); // callee_lfp (call-site sp)
            mov x4, (fid.get() as u64);        // callee fid
            str x30, [sp, #-16]!;              // save LR
        );
        self.a64_sp_sub(offset as u32);        // reserve callee scratch
        monoasm_arm64!(&mut self.jit,
            mov x9, (f);
            blr x9;
        );
        self.a64_sp_add(offset as u32);
        monoasm_arm64!(&mut self.jit,
            ldr x30, [sp], #16;                // restore LR
        );
    }

    /// Lower `Call` (the call itself): set the callee LFP, push a control
    /// frame, set PC, `blr` the callee codeptr, then restore the caller's
    /// cfp/lfp. Mirrors x86 `do_call` (set_lfp + push_frame + call + pop_frame)
    /// and the VM invoker's `aftargs` sequence.
    ///
    /// With `jit_slot` (an iseq callee already compiled for the call site's
    /// statically-guarded receiver class), the call dispatches through the
    /// **guard-free slot**: `ldr` the current specialized entry from the heap
    /// word and `blr` it directly, skipping the wrapper's counter logic and
    /// the class-guard chain's redundant `self.class` re-check — the aarch64
    /// analogue of x86's direct `call jit_entry`. `x21` (PC) is set to the
    /// callee's bytecode base on the direct path too (not just the `cbz`
    /// wrapper fallback): unlike x86 — whose bodies re-materialize `r13` from
    /// baked immediates — aarch64 JIT bodies read the incoming `x21` at a few
    /// VM-derived sites (see the inline comment), so the specialized entry
    /// needs the same `x21` the wrapper path has always delivered. The `cbz`
    /// fallback takes the plain wrapper `codeptr` when the slot was zeroed by
    /// `invalidate_jit_code`.
    ///
    /// Returns the call's return address (the instruction after the `blr`,
    /// i.e. pop_frame's first instruction) so `emit_call` can register it for
    /// BOP-redefinition eviction (mirrors x86 `emit_call`'s
    /// `get_current_address` after the `call`).
    pub(super) fn a64_do_call(
        &mut self,
        codeptr: CodePtr,
        is_iseq: bool,
        callee_pc: Option<BytecodePtrBase>,
        call_site_bc_ptr: BytecodePtr,
        jit_slot: Option<u64>,
    ) -> CodePtr {
        let codeptr_addr = codeptr.as_ptr() as u64;
        // set_lfp + push_frame (EXEC=x19, LFP=x22).
        monoasm_arm64!(&mut self.jit,
            ldr x10, [x19, #(EXECUTOR_CFP as u32)]; // prev cfp
            sub x11, sp, #(RSP_CFP as u32);          // new cfp addr
            str x10, [x11];                          // new_cfp.prev = prev
            str x11, [x19, #(EXECUTOR_CFP as u32)];  // exec.cfp = new cfp
            sub x22, sp, #(RSP_LOCAL_FRAME as u32);  // callee LFP
            stur x22, [sp, #(-((RSP_CFP + CFP_LFP) as i32))];  // new_cfp.lfp = LFP
        );
        if let Some(slot) = jit_slot {
            // Guard-free dispatch (iseq callees only; the resolver never
            // yields a slot for builtins). x21 (PC) is set on BOTH arms:
            // unlike x86 — whose compiled bodies re-materialize r13 from baked
            // immediates wherever they need a pc — aarch64 JIT bodies contain
            // VM-derived sequences that *read* the incoming x21 (the
            // `sub x3, x21, #16` call-site-pc computations in `emit_yield`,
            // `object_send_inline` and `a64_jit_class_def_sub`), so a
            // specialized entry must see the same x21 environment the wrapper
            // path has always provided (x21 = callee bytecode base).
            debug_assert!(is_iseq);
            let do_call = self.jit.label();
            let pc_ptr = callee_pc.unwrap().as_ptr() as u64;
            monoasm_arm64!(&mut self.jit,
                mov x21, (pc_ptr);
                mov x9, (slot);
                ldr x10, [x9];                       // current specialized entry
                cbnz x10, do_call;
                // Slot zeroed (BOP invalidation): fall back to the wrapper
                // codeptr (its counter path branches to vm_entry, which also
                // reads PC).
                mov x10, (codeptr_addr);
            do_call:
                blr x10;                             // result in x0
            );
        } else {
            if is_iseq {
                // iseq: PC <- callee pc (read by the VM tier / prologue).
                if let Some(pc) = callee_pc {
                    let pc_ptr = pc.as_ptr() as u64;
                    monoasm_arm64!(&mut self.jit, mov x21, (pc_ptr););
                }
            } else {
                // builtin: x3 is the 4th C-arg = the `pc` parameter, which with-pc
                // builtins use as the call-site bytecode pointer. The native-func
                // wrapper passes x3 through untouched (mirrors x86 do_call setting
                // rcx to the call-site bc ptr).
                let cs = call_site_bc_ptr.as_ptr() as u64;
                monoasm_arm64!(&mut self.jit, mov x3, (cs););
            }
            monoasm_arm64!(&mut self.jit,
                mov x10, (codeptr_addr);
                blr x10;                             // result in x0
            );
        }
        let return_addr = self.jit.get_current_address();
        // pop_frame: restore caller cfp + lfp from x29 (== x86 rbp).
        monoasm_arm64!(&mut self.jit,
            sub x10, x29, #(BP_CFP as u32);
            str x10, [x19, #(EXECUTOR_CFP as u32)];
            ldur x22, [x29, #(-((BP_CFP + CFP_LFP) as i32))];
        );
        return_addr
    }

    // ---- specialized (inlined) frame lowering (aarch64) -------------------

    /// `MethodRetSpecialized` / `BlockBreakSpecialized`: a clean return that
    /// unwinds `rbp_offset` bytes of inlined frames at once. Mirrors x86
    /// `method_return_specialized` (`lea rbp,[rbp+off]; leave; ret`): adjust the
    /// native frame base (x29), then run the standard epilogue. No error path —
    /// the value is already in the accumulator and the caller frame is JIT'd.
    pub(in crate::codegen::jitgen::asmir) fn method_return_specialized(&mut self, rbp_offset: usize) {
        debug_assert_eq!(0, fdisp(), "a frameless body has no method return");
        monoasm_arm64!(&mut self.jit,
            mov x10, (rbp_offset as u64);
            add x29, x29, x10;          // rbp += off (skip inlined frames)
            mov sp, x29;                // leave
            ldp x29, x30, [sp], #(16);  // restore caller fp/lr
            ret;
        );
    }

    /// `SpecializedCall` / `SpecializedYield`: a direct branch-with-link into
    /// an inlined method/block entry already emitted in this code buffer.
    /// Mirrors x86 `do_specialized_call`: set_lfp + push_frame, `bl entry`,
    /// then pop_frame. Returns
    /// the post-`bl` address (the return continuation); the caller records it via
    /// `set_deopt_with_return_addr` so the chain-deopt walk (`Codegen::chain_deopt`)
    /// can find this site's replay data from a suspended frame's return-address
    /// slot.
    pub(in crate::codegen::jitgen::asmir) fn do_specialized_call(
        &mut self,
        entry: DestLabel,
    ) -> CodePtr {
        // set_lfp + push_frame (mirror a64_do_call).
        monoasm_arm64!(&mut self.jit,
            ldr x10, [x19, #(EXECUTOR_CFP as u32)]; // prev cfp
            sub x11, sp, #(RSP_CFP as u32);          // new cfp addr
            str x10, [x11];                          // new_cfp.prev = prev
            str x11, [x19, #(EXECUTOR_CFP as u32)];  // exec.cfp = new cfp
            sub x22, sp, #(RSP_LOCAL_FRAME as u32);  // callee LFP
            stur x22, [sp, #(-((RSP_CFP + CFP_LFP) as i32))];  // new_cfp.lfp = LFP
        );
        monoasm_arm64!(&mut self.jit, bl entry;);
        let return_addr = self.jit.get_current_address();
        // pop_frame: restore caller cfp + lfp from x29 (== x86 rbp).
        monoasm_arm64!(&mut self.jit,
            sub x10, x29, #(BP_CFP as u32);
            str x10, [x19, #(EXECUTOR_CFP as u32)];
            ldur x22, [x29, #(-((BP_CFP + CFP_LFP) as i32))];
        );
        return_addr
    }

    /// `SetupYieldFrame`: build the callee **block** frame for a specialized
    /// `yield` before `SpecializedYield` branches into it. Walks `outer - 1`
    /// outer-LFP links to the block's defining frame, then writes the callee
    /// frame's outer/meta/svar/block/self slots. A literal translation of
    /// x86 `setup_yield_frame` (x29-free; uses x9 = outer LFP, x11 = value
    /// scratch — neither of which is GP-mapped; `stur`/`ldur` address the
    /// frame fields directly off sp/x9 with no address-scratch register). The cfp
    /// prev/lfp it also writes are immediately overwritten by the following
    /// `SpecializedYield`'s push_frame, exactly as on x86.
    pub(in crate::codegen::jitgen::asmir) fn setup_yield_frame(&mut self, meta: Meta, outer: usize) {
        let outer = outer - 1;
        monoasm_arm64!(&mut self.jit, ldr x9, [x19, #(EXECUTOR_CFP as u32)];);
        for _ in 0..outer {
            monoasm_arm64!(&mut self.jit, ldr x9, [x9];);
        }
        monoasm_arm64!(&mut self.jit,
            ldur x9, [x9, #(-(CFP_LFP as i32))];              // x9 <- outer LFP
            // new_cfp.prev = exec.cfp
            ldr x11, [x19, #(EXECUTOR_CFP as u32)];
            stur x11, [sp, #(-(RSP_CFP as i32))];
            // new_cfp.lfp = rsp + (24 - RSP_LOCAL_FRAME) = sp - 16
            sub x11, sp, #(16u32);
            stur x11, [sp, #(-((RSP_CFP + CFP_LFP) as i32))];
            // frame.outer = outer LFP
            stur x9, [sp, #(-((RSP_LOCAL_FRAME + LFP_OUTER) as i32))];
            // frame.meta
            mov x11, (meta.get());
            stur x11, [sp, #(-((RSP_LOCAL_FRAME + LFP_META) as i32))];
            // svar / block = 0 (block callee resolves via outer chain;
            // zeroed so the GC mark walker stays sound)
            mov x11, (0u64);
            stur x11, [sp, #(-((RSP_LOCAL_FRAME + LFP_SVAR) as i32))];
            stur x11, [sp, #(-((RSP_LOCAL_FRAME + LFP_BLOCK) as i32))];
            // frame.self = [outer LFP - LFP_SELF]
            ldur x11, [x9, #(-(LFP_SELF as i32))];
            stur x11, [sp, #(-((RSP_LOCAL_FRAME + LFP_SELF) as i32))];
        );
    }

    /// `YieldOuterLfp`: x0 (rax) <- the LFP of the frame `outer`
    /// control-frame hops up (the home of the block a frameless `yield`
    /// runs), x4 (rdi) <- its `self`. The same walk `setup_yield_frame`
    /// makes, with the result left in registers for the yield site to store
    /// into the block's window (`AbstractState::fill_yield_window`).
    pub(in crate::codegen::jitgen) fn yield_outer_lfp(&mut self, outer: usize) {
        let (rax, rdi) = (GP::Rax.a64().0, GP::Rdi.a64().0);
        monoasm_arm64!(&mut self.jit, ldr x(rax), [x19, #(EXECUTOR_CFP as u32)];);
        for _ in 0..outer {
            monoasm_arm64!(&mut self.jit, ldr x(rax), [x(rax)];);
        }
        monoasm_arm64!(&mut self.jit,
            ldur x(rax), [x(rax), #(-(CFP_LFP as i32))];   // the home's LFP
            ldur x(rdi), [x(rax), #(-(LFP_SELF as i32))];  // its self
        );
    }

    /// `YieldWindowLfp`: x0 (rax) <- the LFP of the frame being emitted,
    /// *up* bytes up (the home of the block a frameless `yield` runs, when
    /// it is a frame of this native frame's frameless chain), x4 (rdi) <-
    /// its `self`.
    pub(in crate::codegen::jitgen) fn yield_window_lfp(&mut self, up: i32) {
        let (rax, rdi) = (GP::Rax.a64().0, GP::Rdi.a64().0);
        let disp = fdisp() - up;
        debug_assert!(disp >= 0);
        let disp = disp as u32;
        if disp <= 4095 {
            monoasm_arm64!(&mut self.jit, sub x(rax), x22, #(disp););
        } else {
            monoasm_arm64!(&mut self.jit,
                mov x(rax), (disp as u64);
                sub x(rax), x22, x(rax);
            );
        }
        monoasm_arm64!(&mut self.jit,
            ldur x(rdi), [x(rax), #(-(LFP_SELF as i32))];
        );
    }

    /// `RestKw`: call `correct_rest_kw(&table, lfp)`, which reads the slots
    /// the table lists and returns the `**kwrest` Hash in x0. The table of
    /// (name: i32, slot-id: i32) pairs, terminated by (0, 0), was laid down
    /// in the constant area by `Codegen::resolve_rest_kw_tables` before this
    /// unit's code, so its address is known here and goes in as an immediate.
    ///
    /// PC-relative `adr` is what this cannot use: it reaches ±1 MiB, and the
    /// constant area sits behind the whole unit, so a call site early in a
    /// large one could not name its own table (`Codegen::far_branch_mode` is
    /// the same reach, for branches). An absolute address has no range.
    pub(in crate::codegen::jitgen) fn emit_rest_kw(&mut self, table: DestLabel) {
        let data = self.jit.get_label_address(&table).as_ptr() as u64;
        let f = runtime::correct_rest_kw as *const () as u64;
        self.a64_lfp_into(1); // x1 = lfp
        monoasm_arm64!(&mut self.jit,
            mov x0, (data);        // &table
            str x30, [sp, #-16]!;
            mov x9, (f);
            blr x9;                // x0 = kwrest Hash
            ldr x30, [sp], #16;
        );
    }

    /// Dense-integer `case` dispatch — aarch64 twin of x86 `emit_opt_case`. The
    /// condition (a tagged fixnum) is in x4 (`GP::Rdi`), placed by the
    /// front-end. Untag, range-check `[min, max]` (signed, both < 2048 so they
    /// fit a 12-bit `cmp` immediate), then index a jump table of absolute
    /// branch-target addresses by `cond - min` and branch indirectly.
    ///
    /// The table is built with `const_align8` + `abs_address`, exactly as on
    /// x86; `resolve_constants` emits it into this method's own code page right
    /// after the body, so it is well within `adr`'s ±1MB reach. Terminates the
    /// basic block (the `br` is an unconditional indirect branch).
    pub(in crate::codegen::jitgen) fn emit_opt_case(
        &mut self,
        max: u16,
        min: u16,
        else_dest: DestLabel,
        branch_dests: Box<[DestLabel]>,
    ) {
        // In a far frame (see `Codegen::far_branch_mode`) the const-area
        // table may end up past `adr`'s ±1 MiB reach (constants are emitted
        // at finalize, after the whole body), so inline the table right
        // here instead — this op ends the block with an indirect `br`, so
        // the table sits in dead space behind it and `adr` spans a few
        // instructions at most. The compares also switch to the relaxed
        // BB-edge form.
        let inline_table = self.far_branch_mode;
        let jump_table = if inline_table {
            self.jit.label()
        } else {
            let table = self.jit.const_align8();
            for dest_label in branch_dests.iter() {
                self.jit.abs_address(dest_label.clone());
            }
            table
        };
        let cond = GP::Rdi.a64().0; // x4
        monoasm_arm64!(&mut self.jit,
            asr x(cond), x(cond), #1;   // untag fixnum: x4 = n
            cmp x(cond), #(max as u32);
        );
        self.a64_bcond_bb(monoasm::Cond::Gt, &else_dest); // n > max -> else
        monoasm_arm64!(&mut self.jit,
            cmp x(cond), #(min as u32);
        );
        self.a64_bcond_bb(monoasm::Cond::Lt, &else_dest); // n < min -> else
        monoasm_arm64!(&mut self.jit,
            sub x(cond), x(cond), #(min as u32);     // index = n - min
            adr x10, jump_table;                     // table base (PC-relative)
            ldr x10, [x10, x(cond), lsl #3];         // table[n - min]
            br x10;
        );
        if inline_table {
            // `abs_address` queues its quad for the *const* area (emitted at
            // finalize, at the page's end) — useless for an inline table. So
            // reserve the table bytes here with nops and record the dests;
            // `a64_patch_jump_tables` writes the absolute addresses at the
            // end of this frame, when the dest labels (same-frame BB labels)
            // are all bound.
            if self.jit.get_current() % 8 != 0 {
                monoasm_arm64!(&mut self.jit, nop;);
            }
            self.jit.bind_label(jump_table.clone());
            for _ in 0..(branch_dests.len() * 2) {
                monoasm_arm64!(&mut self.jit, nop;);
            }
            self.pending_jump_tables.push((jump_table, branch_dests));
        }
    }

    /// Record `return_addr` — the address the callee will `ret` to — under
    /// this call site's `evict` id, so the `AsmInst::ChainExit` pushed just
    /// after the call can key its replay data by it (`register_chain_exit`).
    pub(in crate::codegen::jitgen::asmir) fn set_deopt_with_return_addr(
        &mut self,
        return_addr: CodePtr,
        evict: AsmEvict,
    ) {
        self.asm_return_addr_table.insert(evict, return_addr);
    }

    /// Write the callee frame's meta/outer/block fields before a call.
    pub(in crate::codegen::jitgen) fn emit_setup_method_frame(
        &mut self,
        meta: Meta,
        outer_lfp: Option<Lfp>,
        block_fid: Option<FuncId>,
        block_arg: Option<SlotId>,
    ) {
        self.a64_setup_method_frame(meta, outer_lfp, block_fid, block_arg);
    }

    /// Marshal the call arguments into the callee frame (`offset` is the callee
    /// scratch-area size, pre-resolved by the dispatcher).
    pub(in crate::codegen::jitgen) fn emit_set_arguments(
        &mut self,
        callid: CallSiteId,
        callee_fid: FuncId,
        offset: usize,
    ) {
        self.a64_set_arguments(callid, callee_fid, offset);
    }

    /// Emit the FP-pool-preserving C call to
    /// `jit_recompile_specialized(globals, idx, reason)`. The caller-saved
    /// d2-d7 pool is saved around the call because the following deopt's
    /// write-back reads it (d8-d15 are callee-saved); x19-x23 are AAPCS64
    /// callee-saved so the VM globals survive. `global_idx` is the resolved
    /// `specialized_base + idx` slot in `specialized_info`.
    /// Emit an (uncounted) call to the non-specialized recompiler:
    /// `jit_recompile_loop(vm, globals, lfp, pc, reason)` when `position` is a
    /// loop-header pc, else `jit_recompile_method(vm, globals, lfp, reason)`.
    /// Twin of `a64_call_recompile_specialized`. The caller-saved d2-d7 FP pool
    /// and x5-x8 GP pool (R8-R11) are saved around the `blr` because the deopt
    /// write-back that follows reads both (x19-x23 / d8-d15 / x19-x28 are
    /// callee-saved). Leaves the `Option<Value>` result in x0 — x0 == 0 means
    /// the recompile panicked and set a FatalError.
    pub(super) fn a64_call_recompile(
        &mut self,
        position: Option<BytecodePtr>,
        reason: RecompileReason,
    ) {
        monoasm_arm64!(&mut self.jit,
            sub sp, sp, #(80);
            str d2, [sp, #(0)];
            str d3, [sp, #(8)];
            str d4, [sp, #(16)];
            str d5, [sp, #(24)];
            str d6, [sp, #(32)];
            str d7, [sp, #(40)];
            stp x5, x6, [sp, #(48)];      // GP pool (R8-R11), read by the deopt write-back
            stp x7, x8, [sp, #(64)];
            mov x0, x19;                  // vm (Executor)
            mov x1, x20;                  // globals
        );
        self.a64_lfp_into(2); // lfp
        let f = if let Some(pc) = position {
            let pc_ptr = pc.as_ptr() as u64;
            monoasm_arm64!(&mut self.jit,
                mov x3, (pc_ptr);         // loop pc
                mov x4, (reason as u64);
            );
            crate::codegen::compiler::jit_recompile_loop as *const () as u64
        } else {
            monoasm_arm64!(&mut self.jit,
                mov x3, (reason as u64);
            );
            crate::codegen::compiler::jit_recompile_method as *const () as u64
        };
        monoasm_arm64!(&mut self.jit,
            str x30, [sp, #-16]!;
            mov x9, (f);
            blr x9;                       // -> Option<Value>: None (x0 == 0) = panic
            ldr x30, [sp], #16;
            ldr d2, [sp, #(0)];
            ldr d3, [sp, #(8)];
            ldr d4, [sp, #(16)];
            ldr d5, [sp, #(24)];
            ldr d6, [sp, #(32)];
            ldr d7, [sp, #(40)];
            ldp x5, x6, [sp, #(48)];
            ldp x7, x8, [sp, #(64)];
            add sp, sp, #(80);
        );
    }

    /// Call `jit_recompile_method_with_recovery` for a class-version-guard
    /// miss, leaving its tri-state (2 salvaged / 1 recompiled / 0 panic) in
    /// x0.
    ///
    /// Unlike [`Self::a64_call_recompile`] — whose save set (d2-d7, x5-x8)
    /// only feeds the deopt write-back that always follows — this returns
    /// to *compiled* code on the salvage arm, so every abstract scratch the
    /// guard site may hold live must survive the call: the x86 twin's
    /// `save_registers` set (caller-saved except rax) maps here to x1-x8
    /// plus d2-d7. d8-d15 and x19-x28 are callee-saved under AAPCS64, and
    /// x0 (`Rax`) is the return register and, as on x86, dead at a guard.
    pub(super) fn a64_call_recompile_with_recovery(
        &mut self,
        reason: RecompileReason,
        unit_word: &DestLabel,
    ) {
        let f = crate::codegen::compiler::jit_recompile_method_with_recovery as *const () as u64;
        // The unit's own version word, so that a frame of a unit a
        // recompile has replaced is not resumed in place (#2520).
        let unit_addr = self.jit.get_label_address(unit_word).as_ptr() as u64;
        monoasm_arm64!(&mut self.jit,
            sub sp, sp, #(112);
            str d2, [sp, #(0)];
            str d3, [sp, #(8)];
            str d4, [sp, #(16)];
            str d5, [sp, #(24)];
            str d6, [sp, #(32)];
            str d7, [sp, #(40)];
            stp x1, x2, [sp, #(48)];
            stp x3, x4, [sp, #(64)];
            stp x5, x6, [sp, #(80)];
            stp x7, x8, [sp, #(96)];
            mov x0, x19;                  // vm (Executor)
            mov x1, x20;                  // globals
        );
        self.a64_lfp_into(2); // lfp
        monoasm_arm64!(&mut self.jit,
            mov x3, (reason as u64);
            mov x4, (unit_addr);          // the failing unit's version word
            str x30, [sp, #-16]!;
            mov x9, (f);
            blr x9;                       // x0: 2 salvaged / 1 recompiled / 0 panic
            ldr x30, [sp], #16;
            ldr d2, [sp, #(0)];
            ldr d3, [sp, #(8)];
            ldr d4, [sp, #(16)];
            ldr d5, [sp, #(24)];
            ldr d6, [sp, #(32)];
            ldr d7, [sp, #(40)];
            ldp x1, x2, [sp, #(48)];
            ldp x3, x4, [sp, #(64)];
            ldp x5, x6, [sp, #(80)];
            ldp x7, x8, [sp, #(96)];
            add sp, sp, #(112);
        );
    }

    ///
    /// Salvage-only miss handler for a constant-version guard
    /// (`ConstMiss::Salvage`) — the aarch64 counterpart of
    /// `Codegen::gen_salvage_const`. Re-validates the unit's folded constants
    /// and re-stamps its version word; never recompiles, so a block root can
    /// heal without its whole-method entry rebuilding the wrong frame shape.
    ///
    /// Saves the same registers as `a64_call_recompile`: the deopt write-back
    /// that follows reads the FP pool (d2-d7) and the GP pool (x5-x8).
    ///
    pub(super) fn a64_call_salvage_const(&mut self) {
        let f = crate::codegen::compiler::jit_salvage_const as *const () as u64;
        monoasm_arm64!(&mut self.jit,
            sub sp, sp, #(80);
            str d2, [sp, #(0)];
            str d3, [sp, #(8)];
            str d4, [sp, #(16)];
            str d5, [sp, #(24)];
            str d6, [sp, #(32)];
            str d7, [sp, #(40)];
            stp x5, x6, [sp, #(48)];
            stp x7, x8, [sp, #(64)];
            mov x0, x20;                  // globals
        );
        self.a64_lfp_into(1); // lfp
        monoasm_arm64!(&mut self.jit,
            str x30, [sp, #-16]!;
            mov x9, (f);
            blr x9;
            ldr x30, [sp], #16;
            ldr d2, [sp, #(0)];
            ldr d3, [sp, #(8)];
            ldr d4, [sp, #(16)];
            ldr d5, [sp, #(24)];
            ldr d6, [sp, #(32)];
            ldr d7, [sp, #(40)];
            ldp x5, x6, [sp, #(48)];
            ldp x7, x8, [sp, #(64)];
            add sp, sp, #(80);
        );
    }

    pub(super) fn a64_call_recompile_specialized(&mut self, global_idx: usize, reason: RecompileReason) {
        let f = crate::codegen::compiler::jit_recompile_specialized as *const () as u64;
        monoasm_arm64!(&mut self.jit,
            sub sp, sp, #(80);
            str d2, [sp, #(0)];
            str d3, [sp, #(8)];
            str d4, [sp, #(16)];
            str d5, [sp, #(24)];
            str d6, [sp, #(32)];
            str d7, [sp, #(40)];
            stp x5, x6, [sp, #(48)];      // GP pool (R8-R11), read by the deopt write-back
            stp x7, x8, [sp, #(64)];
            mov x0, x20;                  // globals
            mov x1, (global_idx as u64);  // specialized_info index
            mov x2, (reason as u64);      // RecompileReason
            str x30, [sp, #-16]!;
            mov x9, (f);
            blr x9;
            ldr x30, [sp], #16;
            ldr d2, [sp, #(0)];
            ldr d3, [sp, #(8)];
            ldr d4, [sp, #(16)];
            ldr d5, [sp, #(24)];
            ldr d6, [sp, #(32)];
            ldr d7, [sp, #(40)];
            ldp x5, x6, [sp, #(48)];
            ldp x7, x8, [sp, #(64)];
            add sp, sp, #(80);
        );
    }

    /// A guard-free slot for a call whose callee has no body for the proven
    /// receiver class yet: zero (the call takes the wrapper) until
    /// `compile_patch` fills it, after the unit hands it to the store
    /// (`ISeqInfo::add_late_direct_call`). One per pair within a unit.
    pub(in crate::codegen::jitgen) fn late_guard_free_slot(
        &mut self,
        iseq: ISeqId,
        class: ClassId,
    ) -> u64 {
        if let Some(&(_, _, slot)) = self
            .late_direct_calls
            .iter()
            .find(|(i, c, _)| *i == iseq && *c == class)
        {
            return slot;
        }
        let slot = Box::into_raw(Box::new(0u64)) as u64;
        self.late_direct_calls.push((iseq, class, slot));
        slot
    }

    /// The call itself. `jit_entry` (an x86 `DestLabel`) is unused; the
    /// aarch64 twin is `jit_slot` — the guard-free dispatch-slot address for a
    /// callee already compiled for this call site's statically-guarded
    /// receiver class. When present, `a64_do_call` dispatches through it,
    /// skipping the wrapper's counter logic and redundant `self.class`
    /// re-guard (see `a64_do_call`); otherwise it calls the wrapper `codeptr`
    /// as before.
    ///
    /// Like x86, the call's return address is recorded under `evict` for the
    /// following `ChainExit`: when a basic op is redefined *inside* the callee,
    /// the caller's own compiled body (inline integer arithmetic, folds) is
    /// stale the moment the callee returns, and the callee's entry guards
    /// cannot protect the *caller*. `Codegen::chain_deopt` finds this frame's
    /// return address in `chain_deopt_table` and converts the frame to an
    /// interpreter frame instead of letting it resume stale code.
    pub(in crate::codegen::jitgen) fn emit_call(
        &mut self,
        codeptr: CodePtr,
        is_iseq: bool,
        callee_pc: Option<BytecodePtrBase>,
        call_site_bc_ptr: BytecodePtr,
        _jit_entry: Option<DestLabel>,
        jit_slot: Option<u64>,
        evict: AsmEvict,
    ) -> Option<CodePtr> {
        // A call from inside a frameless window (a leaf builtin,
        // `JitContext::leaf_call`) needs nothing around it: x29 and the LFP
        // stay this frame's for the body (`inline_frame_enter`), so the pop
        // after the call reads this frame's control frame and LFP through
        // x29 as it should, and the callee saves the real frame pointer.
        let return_addr =
            self.a64_do_call(codeptr, is_iseq, callee_pc, call_site_bc_ptr, jit_slot);
        self.set_deopt_with_return_addr(return_addr, evict);
        // A late body is reached through `jit_slot` here (no branch is
        // repatched on aarch64).
        None
    }

    /// Keyword-rest fixup: if the `slot` is nil, replace it with a fresh empty
    /// Hash (runtime::empty_hash, no args, result in x0). Mirrors the x86 inline
    /// path (no xmm save — no xmm is live at kw-rest setup). Bails on an
    /// out-of-range frame offset.
    pub(in crate::codegen::jitgen) fn emit_check_kw_rest(&mut self, slot: SlotId) {
        let lfp = GP::R14.a64().0; // x22
        let off = slot.0 as u32 * 8 + LFP_SELF as u32;
        let exit = self.jit.label();
        let f = runtime::empty_hash as *const () as u64;
        self.a64_frame_load(11, lfp, off);
        monoasm_arm64!(&mut self.jit,
            cmp x11, #(NIL_VALUE);       // slot == nil ?
        );
        self.jit.bcond_label(monoasm::Cond::Ne, &exit); // not nil -> keep
        monoasm_arm64!(&mut self.jit,
            str x30, [sp, #-16]!;
            mov x9, (f);
            blr x9;                      // x0 = {}
            ldr x30, [sp], #16;
        );
        self.a64_frame_store(0, lfp, off); // slot = {}
        monoasm_arm64!(&mut self.jit,
        exit:
        );
    }

    ///
    /// The guard in front of a `recv.call(..)` compiled as a yield
    /// (`AsmInst::Yield` with `proc`): the value in *slot* is a Proc with
    /// a block body of its own, over an outer frame. Anything else leaves
    /// through *deopt* — a `Symbol#to_proc` Proc above all, left to the native
    /// `Proc#call` (see the x86 twin). The value is left in `GP::Rdi`
    /// (x4) for the exit's record; clobbers x9.
    ///
    pub(crate) fn guard_block_proc(&mut self, slot: SlotId, deopt: &DestLabel) {
        let lfp = GP::R14.a64().0; // x22
        let r = GP::Rdi.a64().0;
        self.a64_frame_load(r, lfp, conv(slot) as u32);
        monoasm_arm64!(&mut self.jit,
            mov x9, #(0b111);
            and x9, x(r), x9;
            cbnz x9, deopt;
            ldrb w9, [x(r), #(RVALUE_OFFSET_TY as u32)];
            cmp x9, #(ObjTy::PROC.get() as u32);
        );
        self.jit.bcond_label(monoasm::Cond::Ne, deopt);
        monoasm_arm64!(&mut self.jit,
            ldr w9, [x(r), #(PROC_FUNCID_OFFSET as u32)];
            cmp x9, #(SYMBOL_TO_PROC_BODY_FUNCID.get());
        );
        self.jit.bcond_label(monoasm::Cond::Eq, deopt);
        monoasm_arm64!(&mut self.jit,
            ldr x9, [x(r), #(PROC_OUTER_OFFSET as u32)];
            cbz x9, deopt;
        );
    }

    /// Lower the generic `Yield` (block call whose target is resolved at runtime
    /// via `get_yield_data`). Mirrors x86 `gen_yield`: resolve the outer frame
    /// and function ID, build the callee block frame, bind arguments, then call the
    /// block's funcdata indirectly. Like every other machine-level call, the
    /// block call's return address is recorded under `evict` for the following
    /// `ChainExit` (see `emit_call`) — a yielded block can redefine a basic op,
    /// and the yielding frame must then be converted to an interpreter frame
    /// instead of resuming its stale compiled continuation. Registering here
    /// also keeps the `register_chain_exit` invariant that every `ChainExit`'s
    /// evict id was registered by its own site in the same block (AsmEvict ids
    /// restart per block, so an unregistered producer would read a stale
    /// same-id entry from `asm_return_addr_table` and give an unrelated live
    /// call site the wrong replay data). `error` catches a missing block, an
    /// argument error, or a callee raise. Bails on an out-of-range
    /// callee-frame offset.
    pub(in crate::codegen::jitgen) fn emit_yield(
        &mut self,
        callid: CallSiteId,
        simple: Option<(SlotId, usize)>,
        proc: Option<SlotId>,
        splat: Option<SlotId>,
        error: &DestLabel,
        evict: AsmEvict,
    ) {
        // Closely mirrors the proven VM `a64_op_yield`. x25/x26 are callee-saved
        // and used by neither the JIT global set (x19-x23) nor JIT'd code, so
        // they survive the C calls and hold the outer LFP / funcdata. The
        // continuation frame is already reserved by the surrounding
        // fpr_save_cont, so no extra push here.
        let lfp = GP::R14.a64().0; // x22
        let f_yield = runtime::get_yield_data as *const () as u64;
        let f_args = if simple.is_some() {
            runtime::jit_handle_arguments_no_block_for_yield as *const () as u64
        } else {
            runtime::jit_handle_arguments_no_block as *const () as u64
        };
        let symbol = self.jit.label();
        let done = self.jit.label();
        let slow = self.jit.label();
        let resolved = self.jit.label();
        let in_block = self.jit.label();
        let proxy = self.jit.label();
        // `yield x` to a bare `&:sym`: `x.sym`, with no call site to read.
        let symbol1 = match simple {
            Some((args, 1)) if proc.is_none() => Some((args, self.jit.label())),
            _ => None,
        };
        // x0 = outer Lfp, x1 = FuncId at `resolved`. Twin of the head of
        // x86 `gen_yield`: a Proc (the receiver of a `call` compiled as a
        // yield, `proc`, or the block of a method body) is resolved here,
        // the block literal of a caller and a `yield` written inside a
        // block by the shared `yield_block` / `yield_proxy`, and
        // `get_yield_data` is left with a Symbol, an object to convert, a
        // literal in another fiber, and the errors.
        if let Some(proc) = proc {
            // A Proc with a body of its own and an outer frame:
            // `guard_block_proc` has just said so.
            self.a64_frame_load(0, lfp, conv(proc) as u32);
            monoasm_arm64!(&mut self.jit,
                ldr w1, [x0, #(PROC_FUNCID_OFFSET as u32)];
                ldr x0, [x0, #(PROC_OUTER_OFFSET as u32)];
            );
        } else {
            self.a64_frame_load(0, lfp, LFP_OUTER as u32);
            monoasm_arm64!(&mut self.jit, cbnz x0, in_block;);
            self.a64_frame_load(0, lfp, LFP_BLOCK as u32);
            if let Some((_, symbol1)) = &symbol1 {
                let symbol1 = symbol1.clone();
                monoasm_arm64!(&mut self.jit,
                    mov x9, #(0xff);
                    and x9, x0, x9;
                    cmp x9, #(TAG_SYMBOL as u32);
                );
                self.jit.bcond_label(monoasm::Cond::Eq, &symbol1);
            }
            monoasm_arm64!(&mut self.jit,
                tbnz x0, #(0), proxy;                         // a block literal of a caller
                cbz x0, slow;                                 // no block
                mov x9, #(0b111);
                and x9, x0, x9;
                cbnz x9, slow;                                // another immediate
                ldrb w9, [x0, #(RVALUE_OFFSET_TY as u32)];
                cmp x9, #(ObjTy::PROC.get() as u32);
            );
            self.jit.bcond_label(monoasm::Cond::Ne, &slow);
            monoasm_arm64!(&mut self.jit,
                ldr w1, [x0, #(PROC_FUNCID_OFFSET as u32)];
                ldr x0, [x0, #(PROC_OUTER_OFFSET as u32)];
                cbz x0, slow;
                // A `Symbol#to_proc` Proc: the named method is called
                // from this frame, x0 being the symbol's frame.
                cmp x1, #(SYMBOL_TO_PROC_BODY_FUNCID.get());
            );
            self.jit.bcond_label(monoasm::Cond::Eq, &symbol);
        }
        self.jit.bind_label(resolved.clone());
        // `&:sym` answers no FuncId, the symbol's frame in x0: the named
        // method is called straight from this frame, with no block frame
        // between (`yield_symbol_proc`).
        monoasm_arm64!(&mut self.jit, cbz x1, symbol;);
        monoasm_arm64!(&mut self.jit, mov x25, x0;); // outer (callee-saved)
        // get_func_data: FuncId (x1) -> &FuncData (x9 -> x26).
        monoasm_arm64!(&mut self.jit, mov x2, x1;);
        self.a64_get_func_data_x2(); // x9 = &FuncData (clobbers x10, x11)
        monoasm_arm64!(&mut self.jit, mov x26, x9;);
        // Build the callee block frame fields below sp (outer/svar/block/
        // self/meta). self is inherited from the outer frame.
        monoasm_arm64!(&mut self.jit,
            mov x12, (0u64);
            sub x11, sp, #((RSP_LOCAL_FRAME + LFP_OUTER) as u32);
            str x25, [x11];
            sub x11, sp, #((RSP_LOCAL_FRAME + LFP_SVAR) as u32);
            str x12, [x11];
            sub x11, sp, #((RSP_LOCAL_FRAME + LFP_BLOCK) as u32);
            str x12, [x11];
            sub x10, x25, #(LFP_SELF as u32);
            ldr x10, [x10];
            sub x11, sp, #((RSP_LOCAL_FRAME + LFP_SELF) as u32);
            str x10, [x11];
            ldr x10, [x26, #(FUNCDATA_META as u32)];
            sub x11, sp, #((RSP_LOCAL_FRAME + LFP_META) as u32);
            str x10, [x11];
        );
        // A block taking exactly the values yielded, and nothing else: they
        // are copied into its frame here (the test
        // `jit_handle_arguments_no_block_for_yield` itself begins with).
        // A block of that kind handed another count of values is bound in
        // machine code too: nothing at all for one without a parameter
        // (`n.times do .. end`), otherwise by the interpreter's stub
        // (`vm_bind_args`). A lone value for several parameters, and any
        // other block, go to the helper. Twin of x86 `gen_yield`.
        let args_done = self.jit.label();
        if let Some((args, pos_num)) = simple
            && pos_num <= 8
        {
            let helper = self.jit.label();
            let other = self.jit.label();
            let stub = self.jit.label();
            monoasm_arm64!(&mut self.jit,
                ldrb w9, [x26, #((FUNCDATA_META + META_KIND) as u32)];
                tbz w9, #(4), helper;                     // not a simple iseq -> helper
                ldrh w9, [x26, #(FUNCDATA_MIN as u32)];    // callee min arity
                cmp w9, #(pos_num as u32);
            );
            self.jit.bcond_label(monoasm::Cond::Ne, &other);
            monoasm_arm64!(&mut self.jit, sub x13, sp, #(RSP_LOCAL_FRAME as u32);); // callee LFP base
            for k in 0..pos_num {
                self.a64_frame_load(9, lfp, conv(args + k) as u32);
                self.a64_frame_store(9, 13, (LFP_ARG0 + 8 * k as i32) as u32);
            }
            self.jit.b_label(&args_done);
            // w9: the callee's required parameters, another count than
            // the values; the flags are still the comparison's.
            self.jit.bind_label(other);
            if pos_num == 1 {
                // A lone value for several parameters may be an Array to
                // spread.
                self.jit.bcond_label(monoasm::Cond::Hi, &helper);
            }
            monoasm_arm64!(&mut self.jit,
                // A block (bit 2 of the kind byte) without a parameter:
                // nothing to bind.
                cbnz x9, stub;
                ldrb w9, [x26, #((FUNCDATA_META + META_KIND) as u32)];
                tbnz w9, #(2), args_done;
            );
            self.jit.bind_label(stub);
            // x9: the number of values, x10: the address of the first
            // one, x14: the callee's `Meta`, x15: &FuncData.
            let bind = self.vm_bind_args.clone();
            self.a64_addr_sub(10, lfp, conv(args) as u32);
            monoasm_arm64!(&mut self.jit,
                mov x9, (pos_num as u64);
                ldr x14, [x26, #(FUNCDATA_META as u32)];
                mov x15, x26;
                bl bind;
                cbnz x0, args_done;
            );
            self.jit.bind_label(helper);
        } else if simple.is_none()
            && let Some(arg) = splat
        {
            // `yield(*vs)` to a block taking exactly `vs.size` values and
            // nothing else: copied from the Array's buffer. Twin of x86
            // `gen_yield`, which has the cases this leaves to the helper.
            let generic = self.jit.label();
            let copy = self.jit.label();
            let copy_loop = self.jit.label();
            monoasm_arm64!(&mut self.jit,
                ldrb w9, [x26, #((FUNCDATA_META + META_KIND) as u32)];
                tbz w9, #(4), generic;                    // not a simple iseq -> generic
            );
            self.a64_frame_load(11, lfp, conv(arg) as u32);
            monoasm_arm64!(&mut self.jit,
                mov x9, (0b111u64);
                and x9, x11, x9;
                cbnz x9, generic;
                ldrb w9, [x11, #(RVALUE_OFFSET_TY as u32)];
                cmp x9, #(ObjTy::ARRAY.get() as u32);
            );
            self.jit.bcond_label(monoasm::Cond::Ne, &generic);
            monoasm_arm64!(&mut self.jit,
                // len -> x14, data ptr -> x15 (inline vs heap storage select)
                ldr x14, [x11, #(RVALUE_OFFSET_ARY_CAPA as u32)];
                ldr x9, [x11, #(RVALUE_OFFSET_HEAP_LEN as u32)];
                cmp x14, #(ARRAY_INLINE_CAPA as u32);
                csel x14, x9, x14, gt;
                add x15, x11, #(RVALUE_OFFSET_INLINE as u32);
                ldr x9, [x11, #(RVALUE_OFFSET_HEAP_PTR as u32)];
                csel x15, x9, x15, gt;
                ldrh w9, [x26, #(FUNCDATA_MIN as u32)];    // callee min arity
                cmp x14, x9;
            );
            self.jit.bcond_label(monoasm::Cond::Ne, &generic);
            monoasm_arm64!(&mut self.jit,
                cbz x14, args_done;
                sub x9, x14, #(1);
                lsl x9, x9, #(3);
                add x9, x15, x9;
                ldr x12, [x9];
                mov x9, (0b111u64);
                and x9, x12, x9;
                cbnz x9, copy;
                ldrb w9, [x12, #(RVALUE_OFFSET_TY as u32)];
                cmp x9, #(ObjTy::HASH.get() as u32);
            );
            self.jit.bcond_label(monoasm::Cond::Ne, &copy);
            monoasm_arm64!(&mut self.jit,
                ldrb w9, [x12, #((RVALUE_OFFSET_TY + 1) as u32)];
                mov x10, #(HASH_R2K_BIT as u32);
                and x9, x9, x10;
                cbnz x9, generic;
            copy:
                sub x13, sp, #((RSP_LOCAL_FRAME + LFP_ARG0) as u32);
            copy_loop:
                ldr x12, [x15];
                str x12, [x13];
                add x15, x15, #(8);
                sub x13, x13, #(8);
                sub x14, x14, #(1);
                cbnz x14, copy_loop;
            );
            self.jit.b_label(&args_done);
            self.jit.bind_label(generic);
        }
        // jit_handle_arguments_no_block(vm, globals, caller_lfp, callee_lfp,
        // callid). callee_lfp is computed before the dynamic callee-scratch
        // reservation; the pre-reservation sp is saved in x25 and restored
        // afterwards (x26 survives as fdata).
        monoasm_arm64!(&mut self.jit,
            sub x3, sp, #(RSP_LOCAL_FRAME as u32);   // callee_lfp
            mov x25, sp;                             // save sp (outer no longer needed)
            ldrh w10, [x26, #(FUNCDATA_OFS as u32)];
            lsl x10, x10, #(4);
            add x10, x10, #(16);                     // 16-aligned reservation
            sub x11, x25, x10;
            mov sp, x11;
            mov x0, x19;
            mov x1, x20;
        );
        self.a64_lfp_into(2); // caller LFP
        monoasm_arm64!(&mut self.jit,
            mov x4, (callid.get() as u64);
            mov x9, (f_args);
            blr x9;                                  // x0 = Option<Value>
            mov sp, x25;                             // restore sp
        );
        self.emit_handle_error(error); // argument error -> error
        self.jit.bind_label(args_done);
        // call_funcdata (indirect, fdata in x26): push the control frame, set
        // the callee LFP/PC, blr the codeptr, then restore the caller frame
        // (cfp from the saved prev slot, lfp from x29 == the JIT frame pointer).
        monoasm_arm64!(&mut self.jit,
            ldr x10, [x19, #(EXECUTOR_CFP as u32)];
            sub x11, sp, #(RSP_CFP as u32);
            str x10, [x11];
            str x11, [x19, #(EXECUTOR_CFP as u32)];
            sub x22, sp, #(RSP_LOCAL_FRAME as u32);
            sub x10, sp, #((RSP_CFP + CFP_LFP) as u32);
            str x22, [x10];
            sub x3, x21, #(16u32);                       // x3 = pc arg (call-site bc ptr) for with-pc callees
            ldr x21, [x26, #(FUNCDATA_PC as u32)];        // PC <- callee pc
            ldr x10, [x26, #(FUNCDATA_CODEPTR as u32)];
            blr x10;                                       // result in x0
        );
        let return_addr = self.jit.get_current_address();
        monoasm_arm64!(&mut self.jit,
            sub x11, sp, #(RSP_CFP as u32);
            ldr x10, [x11];
            str x10, [x19, #(EXECUTOR_CFP as u32)];
            sub x10, x29, #((BP_CFP + CFP_LFP) as u32);
            ldr x22, [x10];
        );
        self.jit.b_label(&done);

        // yield_symbol_proc(vm, globals, callid, caller_lfp, outer) -> x0 =
        // Option<Value>. Inline and branched around, as the proxy path of
        // `method_object_call_inline` is.
        self.jit.bind_label(symbol);
        monoasm_arm64!(&mut self.jit,
            mov x4, x0;                               // outer: the symbol's frame
            mov x0, x19;
            mov x1, x20;
            mov x2, (callid.get() as u64);
        );
        self.a64_lfp_into(3);
        monoasm_arm64!(&mut self.jit,
            str x30, [sp, #-16]!;
            // In a helper that may run Ruby: `Executor::jit_helper_cfp`.
            ldr x10, [x19, #(EXECUTOR_CFP as u32)];
            str x10, [x19, #(EXECUTOR_JIT_HELPER_CFP as u32)];
            mov x9, (runtime::yield_symbol_proc as *const () as u64);
            blr x9;
            str xzr, [x19, #(EXECUTOR_JIT_HELPER_CFP as u32)];
            ldr x30, [sp], #16;
        );
        self.jit.b_label(&done);

        if proc.is_none() {
            // `yield` inside a block, and to the block literal of a
            // caller: x0 = outer Lfp (0: not answered), x1 = FuncId.
            let yield_block = self.yield_block.clone();
            let yield_proxy = self.yield_proxy.clone();
            // (x30 is this unit's own return address: kept across the
            // `bl`, as around every helper call here.)
            self.jit.bind_label(in_block);
            monoasm_arm64!(&mut self.jit, str x30, [sp, #-16]!;);
            self.a64_far_branch(&yield_block, true);
            monoasm_arm64!(&mut self.jit,
                ldr x30, [sp], #16;
                cbnz x0, resolved;
                b slow;
            );
            self.jit.bind_label(proxy);
            monoasm_arm64!(&mut self.jit,
                mov x10, x(lfp);
                str x30, [sp, #-16]!;
            );
            self.a64_far_branch(&yield_proxy, true);
            monoasm_arm64!(&mut self.jit,
                ldr x30, [sp], #16;
                cbnz x0, resolved;
            );
            self.jit.bind_label(slow);
            // get_yield_data(vm, globals) -> x0 = outer Lfp, x1 = FuncId.
            monoasm_arm64!(&mut self.jit,
                mov x0, x19;
                mov x1, x20;
                str x30, [sp, #-16]!;
                mov x9, (f_yield);
                blr x9;
                ldr x30, [sp], #16;
            );
            self.a64_resolve_invalidated_outer(0);
            self.emit_handle_error(error); // null outer (no block given) -> error
            self.jit.b_label(&resolved);
        }

        if let Some((args, symbol1)) = symbol1 {
            // yield_symbol_proc1(vm, globals, recv, symbol, callid) -> x0 =
            // Option<Value>.
            self.jit.bind_label(symbol1);
            monoasm_arm64!(&mut self.jit, mov x3, x0;); // the Symbol
            self.a64_frame_load(2, lfp, conv(args) as u32); // the value yielded
            monoasm_arm64!(&mut self.jit,
                mov x0, x19;
                mov x1, x20;
                mov x4, (callid.get() as u64);
                str x30, [sp, #-16]!;
                // In a helper that may run Ruby: `Executor::jit_helper_cfp`.
                ldr x10, [x19, #(EXECUTOR_CFP as u32)];
                str x10, [x19, #(EXECUTOR_JIT_HELPER_CFP as u32)];
                mov x9, (runtime::yield_symbol_proc1 as *const () as u64);
                blr x9;
                str xzr, [x19, #(EXECUTOR_JIT_HELPER_CFP as u32)];
                ldr x30, [sp], #16;
            );
        }
        self.jit.bind_label(done);
        self.set_deopt_with_return_addr(return_addr, evict);
    }

    // ---- callee-frame argument stores ([sp + (ofs - RSP_LOCAL_FRAME)]) ------
    // Used by the inline argument-setup fast path (fetch_for_callee).

    /// `&block` proxy: materialize the current method's block handler into
    /// `ret`. Walk `outer` outer-frame links to reach the method LFP (x0), load
    /// its block slot ([lfp - LFP_BLOCK]); if the low bit is set (already a
    /// BlockHandler proxy rather than a frame pointer) bump the nesting tag by
    /// `(outer << 2) + 2`. No runtime call, no xmm pressure. Bails on an
    /// out-of-range frame offset or nesting tag immediate.
    pub(in crate::codegen::jitgen) fn emit_block_arg_proxy(
        &mut self,
        ret: SlotId,
        outer: usize,
        slot: SlotId,
    ) {
        let lfp = GP::R14.a64().0; // x22
        let rax = GP::Rax.a64().0; // x0
        let off = ret.0 as u32 * 8 + LFP_SELF as u32;
        let tag = ((outer << 2) + 2) as u32;
        // get_method_lfp(outer): x0 <- method LFP (walk `outer` outer links).
        if outer == 0 {
            self.a64_lfp_into(rax);
        } else {
            self.a64_get_outer(outer, lfp, rax);
        }
        let exit = self.jit.label();
        // The parameter's slot (`slot` != 0): an assigned value is the
        // answer; an empty slot (0, never assigned) means the block handler.
        if slot.0 != 0 {
            let from_frame = self.jit.label();
            let slot_off = slot.0 as u32 * 8 + LFP_SELF as u32;
            self.a64_frame_load(11, rax, slot_off); // x11 <- [x0 - slot_off]
            monoasm_arm64!(&mut self.jit,
                cbz x11, from_frame;
                mov x(rax), x11;
                b exit;
                from_frame:
            );
        }
        // block_arg_proxy(outer): x0 <- [x0 - LFP_BLOCK]; if (x0 & 1) bump tag.
        monoasm_arm64!(&mut self.jit,
            ldur x(rax), [x(rax), #(-(LFP_BLOCK as i32))];
            mov x11, (1u64);
            tst x(rax), x11;             // Z = ((x0 & 1) == 0)
        );
        self.jit.bcond_label(monoasm::Cond::Eq, &exit);
        if tag <= 4095 {
            monoasm_arm64!(&mut self.jit, add x(rax), x(rax), #(tag););
        } else {
            monoasm_arm64!(&mut self.jit, mov x11, (tag as u64); add x(rax), x(rax), x11;);
        }
        monoasm_arm64!(&mut self.jit, exit:);
        // store_rax(ret): [lfp - off] <- x0
        self.a64_frame_store(rax, lfp, off);
    }

    /// rax <- the `&block` parameter as a condition, or with `yields`,
    /// whether `blk.call` on it is a `yield` (`AsmInst::BlockParamTest`;
    /// x86 `emit_block_param_test`). Scratch: x9..x11.
    pub(in crate::codegen::jitgen) fn emit_block_param_test(
        &mut self,
        outer: usize,
        slot: SlotId,
        yields: bool,
    ) {
        let lfp = GP::R14.a64().0; // x22
        let rax = GP::Rax.a64().0; // x0
        let slot_off = slot.0 as u32 * 8 + LFP_SELF as u32;
        let exit = self.jit.label();
        // x9 <- the LFP of the frame that owns the parameter.
        if outer == 0 {
            self.a64_lfp_into(9);
        } else {
            self.a64_get_outer(outer, lfp, 9);
        }
        if yields {
            monoasm_arm64!(&mut self.jit, mov x(rax), #(FALSE_VALUE););
            if slot.0 != 0 {
                self.a64_frame_load(11, 9, slot_off);
                monoasm_arm64!(&mut self.jit, cbnz x11, exit;);
            }
            self.a64_block_param_yieldable(9, &exit);
            monoasm_arm64!(&mut self.jit, mov x(rax), #(TRUE_VALUE););
        } else {
            if slot.0 != 0 {
                self.a64_frame_load(rax, 9, slot_off);
                monoasm_arm64!(&mut self.jit, cbnz x(rax), exit;);
            }
            monoasm_arm64!(&mut self.jit,
                ldur x11, [x9, #(-(LFP_BLOCK as i32))];
                mov x(rax), #(NIL_VALUE);
                cbz x11, exit;
                cmp x11, #(NIL_VALUE);
            );
            self.jit.bcond_label(monoasm::Cond::Eq, &exit);
            monoasm_arm64!(&mut self.jit, mov x(rax), #(TRUE_VALUE););
        }
        self.jit.bind_label(exit);
    }

    /// Branch to `no` unless the block of the frame whose LFP is in
    /// `x(owner)` can be yielded to for a `blk.call`: a literal block's
    /// proxy or a bare Symbol (an immediate; no block is 0 or nil, and a
    /// Proc is called as one), with `Proc#call` still the builtin.
    /// Scratch: x10, x11 (`owner` must be neither).
    fn a64_block_param_yieldable(&mut self, owner: u32, no: &DestLabel) {
        monoasm_arm64!(&mut self.jit,
            ldur x11, [x(owner), #(-(LFP_BLOCK as i32))];
            mov x10, (0b111u64);
            tst x11, x10;
        );
        self.jit.bcond_label(monoasm::Cond::Eq, no);
        monoasm_arm64!(&mut self.jit, cmp x11, #(NIL_VALUE););
        self.jit.bcond_label(monoasm::Cond::Eq, no);
        let no = no.clone();
        monoasm_arm64!(&mut self.jit,
            mov x10, (GLOBALS_PROC_CALL_REDEFINED as u64);
            add x10, x20, x10;            // x20 = &Globals
            ldrb w10, [x10];
            cbnz x10, no;
        );
    }

    /// *ret* <- the receiver of `blk.call` on the `&block` parameter
    /// (`AsmInst::BlockParamRecv`; x86 `emit_block_param_recv`). No
    /// `select_page`: the helper call is laid out inline and skipped when
    /// the call is a `yield`.
    pub(in crate::codegen::jitgen) fn emit_block_param_recv(
        &mut self,
        ret: SlotId,
        outer: usize,
        slot: SlotId,
        using_fpr: UsingFpr,
        pc: BytecodePtr,
        deopt: &DestLabel,
    ) {
        let lfp = GP::R14.a64().0; // x22
        let rax = GP::Rax.a64().0; // x0
        let off = ret.0 as u32 * 8 + LFP_SELF as u32;
        let slow = self.jit.label();
        let exit = self.jit.label();
        if outer == 0 {
            self.a64_lfp_into(9);
        } else {
            self.a64_get_outer(outer, lfp, 9);
        }
        if slot.0 != 0 {
            let slot_off = slot.0 as u32 * 8 + LFP_SELF as u32;
            self.a64_frame_load(11, 9, slot_off);
            monoasm_arm64!(&mut self.jit, cbnz x11, slow;);
        }
        self.a64_block_param_yieldable(9, &slow);
        // The call is a `yield`: nothing reads the receiver.
        monoasm_arm64!(&mut self.jit,
            mov x(rax), #(TRUE_VALUE);
            b exit;
        );
        self.jit.bind_label(slow);
        self.emit_fpr_save(using_fpr, false);
        monoasm_arm64!(&mut self.jit,
            mov x0, x19;          // vm
            mov x1, x20;          // globals
        );
        self.a64_lfp_into(2);
        monoasm_arm64!(&mut self.jit,
            mov x3, (pc.as_ptr() as u64);
            str x30, [sp, #-16]!;
            mov x9, (runtime::block_param_recv_ready as *const () as u64);
            blr x9;               // x0 = Option<Value>
            ldr x30, [sp], #16;
        );
        self.emit_fpr_restore(using_fpr, false);
        let deopt = deopt.clone();
        monoasm_arm64!(&mut self.jit, cbz x(rax), deopt;);
        self.jit.bind_label(exit);
        self.a64_frame_store(rax, lfp, off);
    }

    /// `&block` captured as a Proc value: runtime::block_arg(vm, globals, lfp,
    /// call_site) materializes the current frame's block handler into a Proc
    /// (promoting the frame to the heap if needed). The Option<Value> result is
    /// stored to `ret` after a HandleError. The live xmm pool is saved/restored
    /// around the C call (restore placed before the HandleError branch so the
    /// side exit writes the live floats back from the pool); bails only on an
    /// out-of-range frame offset. With `forward`, runtime::block_arg_forward
    /// instead: the block handler of the frame `outer` levels up, re-encoded
    /// to be passed on (`BlockArgProxy` with `outer > 0`).
    pub(in crate::codegen::jitgen) fn emit_block_arg(
        &mut self,
        ret: SlotId,
        using_fpr: UsingFpr,
        call_site_bc_ptr: BytecodePtr,
        error: &DestLabel,
        forward: bool,
    ) {
        let lfp = GP::R14.a64().0; // x22
        let off = ret.0 as u32 * 8 + LFP_SELF as u32;
        let cs = call_site_bc_ptr.as_ptr() as u64;
        let f = if forward {
            runtime::block_arg_forward as *const () as u64
        } else {
            runtime::block_arg as *const () as u64
        };
        self.emit_fpr_save(using_fpr, false);
        monoasm_arm64!(&mut self.jit,
            mov x0, x19;          // vm
            mov x1, x20;          // globals
        );
        self.a64_lfp_into(2); // caller LFP
        monoasm_arm64!(&mut self.jit,
            mov x3, (cs);         // call-site bc ptr
            str x30, [sp, #-16]!;
            mov x9, (f);
            blr x9;               // x0 = Option<Value>
            ldr x30, [sp], #16;
        );
        self.emit_fpr_restore(using_fpr, false);
        self.emit_handle_error(error);
        let rax = GP::Rax.a64().0;
        self.a64_frame_store(rax, lfp, off); // ret <- Proc
    }
}
