use super::*;

impl Codegen {
    ///
    /// Compile the Ruby method.
    ///
    pub(super) fn compile_method(
        &mut self,
        globals: &mut Globals,
        iseq_id: ISeqId,
        self_class: ClassId,
        jit_entry: DestLabel,
        class_version: u32,
        is_recompile: Option<RecompileReason>,
    ) -> Option<(
        Vec<InlineCacheEntry>,
        Vec<ClassId>,
        DestLabel,
        ConstSalvageMap,
    )> {
        self.compile(
            globals,
            iseq_id,
            self_class,
            None,
            jit_entry,
            class_version,
            is_recompile,
        )
    }

    #[cfg(target_arch = "x86_64")]
    pub(super) fn gen_compile_patch(
        &mut self,
        no_compile_exit: &DestLabel,
        entry: &DestLabel,
        counter: i32,
    ) -> (DestLabel, DestLabel) {
        let counter = self.jit.data_i32(counter);
        let cont = self.jit.label();
        let patch_point_addr = self.jit.get_current_address();
        monoasm! { &mut self.jit,
        entry:
            jmp cont;
        cont:
            subl [rip + counter], 1;
            jne no_compile_exit;

            // hot enough overall: profile this self-class and compile only if
            // *it* (not just any class) is hot. jit_profile_patch re-arms the
            // counter (rcx) when the class isn't hot yet, so the stub keeps
            // interpreting and samples again later.
            movq rdi, r12;
            movq rsi, r14;
            movq rdx, (patch_point_addr.as_ptr());
            lea  rcx, [rip + counter];
            subq rsp, 4088;
            movq rax, (jit_profile_patch as *const ());
            call rax;
            addq rsp, 4088;
            jmp entry;
        }
        (cont, counter)
    }

    ///
    /// Put the method-JIT warm-up stub back in front of the wrapper whose
    /// entry is at *entry*, with a full warm-up count, after a basic-op
    /// redefinition evicted the method's compiled code. The method then
    /// interprets, warms up and compiles again — now without the redefined
    /// operator inlined — like a method that was never compiled. Returns
    /// `false` when the wrapper has no stub (`--no-jit`, a trivial body).
    ///
    pub(crate) fn rearm_jit_stub(&mut self, entry: monoasm::CodePtr) -> bool {
        let Some(stub) = self.jit_stubs.get(&(entry.as_ptr() as u64)).cloned() else {
            return false;
        };
        #[cfg(target_arch = "x86_64")]
        {
            let counter = self.jit.get_label_address(&stub.counter).as_ptr() as *mut i32;
            // SAFETY: the stub's counter is a 4-byte JIT data word the stub
            // itself decrements in place, alive for the process.
            unsafe { *counter = count_start_compile() };
            self.jit.apply_jmp_patch_address(entry, &stub.cont);
        }
        #[cfg(target_arch = "aarch64")]
        {
            // The wrapper's dispatch slot was zeroed by the eviction
            // (`ISeqInfo::drop_jit_code`), so the wrapper is counting again.
            // SAFETY: heap-leaked i32 created by `gen_wrapper`, alive for the
            // process; written under the GVL like every JIT word.
            unsafe { *(stub.counter as *mut i32) = count_start_compile() };
        }
        true
    }


    ///
    /// Generate code for recompilation of the loop / method.
    ///
    /// The stub itself is two instructions: the request goes to the shared
    /// `JitModule::recompile_thunk` in rax (see [`RecompileRequest`]).
    ///
    /// ### in
    /// - r12: &mut Globals
    /// - r14: Lfp
    ///
    /// ### destroy
    /// - rax
    ///
    #[cfg(target_arch = "x86_64")]
    pub(super) fn gen_recompile(
        &mut self,
        position: Option<BytecodePtr>,
        label: DestLabel,
        reason: RecompileReason,
        with_recovery: Option<(DestLabel, DestLabel)>,
    ) {
        self.jit.bind_label(label);
        if let Some(pc) = position {
            self.call_recompile_thunk(RecompileRequest::recompile_loop(pc, reason));
        } else if let Some((recover, unit_word)) = with_recovery {
            // The unit's own version word, so that a frame of a unit a
            // recompile has replaced is not resumed in place (#2520).
            let unit_word = self.jit.get_label_address(&unit_word).as_ptr() as u64;
            self.call_recompile_thunk(RecompileRequest::recompile_method_with_recovery(
                unit_word, reason,
            ));
            monoasm!( &mut self.jit,
                testq rax, rax;
                jnz recover;
            );
        } else {
            self.call_recompile_thunk(RecompileRequest::recompile_method(reason));
        }
    }

    ///
    /// Salvage-only miss handler for a constant-version guard: re-validate the
    /// unit's folded constants and, if they all still hold, re-stamp its
    /// version word. Never recompiles.
    ///
    /// This is what a block-style root gets. Its whole-method recompile entry
    /// would rebuild the wrong frame shape, so it used to take a bare deopt
    /// with no healing at all — and since the global const version never moves
    /// back, such a unit then failed its guard on *every* later call, for the
    /// rest of the process. Salvage reads the unit's recorded folds, compares
    /// them against the live constants and writes one word; it builds no
    /// frame, so the reason block roots cannot recompile does not apply.
    ///
    /// ### in
    /// - r12: &mut Globals
    /// - r14: Lfp
    ///
    /// ### destroy
    /// - rax
    ///
    #[cfg(target_arch = "x86_64")]
    pub(super) fn gen_salvage_const(&mut self, label: DestLabel) {
        self.jit.bind_label(label);
        self.call_recompile_thunk(RecompileRequest::salvage_const());
    }

    #[cfg(target_arch = "x86_64")]
    pub(super) fn gen_recompile_specialized(
        &mut self,
        idx: usize,
        label: DestLabel,
        reason: RecompileReason,
    ) {
        self.jit.bind_label(label);
        self.call_recompile_thunk(RecompileRequest::recompile_specialized(idx, reason));
    }

    ///
    /// Hand *req* to the shared recompile thunk.
    ///
    /// Every recompile / salvage point of a compiled unit ends up here, and
    /// a unit has about a dozen of them. Each used to carry its own copy of
    /// the register save and restore around the call (44 instructions, some
    /// 400 bytes): more than half of the bytes of a small unit, and a sixth
    /// of the time it took to compile one.
    ///
    /// ### destroy
    /// - rax (the entry's answer; meaningful for
    ///   `RecompileRequest::recompile_method_with_recovery` only)
    ///
    #[cfg(target_arch = "x86_64")]
    fn call_recompile_thunk(&mut self, req: RecompileRequest) {
        let thunk = self.jit.recompile_thunk.clone();
        monoasm!( &mut self.jit,
            movq rax, (req.0);
            call thunk;
        );
    }

    #[cfg(target_arch = "x86_64")]
    pub(super) fn gen_compile_loop(&mut self, entry: &DestLabel, cont: &DestLabel) {
        use crate::bytecode::layout::{BC_SIZE, LOOP_JIT_ENTRY};
        let run = self.jit.label();
        monoasm!( &mut self.jit,
        entry:
            movq rdi, r12;
            movq rsi, r14;
            lea  rdx, [r13 - 16];
            movq rax, (jit_compile_loop);
            call rax;
            movq rax, [r13 + ((LOOP_JIT_ENTRY - BC_SIZE) as i64)];
            testq rax, rax;
            jne run;
            // The compile bailed (codeptr unpublished): stamp the
            // 1-sentinel so `vm_loop_start` never fires the compiler for
            // this loop again — without it, the counter sitting past the
            // threshold re-ran the (aborting) compiler on every single
            // iteration. Mirrors the aarch64 `vm_loop_start` bail path.
            movq [r13 + ((LOOP_JIT_ENTRY - BC_SIZE) as i64)], 1;
            jmp cont;
        run:
            jmp rax;
        );
    }

    ///
    /// Entry point of JIT compilation.
    ///
    fn compile(
        &mut self,
        globals: &mut Globals,
        iseq_id: ISeqId,
        self_class: ClassId,
        position: Option<BytecodePtr>,
        entry_label: DestLabel,
        class_version: u32,
        _is_recompile: Option<RecompileReason>,
    ) -> Option<(
        Vec<InlineCacheEntry>,
        Vec<ClassId>,
        DestLabel,
        ConstSalvageMap,
    )> {
        if position.is_none() && globals.store[iseq_id].jit_invalidated() {
            return None;
        }
        if matches!(
            _is_recompile,
            Some(RecompileReason::ClassVersionGuardFailed)
        ) {
            self.class_version_recompiles += 1;
        }
        #[cfg(feature = "profile")]
        {
            if let Some(reason) = &_is_recompile {
                let func_id = globals.store[iseq_id].func_id();
                globals.countup_recompile(func_id, self_class, reason);
            }
        }

        #[cfg(any(feature = "jit-log", feature = "jit-debug"))]
        if self.startup_flag {
            let iseq = &globals.store[iseq_id];
            let func_id = iseq.func_id();
            let start_pos = iseq.get_pc_index(position);
            let name = globals.store.func_description(func_id);
            eprintln!(
                "==> start {} {}compile: {}{:?} <{}> {}self_class: {} {}:{}",
                if position.is_some() {
                    "partial"
                } else {
                    "whole"
                },
                if _is_recompile.is_some() { "re" } else { "" },
                if let Some(reason) = _is_recompile {
                    format!("({:?}) ", reason)
                } else {
                    String::new()
                },
                func_id,
                name,
                if position.is_some() {
                    format!("start:[{}] ", start_pos)
                } else {
                    String::new()
                },
                globals.store.debug_class_name(self_class),
                iseq.sourceinfo.file_name(),
                iseq.sourceinfo.get_line(&iseq.loc),
            );
        }

        let now = std::time::Instant::now();
        #[cfg(feature = "prof")]
        let prof_phase = crate::prof::phase(crate::prof::Phase::JitCompile);

        let const_version = self.const_version();
        #[cfg(feature = "jit-log")]
        crate::codegen::jit_timing::begin_unit();
        // The front end runs again when it resolved a call to a method
        // whose body is not compiled yet (`LazyBody`): it reports such a
        // callee as unresolved and gives up, the bodies it met are
        // compiled here — where the store can be written — and the next
        // run sees them as any other method. Each round compiles at least
        // one body, so the loop ends. Their wrappers are emitted between
        // the rounds, which is why the unit's code span starts afresh.
        let (result, start0, start1) = loop {
            let (start0, start1) = self.get_address_pair();
            self.late_direct_calls.clear();
            let result = self.jit_compile(
                &globals.store,
                iseq_id,
                self_class,
                position,
                entry_label.clone(),
                class_version,
                const_version,
            );
            let lazy = std::mem::take(&mut self.lazy_callees);
            if lazy.is_empty() {
                break (result, start0, start1);
            }
            self.lazy_restarts += 1;
            #[cfg(feature = "jit-log")]
            if self.startup_flag {
                eprintln!("    lazy callees: {lazy:?}, compiling again");
            }
            let compiled = lazy
                .into_iter()
                .all(|fid| crate::bytecodegen::compile_lazy_with(self, globals, fid).is_ok());
            if !compiled {
                // A body that does not compile raises at its call, in the
                // interpreter; this unit is not compiled.
                break (result, start0, start1);
            }
        };
        let late_direct_calls = std::mem::take(&mut self.late_direct_calls);
        match result {
            Ok((
                cache,
                singleton_deps,
                specialized_info,
                class_version_label,
                bop_deps,
                const_map,
            )) => {
                globals.store[iseq_id].add_bop_deps(bop_deps);
                for (callee, class, addr) in late_direct_calls {
                    globals.store[callee].add_late_direct_call(class, addr);
                }
                let codeptr = self.jit.get_label_address(&entry_label);
                let (end0, end1) = self.get_address_pair();
                let elapsed = now.elapsed();
                let span = (
                    (start0, (end0 - start0) as usize),
                    (start1, (end1 - start1) as usize),
                );
                #[cfg(feature = "prof")]
                {
                    drop(prof_phase);
                    crate::prof::on_jit_unit(
                        globals.store[iseq_id].func_id(),
                        self_class,
                        prof_loop_at(globals, iseq_id, position),
                        elapsed,
                        Some([
                            (start0.as_ptr() as usize, span.0.1),
                            (start1.as_ptr() as usize, span.1.1),
                        ]),
                    );
                }
                #[cfg(feature = "jit-log")]
                {
                    if self.startup_flag {
                        eprintln!(
                            "{} {} {position:?} ({} bytes, {} bytes) [wm0:{:?}-{:?} wm1:{:?}-{:?}] {elapsed:?}",
                            globals
                                .store
                                .func_description(globals.store[iseq_id].func_id()),
                            globals.store.debug_class_name(self_class),
                            span.0.1,
                            span.1.1,
                            start0,
                            end0,
                            start1,
                            end1
                        );
                        eprintln!("{}", specialized_info.format(&globals.store));
                    }
                }
                #[cfg(feature = "jit-log")]
                {
                    let times = crate::codegen::jit_timing::take_unit();
                    if self.startup_flag {
                        eprint!(
                            "{}",
                            crate::codegen::jit_timing::format_unit(
                                &globals.store,
                                &times,
                                elapsed
                            )
                        );
                    }
                }
                self.add_compilation_unit(
                    iseq_id,
                    self_class,
                    position,
                    codeptr,
                    specialized_info,
                    span,
                    elapsed,
                );
                #[cfg(any(feature = "jit-log", feature = "jit-debug"))]
                if self.startup_flag {
                    eprintln!("<== finished compile. elapsed:{:?}", elapsed);
                    self.jit_compile_time += elapsed;

                    self.jit.select_page(0);
                    eprint!("    total bytes(0):{:?}    ", self.jit.get_current());
                    self.jit.select_page(1);
                    eprintln!("(1):{:?}", self.jit.get_current());
                    self.jit.select_page(0);
                }

                Some((cache, singleton_deps, class_version_label, const_map))
            }
            Err(_) => {
                #[cfg(feature = "prof")]
                {
                    drop(prof_phase);
                    crate::prof::on_jit_unit(
                        globals.store[iseq_id].func_id(),
                        self_class,
                        prof_loop_at(globals, iseq_id, position),
                        now.elapsed(),
                        None,
                    );
                }
                if position.is_none() {
                    globals.store.invalidate_jit_code(iseq_id);
                    // The permanent give-up dropped every jit_entry, but on
                    // x86 the wrapper's entry jump may still point at the old
                    // class-guard chain (a whole-compile for one self class
                    // can bail after others compiled fine — `Class#new` bails
                    // this way, since its `(...)` forward is only compilable
                    // specialized). Left as-is, every call re-enters the
                    // stale body, fails its version guard, requests a
                    // recompile that `recompile_method_by_id` must skip, and
                    // deopts — per call, forever. Revert the entry to
                    // `vm_entry` so the method just interprets (mirrors the
                    // BOP-evict revert in `invalidate_bop_fast_paths`; the
                    // aarch64 twin already zeroes its dispatch slots in
                    // `invalidate_jit_code`). Trivial hints never point their
                    // entry at compiled bytecode — skip them, as the BOP
                    // revert does.
                    #[cfg(target_arch = "x86_64")]
                    if let func_id = globals.store[iseq_id].func_id()
                        && (globals.store[iseq_id].hint == ISeqHint::Normal
                            || !globals.store[func_id].is_not_block())
                    {
                        let entry = self
                            .jit
                            .get_label_address(&globals.store[func_id].entry_label());
                        let vm_entry = self.vm_entry();
                        self.jit.apply_jmp_patch_address(entry, &vm_entry);
                    }
                    // The bodies that did compile, for other self classes,
                    // are gone too: their direct callers go to the entry.
                    #[cfg(target_arch = "x86_64")]
                    self.retire_patch_points(&mut globals.store, iseq_id);
                }
                #[cfg(feature = "jit-log")]
                {
                    let times = crate::codegen::jit_timing::take_unit();
                    if self.startup_flag {
                        eprint!(
                            "{}",
                            crate::codegen::jit_timing::format_unit(
                                &globals.store,
                                &times,
                                now.elapsed()
                            )
                        );
                    }
                }
                #[cfg(any(feature = "jit-log", feature = "jit-debug"))]
                if self.startup_flag {
                    let elapsed = now.elapsed();
                    eprintln!("<== abort compile. elapsed:{:?}", elapsed);
                    self.jit_compile_time += elapsed;
                }
                None
            }
        }
    }

    /// Whether a `BecamePolymorphic` recompile of the unit `(iseq_id,
    /// self_class[, loop])` would exceed `MAX_RECOMPILES_PER_METHOD`
    /// (`loop` is the loop head of a loop unit, `None` for a method). Only that reason is
    /// budgeted: it is the one a body can request over and over (each fresh
    /// body starts with a fresh `COUNT_DEOPT_RECOMPILE` budget, and a site
    /// that overflowed its PIC misses again just as often in the new body),
    /// while a version-guard failure means the program really redefined
    /// something and the method must be rebuilt however often that happens.
    fn recompile_budget_exhausted(
        &mut self,
        iseq_id: ISeqId,
        self_class: ClassId,
        loop_index: Option<BcIndex>,
        reason: RecompileReason,
    ) -> bool {
        if !matches!(
            reason,
            RecompileReason::BecamePolymorphic | RecompileReason::SendNameMiss
        ) {
            return false;
        }
        let n = self
            .recompile_counts
            .entry((iseq_id, self_class, loop_index))
            .or_insert(0);
        *n += 1;
        if *n > MAX_RECOMPILES_PER_METHOD {
            #[cfg(feature = "jit-log")]
            eprintln!("[JIT] recompile budget exhausted: {iseq_id:?} for {self_class:?}");
            return true;
        }
        false
    }

    ///
    /// A guard hoisted onto a loop's entries (`jitgen/merge.rs`) of
    /// *iseq_id* missed often enough to recompile: its loops stop hoisting.
    ///
    fn note_loop_hoist_miss(&mut self, iseq_id: ISeqId, reason: RecompileReason) {
        if reason == RecompileReason::LoopHoistGuardFailed {
            std::rc::Rc::make_mut(&mut self.loop_hoist_disabled).insert(iseq_id);
        }
    }

    pub(super) fn loop_hoist_disabled(&self) -> std::rc::Rc<std::collections::HashSet<ISeqId>> {
        self.loop_hoist_disabled.clone()
    }

    pub(super) fn frameless_failed(&self) -> jitgen::FramelessFailed {
        self.frameless_failed.clone()
    }

    ///
    /// Remember the frameless compiles a finished compilation abandoned.
    ///
    pub(super) fn note_frameless_failures(&mut self, failures: Vec<(jitgen::FramelessSite, bool)>) {
        if !failures.is_empty() {
            std::rc::Rc::make_mut(&mut self.frameless_failed).extend(failures);
        }
    }

    fn recompile_method(
        &mut self,
        globals: &mut Globals,
        lfp: Lfp,
        reason: RecompileReason,
    ) -> Option<()> {
        let func_id = lfp.func_id();
        let iseq_id = globals.store[func_id].as_iseq();
        self.note_loop_hoist_miss(iseq_id, reason);
        let self_class = lfp.self_val().class();
        self.recompile_method_by_id(globals, iseq_id, self_class, reason)
    }

    #[cfg(target_arch = "x86_64")]
    fn recompile_method_by_id(
        &mut self,
        globals: &mut Globals,
        iseq_id: ISeqId,
        self_class: ClassId,
        reason: RecompileReason,
    ) -> Option<()> {
        #[cfg(feature = "jit-log")]
        crate::codegen::jit_stats::bump(match reason {
            RecompileReason::ClassVersionGuardFailed => {
                &crate::codegen::jit_stats::RECOMPILE_METHOD_CLASS_VER
            }
            RecompileReason::ConstVersionGuardFailed => {
                &crate::codegen::jit_stats::RECOMPILE_METHOD_CONST_VER
            }
            _ => &crate::codegen::jit_stats::RECOMPILE_METHOD_OTHER,
        });
        if self.recompile_budget_exhausted(iseq_id, self_class, None, reason) {
            return None;
        }
        // Bail *before* compiling when there is no patch point to install
        // into — after a BOP eviction, or when the method only ever ran as a
        // specialized child of some root (its own `ISeqJitState::entry` map was never
        // populated). Compiling first and then discarding used to livelock:
        // the stale body kept requesting a whole recompile on every call,
        // each one paying a full compile + `finalize` over the ever-growing
        // relocation table, only to be thrown away (mirrors the aarch64
        // variant, which has always early-outed on an unknown slot).
        let patch_point = match globals.store[iseq_id].get_jit_entry(self_class) {
            Some(patch_point) => patch_point,
            None => {
                #[cfg(feature = "jit-log")]
                crate::codegen::jit_stats::bump(
                    &crate::codegen::jit_stats::RECOMPILE_METHOD_SKIPPED,
                );
                #[cfg(feature = "jit-log")]
                eprintln!(
                    "[JIT] recompilation skipped for invalidated method: {:?} (jit_invalidated={}, entry_classes={:?}, wanted={:?})",
                    globals.store[globals.store[iseq_id].func_id()].name(),
                    globals.store[iseq_id].jit_invalidated(),
                    globals.store[iseq_id].jit_entry_classes(),
                    self_class,
                );
                return None;
            }
        };
        let jit_entry = self.jit.label();
        let class_version = self.jit_class_version();
        let (cache, singleton_deps, class_version_label, const_map) = self.compile_method(
            globals,
            iseq_id,
            self_class,
            jit_entry.clone(),
            class_version,
            Some(reason),
        )?;
        // Refresh the salvage record — including the version word this fresh
        // body reads. Leaving the previous compile's label in place made
        // every later salvage stamp a word no live body reads, so the guard
        // failed again on the next call (270k steady-state misses per
        // activerecord run, and the ones whose exit had no recovery path
        // deopted every time).
        globals.store.set_salvage_record(
            iseq_id,
            self_class,
            class_version_label,
            cache,
            singleton_deps,
            const_map,
        );
        let patch_point = self.jit.get_label_address(&patch_point);
        self.jit.apply_jmp_patch_address(patch_point, &jit_entry);
        Some(())
    }

    /// aarch64 whole-method recompile: re-run the front-end + A64 lowering and
    /// overwrite the method's dispatch slot in place (aarch64 installs JIT code
    /// via the indirect slot recorded at `compile_patch`, not x86 branch
    /// patching). Bails (leaving the old code) if the slot is unknown or the
    /// method was JIT-invalidated.
    #[cfg(target_arch = "aarch64")]
    fn recompile_method_by_id(
        &mut self,
        globals: &mut Globals,
        iseq_id: ISeqId,
        self_class: ClassId,
        reason: RecompileReason,
    ) -> Option<()> {
        if globals.store[iseq_id].jit_invalidated() {
            return None;
        }
        if self.recompile_budget_exhausted(iseq_id, self_class, None, reason) {
            return None;
        }
        let slot = globals.store[iseq_id].get_jit_slot(self_class)?;
        let jit_entry = self.jit.label();
        let class_version = self.jit_class_version();
        let compiled = self.compile_method(
            globals,
            iseq_id,
            self_class,
            jit_entry.clone(),
            class_version,
            Some(reason),
        );
        let Some((cache, singleton_deps, class_version_label, const_map)) = compiled else {
            self.jit.finalize();
            return None;
        };
        // Refresh the salvage record so later guard failures re-validate
        // against what *this* body folded, and against the version word it
        // actually reads (mirrors the x86 variant).
        globals.store.set_salvage_record(
            iseq_id,
            self_class,
            class_version_label,
            cache,
            singleton_deps,
            const_map,
        );
        let (guard, _tail) = self.a64_gen_class_guard_stub(self_class, &jit_entry);
        self.jit.finalize();
        let guard_addr = self.jit.get_label_address(&guard).as_ptr() as u64;
        let entry_addr = self.jit.get_label_address(&jit_entry).as_ptr() as u64;
        // Once the entry dispatches through the class → entry table, the
        // wrapper's dispatch word holds the table's stub, and the chain's
        // first guard — which is what `slot` names for the chain's first
        // class — lives in the table's header. The table also has to learn
        // the new body's entry.
        let info = &mut globals.store[iseq_id];
        let head = info.jit_chain_head();
        match info.class_dispatch_mut() {
            Some(dispatch) => {
                if slot == head {
                    dispatch.set_chain(guard_addr);
                } else {
                    // SAFETY: `slot` is the dispatch word recorded by
                    // `compile_patch`.
                    unsafe { *(slot as *mut u64) = guard_addr };
                }
                if ClassDispatch::holds(self_class) {
                    dispatch.insert(self_class, entry_addr);
                }
            }
            // SAFETY: `slot` is the dispatch word recorded by `compile_patch`.
            None => unsafe { *(slot as *mut u64) = guard_addr },
        }
        // Re-point the guard-free dispatch slot at the recompiled body so
        // every JIT call site that dispatches through it (skipping the
        // wrapper's re-guard) redirects too — the aarch64 analogue of x86
        // repatching the `patch_point` jump. The slot exists whenever
        // `compile_patch` compiled this (iseq, class) pair, which is a
        // precondition for reaching the recompiler.
        if let Some(guard_free) = globals.store[iseq_id].get_jit_guard_free_slot(self_class) {
            // SAFETY: heap-leaked `u64` published by `compile_patch`; valid
            // for the process lifetime, single-threaded write (see
            // `invalidate_jit_code`).
            unsafe { *(guard_free as *mut u64) = entry_addr };
        }
        Some(())
    }

    fn compile_partial(
        &mut self,
        globals: &mut Globals,
        lfp: Lfp,
        pc: BytecodePtr,
        is_recompile: Option<RecompileReason>,
    ) -> Option<()> {
        let self_class = lfp.self_val().class();
        let func_id = lfp.func_id();
        let iseq_id = globals.store[func_id].as_iseq();
        self.compile_partial_by_id(globals, iseq_id, self_class, pc, is_recompile)
    }

    fn compile_partial_by_id(
        &mut self,
        globals: &mut Globals,
        iseq_id: ISeqId,
        self_class: ClassId,
        pc: BytecodePtr,
        is_recompile: Option<RecompileReason>,
    ) -> Option<()> {
        let entry_label = self.jit.label();
        let class_version = self.jit_class_version();
        let index = globals.store[iseq_id].get_pc_index(Some(pc));
        if let Some(reason) = is_recompile {
            // The loop twin of the whole-method budget: without it a loop
            // whose sites keep turning polymorphic recompiled without limit.
            // Bail before touching anything; the current body stays.
            if self.recompile_budget_exhausted(iseq_id, self_class, Some(index), reason) {
                return None;
            }
            self.note_loop_hoist_miss(iseq_id, reason);
        }
        #[cfg(feature = "jit-log")]
        if let Some(reason) = is_recompile {
            crate::codegen::jit_stats::bump(match reason {
                RecompileReason::ClassVersionGuardFailed => {
                    &crate::codegen::jit_stats::RECOMPILE_LOOP_CLASS_VER
                }
                RecompileReason::ConstVersionGuardFailed => {
                    &crate::codegen::jit_stats::RECOMPILE_LOOP_CONST_VER
                }
                _ => &crate::codegen::jit_stats::RECOMPILE_LOOP_OTHER,
            });
        }

        let ret = if let Some((cache, singleton_deps, version_label, const_map)) = self.compile(
            globals,
            iseq_id,
            self_class,
            Some(pc),
            entry_label.clone(),
            class_version,
            is_recompile,
        ) {
            let codeptr = self.jit.get_label_address(&entry_label);
            pc.write2(codeptr.as_ptr() as u64);
            // Record the unit's salvage info so a later class-version guard
            // failure can re-validate and patch instead of recompiling.
            globals.store.note_jit_iseq(iseq_id);
            globals.store.set_loop_jit_info(
                iseq_id,
                self_class,
                index,
                version_label,
                cache,
                singleton_deps,
                const_map,
            );
            Some(())
        } else {
            None
        };
        // Re-arm executable permission (and flush the icache) on the JIT
        // region: `compile` toggled it writable to emit the loop body, and the
        // VM/JIT code we return into lives in that same region — without this
        // it would fault on the next instruction (W^X on Apple Silicon). A
        // no-op on x86. Mirrors `compile_patch`.
        self.jit.finalize();
        ret
    }

    ///
    /// Rebuild a whole compilation unit: the fresh root re-specializes
    /// every body it inlines under the inline caches that triggered the
    /// request, and takes over via its own entry patch. The old root body
    /// stays internally consistent for frames already running it.
    ///
    fn recompile_root_unit(
        &mut self,
        globals: &mut Globals,
        root: (ISeqId, ClassId, Option<BytecodePtr>),
        reason: RecompileReason,
    ) -> Option<()> {
        let (iseq_id, self_class, position) = root;
        #[cfg(feature = "jit-log")]
        eprintln!(
            "[JIT] rebuilding root unit {:?} pos={:?} ({:?})",
            iseq_id, position, reason
        );
        match position {
            None => self.recompile_method_by_id(globals, iseq_id, self_class, reason),
            // Loop root: recompile from the loop head and re-point the
            // loop-entry word at it, exactly as a plain loop recompile does.
            Some(pc) => {
                self.compile_partial_by_id(globals, iseq_id, self_class, pc, Some(reason))
            }
        }
    }

    ///
    /// A recompile request naming a specialized body rebuilds the whole
    /// compilation unit the body was installed under.
    ///
    /// The body cannot be replaced on its own. A standalone compile of
    /// `(iseq, self_class)` knows nothing of the call site it would be
    /// patched into — it is a plain `JitType::Entry` compile, with no
    /// `args_info`, no inlining chain — while the caller's code is left
    /// untouched, still holding everything the *old* body told it. Some of
    /// that is only true of that body:
    ///
    /// * an armed unboxed-Float speculation, whose dynvar accesses address
    ///   the root's FP save/spill slots (issue #1140);
    /// * a source-routed `...` rest, for which the caller emitted no rest
    ///   `Array` (D1);
    /// * a return value the caller folded into its own state — a
    ///   `ReturnValue::Const` leaves the caller with no store at all, so a
    ///   replacement body that computes a different value is never read.
    ///
    /// The first two used to be special-cased here and the rest ran
    /// standalone, which made the invariant one of enumeration: every new
    /// agreement between a caller and the body it specialized had to be
    /// added to the list, and the third one above was not (a constant
    /// redefined under a folded return kept the stale value forever).
    /// Rebuilding the root re-pairs both sides by construction, and the
    /// fresh root re-specializes under the inline caches that triggered
    /// the request.
    ///
    fn recompile_specialized(
        &mut self,
        globals: &mut Globals,
        idx: usize,
        reason: RecompileReason,
    ) -> Option<()> {
        let SpecializedPatchEntry {
            iseq_id: _iseq_id,
            owner,
            ..
        } = self.specialized_info[idx].clone();
        self.note_loop_hoist_miss(_iseq_id, reason);
        #[cfg(feature = "jit-log")]
        eprintln!(
            "[JIT] recompile_specialized idx={idx} iseq={:?} ({:?})",
            globals.store[_iseq_id].name(),
            reason,
        );
        #[cfg(feature = "jit-log")]
        crate::codegen::jit_stats::bump(match reason {
            RecompileReason::ClassVersionGuardFailed => {
                &crate::codegen::jit_stats::RECOMPILE_SPEC_CLASS_VER
            }
            RecompileReason::ConstVersionGuardFailed => {
                &crate::codegen::jit_stats::RECOMPILE_SPEC_CONST_VER
            }
            _ => &crate::codegen::jit_stats::RECOMPILE_SPEC_OTHER,
        });
        // `None` only for a body an earlier standalone recompile detached;
        // nothing detaches one now. Leaving the body in place is safe — a
        // failing guard deopts it on every call.
        self.recompile_root_unit(globals, owner?, reason)
    }
}

//
// JIT Compiler API for asm codes.
//

thread_local! {
    /// The number of compile entries on this thread's stack that contain a
    /// panic of the compiler ([`contain_compile_panic`]).
    static PANIC_CONTAINED: std::cell::Cell<u32> = const { std::cell::Cell::new(0) };
}

/// Whether a panic raised now is contained by a JIT compile entry
/// ([`contain_compile_panic`]) rather than aborting the process.
fn compile_panic_contained() -> bool {
    PANIC_CONTAINED.with(|c| c.get() != 0)
}

/// What the panic hook prints after the panic message
/// (`executor::install_panic_hook`): where a panic raised now ends up.
pub(crate) fn panic_outcome() -> &'static str {
    if compile_panic_contained() {
        "monoruby: the JIT compiler panicked: this compile is abandoned and the code keeps running in the interpreter."
    } else {
        "monoruby: the panic will now propagate to an `extern \"C\"` boundary and abort the process."
    }
}

///
/// Run the compile *f* of a JIT entry point, containing a panic of the
/// compiler; returns whether *f* completed.
///
/// Every entry point is an `extern "C"` function called from generated
/// code, so a panic that left it would abort the process. A compile is
/// only ever an optimization: on a panic (an internal error of the
/// compiler, or on aarch64 a branch out of range in a large body) nothing
/// is published, the JIT region is re-armed as executable (the aborted
/// emit may have left it writable) and the caller carries on as after a
/// declined compile — the warm-up counter that led here has run out, so
/// the method or loop stays interpreted, and a failed recompile leaves
/// the old code in place, deopting as before. The panic hook has
/// reported the panic by then, and `Codegen::contained_panics` counts it:
/// the code still answers correctly, so the test harness fails a run
/// that raised the count (`tests::run_test_main`).
///
fn contain_compile_panic(_entry: &str, f: impl FnOnce()) -> bool {
    PANIC_CONTAINED.with(|c| c.set(c.get() + 1));
    let result = std::panic::catch_unwind(std::panic::AssertUnwindSafe(f));
    PANIC_CONTAINED.with(|c| c.set(c.get() - 1));
    if result.is_err() {
        #[cfg(feature = "jit-log")]
        eprintln!("[JIT] {_entry} panicked, falling back to VM interpreter");
        CODEGEN.with(|codegen| {
            let mut codegen = codegen.borrow_mut();
            codegen.contained_panics += 1;
            codegen.abandon_compile();
        });
    }
    result.is_ok()
}

impl Codegen {
    ///
    /// Put the emitter back in order after a compile that panicked part-way
    /// ([`contain_compile_panic`]).
    ///
    /// The emit can have stopped anywhere: on the cold page, inside an
    /// inline body (a frame displacement in effect, its `InlineCtx` still
    /// pushed), and with a branch emitted to a label it never got to bind
    /// (#2657). None of what it wrote is published, so the dangling branch
    /// is never run, but monoasm's `finalize` refuses to finish with one
    /// pending — a second panic, outside the containment, which aborted the
    /// process. That panic is contained here too: `finalize` has dropped
    /// its list of pending labels by the time it raises it, so finalizing
    /// again completes and re-arms the region as executable.
    ///
    fn abandon_compile(&mut self) {
        self.jit.select_page(0);
        self.inline_ctx.clear();
        crate::codegen::jitgen::set_fdisp(0);
        PANIC_CONTAINED.with(|c| c.set(c.get() + 1));
        let finalized =
            std::panic::catch_unwind(std::panic::AssertUnwindSafe(|| self.jit.finalize()));
        PANIC_CONTAINED.with(|c| c.set(c.get() - 1));
        if finalized.is_err() {
            self.jit.finalize();
        }
    }
}

#[cfg(target_arch = "x86_64")]
extern "C" fn jit_recompile_specialized(
    globals: &mut Globals,
    idx: usize,
    reason: RecompileReason,
) {
    if salvage_specialized(globals, idx, reason) {
        return;
    }
    contain_compile_panic("recompile_specialized", || {
        CODEGEN.with(|codegen| {
            codegen
                .borrow_mut()
                .recompile_specialized(globals, idx, reason);
        });
    });
}

/// ④: before recompiling a specialized body whose class-version guard failed,
/// try to salvage the *owning* compilation unit (all of its guards read the
/// same version word). On success nothing is recompiled; the current
/// invocation deopts to the VM once and the healed code passes its guards
/// from the next call on.
///
/// This runs *outside* the CODEGEN borrow that `recompile_specialized` takes:
/// the salvage validation re-resolves methods through caches that read
/// `Globals::class_version()`, which borrows the same thread-local.
fn salvage_specialized(globals: &mut Globals, idx: usize, reason: RecompileReason) -> bool {
    // `owner: None` means this body was individually recompiled: it reads
    // its own version words, which no owner record names — fall through to
    // the recompile.
    let Some((owner_iseq, owner_class, owner_pos)) =
        CODEGEN.with(|codegen| codegen.borrow().specialized_info[idx].owner)
    else {
        return false;
    };
    match reason {
        RecompileReason::ClassVersionGuardFailed => {
            #[cfg(feature = "jit-log")]
            crate::codegen::jit_stats::bump(&crate::codegen::jit_stats::RECOVERY_ATTEMPT_SPEC);
            let salvaged = match owner_pos {
                None => globals
                    .store
                    .salvage_method_unit(owner_iseq, owner_class, None),
                Some(pc) => {
                    let index = globals.store[owner_iseq].get_pc_index(Some(pc));
                    globals
                        .store
                        .salvage_loop_unit(owner_iseq, owner_class, index, None)
                }
            };
            if let Some(version_label) = salvaged {
                let version = Globals::jit_class_version();
                CODEGEN.with(|codegen| {
                    let mut codegen = codegen.borrow_mut();
                    // What was validated is the owner's *current* unit: the
                    // record names the version word of the last compile of
                    // the owner (`Store::set_salvage_record` /
                    // `set_loop_jit_info` refresh it on every republish).
                    // The failing body reads its own unit's word
                    // (`SpecializedPatchEntry::class_version_label`). When
                    // the two differ, the body belongs to a unit that a
                    // recompile has replaced, and a frame suspended inside
                    // it (a `ConditionVariable#wait`, a `Fiber.yield`) has
                    // just come back to it. Nothing about that unit was
                    // checked, and the assumption that broke may be one only
                    // it made (an ivar folded to a constant): stamping its
                    // word would let every other such frame run on in it.
                    // It stays poisoned, so each of them deopts here (#2520).
                    let own = codegen.specialized_info[idx].class_version_label.clone();
                    codegen.set_class_version(version, &version_label);
                    if codegen.jit.get_label_address(&own) == codegen.jit.get_label_address(&version_label) {
                        codegen.set_class_version(version, &own);
                    }
                });
                #[cfg(feature = "jit-log")]
                crate::codegen::jit_stats::bump(&crate::codegen::jit_stats::SALVAGE_OK_SPEC);
                true
            } else {
                false
            }
        }
        RecompileReason::ConstVersionGuardFailed => {
            let loop_index = owner_pos.map(|pc| globals.store[owner_iseq].get_pc_index(Some(pc)));
            salvage_const(globals, owner_iseq, owner_class, loop_index)
        }
        _ => false,
    }
}

/// Two-tier const-version salvage of the unit `(iseq_id, self_class[,
/// loop_index])` — validation in `Store::salvage_const_unit`, word patch
/// here. Like the class-version twin this runs *outside* the CODEGEN borrow
/// (`Globals::const_version` reads the same thread-local). On success (or a
/// bounded stale deferral) the current invocation deopts to the VM once and
/// the salvage retries or the healed unit passes its guards from the next
/// execution on.
fn salvage_const(
    globals: &mut Globals,
    iseq_id: ISeqId,
    self_class: ClassId,
    loop_index: Option<crate::bytecodegen::BcIndex>,
) -> bool {
    #[cfg(feature = "jit-log")]
    crate::codegen::jit_stats::bump(&crate::codegen::jit_stats::CONST_RECOVERY_ATTEMPT);
    CODEGEN.with(|codegen| codegen.borrow_mut().const_guard_misses += 1);
    match globals
        .store
        .salvage_const_unit(iseq_id, self_class, loop_index)
    {
        ConstSalvage::Healed(word) => {
            let version = Globals::jit_const_version();
            CODEGEN.with(|codegen| {
                codegen.borrow_mut().set_const_version(version, &word);
            });
            #[cfg(feature = "jit-log")]
            crate::codegen::jit_stats::bump(&crate::codegen::jit_stats::CONST_SALVAGE_OK);
            true
        }
        // Skip the recompile but leave the guard failing: this invocation
        // deopts to the VM, whose execution refreshes the suspect site's
        // cache, and the next miss retries the salvage.
        ConstSalvage::Defer => true,
        ConstSalvage::Recompile => false,
    }
}

/// Whole-method const salvage entry: on a `GuardConstVersion` failure, try
/// the two-tier validation for the frame's unit before recompiling. Unlike
/// the class-version guard (whose x86 recovery resumes in place), a const
/// salvage lets this invocation deopt to the VM once; the healed unit
/// passes its guard from the next call.
fn salvage_method_const(globals: &mut Globals, lfp: Lfp, reason: RecompileReason) -> bool {
    if !matches!(reason, RecompileReason::ConstVersionGuardFailed) {
        return false;
    }
    let self_class = lfp.self_val().class();
    let iseq_id = globals.store[lfp.func_id()].as_iseq();
    salvage_const(globals, iseq_id, self_class, None)
}

/// aarch64 specialized recompile entry, called from the
/// `GuardClassVersionSpecialized` / `RecompileDeoptSpecialized` lowering
/// (`arch/aarch64/compile.rs`). A recompile-time panic is contained
/// ([`contain_compile_panic`]; aarch64 can panic emitting a large body), as in
/// the x86 entry — the generated code then just deopts to the
/// interpreter (the old specialized body stays installed). No `Option<Value>`
/// is returned: there is no FatalError path here, matching x86's recompile
/// behavior (which is best-effort and falls back to deopt on failure).
#[cfg(target_arch = "aarch64")]
pub(in crate::codegen) extern "C" fn jit_recompile_specialized(
    globals: &mut Globals,
    idx: usize,
    reason: RecompileReason,
) {
    if salvage_specialized(globals, idx, reason) {
        return;
    }
    contain_compile_panic("recompile_specialized", || {
        CODEGEN.with(|codegen| {
            codegen
                .borrow_mut()
                .recompile_specialized(globals, idx, reason);
        });
    });
}

/// Warm-up profiler hook: called from the JIT stub when its per-stub warm-up
/// counter expires. Instead of unconditionally compiling for whatever receiver
/// class happens to be current (which thrashes the compiler when each call has
/// a fresh receiver class — e.g. `Class.new.foo` in a loop), it samples the
/// current `self`'s class and only compiles once that class is hot.
///
/// If the class is not hot yet, it re-arms the stub's counter (`counter_addr`)
/// so the stub keeps interpreting and samples again after another interval.
///
/// `entry_patch_point` is the stub's patch/slot pointer, forwarded verbatim to
/// `compile_patch` (an entry to branch-patch on x86; an indirect-dispatch slot
/// on aarch64).
pub(in crate::codegen) extern "C" fn jit_profile_patch(
    globals: &mut Globals,
    lfp: Lfp,
    entry_patch_point: monoasm::CodePtr,
    counter_addr: *mut i32,
) {
    // Nothing is compiled in trace mode (doc/tracepoint.md §5): the
    // stub counts down again, and compiles once the mode is left.
    if globals.store.trace_level != 0 {
        // SAFETY: as below, the calling stub's own counter.
        unsafe { *counter_addr = count_start_compile() };
        return;
    }
    let self_class = lfp.self_val().class();
    let func_id = lfp.func_id();
    let iseq_id = globals.store[func_id].as_iseq();
    if globals.store[iseq_id].profile_self_class(self_class) {
        // A panic leaves the stub's counter run out, as a declined compile
        // does: the method stays interpreted.
        contain_compile_panic("compile_patch", || {
            CODEGEN.with(|codegen| {
                codegen
                    .borrow_mut()
                    .compile_patch(globals, lfp, entry_patch_point);
            });
        });
    } else {
        // Not hot yet — keep interpreting and sample again later, after the
        // interval the stub was armed with: `count_start_compile()` for the
        // wrapper's stub of a method with no compiled body yet, and
        // `COUNT_RECOMPILE_ARECV_CLASS` for the stub at the end of a
        // class-guard chain, i.e. once some self class is compiled (that
        // stub used to be re-armed with the wrapper's interval too, so a
        // second class took 5 + 20 calls instead of 5 + 5).
        let rearm = if !globals.store[iseq_id].has_jit_entry() {
            count_start_compile()
        } else {
            COUNT_RECOMPILE_ARECV_CLASS
        };
        // SAFETY: `counter_addr` is the address of the calling stub's own i32
        // warm-up counter (a heap-leaked word on aarch64, a JIT data slot on
        // x86); the stub passes its own counter's address.
        unsafe { *counter_addr = rearm };
    }
}

/// Salvage-only entry for a constant-version guard miss (`ConstMiss::Salvage`).
///
/// [`salvage_method_const`] without the recompile fallback: on success the
/// unit's version word is re-stamped and its guard passes again from the next
/// call; on failure this invocation deopts and the next miss retries. Either
/// way the caller falls through to its deopt, so there is nothing to report.
///
/// Both backends call this one entry: unlike the recompile entries it neither
/// emits code nor touches a frame, so it needs no per-arch variant.
pub(in crate::codegen) extern "C" fn jit_salvage_const(globals: &mut Globals, lfp: Lfp) {
    salvage_method_const(globals, lfp, RecompileReason::ConstVersionGuardFailed);
}

#[cfg(target_arch = "x86_64")]
extern "C" fn jit_recompile_method(globals: &mut Globals, lfp: Lfp, reason: RecompileReason) {
    if salvage_method_const(globals, lfp, reason) {
        return;
    }
    contain_compile_panic("recompile_method", || {
        CODEGEN.with(|codegen| {
            codegen.borrow_mut().recompile_method(globals, lfp, reason);
        });
    });
}

/// aarch64 counterpart, called from the `RecompileDeopt` lowering
/// (`arch/aarch64/compile.rs`). Recompiles the current method and overwrites its
/// dispatch slot via [`Codegen::recompile_method`].
///
/// Returns `Option<Value>`: `Some(nil)` on success, `None` if recompilation
/// panicked. A panic must not cross this `extern "C"` boundary and abort the
/// process — aarch64 can panic while emitting a large method body (e.g. an
/// out-of-range branch to a far deopt). We catch it, re-arm the JIT region as
/// executable (the aborted emit left it writable, mirroring `jit_compile_loop`),
/// and set a Ruby `FatalError` on `vm`. The caller (`emit_recompile_deopt`)
/// checks the `None` return and branches to the error side-exit so the
/// `FatalError` is raised (it is uncatchable by `rescue` and propagates up).
#[cfg(target_arch = "aarch64")]
pub(in crate::codegen) extern "C" fn jit_recompile_method(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    reason: RecompileReason,
) -> Option<Value> {
    // Salvage first (the per-unit version words are patchable on aarch64
    // too): a successful validation heals the unit in place — this
    // invocation deopts to the VM once and the guards pass from the next
    // call on, skipping the full recompile below.
    if matches!(reason, RecompileReason::ClassVersionGuardFailed) {
        #[cfg(feature = "jit-log")]
        crate::codegen::jit_stats::bump(&crate::codegen::jit_stats::RECOVERY_ATTEMPT);
        if globals.store.update_inline_cache(lfp) {
            #[cfg(feature = "jit-log")]
            crate::codegen::jit_stats::bump(&crate::codegen::jit_stats::SALVAGE_OK);
            return Some(Value::nil());
        }
    }
    if salvage_method_const(globals, lfp, reason) {
        return Some(Value::nil());
    }
    let completed = contain_compile_panic("recompile_method", || {
        CODEGEN.with(|codegen| {
            codegen.borrow_mut().recompile_method(globals, lfp, reason);
        });
    });
    if !completed {
        vm.set_error(MonorubyErr::fatal(
            "internal error: JIT method recompilation panicked.",
        ));
        return None;
    }
    Some(Value::nil())
}

///
/// Whether the whole-method unit whose class-version guard just missed
/// has been replaced by a later compile of the same method for the same
/// `self` class. *unit_word* is the address of the version word of the
/// unit the failing frame runs; the salvage record names the word of the
/// last compile (`Store::set_salvage_record` refreshes it on every
/// republish).
///
/// A frame of a replaced unit is one that was suspended inside it (in a
/// call that parked the thread or yielded the fiber) while an assumption
/// broke and another frame recompiled the method. A salvage validates the
/// *current* unit, which says nothing about this one: the assumption that
/// broke may be one only this unit made (an ivar folded to a constant).
/// So this frame neither resumes in place nor recompiles anything: it
/// deopts, and the unit's word stays poisoned for the other frames still
/// suspended in it (#2520).
///
fn method_unit_superseded(globals: &Globals, lfp: Lfp, unit_word: u64) -> bool {
    let iseq_id = globals.store[lfp.func_id()].as_iseq();
    let self_class = lfp.self_val().class();
    let Some(current) = globals.store[iseq_id].get_jit_class_version(self_class) else {
        // No record (the unit was invalidated): the salvage below fails
        // and the method is recompiled, as before.
        return false;
    };
    CODEGEN.with(|codegen| codegen.borrow().jit.get_label_address(&current).as_ptr() as u64)
        != unit_word
}

/// aarch64 twin of the x86 `jit_recompile_method_with_recovery`: the
/// class-version-guard miss handler that distinguishes a successful salvage
/// from a full recompile, so the emitted guard can resume compiled code in
/// place instead of paying a deopt-to-VM for the rest of the invocation.
///
/// Returns a tri-state (the x86 version's `u64` grown by the panic case,
/// which x86 does not surface):
/// - `2` — salvaged: every assumption re-validated, the unit's version word
///   re-stamped. The caller jumps straight back to the guarded fall-through.
/// - `1` — recompiled (or the recompile found real changes): deopt once and
///   enter the new code on the next call, as before. Also the answer for a
///   frame of a unit a recompile has replaced ([`method_unit_superseded`]),
///   which deopts without recompiling anything.
/// - `0` — the recompile panicked; a Ruby `FatalError` is set on `vm` and
///   the caller deopts, where the interpreter propagates it (same contract
///   as [`jit_recompile_method`]).
#[cfg(target_arch = "aarch64")]
pub(in crate::codegen) extern "C" fn jit_recompile_method_with_recovery(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    reason: RecompileReason,
    unit_word: u64,
) -> u64 {
    #[cfg(feature = "jit-log")]
    crate::codegen::jit_stats::bump(&crate::codegen::jit_stats::RECOVERY_ATTEMPT);
    if method_unit_superseded(globals, lfp, unit_word) {
        return 1;
    }
    if globals.store.update_inline_cache(lfp) {
        #[cfg(feature = "jit-log")]
        crate::codegen::jit_stats::bump(&crate::codegen::jit_stats::SALVAGE_OK);
        return 2;
    }
    let completed = contain_compile_panic("recompile_method", || {
        CODEGEN.with(|codegen| {
            codegen.borrow_mut().recompile_method(globals, lfp, reason);
        });
    });
    if !completed {
        vm.set_error(MonorubyErr::fatal(
            "internal error: JIT method recompilation panicked.",
        ));
        return 0;
    }
    1
}

/// aarch64 loop recompile, called from the `RecompileDeopt` lowering
/// (`arch/aarch64/compile.rs`) when `position` is the loop pc. Re-runs `compile_partial`
/// for the loop body and rewrites the loop's codeptr at `[pc + 8]`, so the next
/// `loop_start` enters the freshly specialized loop.
///
/// Like [`jit_recompile_method`] it returns `Option<Value>` (`Some(nil)` on
/// success, `None` on a recompile-time panic) and surfaces a panic as a Ruby
/// `FatalError`: aarch64 can panic while emitting a large loop body (an
/// out-of-range branch to a far deopt), exactly the case `jit_compile_loop`
/// already catches for the initial loop JIT.
#[cfg(target_arch = "aarch64")]
pub(in crate::codegen) extern "C" fn jit_recompile_loop(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    reason: RecompileReason,
) -> Option<Value> {
    if salvage_loop(globals, lfp, pc, reason) {
        return Some(Value::nil());
    }
    let completed = contain_compile_panic("recompile_loop", || {
        CODEGEN.with(|codegen| {
            codegen
                .borrow_mut()
                .compile_partial(globals, lfp, pc, Some(reason));
        });
    });
    if !completed {
        vm.set_error(MonorubyErr::fatal(
            "internal error: JIT loop recompilation panicked.",
        ));
        return None;
    }
    Some(Value::nil())
}

#[cfg(target_arch = "x86_64")]
extern "C" fn jit_recompile_method_with_recovery(
    globals: &mut Globals,
    lfp: Lfp,
    reason: RecompileReason,
    unit_word: u64,
) -> u64 {
    #[cfg(feature = "jit-log")]
    crate::codegen::jit_stats::bump(&crate::codegen::jit_stats::RECOVERY_ATTEMPT);
    if method_unit_superseded(globals, lfp, unit_word) {
        return 0;
    }
    if globals.store.update_inline_cache(lfp) {
        #[cfg(feature = "jit-log")]
        crate::codegen::jit_stats::bump(&crate::codegen::jit_stats::SALVAGE_OK);
        return 1;
    };
    contain_compile_panic("recompile_method", || {
        CODEGEN.with(|codegen| {
            codegen.borrow_mut().recompile_method(globals, lfp, reason);
        });
    });
    0
}

///
/// Compile the loop.
///
/// Loop (partial) JIT is arch-neutral: `compile_partial` drives the shared
/// front-end and the per-arch `*_gen_machine_code` lowering, so this runs on
/// every arch, not just x86. On
/// aarch64 the lowering bails (and `compile_partial` writes no codeptr) for a
/// loop body that still contains an unported AsmInst; the VM stub parks the
/// loop counter so it does not retry the failed compile every iteration.
pub(in crate::codegen) extern "C" fn jit_compile_loop(
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
) {
    // In trace mode `LoopStart` does not come here (`gen_trace_loop_start`);
    // a frame converted while it was inside this very handler does.
    if globals.no_jit || globals.store.trace_level != 0 {
        return;
    }
    // A panic during loop compilation must not abort the process across this
    // `extern "C"` boundary. The aarch64 backend can still panic on a large
    // loop body (e.g. an out-of-range `TBZ`/`TBNZ` to a far deopt — imm14 is
    // only ±32 KiB); catch it, leave the codeptr unpublished (the VM keeps
    // interpreting and parks the loop counter), and re-arm the JIT region as
    // executable since the aborted emit left it writable. On x86, whose
    // branches reach far enough never to overflow, only an internal error of
    // the compiler gets here (issue #1980).
    contain_compile_panic("compile_loop", || compile_loop(globals, lfp, pc, None));
}

///
/// Recompile the loop.
///
#[cfg(target_arch = "x86_64")]
extern "C" fn jit_recompile_loop(
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    reason: RecompileReason,
) {
    if salvage_loop(globals, lfp, pc, reason) {
        return;
    }
    contain_compile_panic("recompile_loop", || {
        compile_loop(globals, lfp, pc, Some(reason))
    });
}

///
/// What a recompile / salvage point of compiled code asks of the shared
/// thunk (`JitModule::recompile_thunk`), packed into the one register the
/// thunk takes: at such a point only rax is known to be free, and the thunk
/// saves everything else before it touches it.
///
/// - bits 0..8: which entry (`Self::LOOP` …)
/// - bits 8..16: the `RecompileReason`
/// - bits 16..64: the entry's own operand: the loop's pc, the address of the
///   unit's version word, or the index of the specialized body. The first
///   two are user-space addresses (47 bits).
///
#[cfg(target_arch = "x86_64")]
#[derive(Clone, Copy)]
#[repr(transparent)]
pub(in crate::codegen) struct RecompileRequest(pub(in crate::codegen) u64);

#[cfg(target_arch = "x86_64")]
impl RecompileRequest {
    const LOOP: u64 = 0;
    const METHOD: u64 = 1;
    const METHOD_WITH_RECOVERY: u64 = 2;
    const SPECIALIZED: u64 = 3;
    const SALVAGE_CONST: u64 = 4;

    fn new(kind: u64, reason: RecompileReason, operand: u64) -> Self {
        assert!(operand < (1 << 48));
        assert!((reason as u32) < (1 << 8));
        Self(kind | ((reason as u64) << 8) | (operand << 16))
    }

    fn recompile_loop(pc: BytecodePtr, reason: RecompileReason) -> Self {
        Self::new(Self::LOOP, reason, pc.as_ptr() as u64)
    }

    fn recompile_method(reason: RecompileReason) -> Self {
        Self::new(Self::METHOD, reason, 0)
    }

    fn recompile_method_with_recovery(unit_word: u64, reason: RecompileReason) -> Self {
        Self::new(Self::METHOD_WITH_RECOVERY, reason, unit_word)
    }

    fn recompile_specialized(idx: usize, reason: RecompileReason) -> Self {
        Self::new(Self::SPECIALIZED, reason, idx as u64)
    }

    fn salvage_const() -> Self {
        Self::new(
            Self::SALVAGE_CONST,
            RecompileReason::ConstVersionGuardFailed,
            0,
        )
    }

    fn reason(self) -> RecompileReason {
        // SAFETY: the byte was written by `Self::new` from a
        // `RecompileReason`, and the request reaches the thunk as an
        // immediate of the stub that built it.
        unsafe { std::mem::transmute::<u32, RecompileReason>((self.0 >> 8) as u8 as u32) }
    }

    fn operand(self) -> u64 {
        self.0 >> 16
    }
}

///
/// The Rust half of the shared recompile thunk: run the entry *req* names.
///
/// Answers `jit_recompile_method_with_recovery`'s verdict for that entry and
/// 0 for the others, which have none.
///
#[cfg(target_arch = "x86_64")]
pub(in crate::codegen) extern "C" fn jit_recompile_request(
    globals: &mut Globals,
    lfp: Lfp,
    req: RecompileRequest,
) -> u64 {
    let reason = req.reason();
    match req.0 & 0xff {
        RecompileRequest::LOOP => {
            // SAFETY: the operand is the `BytecodePtr`
            // `RecompileRequest::recompile_loop` packed.
            let pc = unsafe { BytecodePtr::from_raw(req.operand() as *mut _) }.unwrap();
            jit_recompile_loop(globals, lfp, pc, reason);
            0
        }
        RecompileRequest::METHOD => {
            jit_recompile_method(globals, lfp, reason);
            0
        }
        RecompileRequest::METHOD_WITH_RECOVERY => {
            jit_recompile_method_with_recovery(globals, lfp, reason, req.operand())
        }
        RecompileRequest::SPECIALIZED => {
            jit_recompile_specialized(globals, req.operand() as usize, reason);
            0
        }
        RecompileRequest::SALVAGE_CONST => {
            jit_salvage_const(globals, lfp);
            0
        }
        _ => unreachable!(),
    }
}

/// ④: before recompiling a loop body whose class-version guard failed,
/// try to salvage it — re-resolve the unit's cached callees and, when
/// nothing changed, patch its version word. The current invocation still
/// deopts to the VM once; the healed body passes its guard from the next
/// iteration on. `lfp` is the loop's own frame, so `super` sites re-resolve
/// soundly.
fn salvage_loop(globals: &mut Globals, lfp: Lfp, pc: BytecodePtr, reason: RecompileReason) -> bool {
    let self_class = lfp.self_val().class();
    let func_id = lfp.func_id();
    let iseq_id = globals.store[func_id].as_iseq();
    let index = globals.store[iseq_id].get_pc_index(Some(pc));
    if matches!(reason, RecompileReason::ConstVersionGuardFailed) {
        return salvage_const(globals, iseq_id, self_class, Some(index));
    }
    if !matches!(reason, RecompileReason::ClassVersionGuardFailed) {
        return false;
    }
    #[cfg(feature = "jit-log")]
    crate::codegen::jit_stats::bump(&crate::codegen::jit_stats::RECOVERY_ATTEMPT_LOOP);
    if let Some(version_label) = globals
        .store
        .salvage_loop_unit(iseq_id, self_class, index, Some(lfp))
    {
        // Patch here rather than inside the salvage helper: this entry point
        // is called *outside* any CODEGEN borrow, but the helper is shared
        // with `recompile_specialized`, which runs inside one. Read the
        // version before the mutable borrow — it borrows the same
        // thread-local.
        let version = Globals::jit_class_version();
        CODEGEN.with(|codegen| {
            codegen
                .borrow_mut()
                .set_class_version(version, &version_label);
        });
        #[cfg(feature = "jit-log")]
        crate::codegen::jit_stats::bump(&crate::codegen::jit_stats::SALVAGE_OK_LOOP);
        true
    } else {
        false
    }
}

fn compile_loop(
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    is_recompile: Option<RecompileReason>,
) {
    CODEGEN.with(|codegen| {
        codegen
            .borrow_mut()
            .compile_partial(globals, lfp, pc, is_recompile);
    });
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::tests::*;

    #[test]
    fn compile_panic_is_contained() {
        let contained = || CODEGEN.with(|codegen| codegen.borrow().contained_panics);
        let before = contained();
        assert!(!compile_panic_contained());
        assert!(panic_outcome().contains("abort the process"));
        // A compile that completes: the panic hook is told a panic in it
        // would be contained.
        assert!(contain_compile_panic("test", || {
            assert!(compile_panic_contained());
            assert!(panic_outcome().contains("keeps running in the interpreter"));
        }));
        // An internal error of the compiler stops at the entry point.
        assert!(!contain_compile_panic("test", || {
            unreachable!("a compiler bug (expected by this test)")
        }));
        assert!(!compile_panic_contained());
        assert_eq!(before + 1, contained());
        // The JIT is intact afterwards.
        run_test(
            r#"
            def f(x) = x * 2 + 1
            s = 0
            i = 0
            while i < 100
              s += f(i)
              i += 1
            end
            s
            "#,
        );
    }

    ///
    /// A compile that panics part-way through its emit is contained too
    /// (#2657): on the cold page, inside an inline body, with a branch
    /// emitted to a label that is never bound. monoasm's `finalize` panics
    /// on such a branch, which used to abort the process from inside the
    /// containment.
    ///
    #[test]
    fn compile_panic_in_the_middle_of_an_emit_is_contained() {
        let contained = || CODEGEN.with(|codegen| codegen.borrow().contained_panics);
        let before = contained();
        assert!(!contain_compile_panic("test", || {
            CODEGEN.with(|codegen| {
                let mut codegen = codegen.borrow_mut();
                let never_bound = codegen.jit.label();
                codegen.jit.select_page(1);
                jitgen::set_fdisp(64);
                #[cfg(target_arch = "x86_64")]
                monoasm_macro::monoasm!( &mut codegen.jit,
                    jmp never_bound;
                );
                #[cfg(target_arch = "aarch64")]
                monoasm_macro::monoasm_arm64!( &mut codegen.jit,
                    b never_bound;
                );
            });
            unreachable!("a compiler bug in the middle of an emit (expected by this test)")
        }));
        assert_eq!(before + 1, contained());
        CODEGEN.with(|codegen| assert_eq!(0, codegen.borrow().jit.get_page()));
        assert_eq!(0, jitgen::fdisp());
        // The JIT is intact afterwards, frameless inlined calls included.
        run_test(
            r#"
            def f(x) = x.abs + 1
            s = 0
            i = 0
            while i < 100
              s += f(-i)
              i += 1
            end
            s
            "#,
        );
    }

    /// The constant-version guard misses of this thread's interpreter that
    /// reached the runtime.
    fn const_guard_misses() -> usize {
        CODEGEN.with(|codegen| codegen.borrow().const_guard_misses)
    }

    ///
    /// A loop compiled as a loop unit inside a *block* heals after the
    /// constant version moves (#2656).
    ///
    /// The block is entered four times, far below the method threshold, so
    /// neither it nor `scan` is ever compiled as a whole: the only compiled
    /// code is the `while` loop's unit, which folds `Numeric` and guards the
    /// constant version. Including a module that holds a `Numeric` of its
    /// own fails the guard of every unit that folded that name. The
    /// guard's miss used to take the block's salvage-only entry, which
    /// re-stamps the *whole* unit of the block and so left the loop unit
    /// missing on each of the 3,000 iterations that follow; it must miss a
    /// handful of times at most (once, plus the bounded deferrals of
    /// `Store::salvage_const_unit`). The answer is the same either way.
    ///
    #[test]
    fn loop_unit_in_block_heals_a_const_version_miss() {
        let before = const_guard_misses();
        run_test_once(
            r#"
            module LoopHealM; Numeric = ::Numeric; end
            def scan(items)
              r = 0
              items.each do |item|
                i = 0
                while i < item.size
                  r += 1 if item[i].kind_of?(Numeric)
                  i += 1
                end
              end
              r
            end
            item = Array.new(1000, 1)
            res = [scan([item])]
            Class.new { include LoopHealM }
            3.times { res << scan([item]) }
            res
            "#,
        );
        let misses = const_guard_misses() - before;
        assert!(
            (1..=8).contains(&misses),
            "the loop unit's constant-version guard missed {misses} times"
        );
    }

    /// The compilations of this thread's interpreter that a failed
    /// class-version guard asked for.
    fn class_version_recompiles() -> usize {
        CODEGEN.with(|codegen| codegen.borrow().class_version_recompiles)
    }

    ///
    /// A unit that compiled a `super` call survives a definition of the
    /// method's name elsewhere (#3374).
    ///
    /// `def initialize` in an unrelated class poisons every unit that
    /// resolved `initialize`, here `SalvageSuperL#initialize`, `Class#new`
    /// for that class and the block that inlines them. Nothing they assumed
    /// has changed, so the salvage re-stamps them. The record of the
    /// `super` site used to carry a visibility that the salvage had nothing
    /// to compare with, so each of the 40 definitions compiled all of them
    /// again. The answer is the same either way.
    ///
    #[test]
    fn unit_with_super_call_survives_a_def_of_the_same_name() {
        let before = class_version_recompiles();
        run_test_once(
            r#"
            class SalvageSuperL0; end
            class SalvageSuperL < SalvageSuperL0
              def initialize(x); super(); @x = x; end
              attr_reader :x
            end
            s = 0
            40.times do |i|
              40.times { s += SalvageSuperL.new(i).x }
              Class.new { def initialize; end }
            end
            s
            "#,
        );
        let recompiles = class_version_recompiles() - before;
        assert!(
            recompiles <= 4,
            "{recompiles} compilations for a class-version guard that nothing had invalidated"
        );
    }

    ///
    /// The same for a class-level hook that calls `super`, and for a
    /// `super` with a receiver of several classes (the class-set guard
    /// records one entry per class).
    ///
    #[test]
    fn unit_with_super_in_a_hook_survives_a_def_of_the_same_name() {
        let before = class_version_recompiles();
        run_test_once(
            r#"
            class SalvageSuperBase
              @subs = []
              def self.inherited(k); super; SalvageSuperBase.subs << k.name; end
              def self.subs = @subs
              def tag = 1
            end
            class SalvageSuperA < SalvageSuperBase
              def tag = super + 10
            end
            class SalvageSuperB < SalvageSuperBase
              def tag = super + 20
            end
            objs = [SalvageSuperA.new, SalvageSuperB.new, SalvageSuperA.new]
            s = 0
            40.times do |i|
              40.times { |j| s += objs[j % 3].tag }
              Class.new(SalvageSuperBase) { def self.inherited(k); end }
              Class.new { def tag = 0 }
            end
            [s, SalvageSuperBase.subs.size]
            "#,
        );
        let recompiles = class_version_recompiles() - before;
        assert!(
            recompiles <= 6,
            "{recompiles} compilations for a class-version guard that nothing had invalidated"
        );
    }

    ///
    /// A mix-in of a module that holds no constant fails no constant guard
    /// (#3375).
    ///
    /// `include`, `prepend` and `extend` used to move the constant version
    /// for every name. `f` folds `X2` on a side that one call in sixteen
    /// takes, so the calls the salvage deferred to the interpreter did not
    /// fill that site's cache again, the block that inlines `f` was
    /// compiled again, with `X2` left as a recompile exit, and compiled a
    /// third time when that side ran: two compilations for each of the
    /// twenty rounds. A lookup through a chain can only change when what
    /// is inserted holds the name, and these modules hold none. The answer
    /// is the same either way.
    ///
    #[test]
    fn mixin_without_constants_misses_no_const_guard() {
        let before = const_guard_misses();
        run_test_once(
            r#"
            module MixinNoConstM; end
            module MixinNoConstP; end
            class MixinNoConstK
              X1 = 1
              X2 = 2
              def f(n)
                if n.is_a?(Integer)
                  n + X1
                else
                  n.size + X2
                end
              end
            end
            k = MixinNoConstK.new
            o = Object.new
            o.singleton_class
            s = 0
            20.times do
              400.times { |i| s += k.f(i % 16 == 15 ? "ab" : i) }
              Class.new { include MixinNoConstM }
              Class.new { prepend MixinNoConstP }
              o.extend(Module.new)
            end
            s
            "#,
        );
        let misses = const_guard_misses() - before;
        assert_eq!(
            misses, 0,
            "{misses} constant-version guard misses after mix-ins that bring no constant"
        );
    }

    ///
    /// The same loop directly in a method body, which has always taken the
    /// loop's recompile entry: the two shapes must behave alike.
    ///
    #[test]
    fn loop_unit_in_method_heals_a_const_version_miss() {
        let before = const_guard_misses();
        run_test_once(
            r#"
            module LoopHealN; Numeric = ::Numeric; end
            def scan(item)
              r = 0
              i = 0
              while i < item.size
                r += 1 if item[i].kind_of?(Numeric)
                i += 1
              end
              r
            end
            item = Array.new(1000, 1)
            res = [scan(item)]
            Class.new { include LoopHealN }
            3.times { res << scan(item) }
            res
            "#,
        );
        let misses = const_guard_misses() - before;
        assert!(
            (1..=8).contains(&misses),
            "the loop unit's constant-version guard missed {misses} times"
        );
    }

    ///
    /// A callee that turns out to need a frame is compiled frameless and
    /// rolled back once per compilation, not once per walk of it.
    ///
    /// `wait` is small and loop-free, so the loop of `run` tries it
    /// frameless; its `Fiber.yield` needs the frame, on a branch side that
    /// is not cold. The analysis walk of the loop finds that out, and the
    /// code generation pass, which starts with nothing rejected so as to
    /// make the same frameless calls as the walk, takes the answer from
    /// the compilation's table (`jitgen::context::UnitFailed`) instead of
    /// compiling the body again. The code is the same either way.
    ///
    #[test]
    fn abandoned_frameless_compile_is_not_repeated_by_the_next_walk() {
        let replays = || CODEGEN.with(|codegen| codegen.borrow().frameless_replays);
        let before = replays();
        run_test_once(
            r#"
            class FramelessReplayW
              def initialize; @clk = 0; @t = 0; end
              def wait
                @clk += 1
                Fiber.yield(@clk) if @clk % 4 == 0
                @clk
              end
              def run(n)
                i = 0
                while i < n
                  @t += wait
                  @t += wait
                  i += 1
                end
                @t
              end
            end
            w = FramelessReplayW.new
            f = Fiber.new { w.run(400) }
            res = []
            res << f.resume while f.alive?
            [res.size, res.last, res[0], res[99]]
            "#,
        );
        assert!(
            replays() > before,
            "no abandoned frameless compile was taken from the compilation's table"
        );
    }

    ///
    /// A frameless callee is compiled once for the analysis walks of a
    /// compilation, not once per walk.
    ///
    /// The inner loop of `run` calls `dot` and `len2` frameless. Its body
    /// is walked by its own back-edge analysis and again by each walk of
    /// the outer loop, with the same callee, receiver class and arguments
    /// every time, and the later walks take what the first compile left
    /// (`jitgen::compile::frameless_summary`) instead of walking the
    /// bodies again. The code is the same either way.
    ///
    #[test]
    fn frameless_callee_is_not_compiled_again_by_the_next_walk() {
        let replays = || CODEGEN.with(|codegen| codegen.borrow().frameless_summary_replays);
        let before = replays();
        run_test_once(
            r#"
            class FramelessSummaryV
              def initialize(x, y); @x = x; @y = y; end
              attr_reader :x, :y
              def dot(o) = @x * o.x + @y * o.y
              def len2 = dot(self)
            end
            def frameless_summary_run(n)
              a = FramelessSummaryV.new(3, 4)
              b = FramelessSummaryV.new(5, 6)
              s = 0
              i = 0
              while i < n
                j = 0
                while j < 10
                  s += a.len2 + a.dot(b) + j
                  j += 1
                end
                s -= b.len2
                i += 1
              end
              s
            end
            [frameless_summary_run(40), frameless_summary_run(40)]
            "#,
        );
        assert!(
            replays() > before,
            "no frameless callee was taken from the compilation's summaries"
        );
    }
}

/// The loop a compilation unit starts at, for the profiler: its bytecode
/// index and source line (`None`: a whole method).
#[cfg(feature = "prof")]
fn prof_loop_at(
    globals: &Globals,
    iseq_id: ISeqId,
    position: Option<BytecodePtr>,
) -> Option<(u32, u32)> {
    let pc = position?;
    let iseq = &globals.store[iseq_id];
    let index = iseq.get_pc_index(Some(pc));
    let line = iseq
        .sourcemap
        .get(index.to_usize())
        .map_or(0, |loc| iseq.sourceinfo.get_line(loc));
    Some((index.to_usize() as u32, line as u32))
}
