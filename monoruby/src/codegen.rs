use std::hash::Hash;

use monoasm::*;
// Provides the `monoasm!` macro to the JIT subtree (`compiler`, `jitgen`,
// `patch`) via descendant visibility. The arch backends under `arch/` import
// it directly instead.
#[cfg(target_arch = "x86_64")]
use monoasm_macro::monoasm;
use std::sync::atomic::{AtomicI32, Ordering};
use std::time::Duration;

mod compiler;
#[cfg(feature = "jit-log")]
pub(crate) mod jit_timing;
mod jit_module;
pub mod jitgen;
mod patch;
pub mod runtime;
pub(crate) mod signal_table;

// Architecture-specific VM-tier backend. The asm-level VM construction,
// frame setup, invokers, native-function wrappers, bytecode dispatch, and
// the small asm helpers have separate x86-64 and aarch64 implementations,
// selected here by `target_arch`. Both live under `arch/` with a mirrored
// file layout (`codegen.rs`, `jit_module.rs`, `invoker.rs`, `wrapper.rs`,
// `vmgen.rs`); only the inherent `impl Codegen` / `impl JitModule` methods
// they provide differ per arch — the types themselves stay arch-neutral.
mod arch;

use self::jitgen::ChainReplay;
use self::jitgen::asmir::AsmEvict;

use super::*;
use crate::bytecodegen::inst::*;
use crate::codegen::jitgen::SpecializedCodeInfo;
use crate::executor::*;

const OPECODE: i64 = crate::bytecode::layout::OPCODE_BYTE as i64;

pub(crate) type MethodInvoker = extern "C" fn(
    &mut Executor,
    &mut Globals,
    FuncId,
    Value,
    *const Value,
    usize,
    Option<BlockHandler>,
    Option<Hashmap>,
) -> Option<Value>;

pub(crate) type BlockInvoker = extern "C" fn(
    &mut Executor,
    &mut Globals,
    &ProcData,
    Value,
    *const Value,
    usize,
    Option<Hashmap>,
) -> Option<Value>;

pub(crate) type BindingInvoker = extern "C" fn(&mut Executor, &mut Globals, Lfp) -> Option<Value>;

pub(crate) type FiberInvoker = extern "C" fn(
    &mut Executor,
    &mut Globals,
    &ProcData,
    Value,
    *const Value,
    usize,
    &mut Executor,
) -> Option<Value>;

/// The interpreter's code generator, one per [`crate::vm::Vm`].
pub(crate) use crate::vm::CODEGEN;
pub(crate) use compiler::panic_outcome;

#[cfg(feature = "perf")]
thread_local! {
    pub static PERF_FILE: std::cell::RefCell<std::fs::File> = std::cell::RefCell::new(
    {
        let pid = std::process::id();
        let temp_file = format!("/tmp/perf-{pid}.map");
        let file = match std::fs::File::create(&temp_file) {
            Err(why) => panic!("couldn't create {}: {}", temp_file, why),
            Ok(file) => file,
        };
        file
    });
}

/// Calls before a method is compiled, and loop iterations before a loop
/// is. They were 20 and 100: on ruby-bench that compiled many methods that
/// never became hot and fixed their types from too few calls, and 60 / 300
/// cut the instructions of a 4-iteration run by 1.5% on average (ruby-lsp
/// 6%, activerecord 4%) without making any benchmark slower.
const DEFAULT_COUNT_START_COMPILE: i32 = 60;
const DEFAULT_COUNT_LOOP_START_COMPILE: i32 = 300;

/// The thresholds in force, process-wide. The test harness sets the old
/// ones (`set_jit_thresholds`): its `run_test` runs a snippet 25 times and
/// expects the methods in it to be compiled by then.
static JIT_CALL_THRESHOLD: AtomicI32 = AtomicI32::new(if cfg!(test) {
    5
} else {
    DEFAULT_COUNT_START_COMPILE
});
static JIT_LOOP_THRESHOLD: AtomicI32 = AtomicI32::new(if cfg!(test) {
    15
} else {
    DEFAULT_COUNT_LOOP_START_COMPILE
});

fn count_start_compile() -> i32 {
    JIT_CALL_THRESHOLD.load(Ordering::Relaxed)
}

fn count_loop_start_compile() -> i32 {
    JIT_LOOP_THRESHOLD.load(Ordering::Relaxed)
}

///
/// Set the method and loop JIT thresholds for the whole process.
///
/// The loop threshold is an immediate in the VM's loop handler, emitted
/// when an interpreter instance's `Codegen` is created, so this must run
/// before the process's first instance is (the test harness calls it
/// first thing in `Globals::new_test`).
///
pub(crate) fn set_jit_thresholds(call: i32, loop_: i32) {
    JIT_CALL_THRESHOLD.store(call, Ordering::Relaxed);
    JIT_LOOP_THRESHOLD.store(loop_, Ordering::Relaxed);
}
const COUNT_RECOMPILE_ARECV_CLASS: i32 = 5;
const COUNT_DEOPT_RECOMPILE: i32 = 10;
/// See `Codegen::recompile_counts`.
const MAX_RECOMPILES_PER_METHOD: u32 = 4;
const COUNT_DEOPT_RECOMPILE_SPECIALIZED: i32 = 50;

/// A wrapper's method-JIT warm-up stub (see `Codegen::jit_stubs`).
#[derive(Clone)]
struct JitStub {
    /// The stub's counting code, right behind the wrapper's patchable entry
    /// jump (x86: the jump goes there until the method is compiled).
    #[cfg(target_arch = "x86_64")]
    cont: DestLabel,
    /// The warm-up counter word.
    #[cfg(target_arch = "x86_64")]
    counter: DestLabel,
    /// The warm-up counter word (heap-leaked).
    #[cfg(target_arch = "aarch64")]
    counter: u64,
}

/// AsmIr instructions of a unit per `RecompileDeopt` hit its recompile
/// budget allows (see `unit_recompile_budget`).
const UNIT_RECOMPILE_INSTS_PER_DEOPT: usize = 32;

///
/// The recompile budget of a compilation unit: how many times its
/// `RecompileDeopt` exits (sites the VM had not profiled when the unit was
/// compiled — `NotCached` and friends) may be taken, in total, before the
/// unit is recompiled.
///
/// The budget is shared by every such exit of the unit rather than counted
/// per exit — those of the specialized bodies the unit contains as well,
/// since their recompile rebuilds the same root unit — and it grows with
/// the unit's size. A recompile rebuilds the
/// whole unit, so its cost is proportional to the unit's size, while each
/// deopt costs roughly the same whatever the unit: paying for a recompile
/// only after the deopts have cost a comparable amount bounds the waste
/// either way (the ski-rental argument). A small unit keeps the old count
/// of `COUNT_DEOPT_RECOMPILE`. A huge one — a 256-way opcode `case`, whose
/// branches the VM profiles one by one as they first run — no longer
/// recompiles every time one of its many not-yet-profiled branches has been
/// taken ten times: with a per-exit count of ten, rubyboy's `Cpu#exec`
/// (≈350k instructions, ≈0.5 s to compile) was rebuilt 17 times, which was
/// 6 s of compilation on a 15 s run.
///
fn unit_recompile_budget(unit_insts: usize) -> i32 {
    (unit_insts / UNIT_RECOMPILE_INSTS_PER_DEOPT)
        .clamp(COUNT_DEOPT_RECOMPILE as usize, i32::MAX as usize) as i32
}

/// §9 9d allocatable GP pool. **Empty on both arches**: GP-pool residence
/// (`LinkMode::G`) has been abolished, so no slot is ever coloured into a
/// physical GP register — every general-purpose value lives in its frame home
/// (`LinkMode::S`) and floats keep their separate `FPReg` file. The pool used
/// to be x86-64 `r8`–`r11` (aarch64 was always empty, its `R8`–`R11`/`x5`–`x8`
/// overlapping the call-arg scratch); it carried a call result across a
/// capturing frame heap-move via the deopt write-back, which is now done
/// frame-relative through `AsmInst::RegToLfpStack` instead. Kept as a `&[GP]`
/// so the (now always-`None`) `find_vacant` plumbing degrades to a no-op.
pub(in crate::codegen) const GP_ALLOC_POOL: &[GP] = &[];

///
/// General purpose registers.
///
#[allow(dead_code)]
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub(crate) enum GP {
    Rax = 0,
    Rcx = 1,
    Rdx = 2,
    Rsp = 4,
    Rsi = 6,
    Rdi = 7,
    R8 = 8,
    R9 = 9,
    R10 = 10,
    R11 = 11,
    R12 = 12,
    R13 = 13,
    R14 = 14,
    R15 = 15,
    #[cfg(all(target_arch = "aarch64", feature = "aarch64-gp8"))]
    X25 = 25,
    #[cfg(all(target_arch = "aarch64", feature = "aarch64-gp8"))]
    X26 = 26,
    #[cfg(target_arch = "aarch64")]
    X27 = 27,
    #[cfg(target_arch = "aarch64")]
    X28 = 28,
}

/// aarch64 mapping of the (x86-named) abstract JIT register enum to physical
/// A64 registers, used by the aarch64 AsmIR→machine-code lowering (Phase 3b).
///
/// The **global** roles must match the aarch64 VM's global registers so that
/// JIT↔VM transitions agree: `R12`(Globals)→x20, `R14`(LFP)→x22,
/// `R15`(accumulator)→x23 (and the executor `rbx`→x19 and the PC x21 are
/// implicit, not in this enum). `R13`, the PC on x86-64, is only ever named
/// as the JIT's `SELF_IVAR_BASE` and maps to x24 here: x21 is read as a PC
/// by several aarch64 call sequences, while x24 is free in JIT code and
/// saved by every invoker. The **scratch** set maps to caller-saved `x0..=x8`,
/// leaving `x9..=x15` for per-`AsmInst` lowering temps. `Rsp`→`sp`.
/// The local allocator also uses the callee-saved x27/x28 and, with
/// `aarch64-gp8`, x25/x26. Ruby calls still flush the entire pool.
///
/// Note: the x86 and aarch64 C-call ABIs differ (x86 passes args in
/// rdi/rsi/rdx/rcx/r8/r9 and returns in rax; aarch64 uses x0..x7 / x0), so
/// call-argument lowering shuffles into x0..x7 explicitly rather than relying
/// on this 1:1 map.
#[cfg(target_arch = "aarch64")]
impl GP {
    pub(in crate::codegen) fn a64(self) -> monoasm::GReg {
        let n: u32 = match self {
            GP::Rax => 0,
            GP::Rcx => 1,
            GP::Rdx => 2,
            GP::Rsi => 3,
            GP::Rdi => 4,
            GP::R8 => 5,
            GP::R9 => 6,
            GP::R10 => 7,
            GP::R11 => 8,
            GP::R12 => 20,
            GP::R13 => 24,
            GP::R14 => 22,
            GP::R15 => 23,
            #[cfg(feature = "aarch64-gp8")]
            GP::X25 => 25,
            #[cfg(feature = "aarch64-gp8")]
            GP::X26 => 26,
            GP::X27 => 27,
            GP::X28 => 28,
            GP::Rsp => 31,
        };
        monoasm::GReg(n)
    }
}

impl GP {
    /// Inline attribute and Struct readers can run with unrelated GP residents.
    /// Their result and unset check must use a register outside the pool.
    #[cfg(target_arch = "x86_64")]
    const READER_RESULT: GP = GP::Rax;
    #[cfg(target_arch = "aarch64")]
    const READER_RESULT: GP = GP::R15;
}

/// `xmm{id+2}`; ids >= `PHYS_FPR_POOL` are spilled to a stack slot.
///
/// The `stress-spill-pool` cargo feature shrinks the pool to 2 so
/// that nearly every F-mode allocation overflows into a spill slot
/// — this exercises the LoadSpill / StoreSpill paths and the
/// spill-aware AsmInst lowerings throughout the entire test suite.
#[cfg(not(feature = "stress-spill-pool"))]
const PHYS_FPR_POOL: usize = 14;
#[cfg(feature = "stress-spill-pool")]
const PHYS_FPR_POOL: usize = 2;

///
/// Virtual floating-point register. The front-end (TraceIr → AsmIr)
/// allocates these and stores them in `LinkMode::F` / `LinkMode::Sf`
/// and inside `AsmInst` operands.
///
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[repr(transparent)]
pub struct FPReg(pub(crate) usize);

impl FPReg {
    /// A pool-resident id, i.e. one whose physical `xmm` is the same in
    /// every frame. Only such an id can name a register two frames agree
    /// on: a spill id resolves against the frame's own stack base.
    pub(crate) fn new(id: usize) -> Self {
        debug_assert!(id < PHYS_FPR_POOL);
        Self(id)
    }
}

///
/// Physical placement map: resolves a *virtual* [`FPReg`] to its concrete
/// [`FPRegLoc`] (a physical `xmm` register or an f64 spill slot).
///
/// This is the single chokepoint where the **physical register allocation**
/// phase (separation phase ②: virtual → physical) is expressed. Today it is the
/// fixed pool-vs-spill *formula*, parameterised only by the frame's
/// `base_stack_offset`: an id `< PHYS_FPR_POOL` lives in physical `xmm{id+2}`,
/// any higher id spills to an 8-byte stack slot. Crucially a spilled float stays
/// **unboxed f64 on the stack** (never boxed) — the box-avoidance that makes the
/// spill cheap. A later allocator pass replaces the formula with an explicit
/// per-`FPReg` assignment behind this same `resolve` seam, without touching any
/// emission site.
///
#[derive(Debug, Clone, Copy)]
pub(crate) struct PhysMap {
    base_stack_offset: usize,
}

impl PhysMap {
    pub(crate) fn new(base_stack_offset: usize) -> Self {
        Self { base_stack_offset }
    }

    ///
    /// Resolve a virtual FP register to its physical location.
    ///
    /// ③ is **policy-free**: it takes the virtual fpr's frame-independent
    /// physical slot from [`physical_slot`], then applies this frame's
    /// `base_stack_offset` to turn a spill-slot index into a concrete
    /// `[rbp/x29 - off]`.
    ///
    pub(crate) fn resolve(&self, reg: FPReg) -> FPRegLoc {
        self.apply_base(physical_slot(reg))
    }

    ///
    /// Turn a frame-independent [`PhysSlot`] into a concrete [`FPRegLoc`] by
    /// applying this frame's stack base to spill-slot indices.
    ///
    fn apply_base(&self, slot: PhysSlot) -> FPRegLoc {
        match slot {
            PhysSlot::Xmm(p) => FPRegLoc::Xmm(p),
            // `fdisp`: a frameless body entered without moving the frame
            // pointer addresses its spill slots from the caller's.
            PhysSlot::Spill(n) => FPRegLoc::Spill(
                (self.base_stack_offset as i32) - 24 + 8 * (n as i32) + jitgen::fdisp(),
            ),
        }
    }
}

///
/// A *frame-independent* physical placement for a virtual FP register: either a
/// physical `xmm` register, or the `n`-th f64 spill slot (turned into a concrete
/// `base`-relative offset by [`PhysMap::apply_base`]). This is the unit ②
/// ([`physical_slot`]) assigns; ③ ([`PhysMap::resolve`]) only applies the frame base.
///
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum PhysSlot {
    Xmm(u64),
    Spill(usize),
}

///
/// ② physical-placement policy for a virtual fpr: id `< PHYS_FPR_POOL` →
/// `xmm{id+2}`, else spill-slot `id - PHYS_FPR_POOL`.
///
#[inline]
fn physical_slot(reg: FPReg) -> PhysSlot {
    let i = reg.0;
    if i < PHYS_FPR_POOL {
        PhysSlot::Xmm(i as u64 + 2)
    } else {
        PhysSlot::Spill(i - PHYS_FPR_POOL)
    }
}

///
/// Location where a `VirtFPReg`'s value lives at code-generation
/// time. `Phys(N)` means physical `xmm{N}` directly usable in
/// `monoasm! { ... xmm(N) ... }`; `Spill(off)` means the 8-byte slot
/// at `[rbp - off]`. Spill-aware codegen lowerings build per-operand
/// asm based on this — e.g. `addsd xmm, mem` when the rhs operand is
/// spilled, instead of forcing a scratch load.
///
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub(super) enum FPRegLoc {
    Xmm(u64),
    Spill(i32),
}

/// Emission-time placeholder for a class-version guard's imm32
/// (`check_version`): outside the imm8 range, so monoasm is pinned to
/// the 4-byte-immediate `cmp` encoding, keeping every patch site a
/// fixed 4 bytes. Never compared at runtime — `jit_compile` overwrites
/// all sites with the unit's real version before the code is published.
pub(crate) const VERSION_IMM_SENTINEL: i32 = 0x8000_0000u32 as i32;

/// The JIT's code memory: monoasm's `JitMemory`, with every call that
/// writes or publishes code also moving [`CODE_EPOCH`]: `finalize` and
/// `set_executable` (which every write is followed by on aarch64, for the
/// I-cache), and the in-place patches `apply_jmp_patch_address` and
/// `mark_dirty` (which on x86-64 need no `set_executable` to take effect,
/// and are not always followed by one). A thread taking the GVL
/// serializes its instruction stream only when the epoch moved since it
/// last did (`gvl.rs`), so a handoff between threads that only run code
/// already seen (puma's reactor and worker, once warm) skips the `cpuid`,
/// which exits to the hypervisor in a VM.
pub struct Jit {
    mem: JitMemory,
    /// The parts of the two code pages a core dump leaves out.
    code_dump: [crate::core_dump::Reservation; 2],
}

impl Jit {
    pub(crate) fn new(mut mem: JitMemory) -> Self {
        use crate::core_dump::{CHUNK, Reservation};
        let [(base0, _), (base1, _)] = Self::extents(&mut mem);
        // monoasm lays the two code pages out back to back and, except on
        // macOS (where nothing is marked), the data page after them. The
        // data page's position is not to be had, so a fixed part of it
        // stays in the dump: far more than the constants of any program.
        let page_len = base1 - base0;
        #[cfg(target_os = "linux")]
        Reservation::new(base1 + page_len, page_len, 4 * CHUNK);
        Jit {
            mem,
            code_dump: [base0, base1].map(|base| Reservation::new(base, page_len, CHUNK)),
        }
    }

    /// The base of each code page and how much of it is written.
    fn extents(mem: &mut JitMemory) -> [(usize, usize); 2] {
        let cur = mem.get_page();
        let extents = [0, 1].map(|page| {
            mem.select_page(page);
            let base = mem.as_slice().as_ptr() as usize;
            let pos = mem.get_current_address().as_ptr() as usize;
            (base, pos - base)
        });
        mem.select_page(cur);
        extents
    }

    /// The code tails were mapped afresh (in a forked child): take them
    /// out of the core dump again.
    pub(crate) fn code_tails_remapped(&self) {
        self.code_dump.iter().for_each(|r| r.exclude_rest());
    }

    pub(crate) fn finalize(&mut self) {
        self.mem.finalize();
        let extents = Self::extents(&mut self.mem);
        for (dump, (base, used)) in self.code_dump.iter_mut().zip(extents) {
            dump.used_up_to(base + used);
        }
        code_published();
    }

    pub(crate) fn set_executable(&mut self) {
        self.mem.set_executable();
        code_published();
    }

    pub(crate) fn mark_dirty(&mut self, ptr: *const u8, len: usize) {
        self.mem.mark_dirty(ptr, len);
        code_published();
    }

    #[cfg(target_arch = "x86_64")]
    pub(crate) fn apply_jmp_patch_address(&mut self, patch_point: CodePtr, jmp_dest: &DestLabel) {
        self.mem.apply_jmp_patch_address(patch_point, jmp_dest);
        code_published();
    }
}

impl std::ops::Deref for Jit {
    type Target = JitMemory;
    fn deref(&self) -> &JitMemory {
        &self.mem
    }
}

impl std::ops::DerefMut for Jit {
    fn deref_mut(&mut self) -> &mut JitMemory {
        &mut self.mem
    }
}

/// Moves each time JIT code is written, patched or published. Starts at 1, so a thread whose last seen epoch is the
/// initial 0 serializes on its first acquire.
pub(crate) static CODE_EPOCH: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(1);

#[inline]
fn code_published() {
    // Release: a thread that reads the new epoch (Acquire, in
    // `Gvl::on_acquired`) also sees the code written before it. The GVL
    // handoff orders the two anyway; this keeps the epoch correct alone.
    CODE_EPOCH.fetch_add(1, std::sync::atomic::Ordering::Release);
}

pub struct JitModule {
    pub(crate) jit: Jit,
    class_version: DestLabel,
    /// The JIT's own class-version word. Compiled units snapshot and guard
    /// against *this* word, not `class_version`: the VM's word moves on
    /// every method-table change, while this one moves only on a change
    /// whose reach no method name bounds (`include` / `prepend`, a
    /// refinement activation). A plain definition, removal or visibility
    /// change instead invalidates only the units the name index says
    /// resolved that name (`Store::jit_method_changed`), so a `def` on a
    /// throwaway object's singleton class costs the rest of the compiled
    /// code nothing.
    jit_class_version: DestLabel,
    /// x86 only: the class-version-guard imm32 patch sites of the unit
    /// currently being compiled. Each guard emits `movl rax, imm32`
    /// (fixed 5-byte encoding) with the compile-time version baked in
    /// and pushes a label bound right after it; a successful salvage
    /// re-stamps every site through `version_imm_sites`. Collected by
    /// `check_version` (the single choke point emitting the compare, so
    /// a site cannot be forgotten) and drained per unit by
    /// `jit_compile`.
    pub(in crate::codegen) unit_version_patch_sites: Vec<DestLabel>,
    /// x86 only: per-unit imm32 patch-site lists, keyed by the unit's
    /// snapshot-word address (the `DestLabel` the salvage records
    /// already carry). `set_class_version` patches the word *and* every
    /// registered site, so the salvage plumbing needs no signature
    /// changes. Units live for the process lifetime (JIT code is never
    /// freed), so entries are never removed.
    pub(in crate::codegen) version_imm_sites: std::collections::HashMap<u64, Vec<DestLabel>>,
    const_version: DestLabel,
    /// The word compiled units' const-version guards read: moved only by a
    /// change no constant name describes (`Globals::const_version_inc`:
    /// an include / prepend reshaping a lookup chain). A change to one
    /// name invalidates just the units that folded it, by clearing their
    /// snapshot words (`Codegen::invalidate_const_name`), so the VM's
    /// `const_version` — moved by every definition, since a VM cache
    /// records no name — no longer fails every unit's guard.
    jit_const_version: DestLabel,
    /// The safepoint poll word (see poll_flag.rs for the lane protocol).
    /// JIT data so the VM/JIT poll sites can address it rip-relative.
    poll_flag: DestLabel,
    ///
    /// Raise error.
    ///
    /// ### in
    /// - r13: PC + 1
    /// - r14: LFP
    ///
    /// ### destroy
    /// - caller saved registers
    ///
    entry_raise: DestLabel,
    ///
    /// Execute GC.
    ///
    /// ### in
    /// - rbx: &mut Executor
    /// - r12: &mut Globals
    ///
    /// ### out
    /// - rax: None if Interrupt is thrown.
    ///
    /// ### destroy
    /// - rax
    /// - stack
    ///
    exec_gc: DestLabel,
    ///
    /// Convert f64 to Value.
    ///
    /// ### in
    /// - xmm0: f64
    ///
    /// ### out
    /// - rax: Value
    ///
    /// ### destroy
    /// - rcx
    ///
    f64_to_val: DestLabel,
    ///
    /// Dump stack trace and go panic.
    ///
    /// #### in
    /// - rbx: &mut Executor
    /// - r12: &mut Globals
    ///
    entry_panic: DestLabel,
    ///
    /// Shared out-of-line half of the generational-GC write barrier: save
    /// the caller-saved registers, call `jit_module::jit_write_barrier`,
    /// restore, and return. Reached from every JIT inline store whose
    /// fast-path tests (parent armed + heap child) fail, so the per-site
    /// footprint is one call instead of the full save/call/restore blob.
    ///
    /// #### in (x86-64)
    /// - rdi: parent &RValue
    ///
    /// #### in (aarch64)
    /// - x9: parent &RValue; the *site* preserves its own live LR around
    ///   the `bl` (`str/ldr x30`), the stub only preserves the `bl`-written
    ///   return address across its inner call.
    ///
    /// #### destroy
    /// - nothing (fully transparent)
    ///
    write_barrier: DestLabel,
    ///
    /// Shared out-of-line half of an inline ivar store's type check
    /// (`LInst::IvarTyCheck`): widen the slot's type state with
    /// `ivar_ty::jit_ivar_ty_observe`.
    ///
    /// #### in (x86-64)
    /// - rdi: the object
    /// - [rsp + 8]: the ivar id, [rsp + 16]: the stored value
    ///
    /// #### destroy
    /// - nothing (fully transparent)
    ///
    ivar_ty_observe: DestLabel,
    ///
    /// The block a `yield` in the running frame calls, found without
    /// leaving machine code: the frame the block was given to (the end of
    /// the running frame's outer chain), then its outer frame and FuncId
    /// from the handler in that frame's block slot — a Proc's own, or for
    /// the block literal of a caller (a proxy) through
    /// [`Self::yield_proxy`]. Shared by the VM's `yield` and the JIT's
    /// generic one; called (`call` / `bl`), a leaf.
    ///
    /// #### in
    /// - r14 (x22): the running frame
    /// - rbx (x19): &mut Executor
    ///
    /// #### out
    /// - rax (x0): the block's outer frame, or 0 when this does not answer
    ///   (no block, a Symbol, an object to convert, a control frame chain
    ///   that ends before the literal's frame: another fiber's). The
    ///   caller then asks `runtime::get_yield_data`, which also raises.
    /// - rdx (x1): the block's FuncId, or 0 for a `Symbol#to_proc` Proc
    ///   (rax is the symbol's frame), as `get_yield_data` answers.
    ///
    /// #### destroy
    /// - rcx, rsi, rdi (x9 - x11)
    ///
    yield_block: DestLabel,
    ///
    /// The proxy half of [`Self::yield_block`], for a caller that has
    /// the handler in hand: find the control frame of the frame holding
    /// the handler, go up as many control frames as the proxy says, and
    /// answer that frame (its live copy, had it moved to the heap) with
    /// the proxy's FuncId.
    ///
    /// #### in
    /// - rdi (x10): the frame whose block slot holds the handler
    /// - rax (x0): the handler, a proxy (a Fixnum: `(FuncId << 16) + depth`)
    /// - rbx (x19): &mut Executor
    ///
    /// #### out, destroy
    /// - as [`Self::yield_block`]
    ///
    yield_proxy: DestLabel,
    ///
    /// The interpreter's second in-line argument binding, shared by its
    /// `send` / `super` / `yield` handlers: called (`call` / `bl`, a
    /// leaf) when a call site that passes positional arguments only
    /// (`SendSimple` and its like) meets a callee the first in-line
    /// binding (required parameters only, as many values) leaves out.
    /// The callee frame is under construction below the stack pointer.
    /// A `yield` the JIT compiles without knowing the block (`gen_yield`
    /// / `emit_yield`) binds through it in the same way.
    ///
    /// It binds:
    /// - a method or a native function with optional parameters, keyword
    ///   parameters that all have a default, or a `&block` parameter
    ///   (`FuncData::inl_min`): the values passed, and `None` in the
    ///   optional and keyword slots after them, which is what the
    ///   callee's prologue (a native function's argument reader) takes
    ///   for "not given";
    /// - a block with required parameters only handed another count of
    ///   values: the values that fit, nil for the parameters left over.
    ///   Not a lone value to a block with several parameters, which may
    ///   be an Array to spread.
    ///
    /// Everything else is left to `runtime::vm_handle_arguments`.
    ///
    /// #### in
    /// - r9 (x9): the number of positional arguments
    /// - rdx (x10): the address of the first argument
    /// - rax: the `kind` byte of the callee's `Meta` (x14: the `Meta`)
    /// - r15 (x15): &FuncData
    ///
    /// #### out
    /// - ZF set (x0 != 0) when the arguments are bound, the block slot
    ///   of the callee frame included
    ///
    /// #### destroy
    /// - rax, rdi, rsi, r8, r9 (x0, x9, x11 - x13, x16, x17)
    ///
    vm_bind_args: DestLabel,
    /// Shared out-of-line half of every recompile / salvage point of
    /// compiled code: saves the caller-save registers, hands the request to
    /// `compiler::jit_recompile_request` and restores them. A unit has about
    /// a dozen such points; inline, the save and restore were more than half
    /// of a small unit's bytes.
    ///
    /// #### in
    /// - rax: the request (`compiler::RecompileRequest`)
    /// - r12: &mut Globals
    /// - r14: Lfp
    ///
    /// #### out
    /// - rax: the entry's answer (0 where it has none)
    ///
    /// #### destroy
    /// - nothing else
    ///
    #[cfg(target_arch = "x86_64")]
    recompile_thunk: DestLabel,
    ///
    /// Raise StackOverFlow error.
    ///
    /// #### in
    /// - rbx: &mut Executor
    ///
    vm_stack_overflow: DestLabel,
    dispatch: Box<[CodePtr; 256]>,
    /// The handlers as `construct_vm` laid them out: what `dispatch` holds
    /// outside trace mode (`Codegen::set_trace_level`).
    vm_dispatch: Box<[CodePtr; 256]>,
    /// The handlers trace mode's pre-instruction stub continues with:
    /// `vm_dispatch` with a `LoopStart` that only polls.
    trace_base: Box<[CodePtr; 256]>,
    bop_redefined_flags: DestLabel,
    /// One word, one bit per [`VmBop`]. A bit turns on once `Integer#<op>`
    /// is replaced; the VM handler for that operator tests its own bit and
    /// skips its inline computation.
    bop_flags: DestLabel,
}

impl std::ops::Deref for JitModule {
    type Target = Jit;
    fn deref(&self) -> &Self::Target {
        &self.jit
    }
}

impl std::ops::DerefMut for JitModule {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.jit
    }
}

impl JitModule {
    pub(crate) fn get_address_pair(&mut self) -> (CodePtr, CodePtr) {
        assert_eq!(0, self.jit.get_page());
        let ptr0 = self.jit.get_current_address();
        self.jit.select_page(1);
        let ptr1 = self.jit.get_current_address();
        self.jit.select_page(0);
        (ptr0, ptr1)
    }

    /// `(base, bytes written so far)` of each of the two code pages, for
    /// `fork::JitInheritance`. Only reads the cursors: no write mode is
    /// entered (the forking thread returns into code in these pages).
    pub(crate) fn code_page_extents(&mut self) -> [(usize, usize); 2] {
        Jit::extents(&mut self.jit.mem)
    }

    pub(crate) fn get_wrapper_info(
        &mut self,
        pair: (CodePtr, CodePtr),
    ) -> (CodePtr, usize, CodePtr, usize) {
        let (ptr0, ptr1) = pair;
        assert_eq!(0, self.jit.get_page());
        let size0 = self.jit.get_current_address() - ptr0;
        self.jit.select_page(1);
        let size1 = self.jit.get_current_address() - ptr1;
        self.jit.select_page(0);
        (ptr0, size0 as usize, ptr1, size1 as usize)
    }

    /// Patch a compilation unit's class-version snapshot word (the
    /// `class_version_label` created by `jit_compile`) to *version*,
    /// re-validating every `GuardClassVersion` in the unit after a
    /// successful class salvage.
    pub fn set_class_version(&mut self, version: u32, label: &DestLabel) {
        let p = self.jit.get_label_address(label).as_ptr() as *mut u32;
        // The word is a `const_i32`, so it lives in a *code* page, not the
        // data page — see `set_const_version` for why that matters here.
        self.jit.mark_dirty(p as *const u8, 4);
        // SAFETY: the label names a 4-byte word emitted by `jit_compile`,
        // just made writable by `mark_dirty`.
        unsafe { *p = version };
        // x86: the unit's guards compare an *inline imm32* against the
        // global version (no per-unit data load on the hot path); the
        // word above is retained as the salvage records' key and for the
        // aarch64 twin, which still reads it. Re-stamp every imm site of
        // this unit. Patching is safe here: JIT code runs only under the
        // GVL, and this thread holds it. Other threads (and suspended
        // fibers) may still have frames *inside* this unit's code, parked
        // in a call, which run on past these guards once they come back —
        // so a word is stamped only after the assumptions of the very unit
        // it belongs to were checked, never those of a unit that replaced
        // it (#2520).
        if let Some(sites) = self.version_imm_sites.get(&(p as u64)) {
            let sites = sites.clone();
            self.stamp_version_imm_sites(&sites, version);
        }
        self.jit.set_executable();
    }

    /// Overwrite the imm32 of every registered class-version guard site
    /// with *version*. A site label is bound immediately after its
    /// `cmpl [rip + global], imm32`, so the imm is the 4 bytes before
    /// it. Used by `jit_compile` for the initial stamp (replacing the
    /// emission-time `VERSION_IMM_SENTINEL`, before the code is
    /// published) and by `set_class_version` on a salvage re-stamp.
    /// The caller owns the following `set_executable`.
    pub(in crate::codegen) fn stamp_version_imm_sites(
        &mut self,
        sites: &[DestLabel],
        version: u32,
    ) {
        for site in sites {
            let imm = unsafe { self.jit.get_label_address(site).as_ptr().sub(4) } as *mut u32;
            self.jit.mark_dirty(imm as *const u8, 4);
            // SAFETY: `check_version` bound the label right after its
            // `cmpl`'s 4-byte imm32, just made writable by `mark_dirty`.
            // Unaligned by nature (an instruction immediate), hence
            // `write_unaligned`; single-threaded JIT execution makes the
            // non-atomic store unobservable mid-write.
            unsafe { imm.write_unaligned(version) };
        }
    }

    /// Patch a compilation unit's const-version snapshot word (see
    /// `Codegen::unit_const_version`) to *version*, re-validating every
    /// `GuardConstVersion` in the unit after a successful const salvage.
    pub fn set_const_version(&mut self, version: u64, label: &DestLabel) {
        let p = self.jit.get_label_address(label).as_ptr() as *mut u64;
        // Both unit snapshot words are `const_i64`/`const_i32` labels, and
        // monoasm's `resolve_constants` emits those into the *code* page
        // (only `data_i64`/`data_i32` reach the always-writable data page —
        // which is where every other patchable word here lives: the global
        // `class_version` / `const_version`, `poll_flag`, `bop_flags`, the
        // deopt counters). On Apple Silicon the code pages are `MAP_JIT`
        // and write-protected for the thread whenever it is not emitting,
        // which is exactly the case on the salvage path: it runs out of
        // compiled code. Storing through the raw pointer there is a SIGBUS.
        // `mark_dirty` flips the pages writable and records the 8 bytes so
        // the matching `set_executable` re-protects them and flushes only
        // that range. Both calls are no-ops on x86-64.
        self.jit.mark_dirty(p as *const u8, 8);
        // SAFETY: the label names an 8-byte word emitted by `jit_compile`,
        // just made writable by `mark_dirty`.
        unsafe { *p = version };
        self.jit.set_executable();
    }

    #[cfg(feature = "perf")]
    pub(crate) fn perf_write(info: (CodePtr, usize, CodePtr, usize), desc: &str) {
        use std::io::Write;
        PERF_FILE.with(|file| {
            let mut f = file.borrow_mut();
            f.write_all(format!("{:x} {:x} {desc}\n", info.0.as_ptr() as usize, info.1).as_bytes())
                .unwrap();
            f.write_all(format!("{:x} {:x} {desc}\n", info.2.as_ptr() as usize, info.3).as_bytes())
                .unwrap();
        });
    }

    #[cfg(feature = "perf")]
    pub(crate) fn perf_info(&mut self, pair: (CodePtr, CodePtr), func_name: &str) {
        let info = self.get_wrapper_info(pair);
        Self::perf_write(info, func_name);
    }
}

impl JitModule {
    ///
    /// Execute GC. (for JIT code)
    ///
    /// ### in
    /// - rbx: &mut Executor
    /// - r12: &mut Globals
    ///
    /// ### out
    /// - rax: None if Interrupt is thrown.
    ///
    /// ### destroy
    /// - rax, rcx
    /// - stack
    ///
    #[cfg(target_arch = "x86_64")]
    fn jit_execute_gc(
        &mut self,
        wb: &jitgen::WriteBack,
        error: &DestLabel,
        deopt: &DestLabel,
        site: BytecodePtr,
        base: usize,
    ) {
        self.execute_gc_inner(error, Some((deopt, site)), |s| s.gen_write_back(wb, base));
    }
}

#[derive(Clone, Copy, PartialEq, Debug)]
struct CompilationUnitId(usize);

#[allow(dead_code)]
struct CompilationUnitInfo {
    /// `ISeqId``.
    iseq_id: ISeqId,
    /// `ClassId`` of *self*.
    self_class: ClassId,
    /// Bytecode position. (`Some`` for loop compilation, `None`` for method compilation)
    position: Option<BytecodePtr>,
    /// Entry point of the machine code.
    codeptr: CodePtr,
    /// Specialized code info in the compilation unit.
    specialized_info: SpecializedCodeInfo,
    /// span of the generated code ((inline_code_start, inline_code_len), (outline_code_start, outline_code_len)).
    span: ((CodePtr, usize), (CodePtr, usize)),
    /// compilation time.
    elapsed: Duration,
}

///
/// What `Class#allocate` may build inline instead of calling the class's
/// `alloc_func`. Decided at compile time by `gen_class_allocate_inline`,
/// which knows the receiver class exactly (it is identity-guarded), and
/// consumed by each backend's `emit_class_allocate`.
///
/// Both payloads are small enough to write with a handful of stores, so the
/// call disappears entirely — the cell itself comes from `emit_alloc_cell`.
///
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum InlineAlloc {
    /// A plain object (`default_alloc_func`): header, `var_table = None`,
    /// and `OBJECT_INLINE_IVAR` nil ivar slots.
    Object,
    /// A `Struct` subclass instance (`struct_alloc_func`) with `len`
    /// members, all nil. Only used when `len <= STRUCT_INLINE_SLOTS`, so
    /// the slots live inline and no heap buffer is needed.
    Struct(u16),
}

///
/// The longest piece, in bytes, `emit_string_shl` copies with inline moves;
/// a longer one is handed to `memcpy`. Below this the call costs more than
/// the few 16-byte moves it replaces.
pub(crate) const STRING_SHL_INLINE_COPY_MAX: usize = 64;

///
/// Which `String#<<` argument shapes `emit_string_shl` inlines at a given
/// call site. Decided by `string_shl_gen` from the abstract state's proof
/// of the argument class: a proven Integer / String argument emits only its
/// own fast path, an unproven one gets both (the shapes are discriminated
/// at run time from the value's tag / object type anyway, so the hint only
/// trims dead code).
///
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum StringShlHint {
    /// Emit only the Fixnum byte-append fast path.
    Fixnum,
    /// Emit only the String-append fast path.
    Str,
    /// Emit both fast paths (the Fixnum tag test dispatches).
    Both,
}

///
/// Where an inline allocation's 8-byte object header comes from.
///
#[derive(Debug, Clone, Copy)]
pub(crate) enum CellHeader {
    /// A header known at compile time: a fresh object of a statically
    /// known class and type.
    Imm(u64),
    /// `Header::newborn()` of the template object at this address — its
    /// header word with the generational-GC state masked off
    /// (`NEWBORN_LITERAL_MASK`). Used for String and Array literals, where the
    /// copy inherits the template's class, type and frozen/chilled bits
    /// but must start young. Read at run time rather than baked, so a
    /// template whose bits change later can never desync the copies.
    NewbornOf(u64),
}

/// The ways out of an inline callee's body (`Codegen::inline_ctx`), and
/// what a materializing exit needs to know about the `InlineCall` running
/// it (`Codegen::gen_frameless_materialize`).
pub(in crate::codegen) struct InlineCtx {
    /// The continuation of the `InlineCall`: the body's `Ret` jumps here
    /// with the return value in rax / x0 (or xmm1 / d1 for a raw float).
    pub(in crate::codegen) done: DestLabel,
    /// Where a redo exit of the body goes: a trampoline that restores the
    /// caller's fprs and continues to the caller's deopt at the call.
    pub(in crate::codegen) redo: DestLabel,
    /// How far below the enclosing frame the window starts (added to the
    /// frame displacement, `jitgen::fdisp`, for the body).
    pub(in crate::codegen) delta: i32,
    /// The caller's fprs the `InlineCall` saved below the stack pointer.
    pub(in crate::codegen) using_fpr: jitgen::UsingFpr,
    /// The caller's state at the call: its write-back, spill base, result
    /// slot and call-site pc.
    pub(in crate::codegen) replay: jitgen::ChainReplay,
    /// The callee's `Meta`, the word a frame of it carries at `LFP_META`.
    pub(in crate::codegen) meta: u64,
    /// The callee is a block run by a frameless `yield`: the window's
    /// `LFP_OUTER` word was written by the yield site
    /// (`AbstractState::fill_yield_window`), so a materializing exit keeps
    /// it instead of writing the `0` of a method frame.
    pub(in crate::codegen) block: bool,
    /// The `LFP_BLOCK` word of a frame of the callee: the literal block of
    /// the call site that runs a frameless iterator, as
    /// `BlockHandler::from_caller`, or 0 (`AsmInst::InlineCall`).
    pub(in crate::codegen) block_handler: u64,
    /// The block's window was left without its home by the yield site
    /// (`AsmInst::InlineCall::lazy_home`): a materializing exit writes the
    /// LFP this many bytes above the window's as `LFP_OUTER`, and that
    /// frame's `self` as slot 0.
    pub(in crate::codegen) lazy_home: Option<i32>,
}

///
/// A patchable top-level specialized-callee body: the target of a
/// `RecompileDeoptSpecialized` / `GuardClassVersionSpecialized` recompile
/// request (`Codegen::recompile_specialized`).
///
#[derive(Clone)]
pub(crate) struct SpecializedPatchEntry {
    pub(crate) iseq_id: ISeqId,
    /// The compilation unit this body was installed under (its root).
    ///
    /// Two things ride on it. All guards of one compilation — the root's
    /// and every inlined child's — read the *same* class-version word, and
    /// the unit's inline-cache map covers them all, so a child's
    /// class-version guard failure can be salvaged by re-validating the
    /// owner unit (`salvage_method_unit` / `salvage_loop_unit`). And a
    /// recompile request names the unit to rebuild
    /// (`Codegen::recompile_specialized`), since a specialized body is
    /// never replaced on its own.
    pub(crate) owner: Option<(ISeqId, ClassId, Option<BytecodePtr>)>,
    /// The class-version word this entry's compiled body actually reads —
    /// the owning root compilation's cell (one `const_i32` per root compile,
    /// shared by the root and all its specialized children). The owner
    /// record's label (`JitInfo::class_version_label`) is written only by
    /// the *first* `compile_patch` of the (iseq, class) pair, so after a
    /// whole-method recompile it names the first compile's cell while the
    /// live body reads a fresh one; a salvage that patched only the record's
    /// label would then "heal" a word this body never reads, deopting it on
    /// every call forever (observed as 74.9k/run `Class#new` deopts in the
    /// activerecord workload). `salvage_specialized` stamps this word too.
    pub(crate) class_version_label: DestLabel,
}

///
/// The allocator's inline-allocation state as the JIT addresses it: the
/// address of the `Allocator` itself and the byte displacement of each
/// field the cell-acquisition fast path reads or writes
/// (`emit_cell_acquire` on each backend). All fields live in the one
/// struct, so the displacements are small and non-negative.
///
#[derive(Debug, Clone, Copy, Default)]
pub(crate) struct AllocFastState {
    pub(crate) base: u64,
    /// `free` (the free-list head, `0` = empty).
    pub(crate) free: u32,
    /// `free_list_count`.
    pub(crate) free_count: u32,
    /// `total_allocated_objects`.
    pub(crate) total: u32,
    /// `used_in_current` (the bump index).
    pub(crate) used: u32,
    /// `current_page`.
    pub(crate) page: u32,
}

impl AllocFastState {
    fn new(
        base: usize,
        free: *mut usize,
        free_count: *mut usize,
        total: *mut usize,
        used: *mut usize,
        page: *mut usize,
    ) -> Self {
        let off = |p: *mut usize| {
            let d = (p as usize)
                .checked_sub(base)
                .expect("allocator field below the allocator");
            // aarch64 addresses each field with a scaled unsigned 12-bit
            // immediate (`ldr x, [base, #imm]`, imm <= 32760).
            assert!(d % 8 == 0 && d <= 32760, "allocator field displacement {d}");
            d as u32
        };
        Self {
            base: base as u64,
            free: off(free),
            free_count: off(free_count),
            total: off(total),
            used: off(used),
            page: off(page),
        }
    }
}

/// aarch64: the side-exit handler labels a frame still has references
/// to while an inline body is laid down inside it (`AsmInst::InlineCall`).
///
/// The frame's own thunk pass (`Codegen::a64_thunk_side_exits`) runs
/// between its `AsmInst`s, so it cannot run before the body is over, and
/// a body with its islands can be longer than the `TBZ` / `TBNZ` reach
/// on its own (bodies nested in bodies; a body of two-arm numeric
/// operators, each with exits of its own). So the body's islands bind
/// these labels as well, to `b successor` thunks, once the run since
/// *watermark* passes the drain threshold; the frame takes the
/// successors back when the body is over.
#[cfg(target_arch = "aarch64")]
pub(in crate::codegen) struct A64OuterSideExits {
    /// The frame's `side_exit_watermark` at the `InlineCall`: no
    /// reference to one of the labels is older.
    pub(in crate::codegen) watermark: usize,
    /// `(index in the frame's `pending_side_exits`, the label its
    /// handler is to be bound under)`; the successors once *thunked*.
    pub(in crate::codegen) entries: Vec<(usize, DestLabel)>,
    /// Whether an island of the body has bound the labels.
    pub(in crate::codegen) thunked: bool,
}

/// aarch64: one out-of-line slow path waiting for the next side-exit
/// island (`Codegen::pending_cold_stubs`, `Codegen::a64_cold_stub`).
#[cfg(target_arch = "aarch64")]
pub(in crate::codegen) struct A64ColdStub {
    /// What the hot path's conditional branch targets.
    pub(in crate::codegen) entry: DestLabel,
    /// The frame displacement at the hot path (`jitgen::fdisp`), back in
    /// force while `body` is emitted.
    pub(in crate::codegen) fdisp: i32,
    /// Where the hot path referenced `entry`, while that conditional
    /// branch (±1 MiB) is still the only reference; `None` once a range
    /// thunk took it over (`a64_thunk_cold_stubs`).
    pub(in crate::codegen) referenced_at: Option<usize>,
    pub(in crate::codegen) body: Box<dyn FnOnce(&mut Codegen)>,
}

/// Set in a trace level (`Store::trace_level`) while allocations are
/// recorded, next to the level TracePoint needs.
pub(crate) const TRACE_ALLOC: u8 = 0x80;

/// The interpreter's part in recording allocations
/// ([`Codegen::set_trace_level`]).
struct AllocStep {
    stub: CodePtr,
    /// Written by the stub.
    places: Box<crate::alloc_trace::Places>,
    /// The handlers the stub continues with.
    next: Box<[CodePtr; 256]>,
}

///
/// Machine code generator
///
pub struct Codegen {
    pub(crate) jit: JitModule,
    class_version_addr: *mut u32,
    jit_class_version_addr: *mut u32,
    const_version_addr: *mut u64,
    jit_const_version_addr: *mut u64,
    /// Per constant name, the snapshot words of the units that folded a
    /// constant whose resolution involves it (`ConstSalvageMap::
    /// name_epochs`). `Globals::set_constant` / `remove_constant` clear
    /// them (`invalidate_const_name`), which fails exactly those units'
    /// const guards. Units live for the process lifetime (JIT code is
    /// never freed), so a word of a replaced unit is only written, never
    /// read again; entries are never removed.
    const_name_words: HashMap<IdentId, Vec<u64>>,

    /// Addresses of the GC allocator's free-list state, captured once at
    /// `Codegen::new` (the allocator is a stable single-threaded
    /// thread-local). Baked into JIT code so small array literals can be
    /// allocated inline from the free list without a runtime call. See
    /// `Allocator::free_list_head_addr`.
    alloc_free_head_addr: *mut usize,
    /// VM-local MonoVec header, stable for the same lifetime as the allocator.
    symbol_chunks_addr: usize,
    /// The same allocator state as one base address plus field
    /// displacements, which is how the cell-acquisition code addresses it:
    /// the free-list head and count, the allocation total, and the
    /// bump-allocation state (`current_page` / `used_in_current`, so the
    /// inline path also covers a heap that is still growing — where the
    /// free list stays empty and every allocation would otherwise call
    /// out). One materialized address instead of five matters most on
    /// aarch64, where each 64-bit immediate is a `mov`/`movk` chain.
    alloc_fast: AllocFastState,

    compilation_unit: Vec<CompilationUnitInfo>,

    /// A call site's `AsmEvict` id => the return address of its call
    /// instruction, recorded by `set_deopt_with_return_addr` at emission.
    /// The id is how `AsmInst::ChainExit` — pushed after the call, when the
    /// address itself is no longer at hand — names the site it belongs to.
    asm_return_addr_table: HashMap<AsmEvict, CodePtr>,
    /// `BecamePolymorphic` recompiles performed per compilation unit: (iseq,
    /// self class) for a whole method, plus the loop head for a loop. A
    /// body whose polymorphism keeps changing would otherwise recompile
    /// forever — each fresh body carries a fresh deopt budget — so past
    /// `MAX_RECOMPILES_PER_METHOD` the current body is kept and its
    /// exhausted budget leaves it deopting plainly. Version guard failures
    /// are not counted (see `Codegen::recompile_budget_exhausted`).
    recompile_counts: HashMap<(ISeqId, ClassId, Option<BcIndex>), u32>,
    /// The method-JIT warm-up stub of each ISeq wrapper, keyed by the
    /// wrapper's entry address: what `Codegen::rearm_jit_stub` needs to put
    /// the stub back in front of a method whose compiled code a basic-op
    /// redefinition evicted, so the method warms up and compiles again.
    jit_stubs: HashMap<u64, JitStub>,
    /// Iseqs whose loops no longer hoist type guards onto their entries:
    /// a hoisted guard of theirs missed often enough to recompile
    /// (`RecompileReason::LoopHoistGuardFailed`, `jitgen/merge.rs`).
    loop_hoist_disabled: std::rc::Rc<std::collections::HashSet<ISeqId>>,
    /// The frameless compiles an earlier compilation abandoned
    /// (`jitgen/compile/frameless_call.rs`): a later compilation that
    /// reaches the same site with the same knowledge of the arguments
    /// does not try again.
    frameless_failed: jitgen::FramelessFailed,
    /// `doc/chain_deopt.md` §5 step 1 / §9.3. Keyed by the return-address
    /// slot of a suspended frame (§3.4), which is all the walk has to go on:
    /// return address of a chain-eligible call -> the entry of that site's
    /// compiled conversion stub (`gen_chain_replay_stub`), plus the site's
    /// depth in its compilation unit for a capture's conversion
    /// (`convert_for_capture`). The stub encodes everything the conversion
    /// does, so the walk carries no other per-site data and never clones a
    /// `ChainReplay`.
    chain_deopt_table: HashMap<CodePtr, ChainSite>,
    /// The shared chain-deopt post-call continuation stub
    /// (`gen_chain_cont_stub`): the single address every converted frame's
    /// return-address slot is pointed at. Emitted with the VM handlers, so
    /// `check_vm_address` covers it — which is what makes an
    /// already-converted frame skippable on a later walk.
    chain_cont_stub: DestLabel,
    ///
    /// Shared inline GC-cell allocation stub (`gen_alloc_cell_stub`),
    /// mirroring `Allocator::alloc`'s two fast paths: pop a recycled cell
    /// from the free list, else bump-allocate out of the current page.
    /// Every inline constructor (array/hash literals, literal deep copies,
    /// `Class#allocate`) calls this instead of carrying the ~20-instruction
    /// body per site; the site tests the result and writes the type header
    /// itself. Bound at the end of `Codegen::new`, *after* the allocator
    /// addresses are captured (the stub bakes them in).
    ///
    /// #### out
    /// - rax / x0: the fresh cell (header still the free link / garbage),
    ///   or 0 when the runtime must take over (`BUMP_INLINE_LIMIT`:
    ///   alloc-flag / new-page territory).
    ///
    /// #### destroy
    /// - x86-64: rdi, rcx; aarch64: x9, x11, x12 (the site preserves its
    ///   live x30 around the `bl`).
    ///
    alloc_cell: DestLabel,
    /// A 16-byte constant holding `NIL_VALUE` twice, so a method prologue
    /// can nil-fill its slots two at a time with `movups` (see
    /// `Codegen::init_func`). Laid down as four `const_i32`, not two
    /// `const_i64`: monoasm aligns every 8-byte constant to 16 bytes
    /// individually, so a pair of them would not be contiguous.
    #[cfg(target_arch = "x86_64")]
    nil_pair: DestLabel,
    pub(crate) specialized_info: Vec<SpecializedPatchEntry>,
    pub(crate) specialized_base: usize,
    /// The frameless callees of the unit being emitted, by frame id, parked
    /// here by `gen_machine_code` until the `InlineCall` that runs each one
    /// is lowered and emits its body in place (`gen_inline_call`). The
    /// second half is the unit's root, which the nested emission passes on.
    pub(in crate::codegen) inline_bodies: HashMap<
        jitgen::context::SpecializedId,
        (
            Box<jitgen::context::AsmInfo>,
            (ISeqId, ClassId, Option<BytecodePtr>),
        ),
    >,
    /// The `InlineCall`s whose bodies are being emitted, innermost last:
    /// where the body's `Ret` continues and where its side exits go.
    pub(in crate::codegen) inline_ctx: Vec<InlineCtx>,
    /// One entry per frame whose machine code is being emitted
    /// (`gen_machine_code`), innermost last: whether `self`'s heap ivar
    /// table is known to hold the class's ivars from that frame's entry on
    /// — its `Preparation` checked (and if need be grew) it, or a frame
    /// below with the same `self` did. A frameless callee whose `self` is
    /// its caller's (`AsmInfo::self_is_callers`) skips its own check when
    /// the caller's entry says so: a table never shrinks, and both frames
    /// size it from the same class's ivar count.
    pub(in crate::codegen) self_ivars_prepared: Vec<bool>,
    /// `prof`: the functions whose frames the code being emitted runs in,
    /// innermost last (the unit's own, then a framed specialized callee's).
    /// A frameless body is recorded against the last one
    /// (`prof::on_inline_body`).
    #[cfg(feature = "prof")]
    pub(in crate::codegen) prof_hosts: Vec<FuncId>,
    /// The const-version snapshot word of the unit currently being compiled:
    /// every `GuardConstVersion` / `GuardConstVersionSpecialized` lowered for
    /// the unit compares the global const counter against this one word
    /// (compilation is atomic at one const version). Set by `jit_compile`
    /// for the duration of the unit's machine-code generation; `None`
    /// outside a compilation.
    pub(in crate::codegen) unit_const_version: Option<DestLabel>,
    /// The recompile budget word shared by every whole-unit
    /// `RecompileDeopt` exit of the unit currently being compiled (see
    /// `unit_recompile_budget`). x86 reads it rip-relative; aarch64 bakes the
    /// address of a heap word, as its per-exit counters always did. `None`
    /// outside a compilation.
    #[cfg(target_arch = "x86_64")]
    pub(in crate::codegen) unit_recompile_counter: Option<DestLabel>,
    #[cfg(target_arch = "aarch64")]
    pub(in crate::codegen) unit_recompile_counter: Option<u64>,
    vm_code_position: (Option<CodePtr>, usize, Option<CodePtr>, usize),
    /// The invokers' code, inside the VM's: a frame whose return address
    /// is here was entered from Rust, not from a call instruction
    /// (`Self::convert_caller_for_capture`).
    invoker_code: (CodePtr, CodePtr),
    vm_entry: DestLabel,
    vm_fetch: DestLabel,
    #[cfg(target_arch = "x86_64")]
    jit_class_guard_fail: DestLabel,
    #[cfg(target_arch = "x86_64")]
    div_by_zero: DestLabel,
    ///
    /// Get class id.
    ///
    /// ### in
    /// - rdi: Value
    ///
    /// ### out
    /// - rax: ClassId
    ///
    get_class: DestLabel,

    pub(crate) method_invoker: MethodInvoker,
    /// The method invoker an operator's generic helper calls through —
    /// see `Executor::at_site`.
    pub(crate) method_invoker_at_site: MethodInvoker,
    pub(crate) block_invoker: BlockInvoker,
    /// The block invoker a helper yields through for its instruction —
    /// see `Executor::at_site`.
    pub(crate) block_invoker_at_site: BlockInvoker,
    pub(crate) block_invoker_with_self: BlockInvoker,
    /// The with-self block invoker for a trap command evaluated at a
    /// poll — see `Executor::at_poll_site`.
    pub(crate) block_invoker_with_self_at_site: BlockInvoker,
    pub(crate) binding_invoker: BindingInvoker,
    ///
    /// Fiber invoker.
    ///
    /// ### in
    /// - `rdi`: &mut Executor
    /// - `rsi`: &mut Globals
    /// - `rdx`: &ProcInner
    /// - `rcx`: (dummy)
    /// - `r8`:  *args: *const Value
    /// - `r9`:  len: usize
    /// - `[rsp + 8]`: *mut Executor of child Fiber.
    ///
    pub(crate) fiber_invoker: FiberInvoker,
    pub(crate) fiber_invoker_with_self: FiberInvoker,
    /// `Fiber#transfer` activation of a created fiber: no `parent_fiber`
    /// (prev) link is established.
    pub(crate) fiber_invoker_transfer: FiberInvoker,
    pub(crate) resume_fiber: extern "C" fn(*mut Executor, &mut Executor, Value) -> Option<Value>,
    /// `Fiber#transfer` switch to a suspended fiber: like `resume_fiber`
    /// without the `parent_fiber` write.
    pub(crate) transfer_fiber: extern "C" fn(*mut Executor, &mut Executor, Value) -> Option<Value>,
    pub(crate) yield_fiber: extern "C" fn(*mut Executor, Value) -> Option<Value>,
    pub(crate) startup_flag: bool,
    /// emit-asm: the AsmIr listing (`record_asmir`) of each unit being
    /// emitted, innermost last. A unit is a `gen_machine_code` outside any
    /// frameless body; the bodies inlined into it are listed in its log.
    #[cfg(feature = "emit-asm")]
    pub(in crate::codegen) asmir_dump: Vec<Vec<AsmIrDumpEntry>>,
    /// The compiles abandoned because the compiler panicked
    /// (`compiler::contain_compile_panic`). The test harness reads it
    /// around each run: on x86-64 such a panic is always a bug, and the
    /// code it leaves interpreted still answers correctly.
    pub(crate) contained_panics: usize,
    /// The constant-version guard misses that reached the runtime
    /// (`compiler::salvage_const`): one per execution of a guard whose
    /// unit's version word is behind. A unit that heals misses once per
    /// version move, one that does not misses on every execution (#2656),
    /// and the answers are the same either way, so tests read this.
    pub(crate) const_guard_misses: usize,
    /// The compilations a failed class-version guard asked for
    /// (`RecompileReason::ClassVersionGuardFailed`), which is what is left
    /// when the salvage says no. A unit whose record the salvage can never
    /// confirm is compiled again at every move of a name it resolved, with
    /// the same answers (#3374), so tests read this.
    pub(crate) class_version_recompiles: usize,
    /// The frameless compiles that were abandoned without compiling the
    /// body, because the same compilation had abandoned the same one in
    /// another of its walks (`jitgen::context::UnitFailed`). The code is
    /// the same either way, so tests read this.
    pub(crate) frameless_replays: usize,
    /// The frameless callees an analysis walk did not compile, because the
    /// same compilation had compiled the same one under the same key and
    /// kept what it left (`jitgen::compile::frameless_summary`). The code
    /// is the same either way, so tests read this.
    pub(crate) frameless_summary_replays: usize,
    /// Calls lowered in the unit being compiled that wait for their iseq
    /// callee's body for a proven receiver class: `(callee, class, x86: the
    /// address of the `call` through the wrapper / aarch64: the guard-free
    /// slot the call reads)`. `Codegen::compile` hands them to the store
    /// once the unit is installed, and `compile_patch` points them at the
    /// body when it is compiled.
    pub(crate) late_direct_calls: Vec<(ISeqId, ClassId, u64)>,
    /// aarch64 branch relaxation: set while emitting a frame so large that
    /// an Imm19 (`b.cond`/`cbz`, ±1 MiB) or Adr (±1 MiB) reference between
    /// basic blocks might not reach. BB-edge branches then emit their long
    /// form (inverted short branch over an unconditional `b`, ±128 MiB) and
    /// `OptCase` inlines its jump table next to the `adr`. Normal frames
    /// never pay anything. Saved/restored around `gen_machine_code`'s
    /// recursion into inlined callees (the flag is per frame).
    #[cfg(target_arch = "aarch64")]
    pub(in crate::codegen) far_branch_mode: bool,
    /// aarch64 far frames: inline `OptCase` jump tables to patch at the end
    /// of the current frame — `(table start, dests)`. In `far_branch_mode`
    /// the const-area table may be past `adr`'s ±1 MiB, so the table is
    /// laid inline (nop-reserved) and its entries written once the dest
    /// labels — same-frame BB labels, all bound by then — resolve. Emptied
    /// by `a64_patch_jump_tables` before the frame ends.
    #[cfg(target_arch = "aarch64")]
    pub(in crate::codegen) pending_jump_tables: Vec<(DestLabel, Box<[DestLabel]>)>,
    /// aarch64: the cold ways out of inline bodies not laid down yet —
    /// `(redo, the caller's live fprs, the caller's deopt)`, see
    /// `inline_redo_trampoline`. The next side-exit island emits them
    /// (`a64_drain_side_exits`), so that no `b` around them sits on the
    /// path out of the body.
    #[cfg(target_arch = "aarch64")]
    pub(in crate::codegen) pending_redo_trampolines: Vec<(DestLabel, jitgen::UsingFpr, DestLabel)>,
    /// aarch64: slow paths taken off the hot path (`a64_cold_stub`) — the
    /// safepoint poll's GC call, the class- and const-version guards'
    /// recompile calls — not laid down yet. The next side-exit island
    /// emits them (`a64_drain_side_exits`), so the hot path is one
    /// conditional branch to cold code, as x86's cold page gives it.
    #[cfg(target_arch = "aarch64")]
    pub(in crate::codegen) pending_cold_stubs: Vec<A64ColdStub>,
    /// aarch64: one entry per `InlineCall` being lowered, outermost
    /// first: what the islands of the body have to bind for the frames
    /// around it. See [`A64OuterSideExits`].
    #[cfg(target_arch = "aarch64")]
    pub(in crate::codegen) outer_side_exits: Vec<A64OuterSideExits>,
    /// Set by [`Self::set_bop_redefine`], consumed by the next
    /// [`Self::check_bop_redefine`]. On-stack eviction has to happen for the
    /// definition that *made* a basic op stale, not for every definition that
    /// follows it: the old level-trigger read a sticky flag, so once any
    /// program redefined one operator, every later `def` walked the whole
    /// control-frame chain patching return addresses that were already
    /// patched.
    bop_eviction_pending: bool,
    /// Trace mode's handlers, `(the pre-instruction stub, Init)`: see
    /// [`Self::set_trace_level`].
    trace_handlers: Option<(CodePtr, CodePtr)>,
    /// What notes where the interpreter is while allocations are recorded,
    /// made the first time that is wanted.
    alloc_step: Option<AllocStep>,
    /// The stub every native method is entered through while `:c_call` /
    /// `:c_return` are traced (`Globals::set_native_trace`), made the
    /// first time it is needed.
    native_trace_stub: Option<CodePtr>,
    /// The entry of every method whose body is not compiled yet
    /// ([`Self::lazy_entry`]), made the first time it is needed.
    lazy_entry: Option<(DestLabel, CodePtr)>,
    /// The lazy callees the JIT front end met in the compile it has just
    /// abandoned for them (`JitContext::ready`): `Codegen::compile`
    /// compiles them and starts again.
    pub(crate) lazy_callees: Vec<FuncId>,
    /// How many times a compilation started again for them.
    pub(crate) lazy_restarts: usize,
    /// While C calls are traced, `bop_flags` has every bit set: this is
    /// the word it goes back to, with what was redefined meanwhile.
    traced_bop_flags: Option<u64>,
    #[cfg(any(feature = "jit-log", feature = "jit-debug"))]
    pub(crate) jit_compile_time: std::time::Duration,
}

impl std::ops::Deref for Codegen {
    type Target = JitModule;
    fn deref(&self) -> &Self::Target {
        &self.jit
    }
}

impl std::ops::DerefMut for Codegen {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.jit
    }
}

/// Entry points (`CodePtr`s) of every VM bytecode-opcode handler, produced
/// by the per-arch [`Codegen::gen_vm_handlers`] and consumed by the
/// arch-neutral [`Codegen::construct_vm`], which lays them out into the
/// `dispatch` table. Keeping the opcode-number → handler mapping in a single
/// place means the two architecture backends (x86-64 / aarch64) can only emit
/// the handlers; they cannot drift on *which* opcode each one serves.
///
/// Field names mirror the bytecode opcodes (see `bytecodegen::inst`); each is
/// generated by both backends with identical semantics. The two handlers that
/// genuinely differ are `yield_`/`yield2` (x86 specializes the simple vs.
/// general yield path; aarch64 uses one handler for both) — modelled as two
/// fields so the shared mapping is arch-agnostic.
pub(crate) struct VmHandlers {
    pub singleton_method_def: CodePtr,
    pub method_def: CodePtr,
    pub br_inst: CodePtr,
    pub condbr: CodePtr,
    pub condnotbr: CodePtr,
    pub immediate: CodePtr,
    pub literal: CodePtr,
    pub string_freeze: CodePtr,
    pub load_const: CodePtr,
    pub store_const: CodePtr,
    pub loop_start: CodePtr,
    pub loop_end: CodePtr,
    pub cover: CodePtr,
    pub load_ivar: CodePtr,
    pub store_ivar: CodePtr,
    pub check_const: CodePtr,
    pub check_kw_rest: CodePtr,
    pub check_local: CodePtr,
    pub block_arg_proxy: CodePtr,
    pub singleton_class_def: CodePtr,
    pub block_arg: CodePtr,
    pub block_param_truth: CodePtr,
    pub block_param_yields: CodePtr,
    pub block_param_recv: CodePtr,
    pub block_param_recheck: CodePtr,
    pub check_cvar: CodePtr,
    pub load_gvar: CodePtr,
    pub store_gvar: CodePtr,
    pub load_cvar: CodePtr,
    pub alias_gvar: CodePtr,
    pub store_cvar: CodePtr,
    pub send_simple: CodePtr,
    pub send: CodePtr,
    pub yield_: CodePtr,
    pub yield2: CodePtr,
    pub optcase: CodePtr,
    pub nilbr: CodePtr,
    pub lambda: CodePtr,
    pub array: CodePtr,
    pub array_teq: CodePtr,
    pub array_concat: CodePtr,
    pub hash_insert: CodePtr,
    pub array_any: CodePtr,
    pub rescue_array_teq: CodePtr,
    pub defined_yield: CodePtr,
    pub defined_const: CodePtr,
    pub defined_method: CodePtr,
    pub defined_gvar: CodePtr,
    pub defined_ivar: CodePtr,
    pub defined_super: CodePtr,
    pub class_def: CodePtr,
    pub module_def: CodePtr,
    pub ret: CodePtr,
    pub method_ret: CodePtr,
    pub block_break: CodePtr,
    pub raise_err: CodePtr,
    pub retry: CodePtr,
    pub ensure_end: CodePtr,
    pub concat_regexp: CodePtr,
    pub redo: CodePtr,
    pub defined_cvar: CodePtr,
    pub check_exit: CodePtr,
    pub pos: CodePtr,
    pub neg: CodePtr,
    pub bitnot: CodePtr,
    pub not: CodePtr,
    pub index: CodePtr,
    pub index_assign: CodePtr,
    pub eq: CodePtr,
    pub ne: CodePtr,
    pub lt: CodePtr,
    pub le: CodePtr,
    pub gt: CodePtr,
    pub ge: CodePtr,
    pub teq: CodePtr,
    /// TEq with case/when's funcall semantics (`OptTEq` only — the
    /// optimizable TEq that case/when emits).
    pub teq_case: CodePtr,
    /// TEq for rescue-clause matching (`RescueTEq`): validates that
    /// the clause is a Class/Module, then dispatches like `teq_case`.
    pub teq_rescue: CodePtr,
    /// TEq of a `case` whose `when` values are all literals
    /// (`TEqDispatch`): CRuby's `opt_case_dispatch` compare.
    pub teq_dispatch: CodePtr,
    pub load_dvar: CodePtr,
    pub store_dvar: CodePtr,
    pub add: CodePtr,
    pub sub: CodePtr,
    pub mul: CodePtr,
    pub div: CodePtr,
    pub bitor: CodePtr,
    pub bitand: CodePtr,
    pub bitxor: CodePtr,
    pub rem: CodePtr,
    pub pow: CodePtr,
    pub shl: CodePtr,
    pub shr: CodePtr,
    pub init: CodePtr,
    pub expand_array: CodePtr,
    pub undef_method: CodePtr,
    pub alias_method: CodePtr,
    pub hash: CodePtr,
    pub to_a: CodePtr,
    pub mov: CodePtr,
    pub range_incl: CodePtr,
    pub range_excl: CodePtr,
    pub concat: CodePtr,
    pub block_code: CodePtr,
}

impl Codegen {
    /// The VM's code, main and cold page (`prof`'s PC classification).
    #[cfg(feature = "prof")]
    pub(crate) fn prof_vm_regions(&self) -> [(usize, usize); 2] {
        let (p0, l0, p1, l1) = self.vm_code_position;
        [
            (p0.map_or(0, |p| p.as_ptr() as usize), l0),
            (p1.map_or(0, |p| p.as_ptr() as usize), l1),
        ]
    }

    /// Whether *pc* lies in the JIT's code pages (`prof`).
    #[cfg(feature = "prof")]
    pub(crate) fn prof_in_jit_memory(&self, pc: usize) -> bool {
        self.jit.include(pc as *mut u8)
    }

    /// The address of this interpreter's poll word (see poll_flag.rs).
    pub(crate) fn poll_flag_addr(&self) -> *mut u32 {
        self.jit.get_label_address(&self.poll_flag).as_ptr() as *mut u32
    }
}

impl Drop for Codegen {
    fn drop(&mut self) {
        // The poll word lives in this Codegen's JIT memory and is written
        // by the preempt timer (another OS thread) and the signal handler
        // (async context): detach it everywhere before the memory is
        // freed. See preempt.rs and poll_flag.rs.
        let label = self.poll_flag.clone();
        let addr = self.jit.get_label_address(&label).as_ptr() as *mut u32;
        crate::poll_flag::unregister(addr);
        crate::preempt::codegen_dropped();
    }
}

impl Codegen {
    ///
    /// Build the bytecode interpreter (the `dispatch` table).
    ///
    /// Arch-neutral: the per-arch [`Codegen::gen_vm_handlers`] emits the actual
    /// machine code for the VM entry and every opcode handler (and sets the
    /// entry labels `vm_entry` / `vm_fetch`, plus the arch-specific raise / GC /
    /// div-by-zero stubs); this routine only wires the resulting `CodePtr`s into
    /// their opcode slots — the single source of truth for the opcode → handler
    /// mapping shared by both backends.
    ///
    pub(in crate::codegen) fn construct_vm(&mut self) {
        let h = self.gen_vm_handlers();
        // Emitted here, inside the VM code span `vm_code_position` records, so
        // `check_vm_address` returns true for the stub — a converted frame's
        // rewritten return address then reads as "already interpreted" and a
        // later walk skips it instead of replaying a stale write-back over
        // slots the interpreter may have updated since.
        self.gen_chain_cont_stub();
        self.dispatch[Opcode::SingletonMethodDef.index()] = h.singleton_method_def;
        self.dispatch[Opcode::MethodDef.index()] = h.method_def;
        self.dispatch[Opcode::Br.index()] = h.br_inst;
        self.dispatch[Opcode::CondBr.index()] = h.condbr;
        self.dispatch[Opcode::CondNotBr.index()] = h.condnotbr;
        self.dispatch[Opcode::FrozenLiteral.index()] = h.immediate;
        self.dispatch[Opcode::Literal.index()] = h.literal;
        self.dispatch[Opcode::StringFreeze.index()] = h.string_freeze;
        self.dispatch[Opcode::LoadConst.index()] = h.load_const;
        self.dispatch[Opcode::StoreConst.index()] = h.store_const;
        self.dispatch[Opcode::OptCondBr.index()] = h.condbr;
        self.dispatch[Opcode::OptCondNotBr.index()] = h.condnotbr;
        self.dispatch[Opcode::LoopStart.index()] = h.loop_start;
        self.dispatch[Opcode::LoopEnd.index()] = h.loop_end;
        self.dispatch[Opcode::Cover.index()] = h.cover;
        self.dispatch[Opcode::LoadIvar.index()] = h.load_ivar;
        self.dispatch[Opcode::StoreIvar.index()] = h.store_ivar;
        self.dispatch[Opcode::CheckConst.index()] = h.check_const;
        self.dispatch[Opcode::CheckKwRest.index()] = h.check_kw_rest;
        self.dispatch[Opcode::CheckLocal.index()] = h.check_local;
        self.dispatch[Opcode::BlockArgProxy.index()] = h.block_arg_proxy;
        self.dispatch[Opcode::SingletonClassDef.index()] = h.singleton_class_def;
        self.dispatch[Opcode::BlockArg.index()] = h.block_arg;
        self.dispatch[Opcode::BlockParamTruth.index()] = h.block_param_truth;
        self.dispatch[Opcode::BlockParamYields.index()] = h.block_param_yields;
        self.dispatch[Opcode::BlockParamRecv.index()] = h.block_param_recv;
        self.dispatch[Opcode::BlockParamRecheck.index()] = h.block_param_recheck;
        self.dispatch[Opcode::CheckCvar.index()] = h.check_cvar;
        self.dispatch[Opcode::LoadGvar.index()] = h.load_gvar;
        self.dispatch[Opcode::StoreGvar.index()] = h.store_gvar;
        self.dispatch[Opcode::LoadCvar.index()] = h.load_cvar;
        self.dispatch[Opcode::AliasGvar.index()] = h.alias_gvar;
        self.dispatch[Opcode::StoreCvar.index()] = h.store_cvar;
        self.dispatch[Opcode::SendSimple.index()] = h.send_simple;
        self.dispatch[Opcode::Send.index()] = h.send;
        self.dispatch[Opcode::SuperSimple.index()] = h.send_simple;
        self.dispatch[Opcode::Super.index()] = h.send;
        self.dispatch[Opcode::YieldSimple.index()] = h.yield_;
        self.dispatch[Opcode::Yield.index()] = h.yield2;
        self.dispatch[Opcode::OptCase.index()] = h.optcase;
        self.dispatch[Opcode::NilBr.index()] = h.nilbr;
        self.dispatch[Opcode::Lambda.index()] = h.lambda;
        self.dispatch[Opcode::Array.index()] = h.array;
        self.dispatch[Opcode::ArrayTEq.index()] = h.array_teq;
        self.dispatch[Opcode::ArrayConcat.index()] = h.array_concat;
        self.dispatch[Opcode::HashInsert.index()] = h.hash_insert;
        self.dispatch[Opcode::ArrayAny.index()] = h.array_any;
        self.dispatch[Opcode::RescueArrayTEq.index()] = h.rescue_array_teq;

        self.dispatch[Opcode::DefinedYield.index()] = h.defined_yield;
        self.dispatch[Opcode::DefinedConst.index()] = h.defined_const;
        self.dispatch[Opcode::DefinedMethod.index()] = h.defined_method;
        self.dispatch[Opcode::DefinedGvar.index()] = h.defined_gvar;
        self.dispatch[Opcode::DefinedIvar.index()] = h.defined_ivar;
        self.dispatch[Opcode::DefinedSuper.index()] = h.defined_super;
        self.dispatch[Opcode::ClassDef.index()] = h.class_def;
        self.dispatch[Opcode::ModuleDef.index()] = h.module_def;
        self.dispatch[Opcode::Ret.index()] = h.ret;
        self.dispatch[Opcode::MethodRet.index()] = h.method_ret;
        self.dispatch[Opcode::BlockBreak.index()] = h.block_break;
        self.dispatch[Opcode::Raise.index()] = h.raise_err;
        self.dispatch[Opcode::Retry.index()] = h.retry;
        self.dispatch[Opcode::EnsureEnd.index()] = h.ensure_end;
        self.dispatch[Opcode::ConcatRegexp.index()] = h.concat_regexp;
        self.dispatch[Opcode::Redo.index()] = h.redo;
        self.dispatch[Opcode::DefinedCvar.index()] = h.defined_cvar;
        self.dispatch[Opcode::CheckExit.index()] = h.check_exit;

        self.dispatch[Opcode::Pos.index()] = h.pos;
        self.dispatch[Opcode::Neg.index()] = h.neg;
        self.dispatch[Opcode::BitNot.index()] = h.bitnot;
        self.dispatch[Opcode::Not.index()] = h.not;

        self.dispatch[Opcode::Index.index()] = h.index;
        self.dispatch[Opcode::IndexAssign.index()] = h.index_assign;

        self.dispatch[Opcode::Eq.index()] = h.eq;
        self.dispatch[Opcode::Ne.index()] = h.ne;
        self.dispatch[Opcode::Lt.index()] = h.lt;
        self.dispatch[Opcode::Le.index()] = h.le;
        self.dispatch[Opcode::Gt.index()] = h.gt;
        self.dispatch[Opcode::Ge.index()] = h.ge;
        self.dispatch[Opcode::TEq.index()] = h.teq;

        self.dispatch[Opcode::LoadDynVar.index()] = h.load_dvar;
        self.dispatch[Opcode::StoreDynVar.index()] = h.store_dvar;

        self.dispatch[Opcode::OptEq.index()] = h.eq;
        self.dispatch[Opcode::OptNe.index()] = h.ne;
        self.dispatch[Opcode::OptLt.index()] = h.lt;
        self.dispatch[Opcode::OptLe.index()] = h.le;
        self.dispatch[Opcode::OptGt.index()] = h.gt;
        self.dispatch[Opcode::OptGe.index()] = h.ge;
        // The optimizable TEq opcode is only emitted for case/when and
        // rescue matching, whose `===` uses funcall semantics.
        self.dispatch[Opcode::OptTEq.index()] = h.teq_case;
        self.dispatch[Opcode::RescueTEq.index()] = h.teq_rescue;
        self.dispatch[Opcode::TEqDispatch.index()] = h.teq_dispatch;

        self.dispatch[Opcode::Add.index()] = h.add;
        self.dispatch[Opcode::Sub.index()] = h.sub;
        self.dispatch[Opcode::Mul.index()] = h.mul;
        self.dispatch[Opcode::Div.index()] = h.div;
        self.dispatch[Opcode::BitOr.index()] = h.bitor;
        self.dispatch[Opcode::BitAnd.index()] = h.bitand;
        self.dispatch[Opcode::BitXor.index()] = h.bitxor;
        self.dispatch[Opcode::Rem.index()] = h.rem;
        self.dispatch[Opcode::Pow.index()] = h.pow;
        self.dispatch[Opcode::Shl.index()] = h.shl;
        self.dispatch[Opcode::Shr.index()] = h.shr;

        self.dispatch[Opcode::InitMethod.index()] = h.init;
        self.dispatch[Opcode::ExpandArray.index()] = h.expand_array;
        self.dispatch[Opcode::UndefMethod.index()] = h.undef_method;
        self.dispatch[Opcode::AliasMethod.index()] = h.alias_method;
        self.dispatch[Opcode::Hash.index()] = h.hash;
        self.dispatch[Opcode::ToA.index()] = h.to_a;
        self.dispatch[Opcode::Mov.index()] = h.mov;
        self.dispatch[Opcode::RangeIncl.index()] = h.range_incl;
        self.dispatch[Opcode::RangeExcl.index()] = h.range_excl;
        self.dispatch[Opcode::ConcatStr.index()] = h.concat;
        self.dispatch[Opcode::BlockCode.index()] = h.block_code;

        // Trace mode (doc/tracepoint.md §5): the tables it switches
        // between and its two handlers.
        let handlers = *self.dispatch;
        *self.vm_dispatch = handlers;
        *self.trace_base = handlers;
        self.trace_base[14] = self.gen_trace_loop_start();
        let step = self.gen_trace_step();
        let init = self.gen_trace_init();
        self.trace_handlers = Some((step, init));
    }

    ///
    /// Switch the interpreter between its ordinary handlers (*level* 0)
    /// and trace mode's (`Store::trace_level`).
    ///
    /// Every handler ends in a jump through `dispatch`, read afresh each
    /// time, so rewriting the entries redirects the interpreter of every
    /// thread at its next instruction. In trace mode `Init` raises
    /// `:call` / `:b_call` once the frame is set up; the stub in front of
    /// `Ret` (level 1) or of every instruction (level 2) calls
    /// `tracepoint::trace_step` and goes on to the real handler.
    ///
    /// With `TRACE_ALLOC` in *level*, every instruction first goes through
    /// the stub that notes the place of the running frame
    /// (`gen_alloc_step`), and from there to the handler the rest of
    /// *level* asks for.
    ///
    pub(crate) fn set_trace_level(&mut self, level: u8) {
        const INIT: usize = Opcode::InitMethod.index();
        const RET: usize = Opcode::Ret.index();
        let (step, init) = self.trace_handlers.expect("the VM is constructed");
        let mut handlers = match level {
            0 => *self.vm_dispatch,
            _ => *self.trace_base,
        };
        match level & !TRACE_ALLOC {
            0 => {}
            1 => {
                handlers[INIT] = init;
                handlers[RET] = step;
            }
            _ => {
                handlers = [step; 256];
                handlers[INIT] = init;
            }
        }
        if level & TRACE_ALLOC != 0 {
            let alloc_step = self.alloc_step();
            *alloc_step.next = handlers;
            handlers = [alloc_step.stub; 256];
        }
        *self.dispatch = handlers;
    }

    fn alloc_step(&mut self) -> &mut AllocStep {
        if self.alloc_step.is_none() {
            let places = crate::alloc_trace::new_places();
            let next = self.trace_base.clone();
            let stub = self.gen_alloc_step(places.as_ptr() as u64, next.as_ptr() as u64);
            self.jit.finalize();
            self.alloc_step = Some(AllocStep { stub, places, next });
        }
        self.alloc_step.as_mut().unwrap()
    }

    /// The places the interpreter notes under `TRACE_ALLOC`, none noted
    /// yet. They stay where they are for good.
    pub(crate) fn fresh_alloc_places(&mut self) -> std::ptr::NonNull<crate::alloc_trace::Places> {
        let places = &mut *self.alloc_step().places;
        places.fill(Default::default());
        std::ptr::NonNull::from(places)
    }

    ///
    ///
    /// The entry of a method that was defined from its parameters alone
    /// (`LazyBody`): one stub for all of them, since the frame it is
    /// entered with names the method.
    ///
    /// A caller has laid the frame out from the header's `FuncData` —
    /// arguments bound, pc register empty — and jumped here. The stub has
    /// the body compiled (`runtime::lazy_compile_entry`), takes the pc
    /// and the entry the compile gave the method, and goes on there as if
    /// the caller had. Every later caller reads those from the `FuncData`
    /// itself and never comes here. `doc/lazy_compile.md`.
    ///
    pub(crate) fn lazy_entry(&mut self) -> (DestLabel, CodePtr) {
        if let Some(entry) = &self.lazy_entry {
            return entry.clone();
        }
        let label = self.gen_lazy_entry();
        self.jit.finalize();
        let codeptr = self.jit.get_label_address(&label);
        self.lazy_entry = Some((label.clone(), codeptr));
        (label, codeptr)
    }

    /// The traced stub of `:c_call` / `:c_return` (`gen_native_trace_stub`).
    ///
    pub(crate) fn native_trace_stub(&mut self) -> CodePtr {
        if let Some(stub) = self.native_trace_stub {
            return stub;
        }
        let stub = self.gen_native_trace_stub();
        self.jit.finalize();
        self.native_trace_stub = Some(stub);
        stub
    }

    ///
    /// While C calls are traced (*traced*), every VM handler with an
    /// inline basic operation takes its generic path, which calls the
    /// method (`VmBop`); afterwards each is back to what was redefined.
    ///
    pub(crate) fn set_bop_flags_traced(&mut self, traced: bool) {
        let addr = self.jit.get_label_address(&self.bop_flags).as_ptr() as *mut u64;
        // SAFETY: the basic-op flag word, a JIT data slot alive for the
        // process and written only under the GVL.
        // Called only when the state changes (`Globals::set_native_trace`).
        unsafe {
            if traced {
                debug_assert!(self.traced_bop_flags.is_none());
                self.traced_bop_flags = Some(addr.read());
                *addr = !0;
            } else {
                *addr = self.traced_bop_flags.take().unwrap();
            }
        }
    }

    ///
    /// Entering trace mode, after `Store::evict_all_jit_code`: no compiled
    /// frame may go on running compiled code. The callers on every
    /// thread's stack are converted now; a frame inside a helper that
    /// pushed no frame leaves through its `CheckBOP`, and one stopped at a
    /// safepoint poll through the poll (`ISeqJitState::bop_evictions`) — the
    /// same three ways a redefined basic op takes.
    ///
    pub(crate) fn evict_compiled_frames(&mut self, cfp: Cfp) {
        let addr = self
            .jit
            .get_label_address(&self.bop_redefined_flags)
            .as_ptr() as *mut u32;
        // SAFETY: the basic-op version word, a JIT data slot alive for the
        // process and written only under the GVL.
        unsafe { *addr = addr.read().wrapping_add(1) }
        self.chain_deopt_all(cfp);
    }

    /// Convert the suspended compiled frames below *cfp* and those of every
    /// other thread to interpreter frames.
    pub(crate) fn chain_deopt_all(&mut self, cfp: Cfp) {
        self.chain_deopt_into(cfp, None);
        for exec in crate::scheduler::suspended_executors() {
            // SAFETY: `suspended_executors` returns live, quiescent
            // contexts; nothing runs on them until this thread
            // lets go.
            if let Some(cfp) = unsafe { exec.as_ref() }.try_cfp() {
                self.chain_deopt_into(cfp, None);
            }
        }
    }

    pub fn new() -> Self {
        #[cfg(target_arch = "x86_64")]
        require_avx();
        let mut jit = JitModule::new();
        let pair = jit.get_address_pair();

        let class_version_addr = jit.get_label_address(&jit.class_version).as_ptr() as *mut u32;
        let jit_class_version_addr =
            jit.get_label_address(&jit.jit_class_version).as_ptr() as *mut u32;
        let const_version_addr = jit.get_label_address(&jit.const_version).as_ptr() as *mut u64;
        let jit_const_version_addr =
            jit.get_label_address(&jit.jit_const_version).as_ptr() as *mut u64;
        let entry_panic = jit.entry_panic.clone();
        let get_class = jit.get_class();
        let invokers_start = jit.get_current_address();
        let method_invoker = jit.method_invoker(false);
        let method_invoker_at_site = jit.method_invoker(true);
        let block_invoker = jit.block_invoker(false);
        let block_invoker_at_site = jit.block_invoker(true);
        let block_invoker_with_self = jit.block_invoker_with_self(false);
        let block_invoker_with_self_at_site = jit.block_invoker_with_self(true);
        let binding_invoker = jit.binding_invoker();
        let fiber_invoker = jit.fiber_invoker();
        let fiber_invoker_with_self = jit.fiber_invoker_with_self();
        let fiber_invoker_transfer = jit.fiber_invoker_transfer();
        let invoker_code = (invokers_start, jit.get_current_address());
        let resume_fiber = jit.resume_fiber();
        let transfer_fiber = jit.transfer_fiber();
        let yield_fiber = jit.yield_fiber();

        #[cfg(target_arch = "x86_64")]
        let nil_pair = {
            let label = jit.const_align8();
            for _ in 0..2 {
                jit.const_i32(NIL_VALUE as i32);
                jit.const_i32((NIL_VALUE >> 32) as i32);
            }
            label
        };

        let mut codegen = Self {
            jit,
            class_version_addr,
            jit_class_version_addr,
            const_version_addr,
            jit_const_version_addr,
            const_name_words: HashMap::default(),
            alloc_free_head_addr: std::ptr::null_mut(),
            symbol_chunks_addr: 0,
            alloc_fast: AllocFastState::default(),
            compilation_unit: Vec::new(),
            asm_return_addr_table: HashMap::default(),
            recompile_counts: HashMap::default(),
            jit_stubs: HashMap::default(),
            loop_hoist_disabled: Default::default(),
            frameless_failed: Default::default(),
            chain_deopt_table: HashMap::default(),
            chain_cont_stub: entry_panic.clone(),
            alloc_cell: entry_panic.clone(),
            #[cfg(target_arch = "x86_64")]
            nil_pair,
            specialized_info: Vec::new(),
            specialized_base: 0,
            inline_bodies: HashMap::default(),
            inline_ctx: Vec::new(),
            self_ivars_prepared: Vec::new(),
            #[cfg(feature = "prof")]
            prof_hosts: Vec::new(),
            unit_const_version: None,
            unit_recompile_counter: None,
            vm_entry: entry_panic.clone(),
            vm_code_position: (None, 0, None, 0),
            invoker_code,
            vm_fetch: entry_panic.clone(),
            #[cfg(target_arch = "x86_64")]
            jit_class_guard_fail: entry_panic.clone(),
            #[cfg(target_arch = "x86_64")]
            div_by_zero: entry_panic.clone(),
            get_class,
            method_invoker,
            method_invoker_at_site,
            block_invoker,
            block_invoker_at_site,
            block_invoker_with_self,
            block_invoker_with_self_at_site,
            binding_invoker,
            fiber_invoker,
            fiber_invoker_with_self,
            fiber_invoker_transfer,
            resume_fiber,
            transfer_fiber,
            yield_fiber,
            startup_flag: false,
            #[cfg(feature = "emit-asm")]
            asmir_dump: Vec::new(),
            contained_panics: 0,
            const_guard_misses: 0,
            class_version_recompiles: 0,
            frameless_replays: 0,
            frameless_summary_replays: 0,
            late_direct_calls: Vec::new(),
            #[cfg(target_arch = "aarch64")]
            far_branch_mode: false,
            #[cfg(target_arch = "aarch64")]
            pending_jump_tables: Vec::new(),
            #[cfg(target_arch = "aarch64")]
            pending_redo_trampolines: Vec::new(),
            #[cfg(target_arch = "aarch64")]
            pending_cold_stubs: Vec::new(),
            #[cfg(target_arch = "aarch64")]
            outer_side_exits: Vec::new(),
            bop_eviction_pending: false,
            trace_handlers: None,
            alloc_step: None,
            native_trace_stub: None,
            lazy_entry: None,
            lazy_callees: vec![],
            lazy_restarts: 0,
            traced_bop_flags: None,
            #[cfg(any(feature = "jit-log", feature = "jit-debug"))]
            jit_compile_time: std::time::Duration::default(),
        };
        codegen.construct_vm();
        codegen.jit.finalize();

        // Only the default-install set (POSIX_SIGNALS, i.e. SIGINT) is
        // armed now. The rest stay at their OS default until a user
        // `Signal.trap` wires the pre-generated stub in. See A3.
        for &signo in signal_table::POSIX_SIGNALS {
            // The hang watchdog (MONORUBY_HANG_WATCHDOG_SEC) drives its
            // abort via a setitimer(2)-generated SIGALRM; when it is armed
            // it owns that signal — don't displace its handler with the
            // conversion stub. (If the watchdog arms after this point, its
            // own sigaction overwrites the stub, so it wins either way.)
            if signo == libc::SIGALRM && crate::watchdog::armed() {
                continue;
            }
            // What the process was started with as ignored (`nohup`, a
            // shell's `trap '' INT`) stays ignored until the program
            // traps it, as in CRuby.
            if signal_table::ignored_at_start(signo) {
                continue;
            }
            if !codegen.install_signal_handler(signo) {
                panic!("Failed to set signal handler for signo {signo}");
            }
        }

        // A signal mask inherited through exec(2) — a parent that ran us
        // with, say, SIGHUP blocked — would leave a trapped signal
        // pending forever: the interpreter thread is the one the kernel
        // has to deliver to, every Ruby thread it spawns blocks the
        // asynchronous signals (`scheduler::native`), and a mask
        // survives exec. CRuby starts from an empty mask
        // (`rb_enable_interrupt`); so do we.
        // SAFETY: plain sigset construction and a mask change on the
        // calling thread only.
        unsafe {
            let mut set: libc::sigset_t = std::mem::zeroed();
            libc::sigemptyset(&mut set);
            libc::pthread_sigmask(libc::SIG_SETMASK, &set, std::ptr::null_mut());
        }

        // This thread converts the signals. One that arrives just before
        // a blocking syscall of its interrupts nothing; the re-kick
        // interrupts the syscall afterwards (`scheduler::kicker`, #2840).
        crate::scheduler::kicker::register_main();

        // A write(2) to a closed pipe surfaces as `Errno::EPIPE` instead
        // of killing the process, and a system call the kernel refuses
        // with SIGSYS as its error. The recorded disposition (globals.rs)
        // is `Ignore { from_nil: true }`, which is what
        // `Signal.trap("PIPE", ...)` reports as nil. A SIGSYS the process
        // was started with as ignored stays so, as the converted ones
        // above (of SIGPIPE that is not to be known).
        assert!(
            Self::install_noop(libc::SIGPIPE),
            "sigaction(SIGPIPE) failed"
        );
        if !signal_table::ignored_at_start(libc::SIGSYS) {
            assert!(Self::install_noop(libc::SIGSYS), "sigaction(SIGSYS) failed");
        }
        signal_table::reset_sigabrt_at_start();

        #[cfg(feature = "perf")]
        codegen.perf_info(pair, "monoruby-vm");

        let info = codegen.get_wrapper_info(pair);
        codegen.vm_code_position = (Some(info.0), info.1, Some(info.2), info.3);

        let address = codegen.jit.get_label_address(&codegen.poll_flag).as_ptr() as *mut u32;
        // Register the poll word: the owning-thread + signal-handler
        // registries (poll_flag.rs) and the preempt timer's mutex-guarded
        // copy (preempt.rs). All detached again in `Codegen::drop`.
        crate::poll_flag::register(address);
        crate::preempt::register_flag(address);
        alloc::ALLOC.with(|alloc| {
            let alloc = alloc.borrow_mut();
            // Capture the allocator's free-list state addresses for the JIT
            // inline-allocation fast path (stable thread-local; see the
            // Codegen field docs).
            codegen.alloc_free_head_addr = alloc.free_list_head_addr();
            codegen.symbol_chunks_addr = alloc.symbols.chunks_addr();
            codegen.alloc_fast = AllocFastState::new(
                &*alloc as *const _ as usize,
                alloc.free_list_head_addr(),
                alloc.free_list_count_addr(),
                alloc.total_allocated_addr(),
                alloc.used_in_current_addr(),
                alloc.current_page_addr(),
            );
        });
        // The shared cell-allocation stub bakes those addresses in, so it
        // can only be emitted now.
        codegen.alloc_cell = codegen.jit.label();
        codegen.gen_alloc_cell_stub();
        codegen.jit.finalize();

        codegen
    }

    pub(crate) fn class_version_label(&self) -> DestLabel {
        self.class_version.clone()
    }
    /// The word compiled units' class-version guards read (see the field).
    pub(crate) fn jit_class_version_label(&self) -> DestLabel {
        self.jit_class_version.clone()
    }
    pub(crate) fn const_version_label(&self) -> DestLabel {
        self.const_version.clone()
    }
    /// The word compiled units' const-version guards read (see the field).
    pub(crate) fn jit_const_version_label(&self) -> DestLabel {
        self.jit_const_version.clone()
    }

    fn add_compilation_unit(
        &mut self,
        iseq_id: ISeqId,
        self_class: ClassId,
        position: Option<BytecodePtr>,
        codeptr: CodePtr,
        specialized_info: SpecializedCodeInfo,
        span: ((CodePtr, usize), (CodePtr, usize)),
        elapsed: Duration,
    ) -> CompilationUnitId {
        let id = self.compilation_unit.len();
        self.compilation_unit.push(CompilationUnitInfo {
            iseq_id,
            self_class,
            position,
            codeptr,
            specialized_info,
            span,
            elapsed,
        });
        CompilationUnitId(id)
    }

    /// `sigaction(2)` `signo` to `handler` with `flags`. Returns true on
    /// success. The handler must be either one of the libc `SIG_*`
    /// sentinels or a function of the executable
    /// (`signal_table::signal_handler`).
    unsafe fn sigaction_to(signo: i32, handler: libc::sighandler_t, flags: i32) -> bool {
        // SAFETY: caller passes a valid signo and a handler that is
        // either a libc sentinel or the process-lifetime Rust handler.
        unsafe {
            let mut sa: libc::sigaction = std::mem::zeroed();
            sa.sa_sigaction = handler;
            sa.sa_flags = flags;
            libc::sigemptyset(&mut sa.sa_mask);
            libc::sigaction(signo, &sa, std::ptr::null_mut()) == 0
        }
    }

    /// Arm `signo` with the async-signal-safe Rust handler
    /// (`signal_table::signal_handler`) so the next poll point observes
    /// the pending bit. Returns false if `signo` is not trappable or the
    /// syscall failed.
    pub(crate) fn install_signal_handler(&self, signo: i32) -> bool {
        if !signal_table::is_trappable(signo) {
            return false;
        }
        // No SA_RESTART, deliberately (like CRuby): a signal must EINTR a
        // blocking syscall so the interpreter can reach a poll point and
        // convert the pending signal. With SA_RESTART, a read(2) that has
        // transferred 0 bytes is transparently restarted by the kernel and
        // a process blocked on an idle pipe can never be terminated by
        // SIGTERM. The blocking primitives (value/rvalue/io.rs, sleep,
        // waitpid, select) all retry bare EINTRs themselves.
        // SAFETY: the handler is a plain `extern "C" fn(i32)` living in
        // the executable for the process lifetime.
        let ok = unsafe {
            Self::sigaction_to(
                signo,
                signal_table::signal_handler as *const () as usize as libc::sighandler_t,
                0,
            )
        };
        if ok {
            // sigaction is process-wide, so this interpreter now owns
            // signal handling: point the handler's poll-word registry at
            // it too (crucial after fork / in parallel-test processes —
            // see `adopt_signal_registry`).
            crate::poll_flag::adopt_signal_registry();
        }
        ok
    }

    /// monoruby's default for `SIGPIPE` and `SIGSYS`
    /// (`signal_table::default_is_noop`): a handler that does nothing
    /// (CRuby's `sig_do_nothing`). To the process itself that is
    /// `SIG_IGN`, but an `execve` puts a handled signal back to its
    /// default and leaves an ignored one ignored, so a program that
    /// replaces this one gets the default, and a failed `exec` has
    /// nothing to restore (#3309).
    fn install_noop(signo: i32) -> bool {
        extern "C" fn do_nothing(_: i32) {}
        // SAFETY: the handler lives in the executable for the process
        // lifetime. `SA_RESTART`: it stands for "ignored", which would
        // not interrupt a syscall either.
        unsafe {
            Self::sigaction_to(
                signo,
                do_nothing as *const () as usize as libc::sighandler_t,
                libc::SA_RESTART,
            )
        }
    }

    /// Set `signo` to `SIG_IGN` (silently discard).
    pub(crate) fn install_signal_ignore(&self, signo: i32) -> bool {
        // SAFETY: SIG_IGN is a valid disposition for any catchable signal.
        unsafe { Self::sigaction_to(signo, libc::SIG_IGN, 0) }
    }

    /// Restore `signo` to monoruby's default disposition: re-arm the
    /// handler for default-installed signals (so SIGINT keeps raising
    /// `Interrupt`), the do-nothing one for `SIGPIPE` and `SIGSYS`,
    /// otherwise revert to the kernel `SIG_DFL`.
    pub(crate) fn install_signal_default(&self, signo: i32) -> bool {
        if signal_table::is_default_installed(signo) {
            self.install_signal_handler(signo)
        } else if signal_table::default_is_noop(signo) {
            Self::install_noop(signo)
        } else {
            // SAFETY: SIG_DFL is always a valid disposition.
            unsafe { Self::sigaction_to(signo, libc::SIG_DFL, 0) }
        }
    }

    /// Set `signo` to the OS default disposition (`SIG_DFL`)
    /// unconditionally — the `"SYSTEM_DEFAULT"` trap command. Unlike
    /// `install_signal_default`, this does *not* re-arm monoruby's
    /// handler for the default-installed set: the caller explicitly wants
    /// the kernel's behaviour.
    pub(crate) fn install_signal_system_default(&self, signo: i32) -> bool {
        // SAFETY: SIG_DFL is always a valid disposition.
        unsafe { Self::sigaction_to(signo, libc::SIG_DFL, 0) }
    }

    pub(crate) fn entry_raise(&self) -> DestLabel {
        self.entry_raise.clone()
    }

    pub(crate) fn vm_entry(&self) -> DestLabel {
        self.vm_entry.clone()
    }

    pub(crate) fn vm_fetch(&self) -> DestLabel {
        self.vm_fetch.clone()
    }

    pub(crate) fn class_version(&self) -> u32 {
        unsafe { *self.class_version_addr }
    }

    /// The address of the VM's class-version word, for
    /// `vm::class_version`.
    pub(crate) fn class_version_word(&self) -> *const u32 {
        self.class_version_addr
    }

    /// Move both version words: the VM's and the JIT's. This is the
    /// blunt invalidation, for a change no method name bounds.
    pub(crate) fn class_version_inc(&self) {
        self.vm_class_version_inc();
        self.jit_class_version_inc();
    }

    /// Move the VM's word only. The JIT's units are then invalidated by
    /// name through `Store::jit_method_changed`, never left stale: a
    /// caller of this owes that call.
    pub(crate) fn vm_class_version_inc(&self) {
        unsafe { *self.class_version_addr += 1 }
        #[cfg(feature = "jit-log")]
        jit_stats::bump(&jit_stats::CLASS_VER_INC);
    }

    pub(crate) fn jit_class_version(&self) -> u32 {
        unsafe { *self.jit_class_version_addr }
    }

    pub(crate) fn jit_class_version_inc(&self) {
        unsafe { *self.jit_class_version_addr += 1 }
        #[cfg(feature = "jit-log")]
        jit_stats::bump(&jit_stats::JIT_CLASS_VER_INC);
    }

    pub(crate) fn const_version(&self) -> u64 {
        unsafe { *self.const_version_addr }
    }

    pub(crate) fn const_version_inc(&self) {
        unsafe { *self.const_version_addr += 1 }
        #[cfg(feature = "jit-log")]
        jit_stats::bump(&jit_stats::CONST_VER_INC);
    }

    /// The version compiled units' const guards compare against (see
    /// `JitModule::jit_const_version`).
    pub(crate) fn jit_const_version(&self) -> u64 {
        unsafe { *self.jit_const_version_addr }
    }

    /// Fail every compiled unit's const guard: a change no single constant
    /// name describes.
    pub(crate) fn jit_const_version_inc(&self) {
        unsafe { *self.jit_const_version_addr += 1 }
    }

    /// Remember that the unit whose const snapshot word is *word* folded a
    /// constant whose resolution involves each of *names*.
    pub(crate) fn register_const_names(
        &mut self,
        word: &DestLabel,
        names: impl Iterator<Item = IdentId>,
    ) {
        let addr = self.jit.get_label_address(word).as_ptr() as u64;
        for name in names {
            self.const_name_words.entry(name).or_default().push(addr);
        }
    }

    /// The constant *name* was defined, removed or changed: fail the const
    /// guards of the units that folded a constant involving it, and no
    /// others. A cleared word never equals `jit_const_version` (which
    /// starts at 1 and only grows); the guard's miss handler re-validates
    /// the unit and re-stamps the word when the folds still hold.
    pub(crate) fn invalidate_const_name(&mut self, name: IdentId) {
        let Some(words) = self.const_name_words.get(&name) else {
            return;
        };
        let mut dirty = false;
        for &addr in words {
            let p = addr as *mut u64;
            // SAFETY: `addr` is a unit's 8-byte snapshot word, emitted by
            // `jit_compile` into JIT memory that is never freed.
            if unsafe { *p } != 0 {
                self.jit.mark_dirty(p as *const u8, 8);
                // SAFETY: as above, just made writable by `mark_dirty`.
                unsafe { *p = 0 };
                dirty = true;
            }
        }
        if dirty {
            self.jit.set_executable();
        }
    }

    /// Record that a basic op was redefined. `bop` names the VM assembly
    /// path that just became unsound, if any.
    pub(crate) fn set_bop_redefine(&mut self, bop: Option<VmBop>) {
        // The basic-op version, compared by `AsmInst::CheckBOP` after a `def`
        // inside JIT code against the value observed when that code was
        // emitted. A counter rather than a sticky flag, so compiled code that
        // outlived a redefinition is not condemned to deopt at every `def`
        // forever after (same shape as the class-version guard).
        let addr = self
            .jit
            .get_label_address(&self.bop_redefined_flags)
            .as_ptr() as *mut u32;
        unsafe { *addr = addr.read().wrapping_add(1) }
        // Evict on-stack JIT frames once, for this definition — see
        // `bop_eviction_pending`.
        self.bop_eviction_pending = true;
        // The VM handlers each test their own bit, so only the redefined
        // operator loses its inline path — redefining `Integer#~` no longer
        // costs every `+`, `<` and `==` in the process. `None` means no VM
        // assembly path assumed this operator (a non-Integer class, or an
        // operator like `~` that computes nothing inline).
        if let Some(bop) = bop {
            let addr = self.jit.get_label_address(&self.bop_flags).as_ptr() as *mut u64;
            unsafe { *addr |= bop.bit() }
            if let Some(saved) = &mut self.traced_bop_flags {
                *saved |= bop.bit();
            }
        }
        // Whether any compiled body actually went stale -- and so whether the
        // OSR loop entries have to stop being taken -- is the caller's
        // question: it owns the recorded per-iseq dependencies.
        #[cfg(any(test, feature = "jit-log"))]
        eprintln!("### basic op redefined. (vm guard: {bop:?})");
    }

    ///
    /// Check whether *addr* is in VM code or invokers.
    ///
    pub(crate) fn check_vm_address(&self, addr: CodePtr) -> bool {
        let (start1, size1, start2, size2) = self.vm_code_position;
        let start1 = start1.unwrap();
        let start2 = start2.unwrap();
        (start1..start1 + size1).contains(&addr) || (start2..start2 + size2).contains(&addr)
    }

    /// For an ivar access in the emit-asm listing: the slot's type state
    /// (`crate::ivar_ty`) as the compile saw it, e.g. `  [ivar ty: Point|nil]`.
    #[cfg(feature = "emit-asm")]
    fn ivar_ty_annotation(store: &Store, pc: BytecodePtr) -> String {
        use jitgen::trace_ir::TraceIr;
        match TraceIr::from_pc(pc, store) {
            TraceIr::LoadIvar(_, _, Some((class, ivarid)))
            | TraceIr::StoreIvar(_, _, Some((class, ivarid))) => {
                format!("  [ivar ty: {}]", crate::ivar_ty::describe(store, class, ivarid))
            }
            _ => String::new(),
        }
    }

    /// The disassembly of the current page's last code block, as
    /// `(offset from the block start, instruction text)`.
    #[cfg(feature = "emit-asm")]
    fn disas_current_page(&self) -> Vec<(usize, String)> {
        let (start, code_end, _) = self.jit.last_code_block.unwrap();
        if code_end - start == 0 {
            return vec![];
        }
        let dump = self.jit.dump_code().unwrap();
        // x86-64 objdump pads the hex-bytes column to a fixed width, so the
        // mnemonic starts a fixed `i + 24` chars past the `:`. aarch64
        // instructions are always 4 bytes (`xxxxxxxx `), a much narrower
        // column, so parse its objdump output by tab field instead:
        // `<off>:\t<bytes>\t<mnemonic>\t<operands>`.
        #[cfg(target_arch = "x86_64")]
        let dump: Vec<(usize, String)> = dump
            .split('\n')
            .filter(|s| s.len() >= 29)
            .map(|x| {
                let i = x.find(':').unwrap();
                (
                    match usize::from_str_radix(&x[0..i].trim(), 16) {
                        Ok(i) => i,
                        _ => {
                            panic!("{}", &x[0..i].trim());
                        }
                    },
                    x[i + 24..].to_string(),
                )
            })
            .collect();
        #[cfg(target_arch = "aarch64")]
        let dump: Vec<(usize, String)> = dump
            .split('\n')
            .filter_map(|x| {
                let i = x.find(':')?;
                let off = usize::from_str_radix(x[0..i].trim(), 16).ok()?;
                let text = x[i + 1..].splitn(3, '\t').nth(2)?.to_string();
                Some((off, text))
            })
            .collect();
        dump
    }

    ///
    /// emit-asm: print the unit's machine code with each bytecode and each
    /// AsmIr instruction right above the code it was lowered to. *asmir_dump*
    /// is the unit's `record_asmir` log, in emission order. An AsmIr
    /// instruction that emits no code of its own is printed above the next
    /// one that does. Code on the cold page is listed after the hot code, when
    /// some AsmIr was lowered there (an outlined bridge).
    ///
    #[cfg(feature = "emit-asm")]
    pub(crate) fn dump_disas(&mut self, store: &Store, asmir_dump: &[AsmIrDumpEntry]) {
        let (start, code_end, end) = self.jit.last_code_block.unwrap();
        eprintln!(
            "      offset:{:?} code: {} bytes  data: {} bytes",
            start,
            code_end - start,
            end - code_end
        );
        let print_entry = |e: &AsmIrDumpEntry| {
            let indent = "   ".repeat(e.depth);
            match &e.kind {
                AsmIrDumpKind::Bc(iseq_id, bc_pos) => {
                    let iseq = &store[*iseq_id];
                    if iseq.bb_info.is_bb_head(*bc_pos).is_some() {
                        eprintln!("  {indent}{:?}", iseq.bb_info.get_bb_id(*bc_pos));
                    }
                    let pc = iseq.get_pc(*bc_pos);
                    eprintln!(
                        "    {indent}{bc_pos} {}{}",
                        jitgen::trace_ir::TraceIr::format(store, *iseq_id, pc).unwrap_or_default(),
                        Self::ivar_ty_annotation(store, pc),
                    );
                }
                AsmIrDumpKind::Inst(s) => eprintln!("        {indent}; {s}"),
            }
        };
        let list_page = |this: &mut Self, page: usize| {
            this.jit.select_page(page);
            let base = this.jit.last_code_block.unwrap().0 - Pos::from(0);
            let dump = this.disas_current_page();
            let mut entries = asmir_dump.iter().filter(|e| e.page == page).peekable();
            for (off, text) in dump {
                while let Some(e) = entries.next_if(|e| e.pos.saturating_sub(base) <= off) {
                    print_entry(e);
                }
                eprintln!("      {:06x}: {}", off, text);
            }
            // Instructions that emitted nothing after the last code.
            for e in entries {
                print_entry(e);
            }
        };
        list_page(self, 0);
        if asmir_dump.iter().any(|e| e.page == 1) {
            eprintln!("    cold:");
            list_page(self, 1);
        }
        self.jit.select_page(0);
    }
}

/// emit-asm: one line of a unit's AsmIr listing (`Codegen::record_asmir`).
#[cfg(feature = "emit-asm")]
pub(crate) struct AsmIrDumpEntry {
    /// The code page (0: hot, 1: cold) and the position on it where the
    /// instruction's machine code starts.
    page: usize,
    pos: usize,
    /// How many frameless callee bodies (`InlineCall`) it is nested in.
    depth: usize,
    kind: AsmIrDumpKind,
}

#[cfg(feature = "emit-asm")]
enum AsmIrDumpKind {
    /// `AsmInst::BcIndex`: the code of this bytecode starts here.
    Bc(ISeqId, bytecodegen::BcIndex),
    /// Any other instruction, as `AsmInst::dump` prints it.
    Inst(String),
}

/// The VM assembly fast paths that carry their own basic-op guard.
///
/// Each variant names one **bit** of the single `Codegen::bop_flags` word,
/// which the handler tests right after its fixnum guard and before the
/// inline computation — CRuby's `BASIC_OP_UNREDEFINED_P` in the same
/// position, and in the same shape (`ruby_vm_redefined_flag` is likewise a
/// bitmap, not a word per case). A set bit means `Integer#<op>` has been
/// replaced, and the handler falls through to its generic path (the Rust
/// helper, which does the honest dispatch).
///
/// One word keeps every guard on one cache line and leaves 53 bits spare,
/// which is where `(op, class)` pairs go when the JIT gets per-invariant
/// invalidation.
///
/// Only Integer appears here because every one of these assembly paths is
/// fixnum-only; other receiver classes never reach the inline computation.
/// And only operators with such a path appear: `~` and `!` compute nothing
/// inline, so they need no flag.
///
/// Measured cost of the check: none. Nine runs of a VM-bound benchmark
/// under `--no-jit` put guarded and unguarded builds inside each other's
/// noise — the word stays in L1 and the branch is perfectly predicted.
/// See `doc/bop_redefinition.md`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum VmBop {
    Add = 0,
    Sub = 1,
    Eq = 2,
    Ne = 3,
    Lt = 4,
    Le = 5,
    Gt = 6,
    Ge = 7,
    TEq = 8,
    Pos = 9,
    Neg = 10,
}

impl VmBop {
    /// This operator's bit in `Codegen::bop_flags`.
    pub(crate) const fn bit(self) -> u64 {
        1 << (self as u32)
    }

    /// The guarded operator `name` denotes, or `None` when no VM assembly
    /// path assumes it.
    pub(crate) fn from_ident(name: IdentId) -> Option<Self> {
        Some(match name {
            IdentId::_ADD => Self::Add,
            IdentId::_SUB => Self::Sub,
            IdentId::_EQ => Self::Eq,
            IdentId::_NEQ => Self::Ne,
            IdentId::_LT => Self::Lt,
            IdentId::_LE => Self::Le,
            IdentId::_GT => Self::Gt,
            IdentId::_GE => Self::Ge,
            IdentId::_TEQ => Self::TEq,
            IdentId::_UPLUS => Self::Pos,
            IdentId::_UMINUS => Self::Neg,
            _ => return None,
        })
    }
}

// handling invariants

impl Codegen {
    /// Called after every method definition. Evicts on-stack JIT frames only
    /// when the definition just executed actually redefined a basic op —
    /// `set_bop_redefine` arms the flag and this consumes it.
    ///
    /// The other threads' frames are converted too: each one is suspended
    /// under this thread's feet (until it gets the GVL), and its
    /// compiled callers would otherwise resume the inlined operator the
    /// definition just replaced. Only *callers* are convertible — a frame
    /// is rewritten through the return address its callee holds — so a
    /// thread that let go at a safepoint poll rather than a call keeps its
    /// innermost compiled frame here; that frame leaves from the poll
    /// itself, which finds its body evicted on the way back
    /// (`executor::POLL_DEOPT`, `ISeqJitState::bop_evictions`), as the
    /// redefining thread's own frame leaves through `AsmInst::CheckBOP`
    /// after the `def`. What stays out of reach in every model is a
    /// fiber suspended (not parked) inside one of those threads: its
    /// frames are found neither here nor at a poll until it is resumed.
    pub fn check_bop_redefine(cfp: Cfp) {
        CODEGEN.with(|codegen| {
            let mut codegen = codegen.borrow_mut();
            if std::mem::replace(&mut codegen.bop_eviction_pending, false) {
                // BOP redefinition is the one caller that must cross unit
                // boundaries, so it walks to the bottom instead of passing a
                // frame count (`JitContext::chain_deopt_frames`).
                codegen.chain_deopt_all(cfp);
            }
        });
    }

    /// The basic-op version: bumped by every redefinition, baked into
    /// `AsmInst::CheckBOP` sites so they deopt only on a change made *after*
    /// they were compiled.
    pub(in crate::codegen) fn bop_redefine_version(&self) -> u32 {
        let addr = self
            .jit
            .get_label_address(&self.bop_redefined_flags)
            .as_ptr() as *mut u32;
        unsafe { *addr }
    }

    /// `LInst::ChainExit`: map this call's return address (recorded moments
    /// ago by `set_deopt_with_return_addr` under the same `evict` id) to its
    /// replay data.
    ///
    /// The `unwrap` is load-bearing: `AsmEvict` ids restart per block while
    /// `asm_return_addr_table` is never cleared, so a producer that forgot to
    /// register its return address would silently pick up a stale same-id
    /// entry and give an unrelated live call site the wrong replay data.
    pub(in crate::codegen) fn register_chain_exit(&mut self, evict: AsmEvict, replay: ChainReplay) {
        let return_addr = *self.asm_return_addr_table.get(&evict).unwrap();
        // Compile the conversion now, into the cold page, and remember only
        // its entry. Emitted on page 1 so it does not split the body being
        // assembled on page 0.
        let cont_stub = self.jit.get_label_address(&self.chain_cont_stub);
        let saved_page = self.jit.get_page();
        self.jit.select_page(1);
        #[cfg(target_arch = "x86_64")]
        let stub = self.gen_chain_replay_stub(&replay, cont_stub);
        #[cfg(target_arch = "aarch64")]
        let stub = self.a64_gen_chain_replay_stub(&replay, cont_stub);
        self.jit.select_page(saved_page);
        let frames = replay.frames();
        self.chain_deopt_table
            .insert(return_addr, ChainSite { stub, frames });
    }

    ///
    /// Convert suspended JIT frames in *cfp*'s control-frame chain into
    /// interpreter frames (`doc/chain_deopt.md` §2, eager form §9.3).
    ///
    /// This is the **only** way an on-stack JIT frame is dropped to the
    /// interpreter, and it serves both callers: an escalated side exit
    /// (`runtime::chain_deopt`), and a basic-op redefinition that made every
    /// suspended compiled continuation stale (`Self::check_bop_redefine`).
    /// The two used to differ — BOP eviction additionally patched a `jmp
    /// deopt` into the *code* at the call's return continuation for sites
    /// with no chain entry — but registration is now unconditional, so that
    /// fallback covered nothing the walk does not, and self-modifying code
    /// has left the picture entirely.
    ///
    /// `frames` is how far to go. A side exit passes `Some(d)`, its own
    /// depth in the compilation, because the two things escalation buys — a
    /// narrowed return tag and an unboxed outer local — exist only inside
    /// one compilation unit (`JitContext::chain_deopt_frames`). The walk
    /// then costs `d` steps, not the depth of the whole Ruby stack, and it
    /// stops converting frames that never needed it: on railsbench 13 of
    /// the 14.9 conversions a walk used to make were other units' frames,
    /// whose compiled execution was being discarded for nothing. BOP
    /// redefinition passes `None` and walks to the bottom, because a
    /// redefined operator does invalidate compiled code across units.
    ///
    /// Each frame is left exactly where it is. The conversion is performed by
    /// the site's own **compiled** stub (`gen_chain_replay_stub`, emitted
    /// from the site's [`ChainReplay`]): it replays the suspended caller's
    /// write-back (boxing its unboxed floats into its local slots) and
    /// rewrites the callee's **return-address slot** to the shared VM
    /// post-call continuation stub, with the site's `dst`/resume word in the
    /// cont-frame pad slot. Control therefore never re-enters a compiled
    /// body: as the innermost frame (and then each frame in turn) returns,
    /// the `ret` lands in the stub, which stores the result and resumes the
    /// fetch loop. Because no machine code is touched, a compiled body that
    /// is still valid for *future* invocations survives.
    ///
    /// Frames whose return address is in VM code or an invoker are already
    /// interpreted (or are a foreign entry) and are skipped, but the walk
    /// continues past them: a chain may alternate VM and JIT frames. A frame
    /// converted by an earlier walk is skipped the same way — its rewritten
    /// return address is the stub, a VM address — which is load-bearing: its
    /// slots may since have been updated through `outer_lfp` by interpreted
    /// inner frames, and a second replay would clobber them with stale
    /// floats. A JIT return address with no table entry is likewise skipped:
    /// every JIT call/yield site registers, so what remains is a frame
    /// entered by something that is not a compiled call site, and it holds
    /// no cross-frame state this walk is responsible for.
    ///
    pub(crate) fn chain_deopt_into(&mut self, mut cfp: Cfp, frames: Option<usize>) {
        let mut remaining = frames.unwrap_or(usize::MAX);
        let mut return_addr = unsafe { cfp.return_addr() };
        while remaining != 0
            && let Some(prev_cfp) = cfp.prev()
        {
            remaining -= 1;
            // A frame with a previous control frame was entered by a
            // `call`/`bl`, so its return-address slot holds a real address.
            // `None` means the CFP chain or the frame layout is corrupt;
            // skipping the frame would silently leave it running a compiled
            // body this walk has just decided must not run, so abort loudly
            // instead (as the pre-chain-deopt eviction walk always did).
            let ret = return_addr.expect("suspended control frame has a null return address");
            // Within a compilation unit every frame was pushed by a compiled
            // call/yield site, and every such site registers, so a bounded
            // walk must find either a conversion or an address that reads as
            // VM code (a frame an earlier walk already converted). Anything
            // else means the compile-time depth and the runtime chain have
            // drifted apart, and the walk would stop short of the root.
            debug_assert!(
                frames.is_none()
                    || self.check_vm_address(ret)
                    || self.chain_deopt_table.contains_key(&ret),
                "chain deopt: unregistered return address inside the compilation unit"
            );
            if !self.check_vm_address(ret)
                && let Some(site_stub) = self.chain_deopt_table.get(&ret).map(|site| site.stub)
            {
                #[cfg(feature = "chain-deopt-log")]
                eprintln!("### chain deopt: frame return {ret:?} -> chain conversion");
                #[cfg(feature = "jit-log")]
                jit_stats::bump(&jit_stats::CHAIN_CONVERSIONS);
                // Call the site's compiled conversion. Everything the
                // conversion does was fixed when the site was compiled, so
                // there is no per-site data to look at and nothing to clone.
                // It runs under the `CODEGEN` borrow this walk holds, which
                // is sound because the stub reaches nothing on `Codegen`: it
                // reads its three frame pointers and writes frame slots.
                //
                // SAFETY: the frames were found suspended on this thread's
                // control-frame chain moments ago and nothing has run since;
                // `caller_lfp` comes from the caller's CFP, so a frame
                // promoted to the heap is followed to its live copy.
                unsafe {
                    let f: extern "C" fn(*mut u64, *mut u64, *mut u8) =
                        std::mem::transmute(site_stub.as_ptr());
                    f(cfp.frame_bp(), prev_cfp.frame_bp(), prev_cfp.lfp().as_ptr());
                }
            }
            cfp = prev_cfp;
            return_addr = unsafe { cfp.return_addr() };
        }
    }

    ///
    /// A capture (`binding` / `eval`) is about to read the frame *callee* was
    /// called from (`runtime::convert_frame_for_capture`). If that frame is a
    /// compiled frame suspended at a registered call site, convert it to an
    /// interpreter frame first, so its elided objects and register-held
    /// locals are in its slots before the capture copies them, and it reads
    /// back what `eval` writes once the call returns.
    ///
    /// The walk goes down to the root of the frame's compilation unit (the
    /// site's depth plus the frame itself), as a side exit's escalation does:
    /// a frame inside the unit may read an outer local that a frame below
    /// keeps unboxed. Frames of other units are left compiled.
    ///
    pub(crate) fn convert_for_capture(&mut self, callee: Cfp) {
        let Some(ret) = (unsafe { callee.return_addr() }) else {
            return;
        };
        if self.check_vm_address(ret) {
            return;
        }
        if let Some(site) = self.chain_deopt_table.get(&ret) {
            let frames = site.frames as usize + 1;
            self.chain_deopt_into(callee, Some(frames));
        }
    }
}

impl Codegen {
    ///
    /// The debug inspector and `TracePoint#binding` are about to capture
    /// the frame *callee* was called from, which nothing announced to it
    /// (`builtins::tracepoint::frame_binding`). Answers whether it can be:
    ///
    /// - a compiled frame suspended at a registered call site is converted
    ///   to an interpreter frame ([`Self::convert_for_capture`]) and can;
    /// - a frame the interpreter suspended at a call instruction can: the
    ///   instruction reloads its frame pointer once the call returns;
    /// - a frame that entered *callee* through an invoker cannot. It is in
    ///   the middle of a runtime helper (an operator, `[]`, a conversion),
    ///   compiled or interpreted, and goes on using the frame where it
    ///   left it.
    ///
    pub(crate) fn convert_caller_for_capture(&mut self, callee: Cfp) -> bool {
        let Some(ret) = (unsafe { callee.return_addr() }) else {
            return false;
        };
        if self.check_vm_address(ret) {
            let (start, end) = self.invoker_code;
            return !(start..end).contains(&ret);
        }
        if self.chain_deopt_table.contains_key(&ret) {
            self.convert_for_capture(callee);
            return true;
        }
        false
    }
}

/// A registered chain-deopt call site (`Codegen::chain_deopt_table`).
#[derive(Clone, Copy)]
struct ChainSite {
    /// The site's compiled conversion stub (`gen_chain_replay_stub`).
    stub: CodePtr,
    /// The calling frame's depth in its compilation unit
    /// (`JitContext::chain_deopt_frames`).
    frames: u32,
}

#[repr(C)]
struct InstanceVarCache {
    class_id: ClassId,
    ivar_id: IvarId,
}

extern "C" fn get_instance_var_with_cache(
    base: Value,
    name: IdentId,
    globals: &mut Globals,
    cache: &mut InstanceVarCache,
) -> Value {
    let class_id = base.class();
    let rval = match base.try_rvalue() {
        Some(rval) => rval,
        None => return Value::nil(),
    };
    if class_id == cache.class_id {
        return rval.get_ivar_by_ivarid(cache.ivar_id).unwrap_or_default();
    }
    let ivar_id = globals.store.get_ivar_id(class_id, name);
    *cache = InstanceVarCache { class_id, ivar_id };
    rval.get_ivar_by_ivarid(ivar_id).unwrap_or_default()
}

extern "C" fn set_instance_var_with_cache(
    vm: &mut Executor,
    globals: &mut Globals,
    mut base: Value,
    name: IdentId,
    val: Value,
    cache: &mut InstanceVarCache,
) -> Option<Value> {
    let class_id = base.class();
    // `rb_ivar_set` runs the chilled check first: a chilled String warns
    // once, as for a mutation, and is then an ordinary String.
    if base.try_rvalue().is_some_and(|rv| rv.is_chilled()) && !name.is_hidden_ivar() {
        if let Err(err) = warn_chilled_ivar_set(vm, globals, base) {
            vm.set_error(err);
            return None;
        }
    }
    // A hidden slot is not state `freeze` protects: a frozen Mutex still
    // locks. (Such a `self` is a heap object: an immediate has no method
    // that stores into one.)
    let rval = if base.is_frozen() && name.is_hidden_ivar() && base.try_rvalue().is_some() {
        base.rvalue_mut()
    } else {
        match base.try_rvalue_mut_or_frozen(&globals.store) {
            Ok(rval) => rval,
            Err(err) => {
                vm.set_error(err);
                return None;
            }
        }
    };
    if class_id == cache.class_id {
        rval.set_ivar_by_ivarid(cache.ivar_id, val);
        // Return the assigned value: an `attr_writer`-generated `name=`
        // method must yield it (e.g. `obj.method(:x=).call(v) == v`).
        // The VM ivar-store path ignores this (uses it only for the
        // None = error check), so this is safe there too.
        return Some(val);
    }
    let ivar_id = globals.store.get_ivar_id(class_id, name);
    let new_cache = InstanceVarCache { class_id, ivar_id };
    *cache = new_cache;
    rval.set_ivar_by_ivarid(ivar_id, val);
    Some(val)
}

#[cold]
#[inline(never)]
fn warn_chilled_ivar_set(vm: &mut Executor, globals: &mut Globals, mut base: Value) -> Result<()> {
    base.warn_chilled_mutation(vm, globals)
}

extern "C" fn stack_overflow(executor: &mut Executor) -> Option<Value> {
    executor.set_error(MonorubyErr::system_stack_error());
    None
}

#[cfg(feature = "profile")]
extern "C" fn guard_fail(vm: &mut Executor, globals: &mut Globals, self_val: Option<Value>) {
    let func_id = vm.cfp().lfp().func_id();
    // A failing guard may be probing a slot whose heap object has already
    // been freed, or one that was never written (a `None` slot reads as raw
    // 0, which `Value`'s niche cannot represent, so take it as an Option);
    // record stats only for live values instead of faulting.
    if let Some(class) = self_val.and_then(|v| v.debug_class()) {
        globals.jit_class_guard_failed(func_id, class);
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    // Phase ② seam: `PhysMap::resolve` is the single point that maps a virtual
    // `FPReg` to a physical location. It must reproduce the historical pool-vs-
    // spill formula exactly — pool ids land in `xmm{id+2}`, and ids at/above the
    // pool spill to f64 stack slots (8 bytes apart, never boxed).
    #[test]
    fn physmap_resolve_formula() {
        let base = 256usize;
        let pm = PhysMap::new(base);
        // Pool ids → physical xmm{id+2}.
        for id in 0..PHYS_FPR_POOL {
            match pm.resolve(FPReg(id)) {
                FPRegLoc::Xmm(x) => assert_eq!(x, id as u64 + 2),
                FPRegLoc::Spill(_) => panic!("pool id {id} should be a physical xmm"),
            }
        }
        // Spill ids → 8-byte-strided f64 stack slots based at `base`.
        for n in 0..4usize {
            let id = PHYS_FPR_POOL + n;
            match pm.resolve(FPReg(id)) {
                FPRegLoc::Spill(off) => assert_eq!(off, base as i32 - 24 + 8 * n as i32),
                FPRegLoc::Xmm(_) => panic!("spill id {id} should be a stack slot"),
            }
        }
    }

    #[test]
    fn guard_class() {
        let mut r#gen = Codegen::new();

        for (class, value) in [
            (INTEGER_CLASS, Value::integer(-2558)),
            (INTEGER_CLASS, Value::integer(i32::MAX as i64)),
            (INTEGER_CLASS, Value::integer(i32::MIN as i64)),
            (FLOAT_CLASS, Value::float(1.44e-17)),
            (FLOAT_CLASS, Value::float(0.0)),
            (FLOAT_CLASS, Value::float(f64::NAN)),
            (FLOAT_CLASS, Value::float(f64::INFINITY)),
            (FLOAT_CLASS, Value::float(f64::NEG_INFINITY)),
            (FLOAT_CLASS, Value::float(f64::MAX)),
            (FLOAT_CLASS, Value::float(f64::MIN)),
            (NIL_CLASS, Value::nil()),
            (SYMBOL_CLASS, Value::symbol_from_str("Ruby")),
            // The runtime asm `get_class` returns `BOOL_CLASS` for both
            // booleans so the IC sees a single class id.
            (BOOL_CLASS, Value::bool(true)),
            (BOOL_CLASS, Value::bool(false)),
            (ARRAY_CLASS, Value::array_from_vec(vec![])),
            (HASH_CLASS, Value::hash(RubyMap::default())),
            (STRING_CLASS, Value::string_from_str("Ruby")),
        ] {
            let func = r#gen.jit.get_label_addr(&r#gen.get_class);

            assert_eq!(class, func(value))
        }
    }

    // `f64_to_val` is a JIT-tier helper emitted only by the x86-64
    // `gen_f64_to_val` (`#[cfg(target_arch = "x86_64")]`); the aarch64
    // backend installs a `brk` trap stub for the label and never
    // calls it at runtime. Invoking the stub from this test would fault,
    // so the test is x86-64-only, matching the code it exercises.
    #[cfg(target_arch = "x86_64")]
    #[test]
    fn test_f64_to_val() {
        let mut r#gen = Codegen::new();

        for f in [
            1.44e-17,
            0.0,
            1285.333,
            -7512.0255,
            f64::NAN,
            f64::INFINITY,
            f64::NEG_INFINITY,
            f64::MAX,
            f64::MIN,
        ] {
            let f64_to_val = r#gen.f64_to_val.clone();
            let func: extern "C" fn(f64) -> Value = r#gen.jit.get_label_addr(&f64_to_val);
            if f.is_nan() {
                assert!(func(f).try_float().unwrap().is_nan())
            } else {
                assert_eq!(Value::float(f).try_float(), func(f).try_float());
            }
        }
    }
}

/// Temporary investigation counters (jit-log only): how often the two global
/// version words move, and how the class-version guard's recovery path fares.
#[cfg(feature = "jit-log")]
pub(crate) mod jit_stats {
    use std::sync::atomic::{AtomicUsize, Ordering};

    pub static CLASS_VER_INC: AtomicUsize = AtomicUsize::new(0);
    pub static JIT_CLASS_VER_INC: AtomicUsize = AtomicUsize::new(0);
    pub static JIT_UNITS_POISONED: AtomicUsize = AtomicUsize::new(0);
    pub static CONST_VER_INC: AtomicUsize = AtomicUsize::new(0);
    pub static RECOVERY_ATTEMPT: AtomicUsize = AtomicUsize::new(0);
    pub static SALVAGE_OK: AtomicUsize = AtomicUsize::new(0);
    pub static RECOVERY_ATTEMPT_LOOP: AtomicUsize = AtomicUsize::new(0);
    pub static SALVAGE_OK_LOOP: AtomicUsize = AtomicUsize::new(0);
    pub static RECOVERY_ATTEMPT_SPEC: AtomicUsize = AtomicUsize::new(0);
    pub static SALVAGE_OK_SPEC: AtomicUsize = AtomicUsize::new(0);
    pub static SALVAGE_FAIL_NO_ENTRY: AtomicUsize = AtomicUsize::new(0);
    pub static SALVAGE_FAIL_RESOLUTION_CHANGED: AtomicUsize = AtomicUsize::new(0);
    pub static RECOMPILE_METHOD_CLASS_VER: AtomicUsize = AtomicUsize::new(0);
    pub static RECOMPILE_METHOD_CONST_VER: AtomicUsize = AtomicUsize::new(0);
    pub static RECOMPILE_METHOD_OTHER: AtomicUsize = AtomicUsize::new(0);
    pub static RECOMPILE_METHOD_SKIPPED: AtomicUsize = AtomicUsize::new(0);
    pub static RECOMPILE_LOOP_CLASS_VER: AtomicUsize = AtomicUsize::new(0);
    pub static RECOMPILE_LOOP_CONST_VER: AtomicUsize = AtomicUsize::new(0);
    pub static RECOMPILE_LOOP_OTHER: AtomicUsize = AtomicUsize::new(0);
    pub static RECOMPILE_SPEC_CLASS_VER: AtomicUsize = AtomicUsize::new(0);
    pub static RECOMPILE_SPEC_CONST_VER: AtomicUsize = AtomicUsize::new(0);
    pub static RECOMPILE_SPEC_OTHER: AtomicUsize = AtomicUsize::new(0);
    pub static CONST_RECOVERY_ATTEMPT: AtomicUsize = AtomicUsize::new(0);
    pub static CONST_SALVAGE_OK: AtomicUsize = AtomicUsize::new(0);
    pub static CONST_SALVAGE_VALUECMP: AtomicUsize = AtomicUsize::new(0);
    pub static CONST_SALVAGE_FAIL_STALE: AtomicUsize = AtomicUsize::new(0);
    pub static CONST_SALVAGE_FAIL_CHANGED: AtomicUsize = AtomicUsize::new(0);
    pub static CHAIN_CONVERSIONS: AtomicUsize = AtomicUsize::new(0);
    pub static CHAIN_CONV_EMPTY: AtomicUsize = AtomicUsize::new(0);
    pub static CHAIN_CONV_FLOAT: AtomicUsize = AtomicUsize::new(0);
    pub static CHAIN_CONV_ALLOC: AtomicUsize = AtomicUsize::new(0);
    pub static SPEC_MEMO_HIT: AtomicUsize = AtomicUsize::new(0);
    pub static SPEC_MEMO_MISS: AtomicUsize = AtomicUsize::new(0);

    // The loop back-edge fixpoint (`analyse_backedge_fixpoint`,
    // doc/fixpoint_engine_plan.md step B).
    /// Fixpoints run (one per `analyse_backedge_fixpoint` call).
    pub static FX_FIXPOINTS: AtomicUsize = AtomicUsize::new(0);
    /// Analysis walks run, nested ones included.
    pub static FX_WALKS: AtomicUsize = AtomicUsize::new(0);
    /// Fixpoints that converged in 1, 2, 3, 4 and 5-or-more walks.
    pub static FX_CONVERGED_IN: [AtomicUsize; 5] = [const { AtomicUsize::new(0) }; 5];
    /// The most walks one converged fixpoint took.
    pub static FX_MAX_WALKS: AtomicUsize = AtomicUsize::new(0);
    /// Fixpoints that ran out of walks and abandoned the compile.
    pub static FX_GAVE_UP: AtomicUsize = AtomicUsize::new(0);
    /// Nanoseconds spent in walks that no other walk encloses.
    pub static FX_WALK_TOP_NS: AtomicUsize = AtomicUsize::new(0);
    /// How many walks are running right now (to tell the outermost).
    pub static FX_DEPTH: AtomicUsize = AtomicUsize::new(0);
    /// Walks not run because their entry state equals the previous walk's
    /// (`==`), with no inner head's info and no outer widening moved in
    /// between: the walk could only repeat the previous one (step D).
    /// They are not counted in `FX_WALKS`.
    pub static FX_ENTRY_REPEATS: AtomicUsize = AtomicUsize::new(0);
    /// Fixpoints `analyse_loop_head` ran again without the `Array` seed.
    pub static FX_SEED_RETRIES: AtomicUsize = AtomicUsize::new(0);
    /// A head's first recorded back edge.
    pub static FX_BE_FIRST: AtomicUsize = AtomicUsize::new(0);
    /// A recorded back edge replaced by a wider one.
    pub static FX_BE_RISE: AtomicUsize = AtomicUsize::new(0);
    /// ... by a narrower one.
    pub static FX_BE_DESCENT: AtomicUsize = AtomicUsize::new(0);
    /// ... by one the order cannot compare (or `equiv`-different but
    /// order-equal, which the order folds in here too).
    pub static FX_BE_INCOMPARABLE: AtomicUsize = AtomicUsize::new(0);

    pub fn bump(c: &AtomicUsize) {
        c.fetch_add(1, Ordering::Relaxed);
    }

    pub fn dump() {
        let g = |c: &AtomicUsize| c.load(Ordering::Relaxed);
        eprintln!();
        eprintln!("version / salvage stats:");
        eprintln!(
            "  chain conversions:                 {}",
            g(&CHAIN_CONVERSIONS)
        );
        eprintln!(
            "    replay would be a no-op:         {}",
            g(&CHAIN_CONV_EMPTY)
        );
        eprintln!(
            "    carries unboxed floats:          {}",
            g(&CHAIN_CONV_FLOAT)
        );
        eprintln!(
            "    replay can allocate:             {}",
            g(&CHAIN_CONV_ALLOC)
        );
        eprintln!("loop back-edge fixpoint:");
        eprintln!("  fixpoints:                         {}", g(&FX_FIXPOINTS));
        eprintln!("  walks:                             {}", g(&FX_WALKS));
        eprintln!(
            "    converged in 1/2/3/4/5+ walks:   {}/{}/{}/{}/{}",
            g(&FX_CONVERGED_IN[0]),
            g(&FX_CONVERGED_IN[1]),
            g(&FX_CONVERGED_IN[2]),
            g(&FX_CONVERGED_IN[3]),
            g(&FX_CONVERGED_IN[4])
        );
        eprintln!("    most walks to converge:          {}", g(&FX_MAX_WALKS));
        eprintln!("    gave up (bound reached):         {}", g(&FX_GAVE_UP));
        eprintln!(
            "    outermost walk time:             {:?}",
            std::time::Duration::from_nanos(g(&FX_WALK_TOP_NS) as u64)
        );
        eprintln!(
            "    skipped (entry repeats):         {}",
            g(&FX_ENTRY_REPEATS)
        );
        eprintln!(
            "    Array seed retries:              {}",
            g(&FX_SEED_RETRIES)
        );
        eprintln!(
            "  back-edge records first/rise/descent/incomparable: {}/{}/{}/{}",
            g(&FX_BE_FIRST),
            g(&FX_BE_RISE),
            g(&FX_BE_DESCENT),
            g(&FX_BE_INCOMPARABLE)
        );
        eprintln!("  specialized-call memo hits:        {}", g(&SPEC_MEMO_HIT));
        eprintln!(
            "    lookups that missed:             {}",
            g(&SPEC_MEMO_MISS)
        );
        eprintln!("  class_version incs:                {}", g(&CLASS_VER_INC));
        eprintln!("  jit_class_version incs:            {}", g(&JIT_CLASS_VER_INC));
        eprintln!("  jit units poisoned by name:        {}", g(&JIT_UNITS_POISONED));
        eprintln!("  const_version incs:                {}", g(&CONST_VER_INC));
        eprintln!(
            "  recovery attempts (class guard):   {}",
            g(&RECOVERY_ATTEMPT)
        );
        eprintln!("    salvaged (re-resolution ok):     {}", g(&SALVAGE_OK));
        eprintln!(
            "  recovery attempts (loop guard):    {}",
            g(&RECOVERY_ATTEMPT_LOOP)
        );
        eprintln!(
            "    salvaged (re-resolution ok):     {}",
            g(&SALVAGE_OK_LOOP)
        );
        eprintln!(
            "  recovery attempts (spec guard):    {}",
            g(&RECOVERY_ATTEMPT_SPEC)
        );
        eprintln!(
            "    salvaged (re-resolution ok):     {}",
            g(&SALVAGE_OK_SPEC)
        );
        eprintln!(
            "    fail: resolution changed:        {}",
            g(&SALVAGE_FAIL_RESOLUTION_CHANGED)
        );
        eprintln!(
            "    fail: no cache/entry:            {}",
            g(&SALVAGE_FAIL_NO_ENTRY)
        );
        eprintln!(
            "  recovery attempts (const guard):   {}",
            g(&CONST_RECOVERY_ATTEMPT)
        );
        eprintln!(
            "    salvaged:                        {}",
            g(&CONST_SALVAGE_OK)
        );
        eprintln!(
            "    value-compared sites:            {}",
            g(&CONST_SALVAGE_VALUECMP)
        );
        eprintln!(
            "    fail: cache stale:               {}",
            g(&CONST_SALVAGE_FAIL_STALE)
        );
        eprintln!(
            "    fail: value changed:             {}",
            g(&CONST_SALVAGE_FAIL_CHANGED)
        );
        eprintln!(
            "  whole recompiles  class-ver:       {}",
            g(&RECOMPILE_METHOD_CLASS_VER)
        );
        eprintln!(
            "  whole recompiles  const-ver:       {}",
            g(&RECOMPILE_METHOD_CONST_VER)
        );
        eprintln!(
            "  whole recompiles  other:           {}",
            g(&RECOMPILE_METHOD_OTHER)
        );
        eprintln!(
            "  whole recompiles  skipped(noinst): {}",
            g(&RECOMPILE_METHOD_SKIPPED)
        );
        eprintln!(
            "  loop  recompiles  class-ver:       {}",
            g(&RECOMPILE_LOOP_CLASS_VER)
        );
        eprintln!(
            "  loop  recompiles  const-ver:       {}",
            g(&RECOMPILE_LOOP_CONST_VER)
        );
        eprintln!(
            "  loop  recompiles  other:           {}",
            g(&RECOMPILE_LOOP_OTHER)
        );
        eprintln!(
            "  spec  recompiles  class-ver:       {}",
            g(&RECOMPILE_SPEC_CLASS_VER)
        );
        eprintln!(
            "  spec  recompiles  const-ver:       {}",
            g(&RECOMPILE_SPEC_CONST_VER)
        );
        eprintln!(
            "  spec  recompiles  other:           {}",
            g(&RECOMPILE_SPEC_OTHER)
        );
    }
}

/// The x86-64 backend (VM tier and JIT alike) emits its floating-point and
/// 128-bit moves VEX-encoded, so it needs AVX: stop with a message rather
/// than an illegal-instruction trap on a CPU without it (some pre-2020
/// Pentium / Celeron / Atom parts). `is_x86_feature_detected!` also checks
/// that the OS saves the ymm state (OSXSAVE / XCR0).
#[cfg(target_arch = "x86_64")]
fn require_avx() {
    if !std::arch::is_x86_feature_detected!("avx") {
        eprintln!("monoruby: this CPU does not support AVX, which monoruby on x86-64 requires.");
        std::process::exit(1);
    }
}
