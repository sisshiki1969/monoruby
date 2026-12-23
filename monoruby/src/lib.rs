#![feature(deref_patterns)]
#![allow(clippy::too_many_arguments)]
#![feature(iter_next_chunk)]
#![feature(step_trait)]
#![feature(coverage_attribute)]
#![cfg_attr(test, feature(thread_spawn_hook))]

/// Wrap a JIT inline-method generator for `BuiltinDef::inline`
/// (`globals/method.rs`). On x86-64 it boxes the generator. The inline asm of these
/// generators has not been ported to aarch64, so there it registers the
/// universal `noinline_gen` instead — it declines to inline, falling back to a
/// normal method call, without ever naming `$f`.
// `object_send` was the last x86-only inline generator; now that its asm is
// ported to both arches (registered with `inline_gen2!`), `inline_gen!` has no
// callers. Keep it (and its aarch64 `noinline_gen` fallback) for the next
// generator whose asm lands on x86 first.
#[cfg(target_arch = "x86_64")]
#[allow(unused_macros)]
macro_rules! inline_gen {
    ($f:expr) => {
        Box::new($f)
    };
}
#[cfg(target_arch = "aarch64")]
#[allow(unused_macros)]
macro_rules! inline_gen {
    ($f:expr) => {
        Box::new(crate::globals::noinline_gen)
    };
}

/// Like [`inline_gen!`], but for generators whose inline asm has been ported to
/// every arch (`$f` exists and is valid on both x86 and aarch64). Use this when
/// registering a builtin with arch-switched asm; `inline_gen!` stays for the
/// x86-only ones.
macro_rules! inline_gen2 {
    ($f:expr) => {
        Box::new($f)
    };
}

// Not linked into the interpreter: the dependency exists so that
// build.rs gets libz-sys's `DEP_Z_ROOT` and links its libz.a into the
// zlib.so it builds from CRuby's ext/zlib (`doc/c_api.md` §3.19).
use libz_sys as _;

mod alloc;
mod ancestry;
pub mod ast;
mod basic_block;
mod builtins;
mod bytecode;
mod bytecodegen;
mod codegen;
mod coverage;
mod environ;
mod executor;
mod ext;
mod fork;
mod globals;
mod gvl;
mod id_table;
mod ivar_ty;
mod machine_stack;
pub(crate) use machine_stack::Deep;
mod native_pool;
mod native_thread;
pub mod parser;
mod poll_flag;
mod preempt;
#[cfg(feature = "prof")]
mod prof;
mod ruby_probe;
mod scheduler;
pub mod tests;
mod value;
mod vm;
mod watchdog;

pub(crate) use crate::codegen::runtime::ProcData;
pub(crate) use bytecode::*;
pub use builtins::encoding::{locale_source_encoding_name, program_argument_string};
pub use builtins::kernel::define_loop_mode_builtins;
pub use bytecodegen::bytecode_compile_script;
#[cfg(target_arch = "x86_64")]
pub(crate) use codegen::jitgen::JitContext;
pub use executor::Executor;
pub use executor::frame_leak_stats;
pub use executor::install_panic_hook;
pub use executor::fill_closed_std_fds;
pub use executor::terminate_with_signal;
pub use globals::OBJECT_CLASS;
pub use globals::set_cli_flag_gvars;
pub use globals::{load_file, read_source_file};
pub use globals::{Globals, MonorubyErr, MonorubyErrKind};
pub use value::*;

use executor::*;
pub use frame::Lfp;
use fxhash::FxHashMap as HashMap;
use fxhash::FxHashSet as HashSet;
use globals::*;
pub use id_table::{IdentId, IdentName};
use monoruby_attr::*;

const STRING_INLINE_CAP: usize = 32;
/// Ruby-frame stack budget for the *primary* executor context, which runs
/// on the host thread's native stack (process main thread: 8 MiB by
/// default; kernel threads: 8 MiB; Rust test-harness worker threads:
/// 2 MiB). A monoruby frame is larger than a CRuby VM frame: 3 MiB gives
/// a recursion through a block (`[1].map { f(n - 1) }`) about the depth
/// CRuby's 1 MiB VM stack does, and a plain one more (#2516). The budget
/// never reaches into the last `NATIVE_STACK_HEADROOM` of the native
/// stack (see `Executor::init_stack_limit`).
const MAIN_STACK_SIZE: usize = 3 * 1024 * 1024;
/// What the primary context leaves of its native stack below the deepest
/// Ruby frame, for the Rust frames of builtins running beneath it (and
/// the raise of the `SystemStackError` itself).
const NATIVE_STACK_HEADROOM: usize = 1024 * 1024;
/// Ruby-frame stack budget for fiber contexts, whose stacks are fixed
/// 1 MiB mappings (`FIBER_STACK_SIZE`) with a guard page at the bottom.
/// 256 KiB lets a fiber recurse a little deeper than CRuby's does (its
/// 128 KiB VM stack holds smaller frames: a plain call 1,360 deep there,
/// about 1,600 here) and leaves ~768 KiB below the limit for the Rust
/// frames of whatever runs beneath the deepest Ruby frame. That is not
/// a spare: lowering a required file's syntax tree takes several hundred
/// KiB, and with the 192 KiB a fiber had before, a `require`, an `eval`
/// or the first use of an autoloaded class inside one ran into the guard
/// page (#2741).
const FIBER_STACK_BUDGET: usize = 256 * 1024;
/// The size of a fiber's stack, guard page included. The Ruby frames of
/// a fiber get the top `FIBER_STACK_BUDGET` of it, the Rust frames
/// beneath them the rest. Only the pages a fiber touches become
/// resident, so the size costs address space, not memory: a fiber
/// suspended in a shallow frame holds 4 KB of it at any size. Under
/// 2 MiB, so that no transparent huge page can back one, and a power of
/// two: a stack is mapped at a multiple of it, which is how
/// `machine_stack` finds the bottom of the one it is called on.
const FIBER_STACK_SIZE: usize = 1024 * 1024;
const CONTINUATION_FRAME_SIZE: usize = 16;
/// How much of a JIT frame's recorded `total` sits *above* its local area:
/// the continuation frame plus the 16 bytes of iseq bookkeeping that
/// `ISeqInfo::stack_offset` adds on top of the `FnInitInfo::stack_offset`
/// the VM's `init_method` actually reserves. So a frame's local area is
/// `total - PROLOGUE_OVERHEAD` — what `AsmInst::Init` reserves, and the depth
/// the loop-JIT entry pins `sp`/`rsp` to.
const PROLOGUE_OVERHEAD: usize = CONTINUATION_FRAME_SIZE + 16;

type RubyMap<K, V> = rubymap::RubyMap<K, V, Executor, Globals, MonorubyErr>;
type RubySet<T> = rubymap::RubySet<T, Executor, Globals, MonorubyErr, fxhash::FxBuildHasher>;
pub use rubymap::{RubyEql, RubyHash, RubySymEql, RubySymHash};
