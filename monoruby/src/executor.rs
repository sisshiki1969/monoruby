use super::*;

mod block;
pub(crate) mod class_context;
mod constants;
mod definition;
mod error;
mod fiber;
pub mod format;
pub mod frame;
pub mod inline;
mod invoke;
pub mod op;
mod require;
mod script;
mod svar;
mod warning;
pub(crate) use class_context::{DefinitionContext, ScopeWord};
pub use codegen::*;
pub use frame::*;
pub use op::*;
pub(crate) use warning::MethodChange;

use crate::ast::{Loc, SourceInfoRef};

pub type Result<T> = std::result::Result<T, MonorubyErr>;
pub type BuiltinFn = extern "C" fn(&mut Executor, &mut Globals, Lfp, BytecodePtr) -> Option<Value>;

/// Install a process-wide panic hook that prepends a "monoruby internal
/// error" banner to the default Rust panic message before the unwind
/// reaches an `extern "C"` boundary and aborts the process. The hook is
/// chained after the previous one, so the standard Rust panic message
/// (file:line + message + backtrace hint) is still emitted.
///
/// We don't catch panics inside builtins anymore: they'd have to unwind
/// back through JIT-assembled frames (which carry no unwind info), so
/// the unwinder would abort anyway. A single hook here is the one place
/// panics are surfaced — caller-visible diagnostics, then abort.
/// Bitmask (bit N = fd N) of the std fds that were CLOSED when this
/// process started, sampled by [`record_closed_std_fds`] before Rust's
/// runtime could paper over them. `0` when that constructor did not run
/// (an unsupported target, or the lib used outside the binary).
static STD_FDS_CLOSED_AT_START: std::sync::atomic::AtomicU8 = std::sync::atomic::AtomicU8::new(0);

/// Sample which of fds 0/1/2 arrived closed, as a pre-`main` constructor.
///
/// This has to run before `std::rt::init`, which "sanitizes" closed std
/// fds by opening `/dev/null` O_RDWR on them — after that, a closed-at-exec
/// stdout is indistinguishable from a genuine `1<>/dev/null` redirect, and
/// guessing from that signature poisoned real ones (`subprocess.DEVNULL`
/// opens `/dev/null` read-write, and so does a shell's `<>`). ELF
/// `.init_array` / Mach-O `__mod_init_func` entries run from the dynamic
/// loader, i.e. ahead of any Rust runtime setup.
#[cfg(any(target_os = "linux", target_os = "macos"))]
extern "C" fn record_closed_std_fds() {
    let mut mask = 0u8;
    for fd in 0..3 {
        // SAFETY: `fcntl(F_GETFD)` on a std fd number; touches no memory.
        // Nothing here allocates or needs the Rust runtime, which has not
        // started yet.
        let closed = unsafe { libc::fcntl(fd, libc::F_GETFD) } == -1
            && std::io::Error::last_os_error().raw_os_error() == Some(libc::EBADF);
        if closed {
            mask |= 1 << fd;
        }
    }
    STD_FDS_CLOSED_AT_START.store(mask, std::sync::atomic::Ordering::Relaxed);
}

#[cfg(any(target_os = "linux", target_os = "macos"))]
#[used]
#[cfg_attr(target_os = "linux", unsafe(link_section = ".init_array"))]
#[cfg_attr(target_os = "macos", unsafe(link_section = "__DATA,__mod_init_func"))]
static RECORD_CLOSED_STD_FDS: extern "C" fn() = record_closed_std_fds;

/// Normalize std fds (0/1/2) that arrived CLOSED at exec, CRuby-style
/// (`fill_standard_fds`): stdin gets `/dev/null` (read-only), while a
/// missing stdout/stderr becomes the WRITE end of a pipe whose read end
/// is closed — so a user write raises `Errno::EPIPE` instead of silently
/// landing in whatever file the interpreter opened onto the freed slot.
///
/// "Arrived closed" is what [`record_closed_std_fds`] saw before Rust's
/// runtime reopened those slots on `/dev/null`; an fd closed after that
/// (a caller of this function, its own test) is caught live. An fd that
/// is *open* on `/dev/null` is left alone whatever its access mode — it
/// is a redirection the caller asked for.
pub fn fill_closed_std_fds() {
    let at_start = STD_FDS_CLOSED_AT_START.load(std::sync::atomic::Ordering::Relaxed);
    // SAFETY: plain fcntl/open/pipe/dup2 syscalls on our own fds.
    unsafe {
        for fd in 0..3 {
            let closed = (at_start & (1 << fd)) != 0
                || (libc::fcntl(fd, libc::F_GETFD) == -1
                    && std::io::Error::last_os_error().raw_os_error() == Some(libc::EBADF));
            if !closed {
                continue;
            }
            if fd == 0 {
                let devnull = c"/dev/null";
                let got = libc::open(devnull.as_ptr(), libc::O_RDONLY);
                if got >= 0 && got != fd {
                    libc::dup2(got, fd);
                    libc::close(got);
                }
            } else {
                let mut fds: [libc::c_int; 2] = [0; 2];
                if libc::pipe(fds.as_mut_ptr()) == 0 {
                    libc::close(fds[0]);
                    if fds[1] != fd {
                        libc::dup2(fds[1], fd);
                        libc::close(fds[1]);
                    }
                }
            }
        }
    }
}

pub fn install_panic_hook() {
    let prev = std::panic::take_hook();
    std::panic::set_hook(Box::new(move |info| {
        eprintln!("monoruby: Rust panic — this is a bug, please report it.");
        prev(info);
        // Aborts the process, unless a JIT compile entry catches it.
        eprintln!("{}", crate::codegen::panic_outcome());
    }));
}

/// Terminate the process *as if killed by* `signo`, so the parent
/// observes a signal death (`$?.signaled?` / `termsig`), matching what
/// CRuby does when a `SignalException` goes uncaught: restore the OS
/// default disposition, unblock the signal, and deliver it to self.
/// The trailing `exit(1)` is unreachable for genuinely fatal signals
/// and only runs if the kernel declined to terminate us (defensive).
pub fn terminate_with_signal(signo: i32) -> ! {
    // A process the kernel kills never reaches the profiling runtime's
    // exit hook: the path that leads to this signal death is otherwise
    // invisible to coverage.
    crate::fork::flush_coverage_profile();
    unsafe {
        // SAFETY: plain POSIX calls on this process; `signo` came from the
        // signal table / a validated SignalException, so it is a real signal.
        libc::signal(signo, libc::SIG_DFL);
        let mut set: libc::sigset_t = std::mem::zeroed();
        libc::sigemptyset(&mut set);
        libc::sigaddset(&mut set, signo);
        libc::sigprocmask(libc::SIG_UNBLOCK, &set, std::ptr::null_mut());
        libc::kill(libc::getpid(), signo);
    }
    std::process::exit(1);
}

/// Runtime helper for a binary operator's generic (non-fast-path) dispatch.
/// The trailing `is_func_call` carries the call site's func-call flag
/// (`recv` is the literal `self` slot / a visibility-bypassing send) so the
/// method-visibility fallback matches CRuby: a private operator is callable
/// only from a func-call site. The VM generic path computes it from the lhs
/// slot (== 0) and the JIT passes the call site's compile-time constant.
pub type BinaryOpFn =
    extern "C" fn(&mut Executor, &mut Globals, Value, Value, bool) -> Option<Value>;
#[cfg(target_arch = "x86_64")]
pub type UnaryOpFn = extern "C" fn(&mut Executor, &mut Globals, Value, bool) -> Option<Value>;

pub(crate) const RSP_LOCAL_FRAME: i32 = 40;
pub(crate) const RSP_CFP: i32 = 24;
/// The tag of a call-site pc saved in a cont frame by a *leaf call from a
/// frameless body* (`AsmInst::ContFramePc::window`): the pc belongs to the
/// iseq named in the pad slot beside it, not to the caller frame's. An
/// untagged pc is 8-aligned.
pub(crate) const LEAF_CALL_PC_TAG: u64 = 1;
pub(crate) const BP_CFP: i32 = 8;

// Control frame offsets
pub(crate) const CFP_LFP: i32 = 8;

// Local frame offsets
pub(crate) const LFP_OUTER: i32 = 0;
/// Meta 8bytes
pub(crate) const LFP_META: i32 = 8;
/// Meta::Regnum 2bytes
pub(crate) const LFP_REGNUM: i32 = LFP_META - META_REGNUM as i32;
/// Meta::FuncId 4bytes
pub(crate) const LFP_FUNCID: i32 = LFP_META + META_FUNCID as i32;
/// Special variables (frame-local `$~`, planned `$_`).
///
/// CRuby's `vm_svar` lives on the LEP (= the method-introducing
/// frame's local environment); blocks and `Proc.new`-style closures
/// share their lexical parent's slot. monoruby mirrors this by
/// resolving `$~` (and the BACK_REF / NTH_REF family derived from it)
/// through the outer chain to the LEP's `LFP_SVAR`. Stored as a raw
/// `u64`: `0` means "no special variables set in this scope yet"
/// (the lazy-allocation sentinel); any non-zero value is a 2-element
/// `Array` `Value` container `[$~, $_]` (see `SVAR_BACKREF` /
/// `SVAR_LASTLINE`).
pub(crate) const LFP_SVAR: i32 = 16;
pub(crate) const LFP_BLOCK: i32 = 24;
pub(crate) const LFP_SELF: i32 = 32;
pub const LFP_ARG0: i32 = LFP_SELF + 8;

/// Index of `$~` (the MatchData backref) inside the `LFP_SVAR`
/// container Array.
const SVAR_BACKREF: usize = 0;
/// Index of `$_` (the last line read by `gets` / `readline`) inside
/// the `LFP_SVAR` container Array.
const SVAR_LASTLINE: usize = 1;
/// Index of the frame's `ScopeWord` inside the `LFP_SVAR` container
/// Array, for a frame that has both (the Array ends before it otherwise).
const SVAR_SCOPE: usize = 2;
/// Index of the method entry the frame was dispatched through, an Array
/// that `super` in a block of the method reads once the frame is no longer
/// on the stack (`Lfp::set_super_entry`).
const SVAR_SUPER: usize = 3;
/// Index of the name the frame's method was called by, a Symbol, where that
/// is not the method's own: what `__callee__` in a block of the method
/// answers once the frame is no longer on the stack
/// (`Lfp::set_callee_name`).
const SVAR_CALLEE: usize = 4;

pub(crate) const EXECUTOR_CFP: i64 = std::mem::offset_of!(Executor, cfp) as _;
pub(crate) const EXECUTOR_RSP_SAVE: i64 = std::mem::offset_of!(Executor, rsp_save) as _;
pub(crate) const EXECUTOR_DEFERRED_TOP: i64 = std::mem::offset_of!(Executor, deferred_top_lfp) as _;
/// `$!`. A plain `Value` field, so the JIT reads it with one load instead
/// of the generic hooked-global runtime call — see `AsmInst::LoadErrinfo`.
pub(crate) const EXECUTOR_ERRINFO: i64 = std::mem::offset_of!(Executor, errinfo) as _;
pub(crate) const EXECUTOR_PARENT_FIBER: i64 = std::mem::offset_of!(Executor, parent_fiber) as _;
/// The pc of the `Fiber.yield` compiled code ran in line — see the
/// `yield_pc` field.
pub(crate) const EXECUTOR_YIELD_PC: i64 = std::mem::offset_of!(Executor, yield_pc) as _;
pub(crate) const EXECUTOR_STACK_LIMIT: i64 = std::mem::offset_of!(Executor, stack_limit) as _;
/// The pc of the binary operator whose generic helper is being called —
/// see the `site_pc` field.
pub(crate) const EXECUTOR_METHOD_MISSING_CALL: i64 =
    std::mem::offset_of!(Executor, method_missing_call) as _;
pub(crate) const EXECUTOR_SITE_PC: i64 = std::mem::offset_of!(Executor, site_pc) as _;
pub(crate) const EXECUTOR_BLOCK_SCOPE: i64 = std::mem::offset_of!(Executor, block_scope) as _;
/// The compiled frame inside a frameless runtime helper — see the
/// `jit_helper_cfp` field.
pub(crate) const EXECUTOR_JIT_HELPER_CFP: i64 = std::mem::offset_of!(Executor, jit_helper_cfp) as _;
/// Scratch words a deopt trampoline fills in before branching to its
/// (deduplicated) handler — see `codegen::jitgen::deopt_log`.
#[cfg(feature = "deopt")]
pub(crate) const EXECUTOR_DEOPT_CAUSE: i64 = std::mem::offset_of!(Executor, deopt_cause_bits) as _;
#[cfg(feature = "deopt")]
pub(crate) const EXECUTOR_DEOPT_SITE: i64 = std::mem::offset_of!(Executor, deopt_site) as _;

///
/// Bytecode interpreter.
///
/// What a method_missing dispatch says of the call that failed — see
/// `Executor::method_missing_call`. One word, which compiled code writes
/// with one store ([`Self::plain_word`]).
///
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
#[repr(C, align(4))]
pub(crate) struct MethodMissingCall {
    style: MethodMissingStyle,
    /// `Executor::method_missing_refinements` is this dispatch's.
    refined: bool,
}

impl MethodMissingCall {
    /// The 32-bit image (little-endian) of a call written as *style* that
    /// consulted no refinement.
    pub(crate) const fn plain_word(style: MethodMissingStyle) -> u32 {
        style as u8 as u32
    }
}

///
/// How a call that fell through to method_missing was spelled — see
/// `Executor::method_missing_call`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
#[repr(u8)]
pub(crate) enum MethodMissingStyle {
    /// Ordinary call (`foo()`, `x.foo`).
    #[default]
    Plain,
    /// Variable call: bare identifier with no receiver/args/parens.
    VCall,
    /// A `super` call that found no superclass method.
    Super,
    /// A function call — no receiver, or `self` written as one
    /// (`foo()`, `self.foo`, `send(:foo)`): the call could have reached
    /// a private method, which is what `NoMethodError#private_call?`
    /// reports (CRuby's `MISSING_FCALL`).
    FCall,
}

/// Where a definition hook (`method_added`, `const_added`, ...) was
/// triggered from, for `caller_locations` inside the hook: an unresolved
/// source location, or a file and line already known at compile time.
#[derive(Clone, Debug)]
pub(crate) enum HookSite {
    Loc(SourceInfoRef, Loc),
    Line(SourceInfoRef, i64),
}

impl HookSite {
    /// The site's line, when it lies in `source` (the frame the backtrace
    /// walk could not resolve).
    pub(crate) fn line_in(&self, source: &SourceInfoRef) -> Option<i64> {
        match self {
            HookSite::Loc(site, loc) => (crate::globals::display_path(site)
                == crate::globals::display_path(source))
            .then(|| site.get_line(loc)),
            HookSite::Line(site, line) => (site.path == source.path).then_some(*line),
        }
    }
}

/// Something to remember about a call into C until it returns
/// (`Executor::callback_notes`).
#[derive(Debug)]
pub(crate) enum CallbackNote {
    /// What a Ruby callable raised (or threw, or broke out with) while the
    /// C code was calling it through a function pointer (a
    /// `Fiddle::Closure`). The C frames in between cannot be unwound, so
    /// the error waits here for the call to return, which raises it.
    Error(MonorubyErr),
    /// The number given to the call when C code asked for the context to
    /// call Ruby through (`builtins::fiddle::callback_context`).
    Serial(u64),
    /// What C code wants run when the call returns
    /// (`builtins::fiddle::on_foreign_return`).
    Return(unsafe extern "C" fn(*mut std::ffi::c_void), *mut std::ffi::c_void),
}

/// Where a match about to be saved as `$~` came from: the Regexp that
/// found it, or a substring search for a String pattern (`"abc".sub("b",
/// "x")`), which CRuby records without a Regexp.
#[derive(Debug, Clone, Copy)]
pub enum MatchOrigin {
    Regexp(Value),
    Substring,
}

impl MatchOrigin {
    /// The origin of a match for `pattern`, the pattern argument of a
    /// `String` method: itself when it is a Regexp, a substring search
    /// for a String (or anything `to_str` turned into one).
    pub(crate) fn of(pattern: Value) -> Self {
        if pattern.is_regex().is_some() {
            MatchOrigin::Regexp(pattern)
        } else {
            MatchOrigin::Substring
        }
    }
}

#[derive(Debug)]
#[repr(C)]
pub struct Executor {
    /// control frame pointer.
    cfp: Option<Cfp>,
    /// rsp save area.
    ///
    /// - 0: created
    /// - -1: terminated
    /// - other: suspended
    rsp_save: Option<std::ptr::NonNull<u8>>,
    parent_fiber: Option<std::ptr::NonNull<Executor>>,
    stack_limit: usize,
    /// A fiber's own stack, `[lo, hi)` without its guard page (0: not a
    /// fiber, or not started): the profiler reads frames there without
    /// probing.
    #[cfg(feature = "prof")]
    pub(crate) prof_stack: (usize, usize),
    /// The pc of the instruction a runtime helper is computing, written
    /// by the VM and by JIT code just before they call one: an operator's
    /// generic helper (`executor::op::cmp_eq_values`, `add_values`,
    /// `neg_value`, …), `[]` / `[]=` (`runtime::get_index` /
    /// `set_index`), `"lit".freeze`, string and regexp interpolation,
    /// `when *list`, a splat (`to_a`), a multiple assignment (`expand_array`),
    /// `alias` and `undef`. A helper that calls a method has the
    /// invoker ([`Self::at_site`]) put it where a send would have put the
    /// call site's pc: in the callee's cont-frame slot
    /// ([`Cfp::caller_pc_slot`]), for backtraces and `caller` to read the
    /// instruction's line from.
    ///
    /// Valid only on entry to such a helper — nothing clears it, and
    /// whatever the helper calls may run another operator. A stale value
    /// is harmless to the readers, which check the pc against the
    /// bytecode of the frame they attribute it to.
    site_pc: usize,
    /// The cfp of the compiled frame whose code is inside a call to a
    /// frameless runtime helper that may run Ruby (a generic operator, a
    /// Hash literal, string interpolation, ...), or 0. Compiled code sets
    /// it before such a call and clears it after; the Rust paths a helper
    /// runs Ruby code through (`invoke_func`, the block invokers) put
    /// the value back when that code returns, since compiled code it ran
    /// cleared it. So it names the innermost such frame. A capture (`binding` / `eval`) that
    /// reaches this frame in place cannot convert it through a call site
    /// (the helper is no registered site): it gives the instruction back to
    /// the interpreter instead (`runtime::convert_frame_for_capture`).
    pub(crate) jit_helper_cfp: usize,
    /// Set while a helper is about to call a method for its operator:
    /// the next method invocation takes [`Self::site_pc`] as its call
    /// site. See [`Self::at_site`].
    armed_site: bool,
    /// The frame that is inside a safepoint poll of its own, with the pc
    /// of the poll's instruction ([`poll`]): where that frame is, for a
    /// backtrace another thread takes of this one while it waits there
    /// ([`Self::polling_pc`]).
    polling: Option<(Cfp, u64)>,
    /// Raw bits of the operand the deopting guard was looking at, stored
    /// by its trampoline before the write-back can clobber the register.
    ///
    /// Deliberately a `u64` and not a `Value`: a `DeoptCause::Raw` or
    /// `Float` cause puts non-`Value` bits here, and the GC must never
    /// trace this word — nothing may stay alive merely because a dead
    /// guard once looked at it. Reading it is safe because the log runs
    /// before the write-back, hence before any collection.
    #[cfg(feature = "deopt")]
    deopt_cause_bits: u64,
    /// Index into the trampoline registry, identifying *which* branch
    /// entered the handler. `u32::MAX` means "no trampoline ran" — a
    /// handler entered some other way (an evict resumed through a patched
    /// return address) reports an unknown site rather than a stale one.
    #[cfg(feature = "deopt")]
    deopt_site: u32,
    /// The definition scope (`ScopeWord`, as its Value) that the
    /// with-self block invoker gives the frame it builds: an argument of
    /// that invoker, set by `invoke_block_with_self` for each call.
    block_scope: Value,
    /// The origin of the match being saved, held here only while the
    /// `save_capture_*` call that received it allocates the
    /// `MatchData`: a Regexp built for the call (`"a".match("b")`) has
    /// no other root at that point. All per-match state (`$~`, `$&`,
    /// `$'`, `` $` ``, `$1`..`$N`) lives frame-locally on the LEP.
    sp_match_regex: Option<MatchOrigin>,
    /// In-flight haystack stash: regex-matching entry points that know
    /// the *subject String Value* (e.g. `String#match`, `Regexp#match`,
    /// `String#gsub`) record it here so MatchData / `$~` construction
    /// can snapshot the haystack as a zero-copy shared substring
    /// instead of copying the bytes. Consumers verify by pointer
    /// containment (`resolve_haystack`) that the `&str` they hold
    /// actually borrows from this Value's buffer, so a stale stash can
    /// never mis-attribute a haystack — it only falls back to copying.
    sp_match_haystack: Option<Value>,
    /// The LEP this execution context treats as *its own* svar scope
    /// (CRuby's `ec->root_lep`).
    ///
    /// A thread / fiber body runs a block whose LEP belongs to
    /// the frame that *created* it — resolving `$~` / `$_` through
    /// that LEP would share the spawner's container and leak matches
    /// in both directions. CRuby sidesteps this by recording the
    /// started proc's LEP here and, whenever an svar lookup lands on
    /// exactly that LEP, using the context-owned [`root_svar`] instead
    /// of the frame slot. Inner method frames are unaffected: they own
    /// their own LEP, so they keep resolving frame-locally.
    ///
    /// `None` for the main thread (everything resolves frame-locally,
    /// which is already correct as no other context shares its
    /// frames) and for fibers that must stay *shared* with their
    /// creator — see `FiberInner::svar_isolated` for why the
    /// enumerator internals rely on that.
    ///
    /// [`root_svar`]: Self::root_svar
    root_lep: Option<Lfp>,
    /// The svar container (`[$~, $_]` Array) owned by this execution
    /// context, used in place of the frame slot when a lookup resolves
    /// to [`root_lep`]. Lazily created on first write, exactly like
    /// the per-frame containers.
    ///
    /// [`root_lep`]: Self::root_lep
    root_svar: Option<Value>,
    /// Stack of `break` barriers: the CFP at each synchronous
    /// thread-body invocation (`Thread#__invoke_body`). A `break`
    /// escaping a block must not resolve its defining frame *across*
    /// such a boundary — the body runs on the spawning code's machine
    /// stack, but semantically it is another thread's stack (CRuby:
    /// break in a thread body is an immediate LocalJumpError).
    break_barriers: Vec<Cfp>,
    /// The `(parent, name)` of a constant just created by the `class` /
    /// `module` keyword, waiting for its source location.
    ///
    /// `define_class` runs *before* the body's frame exists, so the only
    /// location it can see is the enclosing frame's — the line of the
    /// surrounding `module`, not of this `class Foo`. The body's own
    /// iseq does carry the right line, and `enter_classdef` (which runs
    /// immediately after, on every arch and in both tiers) has it, so
    /// the location is recorded there.
    pending_const_loc: Option<(ClassId, IdentId)>,
    /// Set for the single `require` an autoload trigger dispatches, and
    /// taken by that `require` on entry. It tells the two kinds of load
    /// of the same file apart: a *direct* `require` consumes every
    /// autoload registered for it, while an autoload-triggered one
    /// leaves the other constants' registrations alone — `autoload?`
    /// keeps answering the path for them and a later reference loads
    /// the file again. See `Executor::require`.
    autoload_require: bool,
    /// The constant site `find_constant` is resolving, innermost. A
    /// warning raised while the reference is resolved (an autoload whose
    /// file did not define the constant) reports the line of that
    /// reference, and nothing else a callee can reach says which
    /// instruction of the frame is running.
    const_read_site: Option<ConstSiteId>,
    /// The instruction whose protocol is running, innermost, as the frame
    /// that wrote it and the instruction's pc: an `&obj` block argument
    /// being converted, or a `defined?(recv.m)` asking `respond_to?`. A
    /// warning the protocol raises (a one-parameter `respond_to?`, #2446,
    /// #1802) reports that line: like a constant reference, the protocol
    /// runs before any call stores a pc where a callee can read it.
    protocol_site: Option<(Lfp, BytecodePtr)>,
    /// How many times a constant reference has fallen back to
    /// `const_missing` on this thread (`ruby_vm_const_missing_count`). A
    /// resolution during which it moved is not cached.
    pub(crate) const_missing_count: u64,
    /// The encoding of the feature String the `require` / `load` about
    /// to run was given, which decides the encoding of the loaded file's
    /// path String in CRuby, and of its backtrace lines with it (#2090;
    /// see `Globals::expanded_path_encoding`). Set by the builtins,
    /// consumed by the next `require` / `load`.
    pub(crate) feature_encoding: Option<crate::value::Encoding>,
    /// Stack of definition sites (source, `Loc`) for the
    /// `method_added` / `singleton_method_added` / `const_added` hooks
    /// currently running.
    ///
    /// A hook is dispatched from Rust through the invoker, which does
    /// not write a caller pc into the new frame's cont slot — so
    /// `caller_locations` inside the hook cannot recover the line of the
    /// `def` / definition that triggered it and would report the
    /// enclosing body's own line instead. The backtrace walk consults
    /// this for the first frame whose pc it cannot resolve, which is
    /// exactly that invoker boundary.
    ///
    /// The site is kept unresolved (an `Rc` clone and two `usize`s)
    /// rather than as a formatted path and line: a site is pushed for
    /// *every* `def` executed but is only ever read by
    /// `caller_locations`, so resolving it eagerly charged the file/line
    /// lookup to every definition in the program.
    hook_sites: Vec<HookSite>,
    temp_stack: Vec<Value>,
    /// How the method_missing dispatch currently being set up was
    /// called. Consumed (read-and-cleared) by the default
    /// `BasicObject#method_missing`, which raises NameError for a
    /// vcall, the super-flavored NoMethodError for a failed `super`,
    /// and a plain NoMethodError otherwise — mirroring CRuby's
    /// call-status flags. Every method_missing dispatch site
    /// overwrites it, so it never carries stale state into a later
    /// dispatch.
    method_missing_call: MethodMissingCall,
    /// The name of the failed call and the refinements it was looked up
    /// under, valid while `method_missing_call` says so (`refined`): the
    /// default `method_missing` words a refused private / protected call
    /// by looking the name up again, which has to find the method the
    /// call found — one a refinement of that scope supplies too (#2907).
    /// The name is there
    /// because a `method_missing` that answers leaves this unconsumed:
    /// a later `send(:method_missing, :other)` is then no call of that
    /// scope.
    method_missing_refinements: (IdentId, RefinementSetId),
    /// The method currently being dispatched through an *invoker* (`send`,
    /// `Method#call`, a Rust-side `invoke_method_*`), i.e. a call that may
    /// leave no callsite PC in the callee's cont-frame slot, and the frame
    /// it was dispatched from. `super` needs the method entry its frame
    /// was called through (`runtime::method_position`); it normally tells
    /// it from that slot, and from this when the slot is not a callsite.
    ///
    /// Noted by the general dispatches by name (`invoke_func_named`), and
    /// where the function says more than its name does: for a
    /// `define_method` whoever calls it (`invoke_func`: each has a
    /// function of its own, while the frame runs the block's, which
    /// several may share), and for a Method object
    /// (`invoke_method_object_func`), which need not be what its name
    /// finds in the receiver's class.
    ///
    /// Saved and restored around each dispatch; `InvokedFunc::outer` leads
    /// to the saved ones. The one that entered a method is the one made
    /// from the frame below the method's, however many a call in the method
    /// has added since (`Thread.new { super() }`: `Thread#initialize`). If
    /// there is none, the innermost may be another method's; the resolution
    /// verifies that the function runs the frame's body before using it.
    invoked_func: Option<InvokedFunc>,
    require_level: usize,
    /// The wrap module of the `load(path, wrap)` whose top level is
    /// running (CRuby's `th->top_wrapper`); `None` outside one and in a
    /// plain `require` / `load` nested in it.
    top_wrapper: Option<Module>,
    /// Identity (`Value::id`) of every `catch` tag whose block is
    /// currently on the stack. `throw` consults this so an
    /// unmatched tag raises a rescuable `UncaughtThrowError`
    /// instead of an uncatchable control-flow error.
    catch_tags: Vec<u64>,
    /// error information.
    exception: Option<MonorubyErr>,
    /// The exception currently being handled — the value of `$!`. CRuby
    /// keeps errinfo per execution context (Fiber), so it lives here
    /// rather than in the process-global gvar table; each Fiber owns its
    /// own `Executor`, which gives `$!` its fiber-local semantics. Ruby
    /// code reads it through the read-only `$!` gvar hook and the VM /
    /// bytecodegen save-restore protocol writes it through the internal
    /// `/errinfo` hook (see `globals/gvar.rs`).
    errinfo: Value,
    /// What `rb_errinfo` answers a C extension: the exception a
    /// `rb_protect` caught, or the one a function of `rb_rescue` /
    /// `rb_ensure` is run for. CRuby has the two in one place
    /// (`ec->errinfo`, under what the `rescue` clauses keep in their
    /// frames); here it is `$!` where no `rescue` clause is running
    /// ([`Self::current_exception`]). A non-local exit the extension
    /// caught is kept here too, boxed (`ext::mr_error_take`), and neither
    /// `rb_errinfo` nor `$!` shows it.
    c_errinfo: Value,
    /// Non-local control-flow errors (`MethodReturn` / `Throw`) that were
    /// temporarily moved out of `exception` so an `ensure` body can run
    /// with an empty error slot, keyed by the LFP of the frame whose
    /// `ensure` deferred them. `EnsureEnd` (`runtime::ensure_end`)
    /// re-raises the entry for its frame if the body finished without
    /// raising a new error. Without this, the in-flight `MethodReturn` /
    /// `Throw` would sit in `exception` across the ensure body and trip
    /// the `assert_eq!(self.exception, None)` guard in `set_error` the
    /// moment the body raised anything. At most one entry exists per
    /// frame (a fresh deferral for a frame that already has one means the
    /// previous inner-ensure unwind was bypassed and is abandoned).
    deferred_unwind: Vec<(Lfp, MonorubyErr)>,
    ///
    /// Mirror of `deferred_unwind.last()`'s frame, kept in a plain
    /// 8-byte word (`None` == 0) so the `Ret` paths — the VM opcode and
    /// the JIT epilogue of a handler-carrying iseq — can test "does the
    /// returning frame own a parked deferral?" with one load + compare
    /// instead of touching the `Vec`. Re-synced by every mutation of
    /// `deferred_unwind` (issue #1186: a deferral must not outlive its
    /// frame — a frame that returns without raising discards its own).
    ///
    deferred_top_lfp: Option<Lfp>,
    ///
    /// Pending errors set aside by [`Self::with_pending_error_held`] while
    /// Ruby runs with an empty error slot — a thread body's terminating
    /// exception during its exit hooks (#1880). Marked like `exception`:
    /// the error may be the only reference to its exception object.
    ///
    held_errors: Vec<MonorubyErr>,
    ///
    /// What is remembered about the calls into C this fiber is inside
    /// until they return, each with its call
    /// (`builtins::fiddle::CallbackTarget`, by address). Innermost last.
    /// Marked like `exception`.
    ///
    callback_notes: Vec<(usize, CallbackNote)>,
    ///
    /// The calls into C this fiber is inside (`builtins::fiddle`).
    ///
    pub(crate) callback_scope: crate::builtins::fiddle::CallbackScope,
    /// The `Fiber` object whose body is currently executing on this
    /// `Executor`, or `None` for a thread's root context (which falls back
    /// to the per-thread root Fiber object). Exposed as `Fiber.current` so
    /// that mutex ownership can be tracked per-Fiber, as in CRuby.
    current_fiber: Option<Value>,
    /// The fiber-local variables (`Thread#[]`) of the fiber whose body
    /// runs on this executor — CRuby's `ec->local_storage`. A Hash, made
    /// on first store. Only a fiber's executor (`current_fiber` set) uses
    /// it; a thread's root context keeps its own in
    /// `ThreadInner::root_locals`, where another thread can reach it.
    fiber_locals: Option<Value>,
    /// CRuby's `fiber->resuming_fiber`: the fiber this executor is currently
    /// waiting on inside a `Fiber#resume` call. Forms the "resuming chain"
    /// walked from the thread root to find where a terminating *transferred*
    /// fiber returns control.
    resuming_fiber: Option<std::ptr::NonNull<Executor>>,
    /// Where control goes when this fiber's body terminates (read by
    /// `fiber_on_terminate` from the invoker glue). Recomputed eagerly at
    /// every switch-in: the resumer for a resume, CRuby's
    /// `return_fiber(terminate=true)` for a transfer. Distinct from
    /// `parent_fiber` (CRuby's `prev`), which stays `None` for transferred
    /// fibers so `Fiber.yield` inside them correctly raises FiberError.
    return_to: Option<std::ptr::NonNull<Executor>>,
    /// This fiber is suspended in `Fiber.yield` (CRuby's `yielding` flag).
    /// A yielding fiber can be resumed but not transferred to.
    yielding: bool,
    /// The pc of the last `Fiber.yield` compiled code ran in line, which
    /// pushes no frame to keep it in. Describes this fiber only while it is
    /// `yielding` with a Ruby frame innermost (`Fiber#__suspended_frames`).
    yield_pc: u64,
    /// The `blocking:` flag of this fiber (`Fiber#blocking?`). Root
    /// executors (threads) are blocking; `Fiber.new` defaults to
    /// non-blocking, matching CRuby 3.x.
    fiber_blocking: bool,
    /// This fiber is being killed (`Fiber#kill`): the receiver of its
    /// termination swallows the kill unwind instead of propagating it.
    killed: bool,
    /// The root executor of the thread this fiber belongs to (`None` for a
    /// root executor itself). Start of the resuming-chain walk.
    thread_root: Option<std::ptr::NonNull<Executor>>,
    /// Lazily created `Fiber` object representing this *root* executor
    /// (`Fiber.current` at a thread's root context).
    root_fiber_obj: Option<Value>,
    /// Fiber-storage snapshot inherited from the spawning fiber
    /// (`Thread.new` semantics); consumed when the root Fiber object is
    /// first materialized.
    inherited_storage: Option<Value>,
    /// The value the last switch into this context brought (CRuby's
    /// `fiber->cont.value`): the `resume` / `transfer` arguments, what a
    /// child `Fiber.yield`ed or transferred back, the exception of a
    /// `Fiber#raise`. A body that a kill unwinds to its end hands this to
    /// whoever its termination returns to (`rb_fiber_terminate`), as the
    /// value of the switch that brought it back.
    switch_value: Value,
    /// The events whose hooks are running in this context, innermost
    /// last (`builtins/tracepoint.rs`): more than one only inside a
    /// `TracePoint.allow_reentry` block.
    pub(crate) trace_args: Vec<crate::builtins::tracepoint::TraceArg>,
    /// Set while a `TracePoint` hook runs in this context: no event is
    /// raised from inside one, and the hook's `TracePoint` answers for
    /// the last of [`Self::trace_args`].
    pub(crate) trace_active: bool,
    /// The frame and the instruction trace mode last stepped through in
    /// this context: a loop's `:line` is not raised again when its head
    /// is reached from further down the same frame.
    pub(crate) trace_prev: Option<(Cfp, BytecodePtr)>,
    /// The class / module bodies being run in this context, innermost
    /// last: what `runtime::exit_classdef` needs of the body
    /// `enter_classdef` entered, for `:end`. `None` for a body that
    /// raises no event (`class << obj`).
    pub(crate) classdef_bodies: Vec<Option<(FuncId, Module)>>,
}

impl std::default::Default for Executor {
    fn default() -> Self {
        Self {
            cfp: None,
            rsp_save: None,
            parent_fiber: None,
            stack_limit: 0,
            #[cfg(feature = "prof")]
            prof_stack: (0, 0),
            site_pc: 0,
            jit_helper_cfp: 0,
            armed_site: false,
            polling: None,
            #[cfg(feature = "deopt")]
            deopt_cause_bits: 0,
            #[cfg(feature = "deopt")]
            deopt_site: u32::MAX,
            block_scope: ScopeWord::CLASS_EVAL.as_value(),
            sp_match_regex: None,
            sp_match_haystack: None,
            root_lep: None,
            root_svar: None,
            break_barriers: Vec::new(),
            pending_const_loc: None,
            autoload_require: false,
            feature_encoding: None,
            const_read_site: None,
            protocol_site: None,
            const_missing_count: 0,
            hook_sites: Vec::new(),
            temp_stack: vec![],
            method_missing_call: MethodMissingCall::default(),
            method_missing_refinements: (IdentId::METHOD_MISSING, RefinementSetId::EMPTY),
            invoked_func: None,
            require_level: 0,
            top_wrapper: None,
            catch_tags: vec![],
            exception: None,
            errinfo: Value::nil(),
            c_errinfo: Value::nil(),
            deferred_unwind: vec![],
            deferred_top_lfp: None,
            held_errors: vec![],
            callback_notes: vec![],
            callback_scope: crate::builtins::fiddle::CallbackScope::NONE,
            current_fiber: None,
            fiber_locals: None,
            resuming_fiber: None,
            return_to: None,
            yielding: false,
            yield_pc: 0,
            fiber_blocking: true,
            killed: false,
            switch_value: Value::nil(),
            thread_root: None,
            root_fiber_obj: None,
            inherited_storage: None,
            trace_args: Vec::new(),
            trace_active: false,
            trace_prev: None,
            classdef_bodies: Vec::new(),
        }
    }
}

impl alloc::GC<RValue> for Executor {
    fn mark(&self, alloc: &mut alloc::Allocator<RValue>) {
        self.temp_stack.iter().for_each(|v| v.mark(alloc));
        let mut cfp = self.cfp;
        // Every frame on the chain is a running activation: a captured
        // (heap) one needs its temporaries marked too, which its wrapper
        // leaves out (`Lfp::mark_running`).
        while let Some(inner_cfp) = cfp {
            inner_cfp.lfp().mark_running(alloc);
            cfp = inner_cfp.prev();
        }
        // Pending error: `MonorubyErrKind` variants carry packed Values
        // (`NotMethod`, `Key`) or full `(Value, Lfp)` for non-local
        // returns. See `MonorubyErr::mark`.
        if let Some(err) = &self.exception {
            err.mark(alloc);
        }
        // `$!` — the exception being handled survives as long as this
        // execution context (fiber) does.
        self.errinfo.mark(alloc);
        self.c_errinfo.mark(alloc);
        if let Some(v) = self.fiber_locals {
            v.mark(alloc);
        }
        // The value of the last switch in, handed on if a kill ends the
        // body (`switch_value`).
        //ZZ self.switch_value.mark(alloc);
        // The `Fiber` object this executor is running as (`Fiber.current`).
        if let Some(f) = self.current_fiber {
            f.mark(alloc);
        }
        // The lazily created root Fiber object and the fiber-storage
        // snapshot a spawning fiber handed to this thread.
        if let Some(f) = self.root_fiber_obj {
            f.mark(alloc);
        }
        if let Some(s) = self.inherited_storage {
            s.mark(alloc);
        }
        // Transient per-match roots: live across the MatchData
        // allocation in `store_match`, which can trigger GC.
        if let Some(MatchOrigin::Regexp(v)) = self.sp_match_regex {
            v.mark(alloc);
        }
        if let Some(v) = self.sp_match_haystack {
            v.mark(alloc);
        }
        // The context-owned `$~`/`$_` container (see `root_lep`): held
        // only here, so it needs marking or a thread's / fiber's
        // special variables would be collected while it is parked.
        if let Some(v) = self.root_svar {
            v.mark(alloc);
        }
        // Deferred `MethodReturn` / `Throw` carry packed Values (return
        // value, throw tag/value) and an `Lfp`; keep them alive across
        // the ensure body that suspended them.
        for (lfp, err) in &self.deferred_unwind {
            lfp.mark(alloc);
            err.mark(alloc);
        }
        for err in &self.held_errors {
            err.mark(alloc);
        }
        for (_, note) in &self.callback_notes {
            if let CallbackNote::Error(err) = note {
                err.mark(alloc);
            }
        }
        for arg in &self.trace_args {
            arg.mark(alloc);
        }
    }
}

impl Executor {
    ///
    /// Take the trampoline record left by the deopt branch that is running
    /// now, clearing it so a later handler entered without a trampoline
    /// cannot pick up this one's identity.
    ///
    #[cfg(feature = "deopt")]
    pub(crate) fn take_deopt_site(&mut self) -> Option<(u32, u64)> {
        let id = std::mem::replace(&mut self.deopt_site, u32::MAX);
        (id != u32::MAX).then_some((id, self.deopt_cause_bits))
    }

    pub fn init(globals: &mut Globals, program_name: &str) -> Result<Self> {
        // The script name CRuby takes from the command line: a frozen
        // String in the locale encoding (#2096).
        let mut program_name = Value::string_from_source_bytes(
            program_name.as_bytes(),
            crate::builtins::encoding::locale_encoding(),
        );
        program_name.set_frozen();
        globals.set_gvar(IdentId::get_id("$0"), program_name);
        globals.store.set_program_name(
            program_name.as_rstring_inner().as_bytes(),
            program_name.as_rstring_inner().encoding(),
        );
        // $PROGRAM_NAME is an alias of $0 in Ruby; make them share one entry.
        globals
            .alias_global_variable(IdentId::get_id("$PROGRAM_NAME"), IdentId::get_id("$0"))
            .expect("no trace_var hook is running yet");
        // Capture the original program name for `Process.argv0`: a frozen
        // private copy (later `$0 = ...` assignments must not affect it),
        // stored on the Process module so every call returns the same object.
        if let Some(process_mod) = globals
            .store
            .get_constant_noautoload(OBJECT_CLASS, IdentId::get_id("Process"))
        {
            let mut argv0 = program_name.dup();
            argv0.set_frozen();
            let _ = globals
                .store
                .set_ivar(process_mod, IdentId::get_id("/argv0"), argv0);
        }
        // $VERBOSE default mirrors CRuby: -W0 -> nil (silent), -W1
        // (the default) -> false, -W2 -> true. `$-v` / `$-w` are
        // aliases of $VERBOSE.
        let verbose = match crate::globals::WARNING.load(std::sync::atomic::Ordering::Relaxed) {
            0 => Value::nil(),
            2 => Value::bool(true),
            _ => Value::bool(false),
        };
        globals.set_gvar(IdentId::get_id("$VERBOSE"), verbose);
        globals
            .alias_global_variable(IdentId::get_id("$-v"), IdentId::get_id("$VERBOSE"))
            .expect("no trace_var hook is running yet");
        globals
            .alias_global_variable(IdentId::get_id("$-w"), IdentId::get_id("$VERBOSE"))
            .expect("no trace_var hook is running yet");
        // `$DEBUG` defaults to false (monoruby has no `-d` switch);
        // `$-d` is its alias.
        globals.set_gvar(IdentId::get_id("$DEBUG"), Value::bool(false));
        globals
            .alias_global_variable(IdentId::get_id("$-d"), IdentId::get_id("$DEBUG"))
            .expect("no trace_var hook is running yet");
        // A fresh interpreter must not see thread state left over
        // from a previous interpreter on this OS thread (test harness).
        crate::scheduler::reset();
        let mut executor = Self::default();
        // Bring-up/testing aid (used by the in-progress aarch64 VM port): skip
        // loading startup.rb + gems so a trivial program can exercise the VM
        // core without the full stdlib. No effect unless MONORUBY_SKIP_STARTUP
        // is set in the environment.
        if std::env::var_os("MONORUBY_SKIP_STARTUP").is_none() {
            let path = builtins_dir().join("startup.rb");
            executor.require(globals, &path, false)?;
            // The rubygems boot: `gem_prelude.rb` registers `Gem` as an
            // autoload of "rubygems" (and a `Kernel#gem` stub that boots
            // it), so the vendored rubygems is read only by the first
            // program that reaches for it — a plain script skips its
            // ~8 MB / ~90 ms. `ErrorHighlight` is registered the same
            // way, and loaded by the first error report that uses it,
            // and so is `SyntaxSuggest`.
            if !globals.no_gems {
                let path = builtins_dir().join("gem_prelude.rb");
                executor.require(globals, &path, false)?;
                if globals.no_error_highlight {
                    // The prelude registered the autoload; with the
                    // feature off the constant is not defined at all.
                    globals.remove_constant(OBJECT_CLASS, IdentId::get_id("ErrorHighlight"));
                }
                if globals.no_syntax_suggest {
                    // Likewise for `--disable-syntax_suggest`.
                    globals.remove_constant(OBJECT_CLASS, IdentId::get_id("SyntaxSuggest"));
                }
                // `DidYouMean`, an autoload too, with stand-ins for
                // the methods it gives four exception classes.
                if !globals.no_did_you_mean {
                    let path = builtins_dir().join("did_you_mean_prelude.rb");
                    executor.require(globals, &path, false)?;
                }
            }
            // `Class#new` exists only once class.rb has run; the JIT needs
            // its FuncId to recognise a `Foo.new` site.
            globals.store.record_class_new_fid();
            // Likewise `Array#each`, which array.rb defines.
            globals.store.record_array_each_fid();
            // Likewise `Comparable#==`, which comparable.rb defines.
            globals.store.record_comparable_eq_fid();
            // Likewise, the `Range` methods range.rb defines exist only now.
            crate::builtins::range::init_recv_escape_ruby(globals);
            crate::builtins::array::init_recv_escape_ruby(globals);
            crate::builtins::init_leaf_builtins(globals);
            // The block forms array.rb defines for native methods.
            globals.store.record_block_forms();
        }
        // TOPLEVEL_BINDING: registered as a *lazy* constant — defined
        // (it lists in `Object.constants` and answers `const_defined?`)
        // but not built until something reads it. The first read builds
        // it over the main script's own frame, promoted to the heap
        // (`materialize_toplevel_binding`), which keeps CRuby's
        // semantics: empty while `-r` requires run, then exactly the
        // main script's locals — live, and shared with dynamically-set
        // Binding variables. Building it eagerly instead would force
        // the main script to run *inside* that binding's heap frame,
        // and a heap ("captured") frame disables the loop JIT for the
        // whole top level (`branch_if_captured`) — top-level hot loops
        // then run interpreted. Registered here (not in startup.rb) so
        // no startup locals leak into its scope chain.
        {
            let res = crate::parser::parse_program("", "(toplevel)")?;
            let fid = bytecodegen::bytecode_compile_script(globals, res)?;
            globals.store.set_empty_toplevel_fid(fid);
            globals
                .store
                .set_constant_lazy_toplevel_binding(OBJECT_CLASS, toplevel_binding_id());
        }
        // Clear stale $! that may have been set during startup/gem loading.
        executor.set_errinfo(Value::nil());
        // Same for $~ (and the back-ref family $&/$'/$`/$N derived from
        // it): certain Hash#[]= calls in startup.rb (notably
        // `RbConfig::CONFIG['rubylibprefix'] = ...`) currently set $~
        // as a side effect — a monoruby quirk that does not occur in
        // CRuby. Clearing the capture state before the user script
        // runs keeps `defined?($&)` / `defined?($1)` etc. matching
        // CRuby semantics (covered by `defined_hooked_special_vars`).
        executor.clear_capture_special_variables();
        CODEGEN.with(|codegen| {
            codegen.borrow_mut().startup_flag = true;
        });
        // The builtins have finished defining themselves; from here a
        // definition that lands on a basic op really is a monkey patch.
        globals.store.arm_basic_ops();
        // And for the builtins the C API layer runs without a method
        // call (`Store::builtin_method`).
        globals.store.arm_original_builtins();
        // Likewise for `to_s`: what it resolves to now is what the
        // interpolation shortcuts stand for.
        globals.store.record_builtin_to_s();
        // And for the iterators `Enumerator#with_index` calls directly.
        globals.store.record_enum_direct_sources();
        #[cfg(feature = "profile")]
        globals.clear_stats();
        Ok(executor)
    }

    ///
    /// Set the stack limit of the primary context, which runs on the host
    /// thread's native stack: `MAIN_STACK_SIZE` below the current stack
    /// pointer, but no closer than `NATIVE_STACK_HEADROOM` to the bottom
    /// of the native stack, so that a thread with a small stack (a test
    /// harness worker) still overflows into a `SystemStackError` rather
    /// than into its guard page.
    ///
    /// The executor is where it stays by now: it is also noted as the one
    /// running on this thread (`fiddle::fiber_running`).
    ///
    pub fn init_stack_limit(&mut self, _globals: &Globals) {
        let marker = 0u8;
        let sp = std::hint::black_box(&marker) as *const u8 as usize;
        let mut limit = sp.saturating_sub(MAIN_STACK_SIZE);
        if let Some(bottom) = crate::machine_stack::thread_stack_bottom() {
            limit = limit.max(bottom.saturating_add(NATIVE_STACK_HEADROOM));
        }
        self.stack_limit = limit;
        crate::builtins::fiddle::fiber_running(self);
    }

    ///
    /// Set stack limit to (*rsp* - FIBER_STACK_BUDGET). Used for fiber
    /// contexts, whose 1 MiB stack mappings bound the
    /// budget; the primary context gets the much larger MAIN_STACK_SIZE
    /// via `init_stack_limit`.
    ///
    pub fn set_stack_limit(&mut self, rsp: *mut u8) {
        // SAFETY: rsp is a valid stack pointer, and subtracting FIBER_STACK_BUDGET
        // stays within the allocated stack region.
        let stack_limit = unsafe { rsp.sub(FIBER_STACK_BUDGET) };
        self.stack_limit = stack_limit as usize;
    }

    pub fn cfp(&self) -> Cfp {
        self.cfp.unwrap()
    }

    /// The current control frame, or `None` for a context that has not
    /// pushed one (a thread's root executor before its body runs).
    pub(crate) fn try_cfp(&self) -> Option<Cfp> {
        self.cfp
    }

    pub(crate) unsafe fn get_slot(&self, index: SlotId) -> Option<Value> {
        self.cfp().lfp().register(index)
    }

    pub(crate) fn method_func_id(&self) -> FuncId {
        self.cfp().method_func_id()
    }

    #[inline]
    pub fn temp_len(&self) -> usize {
        self.temp_stack.len()
    }

    #[inline]
    pub fn temp_push(&mut self, val: Value) {
        self.temp_stack.push(val);
    }

    #[inline]
    pub fn temp_clear(&mut self, len: usize) {
        self.temp_stack.truncate(len);
    }

    /// The values pushed from depth `base` up, copied out: a builtin that
    /// collects its result on the temp stack, where it stays rooted while
    /// Ruby runs, builds the result from them once no more Ruby is to run.
    pub(crate) fn temp_values_from(&self, base: usize) -> Vec<Value> {
        self.temp_stack[base..].to_vec()
    }

    /// Push the key and the value of every pair of `hash`, in order, and
    /// answer how many pairs were pushed: a builtin that walks a copy of a
    /// Hash's pairs while Ruby runs keeps the copy here, and reads pair `i`
    /// back with [`Self::temp_pair`].
    pub(crate) fn temp_push_pairs(&mut self, hash: Hashmap) -> usize {
        self.temp_stack.reserve(hash.len() * 2);
        let base = self.temp_stack.len();
        for (k, v) in hash.iter() {
            self.temp_stack.push(k);
            self.temp_stack.push(v);
        }
        (self.temp_stack.len() - base) / 2
    }

    /// Pair `i` of the pairs that [`Self::temp_push_pairs`] pushed from
    /// depth `base`.
    #[inline]
    pub(crate) fn temp_pair(&self, base: usize, i: usize) -> (Value, Value) {
        (self.temp_stack[base + 2 * i], self.temp_stack[base + 2 * i + 1])
    }

    /// Overwrite slot `idx`, one the caller pushed and has not cleared
    /// (see [`Self::temp_at`]). A loop that roots one item at a time keeps
    /// a fixed slot for it rather than pushing and clearing on every turn,
    /// and a scope can push a slot early for a Value made later in it,
    /// when nested scopes opened in between would let go of a plain push.
    #[inline]
    pub fn temp_set(&mut self, idx: usize, val: Value) {
        self.temp_stack[idx] = val;
    }

    pub fn temp_array_new(&mut self, size_hint: impl Into<Option<usize>>) {
        let size_hint = size_hint.into();
        if let Some(size_hint) = size_hint {
            self.temp_stack.push(Value::array_with_capacity(size_hint));
        } else {
            self.temp_stack.push(Value::array_empty());
        }
    }

    #[inline]
    pub fn temp_pop(&mut self) -> Value {
        self.temp_stack.pop().unwrap()
    }

    pub(crate) fn push_catch_tag(&mut self, tag: Value) {
        self.catch_tags.push(tag.id());
    }

    pub(crate) fn pop_catch_tag(&mut self) {
        self.catch_tags.pop();
    }

    pub(crate) fn is_catch_tag_active(&self, tag: Value) -> bool {
        self.catch_tags.contains(&tag.id())
    }

    /// Read a Value previously pushed onto the temp stack. The bit pattern
    /// remains a valid heap pointer as long as the Value is still in the
    /// temp stack (i.e. it has not yet been popped/cleared).
    #[inline]
    pub fn temp_at(&self, idx: usize) -> Value {
        self.temp_stack[idx]
    }

    /// Run `f` with the temp_stack restored to its current depth on exit
    /// (success, error, or panic). This is the canonical RAII helper for
    /// keeping freshly-allocated `Value`s reachable across Ruby callbacks
    /// without touching the global GC enable flag — any `temp_push` /
    /// `temp_array_new` / `temp_array_push` issued through `f` is rolled
    /// back automatically, including paths that early-return via `?`.
    #[inline(always)]
    pub fn with_temp_scope<F, T>(&mut self, f: F) -> T
    where
        F: FnOnce(&mut Executor) -> T,
    {
        struct TempScopeGuard<'a> {
            vm: &'a mut Executor,
            saved: usize,
        }
        impl Drop for TempScopeGuard<'_> {
            fn drop(&mut self) {
                self.vm.temp_clear(self.saved);
            }
        }
        let saved = self.temp_len();
        let guard = TempScopeGuard { vm: self, saved };
        // Reborrow so the guard retains its own &mut for `Drop` while `f`
        // gets exclusive access for the call's duration.
        f(&mut *guard.vm)
    }

    #[inline]
    pub fn temp_array_push(&mut self, v: Value) {
        self.temp_stack.last_mut().unwrap().as_array().push(v);
    }

    #[inline]
    /// `rb_hash_aset` on the Hash on top of the temp stack.
    pub fn temp_hash_aset(&mut self, globals: &mut Globals, k: Value, v: Value) -> Result<()> {
        let mut h = self.temp_stack.last_mut().unwrap().as_hash();
        h.aset(k, v, self, globals)
    }

    #[inline]
    pub fn temp_array_extend_from_slice(&mut self, slice: &[Value]) {
        self.temp_stack
            .last_mut()
            .unwrap()
            .as_array()
            .extend_from_slice(slice);
    }

    pub fn inc_require_level(&mut self) -> usize {
        let level = self.require_level;
        self.require_level += 1;
        level
    }

    pub fn dec_require_level(&mut self) -> usize {
        let level = self.require_level;
        self.require_level -= 1;
        level
    }

    pub fn parent_fiber(&self) -> Option<std::ptr::NonNull<Executor>> {
        self.parent_fiber
    }

    /// The `Fiber` object this executor runs as (`Fiber.current`), or `None`
    /// for a thread's root context.
    pub fn current_fiber(&self) -> Option<Value> {
        self.current_fiber
    }

    /// See [`Executor::fiber_locals`](Self#structfield.fiber_locals).
    pub(crate) fn fiber_locals(&self) -> Option<Value> {
        self.fiber_locals
    }

    pub(crate) fn set_fiber_locals(&mut self, table: Value) {
        self.fiber_locals = Some(table);
    }

    /// Record the `Fiber` object whose body runs on this executor. Set once,
    /// when the fiber is first invoked.
    pub(crate) fn set_current_fiber(&mut self, fiber: Value) {
        self.current_fiber = Some(fiber);
    }

    /// `$&` — the last successful match (derived from the current
    /// LEP's MatchData).
    pub fn sp_last_match(&self) -> Option<Value> {
        let v = self.current_match_data()?;
        let md = v.as_match_data();
        md.at_value(0)
    }

    /// `$\`` — the substring before the last match.
    pub fn sp_pre_match(&self) -> Option<Value> {
        let v = self.current_match_data()?;
        let md = v.as_match_data();
        md.pos(0)?;
        Some(md.pre_match_value())
    }

    /// `$'` — the substring after the last match.
    pub fn sp_post_match(&self) -> Option<Value> {
        let v = self.current_match_data()?;
        let md = v.as_match_data();
        md.pos(0)?;
        Some(md.post_match_value())
    }
}

///
/// Interned name of the `TOPLEVEL_BINDING` constant.
///
fn toplevel_binding_id() -> IdentId {
    IdentId::get_id("TOPLEVEL_BINDING")
}

///
/// Termination hook for the fiber invokers (both architectures): called on
/// the dying fiber's stack right after its body returned (or an activation
/// error left `rax`/`x0` = 0), *before* the glue switches stacks back.
///
/// - Marks the fiber terminated.
/// - Relays a pending error (raise unwind, kill unwind, activation error)
///   from the dying fiber's executor into the return target's executor, so
///   the pending `resume`/`transfer` call on that side can pick it up from
///   its *own* executor — the receiver of a transferred fiber's death is
///   not necessarily the fiber that activated it.
/// - Returns the executor whose saved context the glue must restore: the
///   eagerly maintained `return_to` (falling back to `parent_fiber` for
///   robustness).
///
pub(crate) extern "C" fn fiber_on_terminate(child: &mut Executor) -> *mut Executor {
    child.set_terminated();
    let mut target = child
        .return_to
        .or(child.parent_fiber)
        .expect("terminating fiber has no return target");
    if let Some(mut err) = std::mem::take(&mut child.exception) {
        // Its backtrace is this fiber's stack (#3360).
        err.seal_trace();
        // SAFETY: the return target is suspended (its context saved), so its
        // executor is valid and quiescent; its error slot is empty because a
        // suspended fiber cannot hold an in-flight exception.
        unsafe { target.as_mut().set_error(err) };
    }
    target.as_ptr()
}

/// A dispatch through an invoker (`Executor::invoked_func`).
#[derive(Debug, Clone, Copy)]
pub(crate) struct InvokedFunc {
    pub func_id: FuncId,
    /// The frame it was made from.
    pub from: Option<Cfp>,
    /// The name it called, if noted.
    pub name: Option<IdentId>,
    /// For a call through a Method object: where in the ancestor chain of
    /// the receiver's class the method was found.
    pub place: Option<MethodPlace>,
    /// The dispatch noted before this one, still on the stack: the local of
    /// the function that noted this one, where it saved the other.
    outer: Option<std::ptr::NonNull<InvokedFunc>>,
}

#[derive(Clone, Copy)]
#[repr(transparent)]
pub struct BlockHandler(Value);

impl std::fmt::Debug for BlockHandler {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        if let Some((fid, outer)) = self.try_proxy() {
            write!(f, "fn:{:?} outer:{outer}", fid)
        } else if let Some(proc) = self.try_proc() {
            write!(f, "proc:{:?}", proc)
        } else {
            write!(f, "unknown handler {:016x}", self.0.id())
        }
    }
}

impl BlockHandler {
    pub fn new(val: Value) -> Self {
        Self(val)
    }

    pub fn get(self) -> Value {
        self.0
    }

    pub fn func_id(&self) -> FuncId {
        if let Some((fid, _)) = self.try_proxy() {
            fid
        } else if let Some(proc) = self.try_proc() {
            proc.func_id()
        } else {
            unimplemented!()
        }
    }

    pub fn from_caller(func_id: FuncId) -> Self {
        let block_handler = ((u32::from(func_id) as i64) << 16) + 1;
        let bh = Value::integer(block_handler);
        Self::new(bh)
    }

    pub fn from_current(func_id: FuncId) -> Self {
        let block_handler = (u32::from(func_id) as i64) << 16;
        let bh = Value::integer(block_handler);
        Self::new(bh)
    }

    /// A proxy handler for the block `func_id`, whose home frame is
    /// `depth` control frames back from the frame the handler is given to.
    pub fn from_proxy(func_id: FuncId, depth: u16) -> Self {
        let block_handler = ((u32::from(func_id) as i64) << 16) + depth as i64;
        Self::new(Value::integer(block_handler))
    }

    pub fn try_proxy(&self) -> Option<(FuncId, u16)> {
        self.0.try_fixnum().map(|i| {
            let i = i as u64;
            let func_id = FuncId::new(u32::try_from(i >> 16).unwrap());
            let idx = i as u16;
            (func_id, idx)
        })
    }

    /// A `&:sym` block-arg is carried through without eagerly calling
    /// `Symbol#to_proc`; the resulting Proc is only materialized when
    /// the callee actually inspects the block (yield / `&blk`). This
    /// returns the wrapped Symbol in that case.
    pub fn try_symbol(&self) -> Option<IdentId> {
        self.0.try_symbol()
    }

    pub fn delegate(self) -> Self {
        match self.0.try_fixnum() {
            Some(i) => Self(Value::integer(i + 1)),
            None => self,
        }
    }

    /// Reverse of delegate(): decrement the proxy depth by 1.
    /// Non-proxy block handlers (e.g. Proc) are returned unchanged.
    pub fn undelegate(self) -> Self {
        match self.0.try_fixnum() {
            Some(i) => Self(Value::integer(i - 1)),
            None => self,
        }
    }

    pub fn try_proc(self) -> Option<Proc> {
        Proc::try_new(self.0)
    }

    pub(crate) fn id(&self) -> u64 {
        self.0.id()
    }
}

/// Raise `NameError` if the named constant defined on `class_id` is marked
/// private. Used by qualified constant lookups (`Foo::Bar`, `obj::Bar`,
/// `::Bar`) and by reflection methods that bypass lexical scope (e.g.
/// `Module#const_get`).
pub(crate) fn check_constant_visibility(
    globals: &Globals,
    class_id: ClassId,
    name: IdentId,
) -> Result<()> {
    if globals.store[class_id].is_constant_private(name) {
        // CRuby's `NameError` for a private constant exposes the *defining*
        // class as `#receiver` and the constant symbol as `#name`.
        let receiver = globals.store[class_id].get_module().get();
        return Err(MonorubyErr::nameerr_showing(
            format_args!("private constant {}::", class_id.get_name(&globals.store)),
            name,
            format_args!(" referenced"),
            Some(receiver),
        ));
    }
    Ok(())
}

#[derive(Debug, PartialEq)]
pub enum FiberState {
    Created,
    Suspended,
    Terminated,
}

#[derive(Clone, Copy, PartialEq, PartialOrd, Eq, Hash, Default)]
#[repr(transparent)]
pub struct SlotId(pub u16);

impl std::iter::Step for SlotId {
    fn steps_between(start: &Self, end: &Self) -> (usize, Option<usize>) {
        if start.0 <= end.0 {
            let d = end.0 as usize - start.0 as usize;
            (d, Some(d))
        } else {
            (0, None)
        }
    }

    fn forward_checked(start: Self, count: usize) -> Option<Self> {
        if start.0 as usize + count <= u16::MAX as usize {
            Some(Self(start.0 + count as u16))
        } else {
            None
        }
    }

    fn backward_checked(start: Self, count: usize) -> Option<Self> {
        if start.0 >= count as u16 {
            Some(Self(start.0 - count as u16))
        } else {
            None
        }
    }

    fn forward_overflowing(start: Self, count: usize) -> (Self, bool) {
        match Self::forward_checked(start, count) {
            Some(next) => (next, false),
            None => (start, true),
        }
    }

    fn backward_overflowing(start: Self, count: usize) -> (Self, bool) {
        match Self::backward_checked(start, count) {
            Some(next) => (next, false),
            None => (start, true),
        }
    }
}

impl SlotId {
    pub fn new(reg: u16) -> Self {
        Self(reg)
    }

    pub fn from(reg: u16) -> Option<Self> {
        if reg == 0 { None } else { Some(Self(reg)) }
    }

    pub fn self_() -> Self {
        Self(0)
    }

    pub fn is_self(&self) -> bool {
        self.0 == 0
    }
}

impl std::fmt::Debug for SlotId {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "%{}", self.0)
    }
}

impl std::ops::Add<u16> for SlotId {
    type Output = Self;
    fn add(self, rhs: u16) -> Self {
        Self(self.0 + rhs)
    }
}

impl std::ops::Add<usize> for SlotId {
    type Output = Self;
    fn add(self, rhs: usize) -> Self {
        Self(self.0 + rhs as u16)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, PartialOrd)]
pub enum Visibility {
    Public = 0,
    Protected = 1,
    Private = 2,
    Undefined = 3,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[repr(u32)]
pub enum RecompileReason {
    NotCached = 0,
    MethodNotFound = 1,
    IvarIdNotFound = 2,
    ClassVersionGuardFailed = 3,
    /// A monomorphic-compiled BinCmp site's receiver-class guard
    /// missed after the VM flagged the site polymorphic (POLY bit).
    /// Recompiling lets `binary_cmp` re-emit it on the non-deopting
    /// generic-C-call path. Monotone & one-shot: the recompiled site
    /// has no receiver-class guard, so it can never re-trigger.
    BecamePolymorphic = 4,
    /// A body that folded a constant found the global constant version
    /// moved. Without a recompile the fold is dead weight: the guard can
    /// never pass again, so *every* subsequent execution deopts — one
    /// `CONST = ...` anywhere in the program used to poison the body for
    /// good. Recompiling re-reads the constant at the new version and
    /// bakes that in. No counter gates it: the guard's miss handler first
    /// salvages (`Store::salvage_const_unit` — a fold whose names did not
    /// move, or whose refreshed VM cache still holds the same value, just
    /// re-stamps the unit's version word), defers at most three times
    /// while a suspect site's VM cache is still stale, and only recompiles
    /// when a fold really changed. Block-style roots salvage only.
    ConstVersionGuardFailed = 5,
    /// A type guard hoisted out of a loop onto the loop's forward entries
    /// (`codegen/jitgen/merge.rs`, loop-invariant guard hoisting) missed.
    /// The recompile stops hoisting in the iseq that owns the loop.
    LoopHoistGuardFailed = 7,
    /// A fixnum-compiled Integer arithmetic site left through one of the
    /// exits its generator emits — an overflow, an over-wide shift, a
    /// zero divisor, or a non-fixnum argument — often enough to matter
    /// (`1 << sq` with `sq` reaching 62). The interpreter cannot see any
    /// of these as a class change (both operands are fixnums), so the
    /// exit handler stamps the site itself (`OPCODE_SUB_OVERFLOW`) and the
    /// recompile gives it the two-arm form: the fixnum arm with its exits
    /// routed to a residual generic arm (`binary_dispatch`). One-shot per
    /// site: a stamped site is never converted again.
    ///
    /// Also the exit of the one float compare a comparison mixing fixnums
    /// and Floats is compiled to (`JitContext::numeric_cmp`), which leaves
    /// on a fixnum beyond 2**53 — as invisible to the profile as an
    /// overflow, and a comparison has no use of its own for the stamp.
    /// The recompile puts those exits on the generic helper.
    IntegerOverflow = 8,
    /// A frameless body called a builtin's *pure* helper (one that answers
    /// only what it can without running Ruby code — `Hash#[]` on a Hash
    /// with no default proc, say) and the helper declined. Only the exit
    /// itself sees that, so it stamps the site (`OPCODE_SUB_IMPURE`) and
    /// the recompile gives the site its ordinary helper call, whose error
    /// exit keeps the callee framed. One-shot per site.
    ImpureHelper = 9,
    /// A generic operator helper (`AsmInst::GenericBinOp` and its
    /// relatives) ran Ruby code, and a basic operator was redefined while
    /// it did. The frame that called the helper cannot be converted by the
    /// eviction's chain walk (no callee frame of its own holds its return
    /// address), so it checks after the call (`AsmInst::CheckBOP`) and
    /// resumes the interpreter at the next instruction. The check compares
    /// the global redefinition counter, which an unrelated redefinition
    /// moves too: the recompile bakes the current count, so a body whose
    /// code is still valid stops deopting there.
    BopRedefined = 10,
    /// A frameless body left a branch side to the interpreter because its
    /// counts called it cold (`AsmInst::ColdBranch`), and the side has run
    /// often enough since that they no longer do. The exit only takes
    /// this way once they say so; the recompile then compiles the side
    /// (usually giving the callee its frame back).
    ColdBranch = 11,
    /// A `send` compiled as a dispatch on the names it had been
    /// interpreted with (`JitContext::compile_send_name_dispatch`) met
    /// another one, often enough to matter. The miss runs in the
    /// interpreter, whose `send` learns the name, and the recompile gives
    /// it an arm. Budgeted per unit like `BecamePolymorphic`.
    SendNameMiss = 12,
    /// A `+ - * /` site compiled for one pair of fixnum / Float operands
    /// with a Float in it, or for every such pair but two fixnums, met a
    /// pair it has no code for; or a comparison compiled for one pair of
    /// the two classes did (`JitContext::numeric_cmp` is its form for a
    /// mix). That pair may be two fixnums, which the
    /// interpreter answers on its fast path without marking the site
    /// polymorphic, so the exit stamps the site itself
    /// (`OPCODE_SUB_NUMERIC`). The recompile reads the pairs off the
    /// inline cache and the PMC and unboxes either kind
    /// (`JitContext::numeric_dispatch`). One-shot per site: the exits of
    /// a stamped site are the budgeted `BecamePolymorphic` ones.
    NumericMix = 13,
    /// A frameless method folded `blk.call` on its `&block` parameter
    /// into a `yield` to the call site's block, and `Proc#call` has been
    /// redefined since (`AsmInst::GuardProcCall`). The mark that says so
    /// is never taken back (`Store::proc_call_redefined`), so the
    /// recompile compiles the call and the site cannot ask again.
    ProcCallRedefined = 14,
}

impl RecompileReason {
    /// The `opcode_sub` bit the exit for this reason stamps on its site
    /// before recompiling, if any (see `BytecodePtr::opcode_sub`).
    pub(crate) fn site_stamp(self) -> Option<u8> {
        match self {
            Self::IntegerOverflow => Some(crate::bytecode::OPCODE_SUB_OVERFLOW),
            Self::ImpureHelper => Some(crate::bytecode::OPCODE_SUB_IMPURE),
            Self::NumericMix => Some(crate::bytecode::OPCODE_SUB_NUMERIC),
            _ => None,
        }
    }
}

struct Root<'a, 'b> {
    globals: &'a Globals,
    executor: &'b Executor,
}

/// What the roots refer to directly, by the kind of root in CRuby's names:
/// the interpreter's tables, the global variables, and the stacks of the
/// threads (`ObjectSpace.reachable_objects_from_root`).
pub(crate) fn root_references(
    globals: &Globals,
    executor: &Executor,
) -> [(&'static str, Vec<std::ptr::NonNull<RValue>>); 3] {
    use alloc::GC;
    let root = Root { globals, executor };
    alloc::ALLOC.with(|alloc| {
        let mut alloc = alloc.borrow_mut();
        [
            ("vm", alloc.collect_marked(|alloc| globals.mark(alloc))),
            (
                "global_tbl",
                alloc.collect_marked(|alloc| globals.mark_gvars(alloc)),
            ),
            (
                "machine_context",
                alloc.collect_marked(|alloc| root.mark_contexts(alloc)),
            ),
        ]
    })
}

impl<'a, 'b> alloc::GC<RValue> for Root<'a, 'b> {
    fn mark(&self, alloc: &mut alloc::Allocator<RValue>) {
        if !alloc.is_full_mark() {
            for index in 0..alloc.symbols.registered.len() {
                let id = alloc.symbols.registered[index];
                let name = alloc.symbols.name(id.get()).unwrap();
                alloc::GC::mark(&name, alloc);
            }
        }
        self.globals.mark(alloc);
        self.mark_contexts(alloc);
    }
}

impl<'a, 'b> Root<'a, 'b> {
    /// The execution contexts: the stacks of the threads and fibers.
    fn mark_contexts(&self, alloc: &mut alloc::Allocator<RValue>) {
        use alloc::GC;
        self.executor.mark(alloc);
        // A GC triggered while a *fiber* runs must also reach the values
        // held only by its thread's suspended root executor — the root's
        // stack frames, in-flight regex stashes, `$!`, … are otherwise
        // unreachable while the fiber is on top. Fiber executors record
        // their thread root at creation; each suspended intermediate
        // fiber is then covered transitively (its Fiber object lives in
        // its resumer's now-marked frames, and marking a Fiber object
        // marks its executor).
        if let Some(root) = self.executor.thread_root() {
            // SAFETY: a fiber can only trigger GC while running, and it can
            // only run on the (live) thread it was created on, whose root
            // executor outlives it for the duration.
            unsafe { root.as_ref().mark(alloc) };
        }
        // Threads: every other live thread's stack frames (and the main
        // thread's, while another thread is the one triggering GC) are
        // reachable only through the scheduler registry.
        crate::scheduler::mark(alloc);
    }
}

impl<'a, 'b> alloc::GCRoot<RValue> for Root<'a, 'b> {
    #[cfg(feature = "gc-debug")]
    fn startup_flag(&self) -> bool {
        true
    }

    fn clear_weak_refs(&self, alloc: &mut alloc::Allocator<RValue>) {
        // An object with a finalizer that was not reached dies here. The
        // weak references to it are broken as for any dead object; then
        // it is kept, with what it refers to, until its finalizers have
        // run (`globals::FinalizerTable`).
        if self.globals.finalizers.collect_dead(alloc) {
            crate::value::rvalue::weakmap_clear_dead(alloc, false);
            self.globals.finalizers.resurrect(alloc);
            alloc.scan_resurrected();
        }
        crate::value::rvalue::weakmap_clear_dead(alloc, true);
        // The resurrected graph and weak references have now been processed.
        alloc.sweep_external(self.globals);
        crate::vm::zero_probe_memos();
    }
}

///
/// Execute garbage collection.
///
/// What [`execute_gc`] hands back to a compiled poll site whose frame
/// must leave for the interpreter (as a `Value`, so the VM-tier stub's
/// "zero is an error" test is unaffected): its body was evicted by a
/// basic-op redefinition while it was suspended at the poll. See
/// `ISeqJitState::bop_evictions`.
///
/// A trap command hands it back too ([`Executor::trap_command_scope`]): the command
/// is an `eval` in the frame the signal interrupted, which a compiled
/// frame at its own poll cannot give it.
pub(crate) const POLL_DEOPT: i64 = 1;

/// Where a safepoint poll was made from.
#[derive(Clone, Copy, Debug)]
pub(crate) enum PollSite {
    /// Rust code: a native method that waits, the scheduler, the end of
    /// the main thread. The current frame is that method's, or a Ruby
    /// frame in the middle of an instruction.
    Runtime,
    /// A poll instruction of the interpreter, which is at this pc (a
    /// method's entry, `LoopStart`, a `retry` / `redo` back edge): the
    /// current frame is in its slots.
    Interpreter(BytecodePtr),
    /// A poll of compiled code, made for the instruction at this pc: the
    /// current frame may have locals in registers.
    Compiled(BytecodePtr),
}

impl Executor {
    /// The pc the innermost frame is at when it waits in a safepoint poll
    /// of its own (a loop's, a method's entry), else 0: the frame has no
    /// callee to have left its pc with.
    pub(crate) fn polling_pc(&self) -> u64 {
        match self.polling {
            Some((cfp, pc)) if Some(cfp) == self.cfp => pc,
            _ => 0,
        }
    }
}

impl PollSite {
    /// The instruction the current frame polls at, when the poll is the
    /// frame's own.
    fn pc(self) -> Option<BytecodePtr> {
        match self {
            PollSite::Runtime => None,
            PollSite::Interpreter(pc) | PollSite::Compiled(pc) => Some(pc),
        }
    }
}

/// The bit that marks the pc [`execute_gc_from_code`] is handed as a
/// compiled poll's ([`PollSite::Compiled`]). A pc is the address of an
/// instruction, so the bit is free.
pub(crate) const POLL_SITE_COMPILED: usize = 1;

/// [`poll`] from Rust code.
pub(crate) extern "C" fn execute_gc(
    executor: &mut Executor,
    globals: &mut Globals,
) -> Option<Value> {
    poll(executor, globals, PollSite::Runtime)
}

/// [`poll`] from the interpreter's poll or from a compiled one: *site* is
/// the pc of the poll's instruction, with [`POLL_SITE_COMPILED`] set by a
/// compiled poll.
pub(crate) extern "C" fn execute_gc_from_code(
    executor: &mut Executor,
    globals: &mut Globals,
    site: usize,
) -> Option<Value> {
    let by = match site & POLL_SITE_COMPILED {
        0 => PollSite::Interpreter,
        _ => PollSite::Compiled,
    };
    // SAFETY: the interpreter's pc register, or the pc a poll was compiled
    // for, in the bytecode of the frame that polls; it is only used once
    // checked against that (`Store::get_caller_loc`, the frame walks).
    let pc = unsafe { BytecodePtr::from_raw((site & !POLL_SITE_COMPILED) as *mut _) };
    poll(executor, globals, pc.map_or(PollSite::Runtime, by))
}

pub(crate) fn poll(
    executor: &mut Executor,
    globals: &mut Globals,
    site: PollSite,
) -> Option<Value> {
    let polling = site.pc().map(|pc| (executor.cfp(), pc.as_ptr() as u64));
    let outer = std::mem::replace(&mut executor.polling, polling);
    let res = poll_inner(executor, globals, site);
    executor.polling = outer;
    res
}

fn poll_inner(mut executor: &mut Executor, globals: &mut Globals, site: PollSite) -> Option<Value> {
    // Reaching the poll point counts as interpreter progress: reset the
    // hang watchdog's countdown (no-op unless armed). See
    // doc/signal.md B+.
    crate::watchdog::poll();
    // The polling frame's iseq and its eviction count, compared at the
    // end: a redefinition that runs while this frame is away — in
    // another thread, or in a trap handler or finalizer of this one —
    // converts every *caller* on every chain (`check_bop_redefine`) but
    // cannot rewrite the frame at the poll itself. That frame deopts
    // from the poll site instead, told so by the return value.
    let polling_iseq = executor
        .try_cfp()
        .and_then(|cfp| globals.store[cfp.lfp().func_id()].is_iseq());
    let evictions_before = polling_iseq.map(|iseq| globals.store[iseq].bop_evictions());
    // Likewise for an ivar type state the polling frame's typed loads may
    // rely on (`ivar_ty::poison_epoch`): compiled code does not re-check
    // the class version after a poll.
    let ivar_ty_epoch = crate::ivar_ty::poison_epoch();
    // `gc-stress`: force a collection at EVERY safepoint, unconditionally
    // — independent of the runtime `GC.stress` flag and of how this poll
    // was triggered. The guard re-arms the GC lane on every exit path, so
    // the poll word never rests at zero and no poll skips this function.
    #[cfg(feature = "gc-stress")]
    let _stress_rearm = crate::poll_flag::StressRearm;
    // Consume the PREEMPT lane first: whether this poll wants a
    // collection, a timeslice switch, or both is decided lane by lane —
    // a pure preempt tick never runs a spurious full GC. See
    // poll_flag.rs for the lane protocol.
    let mut preempt = crate::poll_flag::consume_preempt() || crate::preempt::stress();
    let current_exec = executor as *mut Executor;
    // Drain the pending-signal bitmap. The lowest-numbered pending signal
    // is consumed; any others observed in the same drain are dropped on
    // the floor (signo collisions in a single poll window are extremely
    // unlikely, and CRuby itself does not guarantee delivery of every
    // coalesced signal). The CODEGEN borrow is released before
    // dispatching so a trap handler (which JIT-compiles, GCs, …) can
    // re-enter freely. See doc/signal.md A6/A7.
    // Signal (trap-handler / default-exception) delivery happens only on
    // the MAIN thread, matching CRuby: a signal arriving while a
    // non-main thread runs stays pending until main's next poll point.
    let pending = if crate::scheduler::signal_delivery_ok() {
        // Clear the SIGNAL lane *before* draining: a signal landing in
        // between re-arms both, costing one spurious poll; the reverse
        // order could drop the arming of a bit this drain never saw.
        crate::poll_flag::clear_signal();
        crate::codegen::signal_table::take_pending_signals()
    } else {
        // The signal stays pending for the main thread (or for a poll
        // outside the scheduler machinery). The SIGNAL lane is left
        // armed, which keeps the poll word non-zero: main still wakes
        // (an allocation-free `nil until flag` spin on main polls only
        // while the word is non-zero).
        //
        // The kernel delivered the signal to the main kernel thread (the
        // others block it), so main is awake and queued for the GVL, or
        // about to be. Hand the lock over now rather than at the next
        // timeslice tick: the handler runs as soon as main holds the
        // lock.
        if crate::codegen::signal_table::has_pending_signals() {
            preempt = true;
            // Main blocked in an extension call comes back through the
            // call's unblock function.
            crate::scheduler::unblock_main_for_signal();
        }
        0
    };
    // A pending signal this poll may not drain (delivery is gated to the
    // main thread outside scheduler entry points): skip the collection
    // for this poll. Running the GC here has been observed to corrupt
    // live state (a heap frame freed while a pending-signal drain is
    // still owed to main manifests as a wedged process at exit, spinning
    // in a swept frame — see the regression tests around
    // `process_kill_from_thread`); deferring the collection to the next
    // ungated poll is always safe, since the GC lane stays armed (only a
    // completed collection clears it).
    let deferred_signal = pending == 0 && crate::codegen::signal_table::has_pending_signals();
    if let Some(signo) = crate::codegen::signal_table::lowest_pending_signo(pending) {
        use crate::codegen::signal_table::{self, SignalDisposition};
        match globals.signal_disposition(signo) {
            // A user `Signal.trap` handler: invoke its `#call` at this
            // safepoint, passing the signo. The handler (Proc / Method /
            // any callable) stays a GC root via the trap table; a
            // non-callable raises NoMethodError here, matching CRuby.
            SignalDisposition::Handler(handler) => {
                let arg = Value::integer(signo as i64);
                let call = IdentId::get_id("call");
                // The frame that polls is the handler's caller, at the
                // poll's instruction.
                if let Err(err) = executor.at_poll_site(site, |vm| {
                    vm.invoke_method_inner(globals, call, handler, &[arg], None, None)
                }) {
                    executor.set_error(err);
                    return None;
                }
            }
            // A String command: Ruby source, evaluated here as an `eval`
            // in the frame of the program the signal interrupted.
            SignalDisposition::Command(command) => {
                let Some(scope) = executor.trap_command_scope(globals, site) else {
                    // That frame, or a frame of the core above it, is a
                    // compiled frame at its own poll. The signal stays
                    // pending; every compiled frame on the chain becomes
                    // an interpreter frame, the callers by the chain walk
                    // and this one by the poll's own exit, as for a
                    // basic-op redefinition. The interpreter's next poll
                    // runs the command.
                    signal_table::put_back_pending_signals(pending);
                    let cfp = executor.cfp();
                    CODEGEN.with(|codegen| codegen.borrow_mut().chain_deopt_into(cfp, None));
                    return Some(Value::integer(POLL_DEOPT));
                };
                if let Err(err) = executor.eval_trap_command(globals, command, scope) {
                    executor.set_error(err);
                    return None;
                }
            }
            // "EXIT": the signal ends the process, as `exit` would.
            SignalDisposition::Exit => {
                executor.set_error(MonorubyErr::new(MonorubyErrKind::SystemExit(0), "exit"));
                return None;
            }
            // Defensive: a SIG_IGN'd signal normally never sets its bit.
            SignalDisposition::Ignore { .. } => {}
            // No user handler: lower to the default exception (e.g.
            // SIGINT ⇒ Interrupt). Unmapped signals drain to nothing.
            SignalDisposition::Default | SignalDisposition::SystemDefault => {
                if let Some(err) = signal_table::signo_to_error(signo) {
                    executor.set_error(err);
                    return None;
                }
            }
        }
    }
    if (cfg!(feature = "gc-stress") || crate::poll_flag::gc_requested()) && !deferred_signal {
        // Forensics (`MONORUBY_GC_BREAK=N`): dump the trigger context of GC
        // #N — who called into the collector, from which executor, and what
        // the scheduler state was — right before that collection runs.
        let triggering_executor = executor as *const Executor;
        // Get root Executor.
        let mut fiber_depth = 0usize;
        while let Some(mut parent) = executor.parent_fiber {
            // SAFETY: parent_fiber is guaranteed to be a valid pointer to an Executor
            // that outlives this borrow. The parent fiber structure is maintained correctly.
            executor = unsafe { parent.as_mut() };
            fiber_depth += 1;
        }
        if let Some(break_at) = gc_break_at()
            && alloc::ALLOC.with(|a| a.borrow().gc_counter()) + 1 == break_at
        {
            eprintln!(
                "[GC-BREAK] GC #{break_at}: trigger_exec={:016x} root_exec={:016x} fiber_depth={fiber_depth}",
                triggering_executor as usize, executor as *const Executor as usize,
            );
            eprintln!(
                "[GC-BREAK] scheduler: {}",
                crate::scheduler::dump_state_for_gc()
            );
            eprintln!(
                "[GC-BREAK] backtrace:\n{}",
                std::backtrace::Backtrace::force_capture()
            );
        }
        alloc::ALLOC.with(|alloc| alloc.borrow_mut().gc(&Root { globals, executor }));
        globals.finalizers.settle();
    }
    // The finalizers of the objects a collection found dead run here,
    // outside the collector, as a trap handler does above. What they
    // raise stops only them, so there is no error to hand back.
    if globals.finalizers.has_pending() && !deferred_signal {
        // SAFETY: as for the preemption below.
        let vm = unsafe { &mut *current_exec };
        vm.run_pending_finalizers(globals, site);
    }
    // Stress mode: re-arm the flag *before* a possible switch — `pass`
    // below transfers control to another thread, which must find the
    // flag armed or it would spin forever without ever polling (this
    // context's tail would only run once control returns here).
    crate::preempt::stress_renudge();
    // Timeslice preemption: behave as if the running thread called
    // `Thread.pass` at this safepoint. Skipped while the scheduler's own
    // machinery is on the stack (`preempt_ok`). An `Err` is a pending
    // interrupt delivered to this thread (kill / raise) — surface it
    // exactly like the signal path above. One can be queued with no other
    // thread left to switch to: its sender has ended.
    if preempt && (crate::scheduler::preempt_ok() || crate::scheduler::current_has_pending()) {
        // SAFETY: `current_exec` is the triggering executor passed into
        // this call; the root-walk above only reborrowed its parents.
        let vm = unsafe { &mut *current_exec };
        if let Err(err) = crate::scheduler::pass(vm, globals) {
            vm.set_error(err);
            return None;
        }
    }
    if let Some(iseq) = polling_iseq
        && evictions_before != Some(globals.store[iseq].bop_evictions())
    {
        return Some(Value::integer(POLL_DEOPT));
    }
    if ivar_ty_epoch != crate::ivar_ty::poison_epoch() {
        return Some(Value::integer(POLL_DEOPT));
    }
    Some(Value::nil())
}

/// Forensics: the GC ordinal to dump trigger context for
/// (`MONORUBY_GC_BREAK=N`), cached.
fn gc_break_at() -> Option<usize> {
    static AT: std::sync::OnceLock<Option<usize>> = std::sync::OnceLock::new();
    *AT.get_or_init(|| std::env::var("MONORUBY_GC_BREAK").ok()?.parse().ok())
}

#[cfg(test)]
mod std_fd_tests {
    /// `fill_closed_std_fds` must reopen a CLOSED std fd (as a broken
    /// pipe for stderr) and leave open fds alone. Exercised in a forked
    /// child so the test process's own std fds stay untouched; the child
    /// exits via `exit` so its coverage profile is flushed.
    #[test]
    fn fill_closed_std_fds_repairs_closed_stderr() {
        // SAFETY: fork + plain fd syscalls; the child does no allocation
        // beyond what exit() needs and reports via its exit status.
        unsafe {
            let pid = libc::fork();
            if pid == 0 {
                libc::close(2);
                super::fill_closed_std_fds();
                let repaired = libc::fcntl(2, libc::F_GETFD) != -1;
                // Second call: the all-open scan path is a no-op.
                super::fill_closed_std_fds();
                let still_open = libc::fcntl(2, libc::F_GETFD) != -1;
                std::process::exit(if repaired && still_open { 0 } else { 1 });
            }
            assert!(pid > 0);
            let mut st: i32 = 0;
            libc::waitpid(pid, &mut st, 0);
            assert!(libc::WIFEXITED(st));
            assert_eq!(libc::WEXITSTATUS(st), 0);
        }
    }
}
