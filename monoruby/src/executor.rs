use super::*;

mod constants;
pub mod format;
pub mod frame;
pub mod inline;
pub mod op;
pub use codegen::*;
pub use frame::*;
pub use op::*;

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

pub(crate) const EXECUTOR_CFP: i64 = std::mem::offset_of!(Executor, cfp) as _;
pub(crate) const EXECUTOR_RSP_SAVE: i64 = std::mem::offset_of!(Executor, rsp_save) as _;
pub(crate) const EXECUTOR_DEFERRED_TOP: i64 = std::mem::offset_of!(Executor, deferred_top_lfp) as _;
/// `$!`. A plain `Value` field, so the JIT reads it with one load instead
/// of the generic hooked-global runtime call — see `AsmInst::LoadErrinfo`.
pub(crate) const EXECUTOR_ERRINFO: i64 = std::mem::offset_of!(Executor, errinfo) as _;
pub(crate) const EXECUTOR_PARENT_FIBER: i64 = std::mem::offset_of!(Executor, parent_fiber) as _;
pub(crate) const EXECUTOR_STACK_LIMIT: i64 = std::mem::offset_of!(Executor, stack_limit) as _;
/// The pc of the binary operator whose generic helper is being called —
/// see the `site_pc` field.
pub(crate) const EXECUTOR_SITE_PC: i64 = std::mem::offset_of!(Executor, site_pc) as _;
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
/// How a call that fell through to method_missing was spelled — see
/// `Executor::method_missing_style`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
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
    Line(String, u32),
}

impl HookSite {
    /// The site's line, when it lies in `source` (the frame the backtrace
    /// walk could not resolve).
    pub(crate) fn line_in(&self, source: &SourceInfoRef) -> Option<i64> {
        match self {
            HookSite::Loc(site, loc) => (crate::globals::display_path(site)
                == crate::globals::display_path(source))
            .then(|| site.get_line(loc)),
            HookSite::Line(file, line) => (*file == source.file_name()).then_some(*line as i64),
        }
    }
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
    /// The pc of the instruction a runtime helper is computing, written
    /// by the VM and by JIT code just before they call one: an operator's
    /// generic helper (`executor::op::cmp_eq_values`, `add_values`,
    /// `neg_value`, …), `[]` / `[]=` (`runtime::get_index` /
    /// `set_index`), string and regexp interpolation, `when *list`, a
    /// splat (`to_a`) and a multiple assignment (`expand_array`). A
    /// helper that has to call a method for the instruction has the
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
    /// lexical class stack.
    lexical_class: Vec<Vec<Cref>>,
    /// Default method visibility for the top level (and any context
    /// whose lexical-class frame carries no `Cref`), toggled by a
    /// bare `private` / `public` / `protected`. CRuby's top-level
    /// default is `private`.
    toplevel_visibility: Visibility,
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
    /// Consumer blocks of the `Enumerator::Generator#each` calls
    /// currently on this context's stack.
    ///
    /// Consumer blocks of the enumerator calls currently on this
    /// context's stack, keyed by the object that stands for the call.
    ///
    /// Used wherever a *native* block has to reach the Ruby block its
    /// enclosing enumerator method was given, because the enumerator
    /// method runs the source directly rather than through a fiber:
    /// `Generator#each` keys on the `Yielder` it hands the body.
    /// Resolution is innermost-first, so nesting
    /// (`Enumerator.new { |y| other.each { |v| y << v } }`) finds the
    /// right block instead of whatever ran most recently. Keying on an
    /// object rather than an ivar keeps `#inspect` free of
    /// monoruby-only internals (CRuby holds these in C structs).
    /// (`#with_index` / `#with_object` used to key here too; their block
    /// now rides in the adapter's own state Array, so it survives an
    /// adapter that outlives the call — see `enum_adapter_call`.)
    adapter_blocks: Vec<(Value, ProcData)>,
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
    /// The `&obj` block argument whose conversion is running, innermost,
    /// as the frame that wrote it and the instruction's pc. A warning
    /// the conversion protocol raises (a one-parameter `respond_to?`,
    /// #2446) reports that line: like a constant reference, the
    /// conversion runs before the call it feeds stores a pc anywhere a
    /// callee can read it.
    block_arg_site: Option<(Lfp, BytecodePtr)>,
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
    method_missing_style: MethodMissingStyle,
    /// The name of the method currently being dispatched through an
    /// *invoker* (`send`, `Method#call`, a Rust-side `invoke_method_*`),
    /// i.e. a call that leaves no callsite PC in the callee's cont-frame
    /// slot. `super` needs the name its frame was called under
    /// (`runtime::super_resolution`); it normally reads it back from that
    /// slot, and reads this instead when the slot is not a callsite.
    ///
    /// Saved and restored around each dispatch rather than pushed and
    /// popped: a frame reads it while it is running, so the innermost
    /// invoker dispatch still on the stack is its own. A stale name is
    /// harmless — the resolution verifies that the named entry really
    /// dispatches to the running body before using it.
    invoked_as: Option<IdentId>,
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
    pub(crate) classdef_bodies: Vec<Option<FuncId>>,
}

impl std::default::Default for Executor {
    fn default() -> Self {
        Self {
            cfp: None,
            rsp_save: None,
            parent_fiber: None,
            stack_limit: 0,
            site_pc: 0,
            jit_helper_cfp: 0,
            armed_site: false,
            #[cfg(feature = "deopt")]
            deopt_cause_bits: 0,
            #[cfg(feature = "deopt")]
            deopt_site: u32::MAX,
            lexical_class: vec![vec![]],
            toplevel_visibility: Visibility::Private,
            sp_match_regex: None,
            sp_match_haystack: None,
            root_lep: None,
            root_svar: None,
            adapter_blocks: Vec::new(),
            break_barriers: Vec::new(),
            pending_const_loc: None,
            autoload_require: false,
            feature_encoding: None,
            const_read_site: None,
            block_arg_site: None,
            const_missing_count: 0,
            hook_sites: Vec::new(),
            temp_stack: vec![],
            method_missing_style: MethodMissingStyle::Plain,
            invoked_as: None,
            require_level: 0,
            top_wrapper: None,
            catch_tags: vec![],
            exception: None,
            errinfo: Value::nil(),
            deferred_unwind: vec![],
            deferred_top_lfp: None,
            held_errors: vec![],
            current_fiber: None,
            fiber_locals: None,
            resuming_fiber: None,
            return_to: None,
            yielding: false,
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
        while let Some(inner_cfp) = cfp {
            inner_cfp.lfp().mark(alloc);
            cfp = inner_cfp.prev();
        }
        // `instance_eval` / `instance_exec` install a
        // `DefinitionContext::Receiver(Value)` entry on the lexical
        // class stack so subsequent `def` defines a singleton method
        // on that receiver. The Value lives only here until the eval
        // returns — without marking it, a GC during the eval body can
        // free it.
        for crefs in &self.lexical_class {
            for cref in crefs {
                cref.mark(alloc);
            }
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
        // Generator consumer blocks close over their defining frame,
        // which must survive for as long as the generator body can
        // call back into it.
        for (key, data) in &self.adapter_blocks {
            key.mark(alloc);
            if let Some(outer) = data.outer() {
                outer.mark(alloc);
            }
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
        // $PROGRAM_NAME is an alias of $0 in Ruby; make them share one entry.
        globals.alias_global_variable(IdentId::get_id("$PROGRAM_NAME"), IdentId::get_id("$0"));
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
        globals.alias_global_variable(IdentId::get_id("$-v"), IdentId::get_id("$VERBOSE"));
        globals.alias_global_variable(IdentId::get_id("$-w"), IdentId::get_id("$VERBOSE"));
        // `$DEBUG` defaults to false (monoruby has no `-d` switch);
        // `$-d` is its alias.
        globals.set_gvar(IdentId::get_id("$DEBUG"), Value::bool(false));
        globals.alias_global_variable(IdentId::get_id("$-d"), IdentId::get_id("$DEBUG"));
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
            // Likewise, the `Range` methods range.rb defines exist only now.
            crate::builtins::range::init_recv_escape_ruby(globals);
            crate::builtins::array::init_recv_escape_ruby(globals);
            crate::builtins::init_leaf_builtins(globals);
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
    /// Set stack limit to (rsp - MAIN_STACK_SIZE) for the primary context
    /// running on the host thread's native stack.
    ///
    pub fn init_stack_limit(&mut self, globals: &Globals) {
        let invoker = globals.invokers.init_stack_limit;
        invoker(self);
    }

    ///
    /// Set stack limit to (*rsp* - FIBER_STACK_BUDGET). Used for fiber
    /// contexts, whose 256 KiB stack allocations bound the
    /// budget; the primary context gets the much larger MAIN_STACK_SIZE
    /// via the `init_stack_limit` invoker.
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

impl Executor {
    ///
    /// Build the `TOPLEVEL_BINDING` object on its first read, and store
    /// it in the constant slot that until now held
    /// [`ConstStateKind::LazyToplevelBinding`].
    ///
    /// The binding is taken over the *main script's* frame when that
    /// frame is on the current call chain — promoting it to the heap
    /// exactly as `Kernel#binding` would, so the binding and the
    /// running script share one set of locals. Delaying this is the
    /// whole point: until someone asks, the main script keeps a plain
    /// stack frame, and its loops stay JIT-compilable.
    ///
    /// With no main script frame in reach — a `-r` require running
    /// before the script starts, an in-process embedding, a read from a
    /// thread — the binding gets a fresh empty frame on the main
    /// object, which is what CRuby exposes at that point too (the
    /// script's locals do not exist yet).
    ///
    fn materialize_toplevel_binding(&mut self, globals: &mut Globals) -> Value {
        let lfp = self
            .main_script_lfp(globals)
            .map(|lfp| lfp.move_frame_to_heap())
            .unwrap_or_else(|| {
                let fid = globals
                    .store
                    .empty_toplevel_fid()
                    .expect("empty toplevel body is compiled in `Executor::init`");
                Lfp::heap_frame(globals.main_object, globals.store[fid].meta())
            });
        self.rekey_promoted_deferrals();
        let mut binding = Value::new_binding(lfp, None);
        // The top level's cref: none, wherever it is evaluated.
        binding.as_binding_inner_mut().cref = Some(None);
        globals.set_constant(OBJECT_CLASS, toplevel_binding_id(), binding);
        binding
    }

    ///
    /// The frame of the main script's toplevel body, if it is running
    /// on this executor's call chain.
    ///
    fn main_script_lfp(&self, globals: &Globals) -> Option<Lfp> {
        let main_fid = globals.store.main_script_fid()?;
        let mut cfp = self.cfp?;
        loop {
            let lfp = cfp.lfp();
            if lfp.func_id() == main_fid {
                return Some(lfp);
            }
            cfp = cfp.prev()?;
        }
    }

    pub fn exec_script(
        &mut self,
        globals: &mut Globals,
        code: impl Into<Vec<u8>>,
        path: &std::path::Path,
    ) -> Result<Value> {
        self.exec_script_inner(globals, code, path, false)
    }

    ///
    /// Run the main script as a plain toplevel body — the fast path,
    /// whose frame lives on the stack and whose loops the JIT can
    /// therefore compile.
    ///
    /// Returns `Ok(Err(()))` *without running anything* when the
    /// compiled script names `TOPLEVEL_BINDING` anywhere in its own
    /// source (a mention inside a block counts — a thread body, an
    /// `at_exit` handler). Such a script has to run inside the binding
    /// instead: those two read it at a point where this frame may no
    /// longer be reachable — a thread runs on its own call chain, an
    /// `at_exit` handler runs after the toplevel frame is gone — and a
    /// binding built then would not see the script's locals. Any
    /// *other* code reaching `TOPLEVEL_BINDING` (a required library, an
    /// `eval`) does so while this frame is running, and gets a binding
    /// built over it on the spot (`materialize_toplevel_binding`).
    ///
    /// The scan reads the constant sites this compilation recorded, so
    /// it sees exactly the literal `TOPLEVEL_BINDING` references the
    /// script compiled — no more (a comment does not count), no less
    /// (a reference nested in a block or a `def` does).
    ///
    fn try_exec_main_script_plain(
        &mut self,
        globals: &mut Globals,
        code: &[u8],
        path: &std::path::Path,
    ) -> Result<std::result::Result<Value, ()>> {
        let res = crate::parser::parse_program(code.to_vec(), path);
        let res = self.warned(globals, res)?;
        let data_offset = res.data_offset;
        let const_site_start = globals.store.const_site_len();
        let fid = bytecodegen::bytecode_compile_script(globals, res);
        let fid = self.warned(globals, fid)?;
        if globals
            .store
            .names_constant_since(const_site_start, toplevel_binding_id())
        {
            // Compiled code is inert until it runs (`def` and class
            // bodies execute, they do not merely compile), so dropping
            // this one on the floor changes nothing but memory.
            return Ok(Err(()));
        }
        self.define_data(globals, path, data_offset);
        globals.store.set_main_script_fid(fid);
        self.flush_compile_warnings(globals);
        self.eval_toplevel(globals, fid).map(Ok)
    }

    ///
    /// Execute the *main* script. In addition to `exec_script`, when the
    /// source contains `__END__` this defines the `DATA` constant: a
    /// read-only `File` on the script, positioned just past the `__END__`
    /// line. Only the main script does this — a required file's `__END__`
    /// must not (re)define `DATA` — hence the separate entry point.
    ///
    pub fn exec_main_script(
        &mut self,
        globals: &mut Globals,
        code: impl Into<Vec<u8>>,
        path: &std::path::Path,
    ) -> Result<Value> {
        // Normally the main script runs as a plain toplevel body, on a
        // stack frame the JIT can compile loops in. Only when
        // TOPLEVEL_BINDING has *already been built* — something read it
        // while a `-r` require ran, before we got here — must the script
        // execute inside that binding, so its locals are the ones the
        // binding already handed out. A still-lazy (or absent, under
        // MONORUBY_SKIP_STARTUP) constant takes the plain path; a later
        // first read builds the binding over this script's own frame
        // (`materialize_toplevel_binding`).
        let code: Vec<u8> = code.into();
        let binding = globals
            .store
            .get_constant_noautoload(OBJECT_CLASS, toplevel_binding_id())
            .and_then(crate::value::rvalue::Binding::try_new);
        // The warnings an abandoned plain compile left queued.
        let mut plain_warnings = None;
        let binding = match binding {
            Some(binding) => binding,
            None => match self.try_exec_main_script_plain(globals, &code, path)? {
                Ok(res) => return Ok(res),
                // The script names TOPLEVEL_BINDING itself: build the
                // binding and run inside it, below.
                Err(()) => {
                    plain_warnings = Some(globals.store.compile_warnings.len());
                    let v = self.materialize_toplevel_binding(globals);
                    crate::value::rvalue::Binding::try_new(v)
                        .expect("materialized TOPLEVEL_BINDING is a Binding")
                }
            },
        };
        let data_offset =
            globals.compile_main_script_binding(code, path.to_string_lossy().into_owned(), binding);
        // The script has now been parsed and compiled twice. Its
        // warnings are the first parse's, which was the script's own
        // (`-e`, a `#!` line, a top level that is not an eval's); the
        // second would only repeat them.
        if let Some(len) = plain_warnings {
            globals.store.compile_warnings.truncate(len);
            crate::parser::take_error_warnings();
        }
        let data_offset = self.flush_compile_warnings_with(globals, data_offset)?;
        self.define_data(globals, path, data_offset);
        self.invoke_binding(globals, binding.binding().unwrap())
    }

    /// Define the `DATA` constant: a read-only `File` on the main script,
    /// positioned at *offset* (just past its `__END__` line). No-op when
    /// the source has no `__END__` or no backing file (`-e`, stdin),
    /// matching CRuby.
    fn define_data(
        &mut self,
        globals: &mut Globals,
        path: &std::path::Path,
        data_offset: Option<usize>,
    ) {
        if let Some(offset) = data_offset
            && let Ok(mut file) = std::fs::File::open(path)
        {
            use std::io::Seek;
            let _ = file.seek(std::io::SeekFrom::Start(offset as u64));
            let data =
                Value::new_file(file, path.to_string_lossy().into_owned(), None, true, false);
            globals.set_constant_by_str(OBJECT_CLASS, "DATA", data);
        }
    }

    ///
    /// Execute a script like [`Self::exec_script`], but inside *wrap*
    /// when one is given (`Kernel#load(path, wrap)`): the file's
    /// lexical scope is the wrap module — so unqualified constants
    /// created at its top level land there, not on `Object` — and
    /// `self` is a fresh copy of *main* (singleton class included)
    /// extended with the module, mirroring CRuby's
    /// `rb_obj_clone(top_self)` + `rb_extend_object`.
    ///
    fn exec_script_with_wrap(
        &mut self,
        globals: &mut Globals,
        code: impl Into<Vec<u8>>,
        path: &std::path::Path,
        wrap: Option<Module>,
    ) -> Result<Value> {
        let Some(wrap) = wrap else {
            return self.exec_script_inner(globals, code, path, true);
        };
        let res = crate::parser::parse_program(code, path);
        let res = self.warned(globals, res)?;
        let fid = bytecodegen::bytecode_compile_script(globals, res);
        let fid = self.flush_compile_warnings_with(globals, fid)?;
        self.script_compiled(globals, fid)?;
        if let Some(iseq) = globals.store.iseq_mut(fid) {
            iseq.set_lexical_context(vec![wrap.id()]);
        }
        let main_object = globals.main_object;
        let top_self = self.invoke_method_inner(
            globals,
            IdentId::get_id("clone"),
            main_object,
            &[],
            None,
            None,
        )?;
        self.invoke_method_inner(
            globals,
            IdentId::get_id("extend"),
            top_self,
            &[wrap.as_val()],
            None,
            None,
        )?;
        self.eval_toplevel_with_self(globals, fid, top_self)
    }

    fn exec_script_inner(
        &mut self,
        globals: &mut Globals,
        code: impl Into<Vec<u8>>,
        path: &std::path::Path,
        loaded: bool,
    ) -> Result<Value> {
        let res = crate::parser::parse_program(code, path);
        let res = self.warned(globals, res)?;
        let fid = bytecodegen::bytecode_compile_script(globals, res);
        let fid = self.warned(globals, fid)?;
        self.flush_compile_warnings(globals);
        // A file `require` / `load` runs; not one the embedder hands
        // over (`exec_script`).
        if loaded {
            self.script_compiled(globals, fid)?;
        }
        self.eval_toplevel(globals, fid)
    }

    /// `:script_compiled` for a file `require` / `load` has compiled and
    /// is about to run (`TracePoint#eval_script` is nil for one).
    #[inline]
    fn script_compiled(&mut self, globals: &mut Globals, fid: FuncId) -> Result<()> {
        use crate::builtins::tracepoint;
        if globals.trace.events & tracepoint::event::SCRIPT_COMPILED != 0 {
            tracepoint::script_compiled(self, globals, Value::nil(), Some(fid))
        } else {
            Ok(())
        }
    }

    ///
    /// Emit warnings buffered during bytecode compilation
    /// (`Store::compile_warnings`, e.g. a duplicated hash-literal key)
    /// through the current `$stderr`, so they honour a redirected
    /// `$stderr` (as CRuby's compile-time warnings do). Must be called
    /// after compilation and before the compiled code runs.
    ///
    /// `rb_warn`'s gate: warnings print unless `$VERBOSE` is `nil`
    /// (`-W0`, or code that silences itself with `$VERBOSE = nil`).
    /// `rb_warning` (verbose-only) additionally needs `$VERBOSE == true`.
    pub(crate) fn warnings_enabled(globals: &mut Globals) -> bool {
        globals
            .get_gvar(IdentId::get_id("$VERBOSE"))
            .is_some_and(|v| !v.is_nil())
    }

    /// The "already initialized constant Foo::Bar" warning (an `rb_warn`,
    /// so silent under `$VERBOSE = nil`) when `parent::name` is already
    /// defined, delivered through `Warning.warn` (whose default writes
    /// the current `$stderr`, so mspec's `complain` matcher captures it). Shared by constant assignment,
    /// `Module#const_set` and `Struct.new("Name")`. The qualified name
    /// uses the full path (`Foo::Bar::Leaf`; anonymous parents render as
    /// `#<Module:0x..>::Leaf`, `Object` bare).
    ///
    /// Like CRuby's `const_tbl_update`, the message is prefixed with
    /// *location* (the `"file:line"` of the assignment, when known) and
    /// followed by a "previous definition of Leaf was here" line at the
    /// old constant's recorded location. A constant without one (defined
    /// natively, like CRuby's C-defined constants) gets no second line.
    pub(crate) fn warn_already_initialized_constant(
        &mut self,
        globals: &mut Globals,
        parent: ClassId,
        name: IdentId,
        location: Option<String>,
    ) {
        if globals
            .store
            .get_constant_noautoload(parent, name)
            .is_none()
            || !Self::warnings_enabled(globals)
        {
            return;
        }
        let parent_name = globals.store.qualified_name(parent);
        let qual = if parent_name.is_empty() {
            name.get_name().to_string()
        } else {
            format!("{parent_name}::{}", name.get_name())
        };
        let prefix = location.map_or(String::new(), |loc| format!("{loc}: "));
        let mut msgs = vec![format!(
            "{prefix}warning: already initialized constant {qual}\n"
        )];
        if let Some((file, line)) = globals.store[parent].get_constant_location(name) {
            msgs.push(format!(
                "{file}:{line}: warning: previous definition of {name} was here\n"
            ));
        }
        for msg in msgs {
            self.write_warning(globals, msg);
        }
    }

    /// `Struct.new("Name")` over an existing `Struct::Name`: CRuby's
    /// struct.c warns "redefining constant Struct::Name" (an `rb_warn`,
    /// at the caller's location) instead of the generic reassignment
    /// pair, since it removes the old constant before defining the new
    /// class.
    pub(crate) fn warn_redefining_struct_constant(
        &mut self,
        globals: &mut Globals,
        parent: ClassId,
        name: IdentId,
    ) {
        if globals
            .store
            .get_constant_noautoload(parent, name)
            .is_none()
            || !Self::warnings_enabled(globals)
        {
            return;
        }
        let parent_name = globals.store.qualified_name(parent);
        let prefix = self
            .nearest_caller_location(&globals.store)
            .map_or(String::new(), |loc| format!("{loc}: "));
        self.write_warning(
            globals,
            format!("{prefix}warning: redefining constant {parent_name}::{name}\n"),
        );
    }

    ///
    /// A parse's or a compile's result on its way to `?`: CRuby prints
    /// the warnings of a source before it raises that source's
    /// SyntaxError, so a failure flushes them here, where the success
    /// path flushes them once the code is ready to run.
    ///
    pub(crate) fn warned<T>(&mut self, globals: &mut Globals, res: Result<T>) -> Result<T> {
        if res.is_err() {
            return self.flush_compile_warnings_with(globals, res);
        }
        res
    }

    ///
    /// [`Self::flush_compile_warnings`] while *res*, the outcome of a
    /// parse or compile, waits in a Rust local, which the collector does
    /// not scan. Printing a warning runs Ruby (`Warning.warn`) and
    /// allocates, so a collection can come in between, and the error of
    /// a source that does not parse carries a `Value`: the String of its
    /// `SyntaxError#path`, made when the error was. The error's values
    /// are rooted on the temp stack for the flush.
    ///
    pub(crate) fn flush_compile_warnings_with<T>(
        &mut self,
        globals: &mut Globals,
        res: Result<T>,
    ) -> Result<T> {
        let len = self.temp_len();
        if let Err(err) = &res {
            err.for_each_value(|v| self.temp_push(v));
        }
        self.flush_compile_warnings(globals);
        self.temp_clear(len);
        res
    }

    pub(crate) fn flush_compile_warnings(&mut self, globals: &mut Globals) {
        // Onigmo compile-time diagnostics ("character class has
        // duplicated range", "nested repeat operator ... was replaced
        // with ...") are queued on a thread-local by `RegexpInner` and
        // join the same flush. A regexp *literal* drains its own at
        // compile time, prefixed with its location (`const_regexp`);
        // what is left here was built at run time (`Regexp.new`), which
        // CRuby reports at the location of the Ruby code that called it.
        let regexp_warnings = if crate::value::rvalue::RegexpInner::has_pending_warnings() {
            let location = self.nearest_caller_location(&globals.store);
            crate::value::rvalue::RegexpInner::drain_pending_warnings(location.as_deref())
        } else {
            vec![]
        };
        // The warnings of a parse that ended in an error never reached
        // `Store::compile_warnings`: the parser left them aside.
        let error_warnings = crate::parser::take_error_warnings();
        if globals.store.compile_warnings.is_empty()
            && error_warnings.is_empty()
            && regexp_warnings.is_empty()
        {
            return;
        }
        let mut msgs = std::mem::take(&mut globals.store.compile_warnings);
        msgs.extend(error_warnings);
        msgs.extend(regexp_warnings);
        // `rb_warn`-level warnings print unless `$VERBOSE` is nil;
        // verbose-level ones (CRuby's `rb_warning`) only when `$VERBOSE`
        // is exactly `true` at flush time.
        let enabled = Self::warnings_enabled(globals);
        let verbose = globals
            .get_gvar(IdentId::get_id("$VERBOSE"))
            .is_some_and(|v| v.as_bool());
        for (m, verbose_only) in msgs {
            if !enabled || (verbose_only && !verbose) {
                continue;
            }
            self.write_warning(globals, format!("{m}\n"));
        }
    }

    ///
    /// CRuby's warning for a circular require (`load_lock`): the message
    /// with the requiring line's `file:line: warning: ` in front — twice,
    /// since the message is made by `rb_warning_string` and then handed
    /// to `rb_warning` — followed by the backtrace as `rb_backtrace_each`
    /// prints it, outermost frame first, and the blank line `rb_warning`'s
    /// own newline leaves after it (#2300).
    ///
    fn warn_circular_require(&mut self, globals: &mut Globals, path: &std::path::Path) {
        let prefix = match self.nearest_caller_location(&globals.store) {
            Some(loc) => format!("{loc}: warning: "),
            None => "warning: ".to_string(),
        };
        let mut msg = format!(
            "{prefix}{prefix}loading in progress, circular require considered harmful - {}\n",
            path.display()
        )
        .into_bytes();
        for line in crate::builtins::old_style_backtrace(globals, self.cfp()) {
            msg.extend_from_slice(line.as_rstring_inner().as_bytes());
        }
        msg.push(b'\n');
        self.write_warning_value(globals, Value::string_from_vec(msg));
    }

    /// Deliver one complete warning line (*msg* ends with `\n`) the way
    /// CRuby's `rb_warn` does: through `Warning.warn`, which a program
    /// may override, or `$stderr.write` before the module exists. Errors
    /// are ignored (e.g. a nil / broken `$stderr` during early
    /// bootstrap): a warning must never mask the program's result.
    pub(crate) fn write_warning(&mut self, globals: &mut Globals, msg: String) {
        self.write_warning_value(globals, Value::string(msg));
    }

    /// [`Self::write_warning`] for a message already made a String.
    fn write_warning_value(&mut self, globals: &mut Globals, msg_val: Value) {
        let warning = globals
            .store
            .get_constant_noautoload(OBJECT_CLASS, IdentId::get_id("Warning"));
        let (recv, method) = match warning {
            Some(warning) => (warning, IdentId::get_id("warn")),
            None => (
                globals
                    .get_gvar(IdentId::get_id("$stderr"))
                    .unwrap_or_default(),
                IdentId::get_id("write"),
            ),
        };
        let _ = self.invoke_method_inner(globals, method, recv, &[msg_val], None, None);
    }

    ///
    /// Execute top level method.
    ///
    /// *main* object is set to *self*.
    ///
    pub fn eval_toplevel(&mut self, globals: &mut Globals, func_id: FuncId) -> Result<Value> {
        let main_object = globals.main_object;
        self.eval_toplevel_with_self(globals, func_id, main_object)
    }

    ///
    /// Execute a top level method with an explicit `self` — used by
    /// `Kernel#load(path, wrap)`, where `self` is a copy of *main*
    /// extended with the wrap module rather than *main* itself.
    ///
    fn eval_toplevel_with_self(
        &mut self,
        globals: &mut Globals,
        func_id: FuncId,
        self_val: Value,
    ) -> Result<Value> {
        #[cfg(feature = "emit-bc")]
        globals.dump_bc();

        let res = (globals.invokers.method)(
            self,
            globals,
            func_id,
            self_val,
            ([]).as_ptr(),
            0,
            None,
            None,
        );
        res.ok_or_else(|| self.take_error())
    }

    ///
    /// Execute top level method.
    ///
    /// *main* object is set to *self*.
    ///
    pub fn invoke_binding(&mut self, globals: &mut Globals, binding_lfp: Lfp) -> Result<Value> {
        #[cfg(feature = "emit-bc")]
        globals.dump_bc();

        let mark = self.jit_helper_cfp;
        let res = (globals.invokers.binding)(self, globals, binding_lfp);
        self.jit_helper_cfp = mark;
        res.ok_or_else(|| self.take_error())
    }

    /// Load the extension at *path* and, once its `Init_` has
    /// succeeded, register it as a loaded feature — after any feature
    /// `Init_` itself required, as CRuby lists them.
    fn load_native_feature(
        &mut self,
        globals: &mut Globals,
        path: &std::path::Path,
        feature_encoding: Option<Encoding>,
    ) -> Result<bool> {
        // Marked as loading while `Init_` runs, so that a `require` of
        // the same feature from inside it is a circular one (false)
        // rather than a second load.
        let loader = crate::scheduler::current_thread(self).id();
        globals.loading_features.insert(path.to_path_buf(), loader);
        let res = crate::ext::load_extension(self, globals, path);
        if res.is_ok() {
            globals.feature_path_encoding = feature_encoding;
            globals.add_loaded_feature(path);
        }
        globals.loading_features.remove(path);
        res.map(|_| true)
    }

    pub fn require(
        &mut self,
        globals: &mut Globals,
        file_name: &std::path::Path,
        is_relative: bool,
    ) -> Result<bool> {
        // Consumed here, not at the dispatch site: the file's own
        // `require`s run after this point and are direct ones.
        let from_autoload = std::mem::take(&mut self.autoload_require);
        let feature_encoding = self
            .feature_encoding
            .take()
            .map(|enc| globals.expanded_path_encoding(enc));
        globals.feature_path_encoding = feature_encoding;
        let (file_body, canonicalized_path) = loop {
            let found = match globals.require_lib(self, file_name, is_relative) {
                // Not on `$LOAD_PATH` nor in a host gem: an installed gem
                // rubygems knows (one `gem install` put in monoruby's
                // own gem home) may provide it. Activating it splices
                // its require paths into `$LOAD_PATH`; then look again.
                Err(err)
                    if matches!(err.kind(), MonorubyErrKind::Load(_))
                        && self.activate_gem_for(globals, file_name, is_relative) =>
                {
                    globals.require_lib(self, file_name, is_relative)?
                }
                found => found?,
            };
            match found {
                crate::globals::RequireLoad::Load(body, path) => break (body, path),
                crate::globals::RequireLoad::Native(path) => {
                    return self.load_native_feature(globals, &path, feature_encoding);
                }
                crate::globals::RequireLoad::Foreign(path) => {
                    // A CRuby build of a host gem's extension: rebuild it
                    // against the C API layer and load that instead.
                    let built = self
                        .build_host_extension(globals, &path)
                        .filter(|built| crate::ext::is_capi_extension(built))
                        .ok_or_else(|| crate::globals::foreign_extension_error(&path))?;
                    if globals.is_feature_provided(&built) {
                        return Ok(false);
                    }
                    return self.load_native_feature(globals, &built, feature_encoding);
                }
                crate::globals::RequireLoad::AlreadyLoaded(path) => {
                    // The feature is provided — but its body may still
                    // be running on another thread (features register
                    // only once it has run). CRuby's per-feature load lock:
                    // block until the first loader finishes, then
                    // return false; if it failed, retry the load
                    // ourselves. Parked here, this thread reports
                    // `stop?` with a backtrace inside `Kernel#require`,
                    // which the concurrent-require specs poll for.
                    match globals.loading_features.get(&path) {
                        Some(&loader) if loader != crate::scheduler::current_thread(self).id() => {
                            if crate::scheduler::thread_alive_by_id(loader) {
                                crate::scheduler::sleep(
                                    self,
                                    globals,
                                    Some(std::time::Duration::from_millis(1)),
                                )?;
                                continue;
                            }
                            // Stale marker: the loader died without
                            // unwinding (bug path). Clear it and retry
                            // the load ourselves.
                            globals.loading_features.remove(&path);
                            continue;
                        }
                        // A circular require on the loading thread
                        // itself returns false; CRuby additionally
                        // warns in verbose mode.
                        Some(_) => {
                            let verbose =
                                GvarTable::get(self, globals, IdentId::get_id("$VERBOSE"));
                            if verbose.as_bool() {
                                self.warn_circular_require(globals, &path);
                            }
                            return Ok(false);
                        }
                        // No loader: already loaded.
                        None => return Ok(false),
                    }
                }
            }
        };
        // A host gem's file: activate its gem *before* running it, as
        // rubygems' own `require` does, so the gem's dependency
        // constraints are in force when the file's own requires resolve
        // (rubocop pins `json ~> 2.3`; its `require "json"` must not
        // activate a newer json installed next to it).
        self.activate_host_gem(globals, file_name, is_relative, &canonicalized_path);
        {
            let loader = crate::scheduler::current_thread(self).id();
            globals
                .loading_features
                .insert(canonicalized_path.clone(), loader);
            // Find every autoload-registered constant whose `feature`
            // resolves to the file we're about to execute. CRuby's
            // direct-require-of-an-autoload-target case flips those
            // entries to "loading" for the duration of the require —
            // `defined?` reports nil, `autoload?` returns nil, and if
            // the require returns without defining the constant the
            // entry is dropped so subsequent references raise
            // `NameError` rather than re-entering the (now already
            // loaded) file.
            // The require an autoload dispatches is about its own
            // constant, which the trigger in `Executor::get_constant`
            // brackets itself, and it leaves the other constants
            // registered under the *same feature String* as they were:
            // in CRuby they share that constant's `autoload_data`, whose
            // mutex — made for this load and never dropped — keeps them
            // reading as pending afterwards. A constant registered to
            // this file under another spelling (`"v.rb"` beside `"v"`)
            // has no part in that and is consumed like any other
            // (#2128).
            let matching = {
                let (mut matching, bare) = if from_autoload {
                    globals
                        .store
                        .find_respelled_autoload_entries(&canonicalized_path, file_name)
                } else {
                    globals
                        .store
                        .find_autoload_entries_for_paths(&[canonicalized_path.clone()])
                };
                // A bare feature names this file when requiring it
                // would load this file — the stub tree included, which
                // is searched ahead of `$LOAD_PATH` (#2113).
                for (class_id, name, feature) in bare {
                    if let Some(found) = globals.search_lib(self, &feature) {
                        let found = crate::globals::lexically_normalize(
                            &std::path::absolute(&found).unwrap_or(found),
                        );
                        if found == canonicalized_path {
                            matching.push((class_id, name));
                        }
                    }
                }
                matching
            };
            for (class_id, name) in &matching {
                globals.store.set_autoload_state(
                    *class_id,
                    *name,
                    AutoloadState::Loading { owner: loader },
                );
            }
            let res = self.load_impl(
                globals,
                file_body,
                &canonicalized_path,
                None,
                feature_encoding.map(|enc| (enc, enc)),
            );
            // The body has run: on success the feature is provided from
            // now on — listed *after* whatever the file required, as
            // CRuby's `rb_provide_feature` lists it. The lock only needs
            // to cover the body: waiters woken from here on see either
            // the registered feature (success) or a retriable miss
            // (failure, which registers nothing).
            if res.is_ok() {
                // The file's own `require`s set this for theirs.
                globals.feature_path_encoding = feature_encoding;
                globals.add_loaded_feature(&canonicalized_path);
            }
            globals.loading_features.remove(&canonicalized_path);
            match res {
                Ok(()) => {
                    // require body finished. Hand over whatever the
                    // file assigned: while it ran, those assignments
                    // were this thread's alone (see
                    // `Store::set_constant`), so publishing them is
                    // what makes them everyone's.
                    for (class_id, name) in &matching {
                        globals.store.publish_autoload(*class_id, *name);
                    }
                    // Any `matching` slot still
                    // sitting in `Autoload(Loading)` means the file
                    // did not define that constant. Mark each as
                    // `Consumed` so `const_defined?`/`autoload?` /
                    // `defined?` report it as missing while the name
                    // still appears in `Module#constants(false)` —
                    // CRuby's "the autoload is triggered when the
                    // same file is required directly does not raise
                    // an error if the autoload constant was not
                    // defined" behaviour.
                    for (class_id, name) in &matching {
                        if let Some(state) = globals.store.get_constant(*class_id, *name)
                            && state.is_autoload()
                        {
                            globals.store.set_autoload_state(
                                *class_id,
                                *name,
                                AutoloadState::Consumed,
                            );
                        }
                    }
                }
                Err(err) => {
                    // require raised. A constant the file had already
                    // assigned stays defined: this is a direct require,
                    // not the autoload, so the assignment simply replaced
                    // the registration (CRuby keeps it, and a later
                    // reference does not load the file again). Every
                    // other still-Autoload slot goes back to `Idle` so a
                    // future reference may try again, matching CRuby's
                    // "preserve the registration across a failed load"
                    // behaviour (per `does not remove the constant from
                    // Module#constants if load raises ...` specs).
                    for (class_id, name) in &matching {
                        if globals.store.publish_autoload(*class_id, *name).is_none() {
                            globals
                                .store
                                .set_autoload_state(*class_id, *name, AutoloadState::Idle);
                        }
                    }
                    return Err(err);
                }
            };
            self.run_load_hooks(globals, &canonicalized_path)?;
            // monoruby front-loads every installed gem's require path onto
            // `$LOAD_PATH` (see build.rs) and additionally serves its own
            // pure-Ruby stubs for C-extension gems (e.g. `gosu`) from
            // `~/.monoruby/stub`. Either way a bare `require 'foo'`
            // resolves directly through the native loader and never
            // reaches rubygems' on-demand activation, so `Gem.loaded_specs`
            // stays empty. Library code such as
            // `Gem.loaded_specs["gosu"].full_gem_path` then raises a
            // `NoMethodError` on `nil`. When the file we just loaded came
            // from a host gem (`/gems/`) or from a C-extension-gem stub
            // (`~/.monoruby/stub`), ask the vendored rubygems to activate
            // the gem that provides this feature so its spec lands in
            // `Gem.loaded_specs`, matching CRuby — keyed on the requested
            // feature, not the resolved path, so a stub-shadowed gem still
            // activates its host spec.
            //
            // rubygems itself is booted lazily (`gem_prelude.rb` registers
            // `Gem` as an autoload), and the two origins treat that
            // differently:
            //  * a host gem's file is proof the program uses host gems, so
            //    the lookup goes through the autoload and boots rubygems
            //    if nothing has yet;
            //  * a stub's file is not: `json`, `set`, `monitor` and the
            //    other default-gem stands-in are served from the same
            //    directory, and booting rubygems (~8 MB, ~90 ms) for
            //    `require "json"` would waste the deferral for most
            //    programs. A stub only activates through a rubygems the
            //    program already loaded — and not while that rubygems is
            //    still booting: its own `require "monitor"` (a default gem
            //    served from the stub dir) lands here after `module Gem`
            //    has defined the constant, and activating it would build
            //    the index at every boot for no benefit (default gems
            //    don't populate `loaded_specs`). The `gosu` stub publishes
            //    its own spec into `loaded_specs` regardless
            //    (`native_shim.rb`).
            //
            // The remaining gates matter for performance: the first
            // activation forces rubygems to build its stub index over every
            // installed gemspec (~100ms here), so we keep that cost off
            // every program that doesn't actually reach for a host gem.
            //  * `startup_flag` skips requires issued while startup.rb runs.
            //  * the resolved-path gate skips the vendored stdlib (e.g.
            //    `require 'rbconfig'` resolves under `~/.monoruby/lib`),
            //    so a program that only touches the stdlib never pays the
            //    index-build cost.
            //  * the top-level-feature gate (no `/` in the requested name)
            //    fires only for a gem's entry require (`require 'gosu'`),
            //    not its sub-files (`require 'ffi/struct'`). The entry
            //    require already activates the whole gem, so activating
            //    again per sub-file is redundant — and ruinous: each
            //    `try_activate` for an unresolved sub-path drags rubygems'
            //    full stub scan (`find_unloaded_by_path` → `have_file?` →
            //    `contains_requirable_file?`) into the hot require path,
            //    deopt-storming through gem load (e.g. ffi's ~180 sub-file
            //    requires). Gems pulled in only by sub-path keep an empty
            //    `loaded_specs` entry — the same as before this hook, and
            //    not needed by the gosu/`full_gem_path` case this serves.
            // `require_relative` (`is_relative`) and absolute requires are
            // skipped too: their feature is a path, not a gem name.
            // Best-effort — any raised error (the rubygems boot included)
            // is swallowed so a successful require never fails over this
            // bookkeeping.
            if !is_relative
                && CODEGEN.with(|codegen| codegen.borrow().startup_flag)
                && file_name.to_str().is_some_and(|s| !s.contains('/'))
            {
                let gem_id = IdentId::get_id("Gem");
                let gem = if canonicalized_path
                    .to_str()
                    .is_some_and(|s| s.contains("/gems/"))
                {
                    // Done before the load (`activate_host_gem`).
                    None
                } else if canonicalized_path.starts_with(stub_dir())
                    && !globals.is_loading_here(&lib_dir().join("rubygems.rb"))
                {
                    globals.store.get_constant_noautoload(OBJECT_CLASS, gem_id)
                } else {
                    None
                };
                if let Some(gem) = gem {
                    let feature = Value::string_from_str(&file_name.to_string_lossy());
                    let _ = self.invoke_method_if_exists(
                        globals,
                        IdentId::get_id("try_activate"),
                        gem,
                        &[feature],
                        None,
                        None,
                    );
                }
            }
            Ok(true)
        }
    }

    /// After a library monoruby amends has loaded, load the amendment: a
    /// file under `<install root>/stub/` (source: `monoruby/stdlib/`) that
    /// reopens what the library just defined. Keyed on the end of the
    /// loaded file's path, so it applies whichever host Ruby or gem the
    /// library came from — and works for a file reached through an
    /// `autoload` with an absolute path, which a same-named stub on
    /// `$LOAD_PATH` could not intercept.
    fn run_load_hooks(&mut self, globals: &mut Globals, path: &std::path::Path) -> Result<()> {
        /// (suffix of the loaded file's path, stub feature to require next)
        const LOAD_HOOKS: &[(&str, &str)] = &[
            // Git-sourced gems a host `bundle install` checked out under
            // the host's gem home (`monoruby_hooks/bundler_source_git.rb`).
            (
                "/bundler/source/git.rb",
                "monoruby_hooks/bundler_source_git.rb",
            ),
            // `Bundler.setup` ends `require`'s installed-gem fallback.
            ("/bundler/runtime.rb", "monoruby_hooks/bundler_runtime.rb"),
            // `Bundler.setup` keeps the host's standard library out of
            // the children's `RUBYLIB`.
            (
                "/bundler/shared_helpers.rb",
                "monoruby_hooks/bundler_shared_helpers.rb",
            ),
            // error_highlight's `RubyVM::AbstractSyntaxTree`
            // (`monoruby_hooks/error_highlight.rb`).
            (
                "/error_highlight/base.rb",
                "monoruby_hooks/error_highlight.rb",
            ),
            // The stand-ins for `DidYouMean::Correctable`'s methods go
            // when the module is defined, before did_you_mean.rb
            // prepends it (`monoruby_hooks/did_you_mean.rb`).
            (
                "/did_you_mean/core_ext/name_error.rb",
                "monoruby_hooks/did_you_mean.rb",
            ),
            // The debug gem's instruction sequences, which its debug.so
            // provides only on CRuby (`monoruby_hooks/debug_session.rb`).
            ("/debug/session.rb", "monoruby_hooks/debug_session.rb"),
        ];
        for (suffix, feature) in LOAD_HOOKS {
            if path.to_str().is_some_and(|p| p.ends_with(suffix)) {
                let hook = stub_dir().join(feature);
                self.require(globals, &hook, false)?;
            }
        }
        Ok(())
    }

    /// The library monoruby built from the sources of the host gem
    /// whose CRuby-built extension is at `path`
    /// (`stub/monoruby_hooks/host_extension.rb`, which builds it once per
    /// gem version into monoruby's gem home and puts that directory on
    /// `$LOAD_PATH`). None when `path` belongs to no installed gem with
    /// an `extconf.rb`, when the build failed (the hook warns), under
    /// `--disable-gems` until the program requires rubygems itself, or
    /// while startup.rb runs. Any error the hook raises is swallowed: the
    /// caller reports the original `LoadError`.
    fn build_host_extension(
        &mut self,
        globals: &mut Globals,
        path: &std::path::Path,
    ) -> Option<std::path::PathBuf> {
        let hook = stub_dir().join("monoruby_hooks/host_extension.rb");
        // Under `--disable-gems` there is no `Gem` autoload, so `Gem` is
        // defined only once the program has done `require "rubygems"`
        // (as a script that uses host gems that way must): from then on
        // its gems' extensions are as reachable as without the flag.
        if (globals.no_gems
            && !globals
                .store
                .get_constant_noautoload(OBJECT_CLASS, IdentId::get_id("Gem"))
                .is_some())
            || !CODEGEN.with(|codegen| codegen.borrow().startup_flag)
            || !hook.exists()
        {
            return None;
        }
        let temp_base = self.temp_len();
        let built = (|| {
            self.require(globals, &hook, false).ok()?;
            let gem = self
                .get_constant(globals, OBJECT_CLASS, IdentId::get_id("Gem"))
                .ok()
                .flatten()?;
            let module = self
                .get_constant(
                    globals,
                    gem.as_class_id(),
                    IdentId::get_id("MonorubyHostExtension"),
                )
                .ok()
                .flatten()?;
            let arg = Value::string_from_str(&path.to_string_lossy());
            self.temp_push(arg);
            let res = self
                .invoke_method_if_exists(
                    globals,
                    IdentId::get_id("build"),
                    module,
                    &[arg],
                    None,
                    None,
                )
                .ok()
                .flatten()?;
            let s = res.is_str()?.to_string();
            Some(crate::globals::lexically_normalize(std::path::Path::new(
                &s,
            )))
        })();
        self.temp_clear(temp_base);
        // A failed build keeps the original LoadError: drop whatever the
        // hook raised (nothing is pending after a successful one).
        self.discard_error();
        built
    }

    /// `Gem.try_activate(feature)` before a host gem's file
    /// (`/gems/` in its path) is run, for a gem's entry require (a bare
    /// feature name): what rubygems' `require` does ahead of the load,
    /// so the gem's spec is in `Gem.loaded_specs` and its dependency
    /// constraints bind the requires the file itself makes. A host gem's
    /// file is proof the program uses host gems, so this boots rubygems
    /// through the `Gem` autoload if nothing has yet. Best-effort: any
    /// error (a version conflict, the boot) is swallowed and the load
    /// goes ahead as it would have.
    fn activate_host_gem(
        &mut self,
        globals: &mut Globals,
        file_name: &std::path::Path,
        is_relative: bool,
        canonicalized_path: &std::path::Path,
    ) {
        if is_relative
            || globals.no_gems
            || !CODEGEN.with(|codegen| codegen.borrow().startup_flag)
            || !file_name.to_str().is_some_and(|s| !s.contains('/'))
            || !canonicalized_path
                .to_str()
                .is_some_and(|s| s.contains("/gems/"))
        {
            return;
        }
        let Some(gem) = self
            .get_constant(globals, OBJECT_CLASS, IdentId::get_id("Gem"))
            .ok()
            .flatten()
        else {
            return;
        };
        let feature = Value::string_from_str(&file_name.to_string_lossy());
        let _ = self.invoke_method_if_exists(
            globals,
            IdentId::get_id("try_activate"),
            gem,
            &[feature],
            None,
            None,
        );
    }

    /// `Gem.try_activate(feature)` for a `require` that found nothing:
    /// what rubygems' own `Kernel#require` does on a `LoadError`. True
    /// when a gem was activated (its require paths are now on
    /// `$LOAD_PATH`, so the lookup is worth repeating).
    ///
    /// Only for a feature *name* (not a relative or absolute path), only
    /// once startup is over, not under `--disable-gems`, and never
    /// re-entered: the rubygems boot this may trigger, and the
    /// activation itself, `require` files of their own, whose misses
    /// (`rubygems/defaults/ruby`, optional dependencies) must stay plain
    /// misses. Errors from rubygems are swallowed; the caller then
    /// reports the original `LoadError`.
    fn activate_gem_for(
        &mut self,
        globals: &mut Globals,
        file_name: &std::path::Path,
        is_relative: bool,
    ) -> bool {
        thread_local! {
            static ACTIVATING: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
        }
        if is_relative || globals.no_gems {
            return false;
        }
        let Some(name) = file_name.to_str() else {
            return false;
        };
        if name.starts_with('/')
            || name.starts_with("./")
            || name.starts_with("../")
            || name.starts_with('~')
            || !CODEGEN.with(|codegen| codegen.borrow().startup_flag)
        {
            return false;
        }
        if ACTIVATING.with(|f| f.replace(true)) {
            return false;
        }
        let activated = (|| {
            let gem = self
                .get_constant(globals, OBJECT_CLASS, IdentId::get_id("Gem"))
                .ok()
                .flatten()?;
            let feature = Value::string_from_str(name);
            self.invoke_method_if_exists(
                globals,
                IdentId::get_id("try_activate"),
                gem,
                &[feature],
                None,
                None,
            )
            .ok()
            .flatten()
            .map(|v| v.as_bool())
        })();
        ACTIVATING.with(|f| f.set(false));
        activated.unwrap_or(false)
    }

    ///
    /// Kernel#load — always (re-)executes the file, never checks loaded_features.
    ///
    /// With a wrap module the file runs inside it: constants and
    /// top-level `def`s land in the module instead of `Object`, and
    /// `self` is a copy of *main* extended with the module.
    ///
    pub fn load(
        &mut self,
        globals: &mut Globals,
        file_name: &std::path::Path,
        wrap: Option<Module>,
    ) -> Result<()> {
        let feature_encoding = self.feature_encoding.take();
        let (file_body, path, as_given) = globals.find_for_load(self, file_name)?;
        // A name CRuby expanded takes the encoding `rb_file_expand_path`
        // gives one, for the path and the real path alike. A name it left
        // as it was written is the caller's String, in whatever encoding
        // that has, and the real path `rb_realpath_internal` makes of a
        // relative name is BINARY.
        let encodings = feature_encoding.map(|enc| {
            if as_given {
                (enc, crate::value::Encoding::Ascii8)
            } else {
                let enc = globals.expanded_path_encoding(enc);
                (enc, enc)
            }
        });
        self.load_impl(globals, file_body, &path, wrap, encodings)?;
        Ok(())
    }

    ///
    /// Run the file at *path*. *encodings* are those of its path String
    /// and of its real path (`Location#absolute_path`, `__dir__`); both
    /// UTF-8 when no feature String named the file.
    ///
    fn load_impl(
        &mut self,
        globals: &mut Globals,
        file_body: Vec<u8>,
        path: &std::path::Path,
        wrap: Option<Module>,
        encodings: Option<(crate::value::Encoding, crate::value::Encoding)>,
    ) -> Result<()> {
        let _level = self.inc_require_level();

        #[cfg(feature = "dump-require")]
        eprintln!("{} > {:?}", "  ".repeat(_level), path);

        self.enter_class_context();
        if let Some(wrap) = wrap {
            // Wrapped load: the runtime cref makes the wrap module the
            // definee for top-level `def`s, with *private* default
            // visibility (matching top-level defs on Object — CRuby's
            // load-wrap defs become private instance methods of the
            // module).
            self.push_wrap_class_context(wrap.id());
        }
        let saved_wrapper = std::mem::replace(&mut self.top_wrapper, wrap);
        let (path_encoding, realpath_encoding) =
            encodings.unwrap_or((crate::value::Encoding::UTF8, crate::value::Encoding::UTF8));
        crate::parser::set_loading_file(Some(crate::parser::LoadingFile {
            path: path.to_path_buf(),
            path_encoding,
            realpath_encoding,
        }));
        let res = self.exec_script_with_wrap(globals, file_body, path, wrap);
        crate::parser::set_loading_file(None);
        self.top_wrapper = saved_wrapper;
        self.exit_class_context();

        #[cfg(feature = "dump-require")]
        eprintln!("{} < {:?}", "  ".repeat(_level), path);

        self.dec_require_level();

        res?;
        Ok(())
    }

    pub(crate) fn enter_class_context(&mut self) {
        self.lexical_class.push(vec![]);
    }

    pub(crate) fn exit_class_context(&mut self) {
        self.lexical_class.pop();
    }

    pub(crate) fn push_class_context(&mut self, class_id: ClassId) {
        self.lexical_class
            .last_mut()
            .unwrap()
            .push(Cref::new(class_id, false, Visibility::Public));
    }

    /// Like [`Self::push_class_context`], but with *private* default
    /// visibility: the cref for a wrapped load (`Kernel#load(path,
    /// wrap)`), whose top-level `def`s become private instance methods
    /// of the wrap module — the same default a top-level `def` gets on
    /// `Object`.
    /// The wrap module of the wrapped `load` whose top level is running.
    pub(crate) fn top_wrapper(&self) -> Option<Module> {
        self.top_wrapper
    }

    pub(crate) fn push_wrap_class_context(&mut self, class_id: ClassId) {
        self.lexical_class.last_mut().unwrap().push(Cref::new(
            class_id,
            false,
            Visibility::Private,
        ));
    }

    /// Runtime-only push used by `class_eval` / `module_eval` /
    /// `class_exec` (block forms). The pushed cref drives `def`'s
    /// default definee but is **not** a real lexical scope, so
    /// `module Foo; end` / `X = ...` inside the block fall through
    /// to the iseq's captured lexical context.
    pub(crate) fn push_runtime_class_context(&mut self, class_id: ClassId) {
        self.lexical_class
            .last_mut()
            .unwrap()
            .push(Cref::new_runtime(class_id, Visibility::Public));
    }

    pub(crate) fn push_instance_eval_context(&mut self, receiver: Value) {
        self.lexical_class
            .last_mut()
            .unwrap()
            .push(Cref::new_instance_eval(receiver, Visibility::Public));
    }

    /// Push a duplicate of the current top cref. Used by `Kernel#eval`
    /// (no-binding form) so that flag mutations inside the eval'd
    /// code (`module_function`, `private`, …) stay scoped to the
    /// eval body and don't leak to the surrounding module/class.
    /// CRuby's `rb_vm_cref_dup_without_refinements` does the same.
    /// Returns `true` when a cref was actually pushed; the matching
    /// `pop_eval_cref(true)` then balances it. At the top level —
    /// where `lexical_class.last()` is an empty frame — there's no
    /// cref to dup so we return `false` and the pop is a no-op.
    pub(crate) fn push_eval_cref(&mut self) -> bool {
        if let Some(crefs) = self.lexical_class.last_mut()
            && let Some(top) = crefs.last().copied()
        {
            crefs.push(top);
            true
        } else {
            false
        }
    }

    /// The cref of the current execution point, which a `Binding` made
    /// here carries (CRuby's binding keeps its frame's cref): `None` when
    /// the frame has none (the top level, a method body).
    pub(crate) fn current_cref(&self) -> Option<Cref> {
        self.lexical_class
            .last()
            .and_then(|crefs| crefs.last())
            .copied()
    }

    /// Run *f* — the body of an `eval` with a Binding — under the cref
    /// the Binding captured, in a cref frame of its own, so that a `def`,
    /// a constant or a visibility toggle there acts on the Binding's
    /// scope and not on the caller's (#2429): `binding` taken in an
    /// `instance_eval` block defines singleton methods of its receiver,
    /// `TOPLEVEL_BINDING` on Object wherever it is evaluated. A Binding
    /// that captured no cref (`Proc#binding`, …) runs under the
    /// caller's, as before.
    pub(crate) fn with_binding_cref<R>(
        &mut self,
        cref: Option<Option<Cref>>,
        f: impl FnOnce(&mut Self) -> R,
    ) -> R {
        let Some(cref) = cref else {
            return f(self);
        };
        self.lexical_class.push(cref.into_iter().collect());
        let res = f(self);
        self.lexical_class.pop();
        res
    }

    /// Pop the cref pushed by `push_eval_cref`. Pass through the
    /// boolean returned by the matching push so a top-level eval
    /// (no top cref to dup) skips the pop too.
    pub(crate) fn pop_eval_cref(&mut self, was_pushed: bool) {
        if was_pushed && let Some(crefs) = self.lexical_class.last_mut() {
            crefs.pop();
        }
    }

    pub(crate) fn pop_class_context(&mut self) {
        self.lexical_class.last_mut().unwrap().pop();
    }

    pub(crate) fn set_module_function(&mut self) {
        self.lexical_class
            .last_mut()
            .unwrap()
            .last_mut()
            .unwrap()
            .module_function = true;
    }

    /// Clear the `module_function` toggle on the innermost cref.
    /// Called by `public` / `protected` / `private` (no arguments)
    /// so the toggle behaves as a state machine — turning off
    /// module-function mode and restoring regular `def` semantics
    /// for subsequent definitions.
    pub(crate) fn clear_module_function(&mut self) {
        if let Some(crefs) = self.lexical_class.last_mut()
            && let Some(cref) = crefs.last_mut()
        {
            cref.module_function = false;
        }
    }

    /// True when the innermost cref has `module_function` toggled on.
    /// Read by `Module#define_method` so block / Method / UnboundMethod
    /// definitions installed inside a `module_function` body get the
    /// same dual-installation (private instance + module singleton)
    /// that a `def` would receive.
    pub(crate) fn is_module_function(&self) -> bool {
        self.lexical_class
            .last()
            .and_then(|crefs| crefs.last())
            .is_some_and(|cref| cref.module_function)
    }

    fn get_class_context(&self) -> Cref {
        self.lexical_class
            .last()
            .unwrap()
            .last()
            .cloned()
            .unwrap_or_else(|| Cref::new(OBJECT_CLASS, false, self.toplevel_visibility))
    }

    pub fn context_class_id(&self) -> ClassId {
        self.class_context_id_opt().unwrap_or(OBJECT_CLASS)
    }

    /// The class of the innermost runtime cref in the current frame,
    /// or `None` when no runtime class context is active (a plain
    /// method body or the top level). `undef` / `alias` use this to
    /// prefer the `class_eval` / `class`-body definee while still
    /// falling back to the iseq's captured lexical class.
    pub fn class_context_id_opt(&self) -> Option<ClassId> {
        self.lexical_class
            .last()
            .unwrap()
            .last()
            .map(|cref| match cref.context {
                DefinitionContext::Class(class_id) => class_id,
                DefinitionContext::Receiver(val) => val.class(),
            })
    }

    ///
    /// The class that `alias` / `undef` target from the innermost runtime
    /// cref, resolving an `instance_eval` receiver context to the receiver's
    /// *singleton* class. That resolution raises `TypeError` for an immediate
    /// value (Integer / Symbol / …) which cannot own a singleton class —
    /// `1.instance_eval { alias :foo :to_s }` must raise, mirroring `def`.
    /// Returns `Ok(None)` when no runtime cref is active so the caller applies
    /// its own lexical-class fallback.
    ///
    /// Unlike [`Self::class_context_id_opt`] — which reports a receiver
    /// context as `val.class()`, the receiver's ordinary class — this is the
    /// definition definee and so must not silently target the ordinary class.
    ///
    pub(crate) fn definee_class_id_opt(&self, globals: &mut Globals) -> Result<Option<ClassId>> {
        match self.lexical_class.last().unwrap().last().copied() {
            Some(cref) => match cref.context {
                DefinitionContext::Class(class_id) => Ok(Some(class_id)),
                DefinitionContext::Receiver(receiver) => {
                    Ok(Some(globals.store.get_singleton(receiver)?.id()))
                }
            },
            None => Ok(None),
        }
    }

    /// Lexical parent for `module Foo; end` / `class Foo; end` /
    /// `X = ...`. Walks the runtime cref stack (top-down) and returns
    /// the first entry tagged as a lexical push — i.e. one introduced
    /// by the `class`/`module` keyword or a `Kernel#load` wrap, but
    /// **not** one introduced by `class_exec` / `module_eval` /
    /// `instance_exec` (those push only to drive `def`'s default
    /// definee). If no lexical entry is on the stack, falls back to
    /// the current iseq's captured lexical context — the block-form
    /// case where the runtime push doesn't reflect a lexical change.
    pub(crate) fn lexical_context_class_id(&self, globals: &Globals) -> ClassId {
        // Walk only the *current* require/load frame (`lexical_class`
        // is a `Vec<Vec<Cref>>`; each outer entry is one require
        // boundary, each inner one a class/module/eval push). We must
        // not descend into the enclosing require's frame because that
        // would leak the requirer's lexical scope into the loaded
        // file.
        //
        // The walk stops at the first *runtime* (non-lexical) cref — a
        // `class_eval` / `class_exec` / `instance_eval` block push.
        // Entries beneath it belong to the *caller's* execution (e.g.
        // the `class Base` body that a Concern's `included do ... end`
        // block runs under via `base.class_eval(&block)`), and a block
        // boundary must not leak them into the block's definitions:
        // `module Foo; end` there defines under the block's *def-site*
        // lexical scope (CRuby's cref chain), which the fall-through
        // below computes from the executing iseq. (A runtime cref that
        // is itself the innermost entry never wins here by design —
        // only `def` retargets to it.)
        if let Some(crefs) = self.lexical_class.last() {
            for cref in crefs.iter().rev() {
                if !cref.is_lexical {
                    break;
                }
                if let DefinitionContext::Class(class_id) = cref.context {
                    return class_id;
                }
            }
        }
        self.definition_func_id(globals)
            .lexical_class(&globals.store)
    }

    /// Returns the lexical class nesting captured where the currently
    /// executing Ruby code was *written*, innermost first — CRuby's cref
    /// chain, which is what `Module.nesting` reports.
    ///
    /// The runtime cref stack cannot answer this: it is not pushed per
    /// call, so a method called from inside some *other* class body would
    /// see that body's scope rather than its own def-site nesting. The
    /// per-iseq `lexical_context` is exactly the def-site chain
    /// (outermost first), so it is the authority here.
    pub(crate) fn current_class_nesting(&self, globals: &Globals) -> Vec<ClassId> {
        // Skip our own builtin frame(s) to the Ruby code that asked.
        let fid = self.cfp().get_source_pos();
        let Some(mut iseq) = globals.store[fid].is_iseq() else {
            return vec![];
        };
        // A block carries no lexical context of its own; it is written
        // inside an enclosing body (a method body, a class body, a
        // string eval body or the top level), and inherits that scope.
        if globals.store[iseq].lexical_context.is_empty()
            && let Some(owner) = globals.store[globals.store.lexical_owner(fid)].is_iseq()
        {
            iseq = owner;
        }
        let mut nesting: Vec<_> = globals.store[iseq]
            .lexical_context
            .iter()
            .rev()
            .copied()
            .collect();
        // The cref of an `instance_eval "..."` body is the receiver's
        // class as it is now (see `instance_eval_frame`).
        if let Some((eval_iseq, receiver)) = self.instance_eval_frame(globals)
            && eval_iseq == iseq
            && let Some(top) = nesting.first_mut()
        {
            *top = receiver.class();
        }
        nesting
    }

    pub(crate) fn context_visibility(&self) -> Visibility {
        self.lexical_class
            .last()
            .unwrap()
            .last()
            .map(|cref| cref.visibility)
            .unwrap_or(self.toplevel_visibility)
    }

    /// Set the current default method visibility (bare `private` /
    /// `public` / `protected`). When the current lexical-class frame
    /// carries no `Cref` (top level, or a method body whose frame is
    /// empty) there is nothing to write to, so the toggle is recorded
    /// in `toplevel_visibility` instead of panicking.
    pub(crate) fn set_context_visibility(&mut self, visi: Visibility) {
        match self.lexical_class.last_mut().and_then(|f| f.last_mut()) {
            Some(cref) => cref.visibility = visi,
            None => self.toplevel_visibility = visi,
        }
    }
}

//
// error handlers
//
impl Executor {
    pub fn set_error(&mut self, err: MonorubyErr) {
        assert_eq!(self.exception, None);
        self.exception = Some(err);
    }

    pub(crate) fn take_error(&mut self) -> MonorubyErr {
        std::mem::take(&mut self.exception).unwrap()
    }

    /// Run `f` with the pending error (if any) set aside, rooted, and
    /// put it back afterwards. An error `f` leaves pending is dropped.
    pub(crate) fn with_pending_error_held<T>(&mut self, f: impl FnOnce(&mut Self) -> T) -> T {
        let held = self.exception.take();
        let is_held = held.is_some();
        self.held_errors.extend(held);
        let res = f(self);
        self.exception = if is_held {
            self.held_errors.pop()
        } else {
            None
        };
        res
    }

    pub(crate) fn discard_error(&mut self) {
        self.exception = None
    }

    /// The exception currently being handled (`$!`), fiber-local.
    pub(crate) fn errinfo(&self) -> Value {
        self.errinfo
    }

    pub(crate) fn set_errinfo(&mut self, val: Value) {
        self.errinfo = val;
    }

    ///
    /// Move the current in-flight error out of `exception` and stash it as
    /// the deferred unwind for frame *lfp*, so the frame's `ensure` body
    /// can run with an empty error slot. Restored by [`Self::finish_ensure`]
    /// at `EnsureEnd`.
    ///
    pub(crate) fn defer_unwind(&mut self, lfp: Lfp) {
        let err = self.take_error();
        // At most one deferred unwind per frame: replacing an existing
        // entry for the same frame means the previous (inner) `ensure`'s
        // `EnsureEnd` was bypassed by this new unwind and is abandoned.
        if let Some((top_lfp, slot)) = self.deferred_unwind.last_mut() {
            if *top_lfp == lfp {
                *slot = err;
                return;
            }
        }
        self.deferred_unwind.push((lfp, err));
        self.sync_deferred_top();
    }

    ///
    /// Follow the frames that were moved to the heap since their unwind
    /// was deferred. An `ensure` body that makes a closure (or a
    /// `Binding`) promotes its frame, and with it the frames outside it:
    /// the deferral keyed by the old stack address would then match none
    /// of the `EnsureEnd` / `Ret` / error-exit checks of its frame, which
    /// all see the heap copy — the parked `throw` or `Fiber#kill` was
    /// lost, and the entry outlived its frame. Called after every
    /// promotion on this executor's frame chain.
    ///
    pub(crate) fn rekey_promoted_deferrals(&mut self) {
        if self.deferred_unwind.is_empty() {
            return;
        }
        for (lfp, _) in &mut self.deferred_unwind {
            // SAFETY: a deferral belongs to a frame that is still running
            // its `ensure` (or an enclosing one): it is dropped when the
            // frame is left.
            if let Some(heap) = unsafe { lfp.promoted() } {
                *lfp = heap;
            }
        }
        self.sync_deferred_top();
    }

    /// Re-sync the [`Self::deferred_top_lfp`] mirror after any mutation of
    /// `deferred_unwind`.
    fn sync_deferred_top(&mut self) {
        self.deferred_top_lfp = self.deferred_unwind.last().map(|(l, _)| *l);
    }

    ///
    /// `EnsureEnd` hook for frame *lfp*. If the just-finished `ensure` body
    /// raised a new error, that error supersedes any deferred unwind for
    /// this frame (CRuby: a `raise`/`return`/`throw` in an `ensure`
    /// overrides the original). Otherwise the deferred unwind (if any) is
    /// re-raised. Returns `true` when an error is pending afterwards (the
    /// caller must re-enter `entry_raise`).
    ///
    pub(crate) fn finish_ensure(&mut self, lfp: Lfp) -> bool {
        let top_is_mine = matches!(self.deferred_unwind.last(), Some((l, _)) if *l == lfp);
        if self.exception.is_some() {
            if top_is_mine {
                self.deferred_unwind.pop();
                self.sync_deferred_top();
            }
            return true;
        }
        if top_is_mine {
            let (_, err) = self.deferred_unwind.pop().unwrap();
            self.sync_deferred_top();
            // `exception` is `None` here, so the `set_error` guard holds.
            self.set_error(err);
            return true;
        }
        false
    }

    ///
    /// [`Self::finish_ensure`] for a compiled `EnsureEnd` whose region has
    /// JIT-spliced non-local exits (`doc`: issue #1185). Classifies the
    /// deferred unwind so the compiled code can take its specialized
    /// teardown instead of re-raising:
    ///
    /// - `0`: nothing pending — continue on the normal path.
    /// - `1`: an error is pending (`ensure` body raised, superseding any
    ///   deferral; or the deferral is not one the compiled teardown can
    ///   deliver) — the caller re-enters `entry_raise`.
    /// - `2`: a spliced `break` — `val` is the break value; the caller runs
    ///   its `BlockBreakSpecialized` teardown.
    /// - `3`: a spliced non-local `return` targeting this frame's outermost
    ///   method frame — `val` is the return value; the caller runs its
    ///   `MethodRetSpecialized` teardown.
    ///
    /// The compiled `EnsureEnd` sees a deferral only when compiled code
    /// parked it (the splice): a VM-parked deferral means the frame is
    /// being *interpreted* through the handler, whose `EnsureEnd` is the VM
    /// opcode. The kind checks below are therefore belt-and-braces — any
    /// unexpected deferral re-raises through the generic machinery, which
    /// handles every kind.
    ///
    /// The deferred exit's target was checked against the compiled
    /// teardown's at the exit (`defer_block_break_at` /
    /// `defer_method_return_at`), before anything was torn down, so a
    /// deferral parked for this frame is by construction one its arm can
    /// deliver: classify by kind only.
    ///
    /// This used to re-check against *this* frame's own `outer()` /
    /// `outermost()` — what the exiting block's frame satisfies (the
    /// stage-1 same-frame splice) and what an intermediate host never
    /// does (a method host has no `outer`), so every stage-2 delivery
    /// took the re-raise instead of the arm.
    ///
    /// Codes: 0 nothing parked for this frame (continue); 1 an error is
    /// in flight (re-raise); 2 / 3 deliver the parked `break` / `return`
    /// with its value; 4 / 5 the same kinds *handed on* — when *brk_next*
    /// / *ret_next* names the next host owed an `ensure`, the deferral is
    /// re-keyed on it (the mirror follows, so that host's `EnsureEnd`
    /// gate sees it) and stays parked; the caller tears down into that
    /// host's landing. A next host that can no longer be entered by
    /// compiled code (captured to the heap since) puts the error back in
    /// flight for the generic unwind, which resumes from this frame with
    /// every frame below it still intact.
    ///
    pub(crate) fn finish_ensure_spliced(
        &mut self,
        lfp: Lfp,
        brk_next: Option<Lfp>,
        ret_next: Option<Lfp>,
    ) -> (u64, Value) {
        let top_is_mine = matches!(self.deferred_unwind.last(), Some((l, _)) if *l == lfp);
        if self.exception.is_some() {
            // The ensure body raised its own error: it supersedes the
            // deferred exit (CRuby semantics), exactly as `finish_ensure`.
            if top_is_mine {
                self.deferred_unwind.pop();
                self.sync_deferred_top();
            }
            return (1, Value::nil());
        }
        if !top_is_mine {
            return (0, Value::nil());
        }
        let (kind_code, next) = match self.deferred_unwind.last().unwrap().1.kind() {
            MonorubyErrKind::BlockBreak(..) => (2, brk_next),
            MonorubyErrKind::MethodReturn(..) => (3, ret_next),
            _ => (1, None),
        };
        if let Some(next) = next
            && kind_code != 1
        {
            let meta = next.meta();
            if meta.on_stack() && !meta.invalidated() {
                self.deferred_unwind.last_mut().unwrap().0 = next;
                self.sync_deferred_top();
                return (kind_code + 2, Value::nil());
            }
        }
        let (_, err) = self.deferred_unwind.pop().unwrap();
        self.sync_deferred_top();
        match err.kind() {
            MonorubyErrKind::BlockBreak(val, ..) if next.is_none() => (2, *val),
            MonorubyErrKind::MethodReturn(val, _) if next.is_none() => (3, *val),
            _ => {
                self.set_error(err);
                (1, Value::nil())
            }
        }
    }

    ///
    /// Drop a deferred unwind belonging to frame *lfp* when the frame is
    /// being left by a different control-flow path (its `EnsureEnd` will
    /// not run to consume it). No-op when the top entry is for another
    /// frame, so unrelated callers' deferrals are preserved.
    ///
    pub(crate) fn discard_deferred_unwind(&mut self, lfp: Lfp) {
        if let Some((top_lfp, _)) = self.deferred_unwind.last() {
            if *top_lfp == lfp {
                self.deferred_unwind.pop();
                self.sync_deferred_top();
            }
        }
    }

    pub(crate) fn pop_error_trace(&mut self) {
        self.exception.as_mut().unwrap().trace.pop();
    }

    pub(crate) fn exception(&self) -> Option<&MonorubyErr> {
        self.exception.as_ref()
    }

    /// Read-and-clear the call-style marker for the method_missing
    /// dispatch currently being executed (see the field docs).
    pub(crate) fn take_method_missing_style(&mut self) -> MethodMissingStyle {
        std::mem::take(&mut self.method_missing_style)
    }

    /// Mark the method_missing dispatch being set up as a plain one.
    pub(crate) fn reset_method_missing_vcall(&mut self) {
        self.method_missing_style = MethodMissingStyle::Plain;
    }

    pub(crate) fn take_ex_obj(&mut self, globals: &mut Globals) -> Value {
        let mut err = self.take_error();
        let explicit_cause = err.explicit_cause;
        // Re-raise of an existing exception object (`raise exc`): return
        // that object so its identity and instance variables are
        // preserved. CRuby only assigns a backtrace if the exception
        // doesn't have one yet, so fill the trace in only when empty —
        // where "empty" includes an explicit `set_backtrace(nil)`,
        // which clears the stored backtrace so the new raise
        // re-captures one at its own location.
        if let Some(mut orig) = err.original {
            let bt_id = IdentId::get_id("/backtrace");
            let cleared = globals
                .store
                .get_ivar(orig, bt_id)
                .is_some_and(|v| v.is_nil());
            if let Some(ex) = orig.is_exception_mut() {
                if ex.trace.is_empty() || cleared {
                    ex.trace = err.take_trace();
                }
            }
            if cleared {
                // Replace the memoized nil (which would shadow the
                // fresh capture in `Exception#backtrace`) with the
                // rendered new trace.
                let traces: Vec<String> = orig.is_exception().unwrap().trace_location(globals);
                let fresh = if traces.is_empty() {
                    Value::nil()
                } else {
                    Value::array_from_iter(traces.into_iter().map(Value::string))
                };
                let _ = globals.store.set_ivar(orig, bt_id, fresh);
            }
            return self.chain_cause(globals, orig, explicit_cause);
        }
        let v = match err.kind() {
            MonorubyErrKind::Load(path) => {
                // An empty path is a file that was found but failed to
                // load (CRuby leaves `LoadError#path` nil there).
                // CRuby's `rb_loaderror_with_path` keeps it in `@path`,
                // an ordinary instance variable.
                let path = if path.as_os_str().is_empty() {
                    None
                } else {
                    // The name as the bytes it is, in the encoding the
                    // message names it in (`kernel::name_load_error`).
                    use std::os::unix::ffi::OsStrExt;
                    let enc = match &err.raw_message {
                        Some((_, enc)) => *enc,
                        None => crate::value::Encoding::UTF8,
                    };
                    Some(Value::string_from_source_bytes(
                        path.as_os_str().as_bytes(),
                        enc,
                    ))
                };
                let v = Value::new_exception(err);
                if let Some(path) = path {
                    globals
                        .store
                        .set_ivar(v, IdentId::get_id("@path"), path)
                        .unwrap();
                }
                v
            }
            MonorubyErrKind::SystemExit(status) => {
                let status = *status;
                let v = Value::new_exception(err);
                globals
                    .store
                    .set_ivar(v, IdentId::get_id("/status"), Value::integer(status as i64))
                    .unwrap();
                v
            }
            MonorubyErrKind::NotMethod { name, receiver } => {
                let name = *name;
                let receiver = *receiver;
                let v = Value::new_exception(err);
                if let Some(name) = name {
                    globals
                        .store
                        .set_ivar(v, IdentId::_NAME, Value::symbol(name))
                        .unwrap();
                }
                if let Some(receiver) = receiver {
                    globals
                        .store
                        .set_ivar(v, IdentId::_RECEIVER, receiver)
                        .unwrap();
                }
                v
            }
            MonorubyErrKind::Name(name, receiver) => {
                // `#name` is the Symbol, or what the error carries in
                // its place (the String `undef_method` reports).
                let name = match err.payload {
                    Some((name, NAME_PAYLOAD)) => Some(name),
                    _ => name.map(Value::symbol),
                };
                let receiver = *receiver;
                let v = Value::new_exception(err);
                if let Some(name) = name {
                    globals.store.set_ivar(v, IdentId::_NAME, name).unwrap();
                }
                if let Some(receiver) = receiver {
                    globals
                        .store
                        .set_ivar(v, IdentId::_RECEIVER, receiver)
                        .unwrap();
                }
                v
            }
            MonorubyErrKind::LocalJump => {
                let payload = err.payload;
                let v = Value::new_exception(err);
                // CRuby's `rb_vm_localjump_error` sets both as ordinary
                // instance variables, `nil` / `:noreason` for an error
                // that carries no jump (`yield` without a block).
                let (val, reason) = payload.unwrap_or((Value::nil(), "noreason"));
                globals
                    .store
                    .set_ivar(v, IdentId::get_id("@exit_value"), val)
                    .unwrap();
                globals
                    .store
                    .set_ivar(
                        v,
                        IdentId::get_id("@reason"),
                        Value::symbol(IdentId::get_id(reason)),
                    )
                    .unwrap();
                v
            }
            MonorubyErrKind::StopIteration => {
                let payload = err.payload;
                let v = Value::new_exception(err);
                if let Some((val, _)) = payload {
                    globals
                        .store
                        .set_ivar(v, IdentId::get_id("/result"), val)
                        .unwrap();
                }
                v
            }
            MonorubyErrKind::Syntax => {
                // `SyntaxError#path`: the file the error was raised in,
                // taken from the first trace frame (nil for a directly
                // constructed SyntaxError, which has no trace).
                let path = match err.payload {
                    // A source that did not parse.
                    Some((path, crate::globals::SYNTAX_PATH_PAYLOAD)) => Some(path),
                    _ => err
                        .trace
                        .first()
                        .and_then(|(source_loc, _, _)| source_loc.as_ref())
                        .map(|(_, source)| crate::globals::source_path_value(source)),
                };
                let v = Value::new_exception(err);
                if let Some(path) = path {
                    globals
                        .store
                        .set_ivar(v, IdentId::get_id("@path"), path)
                        .unwrap();
                }
                v
            }
            MonorubyErrKind::Frozen(Some(receiver)) => {
                let receiver = *receiver;
                let v = Value::new_exception(err);
                globals
                    .store
                    .set_ivar(v, IdentId::_RECEIVER, receiver)
                    .unwrap();
                v
            }
            MonorubyErrKind::Key(Some((receiver, key))) => {
                let (receiver, key) = (*receiver, *key);
                let v = Value::new_exception(err);
                globals
                    .store
                    .set_ivar(v, IdentId::_RECEIVER, receiver)
                    .unwrap();
                globals
                    .store
                    .set_ivar(v, IdentId::get_id("/key"), key)
                    .unwrap();
                v
            }
            _ => {
                // `Encoding::InvalidByteSequenceError` is the one kind
                // that reaches here with a payload, and it needs five
                // *public* ivars: CRuby's message names only the
                // offending bytes, so its accessors have nothing to
                // parse the rest back out of. (`LocalJumpError` and
                // `StopIteration` carry theirs through their own arms
                // above.)
                let payload = err.payload;
                // An `Errno::*` raised from Rust (`MonorubyErr::from_io_err`
                // and friends) never runs `SystemCallError#initialize`,
                // which is what records `#errno`; take it from the
                // class's `Errno` constant, as CRuby's `rb_syserr_new`
                // hands it to `syserr_initialize`.
                let errno = match err.kind() {
                    MonorubyErrKind::Other(class_id) => globals.store.errno_of_class(*class_id),
                    _ => None,
                };
                let v = Value::new_exception(err);
                if let Some(errno) = errno {
                    globals
                        .store
                        .set_ivar(v, globals.store.errno_ivar(), errno)
                        .unwrap();
                }
                match payload {
                    // A `SystemCallError` that ends the process by a
                    // signal when uncaught (EPIPE on STDOUT): CRuby's
                    // hidden `signo` ivar.
                    Some((val, SIGNO_PAYLOAD)) => {
                        globals
                            .store
                            .set_ivar(v, IdentId::get_id(SIGNO_IVAR), val)
                            .unwrap();
                    }
                    Some((val, _)) => {
                        for (ivar, field) in ENC_ERR_IVARS.iter().zip(val.as_array().iter()) {
                            globals
                                .store
                                .set_ivar(v, IdentId::get_id(ivar), *field)
                                .unwrap();
                        }
                    }
                    None => {}
                }
                v
            }
        };
        self.chain_cause(globals, v, explicit_cause)
    }

    /// Record `v`'s cause. An explicit `cause:` keyword (`explicit_cause`,
    /// `Some(nil)` for `cause: nil`) takes precedence and suppresses the
    /// implicit chain. Otherwise, CRuby `exc_setup_cause`: if an exception
    /// is currently being handled (`$!`) and `v` is neither it nor already
    /// given a cause, record `$!` as `v`'s cause. `take_ex_obj` runs
    /// *before* the caller sets `$!` to the new exception, so `$!` here is
    /// the enclosing handler's exception.
    fn chain_cause(
        &mut self,
        globals: &mut Globals,
        mut v: Value,
        explicit_cause: Option<Value>,
    ) -> Value {
        // What `Marshal.dump` writes ahead of `bt_locations`, which CRuby
        // sets at the first raise (#2013).
        if v.is_exception()
            .is_some_and(|ex| ex.ivars_at_raise.is_none())
        {
            let slots = globals.store.ivar_slots_present(v);
            v.is_exception_mut().unwrap().ivars_at_raise = Some(slots);
        }
        let cause_id = IdentId::get_id("/cause");
        if let Some(cause) = explicit_cause {
            // `cause: nil` suppresses implicit chaining but keeps any cause
            // the exception already has; a non-nil cause overwrites it.
            if !cause.is_nil() {
                let _ = globals.store.set_ivar(v, cause_id, cause);
            }
            return v;
        }
        if globals.store.get_ivar(v, cause_id).is_none() {
            let active = self.errinfo;
            // No implicit chaining onto an exception that already sits
            // in `$!`'s own cause chain — re-raising `e1` while
            // rescuing an `e2` whose cause is `e1` must not create a
            // cycle (CRuby leaves `e1.cause` nil).
            if !active.is_nil()
                && active.id() != v.id()
                && !crate::builtins::kernel::cause_chain_contains(globals, active, v)
            {
                let _ = globals.store.set_ivar(v, cause_id, active);
            }
        }
        v
    }

    pub(crate) fn err_divide_by_zero(&mut self) {
        self.set_error(MonorubyErr::divide_by_zero());
    }

    pub(crate) fn push_error_location(
        &mut self,
        loc: Loc,
        sourceinfo: SourceInfoRef,
        fid: FuncId,
        frame_self: Value,
    ) {
        match &mut self.exception {
            Some(err) => {
                err.push_trace_with_self(loc, sourceinfo, fid, frame_self);
            }
            None => unreachable!(),
        };
    }

    //pub(crate) fn push_internal_error_location(&mut self, fid: FuncId) {
    //    match &mut self.exception {
    //        Some(err) => {
    //            err.push_internal_trace(fid);
    //        }
    //        None => unreachable!(),
    //    };
    //}

    ///
    /// Complete the pending exception's backtrace with the frames that
    /// are *above* the rescuing frame.
    ///
    /// The incremental `push_error_location` path only records the
    /// frames the exception actually unwinds through — from the raise
    /// site down to the frame whose `rescue` catches it. CRuby's
    /// backtrace additionally includes that frame's callers (the rest
    /// of the live stack at raise time). When an exception is raised and
    /// rescued within the same method those callers would otherwise be
    /// missing entirely.
    ///
    /// This is called once, at the catch point (`take_ex_obj` in
    /// `handle_error`'s rescue branch), while the caller frames are
    /// still live on the stack. It only walks the cheap
    /// `(loc, sourceinfo, fid)` tuples — no string formatting, which
    /// stays lazy in `Exception#backtrace`. Control-flow pseudo-errors
    /// (`MethodReturn` / `BlockBreak` / `Throw`) never reach this path,
    /// so they pay nothing.
    ///
    pub(crate) fn complete_backtrace_for_rescue(&mut self, store: &Store) {
        if self.exception.is_none() {
            return;
        }
        // Start at the rescuing frame (already recorded); walk its
        // callers via each inner frame's saved call-site pc, exactly
        // like `Kernel#caller`.
        let rescue_cfp = self.cfp();
        let mut inner_cfp = rescue_cfp;
        let mut cfp = match rescue_cfp.prev() {
            Some(prev) => prev,
            None => return,
        };
        loop {
            let func_id = cfp.lfp().func_id();
            if let Some(iseq_id) = store[func_id].is_iseq() {
                let info = &store[iseq_id];
                // The caller's suspended line: the call-site pc it saved
                // into its callee's cont-frame slot. Fall back to the
                // method's definition location when the slot is absent
                // or out of range (invoker boundary, unaudited path).
                let loc = {
                    let slot = inner_cfp.caller_pc_slot();
                    if slot != 0
                        && slot % 8 == 0
                        && let Some(pc) =
                            unsafe { crate::bytecode::BytecodePtr::from_raw(slot as *mut _) }
                        && info.contains_pc(pc)
                    {
                        let idx = info.get_pc_index(Some(pc)).to_usize();
                        Some(info.sourcemap[idx])
                    } else {
                        None
                    }
                }
                .unwrap_or(info.loc);
                if let Some(err) = &mut self.exception {
                    err.push_trace_with_self(
                        loc,
                        info.sourceinfo.clone(),
                        func_id,
                        cfp.lfp().self_val(),
                    );
                }
            }
            match cfp.prev() {
                Some(prev) => {
                    inner_cfp = cfp;
                    cfp = prev;
                }
                None => break,
            }
        }
    }
}

//
// handling fiber.
//
impl Executor {
    pub fn fiber_state(&self) -> FiberState {
        match self.rsp_save {
            None => FiberState::Created,
            Some(p) if p.as_ptr() as i64 == -1 => FiberState::Terminated,
            _ => FiberState::Suspended,
        }
    }

    pub fn save_rsp(&mut self, rsp: *mut u8) {
        self.rsp_save = Some(std::ptr::NonNull::new(rsp).unwrap());
    }

    /// Mark this fiber's executor dead without ever running (or after
    /// unwinding) its body — `Fiber#kill` on a created fiber.
    pub(crate) fn set_terminated(&mut self) {
        self.rsp_save = std::ptr::NonNull::new(-1i64 as *mut u8);
    }

    pub(crate) fn resuming_fiber(&self) -> Option<std::ptr::NonNull<Executor>> {
        self.resuming_fiber
    }

    pub(crate) fn set_resuming_fiber(&mut self, f: Option<std::ptr::NonNull<Executor>>) {
        self.resuming_fiber = f;
    }

    pub(crate) fn set_return_to(&mut self, f: std::ptr::NonNull<Executor>) {
        self.return_to = Some(f);
    }

    pub(crate) fn set_parent_fiber(&mut self, f: Option<std::ptr::NonNull<Executor>>) {
        self.parent_fiber = f;
    }

    pub(crate) fn is_yielding(&self) -> bool {
        self.yielding
    }

    pub(crate) fn set_yielding(&mut self, b: bool) {
        self.yielding = b;
    }

    pub(crate) fn is_fiber_blocking(&self) -> bool {
        self.fiber_blocking
    }

    pub(crate) fn set_fiber_blocking(&mut self, b: bool) {
        self.fiber_blocking = b;
    }

    pub(crate) fn is_killed(&self) -> bool {
        self.killed
    }

    pub(crate) fn set_killed(&mut self) {
        self.killed = true;
    }

    /// See the `switch_value` field.
    pub(crate) fn switch_value(&self) -> Value {
        self.switch_value
    }

    /// See the `switch_value` field.
    pub(crate) fn set_switch_value(&mut self, val: Value) {
        self.switch_value = val;
    }

    pub(crate) fn set_thread_root(&mut self, root: std::ptr::NonNull<Executor>) {
        self.thread_root = Some(root);
    }

    /// The root executor of the thread this executor runs on: itself for a
    /// root context, the recorded root for a fiber executor.
    pub(crate) fn thread_root_or_self(&self) -> std::ptr::NonNull<Executor> {
        self.thread_root
            .unwrap_or_else(|| std::ptr::NonNull::from(self))
    }

    pub(crate) fn thread_root(&self) -> Option<std::ptr::NonNull<Executor>> {
        self.thread_root
    }

    pub(crate) fn root_fiber_obj(&self) -> Option<Value> {
        self.root_fiber_obj
    }

    pub(crate) fn set_root_fiber_obj(&mut self, obj: Value) {
        self.root_fiber_obj = Some(obj);
    }

    pub(crate) fn inherited_storage(&self) -> Option<Value> {
        self.inherited_storage
    }

    pub(crate) fn set_inherited_storage(&mut self, storage: Value) {
        self.inherited_storage = Some(storage);
    }

    pub(crate) fn has_error(&self) -> bool {
        self.exception.is_some()
    }

    pub(crate) fn yield_fiber(&mut self, globals: &mut Globals, val: Value) -> Result<Value> {
        if self.parent_fiber.is_none() {
            return Err(MonorubyErr::fibererr(
                "attempt to yield on a not resumed fiber".to_string(),
            ));
        }
        let invoker = CODEGEN.with(|codegen| codegen.borrow().yield_fiber);
        let res = invoker(self as _, val);
        // Back in this fiber. The untraced path hands the result straight
        // on: a `Result` with a `MonorubyErr` in it is some 200 bytes to
        // move.
        if globals.trace.events & crate::builtins::tracepoint::event::FIBER_SWITCH == 0 {
            return self.yielded_back(res);
        }
        self.yielded_back_traced(globals, res)
    }

    /// `:fiber_switch`, in front of what the switch back brought.
    #[cold]
    #[inline(never)]
    fn yielded_back_traced(&mut self, globals: &mut Globals, res: Option<Value>) -> Result<Value> {
        let res = self.yielded_back(res);
        crate::builtins::tracepoint::fiber_switched(self, globals, res, None)
    }

    /// What the switch back into this fiber brought, from what the
    /// switch stub answered.
    #[inline(always)]
    fn yielded_back(&mut self, res: Option<Value>) -> Result<Value> {
        match res {
            Some(res) => Ok(res),
            // A null resume value is the exception-injection protocol
            // (`Fiber#raise` / `Fiber#kill` into a yielding fiber): the
            // injector stored the error in *this* fiber's executor before
            // switching in, exactly where the JIT-inlined yield's error
            // exit also reads it.
            None => {
                if self.has_error() {
                    Err(self.take_error())
                } else {
                    // SAFETY: parent_fiber is a valid Executor pointer while
                    // this fiber is suspended under its resumer.
                    Err(unsafe { self.parent_fiber.unwrap().as_mut().take_error() })
                }
            }
        }
    }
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
    if let Some(err) = std::mem::take(&mut child.exception) {
        // SAFETY: the return target is suspended (its context saved), so its
        // executor is valid and quiescent; its error slot is empty because a
        // suspended fiber cannot hold an in-flight exception.
        unsafe { target.as_mut().set_error(err) };
    }
    target.as_ptr()
}

// Handling constants.

impl Executor {
    ///
    /// Find Constant in current class context.
    ///
    /// This fn returns the value of the constant and the class id of the base object.
    /// It is necessary to check the base class for keeping cache consistency.
    ///
    pub(crate) fn find_constant(
        &mut self,
        globals: &mut Globals,
        site_id: ConstSiteId,
    ) -> Result<(Value, Option<Value>)> {
        self.find_constant_impl(globals, site_id, true)
    }

    ///
    /// Like [`Self::find_constant`], but the *final* constant name is resolved
    /// without falling back to `const_missing` — an undefined constant yields
    /// a `NameError` (mapped to `nil` by the `||=` / `&&=` check path) instead
    /// of invoking a user `const_missing` hook. The scope (module part) is
    /// still resolved normally, since evaluating `A::B` in `A::B::C ||= v` is
    /// an ordinary read that may legitimately fire `const_missing`. Matches
    /// CRuby, whose constant op-assign checks definedness without `const_missing`.
    ///
    pub(crate) fn find_constant_no_missing(
        &mut self,
        globals: &mut Globals,
        site_id: ConstSiteId,
    ) -> Result<(Value, Option<Value>)> {
        self.find_constant_impl(globals, site_id, false)
    }

    fn find_constant_impl(
        &mut self,
        globals: &mut Globals,
        site_id: ConstSiteId,
        final_missing: bool,
    ) -> Result<(Value, Option<Value>)> {
        let outer_site = self.const_read_site.replace(site_id);
        let res = self.find_constant_at_site(globals, site_id, final_missing);
        self.const_read_site = outer_site;
        res
    }

    fn find_constant_at_site(
        &mut self,
        globals: &mut Globals,
        site_id: ConstSiteId,
        final_missing: bool,
    ) -> Result<(Value, Option<Value>)> {
        let ConstSiteInfo {
            name,
            toplevel,
            mut prefix,
            base,
            ..
        } = globals.store[site_id].clone();
        // SAFETY: get_slot is safe to call here because we're accessing a valid slot
        // that was previously set by the bytecode compiler.
        let base = base.map(|base| unsafe { self.get_slot(base) }.unwrap());
        let current_func = self.method_func_id();
        let mut parent = if let Some(base) = base {
            base.expect_namespace(&globals.store)?.id()
        } else if toplevel {
            OBJECT_CLASS
        } else if prefix.is_empty() {
            // Lexical access (`Foo` with no qualifier): visibility is not
            // enforced. Constants are reachable from their own lexical
            // scope regardless of `private_constant`.
            let v = if final_missing {
                self.search_constant_checked(globals, name, current_func)?
            } else {
                match self.search_constant_no_missing(globals, name, current_func)? {
                    Some(v) => v,
                    None => return Ok((Value::nil(), None)),
                }
            };
            return Ok((v, None));
        } else {
            let parent = prefix.remove(0);
            self.search_constant_checked(globals, parent, current_func)?
                .expect_namespace(&globals.store)?
                .id()
        };
        for constant in prefix {
            // Each intermediate `Foo::Bar::...::Name` lookup is a qualified
            // access; enforce visibility for it as well. CRuby's
            // `rb_public_const_get` checks visibility *before* firing
            // autoload, so a `private_constant` registered on an
            // autoload entry rejects the access without ever invoking
            // `require`. Probe the ancestor chain non-triggering to
            // find the defining class, check visibility, then resolve
            // (triggering) only if visibility passes.
            let module = globals[parent].get_module();
            if let Some(defining) =
                Self::probe_constant_superclass_with_class(globals, module, constant)
            {
                check_constant_visibility(globals, defining, constant)?;
            }
            let val = self.get_qualified_constant_with_missing(globals, module, constant)?;
            parent = val.expect_namespace(&globals.store)?.id();
        }
        let module = globals[parent].get_module();
        if !final_missing {
            // `||=` / `&&=` definedness check on the (already-resolved) scope:
            // return the value if the constant exists on the ancestor chain,
            // otherwise `nil` — without invoking `const_missing`, and without
            // enforcing `private_constant` visibility (a bare op-assign target
            // is reachable like a definedness probe).
            let v = match self.get_constant_superclass_qualified(globals, module, name)? {
                Some(v) => v,
                None => Value::nil(),
            };
            return Ok((v, base));
        }
        if let Some(defining) = Self::probe_constant_superclass_with_class(globals, module, name) {
            if globals.store[defining].is_constant_private(name) {
                // A private constant routes through `const_missing` (CRuby
                // calls it), so a custom hook may intercept. If the hook
                // (default or `super`) raises, surface the "private
                // constant" NameError carrying the defining class and name.
                return match self.invoke_const_missing(globals, module, name) {
                    Ok(v) => Ok((v, base)),
                    Err(_) => {
                        let receiver = globals.store[defining].get_module().get();
                        Err(MonorubyErr::nameerr_showing(
                            format_args!(
                                "private constant {}::",
                                defining.get_name(&globals.store)
                            ),
                            name,
                            format_args!(" referenced"),
                            Some(receiver),
                        ))
                    }
                };
            }
        }
        let v = self.get_qualified_constant_with_missing(globals, module, name)?;
        Ok((v, base))
    }

    pub(crate) fn set_constant(
        &mut self,
        globals: &mut Globals,
        site_id: ConstSiteId,
        val: Value,
    ) -> Result<()> {
        let ConstSiteInfo {
            toplevel,
            base,
            mut prefix,
            name,
            source_loc,
            ..
        } = globals.store[site_id].clone();
        let mut parent = if let Some(base) = base {
            // SAFETY: get_slot is safe to call here because we're accessing a valid slot
            // that was previously set by the bytecode compiler.
            let base = unsafe { self.get_slot(base) }.unwrap();
            base.expect_namespace(&globals.store)?.id()
        } else if toplevel {
            OBJECT_CLASS
        } else if prefix.is_empty() {
            // CRuby semantics: an unqualified `X = …` assigns into the
            // *lexical* class — the cref captured at parse time — not the
            // runtime class context. The two diverge inside `class_eval` /
            // `module_eval` / `instance_eval` blocks (and `Struct.new(...) do
            // ... end`, which uses `module_eval` internally), where the
            // runtime context is the receiver but the lexical scope is the
            // block's enclosing scope. Mirror `find_constant` / `def`'s use
            // of the iseq-recorded lexical context.
            self.instance_eval_cref_for_definition(globals)?;
            self.definition_func_id(globals)
                .lexical_class(&globals.store)
        } else {
            let parent = prefix.remove(0);
            let current_func = self.method_func_id();
            self.search_constant_checked(globals, parent, current_func)?
                .expect_namespace(&globals.store)?
                .id()
        };
        // The scope `A::B` of `A::B::C = v` is an ordinary read: each
        // segment is looked up along the ancestors, with visibility
        // enforced, and falls back to `const_missing`, as in
        // `find_constant`.
        for constant in prefix {
            let module = globals[parent].get_module();
            if let Some(defining) =
                Self::probe_constant_superclass_with_class(globals, module, constant)
            {
                check_constant_visibility(globals, defining, constant)?;
            }
            parent = self
                .get_qualified_constant_with_missing(globals, module, constant)?
                .expect_namespace(&globals.store)?
                .id();
        }
        // `rb_const_set` checks the namespace first: a frozen class or
        // module takes no new constant.
        globals.store[parent]
            .get_module()
            .as_val()
            .ensure_not_frozen(&globals.store)?;
        // Re-initialization warning, matching CRuby's
        // `rb_const_set_visibility`: the same wording (and same `$stderr`
        // delivery) used by `Module#const_set` so mspec's `complain`
        // matcher catches both code-paths.
        let location = source_loc
            .as_ref()
            .map(|(file, line)| format!("{file}:{line}"));
        self.warn_already_initialized_constant(globals, parent, name, location);
        globals.set_constant(parent, name, val);
        if let Some((file, line)) = &source_loc {
            globals.store[parent].record_constant_location(name, file.clone(), *line);
        }
        let receiver = globals.store[parent].get_module().into();
        let site = source_loc.map(|(file, line)| HookSite::Line(file, line));
        self.invoke_const_added(globals, receiver, name, site)
    }

    /// Run `receiver.const_added(name)`, with `site` (the definition's
    /// location) visible to `caller_locations` inside the hook — see
    /// `hook_sites`.
    pub(crate) fn invoke_const_added(
        &mut self,
        globals: &mut Globals,
        receiver: Value,
        name: IdentId,
        site: Option<HookSite>,
    ) -> Result<()> {
        let pushed = site.is_some_and(|site| {
            self.hook_sites.push(site);
            true
        });
        let res = self.invoke_method_inner(
            globals,
            IdentId::CONST_ADDED,
            receiver,
            &[Value::symbol(name)],
            None,
            None,
        );
        if pushed {
            self.hook_sites.pop();
        }
        res?;
        Ok(())
    }

    ///
    /// Find and return a class variable with `name`.
    ///
    pub(crate) fn find_class_variable(
        &self,
        globals: &mut Globals,
        name: IdentId,
    ) -> Result<Value> {
        let parent = self.get_parent(globals)?;
        globals.get_class_variable(parent, name).map(|(_, v)| v)
    }

    ///
    /// [`Self::find_class_variable`] for a `LoadCvar` site, through the
    /// site's cache word (`cache`, the instruction's second word):
    /// `cvar_state << 32 | owner`, the class the name resolved to from
    /// this site's scope. While the state stands, nothing that decides the
    /// resolution has changed (`globals::cvar_state`): the walk up the
    /// ancestry, its "overtaken" check and the lexical scope walk are all
    /// skipped, and the read is one lookup in the owner's table.
    ///
    pub(crate) fn find_class_variable_cached(
        &self,
        globals: &mut Globals,
        name: IdentId,
        cache: &mut u64,
    ) -> Result<Value> {
        let state = crate::globals::cvar_state();
        if (*cache >> 32) as u32 == state
            && let Some(owner) = ClassId::from(*cache as u32)
            && let Some(v) = globals.own_class_variable(owner, name)
        {
            return Ok(v);
        }
        let parent = self.get_parent(globals)?;
        let (owner, v) = globals.get_class_variable(parent, name)?;
        *cache = ((state as u64) << 32) | owner.id().u32() as u64;
        Ok(v)
    }

    ///
    /// Set a class variable with `name` to `val` for a `StoreCvar` site:
    /// in the class that already defines it, else in the lexical parent,
    /// through the site's cache word (see [`Self::find_class_variable_cached`]).
    ///
    pub(crate) fn set_class_variable_cached(
        &self,
        globals: &mut Globals,
        name: IdentId,
        val: Value,
        cache: &mut u64,
    ) -> Result<()> {
        if (*cache >> 32) as u32 == crate::globals::cvar_state()
            && let Some(owner) = ClassId::from(*cache as u32)
        {
            // The owner has the variable (removing it moves the state),
            // so this store creates nothing and leaves the state alone.
            globals.set_class_variable(owner, name, val);
            return Ok(());
        }
        let parent = self.get_parent(globals)?;
        let owner = match globals.search_class_variables_superclass(parent, name) {
            Some((module, _)) => module,
            None => parent,
        };
        globals.set_class_variable(owner.id(), name, val);
        // Read after the store: creating the variable moved the state, and
        // from now on the name resolves to `owner` from this scope.
        *cache = ((crate::globals::cvar_state() as u64) << 32) | owner.id().u32() as u64;
        Ok(())
    }

    ///
    /// Get the parent module of the current context.
    ///
    /// Walks outward from the innermost running func along the static
    /// mother chain: a plain block defers to its enclosing method, but
    /// a receiver-anchored eval body (`class_eval("...")`) carries its
    /// own stamped `lexical_context` even though it *runs* as a block,
    /// so the runtime method frame must not be consulted directly.
    ///
    /// Singleton-class cref entries are skipped (CRuby's
    /// `vm_get_cvar_base`): `class << obj` bodies, `def self.f`, and
    /// `instance_eval("...")` — whose eval iseq's innermost entry
    /// stands for the receiver's singleton class — all resolve class
    /// variables in the enclosing non-singleton scope (or fail with
    /// the toplevel error).
    fn get_parent(&self, globals: &Globals) -> Result<Module> {
        let fid = self.cfp().lfp().func_id();
        if let Some(mut iseq_id) = globals.store[fid].is_iseq() {
            loop {
                let iseq = &globals.store[iseq_id];
                // The innermost entry of an `instance_eval "..."` body
                // is its singleton cref whether or not the receiver has
                // a singleton class yet.
                let skip = iseq.instance_eval_class.is_some() as usize;
                for parent in iseq.lexical_context.iter().rev().skip(skip) {
                    let module = globals[*parent].get_module();
                    if module.is_singleton().is_none() {
                        return Ok(module);
                    }
                }
                // Outward one enclosing body at a time: a string eval
                // body sits between a block written in it and the
                // method that called the eval.
                let enclosing = iseq.outer.unwrap_or(iseq.mother().0);
                if enclosing == iseq_id {
                    break;
                }
                iseq_id = enclosing;
            }
        }
        Err(MonorubyErr::runtimeerr(
            "class variable access from toplevel",
        ))
    }
}

impl Executor {
    /// Invoke method_added or singleton_method_added callback for `class_id`.
    pub(crate) fn invoke_method_added(
        &mut self,
        globals: &mut Globals,
        class_id: ClassId,
        name: IdentId,
        func_id: Option<FuncId>,
    ) -> Result<()> {
        // CRuby reports a redefined basic operation before running the
        // hook, at the line of the definition that replaced it. This is
        // the one place every `def` / `define_method` / `alias` /
        // `attr_*` passes through with an executor in hand, which is
        // what running `Warning.warn` needs — see
        // `Executor::warn_redefined_basic_ops`.
        let def_loc = func_id
            .and_then(|func_id| globals.store[func_id].is_iseq())
            .map(|iseq| {
                let info = &globals.store[iseq];
                format!(
                    "{}:{}",
                    info.sourceinfo.file_name(),
                    info.sourceinfo.get_line(&info.loc)
                )
            })
            .or_else(|| self.nearest_caller_location(&globals.store));
        self.warn_redefined_basic_ops(globals, def_loc)?;
        let module = globals.store[class_id].get_module();
        let (hook, receiver) = if let Some(original_obj) = module.is_singleton() {
            (IdentId::SINGLETON_METHOD_ADDED, original_obj)
        } else {
            (IdentId::METHOD_ADDED, module.into())
        };
        // `caller_locations` inside the hook must report the line of the
        // `def` that triggered it. The hook is dispatched through the
        // invoker, which writes no caller pc, so the location travels
        // out-of-band — see `hook_sites`.
        let pushed = func_id
            .and_then(|func_id| globals.store[func_id].is_iseq())
            .map(|iseq| {
                let info = &globals.store[iseq];
                HookSite::Loc(info.sourceinfo.clone(), info.loc)
            });
        let pushed = pushed.is_some_and(|site| {
            self.hook_sites.push(site);
            true
        });
        let res =
            self.invoke_method_inner(globals, hook, receiver, &[Value::symbol(name)], None, None);
        if pushed {
            self.hook_sites.pop();
        }
        res?;
        Ok(())
    }

    ///
    /// CRuby's `rb_vm_cref()` for a lookup made from native code: the
    /// refinement set of the nearest *user* Ruby frame at or outside the
    /// current one. Native frames are walked through, and so are the
    /// frames of monoruby's Ruby-written core builtins (`builtins/*.rb`),
    /// which are C frames in CRuby.
    ///
    /// This is the scope of what CRuby resolves *with* refinements
    /// although the lookup is not a call site of the running frame:
    ///
    /// - a call made with `CALL_PUBLIC` (`rb_funcallv_public`:
    ///   `inject(:+)`, `public_send`, `ARGF`'s forwarding) — see
    ///   [`Self::invoke_method_public`];
    /// - `&obj`: CRuby calls `#to_proc` in the caller's own iseq
    ///   (`vm_caller_setup_arg_block`), under that iseq's refinements;
    ///   monoruby passes the object through the block slot and converts
    ///   lazily, in whatever frame first needs the block;
    /// - `&:sym`: CRuby builds the proc at the call site with the site's
    ///   refinements captured (`refine_sym_proc_call`); monoruby carries
    ///   the bare Symbol and resolves the name when the block is yielded
    ///   to, from inside e.g. the Ruby-written `Array#map`;
    /// - `rb_respond_to` asked by a C extension, and the scope a `def`, a
    ///   class body or a `refine` block is evaluated in.
    ///
    /// Every *other* lookup is either a call site of the running frame
    /// ([`Self::site_refinements`]) or native code calling a method of
    /// its operand, which sees no refinement — see [`Self::find_method`].
    ///
    pub(crate) fn ruby_level_refinements(&self, globals: &Globals) -> RefinementSetId {
        if !globals.store.refinements().is_active() {
            return RefinementSetId::EMPTY;
        }
        Self::frame_refinements(globals, self.cfp)
    }

    /// The set for the nearest user frame at or outside *cfp*: native
    /// frames and the Ruby-written core's are walked through. `EMPTY`
    /// when there is no frame at all (an `at_exit` handler runs with the
    /// control-frame chain already torn down) or no such frame below.
    fn frame_refinements(globals: &Globals, cfp: Option<Cfp>) -> RefinementSetId {
        let mut cfp = cfp;
        while let Some(c) = cfp {
            let fid = c.lfp().func_id();
            if !globals.store[fid].meta().is_internal_builtin()
                && let Some(iseq) = globals.store[fid].is_iseq()
            {
                return globals.store.iseq_refinements(iseq);
            }
            cfp = c.prev();
        }
        RefinementSetId::EMPTY
    }

    ///
    /// The refinement set of the code *written* in the frame the
    /// interpreter is running — what a call site, an operator or an
    /// interpolation of that frame resolves under.
    ///
    /// Only a Ruby frame has one. Two kinds of frame answer `EMPTY`:
    ///
    /// - A **native** frame. A builtin calls the methods of its operands
    ///   as CRuby's C does, with `rb_funcall`, which no `using` reaches:
    ///   `[r, r1].sort` compares with the `<=>` the class defines, not the
    ///   one a refinement active where `sort` was called put in front of
    ///   it (#1998). The helpers the VM shares with the builtins
    ///   (`cmp_values`, `add_values`, …) read the scope here, so the same
    ///   helper is refinement-aware under `a <=> b` written in a refined
    ///   scope and blind under `Array#sort`.
    /// - One of monoruby's **Ruby-written core** methods
    ///   (`builtins/*.rb`). Those bodies are C in CRuby: `Array#map`'s own
    ///   `i += 1` is `rb_int_plus` and `Array#each`'s own `size` is
    ///   `RARRAY_LEN`. Resolving them against the scope that called the
    ///   builtin let a refined `Integer#+` end the loop after one
    ///   iteration (#1066) and a refined `Array#size` make `p 1` raise
    ///   (#2029).
    ///
    pub(crate) fn site_refinements(&self, globals: &Globals) -> RefinementSetId {
        // One load in a program that refines nothing.
        if !globals.store.refinements().is_active() {
            return RefinementSetId::EMPTY;
        }
        Self::frame_site_refinements(globals, self.cfp)
    }

    ///
    /// Whether the frame currently running is one of monoruby's Ruby-written
    /// core builtins (`builtins/*.rb`) — see [`Meta::set_internal_builtin`].
    ///
    pub(crate) fn in_internal_builtin(&self) -> bool {
        self.cfp
            .is_some_and(|c| c.lfp().meta().is_internal_builtin())
    }

    ///
    /// Whether an operator applied to a receiver of `class` must be handed
    /// to a user redefinition instead of being computed by the builtin.
    ///
    /// The redefinition twin of [`Self::site_refinements`], and it
    /// declines for the same reason: `Array#map`'s own `i += 1` is the
    /// library's code, and in CRuby it is C — `rb_int_plus`, which cannot
    /// see `Integer#+` being redefined at all. Letting the redefinition
    /// reach it ended the loop after one iteration and returned a silently
    /// short result (issue #1135).
    ///
    pub(crate) fn dispatch_redefined_op(
        &self,
        globals: &Globals,
        class: ClassId,
        op: IdentId,
    ) -> bool {
        globals.store.basic_op_redefined()
            && globals.store.basic_op_redefined_for(class, op)
            && !self.in_internal_builtin()
    }

    ///
    /// Whether the scope [`Self::site_refinements`] answers for — the
    /// code that wrote the operator being run — activated any refinement.
    ///
    ///
    /// [`Self::site_refinements`] of the frame that called the builtin
    /// currently running, for a builtin that stands in for something
    /// CRuby does at the call site itself (`Store::site_target`): the
    /// caller's set if that is a user frame, no refinement if the builtin
    /// was reached any other way.
    ///
    pub(crate) fn caller_site_refinements(&self, globals: &Globals) -> RefinementSetId {
        if !globals.store.refinements().is_active() {
            return RefinementSetId::EMPTY;
        }
        Self::frame_site_refinements(globals, self.cfp.and_then(|c| c.prev()))
    }

    fn frame_site_refinements(globals: &Globals, cfp: Option<Cfp>) -> RefinementSetId {
        let Some(cfp) = cfp else {
            return RefinementSetId::EMPTY;
        };
        let info = &globals.store[cfp.lfp().func_id()];
        match info.is_iseq() {
            Some(iseq) if !info.meta().is_internal_builtin() => {
                globals.store.iseq_refinements(iseq)
            }
            _ => RefinementSetId::EMPTY,
        }
    }

    pub(crate) fn in_refined_scope(&self, globals: &Globals) -> bool {
        !self.site_refinements(globals).is_empty()
    }

    ///
    /// The refinement set of the code that called the builtin currently
    /// running — what the reflective entry points (`send`, `respond_to?`,
    /// `method`, …) resolve under, and what `Module.used_refinements`
    /// reports.
    ///
    /// Called from user code, or through native frames from it, that is
    /// the nearest user frame's set. Called by one of monoruby's
    /// Ruby-written core methods it is no refinement at all: there
    /// `x.respond_to?(:m)` followed by `x.m` is the core's spelling of
    /// CRuby's `rb_check_funcall`, and `x.__send__(:m)` of `rb_funcall`,
    /// neither of which a `using` reaches (#2029). The core says
    /// `public_send` where CRuby says `rb_funcallv_public`, which does
    /// see the user's refinements ([`Self::ruby_level_refinements`]).
    ///
    pub(crate) fn caller_refinements(&self, globals: &Globals) -> RefinementSetId {
        if !globals.store.refinements().is_active() {
            return RefinementSetId::EMPTY;
        }
        if self.called_by_core() {
            return RefinementSetId::EMPTY;
        }
        Self::frame_refinements(globals, self.cfp.and_then(|c| c.prev()))
    }

    ///
    /// `using`: activate *added* in the calling scope.
    ///
    /// The write lands on the scope's *mother* iseq — the top level, a
    /// class/module body or an eval body, the only places `using` is
    /// legal — where every block written in that scope will read it.
    ///
    pub(crate) fn activate_refinements(
        &mut self,
        globals: &mut Globals,
        added: &[(ClassId, ClassId)],
    ) {
        if added.is_empty() {
            return;
        }
        let Some(scope) = self.caller_scope_iseq(globals) else {
            return;
        };
        let base = globals.store.iseq_refinements(scope);
        let set = globals.store.refinements_mut().activated(base, added);
        globals.store[scope].refinements = Some(set);
        // Every inline cache and every compiled entry resolved under the
        // old set. `using` runs once per scope at load time, so the blunt
        // global invalidation is the right trade (doc/refinements.md §6.1).
        if set != base {
            Globals::class_version_inc();
        }
    }

    ///
    /// Activate *refinement* in the calling scope for the duration of a
    /// `refine` block, returning what to restore afterwards.
    ///
    /// The refinement being defined is active inside its own block
    /// (CRuby), which is what lets a refined method call its siblings and
    /// what `Refinement#import_methods` relies on.
    ///
    pub(crate) fn begin_refine_block(
        &mut self,
        globals: &mut Globals,
        refined: ClassId,
        refinement: ClassId,
    ) -> Option<(ISeqId, Option<RefinementSetId>)> {
        let scope = self.caller_scope_iseq(globals)?;
        let saved = globals.store[scope].refinements;
        let base = globals.store.iseq_refinements(scope);
        let set = globals
            .store
            .refinements_mut()
            .activated(base, &[(refined, refinement)]);
        globals.store[scope].refinements = Some(set);
        Some((scope, saved))
    }

    pub(crate) fn end_refine_block(
        &mut self,
        globals: &mut Globals,
        saved: Option<(ISeqId, Option<RefinementSetId>)>,
    ) {
        if let Some((scope, saved)) = saved {
            globals.store[scope].refinements = saved;
        }
    }

    /// The iseq that a `using` executed by the caller of the currently
    /// running builtin must write its cell on — the calling body itself
    /// (see `Store::refinement_cell_owner`).
    fn caller_scope_iseq(&self, globals: &Globals) -> Option<ISeqId> {
        let caller = self.cfp().prev()?;
        let iseq = globals.store[caller.get_source_pos()].is_iseq()?;
        Some(globals.store.refinement_cell_owner(iseq))
    }

    ///
    /// Re-stamp every method defined in any of *owner*'s refinements with
    /// the set "the scope that ran `refine` ∪ all of *owner*'s
    /// refinements".
    ///
    /// A `def` inside `refine Foo do … end` snapshots what was activated
    /// when it ran, which cannot include a sibling `refine Bar do … end`
    /// that has not executed yet — but CRuby makes all of one module's
    /// refinements mutually visible from their method bodies. Running
    /// this at the end of each `refine` converges: by the last one, every
    /// body has the whole set.
    ///
    pub(crate) fn restamp_refinement_methods(&mut self, globals: &mut Globals, owner: ClassId) {
        // The owner's *own* refinements only. A module it includes may
        // host refinements too, but those are not visible from this
        // module's refined method bodies — only from a scope that
        // `using`s it (CRuby).
        let entries = globals.store.own_refinement_entries(owner);
        if entries.is_empty() {
            return;
        }
        let base = self.ruby_level_refinements(globals);
        let set = globals.store.refinements_mut().activated(base, &entries);
        let iseqs: Vec<ISeqId> = entries
            .iter()
            .flat_map(|(_, r)| {
                globals.store[*r]
                    .own_method_entries()
                    .into_iter()
                    .filter_map(|(_, fid, _)| fid)
                    .collect::<Vec<_>>()
            })
            .filter_map(|fid| globals.store[fid].is_iseq())
            .collect();
        for iseq in iseqs {
            globals.store[iseq].refinements = Some(set);
        }
    }

    ///
    /// Whether the body that called the currently running builtin is the
    /// file's top level — not a method, not a class/module body, and not
    /// nested in one.
    ///
    /// `main.using` is legal only there. A block counts as its lexical
    /// parent, so `[1].each { using R }` at the top level is allowed,
    /// exactly as CRuby has it.
    ///
    pub(crate) fn caller_is_toplevel(&self, globals: &Globals) -> bool {
        let Some(caller) = self.cfp().prev() else {
            return false;
        };
        let Some(iseq) = globals.store[caller.get_source_pos()].is_iseq() else {
            return false;
        };
        let mother = globals.store[iseq].mother().0;
        let fid = globals.store[mother].func_id();
        let info = &globals.store[fid];
        // A `class`/`module` body and a method body are both out. The top
        // level of a `Kernel#load(path, true)`-wrapped script is *in* —
        // it is still that file's top level, however the wrap rearranges
        // its lexical scope.
        !info.is_classdef() && !info.is_method()
    }

    /// The refinement set the definition site of a new method should
    /// snapshot — see `ISeqInfo::refinements`.
    pub(crate) fn definition_refinements(&self, globals: &Globals) -> RefinementSetId {
        self.ruby_level_refinements(globals)
    }

    /// The definition site of the innermost `method_added`-style hook
    /// currently running, if any. Unresolved: the caller turns it into a
    /// file and a line only if the backtrace walk actually needs it. See
    /// [`Self::hook_sites`].
    pub(crate) fn hook_site(&self) -> Option<&HookSite> {
        self.hook_sites.last()
    }

    /// Run *f* with *site* as the innermost hook site (see
    /// [`Self::hook_sites`]).
    pub(crate) fn with_hook_site<T>(&mut self, site: HookSite, f: impl FnOnce(&mut Self) -> T) -> T {
        self.hook_sites.push(site);
        let res = f(self);
        self.hook_sites.pop();
        res
    }

    /// Register a singleton method and invoke the singleton_method_added hook.
    pub(crate) fn add_singleton_method(
        &mut self,
        globals: &mut Globals,
        class_id: ClassId,
        name: IdentId,
        func_id: FuncId,
        visibility: Visibility,
    ) -> Result<()> {
        let singleton_id = globals.store.get_metaclass(class_id).id();
        self.add_method(globals, singleton_id, name, func_id, visibility)
    }

    /// Register a public method and invoke the method_added hook.
    pub(crate) fn add_public_method(
        &mut self,
        globals: &mut Globals,
        class_id: ClassId,
        name: IdentId,
        func_id: FuncId,
    ) -> Result<()> {
        self.add_method(globals, class_id, name, func_id, Visibility::Public)
    }

    /// Register a method with the given visibility and invoke the method_added hook.
    pub(crate) fn add_method(
        &mut self,
        globals: &mut Globals,
        class_id: ClassId,
        name: IdentId,
        func_id: FuncId,
        visibility: Visibility,
    ) -> Result<()> {
        globals.store.class_modify_check(class_id)?;
        globals.add_method(class_id, name, func_id, visibility);
        // Evict stale on-stack JIT frames *after* the store mutation and
        // *before* the `method_added` hook: if this definition redefined a
        // basic op, `set_bop_redefine` has just set the flags, and every JIT
        // frame currently on the stack (e.g. a caller whose inline integer
        // arithmetic follows the call that led here) must deopt on return
        // instead of resuming its compiled body — including inside the
        // `method_added` callback, which runs arbitrary Ruby. This funnel
        // covers every definition route (`def`, `Module#define_method`,
        // `alias`); checking before the store mutation (as the `def` path
        // used to) misses the very definition that sets the flags.
        Codegen::check_bop_redefine(self.cfp());
        self.invoke_method_added(globals, class_id, name, Some(func_id))
    }

    /// Like `add_method`, but records an explicit *original* definition
    /// name (used by `define_method` from a Method/UnboundMethod so that
    /// `Method#original_name` recovers the source method's name).
    pub(crate) fn add_method_with_original(
        &mut self,
        globals: &mut Globals,
        class_id: ClassId,
        name: IdentId,
        func_id: FuncId,
        visibility: Visibility,
        original_name: IdentId,
    ) -> Result<()> {
        globals.store.class_modify_check(class_id)?;
        globals.add_method_with_original(class_id, name, func_id, visibility, original_name, false);
        // BOP-redefinition eviction — see `add_method`.
        Codegen::check_bop_redefine(self.cfp());
        self.invoke_method_added(globals, class_id, name, Some(func_id))
    }

    /// Create an alias and invoke the method_added hook.
    pub(crate) fn alias_method_for_class(
        &mut self,
        globals: &mut Globals,
        class_id: ClassId,
        new_name: IdentId,
        old_name: IdentId,
    ) -> Result<()> {
        self.define_alias(globals, class_id, new_name, old_name, false)
    }

    /// Create an alias (*twin*: one that names itself, see
    /// `Globals::alias_method_for_class`) and invoke the method_added hook.
    pub(crate) fn define_alias(
        &mut self,
        globals: &mut Globals,
        class_id: ClassId,
        new_name: IdentId,
        old_name: IdentId,
        twin: bool,
    ) -> Result<()> {
        globals.store.class_modify_check(class_id)?;
        globals.alias_method_for_class(class_id, new_name, old_name, twin)?;
        // BOP-redefinition eviction (`alias_method :+, :other`) — see `add_method`.
        Codegen::check_bop_redefine(self.cfp());
        self.invoke_method_added(globals, class_id, new_name, None)
    }

    /// Define an attr_reader and invoke the method_added hook.
    pub(crate) fn define_attr_reader(
        &mut self,
        globals: &mut Globals,
        class_id: ClassId,
        method_name: IdentId,
        visi: Visibility,
    ) -> Result<IdentId> {
        globals.store.class_modify_check(class_id)?;
        let ivar_name = self.attr_ivar_name(&globals.store, method_name);
        let (name, func_id) = globals.define_attr_reader_of(class_id, method_name, ivar_name, visi);
        self.record_attr_def_site(globals, func_id);
        self.invoke_method_added(globals, class_id, name, None)?;
        Ok(name)
    }

    /// Define an attr_writer and invoke the method_added hook.
    pub(crate) fn define_attr_writer(
        &mut self,
        globals: &mut Globals,
        class_id: ClassId,
        method_name: IdentId,
        visi: Visibility,
    ) -> Result<IdentId> {
        globals.store.class_modify_check(class_id)?;
        let ivar_name = self.attr_ivar_name(&globals.store, method_name);
        let (name, func_id) = globals.define_attr_writer_of(class_id, method_name, ivar_name, visi);
        self.record_attr_def_site(globals, func_id);
        self.invoke_method_added(globals, class_id, name, None)?;
        Ok(name)
    }

    /// The instance variable behind the attribute *method_name* an
    /// `attr_*` call is defining: `@name` — except that in a file with
    /// the `# monoruby-hidden-ivars: true` magic comment, `attr_reader
    /// :__name` is over the hidden `/__name`, the variable the file's
    /// own `@__name` names (`BytecodeGen::ivar_ident`).
    fn attr_ivar_name(&self, store: &Store, method_name: IdentId) -> IdentId {
        if method_name.name_starts_with(b"__")
            && self
                .nearest_caller_site(store)
                .is_some_and(|(sourceinfo, _)| sourceinfo.hidden_ivars)
        {
            IdentId::get_id(&format!("/{}", method_name.get_name()))
        } else {
            IdentId::add_ivar_prefix(method_name)
        }
    }

    /// Remember where the `attr_*` call that defined *func_id* was
    /// written, so `#source_location` and `#inspect` can report it.
    /// An attribute method has no iseq to carry it (#1517).
    fn record_attr_def_site(&self, globals: &mut Globals, func_id: FuncId) {
        if let Some(site) = self.nearest_caller_site(&globals.store) {
            globals.store[func_id].set_def_site(site);
        }
    }

    /// Invoke method_removed or singleton_method_removed callback for `class_id`.
    pub(crate) fn invoke_method_removed(
        &mut self,
        globals: &mut Globals,
        class_id: ClassId,
        name: IdentId,
    ) -> Result<()> {
        let module = globals.store[class_id].get_module();
        let (hook, receiver) = if let Some(original_obj) = module.is_singleton() {
            (IdentId::SINGLETON_METHOD_REMOVED, original_obj)
        } else {
            (IdentId::METHOD_REMOVED, module.into())
        };
        self.invoke_method_inner(globals, hook, receiver, &[Value::symbol(name)], None, None)?;
        Ok(())
    }

    /// Invoke method_undefined or singleton_method_undefined callback for `class_id`.
    pub(crate) fn invoke_method_undefined(
        &mut self,
        globals: &mut Globals,
        class_id: ClassId,
        name: IdentId,
    ) -> Result<()> {
        let module = globals.store[class_id].get_module();
        let (hook, receiver) = if let Some(original_obj) = module.is_singleton() {
            (IdentId::SINGLETON_METHOD_UNDEFINED, original_obj)
        } else {
            (IdentId::METHOD_UNDEFINED, module.into())
        };
        self.invoke_method_inner(globals, hook, receiver, &[Value::symbol(name)], None, None)?;
        Ok(())
    }

    ///
    /// Return the *FuncId* whose `lexical_context` should be inherited when a
    /// method is defined in the current frame.
    ///
    /// In the common case this is the enclosing method (the outermost LFP).
    /// However, when we are executing inside a string `eval` /
    /// `class_eval` / `module_eval` / `instance_eval`, the immediate frame's
    /// iseq carries a dedicated `lexical_context` (seeded by
    /// `compile_script_eval`) which must take precedence over the caller's
    /// context, otherwise methods defined via string-eval cannot resolve
    /// class variables / constants scoped to the eval's receiver.
    ///
    /// The frame of an `instance_eval "..."` body, when the nearest
    /// Ruby frame is one: its iseq and its receiver.
    ///
    /// CRuby's cref for such a body holds the *receiver* and a
    /// "singleton" flag, not a class: constants are read through
    /// `CLASS_OF(self)` (`CREF_CLASS`) and the singleton class is made
    /// only when something is defined (`CREF_CLASS_FOR_DEFINITION`).
    /// Here the body's innermost `lexical_context` entry stands for
    /// that cref and is re-stamped as the receiver's class moves: by
    /// [`Self::instance_eval_cref_refresh`] where the nesting is read,
    /// by [`Self::instance_eval_cref_for_definition`] where it is
    /// defined into.
    fn instance_eval_frame(&self, globals: &Globals) -> Option<(ISeqId, Value)> {
        let lfp = self.cfp().nearest_ruby_frame().lfp();
        // A block written in the body shares its cref (and, unless it
        // was rebound, its receiver).
        let fid = globals.store.lexical_owner(lfp.func_id());
        let iseq = globals.store[fid].is_iseq()?;
        globals.store[iseq].instance_eval_class?;
        Some((iseq, lfp.self_val()))
    }

    /// `CREF_CLASS` of an `instance_eval "..."` body: the receiver's
    /// class as it is now — its singleton class once it has one.
    pub(crate) fn instance_eval_cref_refresh(&self, globals: &mut Globals) {
        if let Some((iseq, receiver)) = self.instance_eval_frame(globals)
            && let Some(top) = globals.store[iseq].lexical_context.last_mut()
        {
            *top = receiver.class();
        }
    }

    /// `CREF_CLASS_FOR_DEFINITION` of an `instance_eval "..."` body: a
    /// constant, a class or a method defined there lands on the
    /// receiver's singleton class, which is made now — a TypeError for
    /// a receiver that cannot have one.
    pub(crate) fn instance_eval_cref_for_definition(&self, globals: &mut Globals) -> Result<()> {
        if let Some((iseq, receiver)) = self.instance_eval_frame(globals) {
            let singleton = globals.store.get_singleton(receiver)?.id();
            if let Some(top) = globals.store[iseq].lexical_context.last_mut() {
                *top = singleton;
            }
        }
        Ok(())
    }

    pub(crate) fn definition_func_id(&self, globals: &Globals) -> FuncId {
        let current = self.method_func_id();
        // A block written in a string eval body defines into that body's
        // scope (`Store::lexical_owner`).
        let frame = globals.store.lexical_owner(self.cfp().lfp().func_id());
        if frame != current
            && let Some(iseq) = globals.store[frame].is_iseq()
            && !globals.store[iseq].lexical_context.is_empty()
        {
            frame
        } else {
            current
        }
    }

    /// Whether the current execution point sits directly inside a
    /// *method* body (walking out of def-transparent eval frames), so
    /// a `def` here is a nested definition.
    fn def_in_method_body(&self, globals: &Globals) -> bool {
        let mut fid = self.cfp().lfp().func_id();
        // A `def` in eval'd source behaves as if written at the
        // eval site, so walk out of def-transparent eval frames
        // (receiver-anchored `class_eval` / `instance_eval`
        // string bodies are not transparent — see
        // `ISeqInfo::is_eval`).
        while let Some(iseq) = globals.store[fid].is_iseq()
            && globals.store[iseq].is_eval
            && let Some(outer) = globals.store[iseq].outer
        {
            fid = globals.store[outer].func_id();
        }
        // A `define_method` body is a block-style func promoted to a
        // method (its static Meta carries the proc-method bit): a `def`
        // inside it is a nested definition too.
        globals.store[fid].is_method() || globals.store[fid].meta().is_proc_method()
    }

    /// The definee a plain `def` at the current execution point
    /// targets — CRuby's cref class. Inside a method body, this is the
    /// cref captured when that method was installed
    /// (`ISeqInfo::nested_definee`); elsewhere it is the runtime class
    /// context (class/module body, `class_eval` / `instance_eval`
    /// receiver, or Object at the top level).
    pub(crate) fn plain_def_definee(&mut self, globals: &mut Globals) -> Result<ClassId> {
        let cref = self.get_class_context();
        // A `def` executed directly inside a *method* body is a nested
        // definition: its definee is the cref captured at the enclosing
        // method's definition (not the runtime cref, which may be a
        // caller's `instance_eval` / `class_eval` context leaking in
        // through the shared cref stack). A `def` in any other frame
        // (class/module body, `class_eval` / `instance_eval` block, or
        // the top level) uses the runtime cref.
        let in_method_body = self.def_in_method_body(globals);
        Ok(if in_method_body {
            let method_fid = self.method_func_id();
            if let Some(iseq) = globals.store[method_fid].is_iseq()
                && let Some(cref_class) = globals.store[iseq].nested_definee
            {
                cref_class
            } else {
                // No captured cref (a body installed outside the normal
                // def paths, e.g. an UnboundMethod re-bound elsewhere):
                // approximate with the owner class, falling back to the
                // lexical class — and never a singleton owner, since a
                // `def expr.m` body's cref is its surrounding scope.
                match globals.store[method_fid].owner_class().last() {
                    Some(&owner) if globals.store[owner].get_module().is_singleton().is_none() => {
                        owner
                    }
                    _ => self.lexical_context_class_id(globals),
                }
            }
        } else {
            match cref.context {
                DefinitionContext::Class(class_id) => class_id,
                DefinitionContext::Receiver(receiver) => {
                    globals.store.get_singleton(receiver)?.id()
                }
            }
        })
    }

    pub(crate) fn define_method(
        &mut self,
        globals: &mut Globals,
        name: IdentId,
        func: FuncId,
    ) -> Result<Value> {
        // In an `instance_eval "..."` body the method goes to the
        // receiver's singleton class, which its nesting then names.
        self.instance_eval_cref_for_definition(globals)?;
        let current_func = self.definition_func_id(globals);
        if let Some(iseq) = globals.store[func].is_iseq() {
            // Inherit the enclosing method's lexical context. The
            // enclosing frame may be a builtin (e.g. `class_eval` body
            // running inside an mspec wrapper); in that case, fall back
            // to an empty context rather than panicking on `iseq()`.
            let parent_ctx = match globals.store[current_func].is_iseq() {
                Some(parent) => globals.store[parent].lexical_context.clone(),
                None => Vec::new(),
            };
            globals.store[iseq].set_lexical_context(parent_ctx);
        } else {
            runtime::_dump_stacktrace(self, globals);
            return Err(MonorubyErr::runtimeerr(format!(
                "define func: {:?} {:016x}",
                name,
                (func.get() as u64) + ((name.get() as u64) << 32)
            )));
        }
        // The new body resolves under the refinement set as it stands
        // *now* — `def` snapshots (doc/refinements.md §7.1).
        let refinements = self.definition_refinements(globals);
        if let Some(iseq) = globals.store[func].is_iseq() {
            globals.store[iseq].refinements = Some(refinements);
        }
        let cref = self.get_class_context();
        let in_method_body = self.def_in_method_body(globals);
        let class_id = self.plain_def_definee(globals)?;
        // The freshly installed method captures this cref: a nested
        // `def` in its body lands in the same class.
        if let Some(iseq) = globals.store[func].is_iseq() {
            globals.store[iseq].nested_definee = Some(class_id);
        }
        // Defining a method modifies the target class/module; a frozen one
        // raises FrozenError, about the attached object for a singleton
        // class (`Store::class_modify_check`, also run by `add_method`).
        // An object frozen after its singleton class was made froze that
        // class with it (`Object#freeze`), so one check covers both.
        globals.store.class_modify_check(class_id)?;
        if cref.module_function {
            self.add_method(globals, class_id, name, func, Visibility::Private)?;
            self.add_singleton_method(globals, class_id, name, func, cref.visibility)?;
        } else {
            // A nested `def` inside a method body resets the visibility to
            // public (CRuby resets the def-visibility scope on method
            // entry); every other frame keeps the current default (a
            // class-body toggle, or the top-level `private` default).
            let default_visibility = if in_method_body {
                Visibility::Public
            } else {
                cref.visibility
            };
            // Object-lifecycle hooks (`initialize`, `initialize_copy`, …)
            // and `respond_to_missing?` are always private when defined,
            // regardless of the current default visibility (CRuby's
            // `def` forces this via `rb_method_entry_make`).
            let visibility = if crate::globals::method::is_always_private_method(name) {
                Visibility::Private
            } else {
                default_visibility
            };
            self.add_method(globals, class_id, name, func, visibility)?;
        }
        // BOP-redefinition eviction fires inside `add_method` (after the store
        // mutation, before the `method_added` hook) — see the comment there.
        Ok(Value::nil())
    }
}

// Invokation of methods and blocks.

impl Executor {
    ///
    /// Find method *name* for object *obj*, as native code calling it
    /// finds it: CRuby's `rb_funcall` / `rb_check_funcall`, which see no
    /// refinement whatever scope the builtin was called from.
    ///
    /// `[r, r1].sort` compares with the `<=>` the class defines, `puts r`
    /// prints what its `to_s` answers and `a, b = r` asks its `to_ary`,
    /// not the ones a refinement active at the call site put in front of
    /// them (#1998). A method call, an operator or an interpolation
    /// *written* in Ruby code resolves with [`Self::find_method_at_site`]
    /// instead, and the few native calls CRuby makes with `CALL_PUBLIC`
    /// (`rb_funcallv_public`: `inject(:+)`, a `Symbol#to_proc` proc) ask
    /// for the scope explicitly — see [`Self::invoke_method_public`].
    ///
    /// If not found, return MethodNotFound error.
    ///
    pub fn find_method(
        &mut self,
        globals: &mut Globals,
        recv: Value,
        func_name: IdentId,
        is_func_call: bool,
    ) -> Result<FuncId> {
        self.find_method_in(
            globals,
            recv,
            func_name,
            is_func_call,
            RefinementSetId::EMPTY,
        )
    }

    ///
    /// Find method *name* for object *obj*, called by code written in the
    /// frame the interpreter is running: under the refinements of that
    /// scope ([`Self::site_refinements`]).
    ///
    pub(crate) fn find_method_at_site(
        &mut self,
        globals: &mut Globals,
        recv: Value,
        func_name: IdentId,
        is_func_call: bool,
    ) -> Result<FuncId> {
        // `EMPTY` — every scope in a program that never refines anything
        // — takes the same path as before.
        let set = self.site_refinements(globals);
        let fid = self.find_method_in(globals, recv, func_name, is_func_call, set)?;
        Ok(globals.store.site_target(func_name, set, fid))
    }

    ///
    /// Find method *name* for object *obj* as seen from a scope whose
    /// activated refinements are *set*.
    ///
    pub(crate) fn find_method_in(
        &mut self,
        globals: &mut Globals,
        recv: Value,
        func_name: IdentId,
        is_func_call: bool,
        set: RefinementSetId,
    ) -> Result<FuncId> {
        // Use the IC class (BOOL_CLASS for bools) so the VM caches a
        // single class id for `true` / `false` receivers. Lookup on
        // BOOL_CLASS is implemented in `check_method_for_class` and only
        // succeeds when both `TrueClass` and `FalseClass` resolve to the
        // same `FuncId`; otherwise it falls back to the per-class lookup.
        let class_id = recv.class_for_ic();
        let entry = globals
            .store
            .check_method_with_refinements(class_id.id(), func_name, set)
            .or_else(|| {
                if class_id == CachedClass::BOOL {
                    globals
                        .store
                        .check_method_with_refinements(recv.class(), func_name, set)
                } else {
                    None
                }
            });
        match entry {
            Some(entry) => {
                match entry.visibility() {
                    Visibility::Private => {
                        if !is_func_call {
                            return Err(MonorubyErr::private_method_called(
                                globals, func_name, recv,
                            ));
                        }
                    }
                    Visibility::Protected if !is_func_call => {
                        // An FCALL (implicit receiver, and every internal
                        // rb_funcall-style invocation such as the `inherited`
                        // / `const_added` hooks) bypasses the protected check
                        // exactly as it bypasses the private one — CRuby's
                        // rb_funcallv dispatches with FCALL, which skips both.
                        //
                        // For receiver-qualified calls, CRuby permits a
                        // protected call when the caller's self is_a? the
                        // method's DEFINING class/module
                        // (vm_call_method_each_type:
                        // rb_obj_is_kind_of(cfp->self, me->defined_class)) —
                        // not the receiver's class. The two diverge between
                        // sibling subclasses (a Base-defined protected method
                        // called on an A from inside a B must be allowed) and
                        // for module-defined protected methods, where the
                        // receiver's class check rejected calls CRuby accepts
                        // (ActiveRecord::Calculations#aggregate_column called
                        // across Relation subclasses). Fall back to the
                        // receiver-class rule when no owner is recorded.
                        let caller_self = self.cfp().lfp().self_val();
                        let owners = entry
                            .func_id()
                            .map(|fid| globals.store[fid].owner_class())
                            .unwrap_or(&[]);
                        // Every definition path records an owner
                        // (`add_method_inner`), so `owners` is only empty for
                        // a func-id-less placeholder entry — which cannot be
                        // called anyway (the match below reports it as method
                        // not found); denying it here is fine.
                        let allowed = owners
                            .iter()
                            .any(|c| caller_self.is_kind_of(&globals.store, *c));
                        if !allowed {
                            return Err(MonorubyErr::protected_method_called(
                                globals, func_name, recv,
                            ));
                        }
                    }
                    _ => {}
                }
                match entry.func_id() {
                    Some(func_id) => Ok(func_id),
                    None => Err(MonorubyErr::method_not_found(globals, func_name, recv)),
                }
            }
            None => Err(MonorubyErr::method_not_found(globals, func_name, recv)),
        }
    }

    ///
    /// Invoke method for *receiver* and *method*, as native code calls it
    /// (`rb_funcall`: no refinement, see [`Self::find_method`]).
    ///
    pub(crate) fn invoke_method(
        &mut self,
        globals: &mut Globals,
        method: IdentId,
        is_func_call: bool,
        receiver: Value,
        args: &[Value],
        bh: Option<BlockHandler>,
        kw_args: Option<Hashmap>,
    ) -> Option<Value> {
        self.invoke_method_styled(
            globals,
            method,
            is_func_call,
            receiver,
            args,
            bh,
            kw_args,
            MethodMissingStyle::Plain,
            false,
        )
    }

    ///
    /// [`Self::invoke_method`] for a call the code of the running frame
    /// wrote — `pattern === value` behind `case` / `when` and `rescue`,
    /// which CRuby dispatches with the refinements of that scope
    /// (`check_match`: `rb_vm_call_with_refinements`).
    ///
    pub(crate) fn invoke_method_site(
        &mut self,
        globals: &mut Globals,
        method: IdentId,
        is_func_call: bool,
        receiver: Value,
        args: &[Value],
    ) -> Option<Value> {
        self.invoke_method_styled(
            globals,
            method,
            is_func_call,
            receiver,
            args,
            None,
            None,
            MethodMissingStyle::Plain,
            true,
        )
    }

    ///
    /// [`Self::invoke_method`], with the way the call was written for
    /// the `method_missing` a failed lookup falls back to (`missing`),
    /// and whether it resolves as a call site of the running frame does
    /// (`at_site`, [`Self::find_method_at_site`]). `method_missing`
    /// itself is always found as `rb_funcall` finds it.
    ///
    fn invoke_method_styled(
        &mut self,
        globals: &mut Globals,
        method: IdentId,
        is_func_call: bool,
        receiver: Value,
        args: &[Value],
        bh: Option<BlockHandler>,
        kw_args: Option<Hashmap>,
        missing: MethodMissingStyle,
        at_site: bool,
    ) -> Option<Value> {
        let found = if at_site {
            self.find_method_at_site(globals, receiver, method, is_func_call)
        } else {
            self.find_method(globals, receiver, method, is_func_call)
        };
        let func_id = match found {
            Ok(id) => id,
            Err(original_err) => {
                // Fall back to method_missing, matching CRuby behavior.
                self.method_missing_style = missing;
                match self.find_method(globals, receiver, IdentId::METHOD_MISSING, true) {
                    Ok(mm_func_id) => {
                        // On the stack for the usual few arguments: this is
                        // Rails' config access path (17 a request on
                        // railsbench), and the Vec was one of its mallocs.
                        let mut mm_args: smallvec::SmallVec<[Value; 8]> =
                            smallvec::SmallVec::with_capacity(args.len() + 1);
                        mm_args.push(Value::symbol(method));
                        mm_args.extend_from_slice(args);
                        return self
                            .invoke_func(globals, mm_func_id, receiver, &mm_args, bh, kw_args);
                    }
                    Err(_) => {
                        self.set_error(original_err);
                        return None;
                    }
                }
            }
        };
        self.invoke_func(globals, func_id, receiver, args, bh, kw_args)
    }

    ///
    /// Invoke method for *receiver* and *method*.
    ///
    pub(crate) fn invoke_method_simple(
        &mut self,
        globals: &mut Globals,
        method: IdentId,
        receiver: Value,
        args: &[Value],
    ) -> Option<Value> {
        self.invoke_method(globals, method, false, receiver, args, None, None)
    }

    ///
    /// Invoke method for *receiver* and *method*.
    ///
    /// Funcall semantics (CRuby's `rb_funcall`): private methods are
    /// reachable and no refinement is seen. For the visibility-honouring
    /// dispatch (`rb_funcallv_public`) use [`Self::invoke_method_public`].
    ///
    pub(crate) fn invoke_method_inner(
        &mut self,
        globals: &mut Globals,
        method: IdentId,
        receiver: Value,
        args: &[Value],
        bh: Option<BlockHandler>,
        kw_args: Option<Hashmap>,
    ) -> Result<Value> {
        self.invoke_method_in(
            globals,
            method,
            receiver,
            args,
            bh,
            kw_args,
            true,
            RefinementSetId::EMPTY,
        )
    }

    ///
    /// Invoke method for *receiver* and *method* as CRuby's
    /// `rb_funcallv_public` does: only a public method is callable, and
    /// it is looked up under [`Self::public_funcall_refinements`]. That
    /// is how `[r, r].inject(:+)` reaches a `+` that only a refinement
    /// gives `R` although `[r, r].sum` does not.
    ///
    pub(crate) fn invoke_method_public(
        &mut self,
        globals: &mut Globals,
        method: IdentId,
        receiver: Value,
        args: &[Value],
        bh: Option<BlockHandler>,
        kw_args: Option<Hashmap>,
    ) -> Result<Value> {
        let set = self.public_funcall_refinements(globals, receiver, method);
        self.invoke_method_in(globals, method, receiver, args, bh, kw_args, false, set)
    }

    ///
    /// The refinements `rb_funcallv_public(recv, method)` resolves under.
    ///
    /// None, if the class itself answers with a public method: the call
    /// goes through CRuby's global call cache, which knows no refinement
    /// (`rb_funcallv_scope`'s fast path). Only when that fails — no such
    /// method, or one that is not public — does `rb_call0` look again,
    /// and for `CALL_PUBLIC` alone it does so with the refinements of the
    /// nearest Ruby frame ([`Self::ruby_level_refinements`]).
    ///
    pub(crate) fn public_funcall_refinements(
        &self,
        globals: &Globals,
        recv: Value,
        method: IdentId,
    ) -> RefinementSetId {
        if !globals.store.refinements().is_active()
            || !globals.store.refinements().is_refined_name(method)
        {
            return RefinementSetId::EMPTY;
        }
        match globals.store.check_method_for_class(recv.class(), method) {
            Some(entry)
                if entry.func_id().is_some() && entry.visibility() == Visibility::Public =>
            {
                RefinementSetId::EMPTY
            }
            _ => self.ruby_level_refinements(globals),
        }
    }

    ///
    /// Whether the builtin currently running was called by one of
    /// monoruby's Ruby-written core methods — see
    /// [`Self::caller_refinements`].
    ///
    pub(crate) fn called_by_core(&self) -> bool {
        self.cfp
            .and_then(|c| c.prev())
            .is_some_and(|c| c.lfp().meta().is_internal_builtin())
    }

    ///
    /// Invoke method for *receiver* and *method* as seen from a scope
    /// whose activated refinements are *set*, with the call site's
    /// func-call flag spelled out: `is_func_call = false` restricts the
    /// lookup to public methods. A failed lookup falls back to
    /// `method_missing`.
    ///
    pub(crate) fn invoke_method_in(
        &mut self,
        globals: &mut Globals,
        method: IdentId,
        receiver: Value,
        args: &[Value],
        bh: Option<BlockHandler>,
        kw_args: Option<Hashmap>,
        is_func_call: bool,
        set: RefinementSetId,
    ) -> Result<Value> {
        match self.find_method_in(globals, receiver, method, is_func_call, set) {
            Ok(func_id) => {
                self.invoke_func_named(globals, func_id, method, receiver, args, bh, kw_args)
            }
            Err(original_err) => self.invoke_method_missing_for(
                globals,
                receiver,
                method,
                args,
                bh,
                kw_args,
                original_err,
            ),
        }
    }

    ///
    /// The lookup of `receiver.method(*args)` failed with `original_err`
    /// (not found, or not visible from the call site): fall back to
    /// `method_missing`, matching CRuby. `original_err` is what the call
    /// raises when the receiver has no `method_missing` at all.
    ///
    pub(crate) fn invoke_method_missing_for(
        &mut self,
        globals: &mut Globals,
        receiver: Value,
        method: IdentId,
        args: &[Value],
        bh: Option<BlockHandler>,
        kw_args: Option<Hashmap>,
        original_err: MonorubyErr,
    ) -> Result<Value> {
        self.invoke_method_missing_styled(
            globals,
            receiver,
            method,
            args,
            bh,
            kw_args,
            original_err,
            MethodMissingStyle::Plain,
        )
    }

    ///
    /// [`Self::invoke_method_missing_for`], with the way the failed call
    /// was written: `Kernel#send` is a function call whatever its own
    /// receiver was (`rb_f_send` dispatches with `CALL_FCALL`).
    ///
    pub(crate) fn invoke_method_missing_styled(
        &mut self,
        globals: &mut Globals,
        receiver: Value,
        method: IdentId,
        args: &[Value],
        bh: Option<BlockHandler>,
        kw_args: Option<Hashmap>,
        original_err: MonorubyErr,
        style: MethodMissingStyle,
    ) -> Result<Value> {
        self.method_missing_style = style;
        match self.find_method(globals, receiver, IdentId::METHOD_MISSING, true) {
            Ok(mm_func_id) => {
                // On the stack for the usual few arguments: this is
                // Rails' config access path (17 a request on
                // railsbench), and the Vec was one of its mallocs.
                let mut mm_args: smallvec::SmallVec<[Value; 8]> =
                    smallvec::SmallVec::with_capacity(args.len() + 1);
                mm_args.push(Value::symbol(method));
                mm_args.extend_from_slice(args);
                self.invoke_func_named(
                    globals,
                    mm_func_id,
                    IdentId::METHOD_MISSING,
                    receiver,
                    &mm_args,
                    bh,
                    kw_args,
                )
            }
            Err(_) => Err(original_err),
        }
    }

    /// Dispatch `lhs == rhs` for the operator written at a call site,
    /// returning the method's value untouched: the receiver's `==` as
    /// that scope sees it (its refinements; a private `==` is callable
    /// only from a func-call site), `method_missing` when the lookup
    /// fails.
    pub(crate) fn invoke_eq_raw_vis(
        &mut self,
        globals: &mut Globals,
        lhs: Value,
        rhs: Value,
        is_func_call: bool,
    ) -> Result<Value> {
        match self.find_method_at_site(globals, lhs, IdentId::_EQ, is_func_call) {
            Ok(func_id) => self.invoke_func_inner(globals, func_id, lhs, &[rhs], None, None),
            Err(err) => {
                self.invoke_method_missing_for(globals, lhs, IdentId::_EQ, &[rhs], None, None, err)
            }
        }
    }

    pub(crate) fn invoke_method_missing(
        &mut self,
        globals: &mut Globals,
        receiver: Value,
        lfp: Lfp,
        callsite: CallSiteId,
    ) -> Option<Value> {
        // Extract all needed fields from callsite before we mutably borrow self/globals.
        let cs = &globals.store[callsite];
        self.method_missing_style = if cs.name.is_none() {
            MethodMissingStyle::Super
        } else if cs.vcall {
            MethodMissingStyle::VCall
        } else if cs.is_func_call() {
            MethodMissingStyle::FCall
        } else {
            MethodMissingStyle::Plain
        };
        let style = self.method_missing_style;
        let cs_name = cs.name;
        let bh = cs.block_handler(lfp);

        let method_name = if let Some(name) = cs_name {
            name
        } else {
            let func_id = self.method_func_id();
            globals.store[func_id].name().unwrap()
        };
        let (args, kw) =
            match self.callsite_args(globals, lfp, callsite, Some(Value::symbol(method_name))) {
                Ok(args) => args,
                Err(err) => {
                    self.set_error(err);
                    return None;
                }
            };
        // method_missing should always be callable regardless of visibility.
        // In Ruby, method_missing is conventionally private, but the VM must
        // still dispatch to it when a method is not found.
        //
        // When a proxy block handler is present, we must adjust its depth by -1.
        // invoke_method_missing is called from JIT/VM code without adding a
        // frame to the CFP chain, but invoke_func (called downstream) applies
        // delegate() which increments the proxy depth by 1. Without this
        // pre-adjustment, block_arg in the method_missing body would try to
        // walk too many frames and panic.
        let bh = bh.map(|bh| bh.undelegate());
        // Building the arguments may have run Ruby code (a splat's
        // `to_a`), and a failed call in there leaves its own style.
        self.method_missing_style = style;
        let res = self.invoke_method(
            globals,
            IdentId::METHOD_MISSING,
            true,
            receiver,
            &args,
            bh,
            kw,
        );
        if res.is_none() {
            self.pop_error_trace();
        }
        res
    }

    ///
    /// The arguments the call site `callsite` holds in `lfp`, as a method
    /// receives them: the positional ones with every splat expanded, and
    /// the keyword Hash if the site passes keywords. For a dispatch that
    /// takes the site's arguments somewhere its bytecode did not
    /// resolve — `method_missing`, a `yield` to `&:sym`.
    ///
    pub(crate) fn callsite_args(
        &mut self,
        globals: &mut Globals,
        lfp: Lfp,
        callsite: CallSiteId,
        lead: Option<Value>,
    ) -> Result<(Vec<Value>, Option<Hashmap>)> {
        let cs = &globals.store[callsite];
        let cs_args = cs.args;
        let cs_pos_num = cs.pos_num;
        let cs_kw_pos = cs.kw_pos;
        let cs_kw_len = cs.kw_len();
        // `lead` (method_missing's method name) goes first; reserving room
        // for it and the positionals up front makes this one allocation in
        // the common no-splat case.
        let mut args = Vec::with_capacity(lead.is_some() as usize + cs_pos_num);
        args.extend(lead);
        // Splat arguments: positions listed in splat_pos hold Array values
        // that are flattened into the argument list.
        let splat_pos = cs.splat_pos();
        for i in 0..cs_pos_num {
            let v = lfp.register(cs_args + i).unwrap();
            if splat_pos.contains(&i)
                && let Some(ary) = v.try_array_ty()
            {
                args.extend_from_slice(&ary);
            } else {
                args.push(v);
            }
        }
        // The keyword window register by register, in source order — the
        // shape the rebuilt keyword Hash has to be filled in (#1407) —
        // and the registers a statically folded duplicate drops.
        let (cs_kw_order, cs_kw_dedup_at): (Vec<KwElem>, Vec<usize>) = if cs_kw_len == 0 {
            (vec![], vec![])
        } else {
            let order = cs.kw_order().to_vec();
            let dedup = (0..order.len())
                .filter(|i| cs.kw_overwritten_literal(*i))
                .collect();
            (order, dedup)
        };
        let kw = if cs_kw_len == 0 {
            None
        } else {
            // Build the kwargs into a rooted Ruby Hash (not a bare Rust
            // `HashmapInner`): `insert` / `#to_hash` re-enter Ruby, and a
            // fresh `#to_hash` result plus the half-built map must
            // survive those collections.
            let hash = self.with_temp_scope(|vm| {
                vm.temp_push(Value::hash_from_inner(HashmapInner::default()));
                let map_idx = vm.temp_len() - 1;
                // In source order: a literal `k: v` pair writes its key,
                // a `**hash` splat merges its own (`**obj` accepts any
                // #to_hash-convertible object, implicit conversion), and
                // the later of two mentions of a key wins.
                for (i, elem) in cs_kw_order.into_iter().enumerate() {
                    let Some(v) = lfp.register(cs_kw_pos + i) else {
                        continue;
                    };
                    match elem {
                        KwElem::Kw(name) => {
                            if cs_kw_dedup_at.contains(&i) {
                                continue;
                            }
                            let key = Value::symbol(name);
                            vm.temp_at(map_idx).as_hash().insert(key, v, vm, globals)?;
                        }
                        KwElem::Splat => {
                            if v.is_nil() {
                                continue;
                            }
                            let hash = v.coerce_to_hash(vm, globals)?;
                            vm.temp_push(hash.into());
                            // Walked, not iterated: a key's `hash` /
                            // `eql?` may change the Hash being splatted
                            // (`Hashmap::walk`).
                            hash.walk(vm, globals, |vm, globals, _, k, v| {
                                vm.temp_at(map_idx).as_hash().insert(k, v, vm, globals)?;
                                Ok(false)
                            })?;
                        }
                    }
                }
                Ok(vm.temp_at(map_idx).as_hash())
            })?;
            Some(hash)
        };
        Ok((args, kw))
    }

    /// Whether a refinement of `to_s` is in effect at the current frame.
    /// While one is, the built-in `to_s` shortcuts for immediates and
    /// Strings must not be taken — interpolating an Integer is the
    /// common case, and it has to see the refined method
    /// (`doc/refinements.md` §1(d)).
    #[inline]
    pub(crate) fn to_s_is_refined(&mut self, globals: &mut Globals) -> bool {
        globals.store.refinements().is_active()
            && globals.store.refinements().is_refined_name(IdentId::TO_S)
            && !self.site_refinements(globals).is_empty()
    }

    /// Whether every interpolated value that has a shortcut — an Integer,
    /// a Float, nil, true, false, a Symbol, a Complex or a Rational — may
    /// be formatted without calling its `to_s`: the method is still the
    /// builtin one on each of those classes
    /// (`Store::to_s_builtin_classes`; CRuby's `vm_objtostring` makes the
    /// same test, per class, before its own shortcuts) and no refinement
    /// of `to_s` is in effect at the current frame.
    ///
    /// Asked once per interpolation. In a program that redefines and
    /// refines nothing it is a read of the class version and a compare.
    #[inline(never)]
    pub(crate) fn to_s_shortcut_all(&mut self, globals: &mut Globals) -> bool {
        !self.to_s_is_refined(globals) && globals.store.to_s_all_builtin(Globals::class_version())
    }

    /// [`Self::to_s_shortcut_all`] for the one class of `receiver`: what
    /// is left to ask once some other class has had its `to_s` replaced.
    fn to_s_shortcut(&mut self, globals: &mut Globals, receiver: Value) -> bool {
        !self.to_s_is_refined(globals)
            && globals
                .store
                .to_s_is_builtin(receiver.class(), Globals::class_version())
    }

    /// `receiver.to_s` for an interpolated value, when that needs no
    /// call: the built-in `to_s` of an immediate, a Bignum, a Complex or a
    /// Rational, and a String, which is its own answer. `None` when the
    /// method has to run (`Self::tos_dispatch`): `class Integer; def to_s
    /// = ...; end` and the like, or a refinement. `all` is what
    /// `to_s_shortcut_all` answered for this interpolation.
    ///
    /// With `exact_encoding` the result carries the encoding the method
    /// itself gives it — the Symbol's own, US-ASCII for the others —
    /// which decides the encoding of a `"#{a}#{b}"` (CRuby's
    /// `rb_str_concat_literals`). Without it the result is UTF-8, which
    /// is what the interpolated Regexp source expects.
    pub(crate) fn tos_direct(
        &mut self,
        globals: &mut Globals,
        receiver: Value,
        exact_encoding: bool,
        all: bool,
    ) -> Option<Value> {
        match receiver.unpack() {
            RV::Object(_) => None,
            // String operands round-trip via `to_s` to themselves
            // (or to whatever the user-overridden `to_s` returns),
            // so the receiver is the answer. Going through
            // `to_s(&globals.store)` would route through
            // `from_utf8_lossy` and corrupt invalid byte sequences
            // (relevant to interpolation: `"abc#{x}"` for an `x`
            // tagged UTF-8 with broken bytes).
            RV::String(_) => (!self.to_s_is_refined(globals)).then_some(receiver),
            // `Complex#to_s` and `Rational#to_s` format their parts
            // through *those* objects' `to_s`: with any of the builtin
            // ones replaced, the method has to run to find out.
            RV::Complex(_) | RV::Rational(_) if !all => None,
            _ if !all && !self.to_s_shortcut(globals, receiver) => None,
            RV::Symbol(sym) if exact_encoding => Some(Value::string_from_inner(
                crate::builtins::symbol::symbol_string_inner(sym),
            )),
            _ if exact_encoding => Some(Value::string_from_inner(
                crate::value::rvalue::RStringInner::from_encoding(
                    receiver.to_s(&globals.store).as_bytes(),
                    Encoding::UsAscii,
                ),
            )),
            _ => Some(Value::string(receiver.to_s(&globals.store))),
        }
    }

    /// `receiver.to_s`, called: the interpolated value `tos_direct` did
    /// not answer. An interpolation is written in the running frame, so
    /// it sees that scope's refinements (CRuby's `objtostring` has a call
    /// cache of its own).
    pub(crate) fn tos_dispatch(&mut self, globals: &mut Globals, receiver: Value) -> Result<Value> {
        let func_id = self.find_method_at_site(globals, receiver, IdentId::TO_S, true)?;
        self.invoke_func_inner(globals, func_id, receiver, &[], None, None)
    }

    /// CRuby's `rb_obj_as_string`: a String is its own answer, anything
    /// else is asked for its `to_s`, and a `to_s` that answers something
    /// else than a String is replaced by the default `#<Class:0x…>`
    /// rendering (`rb_any_to_s`, a BINARY String).
    pub(crate) fn obj_as_string(&mut self, globals: &mut Globals, v: Value) -> Result<Value> {
        if v.is_rstring_inner().is_some() {
            return Ok(v);
        }
        // `rb_funcall`: no refinement, whatever scope called the builtin.
        let func_id = self.find_method(globals, v, IdentId::TO_S, true)?;
        let s = self.invoke_func_inner(globals, func_id, v, &[], None, None)?;
        if s.is_rstring_inner().is_some() {
            return Ok(s);
        }
        let s = format!(
            "#<{}:0x{:016x}>",
            v.get_real_class_name(&globals.store),
            v.id()
        );
        Ok(Value::string_from_inner(
            crate::value::rvalue::RStringInner::from_encoding(s.as_bytes(), Encoding::Ascii8),
        ))
    }

    ///
    /// Invoke block for *block_handler*.
    ///
    /// To get BlockData, use get_block_data().
    ///  
    /// let data = vm.get_block_data(globals, block);
    ///
    #[inline]
    pub(crate) fn invoke_block(
        &mut self,
        globals: &mut Globals,
        data: &ProcData,
        args: &[Value],
    ) -> Result<Value> {
        // `&:sym` — dispatch the named method straight at `args[0]`.
        // Going through the generic path instead means a block frame for
        // `symbol_to_proc_body` plus, because that body takes `*rest`, a
        // rest `Array` allocated for every element, which for the shape
        // this exists to serve (`ary.map(&:to_s)`) is the whole cost.
        if data.func_id() == Some(SYMBOL_TO_PROC_BODY_FUNCID)
            && let Some(outer) = data.outer()
            && let Some(symbol) = outer.self_val().try_symbol()
        {
            return self.invoke_symbol_proc(globals, symbol, outer, args, None);
        }
        let invoker = self.block_invoker(globals);
        let mark = self.jit_helper_cfp;
        let res = invoker(
            self,
            globals,
            data,
            Value::nil(),
            args.as_ptr(),
            args.len(),
            None,
        );
        self.jit_helper_cfp = mark;
        res.ok_or_else(|| self.take_error())
    }

    ///
    /// The body of a `Symbol#to_proc` proc over *outer*, called directly:
    /// `args[0]` receives `symbol`, the rest are its arguments. The same
    /// answer as running `symbol_to_proc_body` — only without the frame
    /// and the rest array that body's `*rest` parameter forces.
    ///
    pub(crate) fn invoke_symbol_proc(
        &mut self,
        globals: &mut Globals,
        symbol: IdentId,
        outer: Lfp,
        args: &[Value],
        bh: Option<BlockHandler>,
    ) -> Result<Value> {
        let Some((recv, rest)) = args.split_first() else {
            return Err(MonorubyErr::wrong_number_of_arg_min(0, 1));
        };
        self.dispatch_symbol_proc(globals, symbol, outer, *recv, rest, bh, None)
    }

    ///
    /// `recv.symbol(*args, &bh)` for a proc with `Symbol#to_proc`'s body
    /// over *outer* — the one dispatch behind `&:sym`, shared by a yield
    /// to it, `Proc#call` on it and `symbol_to_proc_body` (the general
    /// entry). Two kinds of proc share the body:
    ///
    /// - `Symbol#to_proc`'s own, which is also what a `&:sym` passes from
    ///   a scope with no refinement active: `rb_sym_proc_call`, a call
    ///   with `CALL_PUBLIC` looked up as `public_send` does, under the
    ///   refinements of the nearest Ruby frame
    ///   ([`Self::ruby_level_refinements`]); a private or protected method
    ///   is refused.
    /// - the one a `&:sym` written where refinements are active becomes at
    ///   the call site (`Globals::refined_symbol_proc`, CRuby's
    ///   `refine_sym_proc_call`): the method that scope's refinements
    ///   give, whoever yields to it, called with no visibility check.
    ///
    pub(crate) fn dispatch_symbol_proc(
        &mut self,
        globals: &mut Globals,
        symbol: IdentId,
        outer: Lfp,
        recv: Value,
        args: &[Value],
        bh: Option<BlockHandler>,
        kw: Option<Hashmap>,
    ) -> Result<Value> {
        // `&:sym` is a *call site*, and like every other call site it
        // deserves an inline cache: `ary.map(&:to_s)` asks for one symbol
        // on one class per element, and the lookup was what made it cost
        // an explicit `public_send` per element rather than a plain call.
        // (Only while no refinement is active anywhere, so never for a
        // refined proc.)
        if let Some(func_id) = self.symbol_proc_method(globals, symbol, recv) {
            return self.invoke_func_inner(globals, func_id, recv, args, bh, kw);
        }
        self.dispatch_symbol_proc_slow(globals, symbol, outer, recv, args, bh, kw)
    }

    ///
    /// [`Self::dispatch_symbol_proc`] past its cache: a refined proc, a
    /// receiver whose `symbol` is not public or is absent, or the first
    /// call for this symbol and class.
    ///
    #[inline(never)]
    fn dispatch_symbol_proc_slow(
        &mut self,
        globals: &mut Globals,
        symbol: IdentId,
        outer: Lfp,
        recv: Value,
        args: &[Value],
        bh: Option<BlockHandler>,
        kw: Option<Hashmap>,
    ) -> Result<Value> {
        if let Some(func_id) = self.symbol_proc_method_slow(globals, symbol, recv) {
            return self.invoke_func_inner(globals, func_id, recv, args, bh, kw);
        }
        if let Some(set) = globals.refined_symbol_proc_set(outer) {
            return self.invoke_method_in(globals, symbol, recv, args, bh, kw, true, set);
        }
        // A private or protected method is refused whatever frame the call
        // comes from — a yield from a Ruby `tap` has the receiver itself
        // for `self`, which the ordinary protected rule would let through.
        // As `public_send` does, the refusal goes to `method_missing`, so
        // a receiver that handles it sees the name, and the default one
        // words the NoMethodError by the visibility.
        //
        // Under the refinements of the nearest Ruby frame, as `public_send`
        // looks up — see `Self::ruby_level_refinements`.
        // (`symbol_proc_method` answered above unless a refinement is
        // active somewhere.)
        let set = self.ruby_level_refinements(globals);
        if let Some(entry) = globals
            .store
            .check_method_with_refinements(recv.class(), symbol, set)
            && matches!(
                entry.visibility(),
                Visibility::Private | Visibility::Protected
            )
        {
            let mut mm_args = Vec::with_capacity(args.len() + 1);
            mm_args.push(Value::symbol(symbol));
            mm_args.extend_from_slice(args);
            self.reset_method_missing_vcall();
            return self.invoke_method_inner(
                globals,
                IdentId::METHOD_MISSING,
                recv,
                &mm_args,
                bh,
                kw,
            );
        }
        self.invoke_method_in(globals, symbol, recv, args, bh, kw, false, set)
    }

    ///
    /// The public method `symbol` names on `recv`, from the one-entry
    /// cache in `Globals`.
    ///
    /// `None` whenever the plain path must run instead: a receiver whose
    /// `symbol` is private, protected or absent (the refusal and the
    /// `method_missing` fallback are `dispatch_symbol_proc`'s to
    /// produce, and are not worth caching), or an active refinement, which
    /// makes the resolution depend on the calling scope rather than on the
    /// receiver's class alone. Only a *public* method is cached: the cache
    /// is keyed by the receiver's class alone, so an entry that a
    /// frame-dependent visibility rule let in would serve every later
    /// caller, whatever its frame.
    ///
    /// This is the cache probe alone, small enough to inline into each
    /// caller; a miss is [`Self::symbol_proc_method_slow`]'s.
    ///
    #[inline]
    pub(crate) fn symbol_proc_method(
        &mut self,
        globals: &mut Globals,
        symbol: IdentId,
        recv: Value,
    ) -> Option<FuncId> {
        if globals.store.refinements().is_active() {
            return None;
        }
        // The *real* class, not `class_for_ic`: the latter answers
        // `BOOL_CLASS` for both `true` and `false`, and `find_method` falls
        // back to a per-class lookup when the two resolve differently — so
        // a shared key could hand `false` the method it resolved for
        // `true`.
        globals.cached_symbol_method(symbol, recv.class(), Globals::class_version())
    }

    ///
    /// [`Self::symbol_proc_method`] for `yield recv` at the site *callid*:
    /// the same probe, which also keeps the site's `SymbolTwin` current —
    /// on a miss too, where the caller goes on to the plain path.
    ///
    #[inline(always)]
    pub(crate) fn symbol_proc_method_at(
        &mut self,
        globals: &mut Globals,
        symbol: IdentId,
        recv: Value,
        callid: CallSiteId,
    ) -> Option<FuncId> {
        if !globals.store.refinements().is_active()
            && let Some(func_id) = globals.cached_symbol_method_at(
                symbol,
                recv.class(),
                Globals::class_version(),
                callid,
            )
        {
            return Some(func_id);
        }
        globals.note_symbol_yield_miss(symbol, recv, callid)
    }

    ///
    /// Resolve `symbol` on `recv` and record it for
    /// [`Self::symbol_proc_method`], under the same conditions.
    ///
    fn symbol_proc_method_slow(
        &mut self,
        globals: &mut Globals,
        symbol: IdentId,
        recv: Value,
    ) -> Option<FuncId> {
        if globals.store.refinements().is_active() {
            return None;
        }
        let class_id = recv.class();
        let class_version = Globals::class_version();
        let entry = globals.check_method_for_class(class_id, symbol)?;
        if entry.visibility() != Visibility::Public {
            return None;
        }
        let func_id = entry.func_id()?;
        globals.cache_symbol_method(symbol, class_id, class_version, func_id);
        Some(func_id)
    }

    // NOTE: there is deliberately no generic Rust-side safepoint helper
    // here. Callee-entry polls (`vm_init` / JIT `InitMethod`) fire on
    // every `invoke_method` / `invoke_block` dispatch, so native
    // iteration loops get a per-iteration safepoint for free. Adding a
    // GC point directly in the generic invoke paths is forbidden: Rust
    // callers hold unrooted heap `Value`s in locals across these calls
    // (e.g. `File.open {}`'s `block_close` receiver), and such a poll
    // corrupted them. The entry poll runs *inside* the callee frame,
    // after all arguments are homed into rooted slots, which is why it
    // is safe where a caller-side poll is not.

    pub(crate) fn invoke_block_with_self(
        &mut self,
        globals: &mut Globals,
        data: &ProcData,
        self_val: Value,
        args: &[Value],
    ) -> Result<Value> {
        let mark = self.jit_helper_cfp;
        let res = (globals.invokers.block_with_self)(
            self,
            globals,
            data as _,
            self_val,
            args.as_ptr(),
            args.len(),
            None,
        );
        self.jit_helper_cfp = mark;
        res.ok_or_else(|| self.take_error())
    }

    pub(crate) fn module_eval(
        &mut self,
        globals: &mut Globals,
        module: Module,
        bh: BlockHandler,
    ) -> Result<Value> {
        let data = self.get_block_data(globals, bh)?;
        // module_eval { ... }: runtime-only push so that an enclosed
        // `def` lands on the receiver, but `module Foo; end` /
        // `X = ...` use the block's captured lexical scope.
        self.push_runtime_class_context(module.id());
        let res = self.invoke_block_with_self(globals, &data, module.get(), &[module.get()]);
        self.pop_class_context();
        res
    }

    #[inline]
    pub(crate) fn invoke_block_once(
        &mut self,
        globals: &mut Globals,
        bh: BlockHandler,
        args: &[Value],
    ) -> Result<Value> {
        let data = self.get_block_data(globals, bh)?;
        self.invoke_block(globals, &data, args)
    }

    pub(crate) fn invoke_block_iter1(
        &mut self,
        globals: &mut Globals,
        bh: BlockHandler,
        iter: impl Iterator<Item = Value>,
    ) -> Result<()> {
        let data = self.get_block_data(globals, bh)?;
        for val in iter {
            self.invoke_block(globals, &data, &[val])?;
        }
        Ok(())
    }

    /// Like [`invoke_block_iter1`], but for an *eagerly materialised*
    /// `Vec<Value>` of freshly allocated heap objects (e.g. the line views
    /// built by `String#each_line` / `#lines`). Unlike a lazy iterator —
    /// where each element is created just before it is yielded and only
    /// the current one is live — every element here already exists, so the
    /// not-yet-yielded ones must be kept reachable: a block allocation can
    /// otherwise trigger a GC that sweeps a pending element, leaving a
    /// dangling pointer once it is finally yielded. We root the whole batch
    /// on the temp stack and index into it (re-reading through the rooted
    /// slot each step, since `invoke_block` may itself push temps).
    pub(crate) fn invoke_block_iter1_rooted(
        &mut self,
        globals: &mut Globals,
        bh: BlockHandler,
        values: Vec<Value>,
    ) -> Result<()> {
        let base = self.temp_len();
        for v in &values {
            self.temp_push(*v);
        }
        let data = match self.get_block_data(globals, bh) {
            Ok(data) => data,
            Err(err) => {
                self.temp_clear(base);
                return Err(err);
            }
        };
        let mut result = Ok(());
        for i in 0..values.len() {
            let val = self.temp_at(base + i);
            if let Err(err) = self.invoke_block(globals, &data, &[val]) {
                result = Err(err);
                break;
            }
        }
        self.temp_clear(base);
        result
    }

    /*pub(crate) fn invoke_block_iter_with_index1(
        &mut self,
        globals: &mut Globals,
        bh: BlockHandler,
        iter: impl Iterator<Item = Value>,
    ) -> Result<()> {
        let data = self.get_block_data(globals, bh)?;
        for (index, val) in iter.enumerate() {
            self.invoke_block(
                globals,
                &data,
                &[Value::array2(val, Value::integer(index as i64))],
            )?;
        }
        Ok(())
    }*/

    pub(crate) fn invoke_block_map1(
        &mut self,
        globals: &mut Globals,
        bh: BlockHandler,
        iter: impl Iterator<Item = Value>,
        size_hint: impl Into<Option<usize>>,
    ) -> Result<Value> {
        fn inner(
            vm: &mut Executor,
            globals: &mut Globals,
            data: &ProcData,
            iter: impl Iterator<Item = Value>,
        ) -> Result<()> {
            for v in iter {
                let res = vm.invoke_block(globals, data, &[v])?;
                vm.temp_array_push(res);
            }
            Ok(())
        }
        let data = self.get_block_data(globals, bh)?;
        self.temp_array_new(size_hint);
        let res = inner(self, globals, &data, iter);
        let v = self.temp_pop();
        res?;
        Ok(v)
    }

    pub(crate) fn invoke_block_flat_map1(
        &mut self,
        globals: &mut Globals,
        bh: BlockHandler,
        iter: impl Iterator<Item = Value>,
        size_hint: impl Into<Option<usize>>,
    ) -> Result<Value> {
        fn inner(
            vm: &mut Executor,
            globals: &mut Globals,
            data: &ProcData,
            iter: impl Iterator<Item = Value>,
        ) -> Result<()> {
            for v in iter {
                let res = vm.invoke_block(globals, &data, &[v])?;
                if let Some(ary) = res.try_array_ty() {
                    vm.temp_array_extend_from_slice(&ary);
                } else {
                    vm.temp_array_push(res);
                }
            }
            Ok(())
        }
        let data = self.get_block_data(globals, bh)?;
        self.temp_array_new(size_hint);
        let res = inner(self, globals, &data, iter);
        let v = self.temp_pop();
        res?;
        Ok(v)
    }

    ///
    /// Invoke proc.
    ///
    pub(crate) fn invoke_proc(
        &mut self,
        globals: &mut Globals,
        proc: &ProcInner,
        args: &[Value],
    ) -> Result<Value> {
        self.invoke_proc_with_block(globals, proc, args, None, None)
    }

    pub(crate) fn invoke_proc_with_block(
        &mut self,
        globals: &mut Globals,
        proc: &ProcInner,
        args: &[Value],
        bh: Option<BlockHandler>,
        kw: Option<Hashmap>,
    ) -> Result<Value> {
        let proc = ProcData::from_proc(proc);
        // A proxy BlockHandler encodes its lexical scope as "walk N
        // prev-cfps from the callee's frame". `invoke_func` applies
        // `.delegate()` (+1) when entering a Ruby method so that the
        // callee can walk back to the caller. But invoking a Proc body
        // via Proc#call adds an extra cfp layer (the Proc body itself
        // sits on top of the Proc#call builtin frame), so we need one
        // more `.delegate()` here. Without it, `block_arg` inside the
        // invoked body walks back one frame short and ends up with a
        // Proc#call (Builtin) lfp as the block's outer — which later
        // panics in `as_iseq()` during constant lookup.
        let block_val = match bh {
            Some(handler) => handler.delegate().get(),
            None => Value::nil(),
        };
        let invoker = self.block_invoker(globals);
        let mark = self.jit_helper_cfp;
        let res = invoker(
            self,
            globals,
            &proc,
            block_val,
            args.as_ptr(),
            args.len(),
            kw,
        );
        self.jit_helper_cfp = mark;
        res.ok_or_else(|| {
            let err = self.take_error();
            // A `return` inside a (non-lambda) Proc unwinds to the method
            // that created it. If that method's frame is still on the
            // stack, let the `MethodReturn` keep propagating so it exits
            // there (a non-local return — `proc { return }.call`, or a
            // "long return" flowing through an intervening `Proc#call`).
            // If the creation-site method has already returned, the frame
            // is gone and the return is a `LocalJumpError`.
            if let MonorubyErrKind::MethodReturn(val, target_lfp) = err.kind() {
                if self.is_frame_on_stack(*target_lfp) {
                    err
                } else {
                    MonorubyErr::localjumperr_with_val("unexpected return", *val)
                }
            } else {
                err
            }
        })
    }

    /// `receiver.method(*args)` if the receiver has such a method, found
    /// as native code finds it (CRuby's `rb_check_funcall` without the
    /// `respond_to?` probe: no refinement, any visibility).
    pub(crate) fn invoke_method_if_exists(
        &mut self,
        globals: &mut Globals,
        method: IdentId,
        receiver: Value,
        args: &[Value],
        bh: Option<BlockHandler>,
        kw_args: Option<Hashmap>,
    ) -> Result<Option<Value>> {
        self.invoke_method_if_exists_in(
            globals,
            method,
            receiver,
            args,
            bh,
            kw_args,
            RefinementSetId::EMPTY,
        )
    }

    /// [`Self::invoke_method_if_exists`] as seen from a scope whose
    /// activated refinements are *set*.
    fn invoke_method_if_exists_in(
        &mut self,
        globals: &mut Globals,
        method: IdentId,
        receiver: Value,
        args: &[Value],
        bh: Option<BlockHandler>,
        kw_args: Option<Hashmap>,
        set: RefinementSetId,
    ) -> Result<Option<Value>> {
        let func_id = globals
            .store
            .check_method_with_refinements(receiver.class(), method, set)
            .and_then(|entry| entry.func_id());
        Ok(match func_id {
            Some(func_id) => {
                Some(self.invoke_func_inner(globals, func_id, receiver, args, bh, kw_args)?)
            }
            None => None,
        })
    }

    /// `obj.to_proc` for a `&obj` block argument, if `obj` has one: under
    /// the refinements of the scope that wrote the `&`
    /// ([`Self::ruby_level_refinements`]), where CRuby makes this call.
    fn block_arg_to_proc(&mut self, globals: &mut Globals, obj: Value) -> Result<Option<Value>> {
        let set = self.ruby_level_refinements(globals);
        self.invoke_method_if_exists_in(globals, IdentId::TO_PROC, obj, &[], None, None, set)
    }

    ///
    /// Invoke func with *args*: Args.
    ///
    pub(crate) fn invoke_func(
        &mut self,
        globals: &mut Globals,
        func_id: FuncId,
        receiver: Value,
        args: &[Value],
        bh: Option<BlockHandler>,
        kw_args: Option<Hashmap>,
    ) -> Option<Value> {
        // A method whose body is a single literal (`def respond_to_missing?
        // (n, p) = false`, `def frozen? = true`, an empty `def m; end`)
        // observes neither its receiver, its arguments, nor its block:
        // answer it from the ISeq's `ConstReturn` hint without entering
        // the invoker, exactly as the JIT folds such call sites and the
        // wrapper fast-returns them. The invoker's only observable work
        // for such a body is the arity check, so the shortcut applies
        // only when the positional count binds and no keywords are in
        // play on either side (a required keyword, or keywords passed to
        // a method without any, must still raise through the normal
        // path). Blocks are excluded for the reason the wrapper excludes
        // them: iterator loops rely on the block's entry safepoint.
        let func = &globals.store[func_id];
        if let Some(iseq) = func.is_iseq()
            && func.is_not_block()
            && kw_args.is_none()
            && func.no_keyword()
            && func.positional_arity_ok(args.len())
        {
            match globals.store[iseq].hint {
                ISeqHint::ConstReturn(v) => return Some(v.into()),
                // The same, for a body that hands back one of its
                // arguments: the arity check above is what guarantees the
                // slice holds it.
                ISeqHint::ArgReturn(n) if args.len() > n => return Some(args[n]),
                _ => {}
            }
        }
        let bh = bh.map(|bh| bh.delegate());
        let kw_ext = kw_args.is_some() && globals.ext.note_kw_entry(func_id);
        // The call an operator's generic helper makes for the operator
        // (`Self::at_site`) leaves the operator's pc under the callee, as
        // the call site; any other gets no call site. `site_pc` still
        // holds that pc: no Ruby code has run since the helper was
        // entered.
        let invoker = if std::mem::take(&mut self.armed_site) {
            globals.invokers.method_at_site
        } else {
            globals.invokers.method
        };
        // A frameless helper of compiled code may be calling this method
        // (`jit_helper_cfp`): compiled code the callee runs sets and clears
        // the mark around its own helpers, so put the caller's back.
        let mark = self.jit_helper_cfp;
        let res = invoker(
            self,
            globals,
            func_id,
            receiver,
            args.as_ptr(),
            args.len(),
            bh,
            kw_args,
        );
        self.jit_helper_cfp = mark;
        if kw_ext {
            // Taken by the trampoline on entry; dropped here should the
            // invoker have failed before reaching it.
            globals.ext.clear_kw_entry();
        }
        res
    }

    ///
    /// Run `f`, the part of an operator's generic helper that calls a
    /// method for the operator — the receiver's `==`, the `coerce` of a
    /// `+` — so that the first method it invokes has the operator as its
    /// call site: the callee's frame is entered through
    /// `Invokers::method_at_site`, with `site_pc` (the operator's pc, as
    /// the VM or the JIT code left it on calling the helper) in its
    /// cont-frame slot. `caller` and backtraces then show the line of the
    /// operator for the frame that wrote it, and a native callee at that
    /// line, where they showed the line of the `def` and `<internal>`
    /// (#1982).
    ///
    /// For the helpers the instructions listed at the `site_pc` field
    /// call. Run from a builtin instead, the pc is a stale one, and nobody reads it: it is
    /// looked at only under a Ruby frame whose bytecode contains it.
    ///
    #[inline]
    pub(crate) fn at_site<T>(&mut self, f: impl FnOnce(&mut Self) -> T) -> T {
        self.armed_site = true;
        let res = f(self);
        self.armed_site = false;
        res
    }

    ///
    /// The invoker for a block about to run: the one that leaves
    /// [`Self::site_pc`] under the block as its call site when a helper
    /// armed it ([`Self::at_site`]) — a Hash's default proc reached from
    /// `h[k]` (#2285) — the plain one otherwise. Like the method invoker,
    /// it takes the arm: only the first invocation is the instruction's.
    ///
    #[inline]
    fn block_invoker(&mut self, globals: &Globals) -> BlockInvoker {
        if std::mem::take(&mut self.armed_site) {
            globals.invokers.block_at_site
        } else {
            globals.invokers.block
        }
    }

    /// [`Self::site_pc`] as a helper finds it on entry, for
    /// [`Self::at_site_pc`].
    #[inline]
    pub(crate) fn site_pc(&self) -> usize {
        self.site_pc
    }

    ///
    /// [`Self::at_site`] with `site_pc` (what [`Self::site_pc`] read on
    /// entry to the helper) put back first: for a helper that calls more
    /// than one method for its instruction — each interpolated value's
    /// `to_s`, each element's `===` of a `when *list`, `coerce` and then
    /// the operator — since a method it called may have run an operator
    /// of its own, which left its own pc there.
    ///
    #[inline]
    pub(crate) fn at_site_pc<T>(&mut self, site_pc: usize, f: impl FnOnce(&mut Self) -> T) -> T {
        self.site_pc = site_pc;
        self.at_site(f)
    }

    /// [`Self::invoke_method_op`] under [`Self::at_site`].
    pub(crate) fn invoke_method_at_site(
        &mut self,
        globals: &mut Globals,
        method: IdentId,
        is_func_call: bool,
        receiver: Value,
        args: &[Value],
    ) -> Option<Value> {
        self.at_site(|vm| vm.invoke_method_op(globals, method, is_func_call, receiver, args))
    }

    ///
    /// [`Self::invoke_method`] for an operator written at a call site,
    /// `is_func_call` saying whether its receiver is `self`: such a call
    /// (`self + 1`, `-self`, `self[i]`) is a function call as any call
    /// on `self` is, and a `NoMethodError` it ends in says so
    /// (`private_call?`).
    ///
    pub(crate) fn invoke_method_op(
        &mut self,
        globals: &mut Globals,
        method: IdentId,
        is_func_call: bool,
        receiver: Value,
        args: &[Value],
    ) -> Option<Value> {
        let missing = if is_func_call {
            MethodMissingStyle::FCall
        } else {
            MethodMissingStyle::Plain
        };
        self.invoke_method_styled(
            globals,
            method,
            is_func_call,
            receiver,
            args,
            None,
            None,
            missing,
            true,
        )
    }

    pub(crate) fn invoke_func_inner(
        &mut self,
        globals: &mut Globals,
        func_id: FuncId,
        receiver: Value,
        args: &[Value],
        bh: Option<BlockHandler>,
        kw_args: Option<Hashmap>,
    ) -> Result<Value> {
        self.invoke_func(globals, func_id, receiver, args, bh, kw_args)
            .ok_or_else(|| self.take_error())
    }

    /// [`Self::invoke_func_inner`] for a dispatch that knows the name it
    /// is calling: the callee frame gets no callsite PC, so record the
    /// name in `invoked_as` for the duration — `super` inside a
    /// `define_method` body searches under the name it was called as
    /// (see the field's doc).
    pub(crate) fn invoke_func_named(
        &mut self,
        globals: &mut Globals,
        func_id: FuncId,
        name: IdentId,
        receiver: Value,
        args: &[Value],
        bh: Option<BlockHandler>,
        kw_args: Option<Hashmap>,
    ) -> Result<Value> {
        let saved = self.invoked_as.replace(name);
        let res = self.invoke_func_inner(globals, func_id, receiver, args, bh, kw_args);
        self.invoked_as = saved;
        res
    }

    /// The name of the innermost invoker dispatch still on the stack, if
    /// any. See the `invoked_as` field.
    pub(crate) fn invoked_as(&self) -> Option<IdentId> {
        self.invoked_as
    }
}

impl Executor {
    /// Resolve the "straightforward" shape of a `BlockHandler` into the
    /// `(outer_lfp, func_id)` pair that both Proc construction and
    /// transient ProcData dispatch need.
    ///
    /// Handles three handler variants that don't require invoking any
    /// Ruby-level code:
    ///   * Proxy `(fid, depth)`: walk `depth` prev-cfps from `cfp` and
    ///     return `(cfp.lfp(), fid)`. The resulting lfp may be on the
    ///     stack; callers that need a long-lived reference must
    ///     `move_frame_to_heap` it.
    ///   * Proc: return `(proc.outer_lfp, proc.func_id)`. The outer is
    ///     already heap-allocated. `None` outer (not currently produced
    ///     by our constructors) is not handled here and the caller
    ///     should special-case it.
    ///   * Symbol (`&:sym`, carried lazily through the block slot):
    ///     build a fresh heap frame with the symbol as `self` and pair
    ///     it with `SYMBOL_TO_PROC_BODY_FUNCID`, matching what
    ///     `Symbol#to_proc` would produce.
    ///
    /// Returns `None` for anything else (e.g. an object whose `to_proc`
    /// would need to be invoked); the caller decides whether to fall
    /// back to method dispatch or raise.
    fn resolve_block_target(
        &self,
        globals: &mut Globals,
        cfp: Cfp,
        bh: BlockHandler,
    ) -> Option<(Lfp, FuncId)> {
        if let Some((fid, depth)) = bh.try_proxy() {
            let mut vm: &Executor = self;
            let mut cfp = cfp;
            for _ in 0..depth {
                (vm, cfp) = Self::prev_cfp(vm, cfp);
            }
            Some((cfp.lfp(), fid))
        } else if let Some(proc) = bh.try_proc() {
            proc.outer_lfp().map(|outer| (outer, proc.func_id()))
        } else if let Some(symbol) = bh.try_symbol() {
            // The frame is per-symbol and immutable (`self` is the
            // symbol, nothing else), so it is built once and shared —
            // this resolution runs on every yield.
            Some((
                globals.symbol_proc_frame(symbol),
                SYMBOL_TO_PROC_BODY_FUNCID,
            ))
        } else {
            None
        }
    }

    /// Build a transient `ProcData` (for yield-style dispatch) from a
    /// BlockHandler. Falls back to invoking `to_proc` on arbitrary
    /// objects if none of the handler fast-paths apply.
    pub(crate) fn get_block_data(
        &mut self,
        globals: &mut Globals,
        bh: BlockHandler,
    ) -> Result<ProcData> {
        self.get_block_data_at(globals, bh, self.cfp())
    }

    /// Like [`Self::get_block_data`], but resolves a `BlockArgProxy`'s
    /// frame-relative depth against `cfp` instead of the current frame.
    /// For native helpers that read a block handler out of their
    /// *caller's* frame: the proxy depth is relative to the frame the
    /// handler was read from, so it must be resolved from there —
    /// resolving from the deeper native frame lands one frame short and
    /// mis-targets `break` (LocalJumpError in the wrong frame).
    pub(crate) fn get_block_data_at(
        &mut self,
        globals: &mut Globals,
        bh: BlockHandler,
        cfp: Cfp,
    ) -> Result<ProcData> {
        if let Some((outer, fid)) = self.resolve_block_target(globals, cfp, bh) {
            // outer is left un-moved: ProcData is transient and the
            // dispatch runs immediately, so the on-stack frame (for
            // proxy) is still live.
            return Ok(ProcData::new(outer, fid));
        }
        // General `to_proc` fallback: covers user-defined classes that
        // implement `to_proc` (e.g. Method#to_proc).
        if let Some(proc) = self.block_arg_to_proc(globals, bh.0)?
            && let Some(proc) = proc.is_proc()
        {
            // Nothing the collector scans holds the new Proc (or the frame
            // it closes over) while the caller runs Ruby between its calls,
            // so keep it in the block slot of the frame that holds the
            // handler, as `block_param_proc` does, which also spares later
            // `#to_proc` calls there (CRuby converts `&obj` once). That is
            // `cfp`'s frame, or for a `yield` written inside a block, the
            // method frame `get_block` reads the handler from.
            let lfp = cfp.lfp();
            for lfp in [lfp, lfp.yield_home()] {
                if lfp.block().is_some_and(|b| b.get().id() == bh.get().id()) {
                    lfp.set_block(Some(BlockHandler::new(proc.into())));
                }
            }
            return Ok(ProcData::from_proc(&proc));
        }
        Err(MonorubyErr::wrong_argument_type(globals, bh.0, "Proc"))
    }

    pub fn to_s(&mut self, globals: &mut Globals, receiver: Value) -> Result<String> {
        self.invoke_method_inner(globals, IdentId::TO_S, receiver, &[], None, None)?
            .expect_string(globals)
    }

    /// Validate the `class X < expr` superclass operand: it must be a
    /// Class (not merely a Module), and not a singleton class.
    fn expect_superclass(globals: &Globals, superclass: Value) -> Result<Module> {
        let m = superclass.is_class().ok_or_else(|| {
            MonorubyErr::typeerr(format!(
                "superclass must be an instance of Class (given an instance of {})",
                superclass.get_real_class_name(&globals.store)
            ))
        })?;
        if m.is_singleton().is_some() {
            return Err(MonorubyErr::typeerr(
                "can't make subclass of singleton class",
            ));
        }
        Ok(m)
    }

    pub(crate) fn define_class(
        &mut self,
        globals: &mut Globals,
        base: Option<Value>,
        name: IdentId,
        superclass: Option<Value>,
        is_module: bool,
        site: Option<HookSite>,
    ) -> Result<Value> {
        let parent = match base {
            Some(base) => base.expect_namespace(&globals.store)?.id(),
            // Use the lexical parent, not the runtime class-context
            // stack. The two diverge inside `class_eval` /
            // `module_eval` / `class_exec` / `instance_exec` blocks:
            // the runtime stack is pushed to the receiver (so that an
            // enclosed `def` lands on the receiver), but `module Foo;
            // end` / `class Foo; end` inside such a block must use
            // the block's captured lexical scope. CRuby's
            // `rb_vm_get_cref` / `rb_const_set` does the same.
            None => {
                self.instance_eval_cref_for_definition(globals)?;
                self.lexical_context_class_id(globals)
            }
        };
        // A qualified definition (`class A::B`) is a qualified constant
        // access, so `private_constant`-marked names are rejected — CRuby
        // raises "private constant A::B referenced". An unqualified `class
        // B` is a lexical access and stays exempt.
        if base.is_some() {
            check_constant_visibility(globals, parent, name)?;
        }
        let (self_val, is_new) = match self.get_constant(globals, parent, name)? {
            Some(val) => {
                // Reopening an existing constant: `class X` requires `X` to be
                // a Class, `module X` a Module. CRuby names the *constant*
                // (`X is not a class`), not the current value, and rejects
                // reopening a Module as a Class (and vice versa).
                // CRuby appends where the constant was defined
                // (`X is not a class\nfile:line: previous definition of
                // X was here`); a constant with no recorded location
                // (defined natively) leaves both fields empty there.
                let mismatch = |globals: &Globals, kind: &str| {
                    let (file, line) = [parent, OBJECT_CLASS]
                        .into_iter()
                        .find_map(|class| globals.store[class].get_constant_location(name))
                        .map_or((String::new(), String::new()), |(file, line)| {
                            (file.to_string(), line.to_string())
                        });
                    MonorubyErr::typeerr(format!(
                        "{name} is not a {kind}\n{file}:{line}: previous definition of {name} was here"
                    ))
                };
                let val = if is_module {
                    val.is_module().ok_or_else(|| mismatch(globals, "module"))?
                } else {
                    val.is_class().ok_or_else(|| mismatch(globals, "class"))?
                };
                if let Some(superclass) = superclass {
                    assert!(!is_module);
                    let superclass_id = Self::expect_superclass(globals, superclass)?.id();
                    if Some(superclass_id) != val.get_real_superclass().map(|m| m.id()) {
                        return Err(MonorubyErr::superclass_mismatch(name));
                    }
                }
                (val, false)
            }
            None => {
                let superclass = match superclass {
                    Some(superclass) => {
                        assert!(!is_module);
                        Self::expect_superclass(globals, superclass)?
                    }
                    None => globals.store.object_class(),
                };
                // The new class or module is a constant of *parent*.
                globals.store[parent]
                    .get_module()
                    .as_val()
                    .ensure_not_frozen(&globals.store)?;
                let new_module = if is_module {
                    globals.define_module_with_identid(name, parent)
                } else {
                    let new_class =
                        globals.define_class_with_identid(name, Some(superclass), parent);
                    // CRuby invokes `const_added` BEFORE `inherited` when a
                    // new class is created via the `class` keyword.
                    let parent_val = globals.store[parent].get_module().into();
                    self.invoke_const_added(globals, parent_val, name, site)?;
                    self.invoke_method_inner(
                        globals,
                        IdentId::INHERITED,
                        superclass.as_val(),
                        &[new_class.as_val()],
                        None,
                        None,
                    )?;
                    // Marked *after* the hooks, so a hook that defines a
                    // class of its own consumes its own mark first and
                    // does not steal this one.
                    self.pending_const_loc = Some((parent, name));
                    return self.finish_class_def(globals, new_class);
                };
                (new_module, true)
            }
        };
        if is_new {
            // Module case: const_added without inherited.
            let parent_val = globals.store[parent].get_module().into();
            self.invoke_const_added(globals, parent_val, name, site)?;
            self.pending_const_loc = Some((parent, name));
        }
        self.push_class_context(self_val.id());
        Ok(self_val.as_val())
    }

    /// Consume the mark left by `define_class` and record *loc* as the
    /// new constant's source location. See `pending_const_loc`.
    pub(crate) fn record_pending_const_loc(
        &mut self,
        globals: &mut Globals,
        file: String,
        line: u32,
    ) {
        if let Some((parent, name)) = self.pending_const_loc.take() {
            globals.store[parent].record_constant_location(name, file, line);
        }
    }

    fn finish_class_def(&mut self, _globals: &mut Globals, new_class: Module) -> Result<Value> {
        self.push_class_context(new_class.id());
        Ok(new_class.as_val())
    }
}

impl Executor {
    pub(crate) fn generate_proc(
        &mut self,
        globals: &mut Globals,
        bh: BlockHandler,
        pc: BytecodePtr,
    ) -> Result<Proc> {
        self.generate_proc_inner(globals, self.cfp(), bh, pc)
    }

    /// Build a long-lived `Proc` from a BlockHandler. The resulting
    /// Proc may outlive the current frame, so any on-stack outer lfp
    /// is moved to the heap here.
    ///
    /// `BlockHandler` can hold an arbitrary `Value` because the
    /// bytecode for `&expr` (when `expr` isn't a Lambda / LocalVar)
    /// pushes the raw expression result without a `to_proc`
    /// conversion, and `set_frame_block` wraps it as-is. So in
    /// addition to the proxy / Proc / Symbol fast paths, we fall
    /// back to invoking `to_proc` on the value — covering Method
    /// objects (`Method#to_proc` returns a Proc) and any user class
    /// that implements `to_proc`. This mirrors `get_block_data`'s
    /// fallback so `define_method(:m, &Time.method(:now))` and the
    /// `&blk` proxy promotion behave consistently with `yield`.
    pub(crate) fn generate_proc_inner(
        &mut self,
        globals: &mut Globals,
        cfp: Cfp,
        bh: BlockHandler,
        pc: BytecodePtr,
    ) -> Result<Proc> {
        // Already-materialized Proc: keep the identity (Ruby-visible
        // object) rather than reconstructing.
        if let Some(proc) = bh.try_proc() {
            return Ok(proc);
        }
        if let Some((outer, fid)) = self.resolve_block_target(globals, cfp, bh) {
            // move_frame_to_heap is a no-op when `outer` is already on
            // the heap (Symbol case). For the proxy case it promotes
            // the stack frame so the Proc can be used past the current
            // call.
            let outer = outer.move_frame_to_heap();
            self.rekey_promoted_deferrals();
            self.materialize_escaped_block_handlers(globals, outer, pc);
            let mut proc = Proc::from_outer(outer, fid, pc);
            // The block's cref, as near as it can be told: the one the
            // block is materialized under (`Proc#binding`, #2436).
            proc.set_cref(self.current_cref());
            return Ok(proc);
        }
        // `to_proc` fallback (Method#to_proc, user classes with #to_proc,
        // ...).
        let set = self.ruby_level_refinements(globals);
        self.block_arg_to_proc_in(globals, bh.0, set)
    }

    /// `obj.to_proc` for a `&obj` block argument, under the refinement set
    /// *set* of the scope that wrote the `&`. Matches CRuby's `&obj`
    /// coercion (`vm_to_proc`): a `#to_proc` of any visibility is called,
    /// and without one the conversion protocol asks `method_missing`
    /// ([`check_funcall`], where a `nil` answer means "no conversion"). A
    /// non-Proc result and a missing `#to_proc` both raise TypeError.
    pub(crate) fn block_arg_to_proc_in(
        &mut self,
        globals: &mut Globals,
        obj: Value,
        set: RefinementSetId,
    ) -> Result<Proc> {
        let result = match self.invoke_method_if_exists_in(
            globals,
            IdentId::TO_PROC,
            obj,
            &[],
            None,
            None,
            set,
        )? {
            Some(result) => Some(result),
            None => crate::coerce::check_funcall(self, globals, obj, IdentId::TO_PROC)?
                .filter(|v| !v.is_nil()),
        };
        if let Some(result) = result {
            if let Some(proc) = result.is_proc() {
                return Ok(proc);
            }
            // `#to_proc` returned a non-Proc:
            // `can't convert X to Proc (X#to_proc gives Y)`.
            return Err(MonorubyErr::cant_convert_error(
                &globals.store,
                obj,
                result,
                "Proc",
                IdentId::TO_PROC,
            ));
        }
        // No `#to_proc`: `no implicit conversion of X into Proc`, X a
        // class name even for `true` / `false`.
        Err(MonorubyErr::typeerr(format!(
            "no implicit conversion of {} into Proc",
            obj.get_real_class_name(&globals.store)
        )))
    }

    /// [`Self::block_arg_to_proc_in`] for the `&obj` written at *pc* of
    /// the running frame, which a warning raised on the way reports as
    /// its location ([`Self::block_arg_location`]).
    pub(crate) fn block_arg_to_proc_at(
        &mut self,
        globals: &mut Globals,
        obj: Value,
        set: RefinementSetId,
        pc: BytecodePtr,
    ) -> Result<Proc> {
        let outer = self.block_arg_site.replace((self.cfp().lfp(), pc));
        let res = self.block_arg_to_proc_in(globals, obj, set);
        self.block_arg_site = outer;
        res
    }

    /// The `file:line` of the `&obj` whose conversion the running frame
    /// is in the middle of, if it is one ([`Self::block_arg_to_proc_at`]).
    pub(crate) fn block_arg_location(&self, globals: &Globals) -> Option<String> {
        let (lfp, pc) = self.block_arg_site?;
        if self.cfp().lfp() != lfp {
            return None;
        }
        let iseq_id = globals.store[lfp.func_id()].is_iseq()?;
        let info = &globals.store[iseq_id];
        if !info.contains_pc(pc) {
            return None;
        }
        let loc = &info.sourcemap[info.get_pc_index(Some(pc)).to_usize()];
        Some(format!(
            "{}:{}",
            info.sourceinfo.file_name(),
            info.sourceinfo.get_line(loc)
        ))
    }

    /// The block of the frame `lfp`, a method some levels out from the
    /// current frame, as the block handler of a call made from the current
    /// frame (`&block` forwarded from inside a nested block).
    ///
    /// A proxy handler is relative to the frame that owns it, so it is
    /// re-encoded relative to the callee by counting the live control
    /// frames between the current one and `lfp`'s: `resolve_block_target`
    /// walks exactly that chain back when the callee yields. Nothing is
    /// materialized, so no frame is promoted to the heap. A Proc, a
    /// Symbol or any other handler is passed on as it is. Only when the
    /// depth does not fit a proxy does this fall back to the Proc
    /// (`block_param_proc`).
    pub(crate) fn forward_block_param(
        &mut self,
        globals: &mut Globals,
        lfp: Lfp,
        pc: BytecodePtr,
    ) -> Result<Value> {
        let bh = match lfp.block() {
            Some(bh) => bh,
            None => return Ok(Value::nil()),
        };
        let Some((fid, depth)) = bh.try_proxy() else {
            return Ok(bh.get());
        };
        let mut hops = 0usize;
        let mut cur = (&*self, self.cfp());
        while cur.1.lfp() != lfp {
            hops += 1;
            let Some(prev) = Executor::try_prev_cfp(cur.0, cur.1) else {
                return self.block_param_proc(globals, lfp, pc);
            };
            cur = prev;
        }
        // +1: the callee's frame, whose previous frame is this one.
        match u16::try_from(depth as usize + hops + 1) {
            Ok(depth) => Ok(BlockHandler::from_proxy(fid, depth).get()),
            Err(_) => self.block_param_proc(globals, lfp, pc),
        }
    }

    /// The block of the frame `lfp` as a value: `nil` without a block,
    /// else its Proc — materialized on the first read and cached back
    /// into the frame's block handler, so every read of a `&block`
    /// parameter answers the same object (`b.equal?(b)`), and `yield`
    /// and `&b` forwarding in that frame use the Proc from then on.
    pub(crate) fn block_param_proc(
        &mut self,
        globals: &mut Globals,
        lfp: Lfp,
        pc: BytecodePtr,
    ) -> Result<Value> {
        // `Lfp::block` answers `None` for both an absent and a nil handler.
        let bh = match lfp.block() {
            Some(bh) => bh,
            None => return Ok(Value::nil()),
        };
        // Already-materialized Proc: return it directly, *without*
        // locating the owner frame's Cfp. This is not just a shortcut:
        // when the owner frame belongs to a different execution context
        // — e.g. a `&block` parameter read from inside a thread
        // whose lexical home is a heap-promoted frame on the *main*
        // thread's chain — the dynamic-chain search below can never find
        // it (and walking past a thread root used to panic on
        // `parent_fiber.unwrap()`, aborting the whole process; see issue
        // #950). Cross-context handlers are always materialized when
        // their frame escapes to the heap
        // (`materialize_escaped_block_handlers`), so this early return
        // covers exactly those cases.
        if let Some(proc) = bh.try_proc() {
            return Ok(proc.into());
        }
        let cfp = if bh.try_proxy().is_none() {
            // Non-proxy handler (`&:sym`, or an arbitrary object coerced
            // through `#to_proc`): materializing it needs nothing from the
            // owner frame, and that frame may well be gone —
            // `def f(&b); ->{ b.call }; end` read from the returned lambda
            // is exactly this shape.
            self.cfp()
        } else {
            // Proxy handler: its (fid, depth) is relative to the frame
            // that owns it, so locate that frame's Cfp on the current
            // chain (crossing into parent fibers). A proxy owner is always
            // on the current chain — an escaped frame would have had its
            // handler materialized above — but walk defensively rather
            // than aborting the process on a violation.
            let mut owner = (&*self, self.cfp());
            while owner.1.lfp() != lfp {
                match Executor::try_prev_cfp(owner.0, owner.1) {
                    Some(prev) => owner = prev,
                    None => {
                        return Err(MonorubyErr::fatal(
                            "[BUG] block handler owner frame is not on the current frame chain",
                        ));
                    }
                }
            }
            owner.1
        };
        let proc = self.generate_proc_inner(globals, cfp, bh, pc)?;
        lfp.set_block(Some(BlockHandler::new(proc.into())));
        Ok(proc.into())
    }

    pub(crate) fn generate_lambda(
        &mut self,
        globals: &mut Globals,
        func_id: FuncId,
        pc: BytecodePtr,
    ) -> Proc {
        let outer_lfp = self.cfp().lfp().move_frame_to_heap();
        self.rekey_promoted_deferrals();
        self.materialize_escaped_block_handlers(globals, outer_lfp, pc);
        let mut proc = Proc::from_outer(outer_lfp, func_id, pc);
        proc.set_cref(self.current_cref());
        proc
    }

    /// A caller-relative (fixnum-encoded) block handler stored in a
    /// frame becomes unresolvable once the frame escapes to the heap
    /// and its defining call returns — but `yield` written in a
    /// `define_method` body or a long-lived Proc must still reach the
    /// captured method's block. Walk a freshly promoted outer chain
    /// and materialize such handlers into `Proc`s while the defining
    /// calls are still on the stack. Best-effort: a handler whose call
    /// frame is already gone (or whose coercion fails) is left as-is,
    /// preserving the previous behavior.
    fn materialize_escaped_block_handlers(
        &mut self,
        globals: &mut Globals,
        outer: Lfp,
        pc: BytecodePtr,
    ) {
        let mut frame = Some(outer);
        while let Some(f) = frame {
            if let Some(bh) = f.block()
                && bh.0.try_fixnum().is_some()
            {
                // Find the still-live call frame owning `f` (promotion
                // redirected its cfp to the heap copy).
                let mut cfp = Some(self.cfp());
                while let Some(c) = cfp {
                    if c.lfp() == f {
                        if let Ok(proc) = self.generate_proc_inner(globals, c, bh, pc) {
                            f.set_block(Some(BlockHandler::new(proc.into())));
                        }
                        break;
                    }
                    cfp = c.prev();
                }
            }
            frame = f.outer();
        }
    }

    pub(crate) fn generate_binding(&mut self, pc: BytecodePtr) -> Binding {
        // A Binding captures the Ruby scope that asked for it. Reached
        // through a builtin (`send(:binding)`, a Rust-written helper),
        // the immediate caller is that builtin's frame — a Binding
        // anchored there has no iseq at all, so `Binding#eval` raised
        // "eval with binding requires a Ruby method context" and
        // `Binding#local_variables` aborted the process on `as_iseq`.
        let lfp = self.cfp().prev().unwrap().nearest_ruby_frame().lfp();
        let mut binding = Binding::from_outer(lfp, pc);
        binding.cref = Some(self.current_cref());
        self.rekey_promoted_deferrals();
        binding
    }

    ///
    /// Generate a proc object for Enumerator.
    ///
    /// this method use current `self` for the `obj` field for the Enumerator.
    ///
    /// ### args
    /// - *method*: the method name to generate a proc.
    ///
    /// ### return
    /// - the generated proc object.
    ///
    pub(crate) fn generate_enumerator(
        &mut self,
        method: IdentId,
        obj: Value,
        args: Vec<Value>,
        pc: BytecodePtr,
    ) -> Result<Value> {
        self.generate_enumerator_inner(ENUMERATOR_CLASS, method, obj, args, None, pc, None)
    }

    /// [`generate_enumerator`](Self::generate_enumerator) with keyword
    /// arguments the method was given (`each_line(chomp: true)`).
    pub(crate) fn generate_enumerator_kw(
        &mut self,
        method: IdentId,
        obj: Value,
        args: Vec<Value>,
        kw_args: Option<Hashmap>,
        pc: BytecodePtr,
    ) -> Result<Value> {
        self.generate_enumerator_inner(ENUMERATOR_CLASS, method, obj, args, kw_args, pc, None)
    }

    pub(crate) fn generate_enumerator_with_size(
        &mut self,
        method: IdentId,
        obj: Value,
        args: Vec<Value>,
        pc: BytecodePtr,
        size: Option<Value>,
    ) -> Result<Value> {
        self.generate_enumerator_inner(ENUMERATOR_CLASS, method, obj, args, None, pc, size)
    }

    /// Like [`Self::generate_enumerator`], but also captures the keyword
    /// arguments the source method received, so they are replayed when the
    /// enumerator re-invokes the method (e.g. `String#each_line(chomp: true)`
    /// called without a block). See issue #742.
    pub(crate) fn generate_enumerator_with_kw(
        &mut self,
        method: IdentId,
        obj: Value,
        args: Vec<Value>,
        kw_args: Option<Hashmap>,
        pc: BytecodePtr,
    ) -> Result<Value> {
        self.generate_enumerator_inner(ENUMERATOR_CLASS, method, obj, args, kw_args, pc, None)
    }

    /// Both of the above: `to_enum` takes the keywords *and* a block to
    /// serve as the size proc.
    pub(crate) fn generate_enumerator_with_kw_and_size(
        &mut self,
        method: IdentId,
        obj: Value,
        args: Vec<Value>,
        kw_args: Option<Hashmap>,
        pc: BytecodePtr,
        size: Option<Value>,
    ) -> Result<Value> {
        self.generate_enumerator_inner(ENUMERATOR_CLASS, method, obj, args, kw_args, pc, size)
    }

    /// Like [`Self::generate_enumerator_with_size`], but builds the
    /// Enumerator as an instance of `class_id` instead of `Enumerator`.
    /// Used by `Enumerator.new` so that a Ruby subclass — notably
    /// `Enumerator::Lazy` — is ENUMERATOR-backed and keeps every
    /// inherited native method (`#each`, `#next`, `#size`, …) working.
    pub(crate) fn generate_enumerator_with_class(
        &mut self,
        class_id: ClassId,
        method: IdentId,
        obj: Value,
        args: Vec<Value>,
        pc: BytecodePtr,
        size: Option<Value>,
    ) -> Result<Value> {
        self.generate_enumerator_inner(class_id, method, obj, args, None, pc, size)
    }

    fn generate_enumerator_inner(
        &mut self,
        class_id: ClassId,
        method: IdentId,
        obj: Value,
        args: Vec<Value>,
        kw_args: Option<Hashmap>,
        pc: BytecodePtr,
        size: Option<Value>,
    ) -> Result<Value> {
        // CRuby's `rb_enumeratorize_with_size_kw`: an Enumerator made of a
        // method of an `Enumerator::Chain` is over `chain.each`, a plain
        // Enumerator, which is what lets `chain.with_index.to_a` run
        // although `chain.with_index { }` raises (#2038).
        let obj = if crate::builtins::enumerator::is_enum_chain(obj) {
            let outer_lfp = Lfp::dummy_heap_frame_with_self(obj);
            let proc = Proc::from_outer(outer_lfp, ENUM_YIELDER_FUNCID, pc);
            Value::new_enumerator(
                ENUMERATOR_CLASS,
                obj,
                IdentId::EACH,
                proc,
                vec![],
                None,
                None,
            )
        } else {
            obj
        };
        let outer_lfp = Lfp::dummy_heap_frame_with_self(obj);
        let proc = Proc::from_outer(outer_lfp, ENUM_YIELDER_FUNCID, pc);
        let e = Value::new_enumerator(class_id, obj, method, proc, args, kw_args, size);
        Ok(e)
    }
}

// Handling special variables.

impl Executor {
    /// The MFP for the current `$~` / `$_` scope.
    ///
    /// Native (`#[monoruby_builtin]`) frames don't introduce an svar
    /// scope — they mirror CRuby C-functions, whose `vm_push_frame`
    /// reuses the caller's EP. Walk the dynamic CFP chain back past
    /// any native frames to the Ruby caller, then `Lfp::mfp` walks
    /// that frame's lexical `outer` chain to the method frame (so a
    /// match performed inside a block updates the enclosing method's
    /// `$~`). Returns `None` outside Ruby execution (no CFP set).
    ///
    /// Core builtins monoruby writes in Ruby (`builtins/*.rb`) are
    /// skipped for the same reason: CRuby implements those same
    /// methods in C, so `"wawa".to_enum(:scan, /./).map { $& }` must
    /// see the match `scan` performed even though monoruby's
    /// `Enumerable#map` is a Ruby frame standing between the two.
    fn current_mfp(&self) -> Option<Lfp> {
        let mut cfp = self.cfp?;
        while {
            let lfp = cfp.lfp();
            let meta = lfp.meta();
            meta.is_native() || meta.is_internal_builtin()
        } {
            cfp = cfp.prev()?;
        }
        Some(cfp.lfp().mfp())
    }

    /// Whether an svar lookup resolving to `mfp` must use this
    /// context's own container instead of the frame slot — i.e. `mfp`
    /// is the LEP the thread / fiber was started on. See
    /// [`root_lep`](Self::root_lep).
    fn is_root_svar_scope(&self, mfp: Lfp) -> bool {
        self.root_lep == Some(mfp)
    }

    /// Read the svar container for `mfp`: this context's own container
    /// when `mfp` is the root LEP, otherwise the frame's `LFP_SVAR`
    /// slot. `None` when nothing has been allocated yet — the slot
    /// starts as the zero sentinel and is lazily filled with a
    /// 2-element Array `[$~, $_]` on the first write.
    fn svar_container_of(&self, mfp: Lfp) -> Option<Value> {
        if self.is_root_svar_scope(mfp) {
            self.root_svar
        } else {
            mfp.svar()
        }
    }

    /// [`svar_container_of`](Self::svar_container_of), allocating a
    /// fresh `[nil, nil]` container into the right home if absent.
    fn svar_container_of_create(&mut self, mfp: Lfp) -> Value {
        if let Some(v) = self.svar_container_of(mfp) {
            return v;
        }
        let arr = Value::array2(Value::nil(), Value::nil());
        if self.is_root_svar_scope(mfp) {
            self.root_svar = Some(arr);
        } else {
            mfp.set_svar_slot_value(arr);
        }
        arr
    }

    /// Read the svar container Array for the current MFP, if one has
    /// been allocated.
    fn svar_container(&self) -> Option<Value> {
        self.svar_container_of(self.current_mfp()?)
    }

    /// Get the svar container for the current MFP, allocating one if
    /// absent. Returns `None` only outside Ruby execution (no MFP).
    fn svar_container_create(&mut self) -> Option<Value> {
        let mfp = self.current_mfp()?;
        Some(self.svar_container_of_create(mfp))
    }

    /// Enter a new *root* svar scope: the body about to run on this
    /// (thread / fiber) context owns its `$~` / `$_` rather than
    /// sharing the container of the frame that created the block.
    ///
    /// `lep` is the started proc's outer frame; passing `None` (or an
    /// outer-less proc) leaves the context resolving frame-locally,
    /// which is what the enumerator-internal fibers need in order to
    /// keep sharing with their creator, as they do in CRuby.
    pub(crate) fn enter_root_svar_scope(&mut self, lep: Option<Lfp>) {
        self.root_lep = lep.map(|o| o.mfp());
        self.root_svar = None;
    }

    /// Park a consumer block, bound to the object that stands for the
    /// enumerator call. See [`adapter_blocks`](Self::adapter_blocks).
    pub(crate) fn push_adapter_block(&mut self, key: Value, data: ProcData) {
        self.adapter_blocks.push((key, data));
    }

    pub(crate) fn pop_adapter_block(&mut self) {
        self.adapter_blocks.pop();
    }

    /// The consumer block bound to `key`. Innermost first, so a nested
    /// enumerator call finds its own.
    pub(crate) fn adapter_block(&self, key: Value) -> Option<ProcData> {
        self.adapter_blocks
            .iter()
            .rev()
            .find(|(k, _)| k.id() == key.id())
            .map(|(_, data)| data.clone())
    }

    /// Read the MatchData `Value` (`$~`) from the current MFP's svar
    /// container, or `None` when unset / nil.
    pub(crate) fn current_match_data(&self) -> Option<Value> {
        let c = self.svar_container()?;
        let v = c.as_array()[SVAR_BACKREF];
        if v.is_nil() { None } else { Some(v) }
    }

    /// Write `$~` (a MatchData `Value` or nil) into the current MFP's
    /// svar container.
    pub(crate) fn set_backref(&mut self, val: Value) {
        if let Some(c) = self.svar_container_create() {
            c.as_array()[SVAR_BACKREF] = val;
        }
    }

    pub(crate) fn clear_capture_special_variables(&mut self) {
        // CRuby's `$~ = nil` clears only the backref; `$_` is
        // untouched. Skip silently before the first CFP exists
        // (bootstrap), and don't bother allocating a container just
        // to store nil.
        if let Some(c) = self.svar_container() {
            c.as_array()[SVAR_BACKREF] = Value::nil();
        }
    }

    /// Allocate `md` as the current scope's `$~`, with the Regexp
    /// `origin` names attached, or marked as a substring search's.
    fn store_match(&mut self, md: MatchDataInner, origin: MatchOrigin) {
        let md = match origin {
            MatchOrigin::Regexp(regex_val) => match regex_val.is_regex() {
                Some(regex) => md.with_regex(regex),
                None => md,
            },
            MatchOrigin::Substring => md.as_substring_match(),
        };
        // The allocation can collect, and nothing else may be holding
        // the Regexp.
        self.sp_match_regex = Some(origin);
        let md_val = RValue::new_match_data_from_inner(md).pack();
        self.sp_match_regex = None;
        self.set_backref(md_val);
    }

    //pub(crate) fn push_break_barrier(&mut self, cfp: Cfp) {
    //    self.break_barriers.push(cfp);
    //}

    //pub(crate) fn pop_break_barrier(&mut self) {
    //    self.break_barriers.pop();
    //}

    pub(crate) fn break_barrier(&self) -> Option<Cfp> {
        self.break_barriers.last().copied()
    }

    /// Stash the subject String `Value` about to be matched, enabling
    /// zero-copy haystack snapshots (see the `sp_match_haystack` field
    /// docs). Non-String values are ignored.
    pub(crate) fn set_match_haystack(&mut self, subject: Value) {
        if subject.is_rstring().is_some() {
            self.sp_match_haystack = Some(subject);
        }
    }

    /// If `s` borrows from the stashed subject's byte buffer, return
    /// `(subject, byte offset of s within it)`. The pointer-containment
    /// check makes a stale or unrelated stash harmless: it simply
    /// resolves to `None` and the caller copies the haystack as before.
    pub(crate) fn resolve_haystack(&self, s: &str) -> Option<(Value, usize)> {
        Self::haystack_offset(self.sp_match_haystack?, s)
    }

    /// `(subject, byte offset of s within it)` when `s` borrows from the
    /// String `subject`'s byte buffer, by pointer containment.
    fn haystack_offset(subject: Value, s: &str) -> Option<(Value, usize)> {
        let rs = subject.is_rstring()?;
        let bytes = rs.as_bytes();
        let base = bytes.as_ptr() as usize;
        let p = s.as_ptr() as usize;
        if p >= base && p + s.len() <= base + bytes.len() {
            Some((subject, p - base))
        } else {
            None
        }
    }

    ///
    /// Build a `MatchData` from `captures` + `haystack` and store it as
    /// the current scope's `$~` on the LEP's svar container. `origin`
    /// is the Regexp that matched (what `$~.regexp`, the group names
    /// and `$~[:name]` read), or says that a String pattern did.
    ///
    pub(crate) fn save_capture_special_variables<'h>(
        &mut self,
        captures: &onigmo_regex::Captures<'h>,
        haystack: &str,
        origin: MatchOrigin,
    ) {
        let md =
            MatchDataInner::from_captures_snap(captures, haystack, self.resolve_haystack(haystack));
        self.store_match(md, origin);
    }

    /// As [`save_capture_special_variables`], from the group spans of a
    /// match read out of a caller-owned onigmo `Region` (a scan that
    /// reuses one region across matches and saves `$~` once, at the end).
    pub(crate) fn save_capture_spans(
        &mut self,
        spans: &[Option<(usize, usize)>],
        haystack: &str,
        origin: MatchOrigin,
    ) {
        let resolved = self.resolve_haystack(haystack);
        self.save_capture_spans_resolved(spans, haystack, resolved, origin);
    }

    /// As [`save_capture_spans`] for a `haystack` that borrows the bytes
    /// of the String `owner` — the snapshot a `gsub` / `scan` walk cut
    /// its view from — so the zero-copy snapshot is resolved against
    /// `owner` and not against the stash, which a match run by the
    /// block (a `gsub` inside a `gsub` block) has pointed at its own
    /// subject by now. A stale stash made every later `$~` copy the
    /// whole haystack and every `$1` classify the copy. A view that is
    /// not `owner`'s bytes (a surrogate image) still copies.
    pub(crate) fn save_capture_spans_in(
        &mut self,
        spans: &[Option<(usize, usize)>],
        haystack: &str,
        owner: Value,
        origin: MatchOrigin,
    ) {
        let resolved =
            Self::haystack_offset(owner, haystack).or_else(|| self.resolve_haystack(haystack));
        self.save_capture_spans_resolved(spans, haystack, resolved, origin);
    }

    fn save_capture_spans_resolved(
        &mut self,
        spans: &[Option<(usize, usize)>],
        haystack: &str,
        resolved: Option<(Value, usize)>,
        origin: MatchOrigin,
    ) {
        let md = MatchDataInner::from_spans(spans, haystack, resolved);
        self.store_match(md, origin);
    }

    /// As [`save_capture_spans`], for a byte-oriented match against a
    /// non-UTF-8 subject: `haystack` is the String Value whose raw bytes
    /// the spans index.
    pub(crate) fn save_capture_spans_bytes(
        &mut self,
        spans: &[Option<(usize, usize)>],
        haystack: Value,
        origin: MatchOrigin,
    ) {
        let md = MatchDataInner::from_spans_bytes(spans, haystack);
        self.store_match(md, origin);
    }

    /// As [`save_capture_special_variables`], for byte-oriented
    /// matches against non-UTF-8 subjects. `haystack` is the String
    /// Value whose raw bytes the byte offsets in `captures` index.
    pub(crate) fn save_capture_special_variables_bytes(
        &mut self,
        captures: &onigmo_regex::CapturesBytes,
        haystack: Value,
        origin: MatchOrigin,
    ) {
        let md = MatchDataInner::from_captures_bytes(captures, haystack);
        self.store_match(md, origin);
    }

    /// As [`save_capture_special_variables`], for a match found by a
    /// plain substring search for a String pattern: the whole-match
    /// byte range `start..end` of `haystack` (the String Value
    /// searched), no groups.
    pub(crate) fn save_capture_span(&mut self, haystack: Value, start: usize, end: usize) {
        // No Regexp belongs to a substring search; `$~.regexp` builds
        // one from the matched text on demand.
        let md = MatchDataInner::from_byte_span(haystack, start, end);
        let md_val = RValue::new_match_data_from_inner(md).pack();
        self.set_backref(md_val);
    }

    /// `$_` reader — the last line read by `gets` / `readline` in the
    /// current scope (frame-local, like `$~`). `nil` when unset.
    pub(crate) fn get_last_read_line(&self) -> Value {
        match self.svar_container() {
            Some(c) => c.as_array()[SVAR_LASTLINE],
            None => Value::nil(),
        }
    }

    /// `$_` writer.
    pub(crate) fn set_last_read_line(&mut self, val: Value) {
        if let Some(c) = self.svar_container_create() {
            c.as_array()[SVAR_LASTLINE] = val;
        }
    }

    /// `MatchData#[]` semantics for `$n` access (0 = full match,
    /// 1..N = captures, negative = from the end of *captures only*).
    pub(crate) fn get_special_matches(&self, mut nth: i64) -> Option<Value> {
        let v = self.current_match_data()?;
        let md = v.as_match_data();
        let len = md.len();
        if nth < 0 {
            // Negative indices count back through captures (excluding
            // $0). For `(\w)(\w)(\w)` matched against "abc",
            // `last_match(-3)` is "a" but `last_match(-4)` is nil
            // even though `to_a` has 4 entries.
            let captures_len = len as i64 - 1;
            if -nth > captures_len {
                return None;
            }
            nth += len as i64;
        }
        if nth >= 0 {
            let idx = nth as usize;
            if idx < len {
                return md.at_value(idx);
            }
        }
        None
    }

    /// `$+` reader — the last (highest-numbered) capture group that
    /// actually matched, or `None` when there is no current match / no
    /// group matched. Mirrors CRuby's `last_paren_match_getter`.
    pub(crate) fn sp_last_paren_match(&self) -> Option<Value> {
        let v = self.current_match_data()?;
        let md = v.as_match_data();
        let len = md.len();
        // Walk the captures ($1..$N) from the end and return the last
        // one that participated in the match.
        for idx in (1..len).rev() {
            if let Some(v) = md.at_value(idx) {
                return Some(v);
            }
        }
        None
    }

    /// `$~` reader — returns the MatchData `Value` from the current
    /// LEP, or `nil` if no match has been recorded in this scope.
    pub(crate) fn get_last_matchdata(&self) -> Value {
        self.current_match_data().unwrap_or_else(Value::nil)
    }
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

/// The default definee context for `def`.
#[derive(Clone, Copy, Debug)]
pub(crate) enum DefinitionContext {
    /// A normal class/module context. `def` defines a method on this class.
    Class(ClassId),
    /// An `instance_eval`/`instance_exec` context. `def` defines a singleton method
    /// on this receiver. The singleton class is created lazily at `def` time.
    Receiver(Value),
}

#[derive(Clone, Copy, Debug)]
pub(crate) struct Cref {
    pub(crate) context: DefinitionContext,
    pub(crate) module_function: bool,
    pub(crate) visibility: Visibility,
    /// True when this cref was introduced by a `class`/`module`
    /// keyword (or `Kernel#load(path, true)` wrap) — i.e. when it
    /// represents a real lexical scope, not just a runtime override
    /// for `def`'s default definee. `class_eval` / `module_eval` /
    /// `class_exec` / `instance_eval` / `instance_exec` push with
    /// `is_lexical = false`.
    pub(crate) is_lexical: bool,
}

/// A cref as an object with no room for a whole [`Cref`] keeps it
/// (`ProcInner`): `Option<Option<Cref>>` in 16 bytes — `None` when none
/// was recorded, `Some(None)` for a frame without a cref.
#[derive(Clone, Copy, Debug)]
pub(crate) struct PackedCref {
    receiver: Option<Value>,
    class: Option<ClassId>,
    /// 0: not recorded, 1: no cref, 2: a class, 3: a receiver.
    tag: u8,
    module_function: bool,
    visibility: u8,
    is_lexical: bool,
}

impl PackedCref {
    pub(crate) const NOT_RECORDED: Self = Self {
        receiver: None,
        class: None,
        tag: 0,
        module_function: false,
        visibility: 0,
        is_lexical: false,
    };

    pub(crate) fn pack(cref: Option<Option<Cref>>) -> Self {
        let Some(cref) = cref else {
            return Self::NOT_RECORDED;
        };
        let Some(cref) = cref else {
            return Self {
                tag: 1,
                ..Self::NOT_RECORDED
            };
        };
        let (tag, class, receiver) = match cref.context {
            DefinitionContext::Class(class) => (2, Some(class), None),
            DefinitionContext::Receiver(receiver) => (3, None, Some(receiver)),
        };
        Self {
            receiver,
            class,
            tag,
            module_function: cref.module_function,
            visibility: cref.visibility as u8,
            is_lexical: cref.is_lexical,
        }
    }

    pub(crate) fn unpack(self) -> Option<Option<Cref>> {
        let context = match self.tag {
            0 => return None,
            1 => return Some(None),
            2 => DefinitionContext::Class(self.class.unwrap()),
            _ => DefinitionContext::Receiver(self.receiver.unwrap()),
        };
        let visibility = match self.visibility {
            0 => Visibility::Public,
            1 => Visibility::Protected,
            2 => Visibility::Private,
            _ => Visibility::Undefined,
        };
        Some(Some(Cref {
            context,
            module_function: self.module_function,
            visibility,
            is_lexical: self.is_lexical,
        }))
    }

    /// The receiver an `instance_eval` cref holds, for the GC.
    pub(crate) fn receiver(&self) -> Option<Value> {
        self.receiver
    }
}

/// A cref marks the receiver an `instance_eval` one holds.
impl alloc::GC<RValue> for Cref {
    fn mark(&self, alloc: &mut alloc::Allocator<RValue>) {
        if let DefinitionContext::Receiver(v) = self.context {
            v.mark(alloc);
        }
    }
}

impl Cref {
    fn new(class_id: ClassId, module_function: bool, visibility: Visibility) -> Self {
        Self {
            context: DefinitionContext::Class(class_id),
            module_function,
            visibility,
            is_lexical: true,
        }
    }

    fn new_runtime(class_id: ClassId, visibility: Visibility) -> Self {
        Self {
            context: DefinitionContext::Class(class_id),
            module_function: false,
            visibility,
            is_lexical: false,
        }
    }

    fn new_instance_eval(receiver: Value, visibility: Visibility) -> Self {
        Self {
            context: DefinitionContext::Receiver(receiver),
            module_function: false,
            visibility,
            is_lexical: false,
        }
    }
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
}

impl RecompileReason {
    /// The `opcode_sub` bit the exit for this reason stamps on its site
    /// before recompiling, if any (see `BytecodePtr::opcode_sub`).
    pub(crate) fn site_stamp(self) -> Option<u8> {
        match self {
            Self::IntegerOverflow => Some(crate::bytecode::OPCODE_SUB_OVERFLOW),
            Self::ImpureHelper => Some(crate::bytecode::OPCODE_SUB_IMPURE),
            _ => None,
        }
    }
}

struct Root<'a, 'b> {
    globals: &'a Globals,
    executor: &'b Executor,
}

impl<'a, 'b> alloc::GC<RValue> for Root<'a, 'b> {
    fn mark(&self, alloc: &mut alloc::Allocator<RValue>) {
        self.globals.mark(alloc);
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
        crate::value::rvalue::weakmap_clear_dead(alloc);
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
pub(crate) const POLL_DEOPT: i64 = 1;

pub(crate) extern "C" fn execute_gc(
    mut executor: &mut Executor,
    globals: &mut Globals,
) -> Option<Value> {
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
                if let Err(err) =
                    executor.invoke_method_inner(globals, call, handler, &[arg], None, None)
                {
                    executor.set_error(err);
                    return None;
                }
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
    // exactly like the signal path above.
    if preempt && crate::scheduler::preempt_ok() {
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
