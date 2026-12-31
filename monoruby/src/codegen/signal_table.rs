//! POSIX signal → Ruby exception mapping.
//!
//! See doc/signal.md for the full plan. This module is the
//! single source of truth for:
//!
//! 1. Which signals monoruby installs an async-signal-safe handler for.
//! 2. Which Ruby class / message each pending signal lowers to at the
//!    next poll point.
//!
//! Deliberately omitted: SIGSEGV / SIGBUS / SIGFPE / SIGILL. These are
//! genuine runtime bugs; the kernel's default core-dump path is the right
//! response, not a Ruby `rescue`. SIGABRT and SIGTRAP keep the kernel's
//! default too, but a program may trap them, as in CRuby.

use crate::{MonorubyErr, Value};
use std::sync::atomic::{AtomicU32, AtomicU64, Ordering};

/// Process-global bitmap of pending Unix signals — bit `n` corresponds
/// to signal `n + 1` (SIGINT = 2 ⇒ bit 1). Written by [`signal_handler`],
/// drained at poll time.
///
/// This is deliberately a *process* global, not per-`Codegen` JIT data:
/// POSIX signals are process-wide, and `sigaction` is process-wide. With
/// per-Codegen storage, a second `Codegen` (e.g. another test thread)
/// re-pointing the process's handlers at *its* bitmap meant a signal
/// could be recorded in one Codegen's bitmap while the executing (or
/// forked-child) thread polled a different one — the signal was silently
/// lost. One global bitmap makes recording and draining agree no matter
/// which Codegen installed the handler.
pub(crate) static PENDING_SIGNALS: AtomicU32 = AtomicU32::new(0);

/// The process's signal handler, installed via `sigaction(2)` for every
/// armed signal (`sa_handler` style, so the kernel passes the signo).
///
/// Runs in async-signal context: the entire body is two lock-free relaxed
/// atomic ops — record the signo in the pending bitmap, then arm the poll
/// word's SIGNAL lane so the next safepoint drains it. No locks, no
/// allocation, no TLS. This replaces the old per-signo JIT asm stubs,
/// whose unsynchronized read-modify-write (`addl` without `lock`) could
/// race the preempt timer's `fetch_or` on the same word and lose one of
/// the two updates — and which turned into a call into freed JIT memory
/// if a signal arrived after the installing `Codegen` was dropped.
pub(crate) extern "C" fn signal_handler(signo: i32) {
    if (1..=32).contains(&signo) {
        PENDING_SIGNALS.fetch_or(1 << (signo - 1) as u32, Ordering::Relaxed);
    }
    crate::poll_flag::set_signal_from_handler();
    // After the bit, so that whoever the byte wakes finds it.
    wake_from_handler();
}

/// A pipe a signal handler writes one byte to, so that whoever polls its
/// read end learns of the signal however early it came. Both
/// descriptors in one word, `read << 32 | write`, so that the handler
/// reads a consistent pair with one load; [`NO_PIPE`] until
/// [`SignalPipe::read_fd`] first asks for it. Process-global like the
/// bitmap, and never closed while the process lives (the handler may be
/// about to write to it); the child of a `fork` replaces it
/// ([`SignalPipe::reset_in_child`]).
///
/// A byte can be read once, so each reader has its own: [`WAKE_PIPE`]
/// for the waits of the main thread that are a `poll`, and, where a
/// thread interrupts the waits that are not, `KICK_PIPE` for it.
pub(crate) struct SignalPipe(AtomicU64);

const NO_PIPE: u64 = u64::MAX;

/// The pipe through which a signal ends a wait of the main thread: the
/// handler writes a byte to it, and every wait main parks in polls its
/// read end ([`wake_fd`], `scheduler::native::park`).
///
/// `EINTR` alone cannot do this. A wait is "look at the pending bitmap,
/// then block in the kernel", and a signal that arrives between the two
/// has had its handler run by the time the syscall starts: nothing
/// interrupts the syscall, and the wait lasts until whatever else ends it
/// (#2816: a forked child inside `sleep 5` slept through `SIGTERM` and
/// exited 0). A byte in a pipe is still there when the poll starts,
/// however late. It also reaches main when the kernel ran the handler on
/// another kernel thread, where no syscall of main's is interrupted at
/// all.
static WAKE_PIPE: SignalPipe = SignalPipe::new();

/// The pipe that wakes the re-kick thread (`scheduler::kicker`), which
/// ends the waits of main that are *not* a poll — a blocking `read(2)`,
/// `waitpid(2)`, `flock(2)` — by interrupting them until the signal has
/// been converted (#2840). Linux has a kernel timer do that, and no
/// pipe.
#[cfg(not(any(target_os = "linux", target_os = "android")))]
pub(crate) static KICK_PIPE: SignalPipe = SignalPipe::new();

fn pipe_fds(word: u64) -> (i32, i32) {
    ((word >> 32) as u32 as i32, word as u32 as i32)
}

/// A pipe with both ends non-blocking (the handler must never stall on a
/// full pipe, and a drain must stop at an empty one) and close-on-exec,
/// packed as a [`SignalPipe`] holds it. `None` when the process is out
/// of descriptors: waits then fall back on `EINTR` alone.
fn new_pipe() -> Option<u64> {
    let mut fds = [0i32; 2];
    // SAFETY: plain pipe(2) into a two-element array; the flags are set
    // on our own freshly created descriptors.
    unsafe {
        if libc::pipe(fds.as_mut_ptr()) != 0 {
            return None;
        }
        for fd in fds {
            libc::fcntl(fd, libc::F_SETFL, libc::O_NONBLOCK);
            libc::fcntl(fd, libc::F_SETFD, libc::FD_CLOEXEC);
        }
    }
    Some(((fds[0] as u32 as u64) << 32) | fds[1] as u32 as u64)
}

fn close_pipe(word: u64) {
    let (read, write) = pipe_fds(word);
    // SAFETY: closing the two ends of a pipe this module created and no
    // longer publishes.
    unsafe {
        libc::close(read);
        libc::close(write);
    }
}

impl SignalPipe {
    const fn new() -> Self {
        SignalPipe(AtomicU64::new(NO_PIPE))
    }

    /// The descriptor to poll: readable from the moment a signal's
    /// handler has run until [`SignalPipe::drain`]. Created by the first
    /// call.
    ///
    /// The order that loses no signal: drain, *then* look at the pending
    /// bitmap, then poll. A signal before the look is found by it; a
    /// signal after it leaves a byte the poll returns on.
    pub(crate) fn read_fd(&self) -> Option<i32> {
        let word = self.0.load(Ordering::Acquire);
        if word != NO_PIPE {
            return Some(pipe_fds(word).0);
        }
        let new = new_pipe()?;
        // No lock (a lock would be one more thing a forked child can
        // inherit held): the loser of a race between two interpreters
        // of one process closes its own pipe.
        match self
            .0
            .compare_exchange(NO_PIPE, new, Ordering::AcqRel, Ordering::Acquire)
        {
            Ok(_) => Some(pipe_fds(new).0),
            Err(current) => {
                close_pipe(new);
                Some(pipe_fds(current).0)
            }
        }
    }

    /// Empty the pipe. A byte that arrives during or after the drain
    /// stays for the next poll, which is what it is for.
    pub(crate) fn drain(&self) {
        let word = self.0.load(Ordering::Acquire);
        if word == NO_PIPE {
            return;
        }
        let (read, _) = pipe_fds(word);
        let mut buf = [0u8; 64];
        // SAFETY: reading our own non-blocking pipe read end into a local.
        while unsafe { libc::read(read, buf.as_mut_ptr() as _, buf.len()) } > 0 {}
    }

    /// In the child of a `fork`: the pipe is shared with the parent
    /// (fork copies the descriptor table), so a signal to either process
    /// would wake both and a drain in one would swallow the other's
    /// byte. A fresh one; the bitmap, which is looked at before every
    /// poll, covers a signal that was handled before the replacement.
    pub(crate) fn reset_in_child(&self) {
        let old = self.0.load(Ordering::Acquire);
        if old == NO_PIPE {
            return;
        }
        self.0
            .store(new_pipe().unwrap_or(NO_PIPE), Ordering::Release);
        // The child has one thread, and its handler runs on it: none is
        // between its load of the old word and its write.
        close_pipe(old);
    }

    /// The handler's half: one byte, if there is a pipe. Async-signal-safe
    /// (`write(2)` on a non-blocking descriptor; a full pipe already says
    /// what the byte would), but it clobbers `errno`: the handler saves
    /// and restores it around its writes.
    pub(crate) fn write_from_handler(&self) {
        let word = self.0.load(Ordering::Acquire);
        if word == NO_PIPE {
            return;
        }
        let (_, write) = pipe_fds(word);
        let byte = 1u8;
        // SAFETY: one byte from a live local to a descriptor that stays
        // open for the life of the process.
        unsafe { libc::write(write, &byte as *const u8 as _, 1) };
    }
}

/// The descriptor a wait of the main thread adds to its poll set
/// ([`WAKE_PIPE`]).
pub(crate) fn wake_fd() -> Option<i32> {
    WAKE_PIPE.read_fd()
}

/// Empty the wake pipe.
pub(crate) fn drain_wake() {
    WAKE_PIPE.drain()
}

/// In the child of a `fork`: a fresh wake pipe.
pub(crate) fn reset_wake_pipe_in_child() {
    WAKE_PIPE.reset_in_child()
}

/// This thread's `errno`.
fn errno_location() -> *mut libc::c_int {
    // SAFETY: both return the calling thread's errno slot.
    unsafe {
        #[cfg(any(target_os = "linux", target_os = "android"))]
        return libc::__errno_location();
        #[cfg(not(any(target_os = "linux", target_os = "android")))]
        return libc::__error();
    }
}

/// The handler's wake-ups: a byte for main's poll, and the re-kick for
/// its other waits (`scheduler::kicker`). `errno` is left as the
/// interrupted code had it — the handler may have cut in between a
/// failing syscall and the code that reads its `errno`.
fn wake_from_handler() {
    let errno = errno_location();
    // SAFETY: `errno` is this thread's slot.
    let saved = unsafe { *errno };
    WAKE_PIPE.write_from_handler();
    crate::scheduler::kicker::notify_from_handler();
    // SAFETY: as above.
    unsafe { *errno = saved };
}

/// Atomically drain the pending-signal bitmap.
pub(crate) fn take_pending_signals() -> u32 {
    let pending = PENDING_SIGNALS.swap(0, Ordering::Relaxed);
    crate::scheduler::kicker::signals_taken();
    pending
}

/// The signals *pending*, drained by [`take_pending_signals`], are
/// pending again: the poll that took them cannot deliver them where it
/// is (`Executor::trap_command_scope`), and the next one will.
pub(crate) fn put_back_pending_signals(pending: u32) {
    PENDING_SIGNALS.fetch_or(pending, Ordering::Relaxed);
    crate::poll_flag::set_signal_from_handler();
}

/// Whether any signal is pending (without consuming it).
pub(crate) fn has_pending_signals() -> bool {
    PENDING_SIGNALS.load(Ordering::Relaxed) != 0
}

/// List of POSIX signals monoruby installs an async-signal handler
/// for *by default*. This is CRuby's default-convert set (verified
/// against CRuby 4.0.2): a terminating signal delivered to the process
/// is converted at the next poll point into a rescuable
/// `SignalException` (`Interrupt` for SIGINT). Signals whose CRuby
/// default is ignore/stop (CHLD, CONT, WINCH, TSTP, and PIPE and SYS,
/// which have a handler that does nothing, `Codegen::install_noop`, so
/// that a write raises `Errno::EPIPE`) are NOT in this set.
///
/// The `Process.kill("TERM", child); $?.signaled?` pattern keeps
/// working because an *uncaught* SignalException re-raises itself with
/// `SIG_DFL` at process exit (see `handle_error` in main.rs), so the
/// child still dies signal-terminated exactly like CRuby.
///
/// Order is delivery priority — lowest signo bit is consumed first.
pub(crate) const POSIX_SIGNALS: &[i32] = &[
    libc::SIGHUP,
    libc::SIGINT,
    libc::SIGQUIT,
    libc::SIGALRM,
    libc::SIGTERM,
    libc::SIGUSR1,
    libc::SIGUSR2,
];

/// Signals `Signal.trap` is allowed to install a handler for. An
/// async-signal-safe asm stub is pre-generated for each of these at
/// `Codegen::new` time (see codegen.rs), so trapping at runtime only
/// has to `sigaction(2)` the existing stub — no JIT codegen on a live
/// buffer.
///
/// Deliberately excluded:
/// - SIGKILL / SIGSTOP — uncatchable by the kernel (see `is_uncatchable`).
/// - SIGILL / SIGBUS / SIGFPE / SIGSEGV — genuine faults, which are
///   delivered to the thread that raised them rather than to the main
///   one; the kernel core-dump path is the right response. CRuby forbids
///   trapping these too (and SIGVTALRM, which both use internally) with
///   `ArgumentError: can't trap reserved signal`.
///
/// SIGTRAP and SIGABRT are in the set, as in CRuby (#3325). An
/// `abort(3)` ends the process even while SIGABRT is trapped: once the
/// handler has returned, the C library puts the signal back to its
/// default and raises it again.
// SIGPWR is Linux-only (signal 30); macOS / BSDs do not define it, and
// have SIGEMT and SIGINFO instead (as `SIGNAL_TABLE` in process.rs
// names them). The rest of the table is POSIX-portable. Two cfg-gated
// definitions keep `TRAPPABLE_SIGNALS` a plain `&[i32]` const.
#[cfg(target_os = "linux")]
pub(crate) const TRAPPABLE_SIGNALS: &[i32] = &[
    libc::SIGHUP,
    libc::SIGINT,
    libc::SIGQUIT,
    libc::SIGTRAP,
    libc::SIGABRT,
    libc::SIGUSR1,
    libc::SIGUSR2,
    libc::SIGPIPE,
    libc::SIGALRM,
    libc::SIGTERM,
    libc::SIGCHLD,
    libc::SIGCONT,
    libc::SIGTSTP,
    libc::SIGTTIN,
    libc::SIGTTOU,
    libc::SIGURG,
    libc::SIGXCPU,
    libc::SIGXFSZ,
    libc::SIGPROF,
    libc::SIGWINCH,
    libc::SIGIO,
    libc::SIGPWR,
    libc::SIGSYS,
];

#[cfg(not(target_os = "linux"))]
pub(crate) const TRAPPABLE_SIGNALS: &[i32] = &[
    libc::SIGHUP,
    libc::SIGINT,
    libc::SIGQUIT,
    libc::SIGTRAP,
    libc::SIGABRT,
    libc::SIGUSR1,
    libc::SIGUSR2,
    libc::SIGPIPE,
    libc::SIGALRM,
    libc::SIGTERM,
    libc::SIGCHLD,
    libc::SIGCONT,
    libc::SIGTSTP,
    libc::SIGTTIN,
    libc::SIGTTOU,
    libc::SIGURG,
    libc::SIGXCPU,
    libc::SIGXFSZ,
    libc::SIGPROF,
    libc::SIGWINCH,
    libc::SIGIO,
    libc::SIGSYS,
    libc::SIGEMT,
    libc::SIGINFO,
];

/// Whether the process was started with `signo` ignored (an `execve`
/// hands an ignored signal on: `nohup`, `trap '' INT` in a shell). Asked
/// once, by the first interpreter of the process before it installs a
/// handler; what a program traps later is not in it.
///
/// Never true of `SIGPIPE`: Rust's runtime ignores it before `main`, so
/// how it was before that is not to be seen here. Nor of `SIGABRT`,
/// which starts from its default however the process was started
/// ([`reset_sigabrt_at_start`]).
pub(crate) fn ignored_at_start(signo: i32) -> bool {
    static IGNORED: std::sync::OnceLock<u64> = std::sync::OnceLock::new();
    let ignored = IGNORED.get_or_init(|| {
        TRAPPABLE_SIGNALS
            .iter()
            .filter(|&&signo| signo != libc::SIGPIPE && signo != libc::SIGABRT)
            .filter(|&&signo| {
                // SAFETY: a query of the disposition into a local.
                unsafe {
                    let mut old: libc::sigaction = std::mem::zeroed();
                    libc::sigaction(signo, std::ptr::null(), &mut old) == 0
                        && old.sa_sigaction == libc::SIG_IGN
                }
            })
            .fold(0, |set, &signo| set | 1 << signo)
    });
    ignored & (1 << signo) != 0
}

/// Put a `SIGABRT` the process was started with as ignored back to its
/// default, so that an abort ends the process all the same: CRuby puts
/// its crash handler there whatever was inherited, and a program it
/// starts gets the default. Done once, by the first interpreter of the
/// process; what a program traps later is left alone.
pub(crate) fn reset_sigabrt_at_start() {
    static ONCE: std::sync::Once = std::sync::Once::new();
    ONCE.call_once(|| {
        // SAFETY: a query of the disposition into a local, and SIG_DFL,
        // which is always a valid disposition.
        unsafe {
            let mut old: libc::sigaction = std::mem::zeroed();
            if libc::sigaction(libc::SIGABRT, std::ptr::null(), &mut old) == 0
                && old.sa_sigaction == libc::SIG_IGN
            {
                libc::signal(libc::SIGABRT, libc::SIG_DFL);
            }
        }
    });
}

/// Whether `signo` may be trapped via `Signal.trap` / `Kernel#trap`.
pub(crate) fn is_trappable(signo: i32) -> bool {
    TRAPPABLE_SIGNALS.contains(&signo)
}

/// Signals the kernel does not allow catching at all. A trap attempt
/// on these is `Errno::EINVAL` ("Invalid argument - SIGKILL"), the
/// `sigaction(2)` failure CRuby raises.
pub(crate) fn is_uncatchable(signo: i32) -> bool {
    signo == libc::SIGKILL || signo == libc::SIGSTOP
}

/// Whether `signo` is part of the default-install set (its async stub is
/// `sigaction`'d at startup). On `Signal.trap(sig, "DEFAULT")` such a
/// signal keeps monoruby's runtime default (e.g. SIGINT ⇒ raise
/// `Interrupt`) rather than reverting to the kernel's `SIG_DFL`.
pub(crate) fn is_default_installed(signo: i32) -> bool {
    POSIX_SIGNALS.contains(&signo)
}

/// Whether the default of `signo` is a handler that does nothing
/// (CRuby's `sig_do_nothing`): a write to a closed pipe is then an
/// `Errno::EPIPE` and a refused system call its error, rather than the
/// end of the process. `Signal.trap` reports that state as nil.
pub(crate) fn default_is_noop(signo: i32) -> bool {
    signo == libc::SIGPIPE || signo == libc::SIGSYS
}

/// What a signal that `Signal.trap(sig, "DEFAULT")` put back is recorded
/// as, and one nothing has trapped ([`initial_disposition`], with one
/// exception), which is what the next `Signal.trap` answers: nil for the two whose default does nothing,
/// "DEFAULT" for the ones the interpreter converts and for SIGCHLD
/// (CRuby keeps a handler of its own on it), "SYSTEM_DEFAULT" for the
/// rest, whose default is the kernel's.
pub(crate) fn default_disposition(signo: i32) -> SignalDisposition {
    if default_is_noop(signo) {
        SignalDisposition::Ignore { from_nil: true }
    } else if is_default_installed(signo) || signo == libc::SIGCHLD {
        SignalDisposition::Default
    } else {
        SignalDisposition::SystemDefault
    }
}

/// What a signal is recorded as while nothing has trapped it: its
/// default, but for SIGABRT, whose first `Signal.trap` answers nil.
/// CRuby starts with a handler of its own on it (the one that reports
/// the abort as a crash), which is neither of the states `trap` has a
/// name for; here the kernel's default ends the process, and the answer
/// is the same. `"DEFAULT"` puts it to "SYSTEM_DEFAULT" on both.
pub(crate) fn initial_disposition(signo: i32) -> SignalDisposition {
    if signo == libc::SIGABRT {
        SignalDisposition::Ignore { from_nil: true }
    } else {
        default_disposition(signo)
    }
}

/// What should happen when a trapped signal is observed at the next
/// poll point, and what the *next* `Signal.trap` reports as the previous
/// handler. Stored per-signo in `Globals` (see globals.rs) and set by
/// `Signal.trap`.
#[derive(Clone, Copy)]
pub(crate) enum SignalDisposition {
    /// monoruby's runtime default: lower to the `signo_to_error`
    /// exception for default-installed signals (SIGINT ⇒ Interrupt),
    /// otherwise the OS `SIG_DFL` applies and the bit is never set.
    /// Reported back to Ruby as `"DEFAULT"`.
    Default,
    /// The OS default disposition (`SIG_DFL`). Reported as
    /// `"SYSTEM_DEFAULT"`. This is the initial state of every signal
    /// except the default-installed set.
    SystemDefault,
    /// Swallow the signal (`SIG_IGN` at the OS level, so the pending bit
    /// is normally never set — the poll arm is a defensive drop).
    /// `from_nil` records whether it was requested via `nil` (reported
    /// back as `nil`) or via "IGNORE"/"SIG_IGN" (reported as `"IGNORE"`).
    Ignore { from_nil: bool },
    /// Invoke this Ruby object (passed the signo) via `#call` at the poll
    /// point. May be a `Proc`, `Method`, or any callable — non-callables
    /// raise `NoMethodError` at delivery, matching CRuby.
    Handler(Value),
    /// A String of Ruby source (any String command that is not one of
    /// the reserved words), evaluated at the poll point each time the
    /// signal arrives (`Executor::eval_trap_command`). Reported back as
    /// the String itself.
    Command(Value),
    /// `"EXIT"`: the signal ends the process, by a `SystemExit` raised
    /// in the main thread at the poll point (so `ensure` clauses and the
    /// `at_exit` handlers run, and the status is 0). Reported as
    /// `"EXIT"`.
    Exit,
}

impl SignalDisposition {
    /// The Ruby object this disposition keeps alive, for the collector.
    pub(crate) fn held_value(&self) -> Option<Value> {
        match self {
            Self::Handler(v) | Self::Command(v) => Some(*v),
            _ => None,
        }
    }

    /// Whether signals with this disposition are caught by the
    /// interpreter's own handler and dealt with at a poll point.
    pub(crate) fn is_caught(&self) -> bool {
        matches!(self, Self::Handler(_) | Self::Command(_) | Self::Exit)
    }
}

/// Convert a pending signo into the Ruby error the poll point should
/// raise. Returns `None` for signals we do not handle (defensive: the
/// asm stub only sets bits for signals we installed, so this should be
/// unreachable in practice).
pub(crate) fn signo_to_error(signo: i32) -> Option<MonorubyErr> {
    let err = match signo {
        libc::SIGINT => MonorubyErr::interrupt("Interrupt"),
        libc::SIGTERM => MonorubyErr::signalexception("SIGTERM"),
        libc::SIGHUP => MonorubyErr::signalexception("SIGHUP"),
        libc::SIGUSR1 => MonorubyErr::signalexception("SIGUSR1"),
        libc::SIGUSR2 => MonorubyErr::signalexception("SIGUSR2"),
        libc::SIGQUIT => MonorubyErr::signalexception("SIGQUIT"),
        libc::SIGALRM => MonorubyErr::signalexception("SIGALRM"),
        libc::SIGPIPE => MonorubyErr::signalexception("SIGPIPE"),
        _ => return None,
    };
    Some(err)
}

/// The lowest-numbered pending signo in `bitmap`, or `None` if no bits
/// are set. Bit `n` corresponds to signo `n + 1` (so SIGINT = 2 ⇒ bit
/// 1). Lowest-numbered wins, matching A6 delivery priority. The poll
/// point looks the signo up in the per-signal trap table before deciding
/// whether to run a handler, ignore it, or fall back to `signo_to_error`.
pub(crate) fn lowest_pending_signo(bitmap: u32) -> Option<i32> {
    if bitmap == 0 {
        None
    } else {
        Some(bitmap.trailing_zeros() as i32 + 1)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::MonorubyErrKind;
    use crate::globals::{INTERRUPT_CLASS, SIGNAL_EXCEPTION_CLASS};

    /// SIGINT maps to the dedicated `Interrupt` class with the
    /// conventional "Interrupt" message (A4 in doc/signal.md).
    #[test]
    fn sigint_maps_to_interrupt() {
        let err = signo_to_error(libc::SIGINT).expect("SIGINT must map");
        assert_eq!(err.kind(), &MonorubyErrKind::Other(INTERRUPT_CLASS));
        assert_eq!(err.message(), "Interrupt");
    }

    /// Every pre-wired terminate-class signal maps to `SignalException`
    /// with a "SIG…" message (A3 / A6 in doc/signal.md). These
    /// arms are unreachable through the default install set (SIGINT
    /// only), so this is their only coverage until A7 (`Signal.trap`)
    /// flips the install bit.
    #[test]
    fn terminate_signals_map_to_signalexception() {
        for (signo, msg) in [
            (libc::SIGTERM, "SIGTERM"),
            (libc::SIGHUP, "SIGHUP"),
            (libc::SIGUSR1, "SIGUSR1"),
            (libc::SIGUSR2, "SIGUSR2"),
            (libc::SIGQUIT, "SIGQUIT"),
            (libc::SIGPIPE, "SIGPIPE"),
        ] {
            let err = signo_to_error(signo).unwrap_or_else(|| panic!("{msg} must map"));
            assert_eq!(
                err.kind(),
                &MonorubyErrKind::Other(SIGNAL_EXCEPTION_CLASS),
                "{msg} should lower to SignalException"
            );
            assert_eq!(err.message(), msg);
        }
    }

    /// Signals deliberately left to the kernel (SIGSEGV, …) and any
    /// other unmapped signo hit the defensive fall-through and return
    /// `None`.
    #[test]
    fn unmapped_signo_returns_none() {
        assert!(signo_to_error(libc::SIGSEGV).is_none());
        assert!(signo_to_error(libc::SIGCHLD).is_none());
    }

    /// An empty bitmap drains to no signo.
    #[test]
    fn empty_bitmap_is_none() {
        assert!(lowest_pending_signo(0).is_none());
    }

    /// A single pending bit drains to its signo, which maps to the
    /// matching error. Bit `n` corresponds to signo `n + 1`, so SIGINT
    /// (signo 2) is bit 1.
    #[test]
    fn single_pending_bit_drains() {
        let bit = 1u32 << (libc::SIGINT - 1) as u32;
        let signo = lowest_pending_signo(bit).expect("SIGINT bit must drain");
        assert_eq!(signo, libc::SIGINT);
        let err = signo_to_error(signo).expect("SIGINT must map");
        assert_eq!(err.kind(), &MonorubyErrKind::Other(INTERRUPT_CLASS));
    }

    /// When several signals are pending the lowest signo wins (delivery
    /// priority, per A6). SIGINT (2) beats SIGTERM (15).
    #[test]
    fn lowest_signo_wins() {
        let bitmap = (1u32 << (libc::SIGINT - 1) as u32) | (1u32 << (libc::SIGTERM - 1) as u32);
        let signo = lowest_pending_signo(bitmap).expect("must drain");
        assert_eq!(signo, libc::SIGINT, "SIGINT must win over SIGTERM");
    }

    /// A pending bit for an unmapped signo (SIGTRAP, signo 5) drains to
    /// its signo but `signo_to_error` returns `None` — the poll point
    /// then drops it (Default disposition, no mapping).
    #[test]
    fn pending_unmapped_bit_is_none() {
        let bit = 1u32 << (libc::SIGTRAP - 1) as u32;
        let signo = lowest_pending_signo(bit).expect("bit must drain to a signo");
        assert_eq!(signo, libc::SIGTRAP);
        assert!(signo_to_error(signo).is_none());
    }
}
