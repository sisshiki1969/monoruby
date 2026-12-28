//! The re-kick: a signal ends a wait of the main thread that is not a
//! `poll`.
//!
//! A wait is "look at the pending-signal bitmap, then block in a
//! syscall", and a signal that arrives between the two has had its
//! handler run by the time the syscall starts: no `EINTR` comes, and the
//! wait lasts until the syscall returns by itself. The waits that are a
//! `poll` watch the pipe the handler writes to
//! (`signal_table::wake_fd`, #2816). The others — a blocking `read(2)`
//! or `write(2)`, `waitpid(2)`, `flock(2)`, a FIFO `open(2)`,
//! `getaddrinfo(3)`, a call into an extension or through FFI — have
//! nothing to watch (#2840).
//!
//! CRuby does not close that window either: its timer thread interrupts
//! the blocked thread again and again until it has come back
//! (`ubf_wakeup_all_threads`). This is the same heal. For as long as a
//! signal stays pending, the unblocking signal (`native::UBF_SIGNAL`,
//! whose handler does nothing) is sent to the main kernel thread, first
//! after [`FIRST_TICK`] and then again and again. A kick that lands
//! inside the syscall makes it return `EINTR`, and the caller's poll
//! point converts the signal; one that lands before it is followed by
//! the next.
//!
//! Nearly every signal is converted within microseconds, at main's next
//! poll point, and is gone by the first tick: no kick is sent at all.
//! The ones that are sent reach main wherever it is — blocked, or in a
//! long native operation that has no poll point — which costs nothing
//! there but an `EINTR` on whatever syscall is in flight, as the signal
//! itself would have caused had it arrived a moment later.
//!
//! What sends the kicks depends on the platform ([`imp`]):
//!
//! - Linux: a POSIX timer of the kernel's, aimed at the main kernel
//!   thread (`SIGEV_THREAD_ID`). The signal handler arms it, and main
//!   disarms it when it has drained the bitmap. No thread: a second
//!   thread makes every process — every forked child above all — wait
//!   for it to be scheduled and die before the process is gone, which
//!   was 1.2 ms per `fork` on a virtual machine.
//! - Elsewhere (no `timer_create` on macOS): a thread that the handler
//!   wakes through a pipe, and that kicks with `pthread_kill`.

use std::time::Duration;

/// How long a signal may stay pending before main is interrupted for
/// it: long enough for a main thread that is running to have reached a
/// poll point.
const FIRST_TICK: Duration = Duration::from_millis(1);

/// The longest interval between two kicks, for a main thread that will
/// not come back (an extension's loop that retries on `EINTR`).
const MAX_TICK: Duration = Duration::from_millis(10);

/// Takes the thread out of the kick target when it ends: a thread-local,
/// so its destructor runs on the thread itself.
struct Registered;

impl Drop for Registered {
    fn drop(&mut self) {
        imp::unregister();
    }
}

thread_local! {
    static REGISTERED: Registered = const { Registered };
}

/// The calling thread is the one that converts signals — the thread an
/// interpreter was created on, or the only thread of a forked child:
/// kicks go to it from now on.
///
/// One target per process. A process that runs several interpreters (the
/// test harness) kicks the thread of the one created last, which is no
/// worse for the others than having no kicks.
pub(crate) fn register_main() {
    // Forces the thread-local, and so its destructor, into existence. A
    // thread that is already being torn down registers nothing.
    if REGISTERED.try_with(|_| ()).is_ok() {
        imp::register();
    }
}

/// The signal handler's part: a signal is pending from now on.
/// Async-signal-safe; it may clobber `errno`, which the handler saves.
pub(crate) fn notify_from_handler() {
    imp::notify_from_handler();
}

/// The pending bitmap has just been drained, by the thread that converts
/// the signals.
pub(crate) fn signals_taken() {
    imp::signals_taken();
}

/// No kicks while this lives: a process about to replace itself with
/// `execve` puts the dispositions back to their defaults first, and the
/// default action of the unblocking signal is to terminate. Dropped —
/// kicks are sent again — when the `execve` failed.
pub(crate) struct Suspended(imp::Suspended);

pub(crate) fn suspend() -> Suspended {
    Suspended(imp::suspend())
}

impl Drop for Suspended {
    fn drop(&mut self) {
        imp::resume(&self.0);
    }
}

/// In the child of a `fork`, on its only thread, which converts the
/// signals from now on: nothing that sent the parent's kicks exists
/// here.
pub(crate) fn reset_in_child() {
    imp::reset_in_child();
}

#[cfg(any(target_os = "linux", target_os = "android"))]
mod imp {
    use super::{FIRST_TICK, MAX_TICK};
    use crate::codegen::signal_table;
    use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};

    /// The timer and the thread it kicks, `tid << 32 | timer id` (the
    /// kernel's ids, both of them `int`s), in one word so that the
    /// handler reads a consistent pair. [`NONE`] when there is none.
    ///
    /// No lock around it: the kernel checks an id it is handed, so the
    /// worst a stale one does is an `EINVAL`, and a timer whose thread
    /// has ended sends its signal nowhere.
    static TIMER: AtomicU64 = AtomicU64::new(NONE);

    const NONE: u64 = u64::MAX;

    /// Whether the handler has armed the timer since main last disarmed
    /// it: main's poll points ask this, not the kernel.
    static ARMED: AtomicBool = AtomicBool::new(false);

    fn pack(tid: i32, id: i32) -> u64 {
        ((tid as u32 as u64) << 32) | id as u32 as u64
    }

    fn tid_of(word: u64) -> i32 {
        (word >> 32) as u32 as i32
    }

    fn id_of(word: u64) -> i32 {
        word as u32 as i32
    }

    fn this_thread() -> i32 {
        // SAFETY: gettid has no preconditions.
        (unsafe { libc::syscall(libc::SYS_gettid) }) as i32
    }

    /// A timer that sends the unblocking signal to kernel thread `tid`
    /// of this process. The raw syscalls throughout, not glibc's
    /// `timer_*`: its `timer_t` is not the kernel's id, and the handler
    /// must be able to arm the timer with nothing in between.
    fn create(tid: i32) -> Option<i32> {
        // SAFETY: `sigevent` is plain data, zero is a valid value of it,
        // and the kernel writes one `int` to `id`.
        unsafe {
            let mut ev: libc::sigevent = std::mem::zeroed();
            ev.sigev_notify = libc::SIGEV_THREAD_ID;
            ev.sigev_signo = super::super::native::UBF_SIGNAL;
            ev.sigev_notify_thread_id = tid;
            let mut id: libc::c_int = 0;
            let ret = libc::syscall(
                libc::SYS_timer_create,
                libc::CLOCK_MONOTONIC,
                &mut ev as *mut libc::sigevent,
                &mut id as *mut libc::c_int,
            );
            (ret == 0).then_some(id)
        }
    }

    fn delete(id: i32) {
        // SAFETY: an id is all the kernel is handed.
        unsafe { libc::syscall(libc::SYS_timer_delete, id) };
    }

    fn timespec(d: std::time::Duration) -> libc::timespec {
        libc::timespec {
            tv_sec: d.as_secs() as libc::time_t,
            tv_nsec: d.subsec_nanos() as libc::c_long,
        }
    }

    /// Arm (`on`) or disarm the timer. Async-signal-safe: one load and
    /// one syscall.
    fn set(on: bool) {
        let word = TIMER.load(Ordering::Acquire);
        if word == NONE {
            return;
        }
        let spec = if on {
            libc::itimerspec {
                it_value: timespec(FIRST_TICK),
                it_interval: timespec(MAX_TICK),
            }
        } else {
            // SAFETY: plain data; all zeroes disarms.
            unsafe { std::mem::zeroed() }
        };
        // SAFETY: a valid itimerspec, and no old value asked for.
        unsafe {
            libc::syscall(
                libc::SYS_timer_settime,
                id_of(word),
                0,
                &spec as *const libc::itimerspec,
                std::ptr::null_mut::<libc::itimerspec>(),
            )
        };
    }

    fn install(tid: i32) {
        // The signal a kick is must have its do-nothing handler before
        // anything can send one.
        super::super::native::ensure_ubf_handler();
        let new = create(tid).map_or(NONE, |id| pack(tid, id));
        let old = TIMER.swap(new, Ordering::AcqRel);
        if old != NONE {
            delete(id_of(old));
        }
        // A signal handled while there was no timer to arm.
        if signal_table::has_pending_signals() {
            notify_from_handler();
        }
    }

    pub(super) fn register() {
        install(this_thread());
    }

    pub(super) fn unregister() {
        let word = TIMER.load(Ordering::Acquire);
        if word != NONE
            && tid_of(word) == this_thread()
            && TIMER
                .compare_exchange(word, NONE, Ordering::AcqRel, Ordering::Relaxed)
                .is_ok()
        {
            delete(id_of(word));
        }
    }

    pub(super) fn notify_from_handler() {
        ARMED.store(true, Ordering::Release);
        set(true);
    }

    pub(super) fn signals_taken() {
        if !ARMED.swap(false, Ordering::AcqRel) {
            return;
        }
        set(false);
        // A signal whose handler ran between the drain and the disarm
        // armed a timer that the disarm then stopped.
        if signal_table::has_pending_signals() {
            notify_from_handler();
        }
    }

    /// The thread the deleted timer kicked, 0 if there was none.
    pub(super) struct Suspended(i32);

    pub(super) fn suspend() -> Suspended {
        // Deleted, not disarmed: a handler that runs from here on has
        // nothing to arm.
        let old = TIMER.swap(NONE, Ordering::AcqRel);
        if old == NONE {
            return Suspended(0);
        }
        delete(id_of(old));
        Suspended(tid_of(old))
    }

    pub(super) fn resume(suspended: &Suspended) {
        if suspended.0 != 0 {
            install(suspended.0);
        }
    }

    pub(super) fn reset_in_child() {
        // `fork` does not copy timers.
        TIMER.store(NONE, Ordering::Release);
        ARMED.store(false, Ordering::Release);
        super::register_main();
    }
}

#[cfg(not(any(target_os = "linux", target_os = "android")))]
mod imp {
    //! The thread uses nothing but atomics and raw syscalls: it holds no
    //! lock a forked child could inherit (the one spin flag is reset
    //! there), allocates nothing, and blocks every signal, so that the
    //! kernel never picks it to run a handler.

    use super::{FIRST_TICK, MAX_TICK};
    use crate::codegen::signal_table::{self, KICK_PIPE};
    use std::sync::atomic::{AtomicBool, AtomicUsize, Ordering};
    use std::time::Duration;

    /// The helper needs a few frames of syscall wrappers and no more.
    const STACK_SIZE: usize = 64 * 1024;

    /// The kernel thread to kick, as a `pthread_t`: the main thread, the
    /// one that converts the signals. 0 when there is none.
    ///
    /// `pthread_kill` on a thread that has ended is undefined, so the
    /// value is read and used under [`LOCK`], and a thread that
    /// registered itself takes its entry out, under the same lock,
    /// before it ends ([`unregister`]).
    static TARGET: AtomicUsize = AtomicUsize::new(0);

    /// A spin flag rather than a mutex: the child of a `fork` can put it
    /// back by storing `false`, whoever held it in the parent.
    static LOCK: AtomicBool = AtomicBool::new(false);

    /// Whether this process has its re-kick thread.
    static STARTED: AtomicBool = AtomicBool::new(false);

    /// Kicks held back ([`suspend`]), by how many callers.
    static SUSPENDED: AtomicUsize = AtomicUsize::new(0);

    struct Locked;

    fn lock() -> Locked {
        while LOCK
            .compare_exchange_weak(false, true, Ordering::Acquire, Ordering::Relaxed)
            .is_err()
        {
            std::thread::yield_now();
        }
        Locked
    }

    impl Drop for Locked {
        fn drop(&mut self) {
            LOCK.store(false, Ordering::Release);
        }
    }

    fn this_thread() -> usize {
        // SAFETY: pthread_self has no preconditions.
        (unsafe { libc::pthread_self() }) as usize
    }

    pub(super) fn register() {
        {
            let _locked = lock();
            TARGET.store(this_thread(), Ordering::Release);
        }
        start();
    }

    pub(super) fn unregister() {
        let _locked = lock();
        let _ = TARGET.compare_exchange(this_thread(), 0, Ordering::AcqRel, Ordering::Relaxed);
    }

    pub(super) fn notify_from_handler() {
        KICK_PIPE.write_from_handler();
    }

    /// The thread looks at the bitmap itself.
    pub(super) fn signals_taken() {}

    pub(super) struct Suspended;

    pub(super) fn suspend() -> Suspended {
        // Under the lock: no kick is in flight when this returns.
        let _locked = lock();
        SUSPENDED.fetch_add(1, Ordering::AcqRel);
        Suspended
    }

    pub(super) fn resume(_: &Suspended) {
        SUSPENDED.fetch_sub(1, Ordering::AcqRel);
    }

    pub(super) fn reset_in_child() {
        // The parent's thread does not exist here, its pipe is the
        // parent's, and the spin flag is as some thread of the parent
        // left it.
        LOCK.store(false, Ordering::Release);
        SUSPENDED.store(0, Ordering::Release);
        TARGET.store(0, Ordering::Release);
        let started = STARTED.swap(false, Ordering::AcqRel);
        KICK_PIPE.reset_in_child();
        if started {
            super::register_main();
        }
    }

    fn start() {
        if STARTED.swap(true, Ordering::AcqRel) {
            return;
        }
        let spawned = KICK_PIPE.read_fd().is_some_and(|read| {
            // The new thread starts with the mask of the one that
            // creates it. Every signal is blocked there for the
            // creation, so that there is no moment at which the kernel
            // could hand it one.
            // SAFETY: a signal set built on the stack; the mask of this
            // thread is put back as it was.
            unsafe {
                let mut all: libc::sigset_t = std::mem::zeroed();
                let mut old: libc::sigset_t = std::mem::zeroed();
                libc::sigfillset(&mut all);
                libc::pthread_sigmask(libc::SIG_SETMASK, &all, &mut old);
                let spawned = crate::native_thread::spawn(STACK_SIZE, move || run(read)).is_ok();
                libc::pthread_sigmask(libc::SIG_SETMASK, &old, std::ptr::null_mut());
                spawned
            }
        });
        if !spawned {
            // Out of descriptors or threads: as before, `EINTR` alone.
            STARTED.store(false, Ordering::Release);
        }
    }

    fn sleep(d: Duration) {
        let ts = libc::timespec {
            tv_sec: d.as_secs() as libc::time_t,
            tv_nsec: d.subsec_nanos() as libc::c_long,
        };
        // SAFETY: plain nanosleep on a valid timespec. It cannot be
        // interrupted (every signal is blocked on this thread), and a
        // short sleep would only make the next kick come early.
        unsafe { libc::nanosleep(&ts, std::ptr::null_mut()) };
    }

    /// Interrupt the main thread's syscall, if it is in one.
    fn kick() {
        let _locked = lock();
        let target = TARGET.load(Ordering::Acquire);
        if target != 0 && SUSPENDED.load(Ordering::Acquire) == 0 {
            super::super::native::ensure_ubf_handler();
            // SAFETY: `target` is a live thread — it takes itself out of
            // `TARGET` under the lock held here before it ends — and the
            // signal has a handler that does nothing.
            unsafe {
                libc::pthread_kill(target as libc::pthread_t, super::super::native::UBF_SIGNAL)
            };
        }
    }

    /// The re-kick thread's body. `read` is the read end of [`KICK_PIPE`].
    fn run(read: i32) {
        super::super::set_current_native_name(b"monoruby-signal");
        loop {
            // Before the poll, as every wait on a signal pipe: a signal
            // handled before the pipe existed, or one whose byte the
            // drain below took, is in the bitmap.
            let mut tick = FIRST_TICK;
            while signal_table::has_pending_signals() {
                sleep(tick);
                if !signal_table::has_pending_signals() {
                    break;
                }
                kick();
                tick = (tick * 2).min(MAX_TICK);
            }
            let mut pfd = libc::pollfd {
                fd: read,
                events: libc::POLLIN,
                revents: 0,
            };
            // SAFETY: one valid pollfd.
            let ret = unsafe { libc::poll(&mut pfd, 1, -1) };
            if ret < 0 {
                if std::io::Error::last_os_error().raw_os_error() == Some(libc::EINTR) {
                    continue;
                }
                return;
            }
            if pfd.revents & libc::POLLIN == 0 {
                // The descriptor was closed under us (a program that
                // closes every descriptor it did not open): nothing left
                // to wait on, and a loop here would spin.
                return;
            }
            KICK_PIPE.drain();
        }
    }
}

#[cfg(test)]
mod tests {
    use super::super::native::{BEFORE_BLOCK, BlockSite};
    use crate::tests::run_test_no_result_check;
    use BlockSite::*;
    use std::sync::atomic::{AtomicI32, Ordering};

    /// The process the test runs in: the hook fires in its forked child.
    static PARENT: AtomicI32 = AtomicI32::new(0);

    /// [`BEFORE_BLOCK`] in the forked child (not in a child of its own):
    /// `SIGTERM` to itself, once. The child has one thread that takes
    /// signals, so the handler has run by the time `kill` returns — after
    /// the look at the pending signals, before the syscall.
    fn term_self_in_the_child() {
        // SAFETY: getpid, getppid and a signal to ourselves.
        unsafe {
            if libc::getppid() == PARENT.load(Ordering::Relaxed) {
                BEFORE_BLOCK.with(|h| h.set(None));
                libc::kill(libc::getpid(), libc::SIGTERM);
            }
        }
    }

    /// How long a child may stay blocked before the test gives up on it.
    const GIVE_UP: u32 = 20;

    /// Run `child` as the block of a forked child whose first blocking
    /// syscall at `site` on the main thread is hit by a `SIGTERM` in the
    /// window, and answer what the parent's `$?` says: the signal that
    /// killed the child, or its exit status + 1000. A child that is
    /// still there after [`GIVE_UP`] seconds is killed (`SIGKILL`, 9).
    fn child_signalled_in_the_window(site: BlockSite, child: &str) -> i64 {
        // SAFETY: getpid has no preconditions.
        PARENT.store(unsafe { libc::getpid() }, Ordering::Relaxed);
        BEFORE_BLOCK.with(|h| h.set(Some((site, term_self_in_the_child))));
        let res = run_test_no_result_check(&format!(
            r#"
            pid = fork do
              {child}
            end
            watchdog = Thread.new do
              sleep {GIVE_UP}
              Process.kill("KILL", pid) rescue nil
            end
            Process.wait(pid)
            status = $?
            watchdog.kill
            watchdog.join
            status.signaled? ? status.termsig : status.exitstatus + 1000
            "#
        ));
        BEFORE_BLOCK.with(|h| h.set(None));
        res.try_fixnum().expect("an Integer")
    }

    /// The outcomes of `cases` that are not `expected`.
    fn unexpected(cases: &[(BlockSite, &str)], expected: i64) -> Vec<(String, i64)> {
        cases
            .iter()
            .map(|(site, child)| (*child, child_signalled_in_the_window(*site, child)))
            .filter(|(_, status)| *status != expected)
            .map(|(child, status)| (child.trim().to_string(), status))
            .collect()
    }

    /// #2840: a signal that arrives between the look at the pending
    /// signals and a blocking syscall that is not a poll ends the wait.
    /// Its handler has run by the time the syscall starts, so no `EINTR`
    /// comes from the signal itself; the re-kick sends the one
    /// that does. Each of these used to stay blocked: for good on the
    /// pipes, the lock and the FIFO, for as long as its child ran on the
    /// waits.
    #[test]
    fn a_signal_just_before_a_blocking_syscall_ends_it() {
        let failed = unexpected(
            &[
                (IoSyscall, "r, w = IO.pipe; r.read(1)"),
                (IoSyscall, "r, w = IO.pipe; r.read"),
                (IoSyscall, "r, w = IO.pipe; r.gets"),
                (IoSyscall, "r, w = IO.pipe; w.write('x' * 1_000_000)"),
                (IoCall, "r, w = IO.pipe; r.sysread(1)"),
                (IoCall, "r, w = IO.pipe; r.readpartial(1)"),
                // A child of the child, which ends when the pipe does.
                (
                    GvlLess,
                    "r, w = IO.pipe; pid = fork { w.close; r.read }; r.close; Process.wait(pid)",
                ),
                (
                    GvlLess,
                    "r, w = IO.pipe; fork { w.close; r.read }; r.close; Process.waitall",
                ),
                // Keep the command blocked until its parent dies. Unlike
                // sleep, cat then sees EOF and releases the test runner's
                // output pipes immediately. Only the parent owns the writer.
                (
                    GvlLess,
                    "r, w = IO.pipe; STDIN.reopen(r); system('cat'); w.close",
                ),
                (GvlLess, "r, w = IO.pipe; STDIN.reopen(r); `cat`; w.close"),
                (
                    GvlLess,
                    "r, w = IO.pipe; STDIN.reopen(r); IO.popen(['cat']).close; w.close",
                ),
                // `flock` against another open file description of the
                // same file never returns.
                (
                    GvlLess,
                    r#"
                    path = "/tmp/monoruby_kicker_#{$$}"
                    begin
                      a = File.open(path, "w"); a.flock(File::LOCK_EX)
                      File.open(path) { |b| b.flock(File::LOCK_EX) }
                    ensure
                      File.unlink(path)
                    end
                    "#,
                ),
                // Nothing ever opens the other end.
                (
                    GvlLess,
                    r#"
                    path = "/tmp/monoruby_kicker_#{$$}"
                    File.mkfifo(path)
                    begin
                      File.open(path)
                    ensure
                      File.unlink(path)
                    end
                    "#,
                ),
                // With another thread alive.
                (
                    GvlLess,
                    "Thread.new { sleep }; r, w = IO.pipe; pid = fork { w.close; r.read }; r.close; Process.wait(pid)",
                ),
            ],
            libc::SIGTERM as i64,
        );
        assert!(failed.is_empty(), "not ended by the signal: {failed:#?}");
    }

    /// A trap handler for that signal runs inside the wait, and the
    /// syscall is issued again.
    #[test]
    fn a_trapped_signal_just_before_a_blocking_syscall_runs_its_handler() {
        let failed = unexpected(
            &[
                // The handler provides what the read waits for.
                (
                    IoSyscall,
                    r#"
                    r, w = IO.pipe
                    trap("TERM") { w.write("x") }
                    exit!(r.read(1) == "x" ? 7 : 8)
                    "#,
                ),
                // The wait goes on until its child ends; the handler has
                // run long before.
                (
                    GvlLess,
                    r#"
                    at = nil
                    t0 = Process.clock_gettime(Process::CLOCK_MONOTONIC)
                    trap("TERM") { at = Process.clock_gettime(Process::CLOCK_MONOTONIC) - t0 }
                    ok = system("sleep 1")
                    dt = Process.clock_gettime(Process::CLOCK_MONOTONIC) - t0
                    exit!(at && at < 0.5 && ok && dt >= 1 ? 7 : 8)
                    "#,
                ),
                (
                    GvlLess,
                    r#"
                    at = nil
                    t0 = Process.clock_gettime(Process::CLOCK_MONOTONIC)
                    trap("TERM") { at = Process.clock_gettime(Process::CLOCK_MONOTONIC) - t0 }
                    out = `sleep 1; echo done`
                    exit!(at && at < 0.5 && out == "done\n" ? 7 : 8)
                    "#,
                ),
            ],
            1007,
        );
        assert!(
            failed.is_empty(),
            "the handler did not run in the wait: {failed:#?}"
        );
    }

    /// An in-process `exec` holds the kicks back while the dispositions
    /// are at their defaults, and lets them go again when it failed.
    #[test]
    fn a_failed_exec_resumes_the_kicks() {
        let res = run_test_no_result_check(
            r#"
            pid = fork do
              begin
                exec("/nonexistent/monoruby_kicker")
              rescue SystemCallError
                exit!(7)
              end
              exit!(8)
            end
            Process.wait(pid)
            $?.exitstatus
            "#,
        );
        assert_eq!(res.try_fixnum(), Some(7));
    }
}
