mod buf;
mod writeconv;

use std::{
    cell::{Cell, RefCell},
    io::{BufRead, IsTerminal, Read, Seek, SeekFrom},
    mem::ManuallyDrop,
    os::fd::{AsFd, AsRawFd, FromRawFd, IntoRawFd},
    rc::Rc,
    sync::{LazyLock, Mutex, MutexGuard},
};

use buf::{DrainErr, IoReader, IoWriter, RawRead, ReadOnto, StdFd, WriteBuf};
pub(crate) use buf::{
    Fed, IO_BUF_CAPA, WaitHint, feed_next_read, sched_begin, sched_end, sched_probe_writes,
    take_wait_hint,
};
pub(crate) use writeconv::WriteConv;

use super::*;

/// monoruby's own buffers for the three standard descriptors.
///
/// Process-global rather than per-`IO`-object: `$stdout` / `STDOUT` and
/// any other IO naming fd 1 must share one buffer, or their output
/// interleaves in the wrong order. A `Mutex` rather than a `thread_local!`
/// for the same reason across the test harness, which runs one
/// interpreter per OS thread over the same standard descriptors. Ruby
/// `Thread`s of one interpreter take turns under its GVL, so this is
/// uncontended in normal use, and the guard is never held across a GVL
/// release (each call locks, works, and returns).
static STDIN_BUF: LazyLock<Mutex<IoReader<StdFd>>> =
    LazyLock::new(|| Mutex::new(IoReader::new(StdFd::new(0))));
/// The standard input's `cbuf` (see `FileDescriptor::cbuf`), process-wide
/// like its read buffer.
static STDIN_CBUF: Mutex<ReadChars> = Mutex::new(ReadChars::new());
static STDOUT_BUF: LazyLock<Mutex<IoWriter<StdFd>>> = LazyLock::new(|| {
    let fd = StdFd::new(1);
    // CRuby: `$stdout.sync` is false, on a TTY as well — a TTY instead
    // writes through via `FMODE_TTY`.
    let tty = fd.is_terminal();
    Mutex::new(IoWriter::new(fd, false, tty))
});
static STDERR_BUF: LazyLock<Mutex<IoWriter<StdFd>>> = LazyLock::new(|| {
    let fd = StdFd::new(2);
    let tty = fd.is_terminal();
    // CRuby: `$stderr.sync` is true.
    Mutex::new(IoWriter::new(fd, true, tty))
});

fn stdin_buf() -> MutexGuard<'static, IoReader<StdFd>> {
    STDIN_BUF.lock().unwrap()
}

pub(crate) fn stdout_buf() -> MutexGuard<'static, IoWriter<StdFd>> {
    STDOUT_BUF.lock().unwrap()
}

fn stderr_buf() -> MutexGuard<'static, IoWriter<StdFd>> {
    STDERR_BUF.lock().unwrap()
}

/// The three standard streams' locks, held across a `fork(2)` — see
/// [`crate::fork`]. Process-global (see the buffers above), so a fork on
/// one OS thread can catch another thread inside a `write` or a `read`;
/// the child would then block on its first `puts`, or at the latest on
/// the flush its own exit performs. Held by the forking thread instead,
/// each lock is owned in both processes by a thread that exists there.
/// (A thread blocked in a `read(2)` on stdin holds that lock for the
/// wait, so a fork elsewhere in the process waits with it; a Ruby
/// thread waits for stdin with the GVL released and the lock not held,
/// so this concerns only an embedder running several interpreters.)
pub(crate) struct ForkLocks {
    _stdin: MutexGuard<'static, IoReader<StdFd>>,
    _stdout: MutexGuard<'static, IoWriter<StdFd>>,
    _stderr: MutexGuard<'static, IoWriter<StdFd>>,
}

/// Take the standard streams' locks for a `fork(2)` — see [`ForkLocks`].
/// A poisoned lock is taken anyway: whatever unwound left a buffer, not
/// a half-updated one, and the child has already had its flush.
pub(crate) fn prepare_fork() -> ForkLocks {
    ForkLocks {
        _stdin: STDIN_BUF.lock().unwrap_or_else(|e| e.into_inner()),
        _stdout: STDOUT_BUF.lock().unwrap_or_else(|e| e.into_inner()),
        _stderr: STDERR_BUF.lock().unwrap_or_else(|e| e.into_inner()),
    }
}

/// Push the standard streams' buffers out to the kernel. Called at
/// interpreter exit, where there is no longer anywhere to report a
/// failure to.
pub fn flush_std_streams() {
    let _ = stdout_buf().drain(&signal_pending);
    let _ = stderr_buf().drain(&signal_pending);
}

/// [`flush_std_streams`] for the end of the process: the streams are
/// closed with it, so their write converters are finished first.
pub(crate) fn finish_std_streams() {
    stdout_buf().write_buf().end_conversion();
    stderr_buf().write_buf().end_conversion();
    flush_std_streams();
}

/// At process exit, after the finalizers: push every open `File`'s
/// buffered writes to the kernel, as CRuby's finalization of the IO
/// objects still alive does (`rb_io_fptr_finalize`). A File nobody closed
/// (the last output of an in-place walk, which stays `$stdout`, #2174)
/// would otherwise lose them.
pub(crate) fn flush_open_files() {
    let mut files = vec![];
    crate::alloc::ALLOC.with(|alloc| {
        alloc.borrow_mut().for_each_live(|rv| {
            if rv.ty() == ObjTy::IO {
                files.push(Value::from_rvalue_ref(rv));
            }
        })
    });
    for mut v in files {
        match &mut v.as_io_inner_mut().kind {
            IoKind::File(file) => file.finalize_wbuf(),
            IoKind::Popen(popen) => {
                if let Some(popen) = Rc::get_mut(popen) {
                    popen.finalize_writer();
                }
            }
            _ => {}
        }
    }
}

/// Append to monoruby's stdout buffer, flushing per the stream's policy.
/// Used by `Kernel#puts` / `#print`, which write to the process's stdout
/// without going through a Ruby `IO` object — sharing the one buffer
/// keeps their output ordered against `$stdout.write`.
pub fn write_stdout(bytes: &[u8], store: &Store) -> Result<()> {
    let mut progress = 0;
    stdout_buf()
        .write(bytes, &mut progress, &signal_pending)
        .map_err(|e| {
            drain_err(e, true, |err| {
                MonorubyErr::errno_with_path(store, err, ON_WRITE, "<STDOUT>")
            })
        })
}

/// The function names CRuby's write-side failures carry in their
/// message (`"<description> @ <func> - <path>"`, see
/// [`IoInner::errno_for`]): a buffered write or a flush ahead of a seek /
/// read / `write_nonblock` raises through `rb_sys_fail_on_write`, the
/// flush of `IO#close` through `fptr_finalize_flush`.
pub(crate) const ON_WRITE: &str = "rb_sys_fail_on_write";
pub(crate) const ON_CLOSE: &str = "fptr_finalize_flush";

/// Map a stalled drain to the internal marker / error the IO builtins
/// expect. Bytes the kernel took are already out of the buffer, so the
/// builtin's retry resumes without duplicating output.
///
/// `signal_on_epipe` is the stream's [`IoInner::signal_on_epipe`]: an
/// `EPIPE` there is still an `Errno::EPIPE`, but one that ends the
/// process by `SIGPIPE` if nothing rescues it (CRuby's
/// `rb_sys_fail_on_write`). `errno` builds the `Errno::*` itself, which
/// names the stream's path (see [`IoInner::errno_for`]).
fn drain_err(
    e: DrainErr,
    signal_on_epipe: bool,
    errno: impl FnOnce(&std::io::Error) -> MonorubyErr,
) -> MonorubyErr {
    match e {
        DrainErr::Signal => MonorubyErr::signal_interrupt(),
        DrainErr::WouldBlock => MonorubyErr::would_block_interrupt(),
        // Surface the OS error as the matching Errno::* (e.g. Errno::EPIPE
        // on a closed pipe -- SIGPIPE does nothing by default, as in CRuby).
        DrainErr::Io(e) => {
            let err = errno(&e);
            if signal_on_epipe && e.raw_os_error() == Some(libc::EPIPE) {
                err.with_exit_signal(libc::SIGPIPE)
            } else {
                err
            }
        }
    }
}

/// File descriptors currently *owned* (autoclose = true) by a live
/// `FileDescriptor` — i.e. fds that will be `close(2)`d when their
/// `FileDescriptor` drops.
///
/// monoruby stores every fd inside a Rust `std::fs::File` (an `OwnedFd`),
/// and Rust's std **aborts the process** ("IO Safety violation: owned
/// file descriptor already closed") if the same fd is closed twice. So
/// `IO.new(existing_io.fileno)` — which by default (`autoclose: true`)
/// would wrap the *already-owned* fd in a second closing `OwnedFd` —
/// must not create a second owner. `io_init_from_fd` consults this set and, when
/// the fd is already owned, opens the new IO as a *borrow*
/// (`autoclose: false`, released via `into_raw_fd` without closing) so
/// only the original owner ever closes the fd.
///
/// Descriptors 0, 1 and 2 are never in the set, because no
/// `FileDescriptor` ever closes them ([`fd_is_kept_open`]).
///
/// One set per interpreter (`vm::OWNED_FDS`): its threads are OS threads
/// that open and wrap descriptors of the same process.
use crate::vm::OWNED_FDS;

/// Whether `fd` is one of the three standard descriptors, which an IO
/// made over them (`IO.new(1)`, `File.open(2, "w")`) leaves open when it
/// is closed or collected — `autoclose?` notwithstanding. CRuby's
/// `fptr_finalize_flush` does the same (`fd <= 2`: "need to keep FILE
/// objects of stdin, stdout and stderr"): the process's own `$stdin` /
/// `$stdout` / `$stderr` go on using them.
fn fd_is_kept_open(fd: i32) -> bool {
    (0..=2).contains(&fd)
}

/// Whether `fd` is already owned by a live autoclosing `FileDescriptor`.
pub fn fd_is_owned(fd: i32) -> bool {
    OWNED_FDS.with(|s| s.borrow().contains(&fd))
}

fn register_owned_fd(fd: i32) {
    if fd_is_kept_open(fd) {
        return;
    }
    OWNED_FDS.with(|s| {
        s.borrow_mut().insert(fd);
    });
}

fn unregister_owned_fd(fd: i32) {
    // `try_with`, because this also runs while the interpreter is being
    // torn down: `Allocator::drop` frees its remaining objects from the
    // `Vm`'s destructor, when the `Vm` is no longer reachable.
    // There is nothing to unregister once the set is gone — the caller
    // still closes the fd — so a failure here is the expected end state,
    // not an error.
    let _ = OWNED_FDS.try_with(|s| {
        s.borrow_mut().remove(&fd);
    });
}

/// Wait for a popen child and answer its raw `wait(2)` status. This
/// blocks for as long as the child runs, so a caller holding the GVL must
/// wrap it in `scheduler::without_gvl` (see
/// [`IoInner::close_detaching_child`]). It touches nothing the
/// interpreter owns, which is what makes that legal.
pub(crate) fn reap_child(pid: u32) -> i32 {
    let mut raw: i32 = 0;
    loop {
        // SAFETY: waitpid on our own child, into a local.
        let r = unsafe { libc::waitpid(pid as libc::pid_t, &mut raw, 0) };
        if r >= 0 {
            return raw;
        }
        if std::io::Error::last_os_error().raw_os_error() != Some(libc::EINTR) {
            return 0;
        }
    }
}

/// Whether an async signal handler has recorded a pending signal that the
/// VM has not yet drained at a poll point.
fn signal_pending() -> bool {
    let pending = crate::codegen::signal_table::PENDING_SIGNALS
        .load(std::sync::atomic::Ordering::Relaxed)
        != 0;
    // "Nothing pending", and the caller enters the kernel on it: a test
    // sends its signal here.
    #[cfg(test)]
    if !pending {
        crate::scheduler::native::before_block_hook(crate::scheduler::native::BlockSite::IoSyscall);
    }
    pending
}

/// Whether an io error out of the primitives below is one of the two
/// restartable interrupts: `Interrupted` (EINTR with a signal pending) or
/// `WouldBlock` (EAGAIN on an fd the IO builtins put in
/// non-blocking mode). Both are surfaced as internal marker errors that
/// the IO builtins intercept and restart; see [`interrupt_marker`].
fn is_interrupt_kind(kind: std::io::ErrorKind) -> bool {
    matches!(
        kind,
        std::io::ErrorKind::Interrupted | std::io::ErrorKind::WouldBlock
    )
}

/// The internal marker error corresponding to a restartable interrupt
/// kind: the signal-interrupt marker for `Interrupted`, the would-block
/// marker for `WouldBlock` (see `MonorubyErr::{signal,would_block}_interrupt`).
fn interrupt_marker(kind: std::io::ErrorKind) -> MonorubyErr {
    if kind == std::io::ErrorKind::WouldBlock {
        MonorubyErr::would_block_interrupt()
    } else {
        MonorubyErr::signal_interrupt()
    }
}

/// Map an io error out of the interruptible primitives below: the
/// restartable interrupts (see [`is_interrupt_kind`]) become their internal
/// marker so the IO builtins can park/poll and restart; anything else goes
/// through `f` (the call site's existing mapping).
fn map_read_err(e: std::io::Error, f: impl FnOnce(String) -> MonorubyErr) -> MonorubyErr {
    if is_interrupt_kind(e.kind()) {
        interrupt_marker(e.kind())
    } else {
        f(e.to_string())
    }
}

/// [`map_read_err`] for the standard input: an interrupted read is run
/// again, so what it had read (`partial`) goes back in front of the
/// stream.
fn stdin_read_err(e: std::io::Error, partial: &[u8]) -> MonorubyErr {
    if is_interrupt_kind(e.kind()) && !partial.is_empty() {
        stdin_buf().unread(partial);
    }
    map_read_err(e, MonorubyErr::runtimeerr)
}

/// RAII guard for the blocking-IO emulation of `blocking_io_region`: put
/// `fd` into non-blocking mode so that a read/write that would block
/// with the GVL held returns `EAGAIN` instead (surfaced upward as the
/// would-block marker), and restore the original file-status flags on
/// drop. The restore keeps the non-blocking mode from leaking to child
/// processes spawned later and to other processes sharing the open file
/// description (e.g. a terminal).
///
/// `set` returns `None` — and the operation simply keeps its plain
/// blocking behavior — when the flag was already set (a `read_nonblock`
/// user fd: nothing to restore, `EAGAIN` already surfaces) or `fcntl`
/// failed.
pub(crate) struct NonblockGuard {
    fd: i32,
    flags: i32,
}

impl NonblockGuard {
    pub(crate) fn set(fd: i32) -> Option<Self> {
        // SAFETY: fcntl is called on a caller-supplied fd that is open for
        // the duration of the guarded operation; F_GETFL/F_SETFL do not
        // touch memory.
        unsafe {
            let flags = libc::fcntl(fd, libc::F_GETFL);
            if flags < 0 || flags & libc::O_NONBLOCK != 0 {
                return None;
            }
            if libc::fcntl(fd, libc::F_SETFL, flags | libc::O_NONBLOCK) < 0 {
                return None;
            }
            Some(Self { fd, flags })
        }
    }
}

impl Drop for NonblockGuard {
    fn drop(&mut self) {
        // SAFETY: best-effort restore of the flags captured in `set` on the
        // same fd.
        unsafe {
            libc::fcntl(self.fd, libc::F_SETFL, self.flags);
        }
    }
}

/// One read through `reader`, like `Read::read` but signal-aware: a bare
/// `EINTR` (no pending signal — e.g. SIGCHLD with SA_RESTART unset on
/// another handler) is retried, while `EINTR` with a pending signal is
/// surfaced as `Interrupted` so the caller can reach a VM poll point.
/// Rust std's own helpers (`read_to_end`, `Bytes`, `read_until`) retry
/// `Interrupted` unconditionally, which is exactly what makes a blocked
/// read un-killable by SIGTERM — never use them on fds that can block.
fn read_step(reader: &mut impl Read, buf: &mut [u8]) -> std::io::Result<usize> {
    loop {
        match reader.read(buf) {
            Err(e) if e.kind() == std::io::ErrorKind::Interrupted && !signal_pending() => continue,
            r => return r,
        }
    }
}

/// The first piece of a read to the end of a stream, and the least a
/// later one asks for.
const READ_CHUNK: usize = 8192;

/// The first piece of a sized read.
const READ_FIRST_SIZED: usize = 64 * 1024;

/// [`read_step`] for a read appended to `out` ([`ReadOnto`]).
fn read_step_onto(
    reader: &mut impl ReadOnto,
    out: &mut Vec<u8>,
    want: usize,
) -> std::io::Result<usize> {
    loop {
        match reader.read_onto(out, want) {
            Err(e) if e.kind() == std::io::ErrorKind::Interrupted && !signal_pending() => continue,
            r => return r,
        }
    }
}

/// Signal-interruptible replacement for `bytes().take(len).collect()`:
/// append up to `len` bytes to `out`, stopping early at EOF. On
/// `Interrupted`, bytes read so far remain in `out` so the caller can
/// preserve them (pushback) before surfacing the interrupt.
///
/// The pieces it reads in (#3302). The first is small (`first` at most):
/// most streams end within it, and a `read(1 << 40)` of a short file must
/// not allocate what it asks for. When that piece comes back full, a
/// regular file is asked how much it has left, and the rest is one
/// `read(2)` into a result sized once, with one byte to spare for the read
/// that finds the end, as in CRuby (`remain_size`). Any other stream is
/// read in pieces as large as what it has given so far.
fn read_upto_by(
    reader: &mut impl ReadOnto,
    len: usize,
    first: usize,
    out: &mut Vec<u8>,
) -> std::io::Result<()> {
    // Whether the piece before came back as large as it was asked for,
    // and whether the stream has been asked for its size.
    let mut full = false;
    let mut sized = false;
    let mut began = false;
    while out.len() < len {
        // A signal delivered while we were in userspace (e.g. right after
        // the previous chunk) sets the pending bit without EINTR-ing
        // anything; entering a blocking read with the bit already set
        // would block unkillably. Check before every kernel entry.
        if signal_pending() {
            return Err(std::io::ErrorKind::Interrupted.into());
        }
        let left = len - out.len();
        if full && !sized {
            sized = true;
            if let Some(rest) = reader.rest_of_file()
                && rest > 0
            {
                out.reserve_exact(rest.saturating_add(1).min(left));
            }
        }
        let spare = out.capacity() - out.len();
        let want = if !began {
            first
        } else if spare > 0 {
            // What is reserved is read into before anything is added to
            // it: the one spare byte of a sized result finds the end
            // without the megabytes before it being moved.
            spare
        } else {
            out.len().max(READ_CHUNK)
        }
        .min(left);
        began = true;
        // Straight into `out`'s tail. A fixed `[0u8; 8192]` scratch array
        // here cost an 8 KiB `memset` *per call* — 60% of `IO#getc`, which
        // asks for a single byte. On an error `out` holds what was read
        // before it, so the caller can push that back before the
        // interrupt propagates.
        let n = match read_step_onto(reader, out, want) {
            Err(e) if e.kind() == std::io::ErrorKind::WouldBlock => {
                // The wait can read the rest (`builtins::io::unlocked`).
                buf::read_stopped_short_of(left);
                return Err(e);
            }
            res => res?,
        };
        if n == 0 {
            break;
        }
        full = n == want;
    }
    Ok(())
}

fn read_upto(reader: &mut impl ReadOnto, len: usize, out: &mut Vec<u8>) -> std::io::Result<()> {
    read_upto_by(reader, len, READ_FIRST_SIZED, out)
}

/// Signal-interruptible replacement for `read_to_end`. On `Interrupted`,
/// bytes read so far remain in `out`.
fn read_all(reader: &mut impl ReadOnto, out: &mut Vec<u8>) -> std::io::Result<()> {
    read_upto_by(reader, usize::MAX, READ_CHUNK, out)
}

/// Signal-interruptible replacement for `BufRead::read_until`: append to
/// `line` what `reader` holds through the byte `find` locates, or until
/// `line` is `limit` bytes long. `find` is given the line so far and the
/// bytes that come next, and answers the index of the last byte to take.
/// `true` when the stream ended before either; on `Interrupted`, bytes
/// read so far remain in `line`.
fn read_until_step(
    reader: &mut impl BufRead,
    limit: usize,
    find: &mut impl FnMut(&[u8], &[u8]) -> Option<usize>,
    line: &mut Vec<u8>,
) -> std::io::Result<bool> {
    while line.len() < limit {
        // See `read_upto` on why this is checked before every kernel entry.
        if signal_pending() {
            return Err(std::io::ErrorKind::Interrupted.into());
        }
        let (found, used) = {
            let avail = match reader.fill_buf() {
                Ok(a) => a,
                Err(e) if e.kind() == std::io::ErrorKind::Interrupted => {
                    if signal_pending() {
                        return Err(e);
                    }
                    continue;
                }
                Err(e) => return Err(e),
            };
            if avail.is_empty() {
                return Ok(true);
            }
            let avail = &avail[..avail.len().min(limit - line.len())];
            let found = find(line, avail);
            let used = found.map_or(avail.len(), |i| i + 1);
            line.extend_from_slice(&avail[..used]);
            (found.is_some(), used)
        };
        reader.consume(used);
        if found {
            break;
        }
    }
    Ok(false)
}

/// Whether `line` followed by `next` ends with `sep`.
fn joined_ends_with(line: &[u8], next: &[u8], sep: &[u8]) -> bool {
    match sep.len().checked_sub(next.len()) {
        None | Some(0) => next.ends_with(sep),
        Some(n) => line.ends_with(&sep[..n]) && next == &sep[n..],
    }
}

/// Whether `line` ends with the separator `sep` of a line read (empty for
/// paragraph mode).
fn ends_line(line: &[u8], sep: &[u8]) -> bool {
    line.ends_with(if sep.is_empty() { b"\n\n" } else { sep })
}

/// Where the first `sep` that ends in `next`, the bytes that come after
/// `line`, has its last byte. It counts only when it ends on a boundary of
/// the line's code units, `unit` bytes each.
fn find_sep(line: &[u8], next: &[u8], sep: &[u8], unit: usize) -> Option<usize> {
    let n = sep.len();
    if n == 1 && unit == 1 {
        return memchr::memchr(sep[0], next);
    }
    if n == 0 {
        return None;
    }
    let aligned = |end: usize| unit == 1 || (line.len() + end + 1) % unit == 0;
    // One that starts in `line`.
    let head = next.len().min(n - 1);
    if !line.is_empty()
        && let Some(end) =
            (0..head).find(|&end| aligned(end) && joined_ends_with(line, &next[..=end], sep))
    {
        return Some(end);
    }
    // One in `next`: scanned for by its last byte that is not NUL (text in
    // a wide encoding is full of NULs).
    let k = sep.iter().rposition(|&b| b != 0).unwrap_or(n - 1);
    memchr::memchr_iter(sep[k], next.get(k..)?)
        .find(|&start| aligned(start + n - 1) && next[start..].starts_with(sep))
        .map(|start| start + n - 1)
}

/// Pull up to `need` bytes from a buffered reader for `readpartial`.
/// When `no_block` is set (ungetc pushback already produced data),
/// only the bytes already sitting in the internal buffer are taken;
/// otherwise `fill_buf` may block once to fetch more.
fn read_partial_chunk<T: Read>(
    reader: &mut IoReader<T>,
    need: usize,
    no_block: bool,
    store: &Store,
    path: Option<(&[u8], crate::value::Encoding)>,
) -> Result<Vec<u8>> {
    // With nothing buffered, read at most `need` bytes from the fd into
    // the result itself, as CRuby's `io_getpartial` does: the rest stays
    // in the kernel, where `IO#wait_readable` and a later `ungetc` +
    // read see it as CRuby's do.
    let direct = !no_block && reader.buffer().is_empty();
    let mut out = if direct { vec![0u8; need] } else { vec![] };
    let avail: &[u8] = if no_block {
        reader.buffer()
    } else {
        loop {
            let res = if direct {
                reader.read_unbuffered(&mut out).map(|n| out.truncate(n))
            } else {
                reader.fill_buf().map(|_| ())
            };
            match res {
                Ok(_) => break,
                Err(e) if e.kind() == std::io::ErrorKind::Interrupted => {
                    if signal_pending() {
                        return Err(MonorubyErr::signal_interrupt());
                    }
                }
                Err(e) if e.kind() == std::io::ErrorKind::WouldBlock => {
                    return Err(MonorubyErr::would_block_interrupt());
                }
                // The read(2) failed: `Errno::*`, as CRuby's
                // `io_getpartial` raises it (a pty's master reads EIO once
                // the slave side has closed).
                Err(e) if e.raw_os_error().is_some() => {
                    return Err(match path {
                        Some(path) => {
                            MonorubyErr::errno_with_path(store, &e, "io_getpartial", path)
                        }
                        None => MonorubyErr::errno_plain(store, &e),
                    });
                }
                Err(e) => return Err(MonorubyErr::ioerr(e.to_string())),
            }
        }
        if direct {
            return Ok(out);
        }
        reader.buffer()
    };
    let n = avail.len().min(need);
    let chunk = avail[..n].to_vec();
    reader.consume(n);
    Ok(chunk)
}

/// How many more bytes are needed to complete a UTF-8 character that
/// `buf` may end in the middle of. 0 when the tail is a complete
/// character (or invalid, in which case there is nothing to complete).
fn utf8_missing_bytes(buf: &[u8]) -> usize {
    let len = buf.len();
    // A UTF-8 lead byte is at most 3 bytes from the end of a truncated
    // sequence (4-byte character missing its last byte).
    let start = len.saturating_sub(3);
    for i in (start..len).rev() {
        let b = buf[i];
        if b & 0b1100_0000 == 0b1000_0000 {
            continue; // continuation byte — keep looking for the lead
        }
        let need: usize = match b {
            0x00..=0x7f => 1,
            0xc0..=0xdf => 2,
            0xe0..=0xef => 3,
            0xf0..=0xf7 => 4,
            _ => 1, // invalid lead — treat as complete
        };
        return need.saturating_sub(len - i);
    }
    0
}

#[derive(Debug)]
pub struct FileDescriptor {
    reader: ManuallyDrop<IoReader<std::fs::File>>,
    name: String,
    /// The path as originally passed to `File.open`/`File.new`: raw
    /// bytes plus the argument's encoding tag, so `IO#path`/`#to_path`
    /// can reproduce it exactly (`name` is its lossy display form).
    path_raw: Option<(Vec<u8>, crate::value::Encoding)>,
    /// Whether `name` is a real filesystem path (surfaced via `IO#path`).
    /// `false` for placeholder names like `fd 3`/`pipe` created from a raw
    /// fd without an explicit `path:` option — CRuby's `IO#path` is `nil`
    /// in that case.
    has_path: bool,
    /// Access mode the descriptor was opened with. Read operations on a
    /// non-`readable` descriptor and write operations on a non-`writable`
    /// one raise `IOError`, matching CRuby.
    readable: bool,
    writable: bool,
    /// CRuby's `IO#autoclose=` semantics. When `true` (the default), the
    /// underlying fd is closed when this `FileDescriptor` is dropped. When
    /// `false`, ownership is released via `into_raw_fd` so the fd is *not*
    /// closed — required for the `File.new(other_io.fileno, ...)` pattern
    /// (see `logger/log_device.rb#fixup_mode`) where the original IO is
    /// expected to relinquish ownership of the fd to the new wrapper.
    autoclose: Cell<bool>,
    /// Bytes pushed back via `IO#ungetc` / `IO#ungetbyte`, served before
    /// the underlying reader on the next read. Stored in read order (front
    /// = next byte out); each unget splices its bytes at the front.
    pushback: RefCell<Vec<u8>>,
    /// CRuby's `cbuf`: characters `ungetc` pushed back onto a stream
    /// whose reads go through the read converter (the universal newline
    /// decorator, or a conversion to an internal encoding). They are
    /// already converted (in the internal encoding, when there is one),
    /// so they come out of the next character read as they were given,
    /// ahead of `pushback`. What a stateful source converts to waits
    /// here too ([`ReadChars`]).
    cbuf: RefCell<ReadChars>,
    /// monoruby's own write buffer over the *same* descriptor the reader
    /// owns (a `"r+"` file is read and written through one fd). Held
    /// behind a `RefCell` because writes reach here through `&self` —
    /// `&std::fs::File` is itself a `Write`, so no unique borrow of the
    /// descriptor is needed. The write side of a duplex `popen` stream
    /// has the stream's own ([`IoInner::write_side`]).
    wbuf: Rc<RefCell<WriteBuf>>,
    /// Whether this is the write side of a duplex `popen` stream, whose
    /// descriptor and buffer are the stream's: it never closes the one
    /// nor has to write out the other.
    write_side: bool,
}

impl FileDescriptor {
    /// CRuby's `fptr->pathv` as bytes: the path the stream was opened
    /// from, with its encoding; `None` for one made from a bare fd.
    fn path_bytes(&self) -> Option<(&[u8], crate::value::Encoding)> {
        if !self.has_path {
            return None;
        }
        Some(match &self.path_raw {
            Some((bytes, enc)) => (bytes, *enc),
            None => (self.name.as_bytes(), crate::value::Encoding::UTF8),
        })
    }

    /// A read of the fd that failed with *err*, as CRuby's `io_fread`
    /// reports it (`rb_sys_fail_path(fptr->pathv)`).
    fn fread_error(&self, err: &std::io::Error) -> MonorubyErr {
        MonorubyErr::os_error_pending(err, "io_fread", self.path_bytes())
    }

    /// A refill of the read buffer that failed with *err*, as CRuby's
    /// `io_fillbuf` reports it: the fd, then the path.
    fn fillbuf_error(&self, err: &std::io::Error) -> MonorubyErr {
        let mut path = format!("fd:{} ", self.reader.get_ref().as_raw_fd()).into_bytes();
        let (bytes, enc) = self
            .path_bytes()
            .unwrap_or((b"", crate::value::Encoding::UTF8));
        path.extend_from_slice(bytes);
        MonorubyErr::os_error_pending(err, "io_fillbuf", Some((&path, enc)))
    }

    /// Push this descriptor's write buffer out to the fd. Writes go
    /// through `&std::fs::File`, so no unique borrow of the reader is
    /// needed and a buffered write can be flushed from a `&self` path.
    fn drain_wbuf(&self) -> std::result::Result<(), DrainErr> {
        let mut wbuf = self.wbuf.borrow_mut();
        if wbuf.buffered_len() == 0 {
            return Ok(());
        }
        let mut sink: &std::fs::File = self.reader.get_ref();
        wbuf.drain(&mut sink, &signal_pending)
    }

    /// The end of a stream nobody closed (CRuby's `rb_io_fptr_finalize`):
    /// what is still buffered goes to the fd, a pending signal or not,
    /// and there is nobody to report a failure to.
    fn finalize_wbuf(&self) {
        if !self.writable || self.write_side {
            return;
        }
        let mut wbuf = self.wbuf.borrow_mut();
        wbuf.end_conversion();
        if wbuf.buffered_len() != 0 {
            let mut sink: &std::fs::File = self.reader.get_ref();
            let _ = wbuf.drain(&mut sink, &|| false);
        }
    }
}

impl Drop for FileDescriptor {
    fn drop(&mut self) {
        self.finalize_wbuf();
        let fd = self.reader.get_ref().as_raw_fd();
        // SAFETY: `reader` is wrapped in `ManuallyDrop` and is only taken
        // here, exactly once, in `Drop`. After this, `self.reader` must not
        // be accessed.
        let reader = unsafe { ManuallyDrop::take(&mut self.reader) };
        if self.autoclose.get() && !self.write_side && !fd_is_kept_open(fd) {
            // Normal case: dropping the `IoReader<File>` closes the fd via
            // `OwnedFd::drop`. This descriptor was the owner; release the
            // fd from the owned-fd set (before the number can be reused),
            // and wake any thread blocked waiting on it.
            unregister_owned_fd(fd);
            crate::scheduler::fd_closing(fd);
            drop(reader);
        } else {
            // Borrowed-fd case: release ownership without closing. Some
            // other Ruby IO is responsible for the fd's lifetime — or the
            // fd is a standard one, which stays open for the process.
            let _fd = reader.into_inner().into_raw_fd();
        }
    }
}

/// The reading side's `cbuf` and `readconv`.
#[derive(Debug)]
struct ReadChars {
    /// Characters that are converted already.
    text: Vec<u8>,
    /// The converter of a stream whose external encoding has a state to
    /// remember from one read to the next (a designation of ISO-2022-JP,
    /// the byte order of UTF-16, a cluster of UTF8-MAC): what it writes
    /// goes to `text`. `None` until the first read of characters, and
    /// for every other encoding, whose reads convert what they took on
    /// their own.
    conv: Option<Box<ConverterInner>>,
}

impl ReadChars {
    const fn new() -> Self {
        Self {
            text: Vec::new(),
            conv: None,
        }
    }
}

#[derive(Debug)]
pub struct PopenDescriptor {
    /// The child's pid. `None` only between
    /// [`IoInner::close_detaching_child`] taking it out and the stream
    /// becoming `Closed` on the next line, so no reader ever observes it
    /// empty.
    child: Option<u32>,
    pub(crate) reader: Option<IoReader<std::process::ChildStdout>>,
    pub(crate) writer: Option<PopenWriter>,
    /// `IO#sync` of a stream without a write side, which has no buffer
    /// to ask.
    sync: Cell<bool>,
    /// `IO#autoclose?`: whether the descriptor `IO#fileno` names is
    /// closed with the stream.
    autoclose: Cell<bool>,
    /// See `FileDescriptor::pushback`.
    pushback: RefCell<Vec<u8>>,
    /// See `FileDescriptor::cbuf`.
    cbuf: RefCell<ReadChars>,
}

/// The pipe to a child's stdin and what is buffered for it, a buffer
/// that the stream shares with its write side ([`IoInner::write_side`]).
#[derive(Debug)]
pub(crate) struct PopenWriter {
    pipe: std::process::ChildStdin,
    wbuf: Rc<RefCell<WriteBuf>>,
}

impl PopenWriter {
    fn new(fd: std::os::fd::OwnedFd, sync: bool) -> Self {
        Self {
            pipe: std::process::ChildStdin::from(fd),
            // Never a TTY.
            wbuf: Rc::new(RefCell::new(WriteBuf::new(sync, false))),
        }
    }

    fn as_raw_fd(&self) -> i32 {
        self.pipe.as_raw_fd()
    }

    fn drain(
        &mut self,
        signal_pending: &dyn Fn() -> bool,
    ) -> std::result::Result<(), DrainErr> {
        self.wbuf
            .borrow_mut()
            .drain(&mut self.pipe, signal_pending)
    }
}

impl PopenDescriptor {
    /// A stream that owns the descriptors of both its sides.
    fn new(
        child: Option<u32>,
        reader: Option<IoReader<std::process::ChildStdout>>,
        writer: Option<PopenWriter>,
        sync: bool,
    ) -> Self {
        let popen = Self {
            child,
            reader,
            writer,
            sync: Cell::new(sync),
            autoclose: Cell::new(true),
            pushback: RefCell::new(Vec::new()),
            cbuf: RefCell::new(ReadChars::new()),
        };
        popen.side_fds().for_each(register_owned_fd);
        popen
    }

    /// The descriptors of the sides that are open.
    fn side_fds(&self) -> impl Iterator<Item = i32> {
        let reader = self.reader.as_ref().map(|r| r.get_ref().as_raw_fd());
        let writer = self.writer.as_ref().map(|w| w.as_raw_fd());
        reader.into_iter().chain(writer)
    }

    /// Take the read side out, for it to be closed.
    fn take_reader(&mut self) -> Option<IoReader<std::process::ChildStdout>> {
        let reader = self.reader.take()?;
        let fd = reader.get_ref().as_raw_fd();
        unregister_owned_fd(fd);
        crate::scheduler::fd_closing(fd);
        Some(reader)
    }

    /// Take the write side out, for it to be closed.
    fn take_writer(&mut self) -> Option<PopenWriter> {
        let writer = self.writer.take()?;
        let fd = writer.as_raw_fd();
        unregister_owned_fd(fd);
        crate::scheduler::fd_closing(fd);
        Some(writer)
    }

    /// See `FileDescriptor::finalize_wbuf`.
    fn finalize_writer(&mut self) {
        if let Some(writer) = &mut self.writer {
            writer.wbuf.borrow_mut().end_conversion();
            let _ = writer.drain(&|| false);
        }
    }

    /// The descriptor `IO#fileno` answers: the read end, or the write end
    /// of a stream that has only that one, as CRuby's (which keeps it in
    /// `fptr->fd`).
    fn fd(&self) -> Option<i32> {
        match (&self.reader, &self.writer) {
            (Some(reader), _) => Some(reader.get_ref().as_raw_fd()),
            (None, Some(writer)) => Some(writer.as_raw_fd()),
            (None, None) => None,
        }
    }
}

impl Drop for PopenDescriptor {
    fn drop(&mut self) {
        self.finalize_writer();
        let (reader, writer) = (self.take_reader(), self.take_writer());
        if !self.autoclose.get() {
            // Let go of the descriptor [`Self::fd`] names without closing
            // it.
            if let Some(reader) = reader {
                let _fd = reader.into_inner().into_raw_fd();
            } else if let Some(writer) = writer {
                let _fd = writer.pipe.into_raw_fd();
            }
        }
    }
}

/// What an [`IoInner`] is a stream *over*.
#[derive(Debug)]
pub enum IoKind {
    Stdin,
    Stdout,
    Stderr,
    File(Rc<FileDescriptor>),
    Popen(Rc<PopenDescriptor>),
    /// Closed stream. Retains the filesystem path of a path-backed File
    /// (CRuby keeps `File#path` readable after close; tempfile.rb relies
    /// on `File.unlink(file.path)` from its cleanup/finalizer paths).
    Closed(Option<Box<String>>),
    /// Allocated but never initialized (`IO.allocate`, or a subclass
    /// whose `initialize` does not call `super`): CRuby's `RFile` with no
    /// `rb_io_t`. Not a closed stream — nearly every method raises
    /// `IOError: uninitialized stream` (`rb_io_check_initialized`), the
    /// ones that are no-ops on a closed stream included.
    Uninit,
}

/// Which of `IO#external_encoding`'s four states a stream is in.
///
/// `Unset` and `Nil` are distinct: a stream that was never given one
/// resolves `Encoding.default_external` when read, while one explicitly
/// set to nil reports nil. (The old hidden-ivar encoding said `Unset` by
/// having no ivar at all and `Nil` by storing `nil` in it.)
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ExtEnc {
    Unset,
    Nil,
    /// Follow `Encoding.default_external` live, so later changes to it
    /// are picked up (`set_encoding(nil)`).
    Dynamic,
    /// The object in [`IoInner::ext_enc`].
    Fixed,
}

/// A bit of [`IoInner::capi_fmode`] that is monoruby's own, no FMODE bit:
/// the stream has an `IO#timeout`. (A cell of the heap has no room for
/// another field in `IoInner`.)
const HAS_TIMEOUT: i32 = 1 << 30;

/// CRuby's `FMODE_PREP`: `fptr` is one of the three streams the process
/// was started with. Kept in [`IoInner::capi_fmode`] with the other
/// `fptr->mode` bits this struct does not model itself.
const FMODE_PREP: i32 = 0x10000;

/// A Ruby `IO` object's state.
///
/// The per-object fields below used to live in hidden instance variables
/// (`/lineno`, `/enc_ext`, `/enc_int`, `/binmode`, and the
/// `__io_dynamic_default_external__` marker). Reading one cost a hash of
/// the name's `IdentId` plus an `IndexMap` probe for its slot, and the
/// encoding ones then parsed the encoding *name* out of the Encoding
/// object — `IO#gets` paid that six times and `IO#getc` eight, per call.
///
/// They are plain fields now. `IoInner` stays within `ObjKind`'s 48-byte
/// payload; the encodings are stored resolved (`Encoding` is 2 bytes) and
/// the Encoding *object* is reconstructed on demand, which is exact
/// because those objects are singletons.
#[derive(Debug, Clone)]
pub struct IoInner {
    kind: IoKind,
    /// `IO#lineno`. Per object: `#dup` copies it and the copy then
    /// advances independently.
    lineno: i64,
    /// `IO#external_encoding`'s Encoding *object*, or `None` when unset.
    ///
    /// The object, not the resolved `Encoding`: that enum is lossy
    /// (IBM866 folds to ASCII-8BIT) and `#external_encoding` has to hand
    /// back the one the stream was opened with.
    ext: Option<Value>,
    /// `IO#internal_encoding`'s object; `None` when unset.
    int: Option<Value>,
    ext_state: ExtEnc,
    /// `IO#binmode?`.
    binmode: bool,
    /// CRuby's `FMODE_SIGNAL_ON_EPIPE`: an `EPIPE` on a write is raised
    /// as an `Errno::EPIPE` that ends the process by `SIGPIPE` when
    /// uncaught, so `ruby -e 'loop { puts 1 }' | head -1` dies quietly
    /// (https://bugs.ruby-lang.org/issues/14413). Only `STDOUT` starts
    /// with it; `#dup` keeps it and `#reopen` takes the other stream's.
    signal_on_epipe: bool,
    /// The newline decorator the stream was opened with.
    newline: NewlineMode,
    /// The FMODE bits a C extension keeps in `fptr->mode` that this
    /// struct does not model itself (`FMODE_DUPLEX`, the socket
    /// extension's `FMODE_NOREVLOOKUP` / `FMODE_UNIX` …); ext.rs's
    /// `io_state` / `io_update`. [`HAS_TIMEOUT`] is not one of them.
    capi_fmode: i32,
}

/// The stream's newline decorator. `Crlf` / `Cr` are the `newline:`
/// option's write side: what a `"\n"` in the data is written as.
/// `Universal` is the read side ([`IoInner::universal_newline`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum NewlineMode {
    /// No decorator: bytes go out unchanged.
    #[default]
    None,
    /// `newline: :lf`: bytes go out unchanged, but the stream has a write
    /// decorator, which a String in UTF-16 cannot go through.
    Lf,
    Crlf,
    Cr,
    /// CRuby's universal newline decorator on reads (`FMODE_TEXTMODE`
    /// with `ECONV_UNIVERSAL_NEWLINE_DECORATOR`: a `"rt"` mode,
    /// `textmode: true`, `newline: :universal`, `universal_newline:
    /// true`): the character-oriented reads see `"\r\n"` and a lone
    /// `"\r"` as `"\n"`, byte reads stay raw, and writes are unchanged.
    Universal,
}

impl NewlineMode {
    /// Apply the decorator to a to-be-written buffer. Returns the
    /// original slice untouched when there is nothing to do.
    pub fn apply<'a>(self, data: &'a [u8]) -> std::borrow::Cow<'a, [u8]> {
        use std::borrow::Cow;
        let replacement: &[u8] = match self {
            Self::None | Self::Lf | Self::Universal => return Cow::Borrowed(data),
            Self::Crlf => b"\r\n",
            Self::Cr => b"\r",
        };
        if !data.contains(&b'\n') {
            return Cow::Borrowed(data);
        }
        let mut out = Vec::with_capacity(data.len() + 8);
        for &b in data {
            if b == b'\n' {
                out.extend_from_slice(replacement);
            } else {
                out.push(b);
            }
        }
        Cow::Owned(out)
    }
}

/// The universal newline decorator over bytes read to the end of the
/// stream: `"\r\n"` and a lone `"\r"` become `"\n"`.
pub fn universal_newline_bytes(bytes: Vec<u8>) -> Vec<u8> {
    if !bytes.contains(&b'\r') {
        return bytes;
    }
    let mut out = Vec::with_capacity(bytes.len());
    let mut it = bytes.iter().peekable();
    while let Some(&b) = it.next() {
        if b == b'\r' {
            if it.peek() == Some(&&b'\n') {
                it.next();
            }
            out.push(b'\n');
        } else {
            out.push(b);
        }
    }
    out
}

/// Outcome of a non-blocking `IO#read_nonblock`.
pub enum NonblockRead {
    Data(Vec<u8>),
    WouldBlock,
    Eof,
    /// Nothing is buffered, and the caller does the read.
    Unbuffered,
}

/// Outcome of a non-blocking `IO#write_nonblock`.
pub enum NonblockWrite {
    Written(usize),
    WouldBlock,
}

impl std::clone::Clone for IoKind {
    fn clone(&self) -> Self {
        match self {
            Self::Stdin => Self::Stdin,
            Self::Stdout => Self::Stdout,
            Self::Stderr => Self::Stderr,
            Self::File(file) => Self::File(file.clone()),
            Self::Popen(popen) => Self::Popen(popen.clone()),
            Self::Closed(p) => Self::Closed(p.clone()),
            Self::Uninit => Self::Uninit,
        }
    }
}

impl IoKind {
    ///
    /// What `IO#inspect` prints after the class name: the path when the
    /// stream has one, `fd N` with its descriptor otherwise. CRuby's
    /// `rb_io_inspect` writes `#<CLASS:DESCRIPTOR>` with the *receiver's*
    /// class, so this half carries no class of its own.
    ///
    pub fn descriptor(&self) -> std::borrow::Cow<'_, str> {
        use std::borrow::Cow;
        match self {
            Self::Stdin => Cow::Borrowed("<STDIN>"),
            Self::Stdout => Cow::Borrowed("<STDOUT>"),
            Self::Stderr => Cow::Borrowed("<STDERR>"),
            Self::File(file) if file.has_path => Cow::Borrowed(file.name.as_str()),
            Self::File(file) => {
                Cow::Owned(format!("fd {}", file.reader.get_ref().as_raw_fd()))
            }
            Self::Popen(popen) => match popen.fd() {
                Some(fd) => Cow::Owned(format!("fd {fd}")),
                None => Cow::Borrowed("(closed)"),
            },
            // A closed stream keeps the path it was opened with, which
            // CRuby still prints ahead of the `(closed)` marker.
            Self::Closed(Some(path)) => Cow::Owned(format!("{path} (closed)")),
            Self::Closed(None) => Cow::Borrowed("(closed)"),
            Self::Uninit => Cow::Borrowed("(uninitialized)"),
        }
    }
}

impl std::fmt::Display for IoKind {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        match self {
            Self::File(file) => write!(f, "#<File:{}>", file.name),
            other => write!(f, "#<IO:{}>", other.descriptor()),
        }
    }
}

impl IoInner {
    fn with_kind(kind: IoKind) -> Self {
        Self {
            kind,
            lineno: 0,
            ext: None,
            int: None,
            ext_state: ExtEnc::Unset,
            binmode: false,
            signal_on_epipe: false,
            newline: NewlineMode::None,
            capi_fmode: 0,
        }
    }

    /// Whether the stream has an `IO#timeout`, whose value is in a hidden
    /// instance variable. `#dup` copies it; a reopened stream keeps its own.
    #[inline]
    pub(crate) fn has_timeout(&self) -> bool {
        self.capi_fmode & HAS_TIMEOUT != 0
    }

    pub(crate) fn set_has_timeout(&mut self, has_timeout: bool) {
        if has_timeout {
            self.capi_fmode |= HAS_TIMEOUT;
        } else {
            self.capi_fmode &= !HAS_TIMEOUT;
        }
    }

    /// Whether this is one of the three streams the process was started
    /// with, whose C `FILE *` has to be kept: CRuby's `FMODE_PREP`, which
    /// makes `IO#reopen(path, mode)` refuse to drop an access mode the
    /// stream has (`<STDIN> can't change access mode from "r" to "w"`).
    /// It lives where every other `fptr->mode` bit this struct does not
    /// model itself does, so a C extension reading `fptr->mode` sees it.
    pub(crate) fn is_prep(&self) -> bool {
        self.capi_fmode & FMODE_PREP != 0
    }

    /// `fptr->mode = fmode` in `rb_io_reopen`: the FMODE bits this struct
    /// models, replaced wholesale by what the new mode and options say —
    /// `FMODE_BINMODE`, the newline decorator's `FMODE_TEXTMODE`, and the
    /// two bits no option can ask for, `FMODE_SIGNAL_ON_EPIPE` and
    /// `FMODE_PREP` (the path form drops it, the IO form keeps the
    /// receiver's own: `orig->mode | (fptr->mode & FMODE_PREP)`).
    pub fn reset_mode_bits(&mut self, binmode: bool, newline: NewlineMode, prep: bool) {
        self.binmode = binmode;
        self.newline = newline;
        self.signal_on_epipe = false;
        self.capi_fmode = if prep {
            self.capi_fmode | FMODE_PREP
        } else {
            self.capi_fmode & !FMODE_PREP
        };
        self.clear_char_pending();
    }

    pub(crate) fn signal_on_epipe(&self) -> bool {
        self.signal_on_epipe
    }

    pub(crate) fn set_signal_on_epipe(&mut self, on: bool) {
        self.signal_on_epipe = on;
    }

    pub(crate) fn capi_fmode(&self) -> i32 {
        self.capi_fmode & !HAS_TIMEOUT
    }

    pub(crate) fn set_capi_fmode(&mut self, mode: i32) {
        self.capi_fmode = mode & !HAS_TIMEOUT | self.capi_fmode & HAS_TIMEOUT;
    }

    pub fn kind(&self) -> &IoKind {
        &self.kind
    }

    /// `IO#lineno`.
    pub fn lineno(&self) -> i64 {
        self.lineno
    }

    pub fn set_lineno(&mut self, n: i64) {
        self.lineno = n;
    }

    /// Advance `IO#lineno` by one and return the new value.
    pub fn bump_lineno(&mut self) -> i64 {
        self.lineno += 1;
        self.lineno
    }

    /// `IO#binmode?`.
    pub fn binmode(&self) -> bool {
        self.binmode
    }

    pub fn set_binmode(&mut self) {
        self.binmode = true;
        // Binary mode is the end of text mode, and with it of the newline
        // conversion on both sides (`rb_io_ascii8bit_binmode` clears
        // `FMODE_TEXTMODE` and `encs.ecflags`).
        self.newline = NewlineMode::None;
        self.clear_char_pending();
    }

    /// Whether character reads convert `"\r\n"` / `"\r"` to `"\n"`.
    #[inline]
    pub fn universal_newline(&self) -> bool {
        self.newline == NewlineMode::Universal
    }

    /// Turn the read side's universal newline decorator on or off; a
    /// write decorator, when the stream has one, is left alone.
    pub fn set_universal_newline(&mut self, on: bool) {
        match (on, self.newline) {
            (true, NewlineMode::None) => self.newline = NewlineMode::Universal,
            (false, NewlineMode::Universal) => {
                self.clear_char_pending();
                self.newline = NewlineMode::None;
            }
            _ => {}
        }
    }

    /// The `newline:` write decorator (`IO.new` / `File.open`).
    pub fn newline(&self) -> NewlineMode {
        self.newline
    }

    pub fn set_newline(&mut self, mode: NewlineMode) {
        self.newline = mode;
        if !self.may_have_char_pending() {
            self.clear_char_pending();
        }
    }

    /// `IO#external_encoding`'s state, and its object when `Fixed`.
    pub fn ext_state(&self) -> ExtEnc {
        self.ext_state
    }

    pub fn ext_enc(&self) -> Option<Value> {
        self.ext
    }

    pub fn set_ext_enc(&mut self, state: ExtEnc, obj: Option<Value>) {
        self.ext_state = state;
        self.ext = obj;
    }

    /// `IO#internal_encoding`'s object; `None` when unset.
    pub fn int_enc(&self) -> Option<Value> {
        self.int
    }

    pub fn set_int_enc(&mut self, int: Option<Value>) {
        self.int = int;
        if !self.may_have_char_pending() {
            self.clear_char_pending();
        }
    }

    /// The encoding objects are GC roots reachable only from here.
    pub fn mark(&self, alloc: &mut alloc::Allocator<RValue>) {
        if let Some(v) = self.ext {
            v.mark(alloc);
        }
        if let Some(v) = self.int {
            v.mark(alloc);
        }
    }


    /// Push whatever monoruby has buffered out to the kernel.
    ///
    /// Only monoruby's own buffers are involved — there is no `fsync`
    /// here, matching CRuby's `IO#flush` (`IO#fsync` is separate).
    pub fn flush(&mut self, store: &Store) -> Result<()> {
        self.flush_in(store, ON_WRITE)
    }

    /// The flush of a close: [`Self::flush`] but for a failure's message.
    pub(crate) fn flush_on_close(&mut self, store: &Store) -> Result<()> {
        self.flush_in(store, ON_CLOSE)
    }

    /// [`Self::flush`], naming `func` in a failure's message
    /// ([`ON_WRITE`] or [`ON_CLOSE`]).
    fn flush_in(&mut self, store: &Store, func: &str) -> Result<()> {
        let res = match &mut self.kind {
            IoKind::Stdin => return Ok(()),
            IoKind::Stdout => stdout_buf().drain(&signal_pending),
            IoKind::Stderr => stderr_buf().drain(&signal_pending),
            IoKind::File(file) => file.drain_wbuf(),
            IoKind::Popen(popen) => {
                let popen = Rc::get_mut(popen).unwrap();
                match popen.writer {
                    Some(ref mut writer) => writer.drain(&signal_pending),
                    None => return Ok(()),
                }
            }
            IoKind::Closed(..) | IoKind::Uninit => return Err(self.closed_error()),
        };
        res.map_err(|e| {
            drain_err(e, self.signal_on_epipe, |err| {
                self.errno_for(store, err, func)
            })
        })
    }

    /// The `Errno::*` for a failed call on this stream, as CRuby's
    /// `rb_syserr_new_path_in(func, e, fptr->pathv)` builds it: a stream
    /// with a path (a `File`, `<STDOUT>`, an fd opened with `path:`)
    /// reads `"<description> @ <func> - <path>"`, one without (a pipe, a
    /// socket, `popen`) the bare description.
    pub(crate) fn errno_for(&self, store: &Store, err: &std::io::Error, func: &str) -> MonorubyErr {
        if let Some((bytes, enc)) = self.path_raw() {
            return MonorubyErr::errno_with_path(store, err, func, (bytes.as_slice(), *enc));
        }
        match self.path() {
            Some(path) => MonorubyErr::errno_with_path(store, err, func, path),
            None => MonorubyErr::errno_plain(store, err),
        }
    }

    /// Runs `f` on the stream's write buffer; `None` for a stream that
    /// has none.
    fn with_write_buf<R>(&mut self, f: impl FnOnce(&mut WriteBuf) -> R) -> Option<R> {
        match &mut self.kind {
            IoKind::Stdout => Some(f(stdout_buf().write_buf())),
            IoKind::Stderr => Some(f(stderr_buf().write_buf())),
            IoKind::File(file) => Some(f(&mut file.wbuf.borrow_mut())),
            IoKind::Popen(popen) => {
                let writer = popen.writer.as_ref()?;
                Some(f(&mut writer.wbuf.borrow_mut()))
            }
            IoKind::Stdin | IoKind::Closed(..) | IoKind::Uninit => None,
        }
    }

    /// The state of the stream's write converter.
    pub(crate) fn write_conversion(&mut self) -> WriteConv {
        self.with_write_buf(|w| w.conversion()).unwrap_or_default()
    }

    pub(crate) fn set_write_conversion(&mut self, conv: WriteConv) {
        self.with_write_buf(|w| w.set_conversion(conv));
    }

    /// Finish the write converter: what it owes (the return to ASCII of
    /// an ISO-2022-JP text, the closing quote of `xml: :attr`) goes
    /// behind the text written so far. For a stream that is closed, and
    /// for one that is given other encodings: there CRuby drops the
    /// converter (`clear_writeconv`), which leaves the text it was
    /// writing without its end.
    pub(crate) fn end_write_conversion(&mut self) {
        self.with_write_buf(|w| w.end_conversion());
    }

    /// `IO#sync`.
    pub fn sync(&self) -> bool {
        match &self.kind {
            IoKind::Stdout => stdout_buf().sync(),
            IoKind::Stderr => stderr_buf().sync(),
            IoKind::File(file) => file.wbuf.borrow().sync(),
            IoKind::Popen(p) => match &p.writer {
                Some(w) => w.wbuf.borrow().sync(),
                None => p.sync.get(),
            },
            // A read-only stream has no write buffer to bypass; CRuby
            // reports false.
            IoKind::Stdin | IoKind::Closed(..) | IoKind::Uninit => false,
        }
    }

    /// `IO#sync=`. Turning it on does not itself flush — CRuby only
    /// changes the policy for subsequent writes.
    pub fn set_sync(&mut self, sync: bool) {
        match &mut self.kind {
            IoKind::Stdout => stdout_buf().set_sync(sync),
            IoKind::Stderr => stderr_buf().set_sync(sync),
            IoKind::File(file) => file.wbuf.borrow_mut().set_sync(sync),
            IoKind::Popen(p) => match &p.writer {
                Some(w) => w.wbuf.borrow_mut().set_sync(sync),
                None => p.sync.set(sync),
            },
            IoKind::Stdin | IoKind::Closed(..) | IoKind::Uninit => {}
        }
    }

    pub fn is_closed(&self) -> bool {
        matches!(self.kind, IoKind::Closed(..) | IoKind::Uninit)
    }

    /// Whether the stream may be read from.
    pub fn is_readable(&self) -> bool {
        match &self.kind {
            IoKind::Stdin => true,
            IoKind::Stdout | IoKind::Stderr | IoKind::Closed(..) | IoKind::Uninit => false,
            IoKind::File(f) => f.readable,
            IoKind::Popen(p) => p.reader.is_some(),
        }
    }

    /// Whether this is a `popen` with both ends open to the child
    /// (`"r+"`): CRuby keeps its write half as an IO of its own.
    pub fn is_duplex_pipe(&self) -> bool {
        matches!(&self.kind, IoKind::Popen(p) if p.reader.is_some() && p.writer.is_some())
    }

    /// Whether the stream may be written to.
    pub fn is_writable(&self) -> bool {
        match &self.kind {
            IoKind::Stdout | IoKind::Stderr => true,
            IoKind::Stdin | IoKind::Closed(..) | IoKind::Uninit => false,
            IoKind::File(f) => f.writable,
            IoKind::Popen(p) => p.writer.is_some(),
        }
    }

    /// `IOError` unless the stream is open for reading.
    pub fn ensure_readable(&self) -> Result<()> {
        if self.is_closed() {
            return Err(self.closed_error());
        }
        if !self.is_readable() {
            return Err(MonorubyErr::ioerr("not opened for reading"));
        }
        Ok(())
    }

    /// `IOError` unless the stream is open for writing.
    pub fn ensure_writable(&self) -> Result<()> {
        if self.is_closed() {
            return Err(self.closed_error());
        }
        if !self.is_writable() {
            return Err(MonorubyErr::ioerr("not opened for writing"));
        }
        Ok(())
    }

    /// Close the IO. Returns `(raw_wait_status, pid)` for Popen, `None`
    /// otherwise. `raw_wait_status` is the POSIX `wait(2)` status word, so
    /// callers (and `Process::Status`) can distinguish exit code, signal
    /// termination, and core-dump state.
    pub fn close(&mut self, store: &Store) -> Result<Option<(i32, u32)>> {
        Ok(self
            .close_detaching_child(store)?
            .map(|pid| (reap_child(pid), pid)))
    }

    /// `close`, but handing the popen child back rather than waiting for
    /// it. The stream is `Closed` when this returns and the child lives
    /// only in the returned value, so the caller can reap it with
    /// [`reap_child`] from *outside* the GVL — which is the point: that
    /// wait lasts as long as the child does, and holding the GVL across it stops every other Ruby thread for the
    /// duration (closing a `sleep 30` child's IO froze them for 30 s).
    pub fn close_detaching_child(&mut self, store: &Store) -> Result<Option<u32>> {
        self.close_detaching(store).map(|(child, _)| child)
    }

    /// [`Self::close_detaching_child`], also handing back what the stream
    /// was over: its descriptors stay open until that is dropped. For a
    /// close that has to let go of the fibers waiting on the stream before
    /// the descriptor number can be used again.
    pub fn close_detaching(&mut self, store: &Store) -> Result<(Option<u32>, IoKind)> {
        if self.is_closed() {
            return Err(self.closed_error());
        }
        // Anything still buffered has to reach the fd before it goes away
        // (CRuby's `finish_writeconv` / `io_fflush` in `rb_io_close`). A
        // failed flush still closes the stream and raises afterwards, as
        // `fptr_finalize_flush` does; only the internal retry markers
        // leave it open for the retried call.
        let flushed = if self.is_writable() {
            self.end_write_conversion();
            self.flush_in(store, ON_CLOSE)
        } else {
            Ok(())
        };
        if let Err(err) = &flushed
            && (err.is_signal_interrupt() || err.is_would_block_interrupt())
        {
            return Err(flushed.unwrap_err());
        }
        if flushed.is_err() {
            // What could not be written is not tried again when the
            // descriptor goes.
            self.with_write_buf(|w| w.discard());
        }
        let popen_result = if let IoKind::Popen(popen) = &mut self.kind {
            Rc::get_mut(popen).unwrap().child.take()
        } else {
            None
        };
        // Retain a path-backed File's path across close: CRuby keeps
        // `File#path` readable after close (tempfile.rb's cleanup calls
        // `File.unlink(file.path)` on a closed file).
        let retained = match &self.kind {
            IoKind::File(file) if file.has_path => Some(file.name.clone()),
            _ => None,
        };
        let kind = std::mem::replace(&mut self.kind, IoKind::Closed(retained.map(Box::new)));
        if let Err(err) = flushed {
            // The child is not waited for here: the error goes up instead
            // of the status, like `rb_io_close` raising out of
            // `fptr_finalize_flush` before the popen wait.
            let _ = popen_result;
            return Err(err);
        }
        Ok((popen_result, kind))
    }

    /// A freshly-closed stream (`IO.allocate`, `IO.pipe`'s pre-init
    /// placeholder). `path` is the `File#path` a path-backed File keeps
    /// readable after close.
    pub fn closed(path: Option<String>) -> Self {
        Self::with_kind(IoKind::Closed(path.map(Box::new)))
    }

    /// What the allocator makes: a stream `initialize` has not run on.
    pub fn uninit() -> Self {
        Self::with_kind(IoKind::Uninit)
    }

    /// Whether `initialize` has yet to run on this stream.
    pub fn is_uninit(&self) -> bool {
        matches!(self.kind, IoKind::Uninit)
    }

    /// `rb_io_check_initialized`: `IOError` for a stream that was never
    /// initialized. For the methods that do *not* raise on a closed
    /// stream (`close`, `closed?`, …); the others get the same answer
    /// from [`Self::closed_error`].
    pub fn check_initialized(&self) -> Result<()> {
        if self.is_uninit() {
            return Err(self.closed_error());
        }
        Ok(())
    }

    /// The `IOError` of a method that needs an open stream and found
    /// this one closed (`rb_io_check_closed`) — or never initialized,
    /// which CRuby checks first and words differently.
    pub fn closed_error(&self) -> MonorubyErr {
        MonorubyErr::ioerr(if self.is_uninit() {
            "uninitialized stream"
        } else {
            "closed stream"
        })
    }

    /// Copy the per-object state (`#lineno`, encodings, binmode) from
    /// `other`, leaving the stream itself alone.
    ///
    /// `IO#dup` and `IO#reopen` build a fresh descriptor but must carry
    /// this state over — these used to be instance variables, which
    /// `#initialize_copy` copied for free and `reopen` simply left in
    /// place.
    pub fn copy_state_from(&mut self, other: &Self) {
        self.lineno = other.lineno;
        self.ext = other.ext;
        self.int = other.int;
        self.ext_state = other.ext_state;
        self.binmode = other.binmode;
        self.newline = other.newline;
        self.signal_on_epipe = other.signal_on_epipe;
        self.set_has_timeout(other.has_timeout());
    }

    /// Replace the underlying stream while keeping the per-object state
    /// (`#lineno`, encodings, binmode). CRuby's `IO#close_read` /
    /// `#close_write` and the popen close paths do the same.
    pub fn close_kind(&mut self) {
        let path = match &self.kind {
            IoKind::Closed(p) => p.clone(),
            _ => None,
        };
        self.kind = IoKind::Closed(path);
    }

    /// `IO#close_write` on a popen stream: drop the write side, and close
    /// the whole thing once the read side is gone too.
    ///
    /// The side dropped is handed back: its descriptor stays open until
    /// the caller drops it (see [`Self::close_detaching`]).
    pub(crate) fn popen_close_write(&mut self) -> Option<PopenWriter> {
        let mut writer = None;
        if let IoKind::Popen(popen) = &mut self.kind {
            let popen = Rc::get_mut(popen).unwrap();
            popen.finalize_writer();
            writer = popen.take_writer();
            if popen.reader.is_none() {
                self.close_kind();
            }
        }
        writer
    }

    /// `IO#close_read` on a popen stream; mirror of
    /// [`Self::popen_close_write`].
    pub(crate) fn popen_close_read(&mut self) -> Option<IoReader<std::process::ChildStdout>> {
        let mut reader = None;
        if let IoKind::Popen(popen) = &mut self.kind {
            let popen = Rc::get_mut(popen).unwrap();
            reader = popen.take_reader();
            if popen.writer.is_none() {
                self.close_kind();
            }
        }
        reader
    }

    pub(super) fn stdin() -> Self {
        // `rb_io_prep_stdin`: `FMODE_READABLE | FMODE_PREP`.
        let mut io = Self::with_kind(IoKind::Stdin);
        io.capi_fmode = FMODE_PREP;
        io
    }

    pub(super) fn stdout() -> Self {
        // `rb_io_prep_stdout`: `FMODE_WRITABLE | FMODE_SIGNAL_ON_EPIPE |
        // FMODE_PREP`.
        let mut io = Self::with_kind(IoKind::Stdout);
        io.signal_on_epipe = true;
        io.capi_fmode = FMODE_PREP;
        io
    }

    pub(super) fn stderr() -> Self {
        let mut io = Self::with_kind(IoKind::Stderr);
        io.capi_fmode = FMODE_PREP;
        io
    }

    pub(crate) fn file(
        file: std::fs::File,
        name: String,
        path_raw: Option<(Vec<u8>, crate::value::Encoding)>,
        readable: bool,
        writable: bool,
    ) -> Self {
        register_owned_fd(file.as_raw_fd());
        let is_tty = file.is_terminal();
        Self::with_kind(IoKind::File(Rc::new(FileDescriptor {
            reader: ManuallyDrop::new(IoReader::new(file)),
            name,
            path_raw,
            has_path: true,
            readable,
            writable,
            autoclose: Cell::new(true),
            pushback: RefCell::new(Vec::new()),
            cbuf: RefCell::new(ReadChars::new()),
            wbuf: Rc::new(RefCell::new(WriteBuf::new(false, is_tty))),
            write_side: false,
        })))
    }

    /// What the C API layer's `struct rb_io` shows of this stream: the
    /// descriptor (-1 once closed), readable / writable, and the bytes
    /// read from the fd but not yet consumed.
    pub(crate) fn capi_view(&self) -> (i32, bool, bool, &[u8]) {
        let fd = if self.is_closed() { -1 } else { self.fileno().unwrap_or(-1) };
        let rbuf: &[u8] = match &self.kind {
            IoKind::File(f) => f.reader.buffer(),
            _ => &[],
        };
        (fd, self.is_readable(), self.is_writable(), rbuf)
    }

    /// An extension's `fptr->mode &= ~FMODE_READABLE` (`BasicSocket#close_read`)
    /// and friends: the stream stops accepting reads / writes.
    pub(crate) fn capi_set_access(&mut self, readable: bool, writable: bool) {
        if let IoKind::File(f) = &mut self.kind
            && let Some(f) = Rc::get_mut(f)
        {
            f.readable &= readable;
            f.writable &= writable;
        }
    }

    /// The extension took `n` bytes out of `fptr->rbuf`.
    pub(crate) fn capi_consume_rbuf(&mut self, n: usize) {
        if let IoKind::File(f) = &mut self.kind
            && let Some(f) = Rc::get_mut(f)
        {
            f.reader.consume_buffered(n);
        }
    }

    /// `MakeOpenFile` followed by `fptr->fd = fd`: a closed (freshly
    /// allocated) IO object takes ownership of `fd`. The per-object state
    /// stays as it is.
    pub(crate) fn capi_attach(&mut self, fd: i32, readable: bool, writable: bool, sync: bool) {
        // SAFETY: the extension hands the descriptor over to this object,
        // as CRuby's `fptr->fd = fd` does.
        let file = unsafe { std::fs::File::from_raw_fd(fd) };
        register_owned_fd(fd);
        let is_tty = file.is_terminal();
        self.kind = IoKind::File(Rc::new(FileDescriptor {
            reader: ManuallyDrop::new(IoReader::new(file)),
            name: format!("fd {fd}"),
            path_raw: None,
            has_path: false,
            readable,
            writable,
            autoclose: Cell::new(true),
            pushback: RefCell::new(Vec::new()),
            cbuf: RefCell::new(ReadChars::new()),
            wbuf: Rc::new(RefCell::new(WriteBuf::new(sync, is_tty))),
            write_side: false,
        }));
    }

    /// The `IO.popen` stream over child `pid`: `reader` is the pipe its
    /// stdout feeds, `writer` the one its stdin reads.
    pub(crate) fn popen(
        pid: u32,
        reader: Option<std::os::fd::OwnedFd>,
        writer: Option<std::os::fd::OwnedFd>,
    ) -> Self {
        // The parent's ends are non-blocking, as every pipe CRuby makes
        // is (#3304); the child's are its standard streams.
        for fd in reader.iter().chain(writer.iter()) {
            crate::builtins::spawn::set_nonblock(fd.as_raw_fd());
        }
        let reader = reader.map(|fd| IoReader::new(std::process::ChildStdout::from(fd)));
        // Synchronized, as CRuby's `IO.popen` is — the child is waiting on
        // the other end of this pipe.
        let writer = writer.map(|fd| PopenWriter::new(fd, true));
        Self::with_kind(IoKind::Popen(Rc::new(PopenDescriptor::new(
            Some(pid),
            reader,
            writer,
            true,
        ))))
    }

    /// The `popen` stream that `IO#dup` makes of this one, over the same
    /// child: each side it has gets a dup(2) of its descriptor. `None` for
    /// a stream of another kind.
    pub(crate) fn dup_popen(&self) -> Option<std::io::Result<Self>> {
        let IoKind::Popen(popen) = &self.kind else {
            return None;
        };
        let dup = || {
            let reader = match &popen.reader {
                Some(reader) => Some(reader.get_ref().as_fd().try_clone_to_owned()?),
                None => None,
            };
            let writer = match &popen.writer {
                Some(writer) => Some(PopenWriter::new(
                    writer.pipe.as_fd().try_clone_to_owned()?,
                    writer.wbuf.borrow().sync(),
                )),
                None => None,
            };
            Ok(Self::with_kind(IoKind::Popen(Rc::new(PopenDescriptor::new(
                popen.child,
                reader.map(|fd| IoReader::new(std::process::ChildStdout::from(fd))),
                writer,
                popen.sync.get(),
            )))))
        };
        Some(dup())
    }

    /// The stream that is written to when this one, a duplex `popen`, is
    /// (CRuby's `tied_io_for_writing`), for an IO object of its own: over
    /// the same descriptor and the same buffer, both of which stay this
    /// stream's. `None` for any other stream.
    pub(crate) fn write_side(&self) -> Option<Self> {
        let fd = self.tied_write_fd()?;
        let IoKind::Popen(popen) = &self.kind else {
            return None;
        };
        let mut side = Self::from_raw_fd_autoclose(fd, String::new(), false, false, true, false);
        if let IoKind::File(file) = &mut side.kind {
            let file = Rc::get_mut(file)?;
            file.wbuf = popen.writer.as_ref()?.wbuf.clone();
            file.autoclose.set(true);
            file.write_side = true;
        }
        side.binmode = self.binmode;
        // Never given the stream's encodings.
        side.set_ext_enc(ExtEnc::Nil, None);
        Some(side)
    }

    /// Whether this is what [`Self::write_side`] made.
    pub(crate) fn is_write_side(&self) -> bool {
        matches!(&self.kind, IoKind::File(file) if file.write_side)
    }

    /// Whether this is the stream of an `IO.popen`, or a side of one.
    pub(crate) fn is_popen(&self) -> bool {
        matches!(self.kind, IoKind::Popen(_)) || self.is_write_side()
    }

    pub(crate) fn pid(&self) -> Option<u32> {
        match &self.kind {
            IoKind::Popen(popen) => popen.child,
            _ => None,
        }
    }

    /// Like `from_raw_fd`, but with an explicit initial `autoclose`. When
    /// `autoclose` is true this `FileDescriptor` becomes the fd's owner and
    /// is recorded in `OWNED_FDS`; when false it merely borrows the fd (the
    /// caller guarantees another owner closes it), so it is not recorded and
    /// releases the fd via `into_raw_fd` on drop without closing.
    pub(crate) fn from_raw_fd_autoclose(
        fd: i32,
        name: String,
        has_path: bool,
        readable: bool,
        writable: bool,
        autoclose: bool,
    ) -> Self {
        // SAFETY: fd is a valid file descriptor obtained from pipe() or an
        // already-open descriptor supplied to `IO.new`.
        let file = unsafe { std::fs::File::from_raw_fd(fd) };
        let is_tty = file.is_terminal();
        if autoclose {
            register_owned_fd(fd);
        }
        Self::with_kind(IoKind::File(Rc::new(FileDescriptor {
            reader: ManuallyDrop::new(IoReader::new(file)),
            name,
            path_raw: None,
            has_path,
            readable,
            writable,
            autoclose: Cell::new(autoclose),
            pushback: RefCell::new(Vec::new()),
            cbuf: RefCell::new(ReadChars::new()),
            wbuf: Rc::new(RefCell::new(WriteBuf::new(false, is_tty))),
            write_side: false,
        })))
    }

    /// This fresh stream with the path it was opened from as it was given.
    pub(crate) fn with_path_raw(mut self, path: Option<(Vec<u8>, crate::value::Encoding)>) -> Self {
        if let IoKind::File(file) = &mut self.kind
            && let Some(file) = Rc::get_mut(file)
        {
            file.path_raw = path;
        }
        self
    }

    /// Accept `data[*progress..]` into this stream's buffer, then push
    /// the buffer to the kernel if the stream writes through (`sync` or a
    /// TTY) or the buffer is full.
    ///
    /// Signal-interruptible: a bare `EINTR` is retried, while `EINTR`
    /// with a pending signal surfaces the internal signal-interrupt
    /// marker. `*progress` records what has been *accepted*, and the
    /// buffer itself records what the kernel has taken, so the builtin's
    /// `blocking_region` retry after a `Signal.trap` handler (or after an
    /// `EAGAIN` park) resumes exactly where it stopped and never
    /// duplicates output.
    pub fn write(&mut self, data: &[u8], progress: &mut usize, store: &Store) -> Result<()> {
        // `io_write` reaches `rb_io_check_writable` only once it has
        // bytes to write, so `read_only_io.write("")` is a no-op rather
        // than an IOError. A *closed* stream still raises.
        if data.is_empty() {
            if self.is_closed() {
                return Err(self.closed_error());
            }
            return Ok(());
        }
        self.ensure_writable()?;
        self.give_back_read_ahead();
        let res = match &mut self.kind {
            IoKind::Stdout => stdout_buf().write(data, progress, &signal_pending),
            IoKind::Stderr => stderr_buf().write(data, progress, &signal_pending),
            IoKind::File(file) => {
                let mut wbuf = file.wbuf.borrow_mut();
                let mut sink: &std::fs::File = file.reader.get_ref();
                wbuf.write(&mut sink, data, progress, &signal_pending)
            }
            IoKind::Popen(popen) => {
                let popen = Rc::get_mut(popen).unwrap();
                // `ensure_writable` guaranteed the writer is present.
                let writer = popen.writer.as_mut().unwrap();
                writer
                    .wbuf
                    .borrow_mut()
                    .write(&mut writer.pipe, data, progress, &signal_pending)
            }
            // `ensure_writable` already rejected non-writable streams.
            IoKind::Stdin | IoKind::Closed(..) | IoKind::Uninit => unreachable!(),
        };
        res.map_err(|e| {
            drain_err(e, self.signal_on_epipe, |err| {
                self.errno_for(store, err, ON_WRITE)
            })
        })
    }

    /// Push out anything a *write* left buffered before reading or
    /// repositioning.
    ///
    /// A `File` reads and writes through one descriptor, so a pending
    /// write has to reach the fd first — otherwise the read returns stale
    /// content and the file offset is wrong. CRuby does the same
    /// (`io_fflush` ahead of `io_fillbuf` / `io_seek`). The sides of a
    /// `Popen` are separate descriptors: what its child has to see before
    /// it answers goes out ahead of the wait for input
    /// (`flush_before_read` in `builtins/io.rs`), as the pipe can be full.
    ///
    /// Not for a stream that is not readable: the read that follows
    /// raises for that, as CRuby checks the mode first
    /// (`rb_io_check_readable`). Flushing first, the read of the write
    /// end of a full pipe waited for room, or failed with the flush's
    /// error.
    fn flush_wbuf_before_read(&self) -> Result<()> {
        match &self.kind {
            IoKind::File(file) if file.readable => file.drain_wbuf().map_err(|e| match e {
                DrainErr::Signal => MonorubyErr::signal_interrupt(),
                DrainErr::WouldBlock => MonorubyErr::would_block_interrupt(),
                DrainErr::Io(e) => MonorubyErr::ioerr(e.to_string()),
            }),
            _ => Ok(()),
        }
    }

    /// Whether a read can be satisfied without touching the fd: ungetc
    /// pushback or bytes already sitting in the internal BufReader. Used
    /// by `blocking_io_region` to skip the fd-readiness park.
    pub fn has_buffered_data(&self) -> bool {
        if self.pushback_len() > 0 || self.char_pending_len() > 0 {
            return true;
        }
        match &self.kind {
            IoKind::Stdin => !stdin_buf().buffer().is_empty(),
            IoKind::File(f) => !f.reader.buffer().is_empty(),
            IoKind::Popen(p) => p
                .reader
                .as_ref()
                .map(|r| !r.buffer().is_empty())
                .unwrap_or(false),
            _ => false,
        }
    }

    /// Whether CRuby's `rbuf` would hold anything: bytes read ahead of
    /// the reader, or pushed back by `ungetbyte` (a File keeps those
    /// apart, the standard input in its read buffer).
    fn read_ahead_pending(&self) -> bool {
        match &self.kind {
            IoKind::Stdin => !stdin_buf().buffer().is_empty(),
            IoKind::File(f) => !f.pushback.borrow().is_empty() || !f.reader.buffer().is_empty(),
            _ => false,
        }
    }

    /// CRuby's `io_unread(fptr, true)`, ahead of anything that writes to
    /// or shares the descriptor of a stream that has been read: the
    /// kernel's offset goes back over what was read ahead or pushed back,
    /// for the write to land where the program is, and those bytes are
    /// dropped. A stream that cannot seek (a socket) keeps them.
    pub fn give_back_read_ahead(&mut self) {
        if !self.read_ahead_pending() {
            return;
        }
        let IoKind::File(file) = &mut self.kind else {
            return;
        };
        let file = Rc::get_mut(file).unwrap();
        let buffered = file.reader.buffer().len();
        let held = (buffered + file.pushback.borrow().len()) as libc::off_t;
        // SAFETY: `lseek` only moves the offset of a descriptor this
        // stream owns.
        let res = unsafe { libc::lseek(file.reader.get_ref().as_raw_fd(), -held, libc::SEEK_CUR) };
        if res < 0 && std::io::Error::last_os_error().raw_os_error() == Some(libc::ESPIPE) {
            return;
        }
        file.reader.consume(buffered);
        file.pushback.borrow_mut().clear();
        self.clear_char_pending();
    }

    /// Bytes currently sitting in the `ungetc`/`ungetbyte` pushback buffer.
    pub fn pushback_len(&self) -> usize {
        match &self.kind {
            IoKind::File(f) => f.pushback.borrow().len(),
            IoKind::Popen(p) => p.pushback.borrow().len(),
            _ => 0,
        }
    }

    /// CRuby's `READ_DATA_BUFFERED`: bytes that the buffered read path
    /// has already taken from the fd, or that `ungetc` / `ungetbyte`
    /// pushed back, and that a raw `sysread` / `sysseek` would therefore
    /// skip over. CRuby refuses both while any are pending.
    pub fn read_data_buffered(&self) -> bool {
        if self.pushback_len() > 0 || self.char_pending_len() > 0 {
            return true;
        }
        match &self.kind {
            IoKind::File(f) => !f.reader.buffer().is_empty(),
            IoKind::Popen(p) => p
                .reader
                .as_ref()
                .is_some_and(|r| !r.buffer().is_empty()),
            IoKind::Stdin => !stdin_buf().buffer().is_empty(),
            _ => false,
        }
    }

    /// Bytes accepted by a buffered `IO#write` but not yet handed to the
    /// kernel. CRuby warns (it does not raise) when `syswrite` would
    /// write past them.
    pub fn write_data_buffered(&self) -> bool {
        match &self.kind {
            IoKind::File(f) => f.wbuf.borrow().buffered_len() > 0,
            IoKind::Popen(p) => p
                .writer
                .as_ref()
                .is_some_and(|w| w.wbuf.borrow().buffered_len() > 0),
            IoKind::Stdout => stdout_buf().buffered_len() > 0,
            IoKind::Stderr => stderr_buf().buffered_len() > 0,
            _ => false,
        }
    }

    /// Whether the write buffer, of any kind of stream, holds something
    /// the kernel has not got yet.
    pub(crate) fn owes_write(&mut self) -> bool {
        self.with_write_buf(|w| w.buffered_len() > 0)
            .unwrap_or(false)
    }

    /// Give up on what the write buffer holds.
    pub(crate) fn discard_write(&mut self) {
        self.with_write_buf(|w| w.discard());
    }

    fn pushback_cell(&self) -> Option<&RefCell<Vec<u8>>> {
        match &self.kind {
            IoKind::File(f) => Some(&f.pushback),
            IoKind::Popen(p) => Some(&p.pushback),
            _ => None,
        }
    }

    /// Push `bytes` back so the next read returns them first. CRuby raises
    /// `IOError` on closed streams and on streams not opened for reading
    /// (`STDOUT`/`STDERR`). Each call splices at the front, so successive
    /// ungets behave LIFO while a single multi-byte unget preserves order.
    pub fn unget(&mut self, bytes: &[u8]) -> Result<()> {
        match &self.kind {
            IoKind::Closed(..) | IoKind::Uninit => Err(self.closed_error()),
            // The standard input's pushback goes into its (process-wide)
            // read buffer, as CRuby's goes into the IO's `rbuf`.
            IoKind::Stdin => {
                stdin_buf().unread(bytes);
                Ok(())
            }
            IoKind::Stdout | IoKind::Stderr => {
                Err(MonorubyErr::ioerr("not opened for reading"))
            }
            IoKind::File(f) if !f.readable => {
                Err(MonorubyErr::ioerr("not opened for reading"))
            }
            IoKind::File(_) | IoKind::Popen(_) => {
                let cell = self.pushback_cell().unwrap();
                let mut pb = cell.borrow_mut();
                pb.splice(0..0, bytes.iter().copied());
                Ok(())
            }
        }
    }

    /// Run `f` on the stream's `cbuf` (see `FileDescriptor::cbuf`);
    /// `None` for a stream that has none (a closed or write-only one).
    fn with_cbuf<R>(&self, f: impl FnOnce(&mut Vec<u8>) -> R) -> Option<R> {
        self.with_read_chars(|c| f(&mut c.text))
    }

    fn with_read_chars<R>(&self, f: impl FnOnce(&mut ReadChars) -> R) -> Option<R> {
        match &self.kind {
            IoKind::File(fd) => Some(f(&mut fd.cbuf.borrow_mut())),
            IoKind::Popen(p) => Some(f(&mut p.cbuf.borrow_mut())),
            IoKind::Stdin => Some(f(&mut STDIN_CBUF.lock().unwrap())),
            _ => None,
        }
    }

    /// CRuby's `READ_CHAR_PENDING`: bytes in the stream's `cbuf`. Only
    /// a stream with a read converter (the universal newline decorator,
    /// or an internal encoding) fills it, and every way out of both
    /// empties it, so the others answer without looking.
    #[inline]
    pub fn char_pending_len(&self) -> usize {
        if !self.may_have_char_pending() {
            return 0;
        }
        self.cbuf_len()
    }

    /// Whether `cbuf` can hold anything: the stream has a read converter.
    #[inline]
    fn may_have_char_pending(&self) -> bool {
        self.universal_newline() || self.int.is_some()
    }

    #[inline(never)]
    fn cbuf_len(&self) -> usize {
        self.with_cbuf(|c| c.len()).unwrap_or(0)
    }

    /// CRuby's `rb_io_check_byte_readable`: a byte-oriented read
    /// (`getbyte`, a sized `read`, `readpartial`, `sysread`, `pread`,
    /// `ungetbyte`, `IO.copy_stream`'s source) refuses a stream that has
    /// converted characters pending.
    #[inline]
    pub fn check_byte_readable(&self) -> Result<()> {
        if self.char_pending_len() > 0 {
            return Err(Self::byte_read_on_char_buffered());
        }
        Ok(())
    }

    #[cold]
    fn byte_read_on_char_buffered() -> MonorubyErr {
        MonorubyErr::ioerr("byte oriented read for character buffered IO")
    }

    /// `IO#ungetc`: on a stream whose character reads are converted
    /// (`converted`: the universal newline decorator, or a conversion to
    /// an internal encoding — CRuby's `NEED_READCONV`) the character goes
    /// into the converted buffer (`cbuf`), so it is not converted again;
    /// otherwise it is pushed back like `ungetbyte`.
    pub fn unget_char(&mut self, bytes: &[u8], converted: bool) -> Result<()> {
        if !converted || !self.may_have_char_pending() {
            return self.unget(bytes);
        }
        match &self.kind {
            IoKind::Closed(..) | IoKind::Uninit => return Err(self.closed_error()),
            IoKind::Stdout | IoKind::Stderr => {
                return Err(MonorubyErr::ioerr("not opened for reading"));
            }
            IoKind::File(f) if !f.readable => {
                return Err(MonorubyErr::ioerr("not opened for reading"));
            }
            _ => {}
        }
        self.push_char_pending(bytes);
        Ok(())
    }

    /// Put back what was taken from the front of `cbuf` and not used.
    pub fn restore_char_pending(&mut self, bytes: &[u8]) {
        if !bytes.is_empty() {
            self.push_char_pending(bytes);
        }
    }

    /// Put already-converted bytes at the front of `cbuf`.
    fn push_char_pending(&mut self, bytes: &[u8]) {
        self.with_cbuf(|c| {
            c.splice(0..0, bytes.iter().copied());
        });
    }

    /// Push back bytes a universal-newline read has already converted.
    /// They go into `cbuf` when they must not be converted again (a
    /// `"\r"`, which can only have come from `cbuf`) or when `cbuf`
    /// still holds bytes they precede; otherwise into the raw pushback,
    /// where they read the same (converted bytes are a fixed point of
    /// the decorator) and byte reads keep working.
    fn unget_converted(&mut self, bytes: &[u8]) -> Result<()> {
        if self.char_pending_len() > 0 || bytes.contains(&b'\r') {
            self.push_char_pending(bytes);
            Ok(())
        } else {
            self.unget(bytes)
        }
    }

    /// Take up to `max` bytes (all if `None`) from the front of `cbuf`.
    pub fn take_char_pending(&mut self, max: Option<usize>) -> Vec<u8> {
        self.with_cbuf(|c| {
            let n = max.map_or(c.len(), |m| m.min(c.len()));
            c.drain(..n).collect()
        })
        .unwrap_or_default()
    }

    /// Drop the converted characters `ungetc` pushed back. CRuby's
    /// `clear_readconv`: `IO#rewind` and binary mode discard them, while
    /// `IO#seek` / `#pos=` / `#pos` discard them only when the stream had
    /// bytes read ahead to give back (see [`Self::seek`]).
    pub fn clear_char_pending(&mut self) {
        self.with_read_chars(|c| {
            c.text.clear();
            c.conv = None;
        });
    }

    /// Take the first character off the front of `cbuf`, `width` being
    /// what tells its length.
    pub fn take_pending_char(&mut self, width: impl FnOnce(&[u8]) -> usize) -> Vec<u8> {
        self.with_cbuf(|c| {
            if c.is_empty() {
                return vec![];
            }
            let n = width(c);
            c.drain(..n).collect()
        })
        .unwrap_or_default()
    }

    /// Put what the read converter wrote behind what `cbuf` holds.
    pub fn append_char_pending(&mut self, bytes: &[u8]) {
        self.with_cbuf(|c| c.extend_from_slice(bytes));
    }

    /// Whether the read converter is in use ([`ReadChars::conv`]).
    pub fn has_read_converter(&self) -> bool {
        self.with_read_chars(|c| c.conv.is_some()).unwrap_or(false)
    }

    /// Whether the read converter has an error to report before it reads
    /// on: one it met behind characters it did convert.
    pub fn read_converter_owes_error(&self) -> bool {
        self.with_read_chars(|c| c.conv.as_ref().is_some_and(|c| c.has_deferred()))
            .unwrap_or(false)
    }

    /// Take the read converter out of the stream for one step of it.
    pub fn take_read_converter(&mut self) -> Option<ConverterInner> {
        self.with_read_chars(|c| c.conv.take())
            .flatten()
            .map(|c| *c)
    }

    pub fn set_read_converter(&mut self, conv: ConverterInner) {
        self.with_read_chars(|c| c.conv = Some(Box::new(conv)));
    }

    /// Drop everything `ungetc` / `ungetbyte` pushed back. `rb_io_seek`
    /// unreads before it moves: a pushed-back byte belongs to the old
    /// position. Only the user-facing moves (`IO#seek`, `#pos=`,
    /// `#rewind`) do this — `IO#pos` reads the position through the same
    /// `lseek` and must leave the pushback alone.
    pub fn clear_pushback(&mut self) {
        let had = self.pushback_cell().is_some_and(|cell| {
            let mut pb = cell.borrow_mut();
            let had = !pb.is_empty();
            pb.clear();
            had
        });
        // Bytes given back ahead of a seek drop the read converter too
        // (see [`Self::seek`]).
        //
        // So does the read converter of a stateful source: the text it
        // converted ahead is that of the old position, and so is its
        // state. (CRuby keeps both when the buffer happens to have been
        // used up, and reads the old text after the move.)
        if (had && self.char_pending_len() > 0) || self.has_read_converter() {
            self.clear_char_pending();
        }
    }

    /// Take up to `max` bytes (all if `None`) from the front of the
    /// pushback buffer.
    fn take_pushback(&mut self, max: Option<usize>) -> Vec<u8> {
        let cell = match self.pushback_cell() {
            Some(c) => c,
            None => return vec![],
        };
        let mut pb = cell.borrow_mut();
        let n = match max {
            Some(m) => m.min(pb.len()),
            None => pb.len(),
        };
        if n == pb.len() {
            // All of it: hand the buffer over rather than copy it.
            return std::mem::take(&mut *pb);
        }
        pb.drain(..n).collect()
    }

    /// Put `bytes`, which were taken from the front of the stream, back in
    /// front of whatever the pushback buffer holds, as [`Self::unget`]
    /// would, but keeping `bytes`' own allocation: the buffer behind them
    /// is copied after them, not they in front of it. A read to EOF that
    /// is interrupted again and again (a pipe that runs dry while other
    /// threads are alive) hands what it has read so far back and forth
    /// this way, and copying it every time made the read quadratic
    /// (#2517).
    fn unget_owned(&mut self, mut bytes: Vec<u8>) {
        if let Some(cell) = self.pushback_cell() {
            let mut pb = cell.borrow_mut();
            bytes.extend_from_slice(&pb);
            *pb = bytes;
        } else {
            let _ = self.unget(&bytes);
        }
    }

    /// A read of this stream stopped at an empty descriptor, and the wait
    /// is to go on reading by itself (`builtins::io::unlocked`): what was
    /// read so far, for the wait to read the next bytes onto.
    /// [`Self::end_read_on`] puts it back.
    ///
    /// `None` when the bytes the descriptor gives next are not the ones
    /// that follow those: the reader holds some in its own buffer.
    pub(crate) fn begin_read_on(&mut self) -> Option<Vec<u8>> {
        let drained = match &self.kind {
            IoKind::File(f) => f.readable && f.reader.buffer().is_empty(),
            IoKind::Popen(p) => p.reader.as_ref().is_some_and(|r| r.buffer().is_empty()),
            _ => false,
        };
        if !drained {
            return None;
        }
        let cell = self.pushback_cell()?;
        Some(std::mem::take(&mut *cell.borrow_mut()))
    }

    /// What [`Self::begin_read_on`] handed out, with what the wait read
    /// onto it: the next bytes of the stream again. Dropped when the
    /// stream was closed meanwhile.
    pub(crate) fn end_read_on(&mut self, bytes: Vec<u8>) {
        if !bytes.is_empty() && self.pushback_cell().is_some() {
            self.unget_owned(bytes);
        }
    }

    /// The error of a `write(2)` of this stream that failed with `errno`,
    /// as [`Self::write`] reports it.
    pub(crate) fn write_failure(&self, store: &Store, errno: i32) -> MonorubyErr {
        let e = DrainErr::Io(std::io::Error::from_raw_os_error(errno));
        drain_err(e, self.signal_on_epipe, |err| {
            self.errno_for(store, err, ON_WRITE)
        })
    }

    pub fn read(&mut self, length: Option<usize>) -> Result<Vec<u8>> {
        self.read_impl(length, true)
    }

    /// The one byte `#eof?` reads, as [`Self::read`] reads it; a failed
    /// read is reported as CRuby's `io_fillbuf`, which `eof?` fills the
    /// buffer with.
    pub fn read_eof_probe(&mut self) -> Result<Vec<u8>> {
        match self.read(Some(1)) {
            Err(err)
                if let Some((errno, crate::globals::OS_ERRNO_PAYLOAD)) = err.payload
                    && let IoKind::File(file) = &self.kind =>
            {
                let errno = errno.try_fixnum().unwrap_or(0) as i32;
                Err(file.fillbuf_error(&std::io::Error::from_raw_os_error(errno)))
            }
            res => res,
        }
    }

    /// Like [`Self::read`], but a sized read may fill the BufReader's
    /// page from the fd (the classic buffered behavior). The
    /// character-oriented readers (getc/getbyte) use this — CRuby
    /// buffers those, which the `#ungetc` + `#readpartial` interplay
    /// observes — while `IO#read(n)` consumes the fd exactly.
    pub fn read_buffered(&mut self, length: Option<usize>) -> Result<Vec<u8>> {
        self.read_impl(length, false)
    }

    fn read_impl(&mut self, length: Option<usize>, exact: bool) -> Result<Vec<u8>> {
        if self.pushback_len() > 0 {
            match length {
                Some(0) => return Ok(vec![]),
                Some(n) if n <= self.pushback_len() => {
                    return Ok(self.take_pushback(Some(n)));
                }
                Some(n) => {
                    let out = self.take_pushback(None);
                    let need = n - out.len();
                    return self.read_more_preserving(out, Some(need), exact);
                }
                None => {
                    let out = self.take_pushback(None);
                    return self.read_more_preserving(out, None, exact);
                }
            }
        }
        self.read_underlying(length, exact)
    }

    /// Extend already-drained pushback bytes (`out`) with an underlying
    /// read. On a restartable interrupt out of the read, `out` must go
    /// back into the pushback buffer before the marker propagates — the
    /// caller retries the whole operation and would otherwise lose those
    /// bytes. (`read_underlying` has already pushed back its own partial
    /// data at that point; ungetting `out` afterwards splices it in front,
    /// preserving stream order.)
    fn read_more_preserving(
        &mut self,
        mut out: Vec<u8>,
        length: Option<usize>,
        exact: bool,
    ) -> Result<Vec<u8>> {
        match self.read_underlying(length, exact) {
            Ok(chunk) => {
                out.extend_from_slice(&chunk);
                Ok(out)
            }
            Err(err) => {
                if (err.is_signal_interrupt() || err.is_would_block_interrupt())
                    && !out.is_empty()
                {
                    self.unget_owned(out);
                }
                Err(err)
            }
        }
    }

    fn read_underlying(&mut self, length: Option<usize>, exact: bool) -> Result<Vec<u8>> {
        self.flush_wbuf_before_read()?;
        // On a restartable interrupt (`Interrupted`/`WouldBlock` out of the
        // read helpers), bytes already consumed from the fd are pushed back
        // so that the retried read (after a `Signal.trap` handler ran, or
        // after the thread was parked until the fd became ready)
        // returns them first and no data is lost ([`stdin_read_err`] does
        // it for Stdin).
        let interrupted = |kind: std::io::ErrorKind,
                           partial: Vec<u8>,
                           pushback: Option<&RefCell<Vec<u8>>>|
         -> MonorubyErr {
            if !partial.is_empty()
                && let Some(cell) = pushback
            {
                let mut pb = cell.borrow_mut();
                if pb.is_empty() {
                    // Handed over, not copied: a pipe is non-blocking, so
                    // a long read of one runs dry and comes here often.
                    *pb = partial;
                } else {
                    pb.splice(0..0, partial);
                }
            }
            interrupt_marker(kind)
        };
        match &mut self.kind {
            IoKind::Closed(..) | IoKind::Uninit => return Err(self.closed_error()),
            IoKind::Stdin => {
                let mut buf = vec![];
                let res = if let Some(length) = length {
                    read_upto(&mut *stdin_buf(), length, &mut buf)
                } else {
                    read_all(&mut *stdin_buf(), &mut buf)
                };
                match res {
                    Ok(()) => Ok(buf),
                    Err(e) => Err(stdin_read_err(e, &buf)),
                }
            }
            IoKind::Stdout => Err(MonorubyErr::argumenterr("can't read from $stdin")),
            IoKind::Stderr => Err(MonorubyErr::argumenterr("can't read from $stderr")),
            IoKind::File(file) => {
                if !file.readable {
                    return Err(MonorubyErr::ioerr("not opened for reading"));
                }
                let file = Rc::get_mut(file).unwrap();
                let reader = &mut *file.reader;
                let mut buf = vec![];
                let res = if let Some(length) = length {
                    if exact {
                        // A sized read takes exactly `length` bytes: drain
                        // what the BufReader already holds, then read the
                        // remainder from the fd directly. Letting the
                        // BufReader fill its 8K buffer here would advance
                        // the fd far past the logical position, which
                        // `#syswrite`, `#dup` (shared file offset) and
                        // write-after-read positioning all observe (CRuby
                        // reads exactly `length` too).
                        let avail = reader.buffer().len().min(length);
                        if avail > 0 {
                            buf.extend_from_slice(&reader.buffer()[..avail]);
                            reader.consume(avail);
                        }
                        if buf.len() < length {
                            read_upto(&mut RawRead(reader.get_mut()), length, &mut buf)
                        } else {
                            Ok(())
                        }
                    } else {
                        read_upto(reader, length, &mut buf)
                    }
                } else {
                    read_all(reader, &mut buf)
                };
                match res {
                    Ok(()) => Ok(buf),
                    Err(e) if is_interrupt_kind(e.kind()) => {
                        Err(interrupted(e.kind(), buf, Some(&file.pushback)))
                    }
                    // A sized read through the buffer is CRuby's
                    // `io_fillbuf`; any other, `io_fread`.
                    Err(e) if length.is_some() && !exact => Err(file.fillbuf_error(&e)),
                    Err(e) => Err(file.fread_error(&e)),
                }
            }
            IoKind::Popen(popen) => {
                let popen = Rc::get_mut(popen).unwrap();
                let reader = popen
                    .reader
                    .as_mut()
                    .ok_or_else(|| MonorubyErr::ioerr("not opened for reading"))?;
                let mut buf = vec![];
                let res = if let Some(length) = length {
                    read_upto(reader, length, &mut buf)
                } else {
                    read_all(reader, &mut buf)
                };
                match res {
                    Ok(()) => Ok(buf),
                    Err(e) if is_interrupt_kind(e.kind()) => {
                        Err(interrupted(e.kind(), buf, Some(&popen.pushback)))
                    }
                    Err(e) => Err(MonorubyErr::ioerr(e.to_string())),
                }
            }
        }
    }

    /// Low-level read used by `IO#sysread`: read up to `maxlen` bytes
    /// with a single underlying read, bypassing the buffered reader.
    ///
    /// For a `File`, the `BufReader` is first seeked to its logical
    /// position — which discards its internal buffer — so the
    /// subsequent direct read on the underlying file starts at the
    /// right offset and leaves the `BufReader` consistent for any
    /// later buffered reads. Any ungetc pushback is drained first.
    /// Returns an empty `Vec` only at end of file (the caller raises
    /// `EOFError`).
    pub fn sysread(&mut self, maxlen: usize) -> Result<Vec<u8>> {
        self.flush_wbuf_before_read()?;
        use std::io::{Seek, SeekFrom};
        let mut out = if self.pushback_len() > 0 {
            self.take_pushback(Some(maxlen))
        } else {
            vec![]
        };
        if out.len() >= maxlen {
            return Ok(out);
        }
        let need = maxlen - out.len();
        let chunk = match &mut self.kind {
            IoKind::Closed(..) | IoKind::Uninit => return Err(self.closed_error()),
            IoKind::Stdout | IoKind::Stderr => {
                return Err(MonorubyErr::ioerr("not opened for reading"));
            }
            IoKind::Stdin => {
                // `sysread` bypasses the buffer (CRuby raises if anything
                // is buffered; monoruby just reads the fd directly).
                let mut buf = vec![0u8; need];
                let n = read_step(&mut RawRead(stdin_buf().get_mut()), &mut buf)
                    .map_err(|e| map_read_err(e, MonorubyErr::runtimeerr))?;
                buf.truncate(n);
                buf
            }
            IoKind::File(file) => {
                if !file.readable {
                    return Err(MonorubyErr::ioerr("not opened for reading"));
                }
                let fdesc = Rc::get_mut(file).unwrap();
                let reader = &mut *fdesc.reader;
                // Sync the underlying fd to the logical position and
                // discard the BufReader buffer. Best-effort: pipe /
                // socket fds (also stored as `File`) are not seekable
                // (`ESPIPE`), in which case the single direct read
                // below simply returns whatever is available.
                let _ = reader.seek(SeekFrom::Current(0));
                let mut buf = vec![0u8; need];
                let n = match read_step(&mut RawRead(reader.get_mut()), &mut buf) {
                    Ok(n) => n,
                    Err(e) if is_interrupt_kind(e.kind()) => {
                        // Preserve pushback bytes already drained into
                        // `out` for the retry after the trap handler /
                        // fd-readiness park.
                        if !out.is_empty() {
                            fdesc.pushback.borrow_mut().splice(0..0, out);
                        }
                        return Err(interrupt_marker(e.kind()));
                    }
                    Err(e) => {
                        return Err(MonorubyErr::os_error_pending(
                            &e,
                            "rb_io_sysread",
                            fdesc.path_bytes(),
                        ));
                    }
                };
                buf.truncate(n);
                buf
            }
            IoKind::Popen(popen) => {
                let popen = Rc::get_mut(popen).unwrap();
                let reader = match popen.reader.as_mut() {
                    Some(r) => r,
                    None => return Err(MonorubyErr::ioerr("not opened for reading")),
                };
                let mut buf = vec![0u8; need];
                let n = match read_step(&mut RawRead(reader.get_mut()), &mut buf) {
                    Ok(n) => n,
                    Err(e) if is_interrupt_kind(e.kind()) => {
                        if !out.is_empty() {
                            popen.pushback.borrow_mut().splice(0..0, out);
                        }
                        return Err(interrupt_marker(e.kind()));
                    }
                    Err(e) => return Err(MonorubyErr::ioerr(e.to_string())),
                };
                buf.truncate(n);
                buf
            }
        };
        out.extend(chunk);
        Ok(out)
    }

    /// Set `O_NONBLOCK` on `fd`, one of this stream's (idempotent).
    fn set_nonblock(fd: i32) -> Result<()> {
        // SAFETY: fd is a valid descriptor for the lifetime of this IO.
        unsafe {
            let flags = libc::fcntl(fd, libc::F_GETFL);
            if flags < 0 || libc::fcntl(fd, libc::F_SETFL, flags | libc::O_NONBLOCK) < 0 {
                return Err(MonorubyErr::ioerr(
                    std::io::Error::last_os_error().to_string(),
                ));
            }
        }
        Ok(())
    }

    /// `IO#read_nonblock` core: a single non-blocking read of up to
    /// `maxlen` bytes. Drains ungetc pushback first; otherwise sets
    /// `O_NONBLOCK` and issues one raw `read(2)`. Reports `WouldBlock`
    /// on `EAGAIN`/`EWOULDBLOCK` and `Eof` on a 0-byte read.
    /// Everything a read would serve without touching the fd — the
    /// `ungetc` pushback, then what the buffered path already pulled from
    /// it — up to `max` bytes. After this the fd's offset is the stream's
    /// logical position, as `IO.copy_stream` needs before it reads the
    /// descriptor directly (CRuby's `read_buffered_data` of its rbuf).
    pub fn take_read_buffered(&mut self, max: usize) -> Vec<u8> {
        let mut out = self.take_pushback(Some(max));
        let rest = self.take_buffered(max - out.len());
        out.extend_from_slice(&rest);
        out
    }

    /// Take up to `max` bytes the reader has already pulled from the fd,
    /// without refilling. CRuby's `read_buffered_data`: a non-blocking
    /// read serves these before it would ever report `EAGAIN`.
    fn take_buffered(&mut self, max: usize) -> Vec<u8> {
        use std::io::BufRead;
        fn drain<T: std::io::Read>(reader: &mut IoReader<T>, max: usize) -> Vec<u8> {
            let n = reader.buffer().len().min(max);
            let out = reader.buffer()[..n].to_vec();
            reader.consume(n);
            out
        }
        if max == 0 {
            return vec![];
        }
        match &mut self.kind {
            IoKind::File(f) => drain(&mut Rc::get_mut(f).unwrap().reader, max),
            IoKind::Popen(p) => match Rc::get_mut(p).unwrap().reader.as_mut() {
                Some(r) => drain(r, max),
                None => vec![],
            },
            IoKind::Stdin => drain(&mut stdin_buf(), max),
            _ => vec![],
        }
    }

    /// `IO#read_nonblock` core: what is buffered, else one non-blocking
    /// `read(2)`. With `raw` false the descriptor is not read: an empty
    /// buffer answers `Unbuffered`, and the caller reads (a fiber
    /// scheduler's `io_read`).
    pub fn read_nonblock(
        &mut self,
        maxlen: usize,
        store: &Store,
        raw: bool,
    ) -> Result<NonblockRead> {
        self.flush_wbuf_before_read()?;
        // Pushback first, then whatever the buffered path already took
        // from the fd; only an empty result reaches the raw read below.
        let mut out = if self.pushback_len() > 0 {
            self.take_pushback(Some(maxlen))
        } else {
            vec![]
        };
        if out.len() >= maxlen {
            return Ok(NonblockRead::Data(out));
        }
        if !self.is_readable() {
            return Err(MonorubyErr::ioerr("not opened for reading"));
        }
        let buffered = self.take_buffered(maxlen - out.len());
        out.extend_from_slice(&buffered);
        if !out.is_empty() {
            return Ok(NonblockRead::Data(out));
        }
        let maxlen = maxlen - out.len();
        // Best-effort: sync a seekable File's BufReader to its logical
        // position (discarding its buffer) so the raw read below is at
        // the right offset; pipes/sockets aren't seekable and skip it.
        if let IoKind::File(file) = &mut self.kind {
            let reader = &mut *Rc::get_mut(file).unwrap().reader;
            let _ = reader.seek(SeekFrom::Current(0));
        }
        let fd = self.fileno()?;
        Self::set_nonblock(fd)?;
        if !raw {
            return Ok(NonblockRead::Unbuffered);
        }
        let mut buf = vec![0u8; maxlen];
        // SAFETY: fd is valid; buf has `maxlen` bytes of capacity.
        let n = unsafe { libc::read(fd, buf.as_mut_ptr() as *mut libc::c_void, maxlen) };
        if n > 0 {
            buf.truncate(n as usize);
            Ok(NonblockRead::Data(buf))
        } else if n == 0 {
            Ok(NonblockRead::Eof)
        } else {
            let err = std::io::Error::last_os_error();
            match err.raw_os_error() {
                Some(e) if e == libc::EAGAIN || e == libc::EWOULDBLOCK => {
                    Ok(NonblockRead::WouldBlock)
                }
                _ => Err(self.errno_for(store, &err, "io_read_nonblock")),
            }
        }
    }

    /// `IO#write_nonblock` core: a single non-blocking `write(2)`.
    /// Reports `WouldBlock` on `EAGAIN`/`EWOULDBLOCK`; a hard error
    /// (e.g. `EPIPE`) is surfaced as the matching `Errno` exception.
    pub fn write_nonblock(&mut self, bytes: &[u8], store: &Store) -> Result<NonblockWrite> {
        if !self.is_writable() {
            return Err(MonorubyErr::ioerr("not opened for writing"));
        }
        // Bytes an earlier `#write` left buffered go first (CRuby's
        // `io_fflush` ahead of the `write(2)`), so they are not overtaken.
        if self.write_data_buffered() {
            self.flush(store)?;
        }
        self.give_back_read_ahead();
        let fd = self.wait_fd_for(libc::POLLOUT)?;
        Self::set_nonblock(fd)?;
        // SAFETY: fd is valid; bytes is a valid buffer of `bytes.len()`.
        let n = unsafe {
            libc::write(fd, bytes.as_ptr() as *const libc::c_void, bytes.len())
        };
        if n >= 0 {
            Ok(NonblockWrite::Written(n as usize))
        } else {
            let err = std::io::Error::last_os_error();
            match err.raw_os_error() {
                Some(e) if e == libc::EAGAIN || e == libc::EWOULDBLOCK => {
                    Ok(NonblockWrite::WouldBlock)
                }
                // CRuby (`rb_syserr_fail_path` with the IO's path): a
                // pipe or socket has none, so the message is the bare
                // description ("Broken pipe").
                _ => Err(self.errno_for(store, &err, "io_write_nonblock")),
            }
        }
    }

    /// `IO#readpartial` core: return up to `maxlen` bytes, blocking
    /// only when no data is buffered or available yet. Unlike
    /// `sysread` this reads *through* the `BufReader` (so already-
    /// buffered bytes are returned) and unlike `read` it never blocks
    /// to fill the whole `maxlen`. An empty result signals EOF.
    pub fn readpartial(&mut self, maxlen: usize, store: &Store) -> Result<Vec<u8>> {
        self.flush_wbuf_before_read()?;
        // Drain ungetc pushback first. When pushback supplied any
        // bytes, we must not block for more — only append bytes that
        // are *already* buffered (CRuby returns the available data).
        let had_pushback = self.pushback_len() > 0;
        let mut out = if had_pushback {
            self.take_pushback(Some(maxlen))
        } else {
            vec![]
        };
        if out.len() >= maxlen {
            return Ok(out);
        }
        let need = maxlen - out.len();
        match &mut self.kind {
            IoKind::Closed(..) | IoKind::Uninit => return Err(self.closed_error()),
            IoKind::Stdout | IoKind::Stderr => {
                return Err(MonorubyErr::ioerr("not opened for reading"));
            }
            IoKind::Stdin => {
                if !had_pushback {
                    let chunk = read_partial_chunk(&mut stdin_buf(), need, false, store, None)?;
                    out.extend(chunk);
                }
            }
            IoKind::File(file) => {
                if !file.readable {
                    return Err(MonorubyErr::ioerr("not opened for reading"));
                }
                let file = Rc::get_mut(file).unwrap();
                let path = file.path_bytes().map(|(path, enc)| (path.to_vec(), enc));
                let path = path.as_ref().map(|(path, enc)| (path.as_slice(), *enc));
                let chunk =
                    read_partial_chunk(&mut file.reader, need, had_pushback, store, path)?;
                out.extend(chunk);
            }
            IoKind::Popen(popen) => {
                let popen = Rc::get_mut(popen).unwrap();
                let reader = popen
                    .reader
                    .as_mut()
                    .ok_or_else(|| MonorubyErr::ioerr("not opened for reading"))?;
                let chunk = read_partial_chunk(reader, need, had_pushback, store, None)?;
                out.extend(chunk);
            }
        }
        Ok(out)
    }

    /// Read one `\n`-terminated line as raw bytes (pushback-aware).
    pub fn read_line_bytes(&mut self) -> Result<Option<Vec<u8>>> {
        let mut line = Vec::new();
        self.read_line_by(&mut line, None, |_, next| memchr::memchr(b'\n', next))?;
        Ok((!line.is_empty()).then_some(line))
    }

    /// The bytes through the next `newline`, or `"\r"` on a stream whose
    /// newlines are converted. Empty at EOF.
    pub fn read_to_newline_byte(&mut self, newline: u8) -> Result<Vec<u8>> {
        let cr = if self.universal_newline() {
            b'\r'
        } else {
            newline
        };
        let mut line = Vec::new();
        self.read_line_by(&mut line, None, |_, next| memchr::memchr2(newline, cr, next))?;
        Ok(line)
    }

    /// The bulk reader behind every line read (pushback-aware): append to
    /// `line`, which may hold the line's first bytes already, through the
    /// byte `find` locates or until `line` is `limit` bytes long. `find` is
    /// given the line so far and the bytes that come next. Answers whether
    /// the stream ended before either.
    ///
    /// On a restartable interrupt (signal or would-block), all of `line`
    /// goes back in front of the stream: the read, retried after a
    /// `Signal.trap` handler or once the fd is ready, starts over.
    fn read_line_by(
        &mut self,
        line: &mut Vec<u8>,
        limit: Option<usize>,
        mut find: impl FnMut(&[u8], &[u8]) -> Option<usize>,
    ) -> Result<bool> {
        self.flush_wbuf_before_read()?;
        let limit = limit.unwrap_or(usize::MAX);
        if self.pushback_len() > 0 && line.len() < limit {
            let mut pb = self.pushback_cell().unwrap().borrow_mut();
            let next = &pb[..pb.len().min(limit - line.len())];
            let found = find(line, next);
            let n = found.map_or(next.len(), |i| i + 1);
            if n == pb.len() && line.is_empty() {
                // All of it: take the buffer over rather than copy it.
                *line = std::mem::take(&mut *pb);
            } else {
                line.extend(pb.drain(..n));
            }
            if found.is_some() {
                return Ok(false);
            }
        }
        if line.len() >= limit {
            return Ok(false);
        }
        let interrupted = |e: std::io::Error, line: &[u8], pushback: &RefCell<Vec<u8>>| {
            pushback.borrow_mut().splice(0..0, line.iter().copied());
            interrupt_marker(e.kind())
        };
        match &mut self.kind {
            IoKind::Closed(..) | IoKind::Uninit => Err(self.closed_error()),
            IoKind::Stdin => {
                let res = read_until_step(&mut *stdin_buf(), limit, &mut find, line);
                res.map_err(|e| stdin_read_err(e, line))
            }
            IoKind::Stdout => Err(MonorubyErr::argumenterr("can't read from $stdin")),
            IoKind::Stderr => Err(MonorubyErr::argumenterr("can't read from $stderr")),
            IoKind::File(file) => {
                if !file.readable {
                    return Err(MonorubyErr::ioerr("not opened for reading"));
                }
                let file = Rc::get_mut(file).unwrap();
                match read_until_step(&mut *file.reader, limit, &mut find, line) {
                    Err(e) if is_interrupt_kind(e.kind()) => {
                        Err(interrupted(e, line, &file.pushback))
                    }
                    res => res.map_err(|e| file.fillbuf_error(&e)),
                }
            }
            IoKind::Popen(popen) => {
                let popen = Rc::get_mut(popen).unwrap();
                let reader = popen
                    .reader
                    .as_mut()
                    .ok_or_else(|| MonorubyErr::ioerr("not opened for reading"))?;
                match read_until_step(reader, limit, &mut find, line) {
                    Err(e) if is_interrupt_kind(e.kind()) => {
                        Err(interrupted(e, line, &popen.pushback))
                    }
                    res => res.map_err(|e| MonorubyErr::ioerr(e.to_string())),
                }
            }
        }
    }

    /// Read one byte (pushback-aware), through the read buffer. `None` at
    /// EOF.
    fn read1(&mut self) -> Result<Option<u8>> {
        Ok(self.read_buffered(Some(1))?.first().copied())
    }

    /// `read1` for the getline accumulation loops: on a restartable
    /// interrupt (signal or would-block), push the bytes accumulated so far
    /// (`acc`) back into the pushback buffer so the getline retried after a
    /// `Signal.trap` handler / fd-readiness park re-reads them and no data
    /// is lost.
    fn read1_preserving(&mut self, acc: &[u8]) -> Result<Option<u8>> {
        match self.read1() {
            Err(err) => {
                if (err.is_signal_interrupt() || err.is_would_block_interrupt())
                    && !acc.is_empty()
                {
                    let _ = self.unget(acc);
                }
                Err(err)
            }
            ok => ok,
        }
    }

    /// General line reader implementing CRuby's `IO#gets` semantics:
    ///
    /// - `sep == None` — slurp the rest of the stream (up to `limit`).
    /// - `sep == Some(b"")` — paragraph mode: skip blank lines, then read
    ///   up to and including the `"\n\n"` that ends the paragraph.
    /// - otherwise — read up to and including `sep` (multi-byte separators
    ///   are matched even across buffer refills).
    ///
    /// `limit` caps the number of bytes read; when the cap cuts a
    /// character of `enc`, the external encoding, up to 16 extra bytes
    /// are read to finish it.
    ///
    /// Returns `None` at EOF (except `limit == Some(0)`, which returns an
    /// empty line without consuming anything, like CRuby).
    pub fn getline(
        &mut self,
        sep: Option<&[u8]>,
        limit: Option<usize>,
        enc: Encoding,
    ) -> Result<Option<Vec<u8>>> {
        if limit == Some(0) {
            return Ok(Some(Vec::new()));
        }
        if self.universal_newline() {
            return self.getline_universal(sep, limit, enc);
        }
        let mut buf = Vec::new();
        let eof = match sep {
            None if limit.is_none() => {
                buf = self.read(None)?;
                true
            }
            None => self.read_line_by(&mut buf, limit, |_, _| None)?,
            // The default record separator, nearly always.
            Some(b"\n") if limit.is_none() => return self.read_line_bytes(),
            Some([]) => {
                // Paragraph mode: skip the blank lines between paragraphs.
                self.skip_units(b"\n", &[])?;
                self.read_line_by(&mut buf, limit, |line, next| {
                    find_sep(line, next, b"\n\n", 1)
                })?
            }
            Some(s) => {
                self.read_line_by(&mut buf, limit, |line, next| find_sep(line, next, s, 1))?
            }
        };
        if buf.is_empty() {
            return Ok(None);
        }
        if limit.is_some_and(|l| buf.len() >= l) && !sep.is_some_and(|s| ends_line(&buf, s)) {
            self.complete_partial_char(&mut buf, enc)?;
        }
        if sep == Some(b"") && !eof {
            // Swallow any further blank lines so the stream is positioned
            // at the start of the next paragraph (CRuby's `if (rspara && c
            // != EOF) swallow(fptr, '\n')`: after a line the limit cut,
            // too, #2247).
            self.skip_units(b"\n", &buf)?;
        }
        Ok(Some(buf))
    }

    /// One byte of the stream as a universal-newline read sees it: a
    /// `"\r"` comes out as `"\n"`, taking a `"\n"` right after it along
    /// (CRuby's decorator holds the `"\r"` until it sees the next byte,
    /// or the end of the stream). `acc` is what the line read holds so
    /// far, pushed back if the read is interrupted.
    ///
    /// Characters `ungetc` left in `cbuf` come first, unconverted.
    fn read1_universal(&mut self, acc: &[u8]) -> Result<Option<u8>> {
        if let Some(b) = self
            .with_cbuf(|c| (!c.is_empty()).then(|| c.remove(0)))
            .flatten()
        {
            return Ok(Some(b));
        }
        // On a restartable interrupt, push back the raw bytes read so
        // far (`raw`), and in front of them the converted line (`acc`).
        let keep = |io: &mut Self, err: MonorubyErr, raw: &[u8]| {
            if err.is_signal_interrupt() || err.is_would_block_interrupt() {
                if !raw.is_empty() {
                    let _ = io.unget(raw);
                }
                if !acc.is_empty() {
                    let _ = io.unget_converted(acc);
                }
            }
            err
        };
        match self.read1() {
            Err(err) => Err(keep(self, err, b"")),
            Ok(Some(b'\r')) => {
                match self.read1() {
                    Err(err) => return Err(keep(self, err, b"\r")),
                    Ok(Some(b'\n')) | Ok(None) => {}
                    Ok(Some(b)) => self.unget(&[b])?,
                }
                Ok(Some(b'\n'))
            }
            other => other,
        }
    }

    /// [`Self::getline`] on a universal-newline stream
    /// ([`Self::universal_newline`]): the separator, the limit and
    /// paragraph mode all apply to the converted bytes, as CRuby's
    /// `rb_io_getline` works on the read converter's output.
    fn getline_universal(
        &mut self,
        sep: Option<&[u8]>,
        limit: Option<usize>,
        enc: Encoding,
    ) -> Result<Option<Vec<u8>>> {
        if sep.is_none() && limit.is_none() {
            let rest = universal_newline_bytes(self.read(None)?);
            let mut buf = self.take_char_pending(None);
            buf.extend_from_slice(&rest);
            return Ok(if buf.is_empty() { None } else { Some(buf) });
        }
        // The default separator: a converted line ends at the first raw
        // "\r" or "\n", so read up to either in bulk. (Characters
        // pending in `cbuf` take the byte-at-a-time path below.)
        if sep == Some(b"\n".as_slice()) && limit.is_none() && self.char_pending_len() == 0 {
            let mut line = Vec::new();
            self.read_line_by(&mut line, None, |_, next| {
                memchr::memchr2(b'\n', b'\r', next)
            })?;
            if line.is_empty() {
                return Ok(None);
            }
            if line.last() == Some(&b'\r') {
                match self.read1_preserving(&line)? {
                    Some(b'\n') | None => {}
                    Some(b) => self.unget(&[b])?,
                }
                *line.last_mut().unwrap() = b'\n';
            }
            return Ok(Some(line));
        }
        let paragraph = sep == Some(b"".as_slice());
        let mut buf = Vec::new();
        if paragraph {
            loop {
                match self.read1_universal(&buf)? {
                    None => return Ok(None),
                    Some(b'\n') => continue,
                    Some(b) => {
                        buf.push(b);
                        break;
                    }
                }
            }
        }
        let end: &[u8] = if paragraph {
            b"\n\n"
        } else {
            sep.unwrap_or_default()
        };
        let mut eof = false;
        let mut in_bulk = false;
        loop {
            if limit.is_some_and(|l| buf.len() >= l) {
                self.complete_partial_char(&mut buf, enc)?;
                break;
            }
            // In bulk up to the next "\r", once the characters in `cbuf`
            // are used up. The converted line can go back in front of the
            // raw bytes when the read is interrupted (it reads the same
            // again) unless `ungetc` put a "\r" in it.
            in_bulk = in_bulk || self.char_pending_len() == 0 && !buf.contains(&b'\r');
            if in_bulk {
                let mut cr = false;
                eof = self.read_line_by(&mut buf, limit, |line, next| {
                    let at = memchr::memchr(b'\r', next);
                    let found = find_sep(line, &next[..at.unwrap_or(next.len())], end, 1);
                    cr = found.is_none() && at.is_some();
                    found.or(at)
                })?;
                if eof {
                    break;
                }
                if !cr {
                    if !end.is_empty() && buf.ends_with(end) {
                        break;
                    }
                    continue;
                }
                match self.read1_preserving(&buf)? {
                    Some(b'\n') | None => {}
                    Some(b) => self.unget(&[b])?,
                }
                *buf.last_mut().unwrap() = b'\n';
            } else {
                match self.read1_universal(&buf)? {
                    None => {
                        eof = true;
                        break;
                    }
                    Some(b) => buf.push(b),
                }
            }
            if !end.is_empty() && buf.ends_with(end) {
                break;
            }
        }
        if paragraph && !eof {
            loop {
                match self.read1_universal(&buf)? {
                    Some(b'\n') => continue,
                    Some(b) => {
                        self.unget_converted(&[b])?;
                        break;
                    }
                    None => break,
                }
            }
        }
        Ok(if buf.is_empty() { None } else { Some(buf) })
    }

    /// [`Self::getline`] for a stream whose external encoding has `unit`
    /// bytes per code unit (UTF-16 / UTF-32) and is converted to an
    /// internal one: `sep` is the separator *in the external encoding*,
    /// and it ends a line only on a code-unit boundary, so the line comes
    /// out whole for the conversion. (CRuby converts first and looks for
    /// the separator in what it converted, which splits at the same
    /// places.) A limit is rounded up to a whole character.
    ///
    /// `paragraph` is paragraph mode: `sep` is two line feeds, and line
    /// feeds ahead of the line and after its separator are skipped
    /// (CRuby's `swallow`, which on a converting stream compares
    /// characters; on one that converts nothing it compares bytes and
    /// leaves the rest of a wide stream misaligned, which is not copied).
    pub fn getline_units(
        &mut self,
        sep: Option<&[u8]>,
        limit: Option<usize>,
        unit: usize,
        paragraph: bool,
        enc: Encoding,
    ) -> Result<Option<Vec<u8>>> {
        if limit == Some(0) {
            return Ok(Some(Vec::new()));
        }
        let lf = sep.filter(|_| paragraph).map(|s| &s[..unit]);
        if let Some(lf) = lf {
            self.skip_units(lf, &[])?;
        }
        // A limit inside a code unit takes in the rest of it.
        let limit = limit.map(|l| l.next_multiple_of(unit));
        let mut buf = Vec::new();
        let eof = match sep {
            None if limit.is_none() => {
                buf = self.read(None)?;
                true
            }
            sep => {
                let sep = sep.unwrap_or_default();
                self.read_line_by(&mut buf, limit, |line, next| find_sep(line, next, sep, unit))?
            }
        };
        if buf.is_empty() {
            return Ok(None);
        }
        if limit.is_some_and(|l| buf.len() >= l) {
            // The limit fell inside a surrogate pair.
            self.complete_partial_char(&mut buf, enc)?;
        }
        if let Some(lf) = lf
            && !eof
        {
            self.skip_units(lf, &buf)?;
        }
        Ok(Some(buf))
    }

    /// [`Self::getline`] with a limit on a stream that converts what it
    /// reads to an internal encoding. CRuby's `rb_io_getline` reads the
    /// converted characters there, so `limit` counts bytes of the
    /// *converted* line, rounded up to a whole character, and a line is
    /// never cut inside a character of the external encoding `ext`
    /// (#2247). This reads whole characters of `ext` until the bytes
    /// they convert to (`conv_len` of each) reach `limit`, or the line
    /// ends with `sep` (the separator in `ext`), and answers the bytes
    /// read, which the caller converts as it does any line.
    ///
    /// `lf` is paragraph mode's line feed in `ext`: line feeds ahead of
    /// the line are skipped, and so are those after it unless the stream
    /// ended — after a line the limit cut, too (`if (rspara && c !=
    /// EOF) swallow(fptr, '\n')`).
    pub fn getline_conv_limit(
        &mut self,
        sep: Option<&[u8]>,
        lf: Option<&[u8]>,
        limit: usize,
        ext: Encoding,
        mut conv_len: impl FnMut(&[u8]) -> usize,
    ) -> Result<Option<Vec<u8>>> {
        if let Some(lf) = lf {
            self.skip_units(lf, &[])?;
        }
        let sep = sep.unwrap_or_default();
        let mut len = 0;
        // The first bytes of a character that goes on in what comes next.
        let mut part = Vec::new();
        let mut buf = Vec::new();
        let eof = self.read_line_by(&mut buf, None, |line, next| {
            let mut at = 0;
            while at < next.len() {
                let whole = part.is_empty().then(|| precise_mbclen(ext, next, at));
                let start = at;
                if let Some(PreciseLen::Char(n)) = whole {
                    at += n;
                    len += conv_len(&next[start..at]);
                } else {
                    // Byte by byte, up to where it is no character any more.
                    loop {
                        if at == next.len() {
                            return None;
                        }
                        part.push(next[at]);
                        at += 1;
                        if !matches!(precise_mbclen(ext, &part, 0), PreciseLen::NeedMore) {
                            break;
                        }
                    }
                    len += conv_len(&part);
                    part.clear();
                }
                if len >= limit || !sep.is_empty() && joined_ends_with(line, &next[..at], sep) {
                    return Some(at - 1);
                }
            }
            None
        })?;
        if buf.is_empty() {
            return Ok(None);
        }
        if let Some(lf) = lf
            && !eof
        {
            self.skip_units(lf, &buf)?;
        }
        Ok(Some(buf))
    }

    /// Take the code units equal to `lf` off the front of the stream.
    /// `acc` is the line read so far, pushed back if the read is
    /// interrupted and will be retried (see `read1_preserving`).
    fn skip_units(&mut self, lf: &[u8], acc: &[u8]) -> Result<()> {
        loop {
            match self.read_buffered(Some(lf.len())) {
                Ok(u) if u == lf => {}
                Ok(u) => {
                    if !u.is_empty() {
                        self.unget(&u)?;
                    }
                    return Ok(());
                }
                Err(err) => {
                    if (err.is_signal_interrupt() || err.is_would_block_interrupt())
                        && !acc.is_empty()
                    {
                        let _ = self.unget(acc);
                    }
                    return Err(err);
                }
            }
        }
    }

    /// After a limit cut, read up to 16 extra bytes to complete the
    /// character of `enc` the cut may have split. Like CRuby, the scan
    /// keeps consuming while the tail still looks like an unfinished
    /// character — re-anchoring on each new lead byte — so a run of
    /// invalid "lead, continuation, lead, …" bytes is consumed up to the
    /// 16-byte cap rather than stopping at the first invalid boundary.
    fn complete_partial_char(&mut self, buf: &mut Vec<u8>, enc: Encoding) -> Result<()> {
        // Where the last character starts. UTF-8 tells from the tail.
        let mut at = 0;
        for _ in 0..16 {
            let whole = match enc {
                Encoding::Utf8(_) => utf8_missing_bytes(buf) == 0,
                _ => loop {
                    match precise_mbclen(enc, buf, at) {
                        _ if at >= buf.len() => break true,
                        PreciseLen::Char(n) => at += n,
                        PreciseLen::Invalid => at += enc.unit_width(),
                        PreciseLen::NeedMore => break false,
                    }
                },
            };
            if whole {
                return Ok(());
            }
            match self.read1_preserving(buf)? {
                None => return Ok(()),
                Some(b) => buf.push(b),
            }
        }
        Ok(())
    }

    pub fn fileno(&self) -> Result<i32> {
        match &self.kind {
            IoKind::Stdin => Ok(0),
            IoKind::Stdout => Ok(1),
            IoKind::Stderr => Ok(2),
            IoKind::File(file) => Ok(file.reader.get_ref().as_raw_fd()),
            IoKind::Popen(popen) => popen
                .fd()
                .ok_or_else(|| MonorubyErr::ioerr("closed stream")),
            IoKind::Closed(..) | IoKind::Uninit => Err(self.closed_error()),
        }
    }

    /// The descriptor written to, where it is another one than
    /// [`Self::fileno`] answers: the pipe to the child's stdin of a
    /// two-way `Popen`. (CRuby keeps that side as a second IO, the
    /// `tied_io_for_writing` its `GetWriteIO` answers.)
    #[inline]
    pub fn tied_write_fd(&self) -> Option<i32> {
        if let IoKind::Popen(popen) = &self.kind
            && popen.reader.is_some()
            && let Some(ref writer) = popen.writer
        {
            Some(writer.as_raw_fd())
        } else {
            None
        }
    }

    /// The fd a poll for `events` actually applies to: like [`Self::fileno`],
    /// except that a `POLLOUT` wait on a `Popen` resolves to the child's
    /// stdin (the pipe end this process writes) rather than the read side
    /// `fileno` reports.
    pub fn wait_fd_for(&self, events: i16) -> Result<i32> {
        if events & libc::POLLOUT != 0
            && let IoKind::Popen(popen) = &self.kind
        {
            if let Some(ref writer) = popen.writer {
                return Ok(writer.as_raw_fd());
            }
        }
        self.fileno()
    }

    /// Seek the underlying file. `whence` follows POSIX: 0 = SEEK_SET,
    /// 1 = SEEK_CUR, 2 = SEEK_END. Returns the new absolute position.
    /// Fails with `ESPIPE` for streams whose descriptor does not support
    /// seeking (pipes, terminals, sockets — the kernel's answer, so a
    /// standard stream redirected to a regular file seeks like any other
    /// fd) and with `EINVAL` for unsupported `whence` values or a
    /// negative `SEEK_SET` offset.
    /// [`Self::seek`] for `IO#seek` and its relatives, with CRuby's
    /// errors: anything still buffered is flushed first
    /// (`flush_before_seek`, failing through `rb_sys_fail_on_write`), and
    /// a failed seek names `func` and the stream's path.
    pub fn seek_for(&mut self, offset: i64, whence: i32, store: &Store, func: &str) -> Result<u64> {
        self.flush(store)?;
        self.seek(offset, whence)
            .map_err(|e| self.errno_for(store, &e, func))
    }

    /// `IO#pos`. CRuby's `rb_io_tell` first gives back what the stream
    /// holds unread (`io_unread`: `lseek` back by its length and drop it),
    /// then subtracts whatever it could not give back from the fd's
    /// offset. The standard input keeps its pushback in its read buffer,
    /// so an `ungetc` at offset 0 — which cannot be sought back over —
    /// stays buffered and answers a negative position, as in CRuby.
    pub fn tell_for(&mut self, store: &Store, func: &str) -> Result<i64> {
        if let IoKind::Stdin = self.kind {
            if self.char_pending_len() > 0 && self.read_ahead_pending() {
                self.clear_char_pending();
            }
            let mut buf = stdin_buf();
            if let Ok(pos) = buf.seek(SeekFrom::Current(0)) {
                return Ok(pos as i64);
            }
            let fd = buf
                .get_mut()
                .seek(SeekFrom::Current(0))
                .map_err(|e| self.errno_for(store, &e, func))?;
            return Ok(fd as i64 - buf.buffer().len() as i64);
        }
        let pb = self.pushback_len() as i64;
        let pos = self.seek_for(0, 1, store, func)?;
        Ok((pos as i64 - pb).max(0))
    }

    pub fn seek(&mut self, offset: i64, whence: i32) -> std::io::Result<u64> {
        const EINVAL: i32 = 22;
        const ESPIPE: i32 = 29;
        const EINTR: i32 = 4;
        let seek_from = match whence {
            0 => {
                if offset < 0 {
                    return Err(std::io::Error::from_raw_os_error(EINVAL));
                }
                SeekFrom::Start(offset as u64)
            }
            1 => SeekFrom::Current(offset),
            2 => SeekFrom::End(offset),
            _ => return Err(std::io::Error::from_raw_os_error(EINVAL)),
        };
        // CRuby's `io_unread`, ahead of every `lseek` (`IO#seek`, `#pos=`
        // and `#pos` alike): giving back read-ahead bytes also drops the
        // read converter (`clear_codeconv`), and with it the characters
        // `ungetc` left converted. With nothing read ahead, they stay.
        if self.char_pending_len() > 0 && self.read_ahead_pending() {
            self.clear_char_pending();
        }
        match &mut self.kind {
            IoKind::File(file) => {
                // A pending write has to land before the offset moves,
                // or it would be written at the *new* position.
                if let Err(e) = file.drain_wbuf() {
                    return Err(match e {
                        DrainErr::Io(e) => e,
                        _ => std::io::Error::from_raw_os_error(EINTR),
                    });
                }
                Rc::get_mut(file).unwrap().reader.seek(seek_from)
            }
            // The shared read-ahead buffer makes the logical position
            // the fd's offset minus what it still holds; `IoReader`'s
            // seek folds that in and drops the buffer (CRuby's
            // `io_unread` ahead of the `lseek`).
            IoKind::Stdin => stdin_buf().seek(seek_from),
            // The process-wide write buffer has to reach the fd before
            // its offset moves, as a `File`'s does above.
            IoKind::Stdout | IoKind::Stderr => {
                let mut buf = match self.kind {
                    IoKind::Stdout => stdout_buf(),
                    _ => stderr_buf(),
                };
                if let Err(e) = buf.drain(&signal_pending) {
                    return Err(match e {
                        DrainErr::Io(e) => e,
                        _ => std::io::Error::from_raw_os_error(EINTR),
                    });
                }
                buf.get_mut().seek(seek_from)
            }
            IoKind::Closed(..) | IoKind::Uninit => Err(std::io::Error::from_raw_os_error(9)), // EBADF
            IoKind::Popen(_) => Err(std::io::Error::from_raw_os_error(ESPIPE)),
        }
    }

    pub fn isatty(&self) -> bool {
        match &self.kind {
            IoKind::Stdin => stdin_buf().get_ref().is_terminal(),
            IoKind::Stdout => stdout_buf().get_ref().is_terminal(),
            IoKind::Stderr => stderr_buf().get_ref().is_terminal(),
            // isatty(3) on the descriptor: a File may be a terminal
            // device (`File.open("/dev/tty")`, PTY's slave).
            // SAFETY: isatty only inspects the descriptor.
            IoKind::File(_) => self.fileno().is_ok_and(|fd| unsafe { libc::isatty(fd) } == 1),
            IoKind::Popen(_) | IoKind::Closed(..) | IoKind::Uninit => false,
        }
    }

    /// CRuby `IO#path` / `IO#to_path`. Returns the pseudo-path for the
    /// standard streams, the real filesystem path for file-backed IO (and
    /// raw-fd IO opened with an explicit `path:`), and `nil` for pipes,
    /// `popen`, raw fds without a path, and closed streams.
    pub fn path(&self) -> Option<String> {
        match &self.kind {
            IoKind::Stdin => Some("<STDIN>".to_string()),
            IoKind::Stdout => Some("<STDOUT>".to_string()),
            IoKind::Stderr => Some("<STDERR>".to_string()),
            IoKind::File(file) if file.has_path => Some(file.name.clone()),
            IoKind::Closed(p) => p.as_deref().cloned(),
            IoKind::Uninit => None,
            IoKind::File(_) | IoKind::Popen(_) => None,
        }
    }

    /// The exact path bytes + encoding as passed at open time, when the
    /// stream was opened from a path (`IO#path` preserves the argument's
    /// encoding — core/file/to_path_spec.rb).
    pub fn path_raw(&self) -> Option<&(Vec<u8>, crate::value::Encoding)> {
        match &self.kind {
            IoKind::File(file) if file.has_path => file.path_raw.as_ref(),
            _ => None,
        }
    }

    /// CRuby `IO#fsync` / `IO#fdatasync`. Flushes user-space buffers, then
    /// asks the kernel to flush to permanent storage. `data_only` selects
    /// `fdatasync(2)` (skip metadata) over `fsync(2)`. Returns `0` on
    /// success (matching CRuby), `IOError` on a closed stream.
    pub fn fsync(&mut self, data_only: bool, store: &Store) -> Result<i32> {
        self.flush(store)?;
        let fd = self.fileno()?;
        // `fdatasync(2)` is Linux/POSIX-realtime; macOS doesn't ship it
        // (the closest equivalent is `fcntl(fd, F_FULLFSYNC)`, which is
        // stronger than fsync). For build-portability on non-Linux hosts
        // we fall back to plain `fsync` — same semantics on the "skip
        // metadata flush" optimization is just not available.
        let ret = unsafe {
            if data_only {
                #[cfg(target_os = "linux")]
                {
                    libc::fdatasync(fd)
                }
                #[cfg(not(target_os = "linux"))]
                {
                    libc::fsync(fd)
                }
            } else {
                libc::fsync(fd)
            }
        };
        // CRuby's `rb_io_fdatasync` falls back to `rb_io_fsync` when
        // `fdatasync(2)` fails, so either failure is reported as fsync's.
        // SAFETY: fsync only inspects the descriptor.
        if ret == -1 && (!data_only || unsafe { libc::fsync(fd) } == -1) {
            let err = std::io::Error::last_os_error();
            return Err(self.errno_for(store, &err, "rb_io_fsync"));
        }
        Ok(0)
    }

    /// CRuby `IO#close_on_exec?`. Reads the `FD_CLOEXEC` flag via
    /// `fcntl(F_GETFD)`. `IOError` on a closed stream.
    pub fn close_on_exec(&self) -> Result<bool> {
        let fd = self.fileno()?;
        let flags = unsafe { libc::fcntl(fd, libc::F_GETFD) };
        if flags == -1 {
            let err = std::io::Error::last_os_error();
            return Err(MonorubyErr::ioerr(err.to_string()));
        }
        Ok(flags & libc::FD_CLOEXEC != 0)
    }

    /// CRuby `IO#close_on_exec=`. Sets/clears `FD_CLOEXEC` via
    /// `fcntl(F_GETFD)`/`fcntl(F_SETFD)`. `IOError` on a closed stream.
    pub fn set_close_on_exec(&self, value: bool) -> Result<()> {
        let fd = self.fileno()?;
        let flags = unsafe { libc::fcntl(fd, libc::F_GETFD) };
        if flags == -1 {
            let err = std::io::Error::last_os_error();
            return Err(MonorubyErr::ioerr(err.to_string()));
        }
        let new_flags = if value {
            flags | libc::FD_CLOEXEC
        } else {
            flags & !libc::FD_CLOEXEC
        };
        if unsafe { libc::fcntl(fd, libc::F_SETFD, new_flags) } == -1 {
            let err = std::io::Error::last_os_error();
            return Err(MonorubyErr::ioerr(err.to_string()));
        }
        Ok(())
    }

    /// Set the autoclose flag. No-op for the standard streams and a closed
    /// one, because their fd lifetime is not owned by this `IoInner`. Keeps
    /// the `OWNED_FDS` set in sync: enabling autoclose makes this descriptor
    /// the fd's owner, disabling it relinquishes ownership.
    pub fn set_autoclose(&self, value: bool) {
        if let IoKind::Popen(popen) = &self.kind {
            popen.autoclose.set(value);
            if let Some(fd) = popen.fd() {
                if value {
                    register_owned_fd(fd);
                } else {
                    unregister_owned_fd(fd);
                }
            }
        }
        if let IoKind::File(file) = &self.kind {
            if file.write_side {
                file.autoclose.set(value);
                return;
            }
            let prev = file.autoclose.get();
            if prev != value {
                file.autoclose.set(value);
                let fd = file.reader.get_ref().as_raw_fd();
                if value {
                    register_owned_fd(fd);
                } else {
                    unregister_owned_fd(fd);
                }
            }
        }
    }

    /// Read the autoclose flag. Always `true` for variants whose fd is owned
    /// elsewhere (stdio inherits the process fd).
    pub fn is_autoclose(&self) -> bool {
        match &self.kind {
            IoKind::File(file) => file.autoclose.get(),
            IoKind::Popen(popen) => popen.autoclose.get(),
            _ => true,
        }
    }
}

impl IoInner {
    /// The bytes of the stream's descriptor and its buffers. The standard
    /// streams' are the process's. A buffer that another thread is using
    /// (a write that blocks holds it) is left out.
    pub(super) fn memsize(&self) -> usize {
        fn size<T>(buf: &RefCell<T>, size: impl Fn(&T) -> usize) -> usize {
            buf.try_borrow().map_or(0, |buf| size(&buf))
        }
        fn unread(pushback: &RefCell<Vec<u8>>, cbuf: &RefCell<ReadChars>) -> usize {
            size(pushback, |bytes| bytes.capacity())
                + size(cbuf, |chars| {
                    chars.text.capacity() + chars.conv.as_ref().map_or(0, |conv| conv.memsize())
                })
        }
        match &self.kind {
            IoKind::File(file) => {
                std::mem::size_of::<FileDescriptor>()
                    + file.reader.memsize()
                    + if file.write_side {
                        0
                    } else {
                        size(&file.wbuf, |buf| buf.memsize())
                    }
                    + file.name.capacity()
                    + file.path_raw.as_ref().map_or(0, |(path, _)| path.capacity())
                    + unread(&file.pushback, &file.cbuf)
            }
            IoKind::Popen(popen) => {
                std::mem::size_of::<PopenDescriptor>()
                    + popen.reader.as_ref().map_or(0, |r| r.memsize())
                    + popen
                        .writer
                        .as_ref()
                        .map_or(0, |w| size(&w.wbuf, |buf| buf.memsize()))
                    + unread(&popen.pushback, &popen.cbuf)
            }
            IoKind::Closed(Some(name)) => std::mem::size_of::<String>() + name.capacity(),
            IoKind::Stdin | IoKind::Stdout | IoKind::Stderr => 0,
            IoKind::Closed(None) | IoKind::Uninit => 0,
        }
    }
}
