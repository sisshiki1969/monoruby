//! monoruby's own IO buffering.
//!
//! Ruby IO deliberately does **not** use Rust's buffering types
//! (`std::io::BufReader`, the `LineWriter` inside `std::io::Stdout`) nor
//! the `std::io::{stdin, stdout, stderr}` handles, because their policy
//! is not Ruby's:
//!
//! * `std::io::Stdout` is line buffered, so it flushes at every newline
//!   even when stdout is a file. CRuby buffers fully there and only
//!   writes at capacity, `#flush`, `#close`, or exit.
//! * `std::io::Stderr` is unbuffered with no way to turn buffering on.
//! * Neither honours `IO#sync=`, and neither exposes how much is
//!   buffered — which the IO builtins need in order to skip
//!   an fd-readiness park when a read can already be satisfied.
//!
//! The buffers here are monoruby's own and implement CRuby's policy
//! (`io_binwrite` in CRuby's io.c): a write goes straight to the fd when
//! the stream is `sync` or is a TTY (CRuby's `FMODE_SYNC | FMODE_TTY`),
//! and is otherwise accumulated up to [`IO_BUF_CAPA`].
//!
//! The std `Read` / `BufRead` / `Seek` *traits* are implemented so the
//! signal-aware helpers in the parent module stay generic; none of std's
//! buffering *types* are involved.

use std::io::{BufRead, Read, Seek, SeekFrom, Write};
use std::mem::ManuallyDrop;
use std::os::fd::{AsRawFd, FromRawFd, RawFd};

use super::writeconv::WriteConv;

/// Capacity of both the read and the write buffer. Matches CRuby's
/// `IO_WBUF_CAPA_MIN`.
pub(crate) const IO_BUF_CAPA: usize = 8192;

// ---------------------------------------------------------------------
// standard descriptors
// ---------------------------------------------------------------------

/// One of the process's standard descriptors (0/1/2), used *instead of*
/// `std::io::{stdin, stdout, stderr}` so that no buffering happens
/// outside monoruby's own.
///
/// The fd is borrowed: the `File` is wrapped in `ManuallyDrop`, so
/// dropping this never closes a standard descriptor.
pub(crate) struct StdFd(ManuallyDrop<std::fs::File>);

impl StdFd {
    /// # Safety-relevant invariant
    /// `fd` must be one of the process's standard descriptors, which stay
    /// open for its whole lifetime.
    pub(crate) fn new(fd: RawFd) -> Self {
        // SAFETY: fd 0/1/2 are open for the process's lifetime, and the
        // `File` never closes them (`ManuallyDrop`, no `Drop` impl below).
        Self(ManuallyDrop::new(unsafe { std::fs::File::from_raw_fd(fd) }))
    }

    pub(crate) fn is_terminal(&self) -> bool {
        use std::io::IsTerminal;
        self.0.is_terminal()
    }
}

impl std::fmt::Debug for StdFd {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        write!(f, "StdFd({})", self.0.as_raw_fd())
    }
}

impl AsRawFd for StdFd {
    fn as_raw_fd(&self) -> RawFd {
        self.0.as_raw_fd()
    }
}

impl Read for StdFd {
    fn read(&mut self, buf: &mut [u8]) -> std::io::Result<usize> {
        (&*self.0).read(buf)
    }
}

impl Seek for StdFd {
    /// `lseek(2)` on the descriptor itself: a standard stream redirected
    /// to a regular file seeks like any other fd, and one on a pipe or a
    /// terminal answers `ESPIPE` from the kernel.
    fn seek(&mut self, pos: SeekFrom) -> std::io::Result<u64> {
        (&*self.0).seek(pos)
    }
}

impl Write for StdFd {
    fn write(&mut self, buf: &[u8]) -> std::io::Result<usize> {
        (&*self.0).write(buf)
    }
    fn flush(&mut self) -> std::io::Result<()> {
        // Nothing is held back below this point: the bytes are already in
        // the kernel.
        Ok(())
    }
}

// ---------------------------------------------------------------------
// reads and writes a fiber scheduler does
// ---------------------------------------------------------------------
//
// In a non-blocking fiber whose scheduler defines `io_read` / `io_write`,
// CRuby hands every `read(2)` and `write(2)` of a stream to the scheduler
// (`rb_io_read_memory`, `rb_io_write_memory`). The scheduler is Ruby and
// the places that would make the system call are deep inside an operation
// that holds the stream, so they do not call it themselves:
//
// * a read with nothing fed to it notes how much it wanted and reports
//   `WouldBlock`, which every operation already survives (what it has
//   read so far is kept for the retry). The caller
//   (`builtins::io::blocking_io_region`) asks the scheduler, feeds the
//   bytes it answered and runs the operation again;
// * a write is taken as written and its bytes are queued, a chunk per
//   `write(2)`. The caller hands the chunks to the scheduler once the
//   operation is through, so the stream's own buffer is never left with
//   bytes a second fiber could send again.
//
// The state lives for one run of the operation: `sched_begin` to
// `sched_end`, with no Ruby in between.

/// What the scheduler answered to the read a stream asked for.
pub(crate) enum Fed {
    /// The bytes read; none at the end of the stream.
    Data(Vec<u8>),
    /// The read failed with this `errno`.
    Fail(i32),
}

/// What an operation left for its caller ([`sched_end`]).
#[derive(Default)]
pub(crate) struct SchedDone {
    /// The size of the read the operation stopped at, with `WouldBlock`.
    pub(crate) asked: Option<usize>,
    /// Bytes that were fed and not read.
    pub(crate) unread: Vec<u8>,
    /// The writes the operation made, in order.
    pub(crate) outbox: Vec<Vec<u8>>,
    /// The operation stopped, with `WouldBlock`, at a write that was
    /// only asked about ([`sched_probe_writes`]).
    pub(crate) write_asked: bool,
}

#[derive(Default)]
struct SchedState {
    asked: Option<usize>,
    fed: Option<Fed>,
    outbox: Vec<Vec<u8>>,
    write_asked: bool,
}

thread_local! {
    /// Bit 0: reads are the scheduler's; bit 1: writes are; bit 2: a
    /// write is not made, the operation stops at it.
    static SCHED_HOOKS: std::cell::Cell<u8> = const { std::cell::Cell::new(0) };
    static SCHED_STATE: std::cell::RefCell<SchedState> =
        std::cell::RefCell::new(SchedState::default());
}

const SCHED_READ: u8 = 1;
const SCHED_WRITE: u8 = 2;
const SCHED_ASK_WRITE: u8 = 4;

/// The operation that follows on this thread reads and / or writes
/// through a fiber scheduler; `fed` answers the read its last run asked
/// for.
pub(crate) fn sched_begin(read: bool, write: bool, fed: Option<Fed>) {
    SCHED_HOOKS.set(if read { SCHED_READ } else { 0 } | if write { SCHED_WRITE } else { 0 });
    SCHED_STATE.with_borrow_mut(|st| {
        st.asked = None;
        st.fed = fed;
    });
}

/// After [`sched_begin`]: the first `write(2)` the operation comes to is
/// not made. The operation stops there with `WouldBlock`, nothing
/// written, and [`SchedDone::write_asked`] says so: for a caller that
/// has something to do before the first write of a stream, the way a
/// read that is the scheduler's stops before it.
#[cold]
pub(crate) fn sched_probe_writes() {
    SCHED_HOOKS.set(SCHED_HOOKS.get() | SCHED_WRITE | SCHED_ASK_WRITE);
}

/// The operation is through, or stopped.
pub(crate) fn sched_end() -> SchedDone {
    SCHED_HOOKS.set(0);
    SCHED_STATE.with_borrow_mut(|st| SchedDone {
        asked: st.asked.take(),
        unread: match st.fed.take() {
            Some(Fed::Data(rest)) => rest,
            _ => vec![],
        },
        outbox: std::mem::take(&mut st.outbox),
        write_asked: std::mem::take(&mut st.write_asked),
    })
}

// ---------------------------------------------------------------------
// what an operation that stopped with `WouldBlock` was at
// ---------------------------------------------------------------------
//
// The wait that follows can go on with the system calls of some
// operations by itself, without the GVL (`scheduler::native::Continuation`,
// `builtins::io::unlocked`). The place that stops is deep inside the
// operation, so it leaves a note for the wait, as a read for a fiber
// scheduler does.

/// What the operation that just stopped with `WouldBlock` was at.
#[derive(Clone, Copy, PartialEq, Eq, Debug, Default)]
pub(crate) enum WaitHint {
    /// Nothing the wait can go on with.
    #[default]
    None,
    /// A read that takes this many more bytes of the stream, or all there
    /// are to its end (`usize::MAX`), whatever they are.
    Read(usize),
    /// The write of the rest of the caller's bytes straight to the
    /// descriptor, with nothing buffered ahead of them.
    Write,
}

thread_local! {
    static WAIT_HINT: std::cell::Cell<WaitHint> = const { std::cell::Cell::new(WaitHint::None) };
}

#[inline]
fn set_wait_hint(hint: WaitHint) {
    WAIT_HINT.set(hint);
}

/// What the operation that just ran left as its note, which is taken.
/// Called before a run as well, so that a run finds no note of another.
#[inline]
pub(crate) fn take_wait_hint() -> WaitHint {
    WAIT_HINT.replace(WaitHint::None)
}

/// A read stopped with `WouldBlock` short of `rest` bytes.
#[cold]
pub(crate) fn read_stopped_short_of(rest: usize) {
    set_wait_hint(WaitHint::Read(rest));
}

/// The read that comes next on this thread ends as `fed` says: the end
/// of the stream, or an error, that a read made during the wait met
/// (`builtins::io::unlocked`). [`sched_end`] after the operation.
#[cold]
pub(crate) fn feed_next_read(fed: Fed) {
    sched_begin(true, false, Some(fed));
}

/// One `read(2)` of a stream, which is the scheduler's where reads are.
#[inline]
pub(crate) fn raw_read(inner: &mut impl Read, out: &mut [u8]) -> std::io::Result<usize> {
    if SCHED_HOOKS.get() & SCHED_READ != 0 && !out.is_empty() {
        return sched_read(out);
    }
    inner.read(out)
}

#[cold]
fn sched_read(out: &mut [u8]) -> std::io::Result<usize> {
    SCHED_STATE.with_borrow_mut(|st| match st.fed.take() {
        Some(Fed::Data(mut data)) => {
            let n = data.len().min(out.len());
            out[..n].copy_from_slice(&data[..n]);
            if n < data.len() {
                data.drain(..n);
                st.fed = Some(Fed::Data(data));
            }
            Ok(n)
        }
        Some(Fed::Fail(errno)) => Err(std::io::Error::from_raw_os_error(errno)),
        None => {
            st.asked = Some(out.len());
            Err(std::io::ErrorKind::WouldBlock.into())
        }
    })
}

/// Whether the `write(2)` that would come next is not the stream's own
/// to make ([`sched_queue`] says what becomes of it).
#[inline]
pub(crate) fn sched_writes() -> bool {
    SCHED_HOOKS.get() & SCHED_WRITE != 0
}

/// The `write(2)` of `data` where [`sched_writes`]: the scheduler's, so
/// the bytes are queued and count as written in full (`true`), or one
/// that is not made, the operation stopping here with `WouldBlock`
/// ([`sched_probe_writes`]).
#[cold]
fn sched_queue(data: &[u8]) -> bool {
    if SCHED_HOOKS.get() & SCHED_ASK_WRITE != 0 {
        SCHED_STATE.with_borrow_mut(|st| st.write_asked = true);
        return false;
    }
    if !data.is_empty() {
        SCHED_STATE.with_borrow_mut(|st| st.outbox.push(data.to_vec()));
    }
    true
}

/// A stream read by [`raw_read`]: for a read that goes around the buffer
/// of an [`IoReader`] (`sysread`).
pub(crate) struct RawRead<'a, T>(pub(crate) &'a mut T);

impl<T: Read> Read for RawRead<'_, T> {
    fn read(&mut self, out: &mut [u8]) -> std::io::Result<usize> {
        raw_read(self.0, out)
    }
}

/// The most one `read(2)` is asked for (Linux reads no more at a time,
/// and macOS refuses a count above `INT_MAX`).
const READ_MAX: usize = 0x7fff_f000;

/// One `read(2)` of at most `want` bytes of a stream, appended to `out`,
/// which is the scheduler's where reads are.
///
/// The bytes go straight into `out`'s spare capacity: a result that is
/// megabytes long is not zeroed first, only to be overwritten (#3302).
/// `T`'s own `read` is that one system call for every stream there is
/// (a file, a pipe to a child, a standard stream).
#[inline]
pub(crate) fn raw_read_onto(
    inner: &mut impl AsRawFd,
    out: &mut Vec<u8>,
    want: usize,
) -> std::io::Result<usize> {
    if SCHED_HOOKS.get() & SCHED_READ != 0 && want != 0 {
        return sched_read_onto(out, want);
    }
    let want = want.min(READ_MAX);
    out.reserve(want);
    // SAFETY: `reserve` made room for `want` bytes past `out`'s length,
    // and read(2) writes within the count it is given.
    let n = unsafe {
        libc::read(
            inner.as_raw_fd(),
            out.spare_capacity_mut().as_mut_ptr().cast(),
            want,
        )
    };
    if n < 0 {
        return Err(std::io::Error::last_os_error());
    }
    // SAFETY: read(2) has filled the next `n` bytes.
    unsafe { out.set_len(out.len() + n as usize) };
    Ok(n as usize)
}

#[cold]
fn sched_read_onto(out: &mut Vec<u8>, want: usize) -> std::io::Result<usize> {
    SCHED_STATE.with_borrow_mut(|st| match st.fed.take() {
        Some(Fed::Data(mut data)) => {
            let n = data.len().min(want);
            out.extend_from_slice(&data[..n]);
            if n < data.len() {
                data.drain(..n);
                st.fed = Some(Fed::Data(data));
            }
            Ok(n)
        }
        Some(Fed::Fail(errno)) => Err(std::io::Error::from_raw_os_error(errno)),
        None => {
            st.asked = Some(want);
            Err(std::io::ErrorKind::WouldBlock.into())
        }
    })
}

/// A stream whose reads can be appended to a `Vec` ([`raw_read_onto`]),
/// and which can tell how much of a regular file is left to read.
pub(crate) trait ReadOnto {
    /// One read of at most `want` bytes, appended to `out`.
    fn read_onto(&mut self, out: &mut Vec<u8>, want: usize) -> std::io::Result<usize>;

    /// The descriptor the stream reads.
    fn read_fd(&self) -> RawFd;

    /// The bytes between the descriptor's position and the end of the
    /// file, when it is a regular file: CRuby's `remain_size`. A guess
    /// (the file may grow, and one of `/proc` says 0), for sizing the
    /// result of a read to the end.
    fn rest_of_file(&self) -> Option<usize> {
        let fd = self.read_fd();
        // SAFETY: `fstat` fills the struct it is handed, and `lseek`
        // with a zero offset from the current position moves nothing.
        unsafe {
            let mut st: libc::stat = std::mem::zeroed();
            if libc::fstat(fd, &mut st) != 0 || st.st_mode & libc::S_IFMT != libc::S_IFREG {
                return None;
            }
            let pos = libc::lseek(fd, 0, libc::SEEK_CUR);
            if pos < 0 {
                return None;
            }
            usize::try_from((st.st_size as i64).saturating_sub(pos as i64)).ok()
        }
    }
}

impl<T: AsRawFd> ReadOnto for RawRead<'_, T> {
    fn read_onto(&mut self, out: &mut Vec<u8>, want: usize) -> std::io::Result<usize> {
        raw_read_onto(self.0, out, want)
    }

    fn read_fd(&self) -> RawFd {
        self.0.as_raw_fd()
    }
}

impl<T: Read + AsRawFd> ReadOnto for IoReader<T> {
    fn read_onto(&mut self, out: &mut Vec<u8>, want: usize) -> std::io::Result<usize> {
        // As `Read::read`: around the buffer when it is empty and the
        // request is at least as large.
        if self.pos == self.cap && want >= self.buf.len() {
            self.discard_buffer();
            return raw_read_onto(&mut self.inner, out, want);
        }
        let n = {
            let avail = self.fill_buf()?;
            let n = avail.len().min(want);
            out.extend_from_slice(&avail[..n]);
            n
        };
        self.consume(n);
        Ok(n)
    }

    fn read_fd(&self) -> RawFd {
        self.inner.as_raw_fd()
    }
}

// ---------------------------------------------------------------------
// read side
// ---------------------------------------------------------------------

/// Refill-on-demand read buffer.
pub(crate) struct IoReader<T> {
    inner: T,
    buf: Box<[u8]>,
    /// `buf[pos..cap]` has been read from the fd but not yet consumed.
    pos: usize,
    cap: usize,
}

impl<T: std::fmt::Debug> std::fmt::Debug for IoReader<T> {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        f.debug_struct("IoReader")
            .field("inner", &self.inner)
            .field("buffered", &(self.cap - self.pos))
            .finish()
    }
}

impl<T> IoReader<T> {
    /// The bytes of the buffer.
    pub(in crate::value) fn memsize(&self) -> usize {
        self.buf.len()
    }

    pub(crate) fn new(inner: T) -> Self {
        Self {
            inner,
            buf: vec![0u8; IO_BUF_CAPA].into_boxed_slice(),
            pos: 0,
            cap: 0,
        }
    }

    /// Bytes read from the fd but not yet consumed.
    pub(crate) fn buffer(&self) -> &[u8] {
        &self.buf[self.pos..self.cap]
    }

    pub(crate) fn get_ref(&self) -> &T {
        &self.inner
    }

    /// Drop `n` buffered bytes (at most what is buffered), as if read.
    pub(crate) fn consume_buffered(&mut self, n: usize) {
        self.pos = (self.pos + n).min(self.cap);
    }

    pub(crate) fn get_mut(&mut self) -> &mut T {
        &mut self.inner
    }

    pub(crate) fn into_inner(self) -> T {
        self.inner
    }

    /// Put `bytes` back in front of what is buffered, so the next read
    /// returns them first: CRuby's `io_ungetbyte` into the IO's `rbuf`.
    /// They count as read-ahead, so the logical position moves back by
    /// their length.
    pub(crate) fn unread(&mut self, bytes: &[u8]) {
        if bytes.len() <= self.pos {
            self.pos -= bytes.len();
            self.buf[self.pos..self.pos + bytes.len()].copy_from_slice(bytes);
            return;
        }
        let mut grown = Vec::with_capacity((bytes.len() + self.cap - self.pos).max(IO_BUF_CAPA));
        grown.extend_from_slice(bytes);
        grown.extend_from_slice(&self.buf[self.pos..self.cap]);
        self.cap = grown.len();
        self.pos = 0;
        grown.resize(grown.capacity().max(IO_BUF_CAPA), 0);
        self.buf = grown.into_boxed_slice();
    }

    /// Read straight from the fd into `out`, past the (empty) buffer:
    /// CRuby's `io_getpartial` with nothing in `rbuf` reads at most the
    /// requested length into the result, leaving the rest in the kernel.
    pub(crate) fn read_unbuffered(&mut self, out: &mut [u8]) -> std::io::Result<usize>
    where
        T: Read,
    {
        debug_assert!(self.pos == self.cap);
        self.discard_buffer();
        raw_read(&mut self.inner, out)
    }

    fn discard_buffer(&mut self) {
        self.pos = 0;
        self.cap = 0;
    }
}

impl<T: Read> Read for IoReader<T> {
    fn read(&mut self, out: &mut [u8]) -> std::io::Result<usize> {
        // With nothing buffered and a request at least as large as the
        // buffer, read straight into the caller's slice: buffering here
        // would only add a copy.
        if self.pos == self.cap && out.len() >= self.buf.len() {
            self.discard_buffer();
            return raw_read(&mut self.inner, out);
        }
        let n = {
            let avail = self.fill_buf()?;
            let n = avail.len().min(out.len());
            out[..n].copy_from_slice(&avail[..n]);
            n
        };
        self.consume(n);
        Ok(n)
    }
}

impl<T: Read> std::io::BufRead for IoReader<T> {
    fn fill_buf(&mut self) -> std::io::Result<&[u8]> {
        if self.pos >= self.cap {
            // The buffer is spent, so refilling cannot lose anything. On
            // error `pos`/`cap` are left as they are (both meaning
            // "empty"), so a retry simply reads again.
            self.cap = raw_read(&mut self.inner, &mut self.buf)?;
            self.pos = 0;
        }
        Ok(&self.buf[self.pos..self.cap])
    }

    fn consume(&mut self, n: usize) {
        self.pos = (self.pos + n).min(self.cap);
    }
}

impl<T: Seek> Seek for IoReader<T> {
    /// Seeking is relative to the *logical* position — the one Ruby sees —
    /// which is behind the fd's position by however much is still sitting
    /// in the buffer. A relative seek therefore folds that remainder in,
    /// and every seek drops the buffer.
    ///
    /// `seek(SeekFrom::Current(0))` is consequently both "report the
    /// logical position" and "rewind the fd to it", which is what the
    /// unbuffered read/write paths rely on before touching the fd
    /// directly.
    fn seek(&mut self, pos: SeekFrom) -> std::io::Result<u64> {
        let result = if let SeekFrom::Current(n) = pos {
            let remainder = (self.cap - self.pos) as i64;
            match n.checked_sub(remainder) {
                Some(offset) => self.inner.seek(SeekFrom::Current(offset))?,
                None => {
                    // `n - remainder` overflowed: undo the read-ahead
                    // first, then apply `n` from there.
                    self.inner.seek(SeekFrom::Current(-remainder))?;
                    self.discard_buffer();
                    self.inner.seek(SeekFrom::Current(n))?
                }
            }
        } else {
            self.inner.seek(pos)?
        };
        self.discard_buffer();
        Ok(result)
    }
}

// ---------------------------------------------------------------------
// write side
// ---------------------------------------------------------------------

/// Why a buffer drain stopped early. Bytes already accepted by the kernel
/// have been removed from the buffer, so a retry resumes exactly where it
/// left off and never duplicates output.
pub(crate) enum DrainErr {
    /// A signal is pending: the caller must unwind to a VM poll point (to
    /// run the Ruby handler) and retry.
    Signal,
    /// `EAGAIN` on an fd the IO builtins put in non-blocking
    /// mode: the caller parks until the fd is writable, then retries.
    WouldBlock,
    Io(std::io::Error),
}

/// Write buffer implementing CRuby's `io_binwrite` policy.
///
/// Holds no sink: a `File` opened `"r+"` is read *and* written through
/// the same descriptor, which the read buffer already owns, so the sink
/// is supplied per call.
pub(crate) struct WriteBuf {
    buf: Vec<u8>,
    /// `IO#sync`. When set, every write reaches the fd before returning.
    sync: bool,
    /// Whether the stream is a TTY. CRuby writes through on a TTY exactly
    /// as it does for `sync` (`FMODE_SYNC | FMODE_TTY` in `io_binwrite`),
    /// so a prompt without a trailing newline still appears.
    tty: bool,
    /// The write converter, once a write has gone through it.
    conv: Option<Box<WriteConv>>,
}

impl WriteBuf {
    /// The bytes of the buffer, and of the converter in front of it.
    pub(in crate::value) fn memsize(&self) -> usize {
        self.buf.capacity() + self.conv.as_ref().map_or(0, |_| std::mem::size_of::<WriteConv>())
    }
}

impl std::fmt::Debug for WriteBuf {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        f.debug_struct("WriteBuf")
            .field("buffered", &self.buf.len())
            .field("sync", &self.sync)
            .field("tty", &self.tty)
            .finish()
    }
}

impl WriteBuf {
    pub(crate) fn new(sync: bool, tty: bool) -> Self {
        Self {
            buf: Vec::new(),
            sync,
            tty,
            conv: None,
        }
    }

    /// The state of the write converter; a fresh one before the first
    /// converted write.
    pub(crate) fn conversion(&self) -> WriteConv {
        self.conv.as_deref().cloned().unwrap_or_default()
    }

    pub(crate) fn set_conversion(&mut self, conv: WriteConv) {
        self.conv = Some(Box::new(conv));
    }

    /// CRuby's `finish_writeconv`: the converter goes, and what it owes
    /// is buffered behind the text written so far.
    pub(crate) fn end_conversion(&mut self) {
        if let Some(conv) = self.conv.take() {
            self.buf.extend_from_slice(&conv.end);
        }
    }

    /// Drop what is buffered (a close that could not write it).
    pub(crate) fn discard(&mut self) {
        self.buf.clear();
        self.conv = None;
    }

    pub(crate) fn sync(&self) -> bool {
        self.sync
    }

    pub(crate) fn set_sync(&mut self, sync: bool) {
        self.sync = sync;
    }

    /// Bytes accepted from Ruby but not yet handed to the kernel.
    pub(crate) fn buffered_len(&self) -> usize {
        self.buf.len()
    }

    /// Whether writes bypass the buffer entirely.
    pub(crate) fn writes_through(&self) -> bool {
        self.sync || self.tty
    }

    /// Hand the buffer to the kernel, `write(2)` at a time.
    ///
    /// `signal_pending` is polled before every kernel entry: a signal that
    /// arrived while we were in userspace sets no `EINTR`, and entering a
    /// blocking write with it already pending would block unkillably.
    pub(crate) fn drain(
        &mut self,
        sink: &mut impl Write,
        signal_pending: &dyn Fn() -> bool,
    ) -> std::result::Result<(), DrainErr> {
        let mut written = 0usize;
        let res = loop {
            if written >= self.buf.len() {
                break Ok(());
            }
            if signal_pending() {
                break Err(DrainErr::Signal);
            }
            if sched_writes() {
                if !sched_queue(&self.buf[written..]) {
                    break Err(DrainErr::WouldBlock);
                }
                written = self.buf.len();
                continue;
            }
            match sink.write(&self.buf[written..]) {
                Ok(0) => break Err(DrainErr::Io(std::io::Error::other("write returned 0"))),
                Ok(n) => written += n,
                Err(e) if e.kind() == std::io::ErrorKind::Interrupted => {
                    // A bare EINTR with no Ruby-visible signal pending is
                    // just a restart; anything else has to reach a poll
                    // point.
                    if signal_pending() {
                        break Err(DrainErr::Signal);
                    }
                }
                Err(e) if e.kind() == std::io::ErrorKind::WouldBlock => {
                    break Err(DrainErr::WouldBlock);
                }
                Err(e) => break Err(DrainErr::Io(e)),
            }
        };
        // Drop exactly what the kernel took, whichever way the loop ended,
        // so a retry neither duplicates nor loses bytes.
        self.buf.drain(..written);
        res
    }

    /// Accept `data[*progress..]` per this stream's policy.
    ///
    /// A write-through stream (`sync`, or a TTY) never touches the buffer:
    /// CRuby's `io_binwrite` hands the bytes straight to `write(2)`, so a
    /// failure leaves nothing behind for a later `#flush` or `#close` to
    /// re-raise — which is what a broken pipe depends on.
    ///
    /// Otherwise the bytes are accumulated, *unless* they would not fit
    /// alongside what is already buffered: then the buffer is drained and
    /// the data goes straight to the kernel, exactly as CRuby does
    /// (`fptr->wbuf.capa <= fptr->wbuf.len + len`). Copying a 64 KiB
    /// write through an 8 KiB buffer would cost more than it saves.
    ///
    /// `*progress` records what has been accepted — bytes copied into the
    /// buffer, or bytes the kernel took — so a restart after a signal or
    /// an `EAGAIN` park resumes exactly where it stopped and never
    /// duplicates output.
    pub(crate) fn write(
        &mut self,
        sink: &mut impl Write,
        data: &[u8],
        progress: &mut usize,
        signal_pending: &dyn Fn() -> bool,
    ) -> std::result::Result<(), DrainErr> {
        if !self.writes_through() && self.buf.len() + (data.len() - *progress) < IO_BUF_CAPA {
            self.buf.extend_from_slice(&data[*progress..]);
            *progress = data.len();
            return Ok(());
        }
        // Anything a previous buffered phase left behind goes first, or
        // the output would be reordered.
        self.drain(sink, signal_pending)?;
        write_direct(sink, data, progress, signal_pending)
    }
}

/// `write(2)` until `data[*progress..]` is gone, polling `signal_pending`
/// before every kernel entry (a signal delivered while we were in
/// userspace sets no `EINTR`, and entering a blocking write with it
/// already pending would block unkillably).
fn write_direct(
    sink: &mut impl Write,
    data: &[u8],
    progress: &mut usize,
    signal_pending: &dyn Fn() -> bool,
) -> std::result::Result<(), DrainErr> {
    while *progress < data.len() {
        if signal_pending() {
            return Err(DrainErr::Signal);
        }
        if sched_writes() {
            if !sched_queue(&data[*progress..]) {
                return Err(DrainErr::WouldBlock);
            }
            *progress = data.len();
            continue;
        }
        match sink.write(&data[*progress..]) {
            Ok(0) => return Err(DrainErr::Io(std::io::Error::other("write returned 0"))),
            Ok(n) => *progress += n,
            Err(e) if e.kind() == std::io::ErrorKind::Interrupted => {
                // A bare EINTR with no Ruby-visible signal pending is just
                // a restart; anything else has to reach a poll point.
                if signal_pending() {
                    return Err(DrainErr::Signal);
                }
            }
            Err(e) if e.kind() == std::io::ErrorKind::WouldBlock => {
                // What is left is the caller's own bytes, with nothing of
                // the buffer ahead of them: the wait can write them.
                set_wait_hint(WaitHint::Write);
                return Err(DrainErr::WouldBlock);
            }
            Err(e) => return Err(DrainErr::Io(e)),
        }
    }
    Ok(())
}

/// A [`WriteBuf`] paired with the sink it owns — the standard
/// streams, which are write-only.
pub(crate) struct IoWriter<T> {
    inner: T,
    buf: WriteBuf,
}

impl<T: std::fmt::Debug> std::fmt::Debug for IoWriter<T> {
    fn fmt(&self, f: &mut std::fmt::Formatter) -> std::fmt::Result {
        f.debug_struct("IoWriter")
            .field("inner", &self.inner)
            .field("buf", &self.buf)
            .finish()
    }
}

impl<T> IoWriter<T> {
    pub(crate) fn new(inner: T, sync: bool, tty: bool) -> Self {
        Self {
            inner,
            buf: WriteBuf::new(sync, tty),
        }
    }

    pub(crate) fn sync(&self) -> bool {
        self.buf.sync()
    }

    pub(crate) fn set_sync(&mut self, sync: bool) {
        self.buf.set_sync(sync);
    }

    /// Bytes accepted from Ruby but not yet handed to the kernel.
    pub(crate) fn buffered_len(&self) -> usize {
        self.buf.buffered_len()
    }

    pub(crate) fn get_ref(&self) -> &T {
        &self.inner
    }

    pub(crate) fn get_mut(&mut self) -> &mut T {
        &mut self.inner
    }

    pub(crate) fn write_buf(&mut self) -> &mut WriteBuf {
        &mut self.buf
    }
}

impl<T: Write> IoWriter<T> {
    pub(crate) fn drain(
        &mut self,
        signal_pending: &dyn Fn() -> bool,
    ) -> std::result::Result<(), DrainErr> {
        self.buf.drain(&mut self.inner, signal_pending)
    }

    pub(crate) fn write(
        &mut self,
        data: &[u8],
        progress: &mut usize,
        signal_pending: &dyn Fn() -> bool,
    ) -> std::result::Result<(), DrainErr> {
        self.buf
            .write(&mut self.inner, data, progress, signal_pending)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Sink that records everything written and can be told to fail the
    /// next `write` with a chosen error, or to accept only `chunk` bytes
    /// at a time (short writes, as a pipe does).
    #[derive(Default, Debug)]
    struct MockSink {
        written: Vec<u8>,
        chunk: Option<usize>,
        fail_with: Vec<std::io::ErrorKind>,
        calls: usize,
    }

    impl Write for MockSink {
        fn write(&mut self, buf: &[u8]) -> std::io::Result<usize> {
            self.calls += 1;
            if !self.fail_with.is_empty() {
                return Err(self.fail_with.remove(0).into());
            }
            let n = self.chunk.map_or(buf.len(), |c| c.min(buf.len()));
            self.written.extend_from_slice(&buf[..n]);
            Ok(n)
        }
        fn flush(&mut self) -> std::io::Result<()> {
            Ok(())
        }
    }

    fn never() -> impl Fn() -> bool {
        || false
    }

    fn write_all(w: &mut WriteBuf, sink: &mut MockSink, data: &[u8]) {
        let mut progress = 0;
        w.write(sink, data, &mut progress, &never()).ok().unwrap();
        assert_eq!(progress, data.len());
    }

    // ---------------------------------------------------------------
    // write side
    // ---------------------------------------------------------------

    #[test]
    fn buffered_write_holds_until_capacity() {
        let mut w = WriteBuf::new(false, false);
        let mut sink = MockSink::default();
        write_all(&mut w, &mut sink, b"hello");
        // Nothing reaches the sink yet.
        assert_eq!(w.buffered_len(), 5);
        assert!(sink.written.is_empty());
        w.drain(&mut sink, &never()).ok().unwrap();
        assert_eq!(sink.written, b"hello");
        assert_eq!(w.buffered_len(), 0);
    }

    #[test]
    fn buffered_write_spills_at_capacity() {
        let mut w = WriteBuf::new(false, false);
        let mut sink = MockSink::default();
        // Just under capacity stays buffered...
        let small = vec![b'a'; IO_BUF_CAPA - 1];
        write_all(&mut w, &mut sink, &small);
        assert!(sink.written.is_empty());
        // ...and the byte that would fill it pushes everything out.
        write_all(&mut w, &mut sink, b"b");
        assert_eq!(sink.written.len(), IO_BUF_CAPA);
        assert_eq!(w.buffered_len(), 0);
    }

    #[test]
    fn write_larger_than_buffer_goes_direct() {
        let mut w = WriteBuf::new(false, false);
        let mut sink = MockSink::default();
        write_all(&mut w, &mut sink, b"pending");
        let big = vec![b'z'; IO_BUF_CAPA * 2];
        write_all(&mut w, &mut sink, &big);
        // The buffered prefix is flushed first, so ordering holds, and
        // the large write is not copied through the buffer.
        assert_eq!(&sink.written[..7], b"pending");
        assert_eq!(sink.written.len(), 7 + big.len());
        assert_eq!(w.buffered_len(), 0);
    }

    #[test]
    fn sync_and_tty_write_through() {
        for (sync, tty) in [(true, false), (false, true)] {
            let mut w = WriteBuf::new(sync, tty);
            assert!(w.writes_through());
            let mut sink = MockSink::default();
            write_all(&mut w, &mut sink, b"now");
            assert_eq!(sink.written, b"now");
            assert_eq!(w.buffered_len(), 0);
        }
    }

    #[test]
    fn set_sync_flushes_the_buffered_prefix_on_the_next_write() {
        let mut w = WriteBuf::new(false, false);
        let mut sink = MockSink::default();
        write_all(&mut w, &mut sink, b"buffered");
        assert!(!w.sync());
        w.set_sync(true);
        assert!(w.sync());
        write_all(&mut w, &mut sink, b"-through");
        assert_eq!(sink.written, b"buffered-through");
    }

    #[test]
    fn short_writes_are_retried_until_everything_is_out() {
        let mut w = WriteBuf::new(true, false);
        let mut sink = MockSink {
            chunk: Some(3),
            ..Default::default()
        };
        write_all(&mut w, &mut sink, b"0123456789");
        assert_eq!(sink.written, b"0123456789");
        assert!(sink.calls >= 4);
    }

    #[test]
    fn bare_eintr_is_retried() {
        let mut w = WriteBuf::new(false, false);
        let mut sink = MockSink {
            fail_with: vec![std::io::ErrorKind::Interrupted],
            ..Default::default()
        };
        write_all(&mut w, &mut sink, b"x");
        // No signal is pending, so the EINTR is just a restart.
        w.drain(&mut sink, &never()).ok().unwrap();
        assert_eq!(sink.written, b"x");
    }

    #[test]
    fn a_pending_signal_stops_the_drain_and_keeps_the_rest() {
        let mut w = WriteBuf::new(false, false);
        let mut sink = MockSink {
            chunk: Some(2),
            ..Default::default()
        };
        write_all(&mut w, &mut sink, b"abcdef");
        // Signal pending from the start: nothing is written, everything
        // stays buffered for the retry.
        let err = w.drain(&mut sink, &|| true).err().unwrap();
        assert!(matches!(err, DrainErr::Signal));
        assert_eq!(w.buffered_len(), 6);
        assert!(sink.written.is_empty());
        // The retry, with no signal pending, completes it.
        w.drain(&mut sink, &never()).ok().unwrap();
        assert_eq!(sink.written, b"abcdef");
    }

    #[test]
    fn would_block_keeps_only_what_the_kernel_refused() {
        let mut w = WriteBuf::new(false, false);
        let mut sink = MockSink::default();
        write_all(&mut w, &mut sink, b"abcdef");
        sink.chunk = Some(2);
        sink.fail_with = vec![];
        // First `write(2)` takes 2 bytes, the second reports EAGAIN.
        let mut sink = MockSink {
            chunk: Some(2),
            fail_with: vec![],
            ..Default::default()
        };
        w.drain(&mut sink, &never()).ok().unwrap();
        assert_eq!(sink.written, b"abcdef");

        // Now a sink that refuses outright.
        let mut w = WriteBuf::new(false, false);
        let mut sink = MockSink {
            fail_with: vec![std::io::ErrorKind::WouldBlock],
            ..Default::default()
        };
        write_all(&mut w, &mut sink, b"xy");
        let err = w.drain(&mut sink, &never()).err().unwrap();
        assert!(matches!(err, DrainErr::WouldBlock));
        assert_eq!(w.buffered_len(), 2);
    }

    #[test]
    fn a_hard_error_surfaces_and_a_zero_write_is_an_error() {
        let mut w = WriteBuf::new(false, false);
        let mut sink = MockSink {
            fail_with: vec![std::io::ErrorKind::BrokenPipe],
            ..Default::default()
        };
        write_all(&mut w, &mut sink, b"x");
        assert!(matches!(
            w.drain(&mut sink, &never()).err().unwrap(),
            DrainErr::Io(_)
        ));

        let mut w = WriteBuf::new(false, false);
        let mut sink = MockSink {
            chunk: Some(0),
            ..Default::default()
        };
        write_all(&mut w, &mut sink, b"x");
        assert!(matches!(
            w.drain(&mut sink, &never()).err().unwrap(),
            DrainErr::Io(_)
        ));
    }

    #[test]
    fn write_through_failure_leaves_nothing_buffered() {
        // A broken pipe must not strand the bytes: a later `#flush` or
        // `#close` would raise EPIPE all over again.
        let mut w = WriteBuf::new(true, false);
        let mut sink = MockSink {
            fail_with: vec![std::io::ErrorKind::BrokenPipe],
            ..Default::default()
        };
        let mut progress = 0;
        let err = w
            .write(&mut sink, b"gone", &mut progress, &never())
            .err()
            .unwrap();
        assert!(matches!(err, DrainErr::Io(_)));
        assert_eq!(w.buffered_len(), 0);
        assert_eq!(progress, 0);
    }

    #[test]
    fn io_writer_pairs_the_buffer_with_its_sink() {
        let mut w = IoWriter::new(MockSink::default(), false, false);
        let mut progress = 0;
        w.write(b"pair", &mut progress, &never()).ok().unwrap();
        assert_eq!(w.buf.buffered_len(), 4);
        assert!(!w.sync());
        w.set_sync(true);
        assert!(w.sync());
        w.drain(&never()).ok().unwrap();
        assert_eq!(w.get_ref().written, b"pair");
    }

    // ---------------------------------------------------------------
    // read side
    // ---------------------------------------------------------------

    #[test]
    fn reader_refills_on_demand_and_reports_what_it_holds() {
        let data: Vec<u8> = (0..100u8).collect();
        let mut r = IoReader::new(std::io::Cursor::new(data.clone()));
        assert!(r.buffer().is_empty());
        let mut out = [0u8; 10];
        assert_eq!(r.read(&mut out).unwrap(), 10);
        assert_eq!(out, data[..10]);
        // One refill pulled everything; the rest is buffered.
        assert_eq!(r.buffer().len(), 90);
        let mut rest = Vec::new();
        r.read_to_end(&mut rest).unwrap();
        assert_eq!(rest, data[10..]);
        assert_eq!(r.read(&mut out).unwrap(), 0);
    }

    #[test]
    fn a_request_at_least_as_large_as_the_buffer_bypasses_it() {
        let data = vec![7u8; IO_BUF_CAPA * 2];
        let mut r = IoReader::new(std::io::Cursor::new(data.clone()));
        let mut out = vec![0u8; IO_BUF_CAPA * 2];
        let n = r.read(&mut out).unwrap();
        assert_eq!(n, data.len());
        assert!(r.buffer().is_empty());
    }

    #[test]
    fn fill_buf_and_consume_walk_the_buffer() {
        let mut r = IoReader::new(std::io::Cursor::new(b"abcdef".to_vec()));
        assert_eq!(r.fill_buf().unwrap(), b"abcdef");
        r.consume(2);
        assert_eq!(r.buffer(), b"cdef");
        // Over-consuming saturates rather than running past the buffer.
        r.consume(100);
        assert!(r.buffer().is_empty());
        assert_eq!(r.fill_buf().unwrap(), b"");
    }

    #[test]
    fn seek_is_relative_to_the_logical_position() {
        let data: Vec<u8> = (0..50u8).collect();
        let mut r = IoReader::new(std::io::Cursor::new(data));
        let mut out = [0u8; 4];
        r.read(&mut out).unwrap(); // logical position 4, fd at 50
        assert_eq!(r.buffer().len(), 46);
        // `Current(0)` reports the logical position and drops the buffer.
        assert_eq!(r.seek(SeekFrom::Current(0)).unwrap(), 4);
        assert!(r.buffer().is_empty());
        r.read(&mut out).unwrap();
        assert_eq!(out, [4, 5, 6, 7]);
        // Absolute and relative seeks both discard the read-ahead.
        assert_eq!(r.seek(SeekFrom::Start(10)).unwrap(), 10);
        r.read(&mut out).unwrap();
        assert_eq!(out, [10, 11, 12, 13]);
        assert_eq!(r.seek(SeekFrom::Current(-4)).unwrap(), 10);
        assert_eq!(r.seek(SeekFrom::End(-1)).unwrap(), 49);
    }

    /// The `Debug` impls are diagnostics, but they read the buffer state
    /// through the same accessors the hot paths use — a wrong field here
    /// is a wrong field everywhere.
    #[test]
    fn debug_reports_the_buffer_state() {
        let mut r = IoReader::new(std::io::Cursor::new(b"abcdef".to_vec()));
        let mut out = [0u8; 2];
        r.read(&mut out).unwrap();
        assert!(format!("{r:?}").contains("buffered: 4"));

        let mut w = IoWriter::new(MockSink::default(), true, false);
        let mut progress = 0;
        w.write(b"xyz", &mut progress, &never()).ok().unwrap();
        let s = format!("{w:?}");
        assert!(s.contains("sync: true"), "{s}");
        assert!(s.contains("buffered: 0"), "{s}");

        // A standard descriptor reports its fd, and reads/writes reach it
        // without going through `std::io::stdout()`.
        let devnull = std::fs::OpenOptions::new()
            .write(true)
            .open("/dev/null")
            .unwrap();
        let fd = devnull.as_raw_fd();
        let mut std_fd = StdFd::new(fd);
        assert_eq!(std_fd.as_raw_fd(), fd);
        assert_eq!(format!("{std_fd:?}"), format!("StdFd({fd})"));
        assert_eq!(std_fd.write(b"discarded").unwrap(), 9);
        std_fd.flush().unwrap();
        // `StdFd` borrows: dropping it must not close the descriptor.
        drop(std_fd);
        assert_eq!((&devnull).write(b"still open").unwrap(), 10);

        let zero_file = std::fs::File::open("/dev/zero").unwrap();
        let mut zero = StdFd::new(zero_file.as_raw_fd());
        let mut buf = [1u8; 4];
        assert_eq!(zero.read(&mut buf).unwrap(), 4);
        assert_eq!(buf, [0, 0, 0, 0]);
    }

    #[test]
    fn accessors_reach_the_wrapped_stream() {
        let mut r = IoReader::new(std::io::Cursor::new(b"xy".to_vec()));
        assert_eq!(r.get_ref().position(), 0);
        r.get_mut().set_position(1);
        assert_eq!(r.into_inner().position(), 1);
    }
}
