//! Reads and writes that go on while their thread waits, without the GVL.
//!
//! An operation whose descriptor is empty or full ends with the
//! would-block marker; `io_region` parks the thread until the descriptor
//! is ready and runs the operation again. Running it takes the GVL. For a
//! read or a write of megabytes through a pipe, which holds 64 KiB, that
//! is one round per 64 KiB: two threads at the ends of a pipe pass the
//! GVL back and forth 16,000 times for a gigabyte (#3311), and next to a
//! thread that computes, each round waits for the end of that thread's
//! time slice, 50 MB taking 6 seconds (#3344).
//!
//! Here the wait itself goes on with the system calls
//! (`scheduler::native::Continuation`): after `poll(2)` reports the
//! descriptor ready it makes one `read(2)` or `write(2)` and polls again,
//! until the operation has what it asked for, the stream ends or fails,
//! or the thread is woken. Then the operation runs again, once, and finds
//! its bytes read ahead (or its bytes written).
//!
//! Which waits: those of an operation that left a note of what it was at
//! (`WaitHint`), on a descriptor that is non-blocking by itself (a pipe,
//! a socket; the standard streams never are for us), with no `IO#timeout`
//! and no fiber scheduler to ask, while another thread is alive. The only
//! thread of a process has the GVL to itself, and going on here gains it
//! nothing: it reacts to the descriptor a few microseconds sooner, finds
//! less there, and sleeps more often (reading a gigabyte from a child
//! took 6% longer).
//!
//! * A read that takes a known number of bytes whatever they are
//!   (`IO#read`, with a length or to the end). The bytes are read onto
//!   what the operation had read so far, which is the stream's pushback
//!   buffer, taken out of the stream for the time of the wait.
//! * A write of the caller's own bytes straight to the descriptor
//!   ([`super::write_region`]), which are a `Vec` of the builtin's frame:
//!   nothing a Ruby thread can reach.

use super::*;
use crate::scheduler::native::{Continuation, Step};
use crate::value::rvalue::io::{Fed, WaitHint};

/// The bytes a write still owes: `data` from `done` on
/// ([`super::write_region`]).
pub(super) struct Unsent<'a> {
    pub(super) data: &'a [u8],
    pub(super) done: &'a std::cell::Cell<usize>,
}

/// How a wait ended.
pub(super) enum Waited {
    /// It was not one to go on with the operation: the caller waits
    /// plainly.
    Not,
    /// The descriptor was waited for; the operation runs again.
    Done,
    /// As `Done`, and the read that went on met the end of the stream or
    /// an error: the operation's next read ends with it.
    ReadEnded(Fed),
}

/// The least a read asks the descriptor for.
const PIECE: usize = 64 * 1024;

/// The most one `read(2)` or `write(2)` is asked for (Linux moves no more
/// at a time, and macOS refuses a count above `INT_MAX`).
const CALL_MAX: usize = 0x7fff_f000;

/// The read of an `IO#read` going on by itself.
struct ReadOn {
    io: Value,
    fd: i32,
    /// What the operation had read, and what is read here behind it.
    buf: Vec<u8>,
    /// Whether `buf` was taken from the stream, to be put back.
    began: bool,
    /// Bytes the operation still wants.
    want: usize,
    /// What a read ended with, other than bytes.
    ended: Option<Fed>,
}

impl Continuation for ReadOn {
    fn begin(&mut self) -> bool {
        match self.io.as_io_inner_mut().begin_read_on() {
            Some(buf) => {
                self.buf = buf;
                self.began = true;
                true
            }
            None => false,
        }
    }

    fn step(&mut self, revents: i16) -> Step {
        // An error the descriptor holds is for the operation to take.
        if revents & (libc::POLLERR | libc::POLLNVAL) != 0 {
            return Step::Done;
        }
        // As large as what the stream gave so far, like the operation's
        // own pieces: the result of a long read is moved a few times,
        // and a `read(1 << 40)` of a short stream reserves little.
        if self.buf.capacity() - self.buf.len() < PIECE.min(self.want) {
            self.buf.reserve(self.buf.len().max(PIECE).min(self.want));
        }
        let ask = (self.buf.capacity() - self.buf.len())
            .min(self.want)
            .min(CALL_MAX);
        // SAFETY: `ask` bytes of `buf`'s spare capacity, which read(2)
        // writes within.
        let n = unsafe {
            libc::read(
                self.fd,
                self.buf.spare_capacity_mut().as_mut_ptr().cast(),
                ask,
            )
        };
        if n > 0 {
            // SAFETY: read(2) filled the next `n` bytes.
            unsafe { self.buf.set_len(self.buf.len() + n as usize) };
            self.want -= n as usize;
            return if self.want > 0 {
                Step::Again
            } else {
                Step::Done
            };
        }
        if n == 0 {
            self.ended = Some(Fed::Data(vec![]));
            return Step::Done;
        }
        match std::io::Error::last_os_error().raw_os_error() {
            // Somebody wants the thread: the wait looks who.
            Some(libc::EINTR) => Step::Wait,
            Some(e) if e == libc::EAGAIN || e == libc::EWOULDBLOCK => Step::Wait,
            Some(e) => {
                self.ended = Some(Fed::Fail(e));
                Step::Done
            }
            None => Step::Done,
        }
    }
}

/// The write of an `IO#write` going on by itself.
struct WriteOn<'a> {
    fd: i32,
    data: &'a [u8],
    done: usize,
    /// The `errno` a write failed with.
    failed: Option<i32>,
}

impl Continuation for WriteOn<'_> {
    fn begin(&mut self) -> bool {
        true
    }

    fn step(&mut self, revents: i16) -> Step {
        // A pipe nobody reads any more, a socket's error: the operation
        // meets it again when it runs.
        if revents & (libc::POLLERR | libc::POLLNVAL) != 0 {
            return Step::Done;
        }
        let rest = &self.data[self.done..];
        // SAFETY: `rest` is a live slice, read by write(2) within its
        // length.
        let n = unsafe { libc::write(self.fd, rest.as_ptr().cast(), rest.len().min(CALL_MAX)) };
        if n > 0 {
            self.done += n as usize;
            return if self.done < self.data.len() {
                Step::Again
            } else {
                Step::Done
            };
        }
        if n == 0 {
            return Step::Done;
        }
        match std::io::Error::last_os_error().raw_os_error() {
            // Somebody wants the thread: the wait looks who.
            Some(libc::EINTR) => Step::Wait,
            Some(e) if e == libc::EAGAIN || e == libc::EWOULDBLOCK => Step::Wait,
            Some(e) => {
                self.failed = Some(e);
                Step::Done
            }
            None => Step::Done,
        }
    }
}

/// Whether `fd` is non-blocking by itself. One that the operation made so
/// for its own run (`NonblockGuard`) is blocking again by now: a call on
/// it here could stay in the kernel with nothing to end it.
fn nonblocking(fd: i32) -> bool {
    // SAFETY: F_GETFL touches no memory.
    let flags = unsafe { libc::fcntl(fd, libc::F_GETFL) };
    flags >= 0 && flags & libc::O_NONBLOCK != 0
}

/// The wait of an [`super::io_region`] for `fd`, on which the operation
/// just stopped: with the operation's own system calls where it is one
/// that can go on by itself. `unsent` is what a write region still owes.
#[cold]
#[inline(never)]
pub(super) fn wait(
    vm: &mut Executor,
    globals: &mut Globals,
    mut io: Value,
    fd: i32,
    events: i16,
    hint: WaitHint,
    unsent: Option<&Unsent>,
) -> Result<Waited> {
    if fd <= 2 {
        return Ok(Waited::Not);
    }
    match hint {
        WaitHint::Read(want) if events & libc::POLLIN != 0 && want > 0 && nonblocking(fd) => {
            let mut on = ReadOn {
                io,
                fd,
                buf: vec![],
                began: false,
                want,
                ended: None,
            };
            let res = crate::scheduler::wait_fd_with(vm, globals, fd, events, &mut on);
            if on.began {
                io.as_io_inner_mut()
                    .end_read_on(std::mem::take(&mut on.buf));
            }
            res?;
            Ok(match on.ended {
                Some(fed) => Waited::ReadEnded(fed),
                None => Waited::Done,
            })
        }
        WaitHint::Write if events & libc::POLLOUT != 0 && nonblocking(fd) => {
            let Some(unsent) = unsent else {
                return Ok(Waited::Not);
            };
            let done = unsent.done.get();
            if done >= unsent.data.len() {
                return Ok(Waited::Not);
            }
            let mut on = WriteOn {
                fd,
                data: &unsent.data[done..],
                done: 0,
                failed: None,
            };
            let res = crate::scheduler::wait_fd_with(vm, globals, fd, events, &mut on);
            unsent.done.set(done + on.done);
            res?;
            match on.failed {
                Some(errno) => Err(io.as_io_inner().write_failure(&globals.store, errno)),
                None => Ok(Waited::Done),
            }
        }
        _ => Ok(Waited::Not),
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    /// A pipe with both ends non-blocking, as `IO.pipe` makes them.
    fn pipe() -> (i32, i32) {
        let mut fds = [0; 2];
        // SAFETY: `fds` is the two-element array pipe(2) fills.
        assert_eq!(unsafe { libc::pipe(fds.as_mut_ptr()) }, 0);
        for fd in fds {
            assert!(!nonblocking(fd));
            // SAFETY: F_SETFL on a descriptor just opened.
            unsafe { libc::fcntl(fd, libc::F_SETFL, libc::O_NONBLOCK) };
            assert!(nonblocking(fd));
        }
        (fds[0], fds[1])
    }

    fn close(fd: i32) {
        // SAFETY: a descriptor of the test's own.
        unsafe { libc::close(fd) };
    }

    fn put(fd: i32, bytes: &[u8]) {
        // SAFETY: `bytes` is a live slice.
        let n = unsafe { libc::write(fd, bytes.as_ptr().cast(), bytes.len()) };
        assert_eq!(n, bytes.len() as isize);
    }

    fn reader(fd: i32, want: usize) -> ReadOn {
        ReadOn {
            io: Value::nil(),
            fd,
            buf: b"had".to_vec(),
            began: false,
            want,
            ended: None,
        }
    }

    #[test]
    fn a_read_goes_on_until_it_has_what_it_wants() {
        let (r, w) = pipe();
        let mut on = reader(r, 10);
        // Nothing there: wait.
        assert_eq!(on.step(libc::POLLIN), Step::Wait);
        put(w, b"abcd");
        assert_eq!(on.step(libc::POLLIN), Step::Again);
        assert_eq!(on.step(0), Step::Wait);
        // No more than was asked for is taken.
        put(w, b"efghijKLM");
        assert_eq!(on.step(libc::POLLIN), Step::Done);
        assert_eq!(on.buf, b"hadabcdefghij");
        assert_eq!(on.want, 0);
        assert!(on.ended.is_none());
        close(r);
        close(w);
    }

    #[test]
    fn a_read_meets_the_end_of_the_stream() {
        let (r, w) = pipe();
        let mut on = reader(r, usize::MAX);
        let piece = vec![b'x'; 50_000];
        put(w, &piece);
        assert_eq!(on.step(libc::POLLIN), Step::Again);
        put(w, &piece);
        assert_eq!(on.step(0), Step::Again);
        assert_eq!(on.step(0), Step::Wait);
        close(w);
        assert_eq!(on.step(libc::POLLIN | libc::POLLHUP), Step::Done);
        assert_eq!(on.buf.len(), 3 + 100_000);
        assert!(matches!(&on.ended, Some(Fed::Data(d)) if d.is_empty()));
        close(r);
    }

    #[test]
    fn a_read_that_fails_ends_the_wait_with_its_error() {
        let (r, w) = pipe();
        // What poll(2) reports as an error is left to the operation.
        let mut on = reader(r, 10);
        put(w, b"abc");
        assert_eq!(on.step(libc::POLLIN | libc::POLLERR), Step::Done);
        assert_eq!(on.step(libc::POLLNVAL), Step::Done);
        assert_eq!(on.buf, b"had");
        assert!(on.ended.is_none());
        // The writing end cannot be read.
        let mut on = reader(w, 10);
        assert_eq!(on.step(libc::POLLIN), Step::Done);
        assert!(matches!(on.ended, Some(Fed::Fail(libc::EBADF))));
        close(r);
        close(w);
    }

    #[test]
    fn a_write_goes_on_until_all_is_written() {
        let (r, w) = pipe();
        let data: Vec<u8> = (0..300_000u32).map(|i| (i % 251) as u8).collect();
        let mut on = WriteOn {
            fd: w,
            data: &data,
            done: 0,
            failed: None,
        };
        assert!(on.begin());
        let mut got = vec![];
        let mut last = Step::Again;
        while last != Step::Done {
            last = on.step(libc::POLLOUT);
            if last == Step::Wait {
                // The pipe is full: empty it.
                let mut piece = vec![0u8; 1 << 20];
                // SAFETY: `piece` is a live buffer of that length.
                let n = unsafe { libc::read(r, piece.as_mut_ptr().cast(), piece.len()) };
                assert!(n > 0);
                got.extend_from_slice(&piece[..n as usize]);
            }
        }
        assert_eq!(on.done, data.len());
        assert!(on.failed.is_none());
        let mut piece = vec![0u8; 1 << 20];
        // SAFETY: as above.
        let n = unsafe { libc::read(r, piece.as_mut_ptr().cast(), piece.len()) };
        got.extend_from_slice(&piece[..n.max(0) as usize]);
        assert!(got == data);
        close(r);
        close(w);
    }

    #[test]
    fn a_write_that_fails_ends_the_wait_with_its_error() {
        let (r, w) = pipe();
        let data = [b'x'; 100];
        let mut on = WriteOn {
            fd: w,
            data: &data,
            done: 0,
            failed: None,
        };
        assert_eq!(on.step(libc::POLLOUT | libc::POLLERR), Step::Done);
        assert_eq!(on.done, 0);
        assert!(on.failed.is_none());
        // The reading end cannot be written.
        let mut on = WriteOn {
            fd: r,
            data: &data,
            done: 0,
            failed: None,
        };
        assert_eq!(on.step(libc::POLLOUT), Step::Done);
        assert_eq!(on.failed, Some(libc::EBADF));
        close(r);
        close(w);
    }
}
