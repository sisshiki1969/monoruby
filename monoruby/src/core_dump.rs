//! Keeping the reserved address space out of core dumps (#3337).
//!
//! An interpreter reserves far more address space than it uses: 64 GiB for
//! the object arena (`alloc.rs`) and 3 GiB for the JIT's pages (monoasm). A
//! core dump of the process has room for all of it. The kernel seeks over
//! the untouched part where it writes a plain file, but a dump handler
//! behind a pipe (`systemd-coredump`, `apport`) is sent every zero.
//!
//! A [`Reservation`] marks the part not handed out yet `MADV_DONTDUMP`, and
//! takes the mark off, a chunk at a time, as the owner moves into it: what
//! was in use is still in the dump. Linux only; elsewhere nothing is marked.

/// How much of a reservation is put back into the dump at a time. Each step
/// is one system call that moves the border between two kernel mappings, so
/// it should be rare, and a dump carries at most this much too much.
pub(crate) const CHUNK: usize = 16 << 20;

/// A reserved range used from its start upwards.
#[derive(Debug)]
pub(crate) struct Reservation {
    /// Everything below is in the dump.
    dumped: usize,
    end: usize,
}

impl Reservation {
    /// The reservation `[base, base + len)`, page-aligned and mapped by the
    /// caller, with only its first `keep` bytes in the dump.
    pub(crate) fn new(base: usize, len: usize, keep: usize) -> Self {
        let end = base + len;
        let this = Reservation {
            dumped: (base + keep).min(end),
            end,
        };
        this.exclude_rest();
        this
    }

    /// The owner uses the range up to `addr`.
    #[inline]
    pub(crate) fn used_up_to(&mut self, addr: usize) {
        if addr > self.dumped {
            self.grow(addr);
        }
    }

    #[cold]
    fn grow(&mut self, addr: usize) {
        let from = self.dumped;
        let to = (from + (addr - from).next_multiple_of(CHUNK)).min(self.end);
        advise(from, to, true);
        self.dumped = to;
    }

    /// Mark the unused rest again, for a mapping that was replaced: a
    /// forked child maps the JIT's code tails afresh (`fork.rs`).
    pub(crate) fn exclude_rest(&self) {
        advise(self.dumped, self.end, false);
    }
}

/// Put `[from, to)` into the core dump, or take it out. Advice only: where
/// the kernel refuses, the dump is larger or lacks a part, nothing else.
fn advise(from: usize, to: usize, dump: bool) {
    #[cfg(target_os = "linux")]
    if from < to {
        let how = if dump {
            libc::MADV_DODUMP
        } else {
            libc::MADV_DONTDUMP
        };
        // SAFETY: the range is inside a mapping its owner made; whether it
        // is dumped changes neither its contents nor its protection.
        unsafe {
            libc::madvise(from as *mut libc::c_void, to - from, how);
        }
    }
    #[cfg(not(target_os = "linux"))]
    let _ = (from, to, dump);
}

#[cfg(all(test, target_os = "linux"))]
mod tests {
    use super::*;

    /// The border moves by whole chunks, never past the end, and only when
    /// the owner crosses it.
    #[test]
    fn the_border_follows_the_owner() {
        let len = 3 * CHUNK + CHUNK / 2;
        // SAFETY: an anonymous mapping owned by this test, unmapped below.
        let p = unsafe {
            libc::mmap(
                std::ptr::null_mut(),
                len,
                libc::PROT_NONE,
                libc::MAP_PRIVATE | libc::MAP_ANON | libc::MAP_NORESERVE,
                -1,
                0,
            )
        };
        assert_ne!(p, libc::MAP_FAILED);
        let base = p as usize;
        let mut r = Reservation::new(base, len, CHUNK);
        for (used, dumped) in [
            (0, CHUNK),
            (CHUNK, CHUNK),
            (CHUNK + 1, 2 * CHUNK),
            (2 * CHUNK, 2 * CHUNK),
            (len, len),
        ] {
            r.used_up_to(base + used);
            assert_eq!(r.dumped - base, dumped, "{used}");
        }
        // SAFETY: the mapping made above.
        unsafe { libc::munmap(p, len) };
    }
}
