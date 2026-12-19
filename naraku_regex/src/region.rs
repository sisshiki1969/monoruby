use crate::UNSET;

/// The groups of a match: for each group, its start and end in bytes, or
/// none for a group that did not take part. Group 0 is the whole match.
///
/// It is laid out as naraku writes it (`nk_match_t::captures`: start, end,
/// start, end, …), so a matching writes straight into it. The groups of a
/// pattern with up to three are kept inline, so a match that hands its
/// region back (`Regex::captures_from_pos`) allocates nothing; keep one
/// across calls for more.
#[derive(Clone, Default, PartialEq, Eq)]
pub struct Region {
    captures: smallvec::SmallVec<[usize; 8]>,
}

impl std::fmt::Debug for Region {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "Region( ")?;
        for i in 0..self.len() {
            match self.pos(i) {
                Some((beg, end)) => write!(f, "[{}..{}] ", beg, end)?,
                None => write!(f, "[] ")?,
            }
        }
        write!(f, ")")
    }
}

impl Region {
    /// A fresh, empty region.
    pub fn new() -> Self {
        Self {
            captures: smallvec::SmallVec::new(),
        }
    }

    /// Sizes the region to `n` groups, all unset.
    #[inline]
    pub(crate) fn prepare(&mut self, n: usize) {
        let len = 2 * n;
        if len > self.captures.capacity() {
            self.captures.reserve_exact(len - self.captures.len());
        }
        // Written in place rather than with `resize` / `fill`, which cost
        // a call (`try_reserve`, memset) for two to eight words.
        let p = self.captures.as_mut_ptr();
        // SAFETY: the capacity is at least `len` (above), so every slot
        // written is inside the buffer, and all `len` of them are set
        // before the length says they exist.
        unsafe {
            for i in 0..len {
                p.add(i).write(UNSET);
            }
            self.captures.set_len(len);
        }
    }

    /// Sets the whole match, for a pattern with no groups.
    #[inline]
    pub(crate) fn set_whole(&mut self, begin: usize, end: usize) {
        self.captures[0] = begin;
        self.captures[1] = end;
    }

    /// The spans as naraku wrote them: start, end, start, end, …, with
    /// `usize::MAX` for a group that did not take part.
    #[inline]
    pub fn raw(&self) -> &[usize] {
        &self.captures
    }

    #[inline]
    pub(crate) fn as_mut_ptr(&mut self) -> *mut usize {
        self.captures.as_mut_ptr()
    }

    /// The number of groups, the whole match included.
    #[inline]
    pub fn len(&self) -> usize {
        self.captures.len() / 2
    }

    #[inline]
    pub fn is_empty(&self) -> bool {
        self.captures.is_empty()
    }

    /// The span of group `i`, or `None` if it did not take part.
    #[inline]
    pub fn pos(&self, i: usize) -> Option<(usize, usize)> {
        let beg = *self.captures.get(2 * i)?;
        if beg == UNSET {
            None
        } else {
            Some((beg, self.captures[2 * i + 1]))
        }
    }

    /// Unsets every group.
    pub fn clear(&mut self) {
        self.captures.fill(UNSET);
    }
}
