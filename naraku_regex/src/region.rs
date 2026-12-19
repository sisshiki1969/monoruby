use crate::UNSET;

/// The groups of a match: for each group, its start and end in bytes, or
/// none for a group that did not take part. Group 0 is the whole match.
///
/// It is laid out as naraku writes it (`nk_match_t::captures`: start, end,
/// start, end, …), so a matching writes straight into it. Keep one across
/// calls to match without an allocation each time.
#[derive(Clone, Default, PartialEq, Eq)]
pub struct Region {
    captures: Vec<usize>,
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
        Self { captures: vec![] }
    }

    /// Sizes the region to `n` groups, all unset.
    pub(crate) fn prepare(&mut self, n: usize) {
        self.captures.clear();
        self.captures.resize(2 * n, UNSET);
    }

    pub(crate) fn as_mut_ptr(&mut self) -> *mut usize {
        self.captures.as_mut_ptr()
    }

    /// The number of groups, the whole match included.
    pub fn len(&self) -> usize {
        self.captures.len() / 2
    }

    pub fn is_empty(&self) -> bool {
        self.captures.is_empty()
    }

    /// The span of group `i`, or `None` if it did not take part.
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
