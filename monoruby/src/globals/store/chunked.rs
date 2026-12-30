//!
//! A growable table whose storage is a list of fixed-size chunks.
//!
//! `Store::iseqs` and `Store::callsite_info` only ever grow, by one entry
//! at a time, and are read by index. In a `Vec` that means a capacity that
//! doubles: on a Rails application the two tables held 40 MB of slots
//! nothing was in, and every doubling needed the old and the new buffer at
//! once. Here the slack is at most one chunk, and growing never moves an
//! element.
//!

///
/// `N` elements per chunk. A power of two, so that an index splits into a
/// chunk and an offset with a shift and a mask.
///
pub(crate) struct ChunkedVec<T, const N: usize> {
    chunks: Vec<Vec<T>>,
    len: usize,
}

impl<T, const N: usize> Default for ChunkedVec<T, N> {
    fn default() -> Self {
        Self::new()
    }
}

impl<T, const N: usize> ChunkedVec<T, N> {
    const POWER_OF_TWO: () = assert!(N.is_power_of_two());

    pub(crate) fn new() -> Self {
        #[allow(clippy::let_unit_value)]
        let () = Self::POWER_OF_TWO;
        Self {
            chunks: Vec::new(),
            len: 0,
        }
    }

    #[inline]
    pub(crate) fn len(&self) -> usize {
        self.len
    }

    #[cfg(test)]
    pub(crate) fn is_empty(&self) -> bool {
        self.len == 0
    }

    /// The number of elements the allocated chunks have room for.
    pub(crate) fn capacity(&self) -> usize {
        self.chunks.len() * N
    }

    pub(crate) fn push(&mut self, value: T) {
        if self.len % N == 0 {
            self.chunks.push(Vec::with_capacity(N));
        }
        // The last chunk has room: a chunk is allocated with room for `N`
        // and a new one is started exactly when the last one is full.
        self.chunks.last_mut().unwrap().push(value);
        self.len += 1;
    }

    #[inline]
    pub(crate) fn get(&self, index: usize) -> Option<&T> {
        self.chunks.get(index / N)?.get(index % N)
    }

    pub(crate) fn iter(&self) -> impl Iterator<Item = &T> {
        self.chunks.iter().flat_map(|chunk| chunk.iter())
    }

    pub(crate) fn iter_mut(&mut self) -> impl Iterator<Item = &mut T> {
        self.chunks.iter_mut().flat_map(|chunk| chunk.iter_mut())
    }
}

impl<T, const N: usize> std::ops::Index<usize> for ChunkedVec<T, N> {
    type Output = T;
    #[inline]
    fn index(&self, index: usize) -> &T {
        &self.chunks[index / N][index % N]
    }
}

impl<T, const N: usize> std::ops::IndexMut<usize> for ChunkedVec<T, N> {
    #[inline]
    fn index_mut(&mut self, index: usize) -> &mut T {
        &mut self.chunks[index / N][index % N]
    }
}

#[cfg(test)]
mod tests {
    use super::ChunkedVec;

    #[test]
    fn grows_a_chunk_at_a_time() {
        let mut v: ChunkedVec<usize, 4> = ChunkedVec::new();
        assert!(v.is_empty());
        assert_eq!(v.capacity(), 0);
        for i in 0..10 {
            v.push(i * 3);
            assert_eq!(v.len(), i + 1);
            assert_eq!(v.capacity(), (i / 4 + 1) * 4);
        }
        assert_eq!(v[0], 0);
        assert_eq!(v[9], 27);
        assert_eq!(v.get(9), Some(&27));
        assert_eq!(v.get(10), None);
        assert_eq!(v.get(100), None);
        v[5] = 1;
        assert_eq!(
            v.iter().copied().collect::<Vec<_>>(),
            [0, 3, 6, 9, 12, 1, 18, 21, 24, 27]
        );
        v.iter_mut().for_each(|x| *x += 1);
        assert_eq!(v[5], 2);
        assert_eq!(v.iter().count(), 10);
    }

    #[test]
    fn an_element_does_not_move_when_the_table_grows() {
        let mut v: ChunkedVec<u64, 2> = ChunkedVec::new();
        v.push(7);
        let p = &v[0] as *const u64;
        for i in 0..100 {
            v.push(i);
        }
        assert_eq!(p, &v[0] as *const u64);
    }
}
