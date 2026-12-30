//!
//! A field most holders leave empty, kept behind one pointer.
//!

///
/// A `T` that is allocated by the first write to it.
///
/// Reading one that was never written reads the shared empty `T`
/// ([`Empty::empty`]), so the readers of a field need not know that it
/// moved out of line. A write goes through `DerefMut`, which allocates: a
/// writer that may have nothing to write asks [`LazyBox::get_mut`] instead.
///
pub(crate) struct LazyBox<T>(Option<Box<T>>);

/// The value a [`LazyBox`] reads as before its first write.
pub(crate) trait Empty: 'static {
    fn empty() -> &'static Self;
}

impl<T> LazyBox<T> {
    pub(crate) const fn new() -> Self {
        Self(None)
    }

    /// Has the `T` been allocated?
    pub(crate) fn is_allocated(&self) -> bool {
        self.0.is_some()
    }

    /// The `T` if it has been written, without allocating one.
    pub(crate) fn get_mut(&mut self) -> Option<&mut T> {
        self.0.as_deref_mut()
    }
}

impl<T> Default for LazyBox<T> {
    fn default() -> Self {
        Self::new()
    }
}

impl<T: Clone> Clone for LazyBox<T> {
    fn clone(&self) -> Self {
        Self(self.0.clone())
    }
}

impl<T: Empty> std::ops::Deref for LazyBox<T> {
    type Target = T;
    #[inline]
    fn deref(&self) -> &T {
        match &self.0 {
            Some(b) => b,
            None => T::empty(),
        }
    }
}

impl<T: Empty + Default> std::ops::DerefMut for LazyBox<T> {
    #[inline]
    fn deref_mut(&mut self) -> &mut T {
        self.0.get_or_insert_default()
    }
}
