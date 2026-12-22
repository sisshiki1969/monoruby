use super::*;
use crate::alloc::GC;
use smallvec::SmallVec;

/// The `ObjectSpace.define_finalizer` registry, keyed by object.
///
/// monoruby runs finalizers only at exit, never at GC time (which the
/// spec permits), so the table is what keeps a finalized object alive:
/// `object_id` is the object's address, and Tempfile's
/// `FinalizerManager` keys its open files by it, so a finalized object's
/// cell must not be reused before its finalizer has run or was undefined.
///
/// An object in the table carries the header bit
/// [`RValue::has_finalizer`] (CRuby's `FL_FINALIZE`): `Kernel#dup` /
/// `#clone`, which hand the receiver's finalizers to the copy, test that
/// bit and come here only for an object that has one. The table used to
/// be a `Vec` of pairs that every `dup`, `clone`, `define_finalizer` and
/// `undefine_finalizer` walked from end to end, so each cost in
/// proportion to the finalizers registered anywhere in the process
/// (#2641).
#[derive(Default)]
pub(crate) struct FinalizerTable {
    map: HashMap<Key, Entry>,
    /// Stamps an entry at its creation, for the order of the exit walk.
    next_seq: u64,
}

/// An object's address, rotated: cells are 64 bytes apart, and the
/// multiplicative hash would carry the six zero bits at the bottom of an
/// address into the bits the map picks its bucket from.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) struct Key(u64);

impl Key {
    fn of(obj: Value) -> Self {
        Key(obj.id().rotate_right(6))
    }
}

struct Entry {
    seq: u64,
    obj: Value,
    callables: SmallVec<[Value; 1]>,
}

impl FinalizerTable {
    pub(crate) fn is_empty(&self) -> bool {
        self.map.is_empty()
    }

    /// The finalizers of `obj`, in the order they were defined.
    pub(crate) fn of(&self, obj: Value) -> &[Value] {
        match self.map.get(&Key::of(obj)) {
            Some(entry) => &entry.callables,
            None => &[],
        }
    }

    /// Add a finalizer to `obj`, a heap object.
    pub(crate) fn push(&mut self, mut obj: Value, callable: Value) {
        obj.rvalue_mut().set_has_finalizer(true);
        let seq = self.next_seq;
        self.map
            .entry(Key::of(obj))
            .or_insert_with(|| Entry {
                seq,
                obj,
                callables: SmallVec::new(),
            })
            .callables
            .push(callable);
        // One spent only when the entry is new; a gap in the numbers
        // changes nothing.
        self.next_seq += 1;
    }

    /// Drop every finalizer of `obj`.
    pub(crate) fn remove(&mut self, mut obj: Value) {
        if let Some(rv) = obj.try_rvalue_mut() {
            rv.set_has_finalizer(false);
            if !self.map.is_empty() {
                self.map.remove(&Key::of(obj));
            }
        }
    }

    /// `dup` / `clone`: the copy `to` inherits the finalizers of `from`
    /// (CRuby's `rb_gc_copy_finalizer`). One bit test when `from` has
    /// none.
    #[inline]
    pub(crate) fn copy(&mut self, from: Value, to: Value) {
        if Self::marked(from) {
            self.copy_slow(from, to);
        }
    }

    /// Whether `obj` carries the "has a finalizer" header bit.
    #[inline]
    pub(crate) fn marked(obj: Value) -> bool {
        obj.try_rvalue().is_some_and(|rv| rv.has_finalizer())
    }

    #[inline(never)]
    fn copy_slow(&mut self, from: Value, mut to: Value) {
        let Some(entry) = self.map.get(&Key::of(from)) else {
            return;
        };
        let callables = entry.callables.clone();
        let seq = self.next_seq;
        self.next_seq += 1;
        to.rvalue_mut().set_has_finalizer(true);
        self.map.insert(
            Key::of(to),
            Entry {
                seq,
                obj: to,
                callables,
            },
        );
    }

    /// The entries in the order of the exit walk: object by object, in
    /// the order the objects were first given a finalizer (CRuby's
    /// `finalizer_table` is an insertion-ordered `st_table`). The walk
    /// takes them one at a time with [`Self::take`], since a finalizer
    /// may still add to, or undefine, an entry that has not run.
    pub(crate) fn order(&self) -> Vec<(u64, Key)> {
        let mut order: Vec<_> = self.map.iter().map(|(key, e)| (e.seq, *key)).collect();
        order.sort_unstable_by_key(|(seq, _)| *seq);
        order
    }

    /// Take the entry [`Self::order`] listed as `(seq, key)` out of the
    /// table: its object and that object's finalizers, in the order they
    /// were defined. `None` when it was undefined in the meantime (also
    /// when it was then defined again: that is a new entry, with a later
    /// place in the order).
    pub(crate) fn take(&mut self, seq: u64, key: Key) -> Option<(Value, SmallVec<[Value; 1]>)> {
        if self.map.get(&key)?.seq != seq {
            return None;
        }
        let mut entry = self.map.remove(&key)?;
        entry.obj.rvalue_mut().set_has_finalizer(false);
        Some((entry.obj, entry.callables))
    }

    pub(crate) fn mark(&self, alloc: &mut alloc::Allocator<RValue>) {
        for entry in self.map.values() {
            entry.obj.mark(alloc);
            for c in &entry.callables {
                c.mark(alloc);
            }
        }
    }
}
