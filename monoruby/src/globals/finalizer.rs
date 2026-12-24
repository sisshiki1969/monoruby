use super::*;
use crate::alloc::GC;
use smallvec::SmallVec;

/// The `ObjectSpace.define_finalizer` registry, keyed by object.
///
/// The table holds its objects weakly and their finalizers strongly. A
/// collection that does not reach an object moves its entry to the run
/// queue ([`Self::collect_dead`], [`Self::settle`]), and the safepoint
/// that ran the collection calls its finalizers
/// (`Executor::run_pending_finalizers`); what is left at exit runs then.
///
/// A dead object is kept, with what it refers to, until its finalizers
/// have returned: they are handed its `object_id`, which is looked up, or
/// issued, when they run (`Globals::object_id`), and that takes the cell.
/// The collection after that frees it (#2665).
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
    /// Keys of the entries whose object the collection in progress did
    /// not reach. Filled between the mark and the sweep, where the
    /// collector holds the table shared, and emptied by [`Self::settle`]
    /// right after the collection.
    dead: std::cell::RefCell<Vec<Key>>,
    /// Entries whose object died, waiting for their finalizers to run.
    pending: std::collections::VecDeque<Entry>,
    /// The entry whose finalizers are running.
    current: Option<Entry>,
    /// Finalizers are running: a collection inside one adds to `pending`
    /// and does not start a run of its own.
    running: bool,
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

    pub(super) fn of_cell(cell: &RValue) -> Self {
        Key((cell as *const RValue as u64).rotate_right(6))
    }

    pub(super) fn address(self) -> u64 {
        self.0.rotate_left(6)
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

    /// The finalizers are roots. The objects are not, which is what lets
    /// them die, except those already found dead: they stay until their
    /// finalizers have run.
    pub(crate) fn mark(&self, alloc: &mut alloc::Allocator<RValue>) {
        for entry in self.map.values() {
            for c in &entry.callables {
                c.mark(alloc);
            }
        }
        for entry in self.pending.iter().chain(self.current.iter()) {
            entry.obj.mark(alloc);
            for c in &entry.callables {
                c.mark(alloc);
            }
        }
        // Empty during a collection's own mark; the `gc-verify` re-mark
        // comes after `collect_dead` and has to reach what it kept.
        for key in self.dead.borrow().iter() {
            self.map[key].obj.mark(alloc);
        }
    }

    /// Between the mark and the sweep: note the entries whose object was
    /// not reached. Answers whether there is any.
    pub(crate) fn collect_dead(&self, alloc: &alloc::Allocator<RValue>) -> bool {
        if self.map.is_empty() {
            return false;
        }
        let mut dead = self.dead.borrow_mut();
        for (key, entry) in &self.map {
            if !alloc.is_marked_ref(entry.obj.rvalue()) {
                dead.push(*key);
            }
        }
        !dead.is_empty()
    }

    /// Keep the objects [`Self::collect_dead`] noted, and what they refer
    /// to, through this collection: marks them, for the caller to scan.
    pub(crate) fn resurrect(&self, alloc: &mut alloc::Allocator<RValue>) {
        for key in self.dead.borrow().iter() {
            self.map[key].obj.mark(alloc);
        }
    }

    /// After a collection: move the entries it found dead to the run
    /// queue, in the order their objects entered the table.
    pub(crate) fn settle(&mut self) {
        let dead = std::mem::take(self.dead.get_mut());
        if dead.is_empty() {
            return;
        }
        let mut entries: Vec<Entry> = dead
            .into_iter()
            .filter_map(|key| self.map.remove(&key))
            .collect();
        entries.sort_unstable_by_key(|e| e.seq);
        for mut entry in entries {
            entry.obj.rvalue_mut().set_has_finalizer(false);
            self.pending.push_back(entry);
        }
    }

    /// Whether a dead object's finalizers are waiting to run.
    pub(crate) fn has_pending(&self) -> bool {
        !self.pending.is_empty()
    }

    pub(crate) fn running(&self) -> bool {
        self.running
    }

    pub(crate) fn set_running(&mut self, running: bool) {
        self.running = running;
    }

    /// Take the next dead object out of the run queue: it and its
    /// finalizers, in the order they were defined. The object and the
    /// finalizers stay rooted until the next call or [`Self::finish`].
    pub(crate) fn start_next(&mut self) -> Option<(Value, SmallVec<[Value; 1]>)> {
        self.current = self.pending.pop_front();
        let entry = self.current.as_ref()?;
        Some((entry.obj, entry.callables.clone()))
    }

    /// The last entry [`Self::start_next`] handed out is done.
    pub(crate) fn finish(&mut self) {
        self.current = None;
    }
}
