use super::finalizer::Key;
use super::*;

/// The numbers `#object_id` has given out, by object (#3061).
///
/// The first `#object_id` of a heap object issues the next number and
/// enters it here under the object's address, so an id is never given
/// to a second object, as on CRuby, where the address would be once its
/// cell is reused.
///
/// An entry counts only while its cell carries the header bit
/// [`RValue::has_object_id`]. A cell that is reused starts without the
/// bit, so the number of the dead object before it is never read, and is
/// overwritten when the new object is asked for its id. The collector
/// therefore has nothing to do for this table: it is not a root, neither
/// the mark nor the sweep looks at it, and what a dead object left behind
/// is dropped when the table has doubled ([`Self::insert`]).
pub(crate) struct ObjectIdTable {
    map: HashMap<Key, u64>,
    // Shared strings have no mutable header. Prune before the pool can
    // release a cell, so a recycled address cannot inherit its number.
    shared: std::cell::RefCell<HashMap<Key, u64>>,
    /// The number to issue next.
    next: u64,
    /// The number of entries at which the stale ones are dropped.
    purge_at: usize,
}

/// CRuby's `OBJ_ID_INCREMENT`, which is also what tells the id of a heap
/// object from an immediate's: the low three bits of those are not all
/// clear, except for `false`, whose id is 0.
const INCREMENT: u64 = 8;

/// The table is not looked through for stale entries below this size.
const PURGE_MIN: usize = 1024;

impl Default for ObjectIdTable {
    fn default() -> Self {
        Self {
            map: HashMap::default(),
            shared: Default::default(),
            next: INCREMENT,
            purge_at: PURGE_MIN,
        }
    }
}

impl ObjectIdTable {
    /// The id of `obj`, issued now if it has none.
    fn of(&mut self, obj: &mut RValue) -> u64 {
        let key = Key::of_cell(obj);
        if obj.has_object_id()
            && let Some(id) = self.map.get(&key)
        {
            return *id;
        }
        let id = self.next;
        self.next += INCREMENT;
        obj.set_has_object_id();
        self.insert(key, id);
        id
    }

    /// Enter a number. A table that has doubled since the last time is
    /// first rid of its stale entries, so that costs a constant per
    /// number, however many objects have died.
    fn insert(&mut self, key: Key, id: u64) {
        if self.map.len() >= self.purge_at {
            self.map
                .retain(|key, _| key.live_with_object_id().is_some());
            self.purge_at = (self.map.len() * 2).max(PURGE_MIN);
        }
        self.map.insert(key, id);
    }

    /// The object `id` was given to, if it has not died.
    fn find(&self, id: u64) -> Option<Value> {
        self.map
            .iter()
            .filter(|(_, v)| **v == id)
            .find_map(|(key, _)| key.live_with_object_id())
    }
}

impl Key {
    /// The object in the cell of this address, if the cell holds one that
    /// has been given an id.
    fn live_with_object_id(self) -> Option<Value> {
        // SAFETY: the key was made from a cell of the arena. A page of it
        // stays mapped until the interpreter ends, and one handed back to
        // the OS reads as it was left or as zeros: no object either way.
        let cell = unsafe { &*(self.address() as *const RValue) };
        cell.is_live_with_object_id()
            .then(|| Value::from_u64(self.address()))
    }
}

impl Globals {
    /// What `#object_id` / `#__id__` answer. The id of an immediate is
    /// CRuby's word for it: monoruby's own except for `true` and `false`,
    /// which are `Qtrue` / `Qfalse` (20 and 0) there (#2761).
    pub(crate) fn object_id(&mut self, mut obj: Value) -> u64 {
        if obj.is_process_string() {
            let key = Key::of_cell(obj.rvalue());
            let table = &mut self.object_ids;
            return *table.shared.get_mut().entry(key).or_insert_with(|| {
                let id = table.next;
                table.next += INCREMENT;
                id
            });
        }
        match obj.try_rvalue_mut() {
            Some(cell) => self.object_ids.of(cell),
            None => match obj.id() {
                TRUE_VALUE => 0x14,
                FALSE_VALUE => 0,
                id => id,
            },
        }
    }

    /// The `object_id` of the heap object `obj`, if it has been given one.
    pub(crate) fn issued_object_id(&self, obj: &RValue) -> Option<u64> {
        if obj.is_process_string() {
            return self
                .object_ids
                .shared
                .borrow()
                .get(&Key::of_cell(obj))
                .copied();
        }
        obj.has_object_id()
            .then(|| self.object_ids.map.get(&Key::of_cell(obj)).copied())
            .flatten()
    }

    /// The live heap object whose `#object_id` is `id`.
    pub(crate) fn object_of_id(&self, id: u64) -> Option<Value> {
        self.object_ids.find(id).or_else(|| {
            self.object_ids
                .shared
                .borrow()
                .iter()
                .find_map(|(k, &v)| (v == id).then(|| Value::from_u64(k.address())))
        })
    }

    pub(crate) fn prune_shared_ids(&self, live: impl Fn(usize) -> bool) {
        self.object_ids
            .shared
            .borrow_mut()
            .retain(|k, _| live(k.address() as usize));
    }

    /// The id to be issued next: every one below it has been (CRuby's
    /// `LAST_OBJECT_ID`).
    pub(crate) fn next_object_id(&self) -> u64 {
        self.object_ids.next
    }

    /// How many entries the table holds, stale ones included.
    #[cfg(test)]
    pub(crate) fn object_id_entries(&self) -> usize {
        self.object_ids.map.len()
    }
}

#[cfg(test)]
mod tests {
    use crate::*;

    // What dead objects leave in the table goes when it has doubled: a
    // program that asks one short-lived object after another for its id
    // must not grow it with each, while the ids of the live ones stay.
    #[test]
    fn stale_entries_are_dropped() {
        // Under `gc-stress` every safepoint collects.
        let (rounds, per_round) = if cfg!(feature = "gc-stress") {
            (8, 300)
        } else {
            (40, 2_000)
        };
        let issued = 100 + rounds * per_round;
        let mut globals = Globals::new_test();
        let res = globals
            .run(
                format!(
                    r#"
                    keep = Array.new(100) {{ Object.new }}
                    ids = keep.map(&:object_id)
                    {rounds}.times {{ {per_round}.times {{ Object.new.object_id }}; GC.start }}
                    keep.map(&:object_id) == ids
                    "#
                ),
                std::path::Path::new("object_id_table"),
            )
            .unwrap();
        assert_eq!(res, Value::bool(true));
        assert!(globals.next_object_id() > issued * 8);
        let entries = globals.object_id_entries() as u64;
        assert!(entries >= 100, "{entries} entries");
        assert!(entries < issued * 3 / 4, "{entries} entries of {issued}");
    }
}
