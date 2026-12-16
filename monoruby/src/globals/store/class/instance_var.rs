use super::*;

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(transparent)]
pub struct IvarId(u32);

/// The bit of [`Store::ivar_slots_present`] for slot *id*.
pub(crate) fn ivar_slot_bit(id: IvarId) -> u64 {
    1 << id.get().min(63)
}

impl IvarId {
    pub(crate) fn new(id: u32) -> Self {
        Self(id)
    }

    pub(crate) fn into_usize(self) -> usize {
        self.0 as usize
    }

    pub(crate) fn get(&self) -> u32 {
        self.0
    }

    pub(crate) fn is_inline(&self) -> bool {
        self.into_usize() < OBJECT_INLINE_IVAR
    }
}

impl Store {
    ///
    /// Get the value of a instance variable with *name* which belongs to *val*.
    ///
    pub(crate) fn get_ivar(&self, val: Value, name: IdentId) -> Option<Value> {
        let rval = val.try_rvalue()?;
        rval.get_ivar(self, name)
    }

    pub(crate) fn get_ivars(&self, val: Value) -> Vec<(IdentId, Value)> {
        match val.try_rvalue() {
            Some(rval) => rval.get_ivars(self),
            None => vec![],
        }
    }

    ///
    /// The instance variables *rval* has, hidden ones included, as
    /// `(name, slot, value)` in the order the object got them — the
    /// order `instance_variables`, `inspect` and `Marshal.dump` show.
    ///
    /// That is its class's slot order, unless `remove_instance_variable`
    /// has recorded an order of its own for the object
    /// ([`Self::remove_ivar`]): the names it lists come first, in its
    /// order, then the rest in slot order. CRuby keeps the order per
    /// object (its shape); a name set again after its removal goes last
    /// there, where its slot would put it back in its old place (#2462).
    ///
    pub(crate) fn ordered_ivars(&self, rval: &RValue) -> Vec<(IdentId, IvarId, Value)> {
        let info = &self.classes[rval.class()];
        let present =
            |(name, id): (&IdentId, &IvarId)| rval.get_ivar_by_ivarid(*id).map(|v| (*name, *id, v));
        let Some(order) = self.ivar_order(rval) else {
            return info.ivar_names().filter_map(present).collect();
        };
        let mut res: Vec<_> = order
            .iter()
            .filter_map(|name| {
                let name = name.try_symbol()?;
                present((&name, &info.get_ivarid(name)?))
            })
            .collect();
        res.extend(
            info.ivar_names()
                .filter(|(name, _)| {
                    **name != IdentId::IVAR_ORDER
                        && !order.iter().any(|v| v.try_symbol() == Some(**name))
                })
                .filter_map(present),
        );
        res
    }

    ///
    /// The instance variables *val* has, hidden ones included, as a bit
    /// per slot of its class's ivar table (slots from 63 on share the
    /// top bit).
    ///
    pub(crate) fn ivar_slots_present(&self, val: Value) -> u64 {
        val.try_rvalue().map_or(0, |rval| rval.ivar_slot_bits())
    }

    ///
    /// Set *val* to the instance variable with *name* which belongs to *base*.
    ///
    pub(crate) fn set_ivar(&mut self, mut base: Value, name: IdentId, val: Value) -> Result<()> {
        let class_id = base.class();
        let rval = base.try_rvalue_mut_or_frozen(self)?;
        let id = self.get_ivar_id(class_id, name);
        rval.set_ivar_by_ivarid(id, val);
        Ok(())
    }

    ///
    /// Remove the instance variable with *name* from *base*, returning its value.
    ///
    pub(crate) fn remove_ivar(&mut self, mut base: Value, name: IdentId) -> Result<Value> {
        let class_id = base.class();
        let rval = base.try_rvalue_mut_or_frozen(self)?;
        if let Some(id) = self.classes[class_id].get_ivarid(name)
            && let Some(val) = rval.remove_ivar_by_ivarid(id)
        {
            // The slot now reads nil, which the slot's type state must
            // cover: compiled code that loads a slot it has proven set
            // without checking it again (`Invariants::self_ivars_set`)
            // relies on the state having no nil in it, and this poisons it.
            crate::ivar_ty::observe(class_id, id, Value::nil());
            self.record_ivar_order(base, name, id);
            return Ok(val);
        }

        Err(MonorubyErr::nameerr_showing(
            format_args!("instance variable "),
            name,
            format_args!(" not defined"),
            Some(base),
        ))
    }

    ///
    /// The order `remove_instance_variable` recorded for *rval*, if it has
    /// one ([`Self::ordered_ivars`]).
    ///
    pub(crate) fn ivar_order(&self, rval: &RValue) -> Option<Array> {
        if !self.ivar_order_used {
            return None;
        }
        self.classes[rval.class()]
            .get_ivarid(IdentId::IVAR_ORDER)
            .and_then(|id| rval.get_ivar_by_ivarid(id))
            .and_then(|v| v.try_array_ty())
    }

    ///
    /// After the instance variable *removed* (in slot *removed_id*) of
    /// *base* has been removed: keep the order of the ones it still has,
    /// so that one set later — the removed name again, say — goes after
    /// them, as on CRuby ([`Self::ordered_ivars`]).
    ///
    /// Nothing to record while the object keeps its slot order and
    /// *removed* was its last slot: a name set again then lands last by
    /// its slot. Nor, once an order is recorded, while it names every
    /// instance variable left: *removed* is struck from it, and a name
    /// set later goes after it. Clearing a memo again and again
    /// (`remove_instance_variable(:@memo)`) costs no allocation that way.
    ///
    fn record_ivar_order(&mut self, mut base: Value, removed: IdentId, removed_id: IvarId) {
        let class_id = base.class();
        let info = &self.classes[class_id];
        let rval = base.rvalue();
        match self.ivar_order(rval) {
            None => {
                if info.ivar_names().all(|(_, id)| {
                    id.get() < removed_id.get() || rval.get_ivar_by_ivarid(*id).is_none()
                }) {
                    return;
                }
            }
            Some(mut order) => {
                let list: &[Value] = &order;
                let listed = |name: IdentId| list.iter().any(|v| v.try_symbol() == Some(name));
                if info.ivar_names().all(|(name, id)| {
                    *name == IdentId::IVAR_ORDER
                        || rval.get_ivar_by_ivarid(*id).is_none()
                        || listed(*name)
                }) {
                    if let Some(pos) = list.iter().position(|v| v.try_symbol() == Some(removed)) {
                        order.remove(pos);
                    }
                    return;
                }
            }
        }
        let names: Vec<IdentId> = self
            .ordered_ivars(rval)
            .into_iter()
            .map(|(name, _, _)| name)
            .collect();
        self.set_ivar_order(base, names);
    }

    ///
    /// *base* has just been given the instance variables *set*, in that
    /// order, after whatever it had (`Marshal.load` restores them in the
    /// order they were dumped): record that order when the slots would
    /// show them in another ([`Self::ordered_ivars`]). Names it does not
    /// have (a field kept in a hidden slot) are passed over.
    ///
    pub(crate) fn keep_ivar_order(&mut self, base: Value, set: &[(IdentId, Value)]) {
        let Some(rval) = base.try_rvalue() else {
            return;
        };
        // The usual case, an object loaded afresh whose names came in
        // slot order: nothing to record. Walking the slots, the names of
        // *set* it has must come in *set*'s order, after any other.
        if self.ivar_order(rval).is_none() {
            let mut rest = set;
            let mut matched = false;
            let in_order = self.classes[rval.class()].ivar_names().all(|(name, id)| {
                if rval.get_ivar_by_ivarid(*id).is_none() {
                    true
                } else if let Some(k) = rest.iter().position(|(n, _)| n == name) {
                    rest = &rest[k + 1..];
                    matched = true;
                    true
                } else {
                    !matched && !set.iter().any(|(n, _)| n == name)
                }
            });
            if in_order {
                return;
            }
        }
        let current: Vec<IdentId> = self
            .ordered_ivars(rval)
            .into_iter()
            .map(|(name, _, _)| name)
            .collect();
        let mut desired: Vec<IdentId> = current
            .iter()
            .copied()
            .filter(|name| !set.iter().any(|(n, _)| n == name))
            .collect();
        for (name, _) in set {
            if current.contains(name) && !desired.contains(name) {
                desired.push(*name);
            }
        }
        if desired != current {
            self.set_ivar_order(base, desired);
        }
    }

    /// Record *names* as the order of *base*'s instance variables.
    fn set_ivar_order(&mut self, mut base: Value, names: Vec<IdentId>) {
        let order = ArrayInner::from_iter(
            names
                .into_iter()
                .filter(|name| *name != IdentId::IVAR_ORDER)
                .map(Value::symbol),
        );
        self.ivar_order_used = true;
        let id = self.get_ivar_id(base.class(), IdentId::IVAR_ORDER);
        base.rvalue_mut()
            .set_ivar_by_ivarid(id, Value::array(order));
    }

    /// Re-key the instance variables of `copy` — a shallow copy whose
    /// slots were laid out by `from`'s table — for the class it has now.
    /// `dup` of an object with a singleton class gives the copy the real
    /// class, whose table lacks the names set after the singleton class
    /// was made (their slots sit past the ones the singleton took over),
    /// and may have given those slots to other names since.
    pub(crate) fn relayout_ivars(&mut self, mut copy: Value, from: ClassId) {
        let to = copy.class();
        debug_assert_ne!(to, from);
        let rval = copy
            .try_rvalue_mut()
            .expect("an object whose class changed is a heap object");
        let moved: Vec<(IdentId, IvarId, Value)> = self.classes[from]
            .ivar_names
            .iter()
            .filter_map(|(name, id)| rval.get_ivar_by_ivarid(*id).map(|v| (*name, *id, v)))
            .collect();
        if moved
            .iter()
            .all(|(name, id, _)| self.classes[to].get_ivarid(*name) == Some(*id))
        {
            return;
        }
        for (_, id, _) in &moved {
            rval.remove_ivar_by_ivarid(*id);
        }
        for (name, _, v) in moved {
            let id = self.get_ivar_id(to, name);
            rval.set_ivar_by_ivarid(id, v);
        }
    }

    pub(crate) fn get_ivar_id(&mut self, class_id: ClassId, ivar_name: IdentId) -> IvarId {
        let table = &mut self.classes[class_id].ivar_names;
        match table.get(&ivar_name) {
            Some(id) => *id,
            None => {
                let id = IvarId(table.len() as u32);
                table.insert(ivar_name, id);
                id
            }
        }
    }
}

#[test]
fn test_ivar() {
    let mut globals = Globals::new(0, false, true);
    let obj = Value::object(OBJECT_CLASS);
    assert_eq!(None, globals.store.get_ivar(obj, IdentId::INITIALIZE));
    assert!(
        globals
            .store
            .set_ivar(obj, IdentId::INITIALIZE, Value::i32(42))
            .is_ok()
    );
    assert_eq!(
        Some(Value::i32(42)),
        globals.store.get_ivar(obj, IdentId::INITIALIZE)
    );
}
