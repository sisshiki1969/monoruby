//!
//! The global method cache: `(class, name)` → method-table entry under
//! a class version, with a direct-mapped front.
//!

use super::*;

/// Slots of [`GlobalMethodCache::front`] (a power of two).
const METHOD_CACHE_FRONT_SIZE: usize = 1024;

/// One slot of the direct-mapped front of the global method cache.
#[derive(Clone)]
struct MethodCacheSlot {
    /// `(name << 32) | class`; `u64::MAX` for a slot never written.
    key: u64,
    /// The class version the slot was written under.
    version: u32,
    entry: Option<MethodTableEntry>,
}

impl MethodCacheSlot {
    const EMPTY: Self = Self {
        key: u64::MAX,
        version: 0,
        entry: None,
    };
}

///
/// What `(class, name)` resolved to under the current class version.
///
/// A direct-mapped table sits in front of the hash map: an uncached call
/// from native code (`rb_funcall`, an iterator calling `each`, …) asks for
/// the same few pairs again and again, and a slot compare is a fraction of
/// a hashed probe. A slot carries the version it was written under, so a
/// version change needs no sweep of it; the map behind it is cleared as
/// before.
///
pub(super) struct GlobalMethodCache {
    version: u32,
    front: Box<[MethodCacheSlot]>,
    cache: HashMap<(IdentId, ClassId), Option<MethodTableEntry>>,
    #[cfg(feature = "profile")]
    /// Stats for global method cache access.
    global_method_cache_stats: HashMap<(ClassId, IdentId), usize>,
    #[cfg(feature = "profile")]
    /// Stats for method cache miss.
    method_exprolation_stats: HashMap<(ClassId, IdentId), usize>,
}

impl Default for GlobalMethodCache {
    fn default() -> Self {
        Self {
            version: 0,
            front: vec![MethodCacheSlot::EMPTY; METHOD_CACHE_FRONT_SIZE].into_boxed_slice(),
            cache: HashMap::default(),
            #[cfg(feature = "profile")]
            global_method_cache_stats: HashMap::default(),
            #[cfg(feature = "profile")]
            method_exprolation_stats: HashMap::default(),
        }
    }
}

impl GlobalMethodCache {
    pub(super) fn front_key(class_id: ClassId, name: IdentId) -> u64 {
        ((name.get() as u64) << 32) | class_id.u32() as u64
    }

    pub(super) fn front_index(key: u64) -> usize {
        (key.wrapping_mul(0x9E37_79B9_7F4A_7C15) >> (64 - METHOD_CACHE_FRONT_SIZE.trailing_zeros()))
            as usize
    }

    #[inline]
    pub(super) fn get(
        &mut self,
        class_id: ClassId,
        name: IdentId,
        class_version: u32,
    ) -> Option<Option<&MethodTableEntry>> {
        let key = Self::front_key(class_id, name);
        let index = Self::front_index(key);
        // A profiling build counts every access, in the slow path.
        #[cfg(not(feature = "profile"))]
        if self.front[index].key == key && self.front[index].version == class_version {
            return Some(self.front[index].entry.as_ref());
        }
        self.get_slow(class_id, name, class_version, key, index)
    }

    #[inline(never)]
    pub(super) fn get_slow(
        &mut self,
        class_id: ClassId,
        name: IdentId,
        class_version: u32,
        key: u64,
        index: usize,
    ) -> Option<Option<&MethodTableEntry>> {
        #[cfg(feature = "profile")]
        {
            match self.global_method_cache_stats.get_mut(&(class_id, name)) {
                Some(c) => *c += 1,
                None => {
                    self.global_method_cache_stats.insert((class_id, name), 1);
                }
            }
        }
        if self.version != class_version {
            self.cache.clear();
            self.version = class_version;
            return None;
        }
        let entry = self.cache.get(&(name, class_id))?;
        self.front[index] = MethodCacheSlot {
            key,
            version: class_version,
            entry: entry.clone(),
        };
        Some(self.front[index].entry.as_ref())
    }

    pub(super) fn insert(
        &mut self,
        key: (IdentId, ClassId),
        class_version: u32,
        entry: Option<MethodTableEntry>,
    ) {
        #[cfg(feature = "profile")]
        {
            match self.method_exprolation_stats.get_mut(&(key.1, key.0)) {
                Some(c) => *c += 1,
                None => {
                    self.method_exprolation_stats.insert((key.1, key.0), 1);
                }
            }
        }
        self.version = class_version;
        let front_key = Self::front_key(key.1, key.0);
        self.front[Self::front_index(front_key)] = MethodCacheSlot {
            key: front_key,
            version: class_version,
            entry: entry.clone(),
        };
        self.cache.insert(key, entry);
    }

    #[cfg(feature = "profile")]
    pub(super) fn clear_stats(&mut self) {
        self.global_method_cache_stats.clear();
        self.method_exprolation_stats.clear();
    }

    #[cfg(feature = "profile")]
    pub(super) fn global_method_cache_stats(&self) -> Vec<(&(ClassId, IdentId), &usize)> {
        self.global_method_cache_stats.iter().collect()
    }

    #[cfg(feature = "profile")]
    pub(super) fn method_exprolation_stats(&self) -> Vec<(&(ClassId, IdentId), &usize)> {
        self.method_exprolation_stats.iter().collect()
    }
}

#[cfg(test)]
mod tests {
    use crate::Globals;

    ///
    /// The direct-mapped front of the global method cache answers only
    /// for its own `(class, name)` pair under the version it was written
    /// at, and a pair whose slot a colliding pair took is answered by the
    /// map behind it and put back in front.
    ///
    #[test]
    fn method_cache_front_is_keyed_by_pair_and_version() {
        use super::{ClassId, FLOAT_CLASS, GlobalMethodCache, INTEGER_CLASS, IdentId};
        let globals = Globals::new_test();
        let to_s = IdentId::get_id("to_s");
        let entry = globals.store.search_method_by_class_id(INTEGER_CLASS, to_s);
        assert!(entry.is_some());

        let mut cache = GlobalMethodCache::default();
        assert_eq!(cache.get(INTEGER_CLASS, to_s, 5), None);
        cache.insert((to_s, INTEGER_CLASS), 5, entry.clone());
        assert_eq!(cache.get(INTEGER_CLASS, to_s, 5), Some(entry.as_ref()));
        assert_eq!(cache.get(FLOAT_CLASS, to_s, 5), None);

        // A class whose pair lands on the same slot evicts it from the
        // front; the map still answers, and the slot is refilled.
        let index =
            GlobalMethodCache::front_index(GlobalMethodCache::front_key(INTEGER_CLASS, to_s));
        let other = (1000..)
            .map(ClassId::new)
            .find(|c| {
                GlobalMethodCache::front_index(GlobalMethodCache::front_key(*c, to_s)) == index
            })
            .unwrap();
        cache.insert((to_s, other), 5, None);
        assert_eq!(cache.get(other, to_s, 5), Some(None));
        assert_eq!(
            cache.front[index].key,
            GlobalMethodCache::front_key(other, to_s)
        );
        assert_eq!(cache.get(INTEGER_CLASS, to_s, 5), Some(entry.as_ref()));
        assert_eq!(
            cache.front[index].key,
            GlobalMethodCache::front_key(INTEGER_CLASS, to_s)
        );

        // A newer class version answers nothing, the front included.
        assert_eq!(cache.get(INTEGER_CLASS, to_s, 6), None);
        assert_eq!(cache.get(INTEGER_CLASS, to_s, 6), None);
    }
}
