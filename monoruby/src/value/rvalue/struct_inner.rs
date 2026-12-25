use super::*;
use smallvec::{SmallVec, smallvec};

/// Number of slots stored INLINE in the [`StructInner`] (i.e. in the
/// RValue's `kind` union, no heap allocation). Must equal
/// [`ARRAY_INLINE_CAPA`] so the
/// `RVALUE_OFFSET_INLINE` / `RVALUE_OFFSET_ARY_CAPA` / `RVALUE_OFFSET_HEAP_PTR`
/// constants — computed by the vendored `smallvec` crate for
/// `SmallVec<[u64; 5]>` — apply identically here. SmallVec layout
/// depends only on the element-array size, and `Value` is the same
/// size as `u64`, so the constants are interchangeable.
pub const STRUCT_INLINE_SLOTS: usize = ARRAY_INLINE_CAPA;
const _: () = assert!(STRUCT_INLINE_SLOTS == 5);

/// Inner storage for `Struct` subclass instances. Slots live in a
/// fixed-size [`SmallVec`] so up to [`STRUCT_INLINE_SLOTS`] members
/// are stored inline (no heap allocation). Larger structs spill to
/// the heap, with the same layout `ArrayInner` uses for arrays.
///
/// Indexed by member position (matching `/members` order). All slots
/// are initialised to `Value::nil()` by `struct_alloc_func`;
/// `Struct#initialize` overwrites them positionally.
///
/// The struct is `repr(transparent)` over the SmallVec so the JIT can
/// reuse the existing `RVALUE_OFFSET_*` constants.
#[derive(Debug, Clone, PartialEq)]
#[repr(transparent)]
pub struct StructInner(SmallVec<[Value; STRUCT_INLINE_SLOTS]>);

impl StructInner {
    /// Whether dropping the slots frees anything: only a spilled buffer
    /// does. The sweep's test (`RValue::owns_memory`).
    #[inline(always)]
    pub(super) fn owns_buffer(&self) -> bool {
        self.0.spilled()
    }

    /// The bytes of the slots that are not in the cell.
    pub(super) fn memsize(&self) -> usize {
        if self.0.spilled() {
            self.0.capacity() * std::mem::size_of::<Value>()
        } else {
            0
        }
    }
}

impl alloc::GC<RValue> for StructInner {
    fn mark(&self, alloc: &mut Allocator<RValue>) {
        for v in self.0.iter() {
            v.mark(alloc);
        }
    }
}

impl StructInner {
    pub fn new(len: usize) -> Self {
        StructInner(smallvec![Value::nil(); len])
    }

    pub fn len(&self) -> usize {
        self.0.len()
    }

    pub fn get(&self, index: usize) -> Value {
        self.0[index]
    }

    pub fn try_get(&self, index: usize) -> Option<Value> {
        self.0.get(index).copied()
    }

    pub fn set(&mut self, index: usize, value: Value) {
        self.0[index] = value;
    }

    pub fn fill_nil(&mut self) {
        self.0.fill(Value::nil());
    }

    pub fn iter(&self) -> std::slice::Iter<'_, Value> {
        self.0.iter()
    }
}
