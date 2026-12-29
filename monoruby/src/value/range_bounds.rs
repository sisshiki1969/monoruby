//! Range arguments of builtins. As in CRuby's rb_range_beg_len, a value
//! that is not a range can still be an integer index. An out-of-bounds
//! range must never fall through to that conversion.

use super::*;
use crate::coerce::check_funcall;

/// The three policies of rb_range_beg_len (err = 0, 1, 2).
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum RangeMode {
    Read,
    ArrayWrite,
    StringWrite,
}

#[derive(Debug, PartialEq, Eq)]
pub(crate) enum RangeResolution {
    NotRange,
    OutOfBounds,
    Span { start: usize, len: usize },
}

/// The order of implicit conversions for an explicit start/length pair.
/// Ruby has already evaluated the argument expressions at the call site.
pub(crate) enum IndexOrder {
    StartFirst,
    LengthFirst,
}

/// The index, start/length and range forms shared by Array and String.
/// A missing length selects one element. A negative length is left for the
/// caller, since a read returns nil and a string assignment raises IndexError.
#[derive(Clone, Copy)]
pub(crate) struct IndexArgs {
    pub start: i64,
    pub len: Option<i64>,
}

impl IndexArgs {
    /// Check against the length *after* conversion. A span may start at
    /// the end of the receiver, but a single index must name an element.
    pub(crate) fn read_span(self, size: usize) -> Option<std::ops::Range<usize>> {
        let start = if self.start < 0 {
            size.checked_sub(self.start.unsigned_abs() as usize)?
        } else {
            self.start as usize
        };
        let available = size.checked_sub(start)?;
        let len = match self.len {
            Some(len) => usize::try_from(len).ok()?.min(available),
            None if available == 0 => return None,
            None => 1,
        };
        Some(start..start + len)
    }
}

/// Endpoints after coercion, before negative indices are resolved.
struct RangeBounds {
    start: Option<i64>,
    end: Option<i64>,
    exclude_end: bool,
}

impl RangeBounds {
    fn convert(
        vm: &mut Executor,
        globals: &mut Globals,
        start: Value,
        end: Value,
        exclude_end: bool,
    ) -> Result<Self> {
        // Both conversions precede the bounds check, even for a bad start.
        let mut bound = |v: Value| {
            if v.is_nil() {
                Ok(None)
            } else {
                v.num2long(vm, globals).map(Some)
            }
        };
        Ok(Self {
            start: bound(start)?,
            end: bound(end)?,
            exclude_end,
        })
    }

    /// rb_range_component_beg_len. Only array writes may grow past size.
    fn normalize(self, size: usize, mode: RangeMode) -> Option<(usize, usize)> {
        let size = size as i64;
        let mut start = self.start.unwrap_or(0);
        if start < 0 {
            start += size;
        }
        if start < 0 || (mode != RangeMode::ArrayWrite && start > size) {
            return None;
        }
        // Resolve negative endpoints before making the end exclusive.
        // An endless range always reaches the end, even with three dots.
        let end = match self.end {
            None => size,
            Some(end) => {
                let end = if end < 0 { end + size } else { end };
                end.wrapping_add(i64::from(!self.exclude_end))
            }
        };
        // CRuby uses signed long arithmetic, including at LONG_MAX.
        // Clamp the resulting count so even a wrapped end stays in bounds.
        let mut len = end.wrapping_sub(start).max(0);
        if mode != RangeMode::ArrayWrite {
            len = len.min(size - start);
        }
        Some((start as usize, len as usize))
    }
}

impl Value {
    /// Only a lone non-Fixnum can be a range here. Defer computing the
    /// character count until we actually need to probe for one. None means
    /// an out-of-bounds range in read mode.
    pub(crate) fn index_args(
        self,
        vm: &mut Executor,
        globals: &mut Globals,
        length: Option<Value>,
        order: IndexOrder,
        size: impl FnOnce() -> usize,
        mode: RangeMode,
    ) -> Result<Option<IndexArgs>> {
        let (start, len) = if let Some(length) = length {
            let (start, len) = match order {
                IndexOrder::StartFirst => {
                    (self.num2long(vm, globals)?, length.num2long(vm, globals)?)
                }
                IndexOrder::LengthFirst => {
                    let len = length.num2long(vm, globals)?;
                    (self.num2long(vm, globals)?, len)
                }
            };
            (start, Some(len))
        } else if let Some(idx) = self.try_fixnum() {
            (idx, None)
        } else {
            match self.range_beg_len(vm, globals, size(), mode)? {
                RangeResolution::Span { start, len } => (start as i64, Some(len as i64)),
                RangeResolution::NotRange => (self.num2long(vm, globals)?, None),
                RangeResolution::OutOfBounds => return Ok(None),
            }
        };
        Ok(Some(IndexArgs { start, len }))
    }

    /// The caller supplies the length observed before any Ruby callbacks.
    pub(crate) fn range_beg_len(
        self,
        vm: &mut Executor,
        globals: &mut Globals,
        size: usize,
        mode: RangeMode,
    ) -> Result<RangeResolution> {
        let bounds = if let Some(range) = self.is_range() {
            RangeBounds::convert(vm, globals, range.start(), range.end(), range.exclude_end())?
        } else if self.ty() == Some(ObjTy::ARITHMETIC_SEQUENCE) {
            return Ok(RangeResolution::NotRange);
        } else {
            // rb_range_values: ask for all three components before trying
            // to_int. Each answer may be a fresh object that only we hold.
            let bounds = vm.with_temp_scope(|vm| -> Result<Option<RangeBounds>> {
                let Some(start) = check_funcall(vm, globals, self, IdentId::get_id("begin"))?
                else {
                    return Ok(None);
                };
                vm.temp_push(start);
                let Some(end) = check_funcall(vm, globals, self, IdentId::get_id("end"))? else {
                    return Ok(None);
                };
                vm.temp_push(end);
                let Some(excl) = check_funcall(vm, globals, self, IdentId::get_id("exclude_end?"))?
                else {
                    return Ok(None);
                };
                RangeBounds::convert(vm, globals, start, end, excl.as_bool()).map(Some)
            })?;
            let Some(bounds) = bounds else {
                return Ok(RangeResolution::NotRange);
            };
            bounds
        };
        match bounds.normalize(size, mode) {
            Some((start, len)) => Ok(RangeResolution::Span { start, len }),
            None if mode == RangeMode::Read => Ok(RangeResolution::OutOfBounds),
            None => {
                let shown = crate::builtins::encoding::rb_inspect(vm, globals, self)?;
                Err(MonorubyErr::rangeerr(format!(
                    "{} out of range",
                    String::from_utf8_lossy(shown.as_rstring_inner().as_bytes())
                )))
            }
        }
    }
}
