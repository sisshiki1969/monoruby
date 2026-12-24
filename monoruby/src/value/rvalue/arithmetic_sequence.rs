use super::*;

pub const AS_BEGIN_OFFSET: usize =
    RVALUE_OFFSET_KIND + std::mem::offset_of!(ArithmeticSequenceInner, begin);
pub const AS_END_OFFSET: usize =
    RVALUE_OFFSET_KIND + std::mem::offset_of!(ArithmeticSequenceInner, end);
pub const AS_STEP_OFFSET: usize =
    RVALUE_OFFSET_KIND + std::mem::offset_of!(ArithmeticSequenceInner, step);
pub const AS_EXCLUDE_END_OFFSET: usize =
    RVALUE_OFFSET_KIND + std::mem::offset_of!(ArithmeticSequenceInner, exclude_end);

#[derive(Debug, Clone, PartialEq)]
#[repr(C)]
pub struct ArithmeticSequenceInner {
    begin: Value,
    end: Value,
    step: Value,
    exclude_end: u32,
    /// How the sequence was made and the Enumerators it built, boxed:
    /// the payload sits inline in the cell, which has no room for them.
    /// `None` until the first of them is set.
    aux: Option<Box<ArithSeqAux>>,
}

/// What an ArithmeticSequence keeps besides its progression (CRuby keeps
/// the first four in the C struct).
#[derive(Debug, Clone, PartialEq)]
pub struct ArithSeqAux {
    /// The origin `#inspect` reports and `__source_enum` calls: the
    /// receiver (nil = none recorded), the method name (a Symbol), the
    /// positional arguments as written (an Array) and the keywords as
    /// written (a Hash, or nil).
    pub receiver: Value,
    pub meth: Value,
    pub args: Value,
    pub kw: Value,
    /// The Enumerators the sequence builds on demand
    /// (builtins/arithmetic_sequence.rb `__enum`, `__source_enum`;
    /// `Backing` in builtins/enumerator.rs).
    pub each_enum: Option<Value>,
    pub source_enum: Option<Value>,
}

impl Default for ArithSeqAux {
    fn default() -> Self {
        Self {
            receiver: Value::nil(),
            meth: Value::nil(),
            args: Value::nil(),
            kw: Value::nil(),
            each_enum: None,
            source_enum: None,
        }
    }
}

impl GC<RValue> for ArithmeticSequenceInner {
    fn mark(&self, alloc: &mut Allocator<RValue>) {
        self.begin.mark(alloc);
        self.end.mark(alloc);
        self.step.mark(alloc);
        if let Some(aux) = &self.aux {
            aux.receiver.mark(alloc);
            aux.meth.mark(alloc);
            aux.args.mark(alloc);
            aux.kw.mark(alloc);
            if let Some(v) = aux.each_enum {
                v.mark(alloc);
            }
            if let Some(v) = aux.source_enum {
                v.mark(alloc);
            }
        }
    }
}

impl ArithmeticSequenceInner {
    pub fn new(begin: Value, end: Value, step: Value, exclude_end: bool) -> Self {
        ArithmeticSequenceInner {
            begin,
            end,
            step,
            exclude_end: if exclude_end { 1 } else { 0 },
            aux: None,
        }
    }

    pub fn aux(&self) -> Option<&ArithSeqAux> {
        self.aux.as_deref()
    }

    /// The aux record, made on first use.
    pub fn aux_mut(&mut self) -> &mut ArithSeqAux {
        self.aux.get_or_insert_with(Default::default)
    }

    /// The recorded receiver, if any (`1` of `1.step(3)`).
    pub fn receiver(&self) -> Option<Value> {
        self.aux().map(|a| a.receiver).filter(|v| !v.is_nil())
    }

    /// The Enumerator built for `source` (`__source_enum`) or for
    /// `#each` (`__enum`), if it has been.
    pub fn cached_enum(&self, source: bool) -> Option<Value> {
        let aux = self.aux()?;
        if source { aux.source_enum } else { aux.each_enum }
    }

    pub fn begin(&self) -> Value {
        self.begin
    }

    pub fn end(&self) -> Value {
        self.end
    }

    pub fn step(&self) -> Value {
        self.step
    }

    pub fn exclude_end(&self) -> bool {
        self.exclude_end != 0
    }
}

impl ArithmeticSequenceInner {
    pub(super) fn memsize(&self) -> usize {
        self.aux.as_ref().map_or(0, |_| std::mem::size_of::<ArithSeqAux>())
    }
}
