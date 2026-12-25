use super::*;

#[allow(non_camel_case_types)]
pub(crate) enum InlineFuncInfo {
    InlineGen(Box<InlineGen>),
    /// A numeric binary operator / comparison generator, fired guard-free
    /// from the binop/cmp bytecode dispatchers under the basic-op license
    /// (and from `compile_method_call` for explicit sends). See
    /// [`InlineGenBinary`].
    InlineGenBinary(Box<InlineGenBinary>),
    /// A numeric unary operator generator, fired guard-free from the `UnOp`
    /// dispatcher under the basic-op license (and from
    /// `compile_method_call` for explicit sends). See [`InlineGenUnary`].
    InlineGenUnary(Box<InlineGenUnary>),
    CFunc_F_F(unsafe extern "C" fn(f64) -> f64),
    CFunc_FF_F(extern "C" fn(f64, f64) -> f64),
}

impl InlineFuncInfo {
    pub(crate) fn new_inline_gen(f: Box<InlineGen>) -> Self {
        InlineFuncInfo::InlineGen(f)
    }

    pub(crate) fn new_inline_gen_binary(f: Box<InlineGenBinary>) -> Self {
        InlineFuncInfo::InlineGenBinary(f)
    }

    pub(crate) fn new_inline_gen_unary(f: Box<InlineGenUnary>) -> Self {
        InlineFuncInfo::InlineGenUnary(f)
    }

    pub(crate) fn new_cfunc_f_f(f: unsafe extern "C" fn(f64) -> f64) -> Self {
        InlineFuncInfo::CFunc_F_F(f)
    }

    pub(crate) fn new_cfunc_ff_f(f: extern "C" fn(f64, f64) -> f64) -> Self {
        InlineFuncInfo::CFunc_FF_F(f)
    }
}

///
/// How a builtin treats its receiver: the escape summary the JIT consults
/// before eliding the allocation of an Array literal that flows into it as
/// the receiver (see `doc/escape_analysis.md`).
///
#[derive(Debug, Clone, Copy, Default)]
pub(crate) struct RecvEscape {
    ///
    /// The receiver does not escape: the builtin never mutates it, never
    /// stores it anywhere, and never returns it (or an Enumerator over it).
    /// Its elements may flow out, its identity may not. A literal of
    /// immediates (`[:a, :b].include?(x)`) can then be handed the literal's
    /// own template Array instead of a fresh copy.
    ///
    pub transparent: bool,
    ///
    /// An allocation-free lowering of the call (argument-less unless the op
    /// says otherwise, block-less) over the elements of a literal kept in
    /// frame slots (`[a, b].max`) or of a literal template (`[1, 2].size`).
    ///
    pub elements: Option<ElementsOp>,
}

impl RecvEscape {
    pub(crate) fn transparent() -> Self {
        Self {
            transparent: true,
            elements: None,
        }
    }

    pub(crate) fn elements(op: ElementsOp) -> Self {
        Self {
            transparent: true,
            elements: Some(op),
        }
    }
}

///
/// The element-wise lowerings of [`RecvEscape::elements`].
///
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum ElementsOp {
    /// `min` — compare the elements in place (`runtime::opt_array_min`).
    Min,
    /// `max` — likewise (`runtime::opt_array_max`).
    Max,
    /// `size` / `length` — the literal's length, a constant.
    Size,
    /// `empty?` — a constant.
    Empty,
    /// `first` — the first element (or nil).
    First,
    /// `last` — the last element (or nil).
    Last,
    /// `__values_pack` — what `rb_enum_values_pack` makes of the values a
    /// block was called with: `nil` for none, the value itself for one.
    /// Two or more are the Array, so the object is built there.
    ValuesPack,
    /// `__values_many` — the values a block was called with when there
    /// are three or more, else `nil`: what `yield(*xs)` still needs of
    /// them once `size`, `first` and `last` are read. The object is built
    /// only for three or more.
    ValuesMany,
    /// `Range#include?` / `member?` / `cover?` / `===` — the endpoint
    /// compare in place (`AsmInst::RangeCover`, `runtime::range_cover`).
    RangeCover,
    /// `Range#size` — closed form (`runtime::range_fold`).
    RangeSize,
    /// `Range#count` with no argument — likewise.
    RangeCount,
    /// `Range#sum` with no argument — likewise.
    RangeSum,
    /// `Range#begin` — the start endpoint.
    RangeBegin,
    /// `Range#end` — the end endpoint.
    RangeEndpoint,
    /// `Range#exclude_end?` — a constant.
    RangeExcludeEnd,
}

#[derive(Default)]
pub(crate) struct InlineTable {
    table: HashMap<FuncId, InlineFuncInfo>,
    /// The methods whose generator answers for a receiver of any class
    /// and representation (`BuiltinDef::any_receiver`), each with the
    /// address of its native body.
    any_receiver: HashMap<FuncId, usize>,
    /// The method names those methods are registered under, each with the
    /// native body it was first given. The index of a name is its bit in
    /// the classes' `NativeTargets`.
    any_receiver_names: Vec<(IdentId, usize)>,
}

impl InlineTable {
    pub fn get_inline(&self, func_id: FuncId) -> Option<&InlineFuncInfo> {
        self.table.get(&func_id)
    }

    pub(crate) fn add_inline(&mut self, func_id: FuncId, info: InlineFuncInfo) {
        self.table.insert(func_id, info);
    }

    pub(crate) fn set_any_receiver(
        &mut self,
        func_id: FuncId,
        body: BuiltinFn,
        names: impl Iterator<Item = IdentId>,
    ) {
        let body = body as usize;
        self.any_receiver.insert(func_id, body);
        for name in names {
            if !self.any_receiver_names.iter().any(|(n, _)| *n == name) {
                self.any_receiver_names.push((name, body));
            }
        }
        assert!(self.any_receiver_names.len() <= NativeTargets::BITS);
    }

    ///
    /// The bit that says in a class's `NativeTargets` that its instances
    /// call the any-receiver builtin *func_id* by *name*, or another
    /// registration of the same body. `None` when *func_id* is not the
    /// builtin that name stands for.
    ///
    pub(crate) fn native_target_bit(&self, name: IdentId, func_id: FuncId) -> Option<u32> {
        let body = self.any_receiver.get(&func_id)?;
        self.any_receiver_names
            .iter()
            .position(|entry| *entry == (name, *body))
            .map(|bit| bit as u32)
    }

    /// The method name that *bit* of a `NativeTargets` is about.
    pub(crate) fn native_target_name(&self, bit: u32) -> IdentId {
        self.any_receiver_names[bit as usize].0
    }

    ///
    /// The generator of *func_id*, if it may fire where all that is known
    /// of the receiver is that it resolves the call site's name to
    /// *func_id*: neither its class nor, within a class, its
    /// representation (an `Integer` may be a heap one there).
    ///
    pub(crate) fn any_receiver_gen(&self, func_id: FuncId) -> Option<&InlineGen> {
        if !self.any_receiver.contains_key(&func_id) {
            return None;
        }
        match self.table.get(&func_id)? {
            InlineFuncInfo::InlineGen(f) => Some(f),
            _ => None,
        }
    }

    ///
    /// Whether the inline form [`Self::any_receiver_gen`] gives for *a*
    /// is also *b*'s: two registrations of one native body
    /// (`Kernel#nil?` and `NilClass#nil?`), which a generator that stands
    /// for the body cannot tell apart.
    ///
    pub(crate) fn same_any_receiver_body(&self, a: FuncId, b: FuncId) -> bool {
        match (self.any_receiver.get(&a), self.any_receiver.get(&b)) {
            (Some(a), Some(b)) => a == b,
            _ => false,
        }
    }
}
