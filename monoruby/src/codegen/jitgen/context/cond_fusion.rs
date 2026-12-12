use super::*;

///
/// A conditional branch fused into the instruction whose result it
/// tests: the branch the instruction may emit itself, the flags it may
/// leave for the branch, and the branch already emitted by a dispatch.
///
#[derive(Default)]
pub(super) struct CondFusion {
    /// The conditional branch consuming the result of the instruction
    /// being lowered — see [`CondBrSink`].
    pub(super) sink: Option<CondBrSink>,
    /// Condition flags left for the following `CondBr` — see
    /// [`PendingFlags`]. A `Cell` because the inline generators that set it
    /// see the context only by shared reference.
    pub(super) flags: std::cell::Cell<Option<PendingFlags>>,
    /// `(pos, depth)` of an optimizable `CondBr` whose branch was already
    /// emitted at the end of every arm of the dispatch that produced its
    /// operand (`bind_merge`): the `CondBr` itself then emits nothing.
    pub(super) done: Option<(BcIndex, usize)>,
}
