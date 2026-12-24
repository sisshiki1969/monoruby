use super::*;

/// Where an ARGF object is in its walk over the input streams.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum ArgfState {
    /// Before the first read decides between `$stdin` and the ARGV files.
    Init,
    /// Reading whatever `$stdin` is at each read: `ARGV` was empty when the
    /// first read looked. An end of file does not end this state, a name
    /// put into `ARGV` does (CRuby's `next_p == -1`).
    Stdin,
    /// Walking the file queue (a stream may or may not be open right now).
    Reading,
    /// Every input stream has been consumed.
    Done,
}

///
/// The native payload of an ARGF object (`ObjTy::ARGF`).
///
/// The process-wide `ARGF` shares the very array behind `ARGV` / `$*`
/// as its file queue; `ARGF.class.new(*names)` (mspec's `argf` helper)
/// builds instances with a queue of their own. All heap `Value`s here
/// are GC roots via [`ArgfInner::mark`].
///
#[derive(Debug, Clone)]
pub struct ArgfInner {
    /// The file-name queue (an Array value); names are shifted off the
    /// front as streams are consumed.
    pub argv: Value,
    /// The open stream: a `File` object, or what `$stdin` was.
    pub current: Option<Value>,
    /// Name of the stream `current` was opened from (a String;
    /// `"-"` for stdin). Survives the stream being closed so
    /// `ARGF.filename` keeps answering after EOF.
    pub filename: Option<Value>,
    /// Cumulative line number across every stream read so far.
    pub lineno: i64,
    /// The stream most recently retired by the walk, kept so
    /// `ARGF.file` still answers after the last file was consumed.
    pub last_current: Option<Value>,
    pub state: ArgfState,
    /// `set_encoding` arguments, remembered and re-applied to every
    /// stream opened after the call (CRuby keeps them the same way).
    pub enc_args: Vec<Value>,
    /// The current stream's resolved (external, internal) encoding
    /// pair, cached so the per-line reader skips the gvar + ivar
    /// resolution. Cleared whenever the stream or its encoding setup
    /// changes.
    pub cur_encs: Option<(Encoding, Option<Encoding>)>,
    pub binmode: bool,
    /// In-place-edit extension (`-i` / `ARGF.inplace_mode=`):
    /// `Some("")` = no backup, `Some(".bak")` = keep backups.
    pub inplace: Option<String>,
    /// The file an in-place walk is writing while `current` is being
    /// read: CRuby's `write_io` of the current file, which is what
    /// `ARGF.write` and its relatives write to — whatever `$stdout` has
    /// become since (#2175). Cleared when `current` is retired.
    pub inplace_out: Option<Value>,
}

impl ArgfInner {
    /// A fresh ARGF over `argv` (an Array of file-name Strings).
    pub fn new(argv: Value) -> Self {
        Self {
            argv,
            current: None,
            filename: None,
            lineno: 0,
            last_current: None,
            state: ArgfState::Init,
            enc_args: Vec::new(),
            cur_encs: None,
            binmode: false,
            inplace: None,
            inplace_out: None,
        }
    }

    pub(crate) fn mark(&self, alloc: &mut Allocator<RValue>) {
        self.argv.mark(alloc);
        if let Some(v) = self.current {
            v.mark(alloc);
        }
        if let Some(v) = self.last_current {
            v.mark(alloc);
        }
        if let Some(v) = self.inplace_out {
            v.mark(alloc);
        }
        if let Some(v) = self.filename {
            v.mark(alloc);
        }
        for v in &self.enc_args {
            v.mark(alloc);
        }
    }
}

impl ArgfInner {
    pub(super) fn memsize(&self) -> usize {
        std::mem::size_of::<Self>()
            + self.enc_args.capacity() * std::mem::size_of::<Value>()
            + self.inplace.as_ref().map_or(0, |s| s.capacity())
    }
}
