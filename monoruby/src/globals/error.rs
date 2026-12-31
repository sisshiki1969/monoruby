use crate::ast::{Loc, ParseErr, ParseErrDiagnostics, SourceInfoRef};
use crate::value::{Encoding, RStringInner};

/// Reserved message of the internal [`MonorubyErr::signal_interrupt`]
/// marker error. Chosen to be unmistakable if a bug ever lets it leak to
/// Ruby as a RuntimeError.
pub(crate) const SIGNAL_INTERRUPT_MSG: &str = "__monoruby_signal_interrupt__";

/// Reserved message of the internal [`MonorubyErr::would_block_interrupt`]
/// marker error (see there). Chosen to be unmistakable if a bug ever lets
/// it leak to Ruby as a RuntimeError.
pub(crate) const WOULD_BLOCK_INTERRUPT_MSG: &str = "__monoruby_would_block_interrupt__";

/// The `payload` tag [`MonorubyErr::invalid_byte_sequence_error_detail`]
/// uses, and the ivars `Executor::take_ex_obj` fills from the Array it
/// carries, in order.
pub(crate) const ENC_ERR_PAYLOAD: &str = "enc_err";

/// The `payload` tag of a `SystemCallError` that is to end the process
/// by a signal when it goes uncaught: an `EPIPE` on a write to `STDOUT`
/// carries `SIGPIPE` (CRuby's `rb_sys_fail_on_write` sets the hidden
/// `signo` ivar when the stream has `FMODE_SIGNAL_ON_EPIPE`).
/// `Executor::take_ex_obj` stores it as the hidden ivar [`SIGNO_IVAR`].
pub(crate) const SIGNO_PAYLOAD: &str = "signo";

/// The hidden ivar a materialized `SystemCallError` keeps the
/// [`SIGNO_PAYLOAD`] signal in (CRuby's `id_signo`, likewise invisible
/// to `#instance_variables`).
pub(crate) const SIGNO_IVAR: &str = "/signo";

/// The `payload` tag of an OS error out of the IO layer, which has no
/// `Store` to find its `Errno` class in: a RuntimeError carrying the
/// errno, already worded as CRuby words it, that the IO builtins turn
/// into its class (see [`MonorubyErr::os_error_pending`]).
pub(crate) const OS_ERRNO_PAYLOAD: &str = "os_errno";

/// The `payload` tag of the SyntaxError of a source that does not
/// parse: the path String of that source, `SyntaxError#path`.
pub(crate) const SYNTAX_PATH_PAYLOAD: &str = "syntax_path";

/// The `payload` tag of a SyntaxError of the bytecode compiler
/// ([`MonorubyErr::compile_error`]): the same String, which is the whole
/// backtrace as well.
pub(crate) const COMPILE_ERROR_PAYLOAD: &str = "compile_error";

/// The `payload` tag of a NameError whose `#name` is not the Symbol of
/// its kind but the Value carried here — the String `undef_method`
/// reports (see [`MonorubyErr::undef_method_name_error`]).
pub(crate) const NAME_PAYLOAD: &str = "name";

/// The `Encoding::InvalidByteSequenceError` accessors, in the order the
/// [`ENC_ERR_PAYLOAD`] Array packs them.
pub(crate) const ENC_ERR_IVARS: [&str; 5] = [
    "/source_encoding_name",
    "/destination_encoding_name",
    "/error_bytes",
    "/readagain_bytes",
    "/incomplete_input",
];

use super::*;

/// The report text [`MonorubyErr::render_report_messages`] left on
/// *obj*, if it rendered one.
///
/// The bytes as they are: CRuby writes the message to stderr whatever
/// its encoding and whether or not it is valid there (#2246).
fn report_message(store: &Store, obj: Value) -> Option<Vec<u8>> {
    let msg = store.get_ivar(obj, IdentId::get_id("/__report"))?;
    Some(msg.is_rstring()?.as_bytes().to_vec())
}

thread_local! {
    /// Where the report of an uncaught exception goes while
    /// [`MonorubyErr::render_report`] collects it, rather than to fd 2.
    static REPORT_SINK: std::cell::RefCell<Option<Vec<u8>>> =
        const { std::cell::RefCell::new(None) };
}

/// Write `bytes` to the process's stderr as they are (or to the report
/// being collected).
fn write_stderr(bytes: &[u8]) {
    use std::io::Write;
    let collected = REPORT_SINK.with(|sink| match &mut *sink.borrow_mut() {
        Some(buf) => {
            buf.extend_from_slice(bytes);
            true
        }
        None => false,
    });
    if !collected {
        let _ = std::io::stderr().lock().write_all(bytes);
    }
}

/// `prefix: message\n`, written as bytes.
fn write_report_line(prefix: &str, message: &[u8]) {
    let mut line = Vec::with_capacity(prefix.len() + message.len() + 3);
    line.extend_from_slice(prefix.as_bytes());
    line.extend_from_slice(b": ");
    line.extend_from_slice(message);
    line.push(b'\n');
    write_stderr(&line);
}

/// The string backtrace stored on an exception object (`/backtrace`
/// ivar: installed by `#set_backtrace` / the third `raise` argument, or
/// memoized by `Exception#backtrace`). `None` when absent, cleared, or
/// not an array of strings.
pub(crate) fn backtrace_strings(store: &Store, obj: Value) -> Option<Vec<String>> {
    let bt = store.get_ivar(obj, IdentId::get_id("/backtrace"))?;
    let arr = bt.try_array_ty()?;
    let v: Vec<String> = arr
        .iter()
        .filter_map(|e| e.is_str().map(|s| s.to_string()))
        .collect();
    if v.is_empty() { None } else { Some(v) }
}

/// Print a report from pre-rendered backtrace strings: the first entry
/// is the header location, the rest `\tfrom` lines (honouring
/// `--backtrace-limit=N`).
fn show_string_backtrace(bt: &[String], error_message: &[u8]) {
    write_report_line(&bt[0], error_message);
    let rest = &bt[1..];
    let limit = crate::globals::backtrace_limit().unwrap_or(usize::MAX);
    for (i, line) in rest.iter().enumerate() {
        if i >= limit {
            write_stderr(format!("\t ... {} levels...\n", rest.len() - i).as_bytes());
            break;
        }
        write_stderr(format!("\tfrom {line}\n").as_bytes());
    }
}

/// Print `trace`'s caller frames (everything after the header entry) as
/// `\tfrom <location>` lines, honouring `--backtrace-limit=N`: after N
/// frames the rest collapse into `\t ... K levels...`.
fn show_trace_rest(store: &Store, trace: &[TraceEntry]) {
    if trace.len() <= 1 {
        return;
    }
    let rest = &trace[1..];
    let limit = crate::globals::backtrace_limit().unwrap_or(usize::MAX);
    for (i, entry) in rest.iter().enumerate() {
        if i >= limit {
            write_stderr(format!("\t ... {} levels...\n", rest.len() - i).as_bytes());
            break;
        }
        write_stderr(format!("\tfrom {}\n", store.trace_entry_location(entry)).as_bytes());
    }
}

/// One backtrace frame: its source location (`None` for a native frame
/// with no resolvable call site), its function, and the
/// [`Store::label_hint`] of the frame's `self`, which picks the label of
/// a function owned by several modules (`M.f` and `M#f` for
/// `module_function`'s two copies).
pub type TraceEntry = (
    Option<(Loc, SourceInfoRef)>,
    Option<FuncId>,
    Option<ClassId>,
);

///
/// Exception information which is stored in *Executor*.
///
/// A pointer to its contents ([`ErrorBody`], about 200 bytes), so that a
/// `Result<Value>` is two words and comes back in registers. Held by
/// value, the contents came back through a slot of the caller's frame,
/// which every function that passes a `Result` on with `?` reserved: the
/// frames of the builtins were 600 to 1,000 bytes, and a recursion
/// through them reached a fraction of the depth it reaches on CRuby
/// (#2960).
///
#[derive(Debug, Clone, PartialEq)]
pub struct MonorubyErr {
    body: Box<ErrorBody>,
}

// `Result<Value>` in registers is what the box is for.
const _: () = assert!(std::mem::size_of::<Result<Value>>() == 16);

///
/// A message put together from Strings of several encodings: ASCII text goes
/// into anything, the first text that is not ASCII gives the message its
/// encoding, and text in another encoding is converted to it, with a
/// replacement for what does not map.
///
/// CRuby agrees as long as the texts share an encoding. Where they do not,
/// its message holds the bytes of both under one of the two encodings, or
/// raises Encoding::CompatibilityError when it is read (a NameError's).
///
#[derive(Default)]
pub(crate) struct MessageBuf {
    text: Vec<u8>,
    /// `None` while the text is ASCII.
    enc: Option<Encoding>,
}

impl MessageBuf {
    pub(crate) fn push_ascii(&mut self, text: &str) {
        debug_assert!(text.is_ascii());
        self.text.extend_from_slice(text.as_bytes());
    }

    /// [`Self::push`] of the only text not of our own, which gives the
    /// message its encoding: nothing to convert.
    fn push_first(&mut self, text: &[u8], enc: Encoding) {
        debug_assert!(self.enc.is_none() && enc.is_ascii_compatible());
        if !text.is_ascii() {
            self.enc = Some(enc);
        }
        self.text.extend_from_slice(text);
    }

    pub(crate) fn push(&mut self, store: &Store, text: &[u8], enc: Encoding) {
        if text.is_ascii() && enc.is_ascii_compatible() {
            self.text.extend_from_slice(text);
            return;
        }
        let dst = match self.enc {
            Some(dst) => dst,
            None if enc.is_ascii_compatible() => *self.enc.insert(enc),
            // It can be mixed with nothing.
            None => *self.enc.insert(Encoding::UTF8),
        };
        if dst == enc {
            self.text.extend_from_slice(text);
            return;
        }
        let opts = crate::value::transcode::TranscodeOpts {
            invalid_replace: true,
            undef_replace: true,
            ..Default::default()
        };
        match crate::value::transcode_bytes_with_opts(text, enc, dst, &opts, store) {
            Ok(converted) => self.text.extend_from_slice(&converted),
            Err(_) => self.text.extend_from_slice(text),
        }
    }

    /// `ErrorBody`'s `message` and `raw_message`.
    pub(crate) fn into_message(self) -> (String, Option<(Vec<u8>, Encoding)>) {
        let enc = self.enc.unwrap_or(Encoding::UTF8);
        match String::from_utf8(self.text) {
            Ok(message) if enc == Encoding::UTF8 => (message, None),
            Ok(message) => {
                let raw = message.clone().into_bytes();
                (message, Some((raw, enc)))
            }
            Err(err) => {
                let raw = err.into_bytes();
                (String::from_utf8_lossy(&raw).into_owned(), Some((raw, enc)))
            }
        }
    }
}

/// What a `SystemCallError` names after the description of its errno: text
/// of monoruby's own, or a path as the program gave it, which keeps its
/// encoding in the message.
pub(crate) trait ErrnoText {
    fn push_to(&self, buf: &mut MessageBuf, store: &Store);
}

impl<T: ErrnoText + ?Sized> ErrnoText for &T {
    fn push_to(&self, buf: &mut MessageBuf, store: &Store) {
        (**self).push_to(buf, store)
    }
}

impl ErrnoText for str {
    fn push_to(&self, buf: &mut MessageBuf, store: &Store) {
        buf.push(store, self.as_bytes(), Encoding::UTF8)
    }
}

impl ErrnoText for String {
    fn push_to(&self, buf: &mut MessageBuf, store: &Store) {
        self.as_str().push_to(buf, store)
    }
}

impl ErrnoText for (&[u8], Encoding) {
    fn push_to(&self, buf: &mut MessageBuf, store: &Store) {
        buf.push(store, self.0, self.1)
    }
}

impl MonorubyErr {
    /// The bytes of the error's box, message and trace.
    pub(crate) fn memsize(&self) -> usize {
        std::mem::size_of::<ErrorBody>()
            + self.body.message.capacity()
            + self.body.trace.capacity() * std::mem::size_of::<TraceEntry>()
    }
}

impl std::ops::Deref for MonorubyErr {
    type Target = ErrorBody;
    #[inline(always)]
    fn deref(&self) -> &ErrorBody {
        &self.body
    }
}

impl std::ops::DerefMut for MonorubyErr {
    #[inline(always)]
    fn deref_mut(&mut self) -> &mut ErrorBody {
        &mut self.body
    }
}

const NO_KEYWORDS_ACCEPTED: &str = "no keywords accepted";

/// How far the message of a FrozenError is.
///
/// CRuby's `rb_error_frozen_object` shows the receiver with `rb_inspect`,
/// which calls its `inspect` method. Most of the places that find an
/// object frozen have no `Executor` to call a method with, so
/// [`MonorubyErr::cant_modify_frozen`] writes the builtin rendering and
/// leaves the error `Unshown`; the first place the error passes that can
/// run Ruby asks the method (`Executor::show_frozen_receiver`).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum FrozenReceiver {
    /// The message is final.
    Shown,
    /// The receiver's `inspect` has not been asked yet: the bytes
    /// `at..end` of the message are the builtin rendering.
    Unshown { at: u32, end: u32 },
    /// The receiver's `inspect` is running for this error. A second
    /// FrozenError of the same receiver raised meanwhile shows ` ...`
    /// instead (CRuby's `rb_exec_recursive`).
    Showing,
}

/// What a [`MonorubyErr`] points to; its fields and methods are reached
/// through the `MonorubyErr`.
#[derive(Debug, Clone, PartialEq)]
pub struct ErrorBody {
    pub kind: MonorubyErrKind,
    pub message: String,
    pub trace: Vec<TraceEntry>,
    /// When re-raising an existing exception object, the original
    /// `Value`. `Executor::take_ex_obj` returns this object instead of
    /// materialising a fresh one, preserving the object's identity and
    /// its instance variables (CRuby `raise exc` re-raises `exc` itself).
    pub original: Option<Value>,
    /// Set once `:raise` has been announced for this exception (or must
    /// not be): the internal re-raise that carries it out of an `ensure`
    /// or past the `rescue` clauses that did not match is the same raise
    /// going on (`builtins/tracepoint.rs`).
    pub(crate) raise_traced: bool,
    /// Set once the error has left the stack it was raised on (a Fiber's,
    /// a Thread's): its backtrace is that stack's and takes no frame of
    /// the code the error goes on through ([`MonorubyErr::seal_trace`]).
    pub(crate) trace_sealed: bool,
    /// Whether the message of a FrozenError the interpreter built still
    /// shows its receiver in the builtin form ([`FrozenReceiver`]).
    pub(crate) frozen_receiver: FrozenReceiver,
    /// An explicitly given `cause:` keyword (`Some(nil)` for `cause: nil`).
    /// When set, `take_ex_obj` records it as the exception's cause and
    /// suppresses the implicit `$!` chaining.
    pub explicit_cause: Option<Value>,
    /// `$!` as it was when this exception was raised, noted by the first
    /// rescue clause the exception left on its way up (`handle_error`):
    /// that clause puts `$!` back as it leaves, and the implicit cause is
    /// only read when the exception object is made, at the catch
    /// (`Executor::chain_cause`). `None`: no clause was left yet, so `$!`
    /// still is what it was at the raise.
    pub(crate) handled_at_raise: Option<Value>,
    /// Kind-specific extra data, surfaced as ivars when the exception
    /// object is materialized (`take_ex_obj`): for `LocalJumpError` the
    /// jump value + reason (`"return"`, …) → `#exit_value` / `#reason`;
    /// for `StopIteration` the iterator return value + `"result"` →
    /// `#result`; for `Encoding::InvalidByteSequenceError` the five
    /// fields of [`ENC_ERR_IVARS`], as an Array.
    pub(crate) payload: Option<(Value, &'static str)>,
    /// The exact message bytes and their encoding, when a plain UTF-8
    /// `String` would not reproduce them — an Errno message carrying a
    /// binary path, or a message given as a String in some other
    /// encoding. `message` then holds the lossy rendering for Rust-side
    /// display, while `Exception#to_s` materializes these bytes in that
    /// encoding (CRuby keeps the message String exactly as given).
    pub(crate) raw_message: Option<(Vec<u8>, crate::value::Encoding)>,
    /// Set when no message was ever given: `#message` is then the
    /// exception class's name, and this holds the class to take it from.
    ///
    /// The name is *not* built here. Both `Class#new` halves used to build
    /// it — the allocator seeded it and `Exception#initialize` overwrote it
    /// with the same string — which made allocating an exception cost two
    /// class-name renderings that almost nothing reads. The read paths
    /// render it instead, via `message_with`.
    pub(crate) default_message_class: Option<ClassId>,
    /// Where a NameError / NoMethodError message shows the name it is
    /// about, as `(start, length)` in bytes of `message`.
    ///
    /// CRuby keeps such a message as a format and its arguments
    /// (`NameError::message`, `name_err_mesg_to_str`) and renders the
    /// name with `rb_obj_as_string` every time the message is read, so
    /// a redefined `Symbol#to_s` shows in it, is called again per read,
    /// and may raise out of `Exception#message` (#1954). Here the
    /// message is built once with the name as it is, and
    /// `Exception#to_s` swaps this span for the answer of that `to_s`.
    /// `None` for a message the name is not part of — every message a
    /// program gave itself (`NameError.new(msg, name)`).
    pub(crate) name_span: Option<(u32, u32)>,
    /// Where a NameError / NoMethodError message shows the class or
    /// module it is about, as `(start, length)` in bytes of `message`.
    ///
    /// The other half of the format CRuby renders on every read
    /// (`name_err_mesg_to_str`): a class is shown by calling its `name`
    /// and, when that answers nil, its `inspect` — the program's own
    /// methods when it defines them, and whatever the class is called
    /// by then (#2018). The message here is built with the name the
    /// class table has, and `Exception#to_s` swaps this span for what
    /// the class answers. The class is the error's receiver when that
    /// is a class or module, and the receiver's class otherwise (`an
    /// instance of C`). `None` when the message shows no class that
    /// way.
    pub(crate) class_span: Option<(u32, u32)>,
    /// Whether the message is one the program gave (`raise "x"`,
    /// `Exception#initialize`, `#exception(msg)`, a `Marshal.load`ed
    /// `mesg`) rather than one the interpreter built.
    ///
    /// CRuby builds its own messages with `rb_sprintf` — BINARY while
    /// they are all ASCII — or, for a NameError / NoMethodError, as a
    /// `NameError::message` that renders US-ASCII; a message the
    /// program gave keeps its own String (#2013). See
    /// `exception::message_value`.
    pub(crate) given_message: bool,
    /// The instance variables the exception had when it was first
    /// raised, as a bit per slot of its class's ivar table (slots past
    /// 63 count as present). CRuby sets `bt_locations` at the raise, so
    /// `Marshal.dump` writes an ivar set later after it (#2013). `None`
    /// until the first raise.
    pub(crate) ivars_at_raise: Option<u64>,
    /// The message object the exception was given (CRuby's `mesg`), as
    /// it was given: `Exception#initialize`, `Exception#exception`,
    /// `raise "x"`. `#to_s` answers it on every read, a String as that
    /// very object and anything else converted then (`rb_String`), so a
    /// later change to it shows and its `to_s` runs per read, not at
    /// `initialize` (#2031).
    ///
    /// `message` then holds a rendering for the Rust side (an error
    /// report that cannot run Ruby): a String's text as it was given,
    /// and nothing for any other object. `None` for a message the
    /// interpreter built, and for no message at all.
    pub(crate) mesg: Option<Value>,
}

impl MonorubyErr {
    fn from_body(body: ErrorBody) -> Self {
        MonorubyErr {
            body: Box::new(body),
        }
    }

    pub fn new(kind: MonorubyErrKind, message: impl ToString) -> Self {
        Self::with_message(kind, message.to_string())
    }

    ///
    /// Same, for a caller that already owns the message.
    ///
    /// `new`'s `impl ToString` copies a `String` argument, which costs an
    /// allocation per exception on the path every `Class#new` takes.
    ///
    pub fn with_message(kind: MonorubyErrKind, message: String) -> Self {
        MonorubyErr::from_body(ErrorBody {
            kind,
            message,
            trace: vec![],
            original: None,
            raise_traced: false,
            trace_sealed: false,
            frozen_receiver: FrozenReceiver::Shown,
            explicit_cause: None,
            handled_at_raise: None,
            payload: None,
            raw_message: None,
            default_message_class: None,
            name_span: None,
            class_span: None,
            given_message: false,
            ivars_at_raise: None,
            mesg: None,
        })
    }

    ///
    /// An error whose message is *before*, *name*, *after*, and shows
    /// the name through `Symbol#to_s` when it is read (see
    /// [`MonorubyErr::name_span`]).
    ///
    pub(crate) fn with_shown_name(
        kind: MonorubyErrKind,
        before: std::fmt::Arguments,
        name: IdentId,
        after: std::fmt::Arguments,
    ) -> Self {
        let mut err = Self::with_message(kind, String::new());
        err.set_msg_showing(before, name, after);
        err
    }

    ///
    /// Replace the message by *before*, *name*, *after*, the name shown
    /// through `Symbol#to_s` when the message is read.
    ///
    pub(crate) fn set_msg_showing(
        &mut self,
        before: std::fmt::Arguments,
        name: IdentId,
        after: std::fmt::Arguments,
    ) {
        use std::fmt::Write;
        let mut message = std::mem::take(&mut self.message);
        message.clear();
        let _ = message.write_fmt(before);
        let start = message.len();
        // A name that is not UTF-8 text (`:"A\xE9b"` in BINARY, EUC-JP
        // bytes) is formatted into CRuby's message as its own bytes, in
        // its own encoding: `message` keeps the lossy rendering for the
        // Rust side and `raw_message` the exact bytes.
        let raw_name = name.with_ident_name(|ident, enc| {
            message.push_str(&String::from_utf8_lossy(ident.as_bytes()));
            enc.map(|enc| (ident.as_bytes().to_vec(), enc))
        });
        let len = message.len() - start;
        let _ = message.write_fmt(after);
        self.raw_message = raw_name.map(|(name_bytes, enc)| {
            let tail = &message.as_bytes()[start + len..];
            let raw = [&message.as_bytes()[..start], &name_bytes, tail].concat();
            (raw, enc)
        });
        self.message = message;
        self.mesg = None;
        self.default_message_class = None;
        self.name_span = Some((start as u32, len as u32));
        self.class_span = None;
    }

    ///
    /// Record that the message shows the class or module it is about in
    /// the `len` bytes that end `tail` bytes before its end (see
    /// [`MonorubyErr::class_span`]). `len == 0` records nothing.
    ///
    pub(crate) fn showing_class(mut self, len: usize, tail: usize) -> Self {
        if len != 0 {
            let start = self.message.len() - tail - len;
            self.class_span = Some((start as u32, len as u32));
        }
        self
    }

    ///
    /// The message shows the name of *val*'s class, bare or in an
    /// `inspect` form (`#<C:0x…>`).
    ///
    /// Where the name is not UTF-8 text (`ClassInfo::name_raw`) `message`
    /// has a lossy rendering: the exact bytes go to `raw_message`, with the
    /// encoding `rb_sprintf` gives a message such a name was formatted into.
    ///
    pub(crate) fn quoting(self, store: &Store, val: Value) -> Self {
        if !Self::may_requote(store) {
            return self;
        }
        self.quoting_classes(store, &[val.real_class(store).id()])
    }

    /// [`Self::quoting`] for a message that shows two classes, *second*'s
    /// after *first*'s: `can't convert A to Integer (A#to_int gives B)`.
    pub(crate) fn quoting_both(self, store: &Store, first: Value, second: Value) -> Self {
        if !Self::may_requote(store) {
            return self;
        }
        let classes = [first.real_class(store).id(), second.real_class(store).id()];
        self.quoting_classes(store, &classes)
    }

    /// [`Self::quoting`] for a message that shows *classes* themselves, in
    /// that order.
    pub(crate) fn quoting_classes(mut self, store: &Store, classes: &[ClassId]) -> Self {
        if Self::may_requote(store) {
            self.requote(store, classes);
        }
        self
    }

    /// [`Self::quoting`] where CRuby formats the name in as a C string
    /// (`rb_obj_classname`): its bytes, and the message stays BINARY.
    pub(crate) fn quoting_cstr(self, store: &Store, val: Value) -> Self {
        let mut err = self.quoting(store, val);
        let raw = match err.raw_message.take() {
            Some((raw, _)) => raw,
            None => err.message.as_bytes().to_vec(),
        };
        err.raw_message = Some((raw, Encoding::Ascii8));
        err
    }

    /// Whether the text of a class name in a message may differ from what
    /// `Store::get_class_name` answers.
    fn may_requote(store: &Store) -> bool {
        crate::globals::any_raw_class_name() || store.inspect_escape()
    }

    #[cold]
    fn requote(&mut self, store: &Store, classes: &[ClassId]) {
        struct Quoted {
            /// The name in `message`.
            shown: String,
            /// The name itself.
            name: Vec<u8>,
            enc: Encoding,
        }
        let quoted: Vec<Quoted> = classes
            .iter()
            .filter_map(|class| {
                let shown = store.get_class_name(*class);
                let (name, enc) = store
                    .get_class_path_raw(*class)
                    .unwrap_or_else(|| (shown.clone().into_bytes(), Encoding::UTF8));
                (!name.is_ascii() && enc.is_ascii_compatible()).then_some(Quoted {
                    shown,
                    name,
                    enc,
                })
            })
            .collect();
        if quoted.is_empty() || self.raw_message.is_some() {
            return;
        }
        let resenc = if store.inspect_escape() {
            store.inspect_escape_encoding()
        } else {
            Encoding::UTF8
        };
        let mut buf = MessageBuf::default();
        let text = self.message.as_str();
        let mut rest = text;
        while let Some((at, q)) = quoted
            .iter()
            .filter_map(|q| rest.find(&q.shown).map(|at| (at, q)))
            .min_by_key(|(at, _)| *at)
        {
            let after = &rest[at + q.shown.len()..];
            // Two names with one lossy rendering: the last one shown is the
            // second one's.
            let q = match quoted.last() {
                Some(last) if last.shown == q.shown && !after.contains(&q.shown) => last,
                _ => q,
            };
            buf.push(store, rest[..at].as_bytes(), Encoding::UTF8);
            if rest[..at].ends_with("#<") && q.enc != resenc {
                // Part of an `rb_inspect`, which escapes what the result
                // encoding cannot show.
                let name = RStringInner::from_encoding(&q.name, q.enc);
                buf.push_ascii(&crate::builtins::encoding::str_escape(&name));
            } else {
                buf.push(store, &q.name, q.enc);
            }
            rest = after;
        }
        buf.push(store, rest.as_bytes(), Encoding::UTF8);
        self.set_message_buf(buf);
    }

    ///
    /// This error with the message *before*, *name*, *after* — the name a
    /// String's bytes and encoding, formatted in as `rb_sprintf` formats a
    /// `%PRIsVALUE`.
    ///
    pub(crate) fn showing(
        mut self,
        store: &Store,
        before: &str,
        name: &[u8],
        enc: Encoding,
        after: &str,
    ) -> Self {
        let mut buf = MessageBuf::default();
        buf.push(store, before.as_bytes(), Encoding::UTF8);
        buf.push(store, name, enc);
        buf.push(store, after.as_bytes(), Encoding::UTF8);
        self.set_message_buf(buf);
        self
    }

    /// Replace the message. `raw_message` is set only when `message`
    /// cannot stand for it.
    pub(crate) fn set_message_buf(&mut self, buf: MessageBuf) {
        let (message, raw) = buf.into_message();
        self.message = message;
        self.raw_message = raw;
        self.mesg = None;
        self.default_message_class = None;
        self.name_span = None;
        self.class_span = None;
    }

    ///
    /// An exception whose message has not been given: `#message` reports
    /// `class_id`'s name, rendered when something asks for it.
    ///
    pub fn with_class_default_message(kind: MonorubyErrKind, class_id: ClassId) -> Self {
        let mut err = Self::with_message(kind, String::new());
        err.default_message_class = Some(class_id);
        err
    }

    ///
    /// The message, rendering a deferred default without storing it — for
    /// the read paths that hold the error by shared reference.
    ///
    pub(crate) fn message_with(&self, store: &Store) -> std::borrow::Cow<'_, str> {
        match self.default_message_class {
            Some(class_id) => std::borrow::Cow::Owned(store.get_class_name(class_id)),
            None => std::borrow::Cow::Borrowed(&self.message),
        }
    }

    pub fn new_from_exception(ex: &ExceptionInner) -> Self {
        let kind = ex.kind().clone();
        let msg = ex.message().to_string();
        let trace = ex.trace().to_vec();
        MonorubyErr::from_body(ErrorBody {
            kind,
            message: msg,
            trace,
            original: None,
            raise_traced: false,
            trace_sealed: false,
            frozen_receiver: FrozenReceiver::Shown,
            explicit_cause: None,
            handled_at_raise: None,
            payload: None,
            raw_message: ex.raw_message.clone(),
            default_message_class: ex.default_message_class,
            name_span: ex.name_span,
            class_span: ex.class_span,
            given_message: ex.given_message,
            ivars_at_raise: ex.ivars_at_raise,
            mesg: ex.mesg,
        })
    }

    /// Tag this error with the original exception object so its identity
    /// and instance variables survive being caught (see `original`).
    pub(crate) fn with_original(mut self, original: Value) -> Self {
        self.original = Some(original);
        self
    }

    pub(crate) fn new_with_loc(
        kind: MonorubyErrKind,
        msg: String,
        loc: Loc,
        sourceinfo: SourceInfoRef,
        func_id: impl Into<Option<FuncId>>,
    ) -> Self {
        let func_id = func_id.into();
        MonorubyErr::from_body(ErrorBody {
            kind,
            message: msg,
            trace: vec![(Some((loc, sourceinfo)), func_id, None)],
            original: None,
            raise_traced: false,
            trace_sealed: false,
            frozen_receiver: FrozenReceiver::Shown,
            explicit_cause: None,
            handled_at_raise: None,
            raw_message: None,
            payload: None,
            default_message_class: None,
            name_span: None,
            class_span: None,
            given_message: false,
            ivars_at_raise: None,
            mesg: None,
        })
    }

    ///
    /// Call `f` with every `Value` this error carries. Most error kinds
    /// hold only metadata (class ids, identifier symbols, paths), but a
    /// few smuggle real `Value`s — those variants are dispatched
    /// explicitly so that adding a new error kind that owns a `Value`
    /// will not silently regress.
    ///
    /// Both callers need the same set, which is why they share one
    /// walk. [`MonorubyErr::mark`] keeps them alive while the error is
    /// in flight (held by `Executor`'s pending exception slot, or
    /// wrapped in a heap-allocated `ExceptionInner`); it adds only the
    /// `Lfp` of the non-local-return kinds, a frame pointer rather than
    /// a `Value`. `Globals::run_with_prelude` roots them on the temp
    /// stack, because it holds an error in a Rust local — which the
    /// collector does not scan — across the exit handlers.
    ///
    pub(crate) fn for_each_value(&self, mut f: impl FnMut(Value)) {
        if let Some(original) = self.original {
            f(original);
        }
        if let Some(cause) = self.explicit_cause {
            f(cause);
        }
        if let Some(handled) = self.handled_at_raise {
            f(handled);
        }
        if let Some((val, _)) = self.payload {
            f(val);
        }
        if let Some(mesg) = self.mesg {
            f(mesg);
        }
        match &self.kind {
            // The receiver that triggered the NoMethodError (set by
            // `MonorubyErr::no_method_for_*`).
            MonorubyErrKind::NotMethod {
                receiver: Some(recv),
                ..
            } => f(*recv),
            // Receiver / key Values for KeyError.
            MonorubyErrKind::Key(Some((recv, key))) => {
                f(*recv);
                f(*key);
            }
            // Receiver Value for NameError / FrozenError.
            MonorubyErrKind::Name(_, Some(recv)) | MonorubyErrKind::Frozen(Some(recv)) => f(*recv),
            // Non-local return: the return value (the frame pointer it
            // must return to is `mark`'s business, not a `Value`).
            MonorubyErrKind::MethodReturn(v, _) | MonorubyErrKind::BlockBreak(v, _, _) => f(*v),
            // Kernel#throw: carries the tag and value.
            MonorubyErrKind::Throw(tag, val) => {
                f(*tag);
                f(*val);
            }
            // The remaining kinds carry no `Value` payload.
            _ => {}
        }
    }

    ///
    /// Mark every `Value` reachable from this error, plus the captured
    /// frame a non-local return carries, so the GC keeps them alive
    /// while the error is in flight.
    ///
    pub(crate) fn mark(&self, alloc: &mut alloc::Allocator<crate::value::RValue>) {
        use alloc::GC;
        self.for_each_value(|v| v.mark(alloc));
        match &self.kind {
            // The captured frame a non-local return must return to.
            MonorubyErrKind::MethodReturn(_, lfp) | MonorubyErrKind::BlockBreak(_, _, lfp) => {
                lfp.mark(alloc)
            }
            _ => {}
        }
    }

    pub fn kind(&self) -> &MonorubyErrKind {
        &self.kind
    }

    pub fn message(&self) -> &str {
        &self.message
    }

    pub fn set_msg(&mut self, msg: String) {
        self.message = msg;
        self.mesg = None;
        self.default_message_class = None;
        self.name_span = None;
        self.class_span = None;
    }

    pub fn trace(&self) -> &[TraceEntry] {
        &self.trace
    }

    pub fn push_trace(&mut self, loc: Loc, sourceinfo: SourceInfoRef, fid: FuncId) {
        if self.trace_sealed || self.push_unlocated_trace(&sourceinfo, fid, None) {
            return;
        }
        self.locate_native_frames(loc, &sourceinfo);
        self.trace.push((Some((loc, sourceinfo)), Some(fid), None));
    }

    /// [`Self::push_trace`] for a frame whose `self` is known, so the
    /// label follows the module that dispatched (see [`TraceEntry`]).
    pub fn push_trace_with_self(
        &mut self,
        loc: Loc,
        sourceinfo: SourceInfoRef,
        fid: FuncId,
        frame_self: Value,
    ) {
        if self.trace_sealed {
            return;
        }
        let hint = Store::label_hint(Some(frame_self));
        if self.push_unlocated_trace(&sourceinfo, fid, hint) {
            return;
        }
        self.locate_native_frames(loc, &sourceinfo);
        self.trace.push((Some((loc, sourceinfo)), Some(fid), hint));
    }

    ///
    /// Push a frame of a source whose lines are not shown: of `builtins/`,
    /// or one named `<internal:...>` by the program (see
    /// [`crate::globals::is_internal_named_path`]). It waits for its
    /// position (see [`Self::locate_native_frames`]), and one of the latter
    /// kind takes the place of the frames that are waiting: they were
    /// called from it. Answers false for any other source.
    ///
    fn push_unlocated_trace(
        &mut self,
        sourceinfo: &SourceInfoRef,
        fid: FuncId,
        hint: Option<ClassId>,
    ) -> bool {
        if crate::globals::is_internal_named_path(&sourceinfo.path) {
            while let Some((None, _, _)) = self.trace.last() {
                self.trace.pop();
            }
        } else if !crate::globals::is_builtins_path(&sourceinfo.path) {
            return false;
        }
        self.trace.push((None, Some(fid), hint));
        true
    }

    ///
    /// Give the native frames just above the frame being pushed its
    /// position.
    ///
    /// A frame at a position in the `builtins/` tree is pushed the same
    /// way, waiting: CRuby (3.4 and later) shows the frames of its own
    /// `<internal:...>` Ruby methods at their caller's line, as C frames
    /// (`-e:1:in 'Integer#times'`), and the methods builtins/*.rb defines
    /// are C functions there. So is a native frame called from one.
    ///
    /// A C frame has no line of its own: CRuby shows it at the line the
    /// nearest Ruby frame below it is stopped at (`-e:1:in 'Array#=='`).
    /// A native frame that knows its call site is pushed with it; one
    /// that does not — entered from an operator or a conversion rather
    /// than from a send, or computed with no frame at all
    /// (`Executor::trace_elided_frame`) — waits here for the frame that
    /// called it, which is the next one the error unwinds through.
    ///
    fn locate_native_frames(&mut self, loc: Loc, sourceinfo: &SourceInfoRef) {
        for entry in self.trace.iter_mut().rev() {
            match entry {
                (pos @ None, Some(_), _) => *pos = Some((loc, sourceinfo.clone())),
                _ => break,
            }
        }
    }

    pub fn push_internal_trace(&mut self, fid: FuncId) {
        if !self.trace_sealed {
            self.trace.push((None, Some(fid), None));
        }
    }

    /// [`Self::push_internal_trace`] for a frame whose `self` is known.
    pub fn push_internal_trace_with_self(&mut self, fid: FuncId, frame_self: Value) {
        if !self.trace_sealed {
            let hint = Store::label_hint(Some(frame_self));
            self.trace.push((None, Some(fid), hint));
        }
    }

    ///
    /// The error leaves the stack it was raised on, to be raised again in
    /// the code that resumed the Fiber or joins the Thread. Its backtrace
    /// is complete: CRuby made it at the raise, of the frames of that
    /// stack alone, and raises the same exception again on the other side.
    ///
    /// The frames that still wait for a position
    /// ([`Self::locate_native_frames`]) keep none: they are C frames with
    /// no Ruby frame below them, as `Enumerator#each` at the root of the
    /// Fiber of an external iteration, and are shown at the program's
    /// name (`Store::root_frame_line`).
    ///
    pub(crate) fn seal_trace(&mut self) {
        self.trace_sealed = true;
    }

    ///
    /// Whether this is an exception whose backtrace is being built as it
    /// unwinds — not one of the control-flow carriers (`return` out of a
    /// block, `break`, `throw`, …) or the scheduler's internal markers,
    /// which have none.
    ///
    pub(crate) fn is_traced(&self) -> bool {
        !matches!(
            self.kind,
            MonorubyErrKind::MethodReturn(..)
                | MonorubyErrKind::BlockBreak(..)
                | MonorubyErrKind::Throw(..)
                | MonorubyErrKind::FiberKill
                | MonorubyErrKind::Retry
                | MonorubyErrKind::JitReenter
                | MonorubyErrKind::Redo
        ) && !self.is_signal_interrupt()
            && !self.is_would_block_interrupt()
    }

    /// The frame of a callee whose arguments could not be bound (a wrong
    /// arity, a missing or unknown keyword). CRuby raises those from a
    /// frame it pushes for the callee, so the backtrace starts there:
    /// a method or block written in Ruby at the line of its `def` /
    /// block (`t.rb:1:in 'Object#m'`), a builtin as `<internal>`. A
    /// method made by `define_method` from a block is that block's frame
    /// (`t.rb:2:in 'block in <class:C>'`).
    ///
    /// The other errors of a call that did not get to its callee are the
    /// caller's: a splatted object's `to_hash` that raised (the trace has
    /// its frames then) or answered no Hash (a TypeError), and keywords
    /// passed to a `**nil` callee, a plain `rb_raise` (#3024).
    pub(crate) fn push_callee_trace(&mut self, store: &Store, fid: FuncId) {
        if !self.trace.is_empty()
            || !matches!(self.kind, MonorubyErrKind::Arguments)
            || self.message == NO_KEYWORDS_ACCEPTED
        {
            return;
        }
        let fid = match &store[fid].kind {
            FuncKind::Proc(proc) => proc.func_id(),
            _ => fid,
        };
        match store[fid].is_iseq() {
            Some(iseq) => {
                let iseq = &store[iseq];
                self.push_trace(iseq.loc, iseq.sourceinfo.clone(), fid);
            }
            None => self.push_internal_trace(fid),
        }
    }

    pub fn take_trace(&mut self) -> Vec<TraceEntry> {
        std::mem::take(&mut self.trace)
    }

    ///
    /// Render the report text of the uncaught exception *obj* and of its
    /// `#cause` chain while Ruby can still run: CRuby's report prints
    /// `#detailed_message` (so a class's own `message` / `to_s` /
    /// `detailed_message` shows), which the printing code — it has only
    /// the store — reads back through [`report_message`]. An exception
    /// whose `detailed_message` raises or answers anything but a
    /// non-empty String is reported by its class name.
    ///
    pub(crate) fn render_report_messages(vm: &mut Executor, globals: &mut Globals, obj: Value) {
        let cause_id = IdentId::get_id("/cause");
        // CRuby asks for a highlighted message when stderr is a terminal
        // (`rb_ec_error_print_detailed`: `highlight = rb_stderr_tty_p()`,
        // #2250).
        let exception_class = globals.store.get_module(EXCEPTION_CLASS).as_val();
        let highlight = vm
            .invoke_method_inner(
                globals,
                IdentId::get_id("to_tty?"),
                exception_class,
                &[],
                None,
                None,
            )
            .is_ok_and(|v| v.as_bool());
        let mut seen = vec![];
        let mut cur = obj;
        while cur.is_exception().is_some() && !seen.contains(&cur.id()) {
            seen.push(cur.id());
            match vm.invoke_method_inner(
                globals,
                IdentId::get_id("__report_message"),
                cur,
                &[Value::bool(highlight)],
                None,
                None,
            ) {
                Ok(msg) if msg.is_rstring().is_some_and(|s| !s.as_bytes().is_empty()) => {
                    let _ = globals
                        .store
                        .set_ivar(cur, IdentId::get_id("/__report"), msg);
                }
                // `rb_error_write` with no usable message: the class
                // name alone, or "unhandled exception" for a
                // RuntimeError, underlined when highlighting.
                res if res.is_ok() || seen.len() == 1 => {
                    let name = if cur.class() == RUNTIME_ERROR_CLASS {
                        "unhandled exception".to_string()
                    } else {
                        cur.get_real_class_name(&globals.store)
                    };
                    let name = if highlight {
                        format!("\x1b[1;4m{name}\x1b[m")
                    } else {
                        name
                    };
                    let _ = globals.store.set_ivar(
                        cur,
                        IdentId::get_id("/__report"),
                        Value::string(name),
                    );
                }
                // A cause whose `detailed_message` raises ends the
                // report: neither it nor its own causes are shown.
                _ => {
                    let _ = globals.store.set_ivar(
                        cur,
                        IdentId::get_id("/__report"),
                        Value::bool(false),
                    );
                    break;
                }
            }
            match globals.store.get_ivar(cur, cause_id) {
                Some(cause) => cur = cause,
                None => break,
            }
        }
    }

    /// The text [`show_error_message_and_unshown_causes`](Self::show_error_message_and_unshown_causes)
    /// writes, collected rather than written.
    pub(crate) fn render_report(&self, store: &Store, shown: &mut Vec<u64>) -> Vec<u8> {
        let saved = REPORT_SINK.with(|sink| sink.replace(Some(vec![])));
        self.show_error_message_and_unshown_causes(store, shown);
        REPORT_SINK
            .with(|sink| sink.replace(saved))
            .unwrap_or_default()
    }

    pub fn show_error_message_and_all_loc(&self, store: &Store) {
        self.show_error_message_and_unshown_causes(store, &mut vec![]);
    }

    /// [`Self::show_error_message_and_all_loc`] for one of several
    /// reports that share their causes: the chain stops at an exception
    /// of `shown`, which is given the causes this report shows. CRuby
    /// reports the errors of the `at_exit` handlers so
    /// (`rb_ec_exec_end_proc`, "to avoid repeated causes").
    pub(crate) fn show_error_message_and_unshown_causes(
        &self,
        store: &Store,
        shown: &mut Vec<u64>,
    ) {
        // A string backtrace installed via `raise ..., bt` /
        // `#set_backtrace` replaces the runtime capture in CRuby's
        // report: its first entry becomes the header location.
        if let Some(obj) = self.original
            && let Some(bt) = backtrace_strings(store, obj)
        {
            show_string_backtrace(&bt, &self.get_error_message_bytes(store));
        } else {
            self.show_error_message_and_loc(store);
            show_trace_rest(store, &self.trace);
        }
        // CRuby follows the report with the exception's whole `#cause`
        // chain, each entry with its own backtrace. The chain only
        // exists on a materialized exception object (`original` — set
        // for every uncaught exception at top level).
        if let Some(obj) = self.original {
            self.show_cause_chain(store, obj, shown);
        }
    }

    /// Print the `#cause` chain hanging off `obj` (already-printed
    /// exception), one `header + from-lines` block per cause, up to one
    /// that is in `shown` or is `obj` again.
    fn show_cause_chain(&self, store: &Store, obj: Value, shown: &mut Vec<u64>) {
        let cause_id = IdentId::get_id("/cause");
        let mut cur = obj;
        while let Some(cause) = store.get_ivar(cur, cause_id) {
            if cause.is_nil() || cause.id() == obj.id() || shown.contains(&cause.id()) {
                break;
            }
            shown.push(cause.id());
            let Some(inner) = cause.is_exception() else {
                break;
            };
            // See `render_report_messages`.
            if store.get_ivar(cause, IdentId::get_id("/__report")) == Some(Value::bool(false)) {
                break;
            }
            let msg = report_message(store, cause).unwrap_or_else(|| {
                format!("{} ({})", inner.message(), cause.get_real_class_name(store)).into_bytes()
            });
            if let Some(bt) = backtrace_strings(store, cause) {
                show_string_backtrace(&bt, &msg);
            } else {
                let trace = inner.trace();
                match trace.first() {
                    Some(entry @ ((Some(_), _, _) | (None, Some(_), _))) => {
                        write_report_line(&store.trace_entry_location(entry), &msg);
                    }
                    _ => write_stderr(&[msg.as_slice(), b"\n"].concat()),
                }
                show_trace_rest(store, trace);
            }
            cur = cause;
        }
    }

    fn show_error_message_and_loc(&self, store: &Store) {
        if let Some(entry @ (source_loc, func_id, _)) = self.trace.first() {
            let error_message = self.get_error_message_bytes(store);
            // CRuby's report is the compact `file:line:in 'method':
            // message` form for every class, SyntaxError included (the
            // source around a syntax error is part of its message).
            if source_loc.is_some() || func_id.is_some() {
                write_report_line(&store.trace_entry_location(entry), &error_message);
            } else {
                write_report_line("<internal>", &error_message);
            }
        } else if let Some(path) = self.unparsed_script(store) {
            // The script itself does not parse: no frame ran, and CRuby
            // names the file alone (`error_pos` with no line).
            let mut line = path;
            line.extend_from_slice(b": ");
            line.extend_from_slice(&self.get_error_message_bytes(store));
            line.push(b'\n');
            write_stderr(&line);
        } else {
            // An error constructed outside any VM frame has no trace to
            // point into, but its message must still surface (an error
            // should never reach the user as a bare placeholder).
            write_report_line("monoruby", &self.get_error_message_bytes(store));
        };
    }

    /// The name of the source this SyntaxError says does not parse
    /// (`SyntaxError#path`), for an error with no backtrace: the one of
    /// the interpreter's own script.
    fn unparsed_script(&self, store: &Store) -> Option<Vec<u8>> {
        if !matches!(self.kind, MonorubyErrKind::Syntax) {
            return None;
        }
        let path = match self.payload {
            Some((path, SYNTAX_PATH_PAYLOAD)) => path,
            _ => store.get_ivar(self.original?, IdentId::get_id("@path"))?,
        };
        Some(path.is_rstring()?.as_bytes().to_vec())
    }

    pub fn get_error_message(&self, store: &Store) -> String {
        String::from_utf8_lossy(&self.get_error_message_bytes(store)).into_owned()
    }

    /// [`get_error_message`](Self::get_error_message) as the bytes the
    /// report writes.
    pub fn get_error_message_bytes(&self, store: &Store) -> Vec<u8> {
        // The top-level report prints what `#detailed_message` answered
        // (`rb_error_write`), rendered while the executor was alive.
        if let Some(obj) = self.original
            && let Some(report) = report_message(store, obj)
        {
            return report;
        }
        self.plain_error_message(store).into_bytes()
    }

    fn plain_error_message(&self, store: &Store) -> String {
        // The class goes after the first line of the message
        // (`rb_error_write`).
        let class = self.class_name(store);
        match self.message.split_once('\n') {
            Some((head, rest)) => format!("{head} ({class})\n{rest}"),
            None => format!("{} ({class})", self.message),
        }
    }

    pub fn class_name(&self, store: &Store) -> String {
        match &self.kind {
            MonorubyErrKind::Exception => "Exception",
            MonorubyErrKind::NotMethod { .. } => "NoMethodError",
            MonorubyErrKind::Arguments => "ArgumentError",
            MonorubyErrKind::Syntax => "SyntaxError",
            MonorubyErrKind::Unimplemented => "NotImplementedError",
            MonorubyErrKind::Name(..) => "NameError",
            MonorubyErrKind::DivideByZero => "ZeroDivisionError",
            MonorubyErrKind::LocalJump => "LocalJumpError",
            MonorubyErrKind::Range => "RangeError",
            MonorubyErrKind::Type => "TypeError",
            MonorubyErrKind::Index => "IndexError",
            MonorubyErrKind::Frozen(_) => "FrozenError",
            MonorubyErrKind::Load(_) => "LoadError",
            MonorubyErrKind::Regex => "RegexpError",
            MonorubyErrKind::RegexTimeout => "Regexp::TimeoutError",
            MonorubyErrKind::Runtime => "RuntimeError",
            MonorubyErrKind::IO => "IOError",
            MonorubyErrKind::Key(_) => "KeyError",
            MonorubyErrKind::Fiber => "FiberError",
            MonorubyErrKind::StopIteration => "StopIteration",
            MonorubyErrKind::SystemExit(..) => "SystemExit",
            // The full path (`MessagePack::UnpackError`), as the rescued
            // form prints it; `get_name` alone is the bare lexical name.
            MonorubyErrKind::Other(class_id) => return store.get_class_name(*class_id),
            MonorubyErrKind::MethodReturn(..) => "MethodReturn",
            MonorubyErrKind::BlockBreak(..) => "BlockBreak",
            MonorubyErrKind::Throw(..) => "UncaughtThrowError",
            MonorubyErrKind::FiberKill => "FiberKill",
            MonorubyErrKind::Retry => "Retry",
            MonorubyErrKind::JitReenter => "JitReenter",
            MonorubyErrKind::Redo => "Redo",
            MonorubyErrKind::Fatal => "FatalError",
        }
        .to_string()
    }

    /// Whether this error is an `EOFError` (or a subclass of it).
    pub(crate) fn is_eof_error(&self, store: &Store) -> bool {
        store
            .get_constant_noautoload(OBJECT_CLASS, IdentId::get_id("EOFError"))
            .and_then(|v| v.is_class_or_module())
            .is_some_and(|m| self.is_kind_of(store, m.id()))
    }

    /// Whether this error is an exception of the class *class_id* or of a
    /// subclass of it. The internal control-flow kinds are none.
    fn is_kind_of(&self, store: &Store, class_id: ClassId) -> bool {
        match &self.kind {
            MonorubyErrKind::MethodReturn(..)
            | MonorubyErrKind::BlockBreak(..)
            | MonorubyErrKind::Throw(..)
            | MonorubyErrKind::FiberKill
            | MonorubyErrKind::Retry
            | MonorubyErrKind::JitReenter
            | MonorubyErrKind::Redo => false,
            _ => {
                let mut module = Some(store[self.class_id()].get_module());
                while let Some(m) = module {
                    if m.id() == class_id {
                        return true;
                    }
                    module = m.superclass();
                }
                false
            }
        }
    }

    pub fn class_id(&self) -> ClassId {
        match &self.kind {
            MonorubyErrKind::Exception => EXCEPTION_CLASS,
            MonorubyErrKind::NotMethod { .. } => NO_METHOD_ERROR_CLASS,
            MonorubyErrKind::Arguments => ARGUMENTS_ERROR_CLASS,
            MonorubyErrKind::Syntax => SYNTAX_ERROR_CLASS,
            MonorubyErrKind::Unimplemented => UNIMPLEMENTED_ERROR_CLASS,
            MonorubyErrKind::Name(..) => NAME_ERROR_CLASS,
            MonorubyErrKind::DivideByZero => ZERO_DIVISION_ERROR_CLASS,
            MonorubyErrKind::LocalJump => LOCAL_JUMP_ERROR_CLASS,
            MonorubyErrKind::Range => RANGE_ERROR_CLASS,
            MonorubyErrKind::Type => TYPE_ERROR_CLASS,
            MonorubyErrKind::Index => INDEX_ERROR_CLASS,
            MonorubyErrKind::Frozen(_) => FROZEN_ERROR_CLASS,
            MonorubyErrKind::Load(_) => LOAD_ERROR_CLASS,
            MonorubyErrKind::Regex => REGEX_ERROR_CLASS,
            MonorubyErrKind::RegexTimeout => REGEX_TIMEOUT_ERROR_CLASS,
            MonorubyErrKind::Runtime => RUNTIME_ERROR_CLASS,
            MonorubyErrKind::IO => IO_ERROR_CLASS,
            MonorubyErrKind::Key(_) => KEY_ERROR_CLASS,
            MonorubyErrKind::Fiber => FIBER_ERROR_CLASS,
            MonorubyErrKind::StopIteration => STOP_ITERATION_CLASS,
            MonorubyErrKind::SystemExit(..) => SYSTEM_EXIT_ERROR_CLASS,
            MonorubyErrKind::Other(class_id) => *class_id,
            MonorubyErrKind::Fatal => FATAL_ERROR_CLASS,
            MonorubyErrKind::MethodReturn(..)
            | MonorubyErrKind::BlockBreak(..)
            | MonorubyErrKind::Throw(..)
            | MonorubyErrKind::FiberKill
            | MonorubyErrKind::Retry
            | MonorubyErrKind::JitReenter
            | MonorubyErrKind::Redo => {
                unreachable!()
            }
        }
    }

    /// If this error is a `SignalException` (or subclass, e.g.
    /// `Interrupt`), return `(signo, is_interrupt)`; `None` otherwise.
    /// Used by the uncaught-exception exit paths to re-raise the signal
    /// with `SIG_DFL` so the process dies signal-terminated
    /// (`$?.signaled?`), matching CRuby. `is_interrupt` drives CRuby's
    /// reporting rule: an uncaught `Interrupt` prints the error report,
    /// a plain `SignalException` dies silently.
    ///
    /// The signo comes from the exception object's `@__signo` (set by
    /// `SignalException#initialize` in builtins/error.rb) when the object
    /// exists, else from the runtime-conversion message (`"Interrupt"` /
    /// `"SIG<NAME>"` as produced by `signal_table::signo_to_error`).
    ///
    /// A `SystemCallError` that carries a signal (an `EPIPE` on a write
    /// to `STDOUT`, see [`MonorubyErr::with_exit_signal`]) answers that
    /// signal too, as not an interrupt: CRuby's `error_handle` ends the
    /// process by it without a message.
    pub fn signal_exception_signo(&self, store: &Store) -> Option<(i32, bool)> {
        // Only real exception classes can be SignalExceptions; the
        // control-flow pseudo-kinds never reach here (guard before
        // class_id(), whose control-flow arms are unreachable!()).
        let class = match &self.kind {
            MonorubyErrKind::Other(c) => *c,
            _ => return None,
        };
        if let Some(signo) = self.exit_signal(store) {
            return Some((signo, false));
        }
        let ancestors = store.ancestors(class);
        if !ancestors.iter().any(|m| m.id() == SIGNAL_EXCEPTION_CLASS) {
            return None;
        }
        let is_interrupt = ancestors.iter().any(|m| m.id() == INTERRUPT_CLASS);
        // Prefer the materialized object's hidden `/__signo` (covers user-raised
        // `SignalException.new(9)` with an explicit signal).
        if let Some(obj) = self.original {
            if let Some(v) = store.get_ivar(obj, IdentId::get_id("/__signo")) {
                if let Some(n) = v.try_fixnum() {
                    return Some((n as i32, is_interrupt));
                }
            }
        }
        // Runtime-converted signals carry the name in the message.
        if is_interrupt {
            return Some((libc::SIGINT, true));
        }
        crate::builtins::signal_name_to_number(&self.message).map(|n| (n, false))
    }
}

// Parser level errors.
impl MonorubyErr {
    pub fn parse(error: ParseErr) -> MonorubyErr {
        let ParseErrDiagnostics {
            level,
            message,
            encoding,
        } = error.kind;
        {
            // The error of a source that does not parse is raised
            // by whoever asked for the parse (`eval`, `require`, the
            // interpreter for its script): the source itself is no
            // frame of its backtrace. `SyntaxError#path` names it.
            use crate::parser::ErrorLevel;
            let kind = match level {
                ErrorLevel::Syntax => MonorubyErrKind::Syntax,
                ErrorLevel::Argument => MonorubyErrKind::Arguments,
                ErrorLevel::Load => MonorubyErrKind::Load(PathBuf::new()),
            };
            let mut err = MonorubyErr::new(kind, String::from_utf8_lossy(&message));
            if encoding != crate::value::Encoding::UTF8 || std::str::from_utf8(&message).is_err() {
                err.raw_message = Some((message, encoding));
            }
            if level == ErrorLevel::Syntax {
                err.payload = Some((
                    crate::globals::syntax_error_path_value(&error.source_info),
                    SYNTAX_PATH_PAYLOAD,
                ));
            }
            err
        }
    }

    pub fn is_unexpected_eof(&self) -> bool {
        self.kind == MonorubyErrKind::Syntax && self.message == "unexpected end-of-file."
    }

    pub fn is_no_method_error(&self) -> bool {
        matches!(self.kind, MonorubyErrKind::NotMethod { .. })
    }
}

// Bytecodegen level errors.
impl MonorubyErr {
    pub(crate) fn unsupported_lhs(
        lhs: &Node,
        sourceinfo: SourceInfoRef,
        func_id: FuncId,
    ) -> MonorubyErr {
        let msg = format!("unsupported lhs {:?}", lhs.kind);
        MonorubyErr::new_with_loc(
            MonorubyErrKind::Unimplemented,
            msg,
            lhs.loc,
            sourceinfo,
            func_id,
        )
    }

    /// A SyntaxError the bytecode compiler finds in a source that did
    /// parse (a `yield` outside of a method in an `eval`). CRuby raises
    /// what its own compiler finds with the source's name for the whole
    /// backtrace (`finish_iseq_build`): nothing of the source runs yet,
    /// so there is no frame of it, and no Location.
    pub(crate) fn compile_error(msg: &str, loc: Loc, source: SourceInfoRef) -> MonorubyErr {
        let message = Self::message_at(msg, loc, &source);
        let mut err = MonorubyErr::new(MonorubyErrKind::Syntax, String::from_utf8_lossy(&message));
        // CRuby formats it with no encoding given, whatever the name is in.
        err.raw_message = Some((message, crate::value::Encoding::Ascii8));
        let mut path = crate::globals::syntax_error_path_value(&source);
        path.set_frozen();
        err.payload = Some((path, COMPILE_ERROR_PAYLOAD));
        err
    }

    /// "FILE:LINE: " and *msg*, in the encoding of the source's name.
    fn message_at(msg: &str, loc: Loc, source: &SourceInfoRef) -> Vec<u8> {
        let line = source.get_line(&loc);
        let mut message = match crate::globals::non_utf8_path(source) {
            Some(raw) => raw.to_vec(),
            None => crate::globals::display_path(source)
                .into_owned()
                .into_bytes(),
        };
        message.extend_from_slice(format!(":{line}: {msg}").as_bytes());
        message
    }

    /// The SyntaxError of a regexp literal that does not compile.
    /// CRuby compiles the literals of a source as it compiles the
    /// source, so the error is the compilation's, raised like a parse
    /// error by whoever asked for it (`eval`, `require`): the message
    /// is "FILE:LINE: " and Onigmo's, with no source quoted, and
    /// `#path` names the source.
    pub(crate) fn regexp_literal(msg: &str, loc: Loc, source: SourceInfoRef) -> MonorubyErr {
        let message = Self::message_at(msg, loc, &source);
        let mut err = MonorubyErr::new(MonorubyErrKind::Syntax, String::from_utf8_lossy(&message));
        // CRuby formats it with no encoding given, so only a regexp that is
        // not ASCII, appended to a name that is, brings its own.
        let name = &message[..message.len() - msg.len()];
        if msg.is_ascii() || !name.is_ascii() {
            err.raw_message = Some((message, crate::value::Encoding::Ascii8));
        }
        err.payload = Some((
            crate::globals::syntax_error_path_value(&source),
            SYNTAX_PATH_PAYLOAD,
        ));
        err
    }

    pub(crate) fn escape_from_eval(
        msg: &str,
        loc: Loc,
        sourceinfo: SourceInfoRef,
        func_id: FuncId,
    ) -> MonorubyErr {
        MonorubyErr::new_with_loc(
            MonorubyErrKind::Syntax,
            format!("can't escape from eval with {}.", msg),
            loc,
            sourceinfo,
            func_id,
        )
    }
}

// Executor level errors.
impl MonorubyErr {
    pub(crate) fn method_return(val: Value, target_lfp: Lfp) -> MonorubyErr {
        MonorubyErr::new(
            MonorubyErrKind::MethodReturn(val, target_lfp),
            String::new(),
        )
    }

    pub(crate) fn block_break(val: Value, block_fid: FuncId, outer: Lfp) -> MonorubyErr {
        MonorubyErr::new(
            MonorubyErrKind::BlockBreak(val, block_fid, outer),
            String::new(),
        )
    }

    pub(crate) fn throw(tag: Value, val: Value) -> MonorubyErr {
        let msg = if let Some(sym) = tag.try_symbol() {
            format!("uncaught throw :{}", sym.to_string())
        } else {
            "uncaught throw".to_string()
        };
        MonorubyErr::new(MonorubyErrKind::Throw(tag, val), msg)
    }

    pub(crate) fn retry() -> MonorubyErr {
        MonorubyErr::new(MonorubyErrKind::Retry, String::new())
    }

    pub(crate) fn jit_reenter() -> MonorubyErr {
        MonorubyErr::new(MonorubyErrKind::JitReenter, String::new())
    }

    pub(crate) fn redo() -> MonorubyErr {
        MonorubyErr::new(MonorubyErrKind::Redo, String::new())
    }

    ///
    /// CRuby 3.4+ receiver description for NoMethodError messages
    /// (unchanged in 4.0; verified against CRuby 4.0.2):
    /// `nil` / `true` / `false` verbatim, `class Foo` / `module Foo`
    /// (anonymous ones fall back to their `#<Class:0x…>` display), and
    /// `an instance of Foo` for everything else.
    ///
    /// The second value is the length of the class name the description
    /// ends with (`Foo` above), `0` when it names no class: that part is
    /// asked of the class itself when the message is read
    /// ([`MonorubyErr::class_span`]).
    ///
    pub(crate) fn receiver_description(store: &Store, obj: Value) -> (String, usize) {
        if obj.is_nil() {
            ("nil".to_string(), 0)
        } else if obj == Value::bool(true) {
            ("true".to_string(), 0)
        } else if obj == Value::bool(false) {
            ("false".to_string(), 0)
        } else if let Some(m) = obj.is_class_or_module() {
            let kind = if m.is_module() { "module" } else { "class" };
            // `get_class_name` resolves names assigned via constant
            // assignment (`MyClass = Class.new`) too, unlike the raw
            // `to_s`, and falls back to `#<Class:0x…>` when anonymous.
            let name = store.nameerr_class_name(m.id());
            (format!("{kind} {name}"), name.len())
        } else if store[obj.class()].get_module().is_singleton_like() {
            // A receiver with a singleton class keeps the address form
            // (`for #<Object:0x…>`) in CRuby, not `an instance of …`.
            (Self::singleton_receiver_description(store, obj), 0)
        } else {
            let name = obj.get_real_class_name(store);
            (format!("an instance of {name}"), name.len())
        }
    }

    ///
    /// How a NameError / NoMethodError message names a receiver that has
    /// a singleton class: `main` for the top-level object, and for
    /// anything else the default `#<Class:0x…>` form — `rb_any_to_s`,
    /// never the object's own `to_s` (a String with a singleton class is
    /// `#<String:0x…>`, not its content).
    ///
    pub(crate) fn singleton_receiver_description(store: &Store, obj: Value) -> String {
        if obj.ty() == Some(ObjTy::OBJECT) {
            // The top-level object carries its name (`main`).
            obj.to_s(store)
        } else {
            format!("#<{}:0x{:016x}>", obj.get_real_class_name(store), obj.id())
        }
    }

    fn not_method(store: &Store, before: &str, name: IdentId, obj: Value) -> MonorubyErr {
        Self::no_method_error(store, before, name, obj, "' for ")
    }

    /// A NoMethodError about calling *name* on *obj*, whose message is
    /// *before*, the name, *mid* and the receiver's description
    /// (`an instance of Foo`), the class in it asked for its name when
    /// the message is read.
    pub(crate) fn no_method_error(
        store: &Store,
        before: &str,
        name: IdentId,
        obj: Value,
        mid: &str,
    ) -> MonorubyErr {
        let (desc, class_len) = Self::receiver_description(store, obj);
        Self::with_shown_name(
            MonorubyErrKind::NotMethod {
                name: Some(name),
                receiver: Some(obj),
            },
            format_args!("{before}"),
            name,
            format_args!("{mid}{desc}"),
        )
        .showing_class(class_len, 0)
    }

    /// The NameError of a failed variable call — a bare identifier that
    /// is neither a local variable nor a method: `undefined local
    /// variable or method 'x' for <receiver>`.
    pub(crate) fn undefined_local_or_method(
        store: &Store,
        name: IdentId,
        obj: Value,
    ) -> MonorubyErr {
        let (desc, class_len) = Self::receiver_description(store, obj);
        Self::nameerr_showing(
            format_args!("undefined local variable or method '"),
            name,
            format_args!("' for {desc}"),
            Some(obj),
        )
        .showing_class(class_len, 0)
    }

    pub(crate) fn method_not_found(store: &Store, name: IdentId, obj: Value) -> MonorubyErr {
        Self::not_method(store, "undefined method '", name, obj)
    }

    ///
    /// `NoMethodError` for a `super` call whose superclass chain has no
    /// method of the current name — CRuby phrases this differently from an
    /// ordinary missing method (`super: no superclass method '<name>' …`).
    ///
    pub(crate) fn super_method_not_found(store: &Store, name: IdentId, obj: Value) -> MonorubyErr {
        Self::not_method(store, "super: no superclass method '", name, obj)
    }

    /// The `NoMethodError` of a `super` where there is no method: it has no
    /// `#name`, `#receiver` or `#args`.
    pub(crate) fn super_outside_of_method() -> MonorubyErr {
        MonorubyErr::new(
            MonorubyErrKind::NotMethod {
                name: None,
                receiver: None,
            },
            "super called outside of method",
        )
    }

    pub(crate) fn method_not_found_for_class(
        store: &Store,
        name: IdentId,
        class: ClassId,
    ) -> MonorubyErr {
        Self::with_shown_name(
            MonorubyErrKind::NotMethod {
                name: Some(name),
                receiver: None,
            },
            format_args!("undefined method '"),
            name,
            format_args!("' for {}", store.get_class_name(class)),
        )
    }

    /// CRuby's `rb_method_name_error`: the reflection API (`Object#method`,
    /// `#public_method`, `Module#instance_method`, …) reports a method it
    /// cannot hand out as a plain `NameError` about the *class* it looked
    /// in — `undefined method 'x' for class 'C'`, `method 'x' for module
    /// 'M' is private` — whose `#receiver` is that class, not the
    /// `NoMethodError` a call would raise (#1625, #1642). `visibility` is
    /// the non-public visibility the method was found with, or `None`
    /// when there is no such method at all.
    pub(crate) fn method_name_error(
        store: &Store,
        name: IdentId,
        class: ClassId,
        visibility: Option<Visibility>,
    ) -> MonorubyErr {
        let module = store[class].get_module();
        let kind = if module.is_singleton().is_none() && module.as_val().ty() == Some(ObjTy::MODULE)
        {
            "module"
        } else {
            "class"
        };
        let class_name = store.nameerr_class_name(class);
        let (before, after) = match visibility {
            Some(Visibility::Private) => ("method '", " is private"),
            Some(Visibility::Protected) => ("method '", " is protected"),
            _ => ("undefined method '", ""),
        };
        Self::nameerr_showing(
            format_args!("{before}"),
            name,
            format_args!("' for {kind} '{class_name}'{after}"),
            Some(module.as_val()),
        )
        .showing_class(class_name.len(), 1 + after.len())
    }

    /// CRuby's `rb_method_name_error` as `rb_undef` calls it
    /// (`Module#undef_method`, `undef`): `undefined method 'x' for class
    /// 'C'` like [`Self::method_name_error`], except that the singleton
    /// class of a class or module is reported as that class or module
    /// (still `for class`), and that `#name` is the name as a *String*
    /// (`rb_id2str`) — which, a String being what it is under
    /// `rb_obj_as_string`, a redefined `Symbol#to_s` does not touch.
    pub(crate) fn undef_method_name_error(
        store: &Store,
        name: IdentId,
        class: ClassId,
    ) -> MonorubyErr {
        let module = store[class].get_module();
        let (kind, shown) = match module.is_singleton() {
            Some(attached) => match attached.is_class_or_module() {
                Some(m) => ("class", m),
                None => ("class", module),
            },
            None if module.as_val().ty() == Some(ObjTy::MODULE) => ("module", module),
            None => ("class", module),
        };
        let class_name = store.nameerr_class_name(shown.id());
        let mut err = Self::nameerr_with_name_receiver(String::new(), name, shown.as_val());
        // A name that is not UTF-8 text is shown as its own bytes.
        err.set_msg_showing(
            format_args!("undefined method '"),
            name,
            format_args!("' for {kind} '{class_name}'"),
        );
        let mut err = err.showing_class(class_name.len(), 1);
        err.payload = Some((
            Value::string_from_inner(crate::builtins::symbol::symbol_string_inner(name)),
            NAME_PAYLOAD,
        ));
        err
    }

    /// `Module#remove_method` of a method the module does not define
    /// itself: `method 'x' not defined in C`.
    pub(crate) fn method_not_defined_in(
        store: &Store,
        name: IdentId,
        class: ClassId,
    ) -> MonorubyErr {
        let class_name = store.nameerr_class_name(class);
        Self::nameerr_showing(
            format_args!("method '"),
            name,
            format_args!("' not defined in {class_name}"),
            Some(store[class].get_module().as_val()),
        )
        .showing_class(class_name.len(), 0)
    }

    /// `Module#remove_const` of a constant the module does not define
    /// itself: `constant Object::Nope not defined`.
    pub(crate) fn constant_not_defined(
        store: &Store,
        name: IdentId,
        class: ClassId,
    ) -> MonorubyErr {
        let class_name = store.get_class_name(class);
        let mut err = Self::nameerr_showing(
            format_args!("constant {class_name}::"),
            name,
            format_args!(" not defined"),
            Some(store[class].get_module().as_val()),
        );
        err.class_span = Some(("constant ".len() as u32, class_name.len() as u32));
        err
    }

    fn not_method_called(store: &Store, before: &str, name: IdentId, obj: Value) -> MonorubyErr {
        Self::no_method_error(store, before, name, obj, "' called for ")
    }

    pub(crate) fn private_method_called(store: &Store, name: IdentId, obj: Value) -> MonorubyErr {
        Self::not_method_called(store, "private method '", name, obj)
    }

    pub(crate) fn protected_method_called(store: &Store, name: IdentId, obj: Value) -> MonorubyErr {
        Self::not_method_called(store, "protected method '", name, obj)
    }

    pub fn wrong_number_of_arg(expected: usize, given: usize) -> MonorubyErr {
        Self::argumenterr(format!(
            "wrong number of arguments (given {given}, expected {expected})"
        ))
    }

    pub fn wrong_number_of_arg_range(
        given: usize,
        range: std::ops::RangeInclusive<usize>,
    ) -> MonorubyErr {
        if range.start() == range.end() {
            Self::wrong_number_of_arg(*range.start(), given)
        } else {
            Self::argumenterr(format!(
                "wrong number of arguments (given {given}, expected {}..{})",
                range.start(),
                range.end()
            ))
        }
    }

    pub(crate) fn wrong_number_of_arg_min(given: usize, min: usize) -> MonorubyErr {
        Self::argumenterr(format!(
            "wrong number of arguments (given {given}, expected {min}+)"
        ))
    }

    /// Keywords passed to a method or block that takes `**nil`.
    pub(crate) fn no_keywords_accepted() -> MonorubyErr {
        Self::argumenterr(NO_KEYWORDS_ACCEPTED)
    }

    pub(crate) fn divide_by_zero() -> MonorubyErr {
        MonorubyErr::new(MonorubyErrKind::DivideByZero, "divided by 0".to_string())
    }

    /// A `yield` without a block.
    pub(crate) fn no_block_given() -> MonorubyErr {
        MonorubyErr::new(
            MonorubyErrKind::LocalJump,
            "no block given (yield)".to_string(),
        )
    }

    /// A String under `rb_str_locktmp` was about to be modified
    /// (CRuby's `rb_check_lockedtmp`).
    pub(crate) fn str_tmplocked() -> MonorubyErr {
        MonorubyErr::runtimeerr("can't modify string; temporarily locked")
    }

    /// A builtin that needs a block was called without one: CRuby's
    /// `rb_need_block`, and its `rb_yield` from C. Only the `yield`
    /// instruction says "(yield)".
    pub(crate) fn need_block() -> MonorubyErr {
        MonorubyErr::new(MonorubyErrKind::LocalJump, "no block given".to_string())
    }

    pub(crate) fn fibererr(msg: String) -> MonorubyErr {
        MonorubyErr::new(MonorubyErrKind::Fiber, msg)
    }

    pub(crate) fn char_out_of_range(store: &Store, val: Value) -> MonorubyErr {
        MonorubyErr::new(
            MonorubyErrKind::Range,
            format!("{} out of char range", val.to_s(store)),
        )
    }

    pub(crate) fn nameerr(msg: impl ToString) -> MonorubyErr {
        Self::new(MonorubyErrKind::Name(None, None), msg)
    }

    /// Like [`nameerr_with_name`], but also records the receiver `Value`
    /// (the object the missing name was looked up on) so the resulting
    /// `NameError`'s `#receiver` Ruby method returns it.
    pub(crate) fn nameerr_with_name_receiver(
        msg: impl ToString,
        name: IdentId,
        receiver: Value,
    ) -> MonorubyErr {
        Self::new(MonorubyErrKind::Name(Some(name), Some(receiver)), msg)
    }

    /// A NameError whose message is *before*, *name*, *after*, for a
    /// name given as a String of any bytes: CRuby formats the String
    /// itself into the message (`%1$s`), so a name that is not UTF-8
    /// keeps its own bytes there, in its own encoding.
    pub(crate) fn nameerr_with_bytes(
        store: &Store,
        before: &str,
        name: &[u8],
        enc: Encoding,
        after: &str,
    ) -> MonorubyErr {
        Self::nameerr("").showing(store, before, name, enc, after)
    }

    /// A NameError whose message is *before*, *name*, *after*, the name
    /// shown through `Symbol#to_s` when the message is read (see
    /// [`MonorubyErr::name_span`]) — CRuby's `rb_name_err_raise` with a
    /// `%1$s` in the format.
    pub(crate) fn nameerr_showing(
        before: std::fmt::Arguments,
        name: IdentId,
        after: std::fmt::Arguments,
        receiver: Option<Value>,
    ) -> MonorubyErr {
        Self::with_shown_name(
            MonorubyErrKind::Name(Some(name), receiver),
            before,
            name,
            after,
        )
    }

    /// This NameError, about *name* — and *receiver*, when one is given
    /// — instead of whatever it carried: the message stays, and with it
    /// the place the name is shown at when it is the same name.
    pub(crate) fn nameerr_about(mut self, name: IdentId, receiver: Option<Value>) -> MonorubyErr {
        let (same, old_receiver) = match &self.kind {
            MonorubyErrKind::Name(n, r) => (*n == Some(name), *r),
            _ => (false, None),
        };
        if !same {
            self.name_span = None;
        }
        // The class the message shows is the old receiver (or its
        // class): under another receiver the text stays as it is.
        if receiver.is_some() && receiver != old_receiver {
            self.class_span = None;
        }
        self.kind = MonorubyErrKind::Name(Some(name), receiver.or(old_receiver));
        self
    }

    /// As [`Self::uninitialized_constant`], but also records the module
    /// the constant was looked up on as `NameError#receiver` (CRuby
    /// reports the namespace class, or `Object` for a bare reference).
    pub(crate) fn uninitialized_constant_in(name: IdentId, receiver: Value) -> MonorubyErr {
        Self::nameerr_showing(
            format_args!("uninitialized constant "),
            name,
            format_args!(""),
            Some(receiver),
        )
    }

    pub(crate) fn uninitialized_cvar(
        name: IdentId,
        class_name: String,
        receiver: Value,
    ) -> MonorubyErr {
        Self::nameerr_showing(
            format_args!("uninitialized class variable "),
            name,
            format_args!(" in {class_name}"),
            Some(receiver),
        )
        .showing_class(class_name.len(), 0)
    }

    pub(crate) fn typeerr(msg: impl ToString) -> MonorubyErr {
        MonorubyErr::new(MonorubyErrKind::Type, msg)
    }

    pub(crate) fn no_implicit_conversion(
        store: &Store,
        val: Value,
        target_class: ClassId,
    ) -> MonorubyErr {
        MonorubyErr::typeerr(format!(
            "no implicit conversion of {} into {}",
            val.builtin_class_name(store),
            store.get_class_name(target_class)
        ))
        .quoting_classes(store, &[val.real_class(store).id(), target_class])
    }

    pub(crate) fn is_not_class_nor_module(name: String) -> MonorubyErr {
        MonorubyErr::typeerr(format!("{name} is not a class nor a module"))
    }

    /*pub(crate) fn is_not_class_nor_module_rescue() -> MonorubyErr {
        MonorubyErr::typeerr(format!("class or module required for rescue clause",))
    }*/

    pub(crate) fn is_not_class(name: String) -> MonorubyErr {
        MonorubyErr::typeerr(format!("{name} is not a class"))
    }

    pub(crate) fn superclass_mismatch(name: IdentId) -> MonorubyErr {
        MonorubyErr::typeerr(format!("superclass mismatch for class {name}"))
    }

    ///
    /// Set TypeError with message "*name* is not Symbol nor String".
    ///
    pub(crate) fn is_not_symbol_nor_string(store: &Store, val: Value) -> MonorubyErr {
        MonorubyErr::typeerr(format!(
            "{} is not a symbol nor a string",
            val.inspect(store)
        ))
        .quoting(store, val)
    }

    /// Build an `Encoding::CompatibilityError` with the CRuby-format
    /// "incompatible character encodings: A and B" message. Falls
    /// back to `RuntimeError` if `Encoding::CompatibilityError`
    /// hasn't been registered yet (e.g. very early in startup).
    pub(crate) fn incompatible_encoding(
        store: &Store,
        a: crate::value::Encoding,
        b: crate::value::Encoding,
    ) -> MonorubyErr {
        // CRuby spells binary as "BINARY (ASCII-8BIT)" in this message.
        fn disp(e: crate::value::Encoding) -> &'static str {
            if e == crate::value::Encoding::Ascii8 {
                "BINARY (ASCII-8BIT)"
            } else {
                e.name()
            }
        }
        let msg = format!(
            "incompatible character encodings: {} and {}",
            disp(a),
            disp(b)
        );
        Self::encoding_compatibility_error_with_store(store, msg)
    }

    /// Build an `EncodingError` (the parent of the `Encoding::*` error
    /// classes), falling back to `RuntimeError` if the class isn't
    /// registered yet.
    pub(crate) fn encoding_error_with_store(store: &Store, msg: String) -> MonorubyErr {
        if let Some(c) =
            store.get_constant_noautoload(OBJECT_CLASS, IdentId::get_id("EncodingError"))
        {
            return MonorubyErr::new(MonorubyErrKind::Other(c.as_class_id()), msg);
        }
        MonorubyErr::runtimeerr(msg)
    }

    /// Build an `Encoding::CompatibilityError` with a free-form
    /// message. Used by call sites whose phrasing doesn't match the
    /// "A and B" template (e.g. "incompatible encoding with this
    /// operation: ISO-8859-1").
    pub(crate) fn encoding_compatibility_error_with_store(
        store: &Store,
        msg: String,
    ) -> MonorubyErr {
        if let Some(enc_const) = store.get_constant_noautoload(OBJECT_CLASS, IdentId::ENCODING) {
            if let Some(compat_const) = store.get_constant_noautoload(
                enc_const.as_class_id(),
                IdentId::get_id("CompatibilityError"),
            ) {
                return MonorubyErr::new(MonorubyErrKind::Other(compat_const.as_class_id()), msg);
            }
        }
        MonorubyErr::runtimeerr(msg)
    }

    /// Build an `Encoding::<SubclassName>` error. Falls back to
    /// `RuntimeError` when the subclass constant isn't registered yet
    /// (e.g. very early during boot).
    fn encoding_subclass_error(store: &Store, subclass: &str, msg: String) -> MonorubyErr {
        if let Some(enc_const) = store.get_constant_noautoload(OBJECT_CLASS, IdentId::ENCODING) {
            if let Some(sub_const) =
                store.get_constant_noautoload(enc_const.as_class_id(), IdentId::get_id(subclass))
            {
                return MonorubyErr::new(MonorubyErrKind::Other(sub_const.as_class_id()), msg);
            }
        }
        MonorubyErr::runtimeerr(msg)
    }

    /// `Encoding::ConverterNotFoundError` — raised when the source /
    /// destination encoding pair has no transcoder available.
    pub(crate) fn converter_not_found_error(store: &Store, msg: String) -> MonorubyErr {
        Self::encoding_subclass_error(store, "ConverterNotFoundError", msg)
    }

    /// `Encoding::UndefinedConversionError` — raised when a source
    /// character cannot be represented in the destination encoding.
    pub(crate) fn undefined_conversion_error(store: &Store, msg: String) -> MonorubyErr {
        let msg = crate::value::transcode::canonical_econv_message(msg);
        Self::encoding_subclass_error(store, "UndefinedConversionError", msg)
    }

    /// `Encoding::InvalidByteSequenceError` — raised when the input
    /// bytes are ill-formed under the source encoding.
    pub(crate) fn invalid_byte_sequence_error(store: &Store, msg: String) -> MonorubyErr {
        let msg = crate::value::transcode::canonical_econv_message(msg);
        Self::encoding_subclass_error(store, "InvalidByteSequenceError", msg)
    }

    /// The same, carrying the five fields the exception exposes
    /// (`#source_encoding_name`, `#destination_encoding_name`,
    /// `#error_bytes`, `#readagain_bytes`, `#incomplete_input?`) as an
    /// Array payload that `Executor::take_ex_obj` unpacks into ivars.
    /// CRuby's message names only the offending bytes, so — unlike the
    /// converter-raised errors — there is nothing left in the text for
    /// the accessors to parse the encodings back out of.
    pub(crate) fn invalid_byte_sequence_error_detail(
        store: &Store,
        msg: String,
        detail: Value,
    ) -> MonorubyErr {
        let msg = crate::value::transcode::canonical_econv_message(msg);
        let mut err = Self::encoding_subclass_error(store, "InvalidByteSequenceError", msg);
        err.payload = Some((detail, ENC_ERR_PAYLOAD));
        err
    }

    /// A `to_a` that answered neither an Array nor nil.
    pub(crate) fn cant_convert_error_to_a(store: &Store, v: Value, result: Value) -> MonorubyErr {
        Self::cant_convert_error(store, v, result, "Array", IdentId::TO_A)
    }

    pub fn cant_convert_error_ary(store: &Store, v: Value, result: Value) -> MonorubyErr {
        Self::cant_convert_error(store, v, result, "Array", IdentId::TO_ARY)
    }

    pub fn cant_convert_error_int(store: &Store, v: Value, result: Value) -> MonorubyErr {
        Self::cant_convert_error(store, v, result, "Integer", IdentId::TO_INT)
    }

    pub fn cant_convert_error_f(store: &Store, v: Value, result: Value) -> MonorubyErr {
        Self::cant_convert_error(store, v, result, "Float", IdentId::TO_F)
    }

    pub fn cant_convert_error(
        store: &Store,
        v: Value,
        result: Value,
        target: &str,
        method: IdentId,
    ) -> MonorubyErr {
        let class = v.get_real_class_name(store);
        MonorubyErr::typeerr(format!(
            // CRuby words this one "to", not "into": the "into" form is
            // for an object with no conversion method at all, while this
            // is a conversion that ran and answered the wrong type
            // (`conversion_mismatch`).
            "can't convert {class} to {target} ({class}#{method} gives {})",
            result.get_real_class_name(store),
        ))
        .quoting_both(store, v, result)
    }

    ///
    /// Set TypeError with message "can't convert *class of val* into Float"
    /// (nil / true / false by keyword).
    ///
    pub(crate) fn cant_convert_into_float(store: &Store, val: Value) -> MonorubyErr {
        MonorubyErr::typeerr(format!(
            "can't convert {} into Float",
            val.builtin_class_name(store)
        ))
        .quoting(store, val)
    }

    ///
    /// Set TypeError with message "*val* can't be coerced into {`msg`}",
    /// naming `val` as CRuby's `coerce_failed` does (a special constant
    /// by `inspect`, anything else by class).
    ///
    pub(crate) fn cant_coerced_into(
        store: &Store,
        _op: IdentId,
        val: Value,
        msg: &'static str,
    ) -> MonorubyErr {
        MonorubyErr::typeerr(format!(
            "{} can't be coerced into {msg}",
            val.coerce_failed_name(store)
        ))
        .quoting(store, val)
    }

    pub(crate) fn wrong_argument_type(
        store: &Store,
        val: Value,
        expected: &'static str,
    ) -> MonorubyErr {
        MonorubyErr::typeerr(format!(
            "wrong argument type {} (expected {expected})",
            val.builtin_class_name(store),
        ))
        .quoting(store, val)
    }

    pub(crate) fn argumenterr(msg: impl ToString) -> MonorubyErr {
        MonorubyErr::new(MonorubyErrKind::Arguments, msg)
    }

    pub(crate) fn exponent_is_too_large() -> MonorubyErr {
        MonorubyErr::argumenterr("exponent is too large")
    }

    pub(crate) fn zero_width_padding() -> MonorubyErr {
        MonorubyErr::argumenterr("zero width padding")
    }

    pub(crate) fn negative_argument() -> MonorubyErr {
        MonorubyErr::argumenterr("negative argument")
    }

    pub(crate) fn negative_array_size() -> MonorubyErr {
        MonorubyErr::argumenterr("negative array size")
    }

    pub(crate) fn create_proc_no_block() -> MonorubyErr {
        MonorubyErr::argumenterr("tried to create Proc object without a block")
    }

    pub(crate) fn indexerr(msg: impl ToString) -> MonorubyErr {
        MonorubyErr::new(MonorubyErrKind::Index, msg)
    }

    pub(crate) fn keyerr_with(msg: String, receiver: Value, key: Value) -> MonorubyErr {
        MonorubyErr::new(MonorubyErrKind::Key(Some((receiver, key))), msg)
    }

    pub(crate) fn stopiterationerr(msg: String) -> MonorubyErr {
        MonorubyErr::new(MonorubyErrKind::StopIteration, msg)
    }

    /// `StopIteration` carrying the iterated method's return value
    /// (`StopIteration#result`).
    pub(crate) fn stopiterationerr_with_result(msg: String, result: Value) -> MonorubyErr {
        let mut err = MonorubyErr::new(MonorubyErrKind::StopIteration, msg);
        err.payload = Some((result, "result"));
        err
    }

    pub(crate) fn index_too_small(actual: i64, minimum: i64) -> MonorubyErr {
        MonorubyErr::indexerr(format!(
            "index {} too small for array; minimum: {}",
            actual, minimum,
        ))
    }

    pub(crate) fn frozenerr(msg: impl ToString) -> MonorubyErr {
        MonorubyErr::new(MonorubyErrKind::Frozen(None), msg)
    }

    ///
    /// `can't modify frozen C: <receiver>` (CRuby's
    /// `rb_error_frozen_object`).
    ///
    /// The receiver is shown in the builtin form here; its `inspect`
    /// method is asked by the first place the error passes that can run
    /// Ruby ([`FrozenReceiver`]).
    ///
    pub(crate) fn cant_modify_frozen(store: &Store, val: Value) -> MonorubyErr {
        let mut msg = format!("can't modify frozen {}: ", val.get_real_class_name(store));
        let at = msg.len() as u32;
        msg.push_str(&val.inspect(store));
        let end = msg.len() as u32;
        msg.push_str(&Self::frozen_created_at(val));
        let mut err = MonorubyErr::new(MonorubyErrKind::Frozen(Some(val)), msg).quoting(store, val);
        err.frozen_receiver = FrozenReceiver::Unshown { at, end };
        err
    }

    /// Under --debug-frozen-string-literal, point at the string
    /// literal's creation site (CRuby: `..., created at file:line`).
    fn frozen_created_at(val: Value) -> String {
        match crate::value::string_origin(val.id()) {
            Some(origin) => format!(", created at {origin}"),
            None => String::new(),
        }
    }

    ///
    /// Write the message of [`Self::cant_modify_frozen`] again, with the
    /// receiver shown as *shown*: what its `inspect` answered
    /// (`rb_inspect`), as bytes in *enc*. *builtin* is where the message
    /// has the builtin rendering (`FrozenReceiver::Unshown`).
    ///
    pub(crate) fn show_frozen_receiver(
        &mut self,
        store: &Store,
        val: Value,
        shown: &[u8],
        enc: Encoding,
        builtin: Option<(u32, u32)>,
    ) {
        // The method answered what the message already says, which is
        // the case for every class that has no `inspect` of its own.
        if let Some((at, end)) = builtin
            && self.raw_message.is_none()
            && (enc == Encoding::UTF8 || shown.is_ascii())
            && self.message.as_bytes().get(at as usize..end as usize) == Some(shown)
        {
            return;
        }
        // The class's name as `quoting` leaves it, which is exact where
        // the name is not UTF-8 text.
        let head = MonorubyErr::frozenerr(format!(
            "can't modify frozen {}: ",
            val.get_real_class_name(store)
        ))
        .quoting(store, val);
        let mut buf = MessageBuf::default();
        match &head.raw_message {
            Some((raw, enc)) => buf.push(store, raw, *enc),
            None => buf.push(store, head.message.as_bytes(), Encoding::UTF8),
        }
        buf.push(store, shown, enc);
        buf.push(
            store,
            Self::frozen_created_at(val).as_bytes(),
            Encoding::UTF8,
        );
        self.set_message_buf(buf);
    }

    pub(crate) fn loaderr(msg: impl ToString, path: PathBuf) -> MonorubyErr {
        MonorubyErr::new(MonorubyErrKind::Load(path), msg)
    }

    /// `cannot load such file -- <path>`, whatever stopped the read (a
    /// missing file, a directory): CRuby's `load_failed` names no cause.
    pub(crate) fn cant_load(path: &std::path::Path) -> MonorubyErr {
        MonorubyErr::loaderr(
            format!("cannot load such file -- {}", path.display()),
            path.into(),
        )
    }

    pub(crate) fn regexerr(msg: impl ToString) -> MonorubyErr {
        MonorubyErr::new(MonorubyErrKind::Regex, msg)
    }

    /// `Regexp::TimeoutError`. CRuby's message is the bare
    /// "regexp match timeout"; Onigmo's own error string for
    /// `ONIGERR_TIMEOUT` is worded the same, so the matcher can pass it
    /// straight through.
    pub fn regex_timeout_err(msg: impl Into<String>) -> MonorubyErr {
        MonorubyErr::new(MonorubyErrKind::RegexTimeout, msg.into())
    }

    /// `NoMemoryError`, with the message CRuby's allocator gives it.
    pub fn nomemoryerr() -> MonorubyErr {
        MonorubyErr::new(
            MonorubyErrKind::Other(NO_MEMORY_ERROR_CLASS),
            "failed to allocate memory",
        )
    }

    pub(crate) fn runtimeerr(msg: impl ToString) -> MonorubyErr {
        MonorubyErr::new(MonorubyErrKind::Runtime, msg)
    }

    /// The Ruby stack ran out: CRuby's `SystemStackError`.
    pub(crate) fn system_stack_error() -> MonorubyErr {
        MonorubyErr::new(
            MonorubyErrKind::Other(SYSTEM_STACK_ERROR_CLASS),
            "stack level too deep",
        )
    }

    pub(crate) fn signalexception(msg: impl ToString) -> MonorubyErr {
        MonorubyErr::new(MonorubyErrKind::Other(SIGNAL_EXCEPTION_CLASS), msg)
    }

    pub(crate) fn interrupt(msg: impl ToString) -> MonorubyErr {
        MonorubyErr::new(MonorubyErrKind::Other(INTERRUPT_CLASS), msg)
    }

    /// Internal marker: a blocking IO primitive observed `EINTR` while an
    /// async signal handler had recorded a pending signal. This never
    /// surfaces to Ruby — callers holding an `Executor` (the IO builtins,
    /// via `blocking_io_region` in builtins/io.rs) intercept it with
    /// [`MonorubyErr::is_signal_interrupt`], run the VM poll point (which
    /// raises the converted `SignalException` or runs the `Signal.trap`
    /// handler), and restart the operation when the handler returned
    /// normally.
    pub(crate) fn signal_interrupt() -> MonorubyErr {
        MonorubyErr::new(MonorubyErrKind::Runtime, SIGNAL_INTERRUPT_MSG)
    }

    /// Whether this error is the internal [`MonorubyErr::signal_interrupt`]
    /// marker.
    pub(crate) fn is_signal_interrupt(&self) -> bool {
        self.kind == MonorubyErrKind::Runtime && self.message() == SIGNAL_INTERRUPT_MSG
    }

    /// Internal marker: a blocking IO primitive hit `EAGAIN` on an fd put
    /// into non-blocking mode by the blocking-IO emulation (or left non-blocking by `read_nonblock` /
    /// `write_nonblock`). This never surfaces to Ruby — `blocking_io_region`
    /// in builtins/io.rs intercepts it, parks the current thread on the fd
    /// with the GVL released (or, with no other live threads, blocks in
    /// `poll(2)` directly), and restarts the operation once the fd is ready.
    /// Bytes consumed before the interrupt were pushed back by the
    /// primitives, so the restart loses no data.
    pub(crate) fn would_block_interrupt() -> MonorubyErr {
        MonorubyErr::new(MonorubyErrKind::Runtime, WOULD_BLOCK_INTERRUPT_MSG)
    }

    /// Whether this error is the internal
    /// [`MonorubyErr::would_block_interrupt`] marker.
    pub(crate) fn is_would_block_interrupt(&self) -> bool {
        self.kind == MonorubyErrKind::Runtime && self.message() == WOULD_BLOCK_INTERRUPT_MSG
    }

    /// Construct a FatalError. Used when a Rust `panic!` is caught at an
    /// `extern "C"` boundary. FatalError propagates up through Ruby's
    /// `rescue` handlers without being caught.
    pub fn fatal(msg: impl ToString) -> MonorubyErr {
        MonorubyErr::new(MonorubyErrKind::Fatal, msg)
    }

    /// Construct a recoverable `SyntaxError` seeded with a single
    /// source-location frame so the interpreter's "where did it
    /// happen?" formatter has something to print. Used by the Prism
    /// backend when its lowerer hits a node it can't yet translate:
    /// Prism parsed the file fine, but the construct is not accepted
    /// by this implementation, so `SyntaxError` is the correct Ruby
    /// class and — unlike a `FatalError` — it can be `rescue`d, so a
    /// single unsupported construct only fails its own example
    /// instead of aborting the whole process.
    pub fn syntax_with_loc(msg: impl ToString, loc: Loc, sourceinfo: SourceInfoRef) -> MonorubyErr {
        MonorubyErr::new_with_loc(
            MonorubyErrKind::Syntax,
            msg.to_string(),
            loc,
            sourceinfo,
            None,
        )
    }

    /// Convenience: is this error a fatal (panic-caught) one?
    pub fn is_fatal(&self) -> bool {
        self.kind.is_fatal()
    }

    pub(crate) fn ioerr(msg: impl ToString) -> MonorubyErr {
        MonorubyErr::new(MonorubyErrKind::IO, msg)
    }

    /// `EOFError` (a subclass of `IOError` defined in Ruby). Falls
    /// back to a plain `IOError` if the class can't be resolved.
    /// `ThreadError` (defined in Ruby in startup.rb). Falls back to a
    /// plain `RuntimeError` if the class can't be resolved.
    pub(crate) fn not_implemented_err(store: &Store, msg: impl ToString) -> MonorubyErr {
        let cid = store
            .get_constant_noautoload(OBJECT_CLASS, IdentId::get_id("NotImplementedError"))
            .and_then(|v| v.is_class_or_module())
            .map(|m| m.id());
        match cid {
            Some(cid) => MonorubyErr::new(MonorubyErrKind::Other(cid), msg.to_string()),
            None => MonorubyErr::new(MonorubyErrKind::Runtime, msg.to_string()),
        }
    }

    pub(crate) fn threaderr(store: &Store, msg: impl ToString) -> MonorubyErr {
        let cid = store
            .get_constant_noautoload(OBJECT_CLASS, IdentId::get_id("ThreadError"))
            .and_then(|v| v.is_class_or_module())
            .map(|m| m.id());
        match cid {
            Some(cid) => MonorubyErr::new(MonorubyErrKind::Other(cid), msg.to_string()),
            None => MonorubyErr::new(MonorubyErrKind::Runtime, msg.to_string()),
        }
    }

    pub(crate) fn eoferr(store: &Store, msg: impl ToString) -> MonorubyErr {
        let cid = store
            .get_constant_noautoload(OBJECT_CLASS, IdentId::get_id("EOFError"))
            .and_then(|v| v.is_class_or_module())
            .map(|m| m.id());
        match cid {
            Some(cid) => MonorubyErr::new(MonorubyErrKind::Other(cid), msg.to_string()),
            None => MonorubyErr::new(MonorubyErrKind::IO, msg.to_string()),
        }
    }

    /// Convert a `std::io::Error` into the appropriate Ruby Errno exception.
    ///
    /// Looks up the Errno module and the specific error class (e.g. `Errno::ENOTDIR`)
    /// using the OS error number. Falls back to `RuntimeError` if the class is not found.
    pub(crate) fn from_io_err(store: &Store, err: &std::io::Error, msg: String) -> MonorubyErr {
        if let Some(errno) = err.raw_os_error() {
            let errno_name = errno_to_name(errno);
            if let Some(errno_name) = errno_name {
                // Look up `Errno` module under Object
                let errno_module =
                    store.get_constant_noautoload(OBJECT_CLASS, IdentId::get_id("Errno"));
                if let Some(errno_module) = errno_module {
                    let errno_class_id = errno_module.as_class_id();
                    // Look up the specific error class (e.g. `ENOTDIR`) under `Errno`
                    let err_class =
                        store.get_constant_noautoload(errno_class_id, IdentId::get_id(errno_name));
                    if let Some(err_class) = err_class {
                        let class_id = err_class.as_class_id();
                        return Self::syserr(class_id, msg);
                    }
                }
            }
        }
        // Fallback to RuntimeError
        MonorubyErr::runtimeerr(msg)
    }

    /// A `SystemCallError` of class `class_id` with the message `msg`,
    /// tagged the way CRuby's `syserr_initialize` tags it: the strerror
    /// text is a string in the *locale* encoding, and what is appended
    /// to it (a path, a syscall name) only moves the result off that
    /// encoding when it carries non-ASCII bytes of its own. So under a
    /// `C` locale an all-ASCII message is US-ASCII, not UTF-8.
    fn syserr(class_id: ClassId, msg: String) -> MonorubyErr {
        let mut e = MonorubyErr::with_message(MonorubyErrKind::Other(class_id), msg);
        // Its encoding is decided here, not by the `rb_sprintf` rule of
        // the interpreter's other messages.
        e.given_message = true;
        let locale = crate::builtins::encoding::locale_encoding();
        if locale != crate::value::Encoding::UTF8 && e.message.is_ascii() {
            e.raw_message = Some((e.message.as_bytes().to_vec(), locale));
        }
        e
    }

    /// Create an Errno exception from a `std::io::Error` with a syscall name and path.
    ///
    /// Formats the message to match CRuby: `"<description> @ <syscall> - <path>"`
    /// For example: `"No such file or directory @ rb_sysopen - /path/to/file"`
    pub(crate) fn errno_with_path(
        store: &Store,
        err: &std::io::Error,
        syscall: &str,
        path: impl ErrnoText,
    ) -> MonorubyErr {
        let mut buf = MessageBuf::default();
        buf.push_ascii(&errno_description(err));
        buf.push_ascii(" @ ");
        buf.push_ascii(syscall);
        buf.push_ascii(" - ");
        path.push_to(&mut buf, store);
        Self::from_io_err_buf(store, err, buf)
    }

    /// [`Self::from_io_err`] with a message put together from Strings.
    fn from_io_err_buf(store: &Store, err: &std::io::Error, buf: MessageBuf) -> MonorubyErr {
        let (message, raw) = buf.into_message();
        let mut e = Self::from_io_err(store, err, message);
        if raw.is_some() {
            e.raw_message = raw;
        }
        e
    }

    /// The two-path form of [`Self::errno_with_path`], which CRuby's
    /// `syserr_fail2_in` renders for the calls that name an old and a
    /// new path (`File.symlink` / `.link` / `.rename`): both of them,
    /// as `(old, new)`, under the calling function's own tag.
    ///
    /// `EEXIST` is the exception: there CRuby names only the second
    /// path, and the tag it reports is `syserr_fail2_in` itself — that
    /// branch takes the function name from the helper rather than from
    /// its caller.
    pub(crate) fn errno_with_paths(
        store: &Store,
        err: &std::io::Error,
        syscall: &str,
        from: impl ErrnoText,
        to: impl ErrnoText,
    ) -> MonorubyErr {
        if err.raw_os_error() == Some(libc::EEXIST) {
            return Self::errno_with_path(store, err, "syserr_fail2_in", to);
        }
        let mut buf = MessageBuf::default();
        buf.push_ascii(&errno_description(err));
        buf.push_ascii(" @ ");
        buf.push_ascii(syscall);
        buf.push_ascii(" - (");
        from.push_to(&mut buf, store);
        buf.push_ascii(", ");
        to.push_to(&mut buf, store);
        buf.push_ascii(")");
        Self::from_io_err_buf(store, err, buf)
    }

    /// `rb_syserr_fail_str(e, str)`: `"<description> - <str>"`, `str`
    /// given as its bytes and encoding and appended to the strerror text
    /// (a string in the locale encoding) the way `rb_str_catf` appends a
    /// `%PRIsVALUE` argument — kept as it is when the two encodings are
    /// compatible, the result taking the one they share, and otherwise
    /// converted into the locale encoding with `?` / U+FFFD for what does
    /// not map (`IO.popen` of a UTF-16 command, #2248).
    pub(crate) fn errno_with_str(
        store: &Store,
        err: &std::io::Error,
        bytes: &[u8],
        enc: crate::value::Encoding,
    ) -> MonorubyErr {
        let locale = crate::builtins::encoding::locale_encoding();
        let mut raw = format!("{} - ", errno_description(err)).into_bytes();
        let result_enc = if bytes.is_empty() {
            locale
        } else if enc.is_ascii_compatible() && locale.is_ascii_compatible() {
            raw.extend_from_slice(bytes);
            if bytes.is_ascii() { locale } else { enc }
        } else {
            let opts = crate::value::transcode::TranscodeOpts {
                invalid_replace: true,
                undef_replace: true,
                ..Default::default()
            };
            match crate::value::transcode_bytes_with_opts(bytes, enc, locale, &opts, store) {
                Ok(converted) => raw.extend_from_slice(&converted),
                Err(_) => raw.extend_from_slice(bytes),
            }
            locale
        };
        let mut e = Self::from_io_err(store, err, String::from_utf8_lossy(&raw).into_owned());
        e.raw_message = Some((raw, result_enc));
        e
    }

    /// Create an Errno exception from a `std::io::Error` with just a path (no syscall name).
    ///
    /// Formats the message to match CRuby: `"<description> - <path>"`
    /// For example: `"No such file or directory - /path/to/file"`
    pub(crate) fn errno_with_msg(
        store: &Store,
        err: &std::io::Error,
        text: impl ErrnoText,
    ) -> MonorubyErr {
        let mut buf = MessageBuf::default();
        buf.push_ascii(&errno_description(err));
        buf.push_ascii(" - ");
        text.push_to(&mut buf, store);
        Self::from_io_err_buf(store, err, buf)
    }

    /// An OS error for the IO layer to hand to the IO builtins, which
    /// make it the `Errno::*` it is (`errnoify`): a RuntimeError tagged
    /// with the errno ([`OS_ERRNO_PAYLOAD`]), its message CRuby's
    /// `rb_syserr_fail_path(e, path)` from *func* — `"<description> @
    /// <func> - <path>"`, or the bare description for a stream with no
    /// path.
    pub(crate) fn os_error_pending(
        err: &std::io::Error,
        func: &str,
        path: Option<(&[u8], Encoding)>,
    ) -> MonorubyErr {
        let mut buf = MessageBuf::default();
        buf.push_ascii(&errno_description(err));
        if let Some((path, enc)) = path {
            buf.push_ascii(" @ ");
            buf.push_ascii(func);
            buf.push_ascii(" - ");
            // A path is in an ASCII-compatible encoding, so it goes in as
            // it is.
            buf.push_first(path, enc);
        }
        let (message, raw) = buf.into_message();
        let mut e = MonorubyErr::runtimeerr(message);
        e.raw_message = raw;
        let errno = err.raw_os_error().unwrap_or(0);
        e.payload = Some((Value::integer(errno as i64), OS_ERRNO_PAYLOAD));
        e
    }

    /// Errno exception whose message is the bare strerror description
    /// (e.g. `Errno::EBADF: Bad file descriptor`), like CRuby raises when
    /// there is no path/context to append.
    pub(crate) fn errno_plain(store: &Store, err: &std::io::Error) -> MonorubyErr {
        let desc = errno_description(err);
        Self::from_io_err(store, err, desc)
    }

    /// Mark this (`SystemCallError`) to end the process by `signo` if it
    /// goes uncaught, silently — what CRuby's `rb_sys_fail_on_write`
    /// does for an `EPIPE` on a stream with `FMODE_SIGNAL_ON_EPIPE`
    /// (`STDOUT`): the error is still an ordinary, rescuable
    /// `Errno::EPIPE`.
    pub(crate) fn with_exit_signal(mut self, signo: i32) -> MonorubyErr {
        self.payload = Some((Value::integer(signo as i64), SIGNO_PAYLOAD));
        self
    }

    /// The signal [`MonorubyErr::with_exit_signal`] attached, before or
    /// after the exception object was materialized (a re-raise of the
    /// rescued object, a `Thread#join` handing it on).
    fn exit_signal(&self, store: &Store) -> Option<i32> {
        if let Some((val, SIGNO_PAYLOAD)) = self.payload {
            return val.try_fixnum().map(|n| n as i32);
        }
        let obj = self.original?;
        store
            .get_ivar(obj, IdentId::get_id(SIGNO_IVAR))
            .and_then(|v| v.try_fixnum())
            .map(|n| n as i32)
    }

    pub(crate) fn rangeerr(msg: impl ToString) -> MonorubyErr {
        MonorubyErr::new(MonorubyErrKind::Range, msg)
    }

    pub(crate) fn float_out_of_range_of_integer(f: f64) -> MonorubyErr {
        MonorubyErr::rangeerr(format!(
            "float {} out of range of integer",
            crate::executor::format::float_g_image_with(f, 10)
        ))
    }

    pub fn localjumperr(msg: impl ToString) -> MonorubyErr {
        MonorubyErr::new(MonorubyErrKind::LocalJump, msg)
    }

    pub(crate) fn localjumperr_with_val(msg: impl ToString, val: Value) -> MonorubyErr {
        let mut err = MonorubyErr::new(MonorubyErrKind::LocalJump, msg);
        err.payload = Some((val, "return"));
        err
    }

    /// LocalJumpError "break from proc-closure", carrying the break value
    /// (`#exit_value`) and `#reason` `:break` as CRuby's does.
    pub(crate) fn break_from_proc_closure(val: Value) -> MonorubyErr {
        let mut err = MonorubyErr::new(MonorubyErrKind::LocalJump, "break from proc-closure");
        err.payload = Some((val, "break"));
        err
    }

    /// `rb_iter_break` with no block to leave: LocalJumpError "unexpected
    /// break".
    pub(crate) fn unexpected_break(val: Value) -> MonorubyErr {
        let mut err = MonorubyErr::new(MonorubyErrKind::LocalJump, "unexpected break");
        err.payload = Some((val, "break"));
        err
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum MonorubyErrKind {
    Exception,
    /// `NoMethodError`. `name` is the missing method name (surfaced as
    /// `NoMethodError#name`); `receiver` is the receiver `Value` (surfaced
    /// as `#receiver`). Either may be absent for errors built without that
    /// context.
    NotMethod {
        name: Option<IdentId>,
        receiver: Option<Value>,
    },
    Arguments,
    Syntax,
    Unimplemented,
    /// `NameError` with an optional `name` symbol that the
    /// `NameError#name` Ruby method exposes (e.g. the missing constant
    /// or method name passed to `Module#instance_method`) and an optional
    /// receiver `Value` surfaced by `NameError#receiver`.
    Name(Option<IdentId>, Option<Value>),
    DivideByZero,
    LocalJump,
    Range,
    Type,
    Index,
    /// `FrozenError` with an optional frozen receiver `Value`, surfaced by
    /// `FrozenError#receiver`.
    Frozen(Option<Value>),
    Load(PathBuf),
    Regex,
    /// `Regexp::TimeoutError` — a match that ran past `Regexp.timeout`.
    /// Separate from `Regex` because it is a *subclass*: `rescue
    /// RegexpError` still catches it, `rescue Regexp::TimeoutError`
    /// catches only this.
    RegexTimeout,
    Runtime,
    IO,
    /// `KeyError` with optional `(receiver, key)` `Value`s.
    Key(Option<(Value, Value)>),
    Fiber,
    StopIteration,
    SystemExit(i64),
    Other(ClassId),
    MethodReturn(Value, Lfp),
    /// `break` escaping a block: carries the break value, the block's
    /// FuncId, and the block's outer (defining) frame. The unwinder
    /// resumes the defining frame's in-progress call *if* that call is
    /// the one that received this block literal (checked against the
    /// frame's current call site); otherwise it degrades to
    /// LocalJumpError ("break from proc-closure"). Mirrors CRuby's
    /// BREAK catch-table mechanism.
    BlockBreak(Value, FuncId, Lfp),
    Retry,
    Redo,
    /// A capture (`binding` / `eval`) reached a compiled frame in place
    /// while the frame was inside a frameless runtime helper. Never seen by
    /// Ruby code: the frame's error exit turns it into a re-run of the
    /// instruction in the interpreter (`runtime::convert_frame_for_capture`,
    /// `jit_module::handle_error`).
    JitReenter,
    /// Kernel#throw — carries (tag, value). Not catchable by `rescue`;
    /// only `Kernel#catch` with a matching tag intercepts it.
    Throw(Value, Value),
    /// `Fiber#kill` unwind: runs `ensure` clauses but is skipped by every
    /// `rescue` (like `Throw`), and is swallowed at the fiber boundary by
    /// whichever pending `resume`/`transfer` call receives the killed
    /// fiber's termination.
    FiberKill,
    /// FatalError — raised when a Rust `panic!` is caught at an `extern "C"`
    /// boundary. Deliberately NOT catchable from Ruby `rescue` (even
    /// `rescue Exception`); propagates up to the top level.
    Fatal,
}

impl MonorubyErrKind {
    /// Whether this is no exception but a non-local exit (`return` /
    /// `break` out of a block, `throw`, ...) on its way.
    pub(crate) fn is_nonlocal_exit(&self) -> bool {
        matches!(
            self,
            MonorubyErrKind::MethodReturn(..)
                | MonorubyErrKind::BlockBreak(..)
                | MonorubyErrKind::Throw(..)
                | MonorubyErrKind::FiberKill
                | MonorubyErrKind::Retry
                | MonorubyErrKind::JitReenter
                | MonorubyErrKind::Redo
        )
    }

    /// Returns true if this error must not be caught by any Ruby-level
    /// `rescue` clause. See `MonorubyErrKind::Fatal`.
    pub fn is_fatal(&self) -> bool {
        matches!(self, MonorubyErrKind::Fatal)
    }
}

impl MonorubyErrKind {
    pub fn from_class_id(class_id: ClassId) -> Self {
        match class_id {
            EXCEPTION_CLASS => MonorubyErrKind::Exception,
            NO_METHOD_ERROR_CLASS => MonorubyErrKind::NotMethod {
                name: None,
                receiver: None,
            },
            ARGUMENTS_ERROR_CLASS => MonorubyErrKind::Arguments,
            SYNTAX_ERROR_CLASS => MonorubyErrKind::Syntax,
            UNIMPLEMENTED_ERROR_CLASS => MonorubyErrKind::Unimplemented,
            NAME_ERROR_CLASS => MonorubyErrKind::Name(None, None),
            ZERO_DIVISION_ERROR_CLASS => MonorubyErrKind::DivideByZero,
            LOCAL_JUMP_ERROR_CLASS => MonorubyErrKind::LocalJump,
            RANGE_ERROR_CLASS => MonorubyErrKind::Range,
            TYPE_ERROR_CLASS => MonorubyErrKind::Type,
            INDEX_ERROR_CLASS => MonorubyErrKind::Index,
            FROZEN_ERROR_CLASS => MonorubyErrKind::Frozen(None),
            LOAD_ERROR_CLASS => MonorubyErrKind::Load(PathBuf::new()),
            REGEX_ERROR_CLASS => MonorubyErrKind::Regex,
            REGEX_TIMEOUT_ERROR_CLASS => MonorubyErrKind::RegexTimeout,
            RUNTIME_ERROR_CLASS => MonorubyErrKind::Runtime,
            IO_ERROR_CLASS => MonorubyErrKind::IO,
            KEY_ERROR_CLASS => MonorubyErrKind::Key(None),
            FIBER_ERROR_CLASS => MonorubyErrKind::Fiber,
            STOP_ITERATION_CLASS => MonorubyErrKind::StopIteration,
            SYSTEM_EXIT_ERROR_CLASS => MonorubyErrKind::SystemExit(0),
            _ => MonorubyErrKind::Other(class_id),
        }
    }
}

/// Return a human-readable description for an `std::io::Error`, matching
/// CRuby's `Errno` messages (sourced from `strerror`). Returns
/// `"Unknown error"` for non-OS errors.
pub(crate) fn errno_description(err: &std::io::Error) -> String {
    match err.raw_os_error() {
        Some(errno) => crate::builtins::errno::strerror(errno),
        None => "Unknown error".to_string(),
    }
}

/// Map a raw OS errno number to the corresponding Ruby `Errno::E*` class
/// name. Delegates to the canonical table populated by `errno::init`.
fn errno_to_name(errno: i32) -> Option<&'static str> {
    crate::builtins::errno::errno_to_name(errno)
}

#[cfg(test)]
mod tests {
    use crate::tests::*;

    /// The class names of one message in two encodings: a well-formed
    /// message in the first one's. CRuby's answer is a broken String (see
    /// `MessageBuf`), so there is nothing to compare with.
    #[test]
    fn message_of_two_encodings() {
        run_test_no_result_check(
            r##"
        def msg
          yield
        rescue TypeError => e
          e.message
        end
        euc = Object.const_set("Ａあ".encode("EUC-JP"), Class.new { def to_str() = $ret })
        utf8 = Object.const_set("Ｂい", Class.new { def to_str() = $ret })
        emoji = Object.const_set("Ｃ😀", Class.new)
        [
          [euc, utf8, "Ａあ", "Ｂい", "EUC-JP"], [utf8, euc, "Ｂい", "Ａあ", "UTF-8"],
          [euc, emoji, "Ａあ", "Ｃ?", "EUC-JP"],
        ].each do |from, to, a, b, enc|
          $ret = to.new
          m = msg { "a" + from.new }
          expected = "can't convert #{a} to String (#{a}#to_str gives #{b})".encode(enc)
          raise [m, m.encoding].inspect unless m == expected && m.encoding == expected.encoding
        end
        "##,
        );
    }

    #[test]
    fn message_buf_conversion() {
        use crate::value::Encoding;
        let globals = crate::Globals::new_test();
        let utf16 = [0x42, 0x30, 0x41, 0x00]; // "あA"
        // What is not ASCII compatible cannot give a message its encoding.
        let mut buf = super::MessageBuf::default();
        buf.push_ascii("name ");
        buf.push(&globals.store, &utf16, Encoding::Utf16Le);
        assert_eq!(buf.into_message(), ("name あA".to_string(), None));
        // Nor does it change the one the message has.
        let mut buf = super::MessageBuf::default();
        buf.push(&globals.store, b"\xa4\xa2", Encoding::EucJp(0));
        buf.push(&globals.store, &utf16, Encoding::Utf16Le);
        let (_, raw) = buf.into_message();
        assert_eq!(
            raw,
            Some((b"\xa4\xa2\xa4\xa2A".to_vec(), Encoding::EucJp(0)))
        );
    }

    #[test]
    fn error() {
        run_test_error(
            r##"
        A=3
        class A
        end
        "##,
        );
        run_test_error(
            r##"
        A=3
        class C < A
        end
        "##,
        );
        run_test_error(
            r##"
        class S1; end
        class S2; end
        class C < S1; end
        class C < S2; end
        end
        "##,
        );
        run_test_error(
            r##"
        class S; end
        class C < S
            def f
                super
            end
        end
        C.new.f
        "##,
        );
        run_test_error(
            r##"
        class C
            def f
                yield
            end
        end
        C.new.f
        "##,
        );
        run_test_error(
            r##"
        attr_accessor 2
        "##,
        );
        run_test_error(
            r##"
        require 2
        "##,
        );
        run_test_error(
            r##"
        Math.sqrt("e")
        "##,
        );
        run_test_error(
            r##"
        require "ffff"
        "##,
        );
    }

    #[test]
    fn errno_from_dir_operations() {
        // Dir.rmdir on non-existent path triggers Errno::ENOENT
        run_test_no_result_check(
            r#"
            begin
              Dir.rmdir("/nonexistent_dir_xyz_123")
              raise "should have raised"
            rescue Errno::ENOENT
              # expected
            end
            "#,
        );
        // Dir.mkdir on existing directory triggers Errno::EEXIST
        run_test_no_result_check(
            r#"
            begin
              Dir.mkdir("/tmp")
              raise "should have raised"
            rescue Errno::EEXIST
              # expected
            end
            "#,
        );
    }

    #[test]
    fn errno_syscall_errors() {
        // Dir.rmdir on a non-directory triggers Errno::ENOTDIR
        // Dir.mkdir on existing directory triggers Errno::EEXIST
        // File.open on a non-existent file raises Errno::ENOENT
        // File.read on a non-existent file raises Errno::ENOENT
        // File.delete on a non-existent file raises Errno::ENOENT
        // File.readlines on a non-existent file raises Errno::ENOENT
        // File.size on a non-existent file raises Errno::ENOENT
        // File.write to a directory raises Errno::EISDIR
        // IO.read on a non-existent file raises Errno::ENOENT
        // IO.sysopen on a non-existent file raises Errno::ENOENT
        // Dir.chdir to a non-existent directory raises Errno::ENOENT
        // Dir.entries on a non-existent directory raises Errno::ENOENT
        run_tests(&[
            r#"
            begin
              Dir.rmdir("Cargo.toml")
            rescue Errno::ENOTDIR => e
              e.is_a?(SystemCallError)
            end
            "#,
            r#"
            begin
              Dir.mkdir("/tmp")
            rescue Errno::EEXIST => e
              e.is_a?(SystemCallError)
            end
            "#,
            r#"
            begin
              File.open("/nonexistent_file_xyz_123")
            rescue Errno::ENOENT => e
              e.is_a?(SystemCallError)
            end
            "#,
            r#"
            begin
              File.read("/nonexistent_file_xyz_123")
            rescue Errno::ENOENT => e
              e.is_a?(SystemCallError)
            end
            "#,
            r#"
            begin
              File.delete("/nonexistent_file_xyz_123")
            rescue Errno::ENOENT => e
              e.is_a?(SystemCallError)
            end
            "#,
            r#"
            begin
              File.readlines("/nonexistent_file_xyz_123")
            rescue Errno::ENOENT => e
              e.is_a?(SystemCallError)
            end
            "#,
            r#"
            begin
              File.size("/nonexistent_file_xyz_123")
            rescue Errno::ENOENT => e
              e.is_a?(SystemCallError)
            end
            "#,
            r#"
            begin
              File.write("/tmp", "test")
            rescue Errno::EISDIR => e
              e.is_a?(SystemCallError)
            end
            "#,
            r#"
            begin
              IO.read("/nonexistent_file_xyz_123")
            rescue Errno::ENOENT => e
              e.is_a?(SystemCallError)
            end
            "#,
            r#"
            begin
              IO.sysopen("/nonexistent_file_xyz_123")
            rescue Errno::ENOENT => e
              e.is_a?(SystemCallError)
            end
            "#,
            r#"
            begin
              Dir.chdir("/nonexistent_dir_xyz_123")
            rescue Errno::ENOENT => e
              e.is_a?(SystemCallError)
            end
            "#,
            r#"
            begin
              Dir.entries("/nonexistent_dir_xyz_123")
            rescue Errno::ENOENT => e
              e.is_a?(SystemCallError)
            end
            "#,
        ]);
    }
}
