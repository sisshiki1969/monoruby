use crate::ast::CmpKind;
use crate::bytecodegen::{BinOpK, UnOpK};

use super::*;
use crate::fork::ForkableRwLock;
use crate::value::{Encoding, rvalue::fstring};
use std::num::NonZeroU32;

/// The table is one per process, shared by every OS thread that runs an
/// interpreter (the test harness runs one per test thread over it). A
/// `fork(2)` that catches another thread mid-intern would leave the
/// child a lock held by a thread it does not have, blocking its first
/// `get_id` — `File.open` (`init_io_encodings`), or anything else — so
/// the forking thread takes the lock first ([`prepare_fork`]) and the
/// child replaces it (`crate::fork`).
static ID: ForkableRwLock<IdentifierTable> = ForkableRwLock::new(IdentifierTable::new);

/// The table's lock, held across a `fork(2)` — see [`crate::fork`].
pub(crate) type ForkLock = crate::fork::ForkGuard<IdentifierTable>;

/// Take the table's lock for a `fork(2)` — see [`ForkLock`].
pub(crate) fn prepare_fork() -> ForkLock {
    ID.prepare_fork()
}

///
/// Identifier name: either a valid UTF-8 string or raw bytes (binary/ASCII-8BIT).
///
#[derive(Clone, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub enum IdentName {
    Utf8(String),
    Bytes(Vec<u8>),
}

impl IdentName {
    /// Returns the name as &str if UTF-8, or a lossy representation for binary.
    pub fn to_string_lossy(&self) -> String {
        match self {
            IdentName::Utf8(s) => s.clone(),
            IdentName::Bytes(b) => String::from_utf8_lossy(b).into_owned(),
        }
    }

    /// Returns the underlying bytes.
    pub fn as_bytes(&self) -> &[u8] {
        match self {
            IdentName::Utf8(s) => s.as_bytes(),
            IdentName::Bytes(b) => b.as_slice(),
        }
    }

    /// Returns &str if UTF-8, None if binary.
    pub fn as_str(&self) -> Option<&str> {
        match self {
            IdentName::Utf8(s) => Some(s.as_str()),
            IdentName::Bytes(_) => None,
        }
    }

    /// Returns true if this is a valid UTF-8 name.
    pub fn is_utf8(&self) -> bool {
        matches!(self, IdentName::Utf8(_))
    }

    /// Returns true if the name consists of only ASCII characters.
    pub fn is_ascii(&self) -> bool {
        self.as_bytes().is_ascii()
    }
}

/// The first of the 128 characters (U+10FF80..=U+10FFFF, in
/// Supplementary Private Use Area-B) that stand for the bytes
/// 0x80..=0xFF of an identifier in a non-UTF-8 source while the name
/// travels through the AST as a Rust `String` ([`carry_source_ident`]).
const SOURCE_BYTE_CARRIER: u32 = 0x10FF00;

/// An identifier of a **non-UTF-8** source as the AST carries it: ASCII
/// as it is, and every byte 0x80..=0xFF as the private-use character
/// `U+10FF00 + byte`, so the name is UTF-8 text the AST can hold whatever
/// the bytes are (`m\x87]` in Windows-31J, `V\xCF\x80x` in a BINARY
/// source), and the bytes come back exactly ([`IdentId::get_id_from_source`]).
///
/// Every non-ASCII byte is carried, valid UTF-8 or not: CRuby interns a
/// non-ASCII identifier under the source encoding, so a BINARY source's
/// `V\xCF\x80x` is a BINARY symbol, not the UTF-8 `:"Vπx"`.
pub(crate) fn carry_source_ident(bytes: &[u8]) -> String {
    bytes
        .iter()
        .map(|&b| {
            if b.is_ascii() {
                b as char
            } else {
                char::from_u32(SOURCE_BYTE_CARRIER + b as u32).unwrap()
            }
        })
        .collect()
}

/// The source bytes of a name [`carry_source_ident`] built, or `None`
/// for a name with no carried byte.
pub(crate) fn uncarry_source_ident(name: &str) -> Option<Vec<u8>> {
    let carried =
        |c: char| (SOURCE_BYTE_CARRIER + 0x80..=SOURCE_BYTE_CARRIER + 0xFF).contains(&(c as u32));
    if name.is_ascii() || !name.chars().any(carried) {
        return None;
    }
    let mut bytes = Vec::with_capacity(name.len());
    for c in name.chars() {
        if carried(c) {
            bytes.push((c as u32 - SOURCE_BYTE_CARRIER) as u8);
        } else {
            let mut buf = [0; 4];
            bytes.extend_from_slice(c.encode_utf8(&mut buf).as_bytes());
        }
    }
    Some(bytes)
}

impl std::fmt::Debug for IdentName {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            IdentName::Utf8(s) => write!(f, "{}", s),
            IdentName::Bytes(b) => write!(f, "{}", String::from_utf8_lossy(b)),
        }
    }
}

impl std::fmt::Display for IdentName {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            IdentName::Utf8(s) => write!(f, "{}", s),
            IdentName::Bytes(b) => write!(f, "{}", String::from_utf8_lossy(b)),
        }
    }
}

///
/// Wrapper of ID for strings.
///
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
#[repr(transparent)]
pub struct IdentId(NonZeroU32);

// `special_gvar_name` indexes SPECIAL_GVARS by id offset; pin the pairing.
const _: () = {
    let mut i = 0;
    while i < IdentId::SPECIAL_GVARS.len() {
        assert!(
            IdentId::SPECIAL_GVARS[i].1.0.get() == IdentId::GVAR_CHILD_STATUS.0.get() + i as u32
        );
        i += 1;
    }
};

impl std::default::Default for IdentId {
    fn default() -> Self {
        Self(NonZeroU32::new(1u32).unwrap())
    }
}

impl std::fmt::Debug for IdentId {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.get_name())
    }
}

impl std::fmt::Display for IdentId {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.get_name())
    }
}

impl From<IdentId> for usize {
    #[inline(always)]
    fn from(id: IdentId) -> usize {
        id.0.get() as usize
    }
}

impl From<IdentId> for u32 {
    #[inline(always)]
    fn from(id: IdentId) -> u32 {
        id.0.get()
    }
}

impl From<u32> for IdentId {
    #[inline(always)]
    fn from(id: u32) -> Self {
        let id = NonZeroU32::new(id).unwrap();
        IdentId(id)
    }
}

impl From<CmpKind> for IdentId {
    fn from(kind: CmpKind) -> Self {
        match kind {
            CmpKind::Eq => IdentId::_EQ,
            CmpKind::Ne => IdentId::_NEQ,
            CmpKind::Lt => IdentId::_LT,
            CmpKind::Le => IdentId::_LE,
            CmpKind::Gt => IdentId::_GT,
            CmpKind::Ge => IdentId::_GE,
            CmpKind::TEq => IdentId::_TEQ,
        }
    }
}

impl From<BinOpK> for IdentId {
    fn from(kind: BinOpK) -> Self {
        match kind {
            BinOpK::Add => IdentId::_ADD,
            BinOpK::Sub => IdentId::_SUB,
            BinOpK::Mul => IdentId::_MUL,
            BinOpK::Div => IdentId::_DIV,
            BinOpK::BitOr => IdentId::_BOR,
            BinOpK::BitAnd => IdentId::_BAND,
            BinOpK::BitXor => IdentId::_BXOR,
            BinOpK::Rem => IdentId::_REM,
            BinOpK::Exp => IdentId::_POW,
            BinOpK::Shl => IdentId::_SHL,
            BinOpK::Shr => IdentId::_SHR,
        }
    }
}

impl From<UnOpK> for IdentId {
    fn from(kind: UnOpK) -> Self {
        match kind {
            UnOpK::Neg => IdentId::_UMINUS,
            UnOpK::Pos => IdentId::_UPLUS,
            UnOpK::BitNot => IdentId::_BNOT,
            UnOpK::Not => IdentId::_NOT,
        }
    }
}

macro_rules! id {
    ($constant:expr) => {
        IdentId(std::num::NonZeroU32::new($constant).unwrap())
    };
}

impl IdentId {
    // The one-character operators take their ASCII code as their id, as
    // in CRuby, where `rb_intern("+") == '+'` and a C extension writes
    // `rb_funcall(x, '+', 1, y)`; the C API layer hands its `ID`s out as
    // these ids, so the same code works against monoruby. Everything
    // else predefined starts above the ASCII range (`PREDEFINED_FIRST`).
    pub const PREDEFINED_FIRST: u32 = 128;
    pub const INITIALIZE: IdentId = id!(128);
    pub const OBJECT: IdentId = id!(129);
    pub const NEW: IdentId = id!(130);
    pub const NAME: IdentId = id!(131);
    pub const _ADD: IdentId = id!(43);
    pub const _SUB: IdentId = id!(45);
    pub const _MUL: IdentId = id!(42);
    pub const _DIV: IdentId = id!(47);
    pub const _REM: IdentId = id!(37);
    pub const _POW: IdentId = id!(132);
    pub const _SHL: IdentId = id!(133);
    pub const _SHR: IdentId = id!(134);
    pub const _BOR: IdentId = id!(124);
    pub const _BAND: IdentId = id!(38);
    pub const _BXOR: IdentId = id!(94);
    pub const _BNOT: IdentId = id!(126);
    pub const _UMINUS: IdentId = id!(135);
    pub const _UPLUS: IdentId = id!(136);
    pub const _EQ: IdentId = id!(137);
    pub const _NEQ: IdentId = id!(138);
    pub const _GT: IdentId = id!(62);
    pub const _GE: IdentId = id!(139);
    pub const _LT: IdentId = id!(60);
    pub const _LE: IdentId = id!(140);
    pub const _CMP: IdentId = id!(141);
    pub const _TEQ: IdentId = id!(142);
    pub const _MATCH: IdentId = id!(143);
    pub const _INDEX: IdentId = id!(144);
    pub const _INDEX_ASSIGN: IdentId = id!(145);
    pub const _DOT3: IdentId = id!(146);

    pub const TO_S: IdentId = id!(147);
    pub const TO_PROC: IdentId = id!(148);
    pub const METHOD_MISSING: IdentId = id!(149);
    pub const EACH: IdentId = id!(150);
    pub const MAP: IdentId = id!(151);
    pub const _ALIAS_METHOD: IdentId = id!(152);
    pub const _ENUM_FUNC: IdentId = id!(153);
    pub const _NAME: IdentId = id!(154);
    pub const _MAIN: IdentId = id!(155);

    pub const FLOAT_SECOND: IdentId = id!(156);
    pub const SECOND: IdentId = id!(157);
    pub const FLOAT_MILLISECOND: IdentId = id!(158);
    pub const MILLISECOND: IdentId = id!(159);
    pub const FLOAT_MICROSECOND: IdentId = id!(160);
    pub const MICROSECOND: IdentId = id!(161);
    pub const NANOSECOND: IdentId = id!(162);

    pub const ENCODING: IdentId = id!(163);
    pub const UTF_8: IdentId = id!(164);
    pub const ASCII_8BIT: IdentId = id!(165);
    pub const _ENCODING: IdentId = id!(166);
    pub const TO_ARY: IdentId = id!(167);
    pub const TO_A: IdentId = id!(168);
    pub const ALLOCATE: IdentId = id!(169);
    pub const METHOD_ADDED: IdentId = id!(170);
    pub const HASH: IdentId = id!(171);
    pub const EQL_: IdentId = id!(172);
    pub const TO_STR: IdentId = id!(173);
    pub const TO_PATH: IdentId = id!(174);
    pub const SINGLETON_METHOD_ADDED: IdentId = id!(175);
    pub const METHOD_REMOVED: IdentId = id!(176);
    pub const METHOD_UNDEFINED: IdentId = id!(177);
    pub const CONST_ADDED: IdentId = id!(178);
    pub const INHERITED: IdentId = id!(179);
    pub const APPEND_FEATURES: IdentId = id!(180);
    pub const EXTEND_OBJECT: IdentId = id!(181);
    pub const EXTENDED: IdentId = id!(182);
    pub const INCLUDED: IdentId = id!(183);
    pub const PREPENDED: IdentId = id!(184);
    pub const _UNMATCH: IdentId = id!(185);
    pub const _NOT: IdentId = id!(33);
    pub const _BACKTICK: IdentId = id!(96);
    pub const INSPECT: IdentId = id!(186);
    pub const SINGLETON_METHOD_REMOVED: IdentId = id!(187);
    pub const SINGLETON_METHOD_UNDEFINED: IdentId = id!(188);
    pub const TO_INT: IdentId = id!(189);
    pub const TO_F: IdentId = id!(190);
    pub const INITIALIZE_COPY: IdentId = id!(191);
    pub const INITIALIZE_CLONE: IdentId = id!(192);
    pub const INITIALIZE_DUP: IdentId = id!(193);
    pub const RESPOND_TO_MISSING_: IdentId = id!(194);
    /// The hidden ivar `Integer#chr` hangs a mock encoding object on
    /// (`/encoding_override`). `String#encoding` probes it on every call,
    /// so it is interned up front rather than by name each time.
    pub const _ENCODING_OVERRIDE: IdentId = id!(195);
    /// `freeze`: the `StringFreeze` opcode (`"lit".freeze`) asks the
    /// basic-op table about `String#freeze` on every interpreted execution.
    pub const FREEZE: IdentId = id!(196);
    /// The hidden ivars a `Struct` / `Data` subclass carries: the member
    /// list and `keyword_init:`. Every instance creation reads both
    /// (`get_members`, `is_keyword_init`), so interning them by name on
    /// each `Struct.new` cost two `RwLock` reads and two string hashes
    /// per object.
    pub const _MEMBERS: IdentId = id!(197);
    pub const _KEYWORD_INIT: IdentId = id!(198);
    /// `/errinfo` (`ERRINFO_INTERNAL_GVAR`) — the internal name
    /// bytecodegen uses for the region-entry `$!` save of a protected
    /// region, outside the `$` namespace. Pre-interned so the
    /// JIT can recognize it with an integer compare rather than a lock and
    /// a string hash (`jit_load_gvar`'s fast path).
    pub const GVAR_ERRINFO_INTERNAL: IdentId = id!(199);
    /// `default`: what `Hash#[]` runs on a miss (CRuby's
    /// `rb_funcall(hash, id_default, 1, key)`), asked for on every miss;
    /// and what `gsub(regex, Hash)` checks is still the builtin before it
    /// probes the map directly instead of calling `Hash#[]`.
    pub const DEFAULT: IdentId = id!(200);
    pub const RESPOND_TO_: IdentId = id!(201);

    // The special global variables whose assignment `write_special_check`
    // (globals/gvar.rs) validates or coerces. Deliberately a *consecutive*
    // block: every global-variable write asks "is this one special?", and
    // with the block contiguous that is a single range check
    // ([`IdentId::is_special_gvar`]) instead of a name lookup — no String
    // is ever materialized for the ordinary-global fast path.
    pub const GVAR_CHILD_STATUS: IdentId = id!(202); // $?
    pub const GVAR_ARGF: IdentId = id!(203); // $<
    pub const GVAR_FILENAME: IdentId = id!(204); // $FILENAME
    pub const GVAR_IRS: IdentId = id!(205); // $/
    pub const GVAR_IRS_ALIAS: IdentId = id!(206); // $-0
    pub const GVAR_ORS: IdentId = id!(207); // $\
    pub const GVAR_OFS: IdentId = id!(208); // $,
    pub const GVAR_FS: IdentId = id!(209); // $;
    pub const GVAR_LINENO: IdentId = id!(210); // $.
    pub const GVAR_STDOUT: IdentId = id!(211); // $stdout
    pub const GVAR_STDERR: IdentId = id!(212); // $stderr
    pub const GVAR_VERBOSE: IdentId = id!(213); // $VERBOSE
    pub const GVAR_VERBOSE_V: IdentId = id!(214); // $-v
    pub const GVAR_VERBOSE_W: IdentId = id!(215); // $-w
    pub const GVAR_PROGRAM_NAME0: IdentId = id!(216); // $0
    pub const GVAR_PROGRAM_NAME: IdentId = id!(217); // $PROGRAM_NAME
    pub const GVAR_STDOUT_ALIAS: IdentId = id!(218); // $>
    /// The hidden ivar `pack('p')` hangs the pointed-to objects on
    /// (`/packed_pointers`). `String#unpack` / `unpack1` look it up on
    /// every call, so it is interned up front rather than by name each time.
    pub const _PACKED_POINTERS: IdentId = id!(219);
    /// The hidden ivar an IO keeps its read-conversion options in
    /// (`/ecopts`: `invalid:` / `undef:` / `replace:`). Every read that
    /// converts to an internal encoding looks it up.
    pub const _IO_ECOPTS: IdentId = id!(220);
    /// `coerce`: asked of the other operand by every numeric operator
    /// that does not know its class.
    pub const COERCE: IdentId = id!(221);
    /// `/receiver`: the receiver a NameError / NoMethodError / KeyError
    /// / FrozenError is about, read every time a NameError message is.
    pub const _RECEIVER: IdentId = id!(222);
    /// The globals `Encoding.default_external` / `.default_internal` are
    /// kept in. Every open, and every read that resolves its encodings,
    /// asks for them, so they are interned up front rather than by name
    /// each time.
    pub const GVAR_DEFAULT_EXTERNAL: IdentId = id!(223);
    pub const GVAR_DEFAULT_INTERNAL: IdentId = id!(224);
    /// `const_missing`: run on every evaluation of a constant reference a
    /// hook answers (its answer is never cached).
    pub const CONST_MISSING: IdentId = id!(225);
    /// The hidden ivar where an object that had an instance variable
    /// removed keeps the order of the rest (`Store::ordered_ivars`).
    pub const IVAR_ORDER: IdentId = id!(226);
    /// The names a call is forwarded by, which the dispatch of a frame is
    /// traced through (`rb_frame_this_func`, `__callee__`).
    pub const SEND: IdentId = id!(227);
    pub const __SEND__: IdentId = id!(228);
    pub const PUBLIC_SEND: IdentId = id!(229);
    pub const CALL: IdentId = id!(230);
    pub const OBJECT_ID: IdentId = id!(231);
    pub const __ID__: IdentId = id!(232);

    /// Name ↔ id pairing for the block above — the single source of truth:
    /// `IdentifierTable::new` interns from it, and [`Self::special_gvar_name`]
    /// reads a name back without materializing a String. Order must follow
    /// the ids (checked by the const assertion below).
    pub(crate) const SPECIAL_GVARS: [(&'static str, IdentId); 17] = [
        ("$?", Self::GVAR_CHILD_STATUS),
        ("$<", Self::GVAR_ARGF),
        ("$FILENAME", Self::GVAR_FILENAME),
        ("$/", Self::GVAR_IRS),
        ("$-0", Self::GVAR_IRS_ALIAS),
        ("$\\", Self::GVAR_ORS),
        ("$,", Self::GVAR_OFS),
        ("$;", Self::GVAR_FS),
        ("$.", Self::GVAR_LINENO),
        ("$stdout", Self::GVAR_STDOUT),
        ("$stderr", Self::GVAR_STDERR),
        ("$VERBOSE", Self::GVAR_VERBOSE),
        ("$-v", Self::GVAR_VERBOSE_V),
        ("$-w", Self::GVAR_VERBOSE_W),
        ("$0", Self::GVAR_PROGRAM_NAME0),
        ("$PROGRAM_NAME", Self::GVAR_PROGRAM_NAME),
        ("$>", Self::GVAR_STDOUT_ALIAS),
    ];

    /// Whether this id names one of the special globals above.
    pub(crate) fn is_special_gvar(self) -> bool {
        (Self::GVAR_CHILD_STATUS.0.get()..=Self::GVAR_STDOUT_ALIAS.0.get()).contains(&self.0.get())
    }

    /// The name of a special global, as a static str — the ids are
    /// consecutive, so this is an array index off the block's base.
    /// Callers must have checked [`Self::is_special_gvar`].
    pub(crate) fn special_gvar_name(self) -> &'static str {
        debug_assert!(self.is_special_gvar());
        Self::SPECIAL_GVARS[(self.0.get() - Self::GVAR_CHILD_STATUS.0.get()) as usize].0
    }
}

// Runtime symbols have a disjoint number range. A promoted ID keeps
// its number, so existing Values, Hash keys and object_ids stay valid.
// Never recycle a number: _id2ref must reject stale symbol words.
pub(crate) const DYNAMIC_BASE: u32 = 1 << 28;

struct Dynamic {
    name: Value, // kept alive by Entry::dynamic, never borrowed as 'static
    raw: bool,
    owners: smallvec::SmallVec<[usize; 1]>,
}

fn vm_id() -> usize {
    crate::vm::vm() as *const _ as usize
}

// Three indices cover the monotonically allocated dynamic IDs. Allocate
// only touched pages, including when a VM first sees a very high ID.
const PAGE: usize = u64::BITS as usize;
const CHUNK: usize = 512;
type SymbolChunk = [Option<Box<SymbolPage>>; CHUNK];

// The JIT walks the same three levels as local_name. Box and Value
// are non-null, so None is the zero word at every level.
pub(crate) const PAGE_BITS: u32 = PAGE.ilog2();
pub(crate) const CHUNK_BITS: u32 = CHUNK.ilog2();
const _: () = {
    assert!(PAGE.is_power_of_two() && CHUNK.is_power_of_two());
    assert!(std::mem::size_of::<Option<Value>>() == 8);
    assert!(std::mem::offset_of!(SymbolPage, names) == 0);
};

#[repr(C)]
struct SymbolPage {
    names: [Option<Value>; PAGE],
    // Store the hash alongside the page, not in the hot reverse table.
    // Each probe then touches only a 4-byte ID. Growth reads this column
    // without chasing String pointers or rehashing the bytes.
    hashes: [u64; PAGE],
    marks: u64,
}

pub(crate) struct LocalSymbols {
    // A pre-registered frozen receiver lives in the arena. A minor GC
    // skips old containers that may hold its only Symbol, so keep these
    // few names rooted until the next full trace.
    pub(crate) registered: Vec<IdentId>,
    chunks: crate::rvalue::MonoVec<Option<Box<SymbolChunk>>>,
    // Only IDs, never borrowed bytes. The corresponding name stays live
    // until sweep removes the ID, before the VM releases String handles.
    reverse: hashbrown::HashTable<IdentId, (), (), std::convert::Infallible>,
}

#[inline]
fn indices(id: u32) -> (usize, usize, usize) {
    let index = (id - DYNAMIC_BASE) as usize;
    (index / (PAGE * CHUNK), index / PAGE % CHUNK, index % PAGE)
}

#[inline]
fn local_name(chunks: &[Option<Box<SymbolChunk>>], id: u32) -> Option<Value> {
    let (c, p, i) = indices(id);
    chunks.get(c)?.as_ref()?[p].as_ref()?.names[i]
}

impl Default for LocalSymbols {
    fn default() -> Self {
        Self {
            registered: Vec::new(),
            chunks: crate::rvalue::MonoVec::with_capacity(0),
            reverse: Default::default(),
        }
    }
}

impl LocalSymbols {
    /// Stable address of the vector header inside this VM's allocator.
    /// The buffer itself can move on insertion and pages can vanish at GC.
    pub(crate) fn chunks_addr(&self) -> usize {
        std::ptr::addr_of!(self.chunks) as usize
    }

    #[inline]
    pub(crate) fn name(&self, id: u32) -> Option<Value> {
        local_name(&self.chunks, id)
    }

    fn lookup(&self, bytes: &[u8], enc: Encoding, hash: u64) -> Option<IdentId> {
        let Ok(found) = self.reverse.find(
            hash,
            |id, _, _| {
                Ok(fstring::has_content(
                    self.name(id.get()).unwrap(),
                    bytes,
                    enc,
                ))
            },
            &mut (),
            &mut (),
        );
        found.copied()
    }

    fn insert(&mut self, id: IdentId, name: Value, hash: u64) {
        let (c, p, i) = indices(id.get());
        if c >= self.chunks.len() {
            self.chunks.resize(c + 1); // zero-filled Option<Box<_>> slots
        }
        let chunk = self.chunks[c].get_or_insert_with(|| Box::new(std::array::from_fn(|_| None)));
        let page = chunk[p].get_or_insert_with(|| {
            Box::new(SymbolPage {
                names: [None; PAGE],
                hashes: [0; PAGE],
                marks: 0,
            })
        });
        debug_assert!(page.names[i].is_none());
        if !name.is_process_string() {
            self.registered.push(id);
        }
        page.names[i] = Some(name);
        page.hashes[i] = hash;
        page.marks |= 1 << i;
        let chunks = &self.chunks;
        self.reverse.insert_unique(hash, id, |id| {
            let (c, p, i) = indices(id.get());
            chunks[c].as_ref().unwrap()[p].as_ref().unwrap().hashes[i]
        });
    }

    pub(crate) fn clear_marks(&mut self) {
        for chunk in self.chunks.iter_mut().flatten() {
            for page in chunk.iter_mut().flatten() {
                page.marks = 0;
            }
        }
    }

    pub(crate) fn mark(&mut self, id: u32) -> Option<Value> {
        let (c, p, i) = indices(id);
        let page = self.chunks.get_mut(c)?.as_mut()?[p].as_mut()?;
        let bit = 1 << i;
        if page.marks & bit != 0 {
            return None;
        }
        let name = page.names[i]?;
        page.marks |= bit;
        Some(name)
    }

    pub(crate) fn alive(&self, id: u32) -> bool {
        let (c, p, i) = indices(id);
        self.chunks
            .get(c)
            .and_then(Option::as_ref)
            .and_then(|chunk| chunk[p].as_ref())
            .is_none_or(|page| page.names[i].is_none() || page.marks & (1 << i) != 0)
    }

    pub(crate) fn sweep(&mut self) {
        if self.reverse.is_empty() {
            return;
        }
        let vm = vm_id();
        let mut t = ID.write().unwrap();
        self.reverse.retain(|&mut id| {
            let (c, p, i) = indices(id.get());
            let page = self.chunks[c].as_mut().unwrap()[p].as_mut().unwrap();
            if page.marks & (1 << i) != 0 {
                return true;
            }
            page.names[i] = None;
            if let Some(d) = t.dynamic.get_mut(&id) {
                d.owners.retain(|owner| *owner != vm);
                if d.owners.is_empty() {
                    let d = t.dynamic.remove(&id).unwrap();
                    fstring::detach_symbol(id, d.name);
                }
            }
            false
        });
        drop(t);
        self.registered
            .retain(|id| local_name(&self.chunks, id.get()).is_some());
        for slot in self.chunks.iter_mut() {
            let Some(chunk) = slot else { continue };
            for page in chunk.iter_mut() {
                if page.as_ref().is_some_and(|p| p.marks == 0) {
                    *page = None;
                }
            }
            if chunk.iter().all(Option::is_none) {
                *slot = None;
            }
        }
        if self.reverse.is_empty() {
            self.chunks = crate::rvalue::MonoVec::with_capacity(0);
        }
    }
}

pub(crate) fn remove_vm(vm: &crate::vm::Vm) {
    retain_vms(|owner| owner != vm as *const _ as usize);
}

pub(crate) fn after_fork() {
    let vm = vm_id();
    retain_vms(|owner| owner == vm);
}

fn retain_vms(keep: impl Fn(usize) -> bool) {
    ID.write().unwrap().dynamic.retain(|&id, d| {
        d.owners.retain(|owner| keep(*owner));
        if d.owners.is_empty() {
            fstring::detach_symbol(id, d.name);
            return false;
        }
        true
    });
}

impl IdentId {
    pub(crate) fn high(self) -> bool {
        self.get() >= DYNAMIC_BASE
    }

    pub(crate) fn promoted(id: u32) -> bool {
        ID.read().unwrap().promoted.contains_key(&IdentId::from(id))
    }

    /// Taking an ID for a method, variable, instruction or other untraced
    /// storage makes it permanent. Ruby-only uses can keep the immediate.
    pub(crate) fn permanent(self) -> Self {
        if self.high() && !Self::promoted(self.get()) {
            ID.write().unwrap().promote(self);
        }
        self
    }

    pub(crate) fn runtime(bytes: &[u8], enc: Encoding, raw: bool) -> Option<Self> {
        let hash = fstring::content_hash(bytes, enc);
        if let Some(id) = crate::alloc::ALLOC.with_borrow(|a| a.symbols.lookup(bytes, enc, hash)) {
            return Some(id);
        }
        let vm = vm_id();
        let mut t = ID.write().unwrap();
        let existing = if raw {
            t.rev_table_bytes.get(&enc).and_then(|r| r.get(bytes))
        } else {
            t.rev_table
                .get(std::str::from_utf8(bytes).expect("text symbol"))
        };
        if let Some(&id) = existing {
            return Some(id);
        }
        let next = t.next_dynamic;
        // Keep the immediate object_id representable as a Fixnum.
        if next >= 1 << 30 && fstring::dynamic_id(bytes, enc).is_none() {
            return None;
        }
        let (id, name, local_name) = fstring::dynamic(bytes, enc, hash, Self::from(next));
        if id.get() == next {
            t.next_dynamic += 1;
        }
        let d = t.dynamic.entry(id).or_insert_with(|| Dynamic {
            name,
            raw,
            owners: Default::default(),
        });
        if !d.owners.contains(&vm) {
            d.owners.push(vm);
            crate::alloc::ALLOC.with_borrow_mut(|a| a.symbols.insert(id, local_name, hash));
        }
        Some(id)
    }

    #[inline]
    pub(crate) fn runtime_name(self) -> Value {
        if let Some(v) = crate::alloc::ALLOC.with_borrow(|a| a.symbols.name(self.get())) {
            return v;
        }
        // A promoted ID can outlive its original VM-local entry.
        fstring::symbol_name(self)
    }
}

impl IdentId {
    ///
    /// The id for a raw u32, or `None` for 0 (never a valid id).
    ///
    pub(crate) fn try_from_u32(id: u32) -> Option<Self> {
        NonZeroU32::new(id).map(IdentId)
    }

    ///
    /// Whether *id* names an interned identifier.
    ///
    pub(crate) fn exists(id: u32) -> bool {
        let t = ID.read().unwrap();
        id != 0 && (id as usize <= t.table.len() || t.visible(Self::from(id)))
    }

    ///
    /// Get an inner id as u32.
    ///
    pub(crate) fn get(&self) -> u32 {
        self.0.get()
    }

    ///
    /// Get an inner id as usize.
    ///
    fn to_usize(self) -> usize {
        self.0.get() as usize
    }
}

impl IdentId {
    ///
    /// Get *IdentId* from &str (UTF-8).
    ///
    pub fn get_id(name: &str) -> IdentId {
        // Almost every call re-interns a name that already exists (method
        // names, ivar keys, `$/`), so try the shared read lock first and
        // only escalate to the exclusive one on a genuine miss. Taking
        // the write lock unconditionally showed up as ~27% of `IO#gets`.
        if let Some(id) = ID.read().unwrap().rev_table.get(name) {
            return *id;
        }
        ID.write().unwrap().get_id(name)
    }

    ///
    /// The *IdentId* already interned for *name*, or `None`.
    ///
    /// A lookup, never an interning. The query APIs — `respond_to?`,
    /// `autoload?`, a named-capture reference, a regex subject — are
    /// handed arbitrary strings, and an internal ID is permanent: interning
    /// on their behalf grew the table by two entries on every railsbench
    /// request (the request id and the session cookie) and RSS with it.
    /// CRuby's `rb_check_id` draws the same line.
    ///
    pub fn try_get_id(name: &str) -> Option<IdentId> {
        if let Some(&id) = ID.read().unwrap().rev_table.get(name) {
            return Some(id);
        }
        let enc = if name.is_ascii() {
            Encoding::UsAscii
        } else {
            Encoding::UTF8
        };
        let mut t = ID.write().unwrap();
        t.rev_table
            .get(name)
            .copied()
            .or_else(|| t.promote_existing(name.as_bytes(), enc, false))
    }

    ///
    /// As [`try_get_id`], for the raw-bytes symbols of a non-UTF-8 String.
    ///
    pub fn try_get_id_from_bytes(bytes: &[u8], enc: crate::value::Encoding) -> Option<IdentId> {
        if let Some(&id) = ID
            .read()
            .unwrap()
            .rev_table_bytes
            .get(&enc)
            .and_then(|r| r.get(bytes))
        {
            return Some(id);
        }
        let mut t = ID.write().unwrap();
        t.rev_table_bytes
            .get(&enc)
            .and_then(|r| r.get(bytes))
            .copied()
            .or_else(|| t.promote_existing(bytes, enc, true))
    }

    ///
    /// Get *IdentId* from String (UTF-8).
    ///
    pub fn get_id_from_string(name: String) -> IdentId {
        ID.write().unwrap().get_id_from_string(name)
    }

    ///
    /// Get *IdentId* from raw bytes (binary/ASCII-8BIT).
    ///
    /// `enc` discriminates the symbol: same bytes interned under a
    /// different (ASCII-incompatible / non-UTF-8) encoding produce a
    /// distinct `IdentId`, matching CRuby's per-(bytes, encoding)
    /// symbol identity. The encoding is recorded so
    /// `Symbol#{to_s,name,encoding,inspect}` round-trip it.
    pub fn get_id_from_bytes(bytes: Vec<u8>, enc: crate::value::Encoding) -> IdentId {
        ID.write().unwrap().get_id_from_bytes(bytes, enc)
    }

    ///
    /// The *IdentId* an identifier of a source in `src_enc` names, as the
    /// AST carries it ([`carry_source_ident`]): a non-ASCII name of a
    /// non-UTF-8 source is interned per (bytes, source encoding), as
    /// CRuby interns it — `m\x87]` of a Windows-31J source is a
    /// Windows-31J symbol, `m\xCF\x80` of a BINARY one a BINARY symbol.
    /// Every other name is [`get_id`](Self::get_id)'s.
    ///
    pub(crate) fn get_id_from_source(name: &str, src_enc: crate::value::Encoding) -> IdentId {
        use crate::value::Encoding;
        if !name.is_ascii()
            && !matches!(src_enc, Encoding::Utf8(_))
            && let Some(bytes) = uncarry_source_ident(name)
        {
            // A US-ASCII source holds no non-ASCII identifier; if one
            // got through, it is BINARY, as its string literals are.
            let enc = match src_enc {
                Encoding::UsAscii => Encoding::Ascii8,
                e => e,
            };
            return Self::get_id_from_bytes(bytes, enc);
        }
        Self::get_id(name)
    }

    ///
    /// Get name as String from *self* (lossy for binary names).
    ///
    pub fn get_name(&self) -> String {
        self.with_symbol_bytes(|bytes, _| String::from_utf8_lossy(bytes).into_owned())
    }

    /// Whether this names a *hidden* instance variable: one of the
    /// `/`-prefixed slots the runtime keeps on an object for itself (a
    /// Struct class's `/members`, a Mutex's `/__owner`). No Ruby source
    /// can spell such a name; reflection skips it, and a store into it
    /// is allowed on a frozen object.
    pub fn is_hidden_ivar(&self) -> bool {
        self.name_starts_with(b"/")
    }

    /// Whether the name begins with `prefix`, without copying it out of
    /// the table.
    pub fn name_starts_with(&self, prefix: &[u8]) -> bool {
        self.with_symbol_bytes(|bytes, _| bytes.starts_with(prefix))
    }

    pub fn get_ident_name_clone(&self) -> IdentName {
        self.with_ident_name(|name, enc| match enc {
            Some(_) => IdentName::Bytes(name.as_bytes().to_vec()),
            None => IdentName::Utf8(name.as_str().to_owned()),
        })
    }

    /// A pinned, immutable process String. Only read the bytes, encoding
    /// and precomputed coderange. It is not a cell in any VM's GC arena.
    pub(crate) fn canonical_name(self) -> fstring::Pinned {
        ID.read().unwrap().pinned(self).0
    }

    pub(crate) fn with_utf8_name<R>(self, f: impl FnOnce(&str) -> R) -> Option<R> {
        self.with_ident_name(|name, enc| enc.is_none().then(|| f(name.as_str())))
    }

    pub(crate) fn with_ident_name<R>(
        self,
        f: impl FnOnce(BorrowedName<'_>, Option<Encoding>) -> R,
    ) -> R {
        let (v, raw) = {
            let table = ID.read().unwrap();
            if self.high()
                && let Some(d) = table.dynamic.get(&self)
            {
                let s = d.name.as_rstring_inner();
                return f(BorrowedName(s.as_bytes()), d.raw.then(|| s.encoding()));
            }
            table.pinned(self)
        };
        f(BorrowedName(v.bytes()), raw.then(|| v.encoding()))
    }

    pub(crate) fn with_symbol_bytes<R>(self, f: impl FnOnce(&[u8], Encoding) -> R) -> R {
        let table = ID.read().unwrap();
        if self.high()
            && let Some(d) = table.dynamic.get(&self)
        {
            let s = d.name.as_rstring_inner();
            return f(s.as_bytes(), s.encoding());
        }
        let name = table.pinned(self).0;
        drop(table);
        f(name.bytes(), name.encoding())
    }

    pub(crate) fn symbol_encoding(self) -> Option<Encoding> {
        self.with_ident_name(|_, enc| enc)
    }

    ///
    /// Compare *self* to *other* by raw bytes.
    ///
    pub fn compare(&self, other: &Self) -> std::cmp::Ordering {
        if self == other {
            return std::cmp::Ordering::Equal;
        }
        let id = ID.read().unwrap();
        id.bytes(*self).cmp(id.bytes(*other))
    }

    ///
    /// Get instance variable name from *id*.
    ///
    /// ex) "var" -> "@var"
    ///
    pub(crate) fn add_ivar_prefix(id: IdentId) -> IdentId {
        ID.write().unwrap().add_ivar_prefix(id)
    }

    ///
    /// Get assign method name from *id*.
    ///
    /// ex) "var" -> "var="
    ///
    pub(crate) fn add_assign_postfix(id: IdentId) -> IdentId {
        ID.write().unwrap().add_assign_postfix(id)
    }

    /// The ID of this number, if a name has been given it.
    pub(crate) fn try_from_raw(raw: u32) -> Option<IdentId> {
        let table = ID.read().unwrap();
        if raw >= DYNAMIC_BASE {
            let id = IdentId::from(raw);
            let valid = table.visible(id);
            drop(table);
            return valid.then(|| id.permanent());
        }
        let name = table.table.get((raw as usize).checked_sub(1)?)?;
        (!name.bytes().is_empty()).then(|| IdentId::from(raw))
    }

    ///
    /// Get all interned symbol IDs.
    ///
    pub(crate) fn all_symbols() -> Vec<IdentId> {
        let id = ID.read().unwrap();
        // The ASCII range holds only the operators; the other slots
        // there are unnamed (see `IdentifierTable::new`).
        (1..=id.table.len() as u32)
            .map(IdentId::from)
            .filter(|i| !id.table[i.to_usize() - 1].bytes().is_empty())
            .chain(id.promoted.keys().copied())
            .chain(
                id.dynamic
                    .iter()
                    .filter(|(_, d)| d.owners.contains(&vm_id()))
                    .map(|(&i, _)| i),
            )
            .collect()
    }
}

pub(crate) struct BorrowedName<'a>(&'a [u8]);

impl<'a> BorrowedName<'a> {
    pub(crate) fn as_bytes(&self) -> &'a [u8] {
        self.0
    }

    pub(crate) fn as_str(&self) -> &'a str {
        std::str::from_utf8(self.0).expect("text identifier")
    }
}

fn pin_text(name: &str) -> fstring::Pinned {
    let enc = if name.is_ascii() {
        Encoding::UsAscii
    } else {
        Encoding::UTF8
    };
    fstring::pin(name.as_bytes(), enc)
}

#[derive(Default)]
pub struct IdentifierTable {
    /// Reverse lookup for UTF-8 names.
    rev_table: HashMap<&'static str, IdentId>,
    /// Reverse lookup for binary names, keyed by `(bytes, encoding)`
    /// so the same bytes under different (ASCII-incompatible /
    /// non-UTF-8) encodings are distinct symbols.
    rev_table_bytes: HashMap<Encoding, HashMap<&'static [u8], IdentId>>,
    /// Pinned process fstrings, indexed by IdentId - 1.
    table: Vec<fstring::Pinned>,
    /// Whether the parser supplied raw bytes. Encoding alone cannot
    /// distinguish those from text interned with the same encoding.
    raw: Vec<bool>,
    next_dynamic: u32,
    dynamic: HashMap<IdentId, Dynamic>,
    promoted: HashMap<IdentId, (fstring::Pinned, bool)>,
}

impl IdentifierTable {
    /// Slots the predefined ids occupy; new names are numbered after
    /// them. The ASCII range below `IdentId::PREDEFINED_FIRST` holds only
    /// the operators, the other slots there stay unnamed.
    const PREDEFINED_LEN: usize = 235;

    pub(crate) fn new() -> Self {
        let mut table = IdentifierTable {
            rev_table: HashMap::default(),
            rev_table_bytes: HashMap::default(),
            table: vec![pin_text(""); Self::PREDEFINED_LEN],
            raw: vec![false; Self::PREDEFINED_LEN],
            next_dynamic: DYNAMIC_BASE,
            dynamic: Default::default(),
            promoted: Default::default(),
        };
        table.set_id("initialize", IdentId::INITIALIZE);
        table.set_id("Object", IdentId::OBJECT);
        table.set_id("new", IdentId::NEW);
        table.set_id("name", IdentId::NAME);
        table.set_id("+", IdentId::_ADD);
        table.set_id("-", IdentId::_SUB);
        table.set_id("*", IdentId::_MUL);
        table.set_id("/", IdentId::_DIV);
        table.set_id("%", IdentId::_REM);
        table.set_id("**", IdentId::_POW);
        table.set_id("<<", IdentId::_SHL);
        table.set_id(">>", IdentId::_SHR);
        table.set_id("|", IdentId::_BOR);
        table.set_id("&", IdentId::_BAND);
        table.set_id("^", IdentId::_BXOR);
        table.set_id("~", IdentId::_BNOT);
        table.set_id("-@", IdentId::_UMINUS);
        table.set_id("+@", IdentId::_UPLUS);
        table.set_id("==", IdentId::_EQ);
        table.set_id("!=", IdentId::_NEQ);
        table.set_id(">", IdentId::_GT);
        table.set_id(">=", IdentId::_GE);
        table.set_id("<", IdentId::_LT);
        table.set_id("<=", IdentId::_LE);
        table.set_id("<=>", IdentId::_CMP);
        table.set_id("===", IdentId::_TEQ);
        table.set_id("=~", IdentId::_MATCH);
        table.set_id("[]", IdentId::_INDEX);
        table.set_id("[]=", IdentId::_INDEX_ASSIGN);
        table.set_id("...", IdentId::_DOT3);

        table.set_id("to_s", IdentId::TO_S);
        table.set_id("to_proc", IdentId::TO_PROC);
        table.set_id("method_missing", IdentId::METHOD_MISSING);
        table.set_id("each", IdentId::EACH);
        table.set_id("map", IdentId::MAP);
        table.set_id("/alias_method", IdentId::_ALIAS_METHOD);
        table.set_id("/enum", IdentId::_ENUM_FUNC);
        table.set_id("/name", IdentId::_NAME);
        table.set_id("/main", IdentId::_MAIN);
        table.set_id("float_second", IdentId::FLOAT_SECOND);
        table.set_id("second", IdentId::SECOND);
        table.set_id("float_millisecond", IdentId::FLOAT_MILLISECOND);
        table.set_id("millisecond", IdentId::MILLISECOND);
        table.set_id("float_microsecond", IdentId::FLOAT_MICROSECOND);
        table.set_id("microsecond", IdentId::MICROSECOND);
        table.set_id("nanosecond", IdentId::NANOSECOND);

        table.set_id("Encoding", IdentId::ENCODING);
        table.set_id("UTF_8", IdentId::UTF_8);
        table.set_id("ASCII_8BIT", IdentId::ASCII_8BIT);
        table.set_id("/encoding", IdentId::_ENCODING);
        table.set_id("to_ary", IdentId::TO_ARY);
        table.set_id("to_a", IdentId::TO_A);
        table.set_id("allocate", IdentId::ALLOCATE);
        table.set_id("method_added", IdentId::METHOD_ADDED);
        table.set_id("hash", IdentId::HASH);
        table.set_id("eql?", IdentId::EQL_);
        table.set_id("to_str", IdentId::TO_STR);
        table.set_id("to_path", IdentId::TO_PATH);
        table.set_id("singleton_method_added", IdentId::SINGLETON_METHOD_ADDED);
        table.set_id("method_removed", IdentId::METHOD_REMOVED);
        table.set_id("method_undefined", IdentId::METHOD_UNDEFINED);
        table.set_id("const_added", IdentId::CONST_ADDED);
        table.set_id("inherited", IdentId::INHERITED);
        table.set_id("append_features", IdentId::APPEND_FEATURES);
        table.set_id("extend_object", IdentId::EXTEND_OBJECT);
        table.set_id("extended", IdentId::EXTENDED);
        table.set_id("included", IdentId::INCLUDED);
        table.set_id("prepended", IdentId::PREPENDED);
        table.set_id("!~", IdentId::_UNMATCH);
        table.set_id("!", IdentId::_NOT);
        table.set_id("`", IdentId::_BACKTICK);
        table.set_id("inspect", IdentId::INSPECT);
        table.set_id(
            "singleton_method_removed",
            IdentId::SINGLETON_METHOD_REMOVED,
        );
        table.set_id(
            "singleton_method_undefined",
            IdentId::SINGLETON_METHOD_UNDEFINED,
        );
        table.set_id("to_int", IdentId::TO_INT);
        table.set_id("to_f", IdentId::TO_F);
        table.set_id("initialize_copy", IdentId::INITIALIZE_COPY);
        table.set_id("initialize_clone", IdentId::INITIALIZE_CLONE);
        table.set_id("initialize_dup", IdentId::INITIALIZE_DUP);
        table.set_id("respond_to_missing?", IdentId::RESPOND_TO_MISSING_);
        table.set_id("respond_to?", IdentId::RESPOND_TO_);
        for (name, id) in IdentId::SPECIAL_GVARS {
            table.set_id(name, id);
        }
        table.set_id("/encoding_override", IdentId::_ENCODING_OVERRIDE);
        table.set_id("freeze", IdentId::FREEZE);
        table.set_id("/members", IdentId::_MEMBERS);
        table.set_id("/keyword_init", IdentId::_KEYWORD_INIT);
        table.set_id(
            crate::globals::ERRINFO_INTERNAL_GVAR,
            IdentId::GVAR_ERRINFO_INTERNAL,
        );
        table.set_id("default", IdentId::DEFAULT);
        table.set_id("/packed_pointers", IdentId::_PACKED_POINTERS);
        table.set_id("/ecopts", IdentId::_IO_ECOPTS);
        table.set_id("coerce", IdentId::COERCE);
        table.set_id("/receiver", IdentId::_RECEIVER);
        // The interpreter's own entries of the gvar table: named without
        // the `$`, so that no program reads, writes or lists them.
        table.set_id("/default_external", IdentId::GVAR_DEFAULT_EXTERNAL);
        table.set_id("/default_internal", IdentId::GVAR_DEFAULT_INTERNAL);
        table.set_id("const_missing", IdentId::CONST_MISSING);
        table.set_id("/ivar_order", IdentId::IVAR_ORDER);
        table.set_id("send", IdentId::SEND);
        table.set_id("__send__", IdentId::__SEND__);
        table.set_id("public_send", IdentId::PUBLIC_SEND);
        table.set_id("call", IdentId::CALL);
        table.set_id("object_id", IdentId::OBJECT_ID);
        table.set_id("__id__", IdentId::__ID__);
        table
    }

    fn visible(&self, id: IdentId) -> bool {
        self.promoted.contains_key(&id)
            || self
                .dynamic
                .get(&id)
                .is_some_and(|d| d.owners.contains(&vm_id()))
    }

    fn pinned(&self, id: IdentId) -> (fstring::Pinned, bool) {
        if id.high() {
            self.promoted[&id]
        } else {
            let index = id.to_usize() - 1;
            (self.table[index], self.raw[index])
        }
    }

    fn bytes(&self, id: IdentId) -> &[u8] {
        if id.high()
            && let Some(d) = self.dynamic.get(&id)
        {
            d.name.as_rstring_inner().as_bytes()
        } else {
            self.pinned(id).0.bytes()
        }
    }

    fn promote_existing(&mut self, bytes: &[u8], enc: Encoding, raw: bool) -> Option<IdentId> {
        if self.dynamic.is_empty() {
            return None;
        }
        let id = fstring::dynamic_id(bytes, enc)?;
        if self.dynamic.get(&id)?.raw != raw {
            return None;
        }
        self.promote(id);
        Some(id)
    }

    fn promote(&mut self, id: IdentId) {
        let Some(d) = self.dynamic.remove(&id) else {
            return;
        };
        let inner = d.name.as_rstring_inner();
        let pinned = fstring::pin(inner.as_bytes(), inner.encoding());
        fstring::detach_symbol(id, d.name);
        if d.raw {
            self.rev_table_bytes
                .entry(pinned.encoding())
                .or_default()
                .insert(pinned.bytes(), id);
        } else {
            self.rev_table
                .insert(std::str::from_utf8(pinned.bytes()).unwrap(), id);
        }
        self.promoted.insert(id, (pinned, d.raw));
    }

    fn set_id(&mut self, name: &str, id: IdentId) {
        let pinned = pin_text(name);
        self.rev_table
            .insert(std::str::from_utf8(pinned.bytes()).unwrap(), id);
        self.table[id.to_usize() - 1] = pinned;
    }

    fn get_id(&mut self, name: &str) -> IdentId {
        if let Some(id) = self.rev_table.get(name) {
            return *id;
        }
        let enc = if name.is_ascii() {
            Encoding::UsAscii
        } else {
            Encoding::UTF8
        };
        if let Some(id) = self.promote_existing(name.as_bytes(), enc, false) {
            return id;
        }
        assert!(self.table.len() + 1 < DYNAMIC_BASE as usize);
        let id = IdentId::from(self.table.len() as u32 + 1);
        let pinned = pin_text(name);
        self.rev_table
            .insert(std::str::from_utf8(pinned.bytes()).unwrap(), id);
        self.table.push(pinned);
        self.raw.push(false);
        id
    }

    fn get_id_from_string(&mut self, name: String) -> IdentId {
        self.get_id(&name)
    }

    fn get_id_from_bytes(&mut self, bytes: Vec<u8>, enc: Encoding) -> IdentId {
        let reverse = self.rev_table_bytes.entry(enc).or_default();
        if let Some(id) = reverse.get(bytes.as_slice()) {
            return *id;
        }
        if let Some(id) = self.promote_existing(&bytes, enc, true) {
            return id;
        }
        assert!(self.table.len() + 1 < DYNAMIC_BASE as usize);
        let reverse = self.rev_table_bytes.entry(enc).or_default();
        let id = IdentId::from(self.table.len() as u32 + 1);
        let pinned = fstring::pin(&bytes, enc);
        reverse.insert(pinned.bytes(), id);
        self.table.push(pinned);
        self.raw.push(true);
        id
    }

    ///
    /// Get instance variable name from *id*.
    ///
    /// ex) "var" -> "@var"
    ///
    fn add_ivar_prefix(&mut self, id: IdentId) -> IdentId {
        self.affix(id, "@", "")
    }

    ///
    /// `prefix` + the name of *id* + `suffix`, interned in *id*'s own
    /// encoding: a name of raw bytes (`a\x87]` in Windows-31J) keeps its
    /// bytes and its encoding (`:"@a\x87]"`, `:"a\x87]="`).
    ///
    fn affix(&mut self, id: IdentId, prefix: &str, suffix: &str) -> IdentId {
        let (name, raw) = self.pinned(id);
        let mut bytes = Vec::with_capacity(prefix.len() + name.bytes().len() + suffix.len());
        bytes.extend_from_slice(prefix.as_bytes());
        bytes.extend_from_slice(name.bytes());
        bytes.extend_from_slice(suffix.as_bytes());
        if raw {
            self.get_id_from_bytes(bytes, name.encoding())
        } else {
            self.get_id_from_string(String::from_utf8(bytes).expect("text identifier"))
        }
    }

    ///
    /// Get assign method name from *id*.
    ///
    /// ex) "var" -> "var="
    ///
    fn add_assign_postfix(&mut self, id: IdentId) -> IdentId {
        self.affix(id, "", "=")
    }
}

#[cfg(test)]
mod local_symbol_tests {
    use super::*;

    #[test]
    fn sparse_pages_and_hash_collisions() {
        let mut table = LocalSymbols::default();
        let enc = Encoding::UsAscii;
        let first = IdentId::from(DYNAMIC_BASE + (PAGE * CHUNK - 1) as u32);
        let last = IdentId::from((1u32 << 30) - 1);
        let a = fstring::fstr(b"local_a", enc);
        let b = fstring::fstr(b"local_b", enc);
        // Force both entries into one probe group.
        table.insert(first, a, 42);
        table.insert(last, b, 42);
        assert_eq!(table.lookup(b"local_b", enc, 42), Some(last));
        assert_eq!(table.lookup(b"local_a", enc, 42), Some(first));
        assert_eq!(table.lookup(b"local_c", enc, 42), None);
        assert_eq!(table.lookup(b"local_a", Encoding::UTF8, 42), None);
        assert!(table.name(first.get() + 1).is_none());
        table.clear_marks();
        assert!(!table.alive(first.get()));
        assert_eq!(table.mark(first.get()).unwrap().id(), a.id());
        assert!(table.mark(first.get()).is_none());
        assert!(table.alive(first.get()));
        assert!(!table.alive(last.get()));
    }
}
