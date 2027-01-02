use std::collections::HashSet;

use super::*;

use num::BigInt;
use naraku_regex::Captures;
use rubymap::RubyEql;
use std::mem::ManuallyDrop;


pub use argf::*;
pub(crate) use bignum::BignumInner;
pub use arithmetic_sequence::{
    AS_BEGIN_OFFSET, AS_END_OFFSET, AS_EXCLUDE_END_OFFSET, AS_STEP_OFFSET, ArithmeticSequenceInner,
};
pub use array::*;
pub use binding::*;
pub use complex::ComplexInner;
pub use converter::Converter;
pub(crate) use converter::{
    ConvStep, ConverterError, ConverterFlag, ConverterInner, ConverterOutcome, DecoratorState,
};
pub use enumerator::*;
pub use exception::ExceptionInner;
pub use fiber::*;
pub use hash::*;
pub(crate) use io::NonblockGuard;
pub use io::{ExtEnc, IoInner, IoKind, NonblockRead, NonblockWrite, fd_is_owned};
pub use io_buffer::*;
pub use ivar_table::*;
pub use match_data::MatchDataInner;
pub use method::*;
pub use module::{
    MODULE_OFFSET_CLASS_ID, MODULE_OFFSET_SUPERCLASS, Module, ModuleInner, ModuleType,
};
pub use proc::*;
pub use range::{RANGE_END_OFFSET, RANGE_EXCLUDE_END_OFFSET, RANGE_START_OFFSET, RangeInner};
pub use rational::{IntegerRepr, RationalFloorResult, RationalInner};
pub(crate) use rational::gcd_u128;
pub use regexp::{Regexp, RegexpInner};
pub(crate) use regexp::{
    Spans, Subject, WalkBackref, hash_replacement_value, save_spans, spans_of,
};
pub(crate) use string::pack::*;
pub(crate) use string::transcode;
pub(crate) use string::transcode_bytes_with_opts;
pub(crate) use string::unicode_prints;
pub(crate) use string::{
    CESU_8, CESU8_MAX_LEN, CodepointErr, IllFormed, Iso2022JpStop, MbcPiece, PreciseLen,
    SJIS_DOCOMO, SJIS_KDDI, SJIS_SOFTBANK, UTF8_DOCOMO, UTF8_KDDI, UTF8_MAC, UTF8_SOFTBANK,
    WINDOWS_31J, big5_transcoder_len, cesu8_precise_len, cesu8_to_utf8, char_count, char_width_at,
    cp5022x_to_eucjp_from, cp51932_transcoder_len, enc_codepoint, enc_mbcput, euc_jp_const_name,
    euc_jp_variant_index, eucjp_char_width, eucjp_precise_len, eucjp_to_cp5022x_from,
    eucjp_to_stateless_iso2022jp, iso2022jp_to_stateless_from, mac_clusters, mac_to_utf8,
    inspects_natively, may_be_native_mbc, mbc_walker, named_byte_const_name, named_byte_index, precise_mbclen, scrub_mbc,
    sjis_const_name, sjis_precise_len, stateless_iso2022jp_to_eucjp,
    stateless_iso2022jp_transcode_len, stateless_to_iso2022jp_from, unicode_unit_at,
    unicode_unit_codepoint, unicode_unit_encode, unicode_unit_precise_len, utf8_const_name,
    utf8_to_cesu8, utf8_to_mac, walk_mbc, walk_mbc_with,
};
pub(crate) use string::{apply_newline_bytes, insert_text_encoding};
pub(crate) use string::{define_dynamic_dummy_encoding, is_dynamic_dummy_name};
pub(crate) use string::{is_utf8_char_head, utf8_char_count, utf8_nth_char_offset};
pub use string::{
    CodeRange, EncBuf, Encoding, RString, RStringInner, STRING_CR_OFFSET, STRING_TY_MAX_INLINE_SHL,
    STRING_TY_OFFSET, STRING_TY_PAYLOAD_OFFSET, STRING_TY_PAYLOAD_TAG, map_bytes_to_utf8,
};
pub(crate) use string::{
    STRING_SHARED_ROOT_OFFSET, STRING_SHARED_TAG, StrSnapshot, StringBuf, buf_append, check_string_not_modified,
    copy_shares_buffer, share_string_buffer, share_whole, string_copy_inner, string_snapshot,
    string_substring, string_tail_word, take_str_snapshot,
};
pub use struct_inner::{STRUCT_INLINE_SLOTS, StructInner};
pub use thread::*;
pub(crate) use weakmap::clear_dead as weakmap_clear_dead;
pub(crate) use weakmap::register as weakmap_register;
pub use weakmap::*;

mod argf;
mod arithmetic_sequence;
mod array;
mod bignum;
mod binding;
mod complex;
mod converter;
mod enumerator;
mod exception;
mod fiber;
pub(crate) mod fstring;
mod hash;
pub(crate) mod io;
mod io_buffer;
mod ivar_table;
mod match_data;
mod method;
mod module;
mod proc;
mod range;
mod rational;
pub(crate) mod regexp;
mod string;
mod struct_inner;
mod thread;
mod weakmap;

pub const OBJECT_INLINE_IVAR: usize = 6;
/// Common bit 2 makes JIT stores take the checked path for chilled and
/// temporarily locked Strings. Keep it next to FROZEN (bit 1).
const MUTATION_CHECK: u16 = 1 << 2;
/// LIVE, FROZEN, MUTATION_CHECK and WB_UNPROTECTED survive a newborn copy.
pub const NEWBORN_FLAG_MASK: u16 = 0b0001_0011 | MUTATION_CHECK;
/// Header flag bit 15: the object has an entry in the finalizer table
/// (`globals::FinalizerTable`; CRuby's `FL_FINALIZE`), so `dup` / `clone`
/// know without a lookup whether there are finalizers to hand to the
/// copy. Taken, like bit 14, from the top of the age byte, whose counter
/// stops at `RGENGC_OLD_AGE`. Not in `NEWBORN_FLAG_MASK`: a copy starts without
/// it and gets it when it inherits a finalizer.
const FINALIZER_BIT: u16 = 0x8000;
/// Header flag bit 14: the object has been given an `object_id`, and the
/// entry of its address in `Globals`' table of them is its own
/// (`globals::ObjectIdTable`). An entry whose cell lacks the bit is a dead
/// object's, so the bit must start clear in every new object: it is not
/// in `NEWBORN_FLAG_MASK`, and a copy gets an id of its own.
const OBJECT_ID_BIT: u16 = 0x4000;
/// `ty_flags` bit of a String (`ObjTy::STRING`): CRuby's `STR_TMPLOCK`,
/// set by `rb_str_locktmp` while native code holds a pointer into the
/// buffer (`IO::Buffer.for(string) { }`). A mutator refuses such a
/// String; it is not frozen. A copy is not locked.
///
/// A locked String also carries the header's chilled bit, whatever it
/// was before: every fast path that stores into a String (the JIT's
/// inline `<<` and `setbyte`) already leaves a chilled one to the
/// builtin, which is where the lock is looked at
/// (`Value::ensure_string_mutable`), so the lock costs those paths
/// nothing. `RValue::is_chilled` answers for the String itself, which
/// is never chilled while locked: who locks it has made sure it can be
/// modified (`rb_str_modify`), and that ends a chilled String's chill.
const STR_TMPLOCK: u8 = 0b01;
/// `ty_flags` bit of a String or an Array: the hidden root of a shared
/// buffer (`ensure_shared_root`), which no program made. A copy is an
/// object like any other.
const SHARED_ROOT: u8 = 0b10;
/// String-only ty_flags. Other types (notably Hash) reuse these bits.
pub(crate) const FSTR_BIT: u8 = 1 << 2;
const CHILLED_LITERAL_BIT: u8 = 1 << 3;
const TY_FLAGS_SHIFT: usize = 8 * std::mem::offset_of!(Metadata, ty_flags);
const HEADER_FSTR_BIT: u32 = (FSTR_BIT as u32) << TY_FLAGS_SHIFT;
/// NewbornOf only instantiates String and Array literal templates.
/// Preserve literal provenance but never copy fstring membership.
pub(crate) const NEWBORN_LITERAL_MASK: u64 =
    (!0xffffu64 | NEWBORN_FLAG_MASK as u64) & !(HEADER_FSTR_BIT as u64);
/// The age counter's share of the flag word: bits 8..13.
const AGE_MAX: u8 = 0x3f;
/// Used only after a String guard. FROZEN and age are in the first
/// halfword, FSTR_BIT in the fourth byte.
pub(crate) const PROCESS_FSTRING_MASK: u32 = ((AGE_MAX as u32) << 8) | HEADER_FSTR_BIT | 0b10;
/// The bits of the age's byte that are not the age.
const AGE_BYTE_FLAGS: u16 = FINALIZER_BIT | OBJECT_ID_BIT;
const _: () = {
    assert!(NEWBORN_FLAG_MASK & AGE_BYTE_FLAGS == 0);
    assert!(((AGE_MAX as u16) << 8) & AGE_BYTE_FLAGS == 0);
    assert!(alloc::RGENGC_OLD_AGE < AGE_MAX);
};
pub const RVALUE_OFFSET_FLAG: usize = std::mem::offset_of!(RValue, header.meta.flag);
pub const RVALUE_OFFSET_TY: usize = std::mem::offset_of!(RValue, header.meta.ty);
// `ty_flags_ptr` addresses the per-type metadata byte as `ty` + 1.
const _: () = assert!(std::mem::offset_of!(RValue, header.meta.ty_flags) == RVALUE_OFFSET_TY + 1);

/// `ty_flags` bits of a Method (`ObjTy::METHOD`); see
/// `RValue::new_method_named`.
pub(crate) const METHOD_BOUND: u8 = 1;
pub(crate) const METHOD_SUPER: u8 = 2;

/// `ty_flags` bits of an exception (`ObjTy::EXCEPTION`).
const EXC_UNINITIALIZED: u8 = 1;
const EXC_RECEIVER_FIRST: u8 = 2;
pub const RVALUE_OFFSET_CLASS: usize = std::mem::offset_of!(RValue, header.meta.class);
pub const RVALUE_OFFSET_VAR: usize = std::mem::offset_of!(RValue, var_table);

/// The fewest slots a new ivar var-table gets. An object that spills one
/// ivar past its inline slots usually spills a few more, one store at a
/// time; with room for them already in the table, those stores take the
/// JIT's in-place fast path instead of a runtime call each.
const VAR_TABLE_MIN_CAPA: usize = 4;
pub const RVALUE_OFFSET_KIND: usize = std::mem::offset_of!(RValue, kind);
pub const RVALUE_OFFSET_ARY_CAPA: usize = RVALUE_OFFSET_KIND + smallvec::OFFSET_CAPA;
pub const RVALUE_OFFSET_INLINE: usize = RVALUE_OFFSET_KIND + smallvec::OFFSET_INLINE;
pub const RVALUE_OFFSET_HEAP_PTR: usize = RVALUE_OFFSET_KIND + smallvec::OFFSET_HEAP_PTR;
pub const RVALUE_OFFSET_HEAP_LEN: usize = RVALUE_OFFSET_KIND + smallvec::OFFSET_HEAP_LEN;

/// The JIT addresses an `ObjTy::OBJECT`'s inline ivar slots as
/// `RVALUE_OFFSET_KIND + 8 * i` (see the ivar load/store emitters and the
/// inline `Class#allocate`, which nil-fills all of them). Note this is
/// `RVALUE_OFFSET_KIND`, *not* `RVALUE_OFFSET_INLINE` — the latter is the
/// smallvec payload used by Array/Struct slots. Sound only while all
/// `OBJECT_INLINE_IVAR` slots stay inside the cell: a layout change that
/// grew `kind`'s prefix would silently write past the object, so pin it
/// here rather than in one backend.
const _: () = assert!(RVALUE_OFFSET_KIND + OBJECT_INLINE_IVAR * 8 <= std::mem::size_of::<RValue>());

#[derive(Clone, Copy, PartialEq, Eq)]
pub struct ObjTy(std::num::NonZeroU8);

impl std::fmt::Debug for ObjTy {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let ty = self.0.get();
        write!(
            f,
            "{}",
            match ty {
                1 => "CLASS",
                2 => "MODULE",
                3 => "OBJECT",
                4 => "BIGNUM",
                5 => "FLOAT",
                6 => "STRING",
                7 => "TIME",
                8 => "ARRAY",
                9 => "RANGE",
                10 => "EXCEPTION",
                11 => "PROC",
                12 => "HASH",
                13 => "REGEXP",
                14 => "IO",
                15 => "METHOD",
                16 => "FIBER",
                17 => "ENUMERATOR",
                19 => "COMPLEX",
                20 => "BINDING",
                21 => "UMETHOD",
                22 => "MATCHDATA",
                23 => "RATIONAL",
                24 => "STRUCT",
                25 => "ARITHMETIC_SEQUENCE",
                26 => "IO_BUFFER",
                27 => "THREAD",
                28 => "ARGF",
                31 => "WEAKMAP",
                32 => "CONVERTER",
                29 => "FRAME",
                30 => "NATIVE",
                _ => return write!(f, "INVALID({ty})"),
            }
        )
    }
}

impl ObjTy {
    pub fn get(&self) -> u8 {
        self.0.get()
    }
}

impl ObjTy {
    pub const CLASS: Self = Self(std::num::NonZeroU8::new(1).unwrap());
    pub const MODULE: Self = Self(std::num::NonZeroU8::new(2).unwrap());
    pub const OBJECT: Self = Self(std::num::NonZeroU8::new(3).unwrap());
    pub const BIGNUM: Self = Self(std::num::NonZeroU8::new(4).unwrap());
    pub const FLOAT: Self = Self(std::num::NonZeroU8::new(5).unwrap());
    pub const STRING: Self = Self(std::num::NonZeroU8::new(6).unwrap());
    pub const TIME: Self = Self(std::num::NonZeroU8::new(7).unwrap());
    pub const ARRAY: Self = Self(std::num::NonZeroU8::new(8).unwrap());
    pub const RANGE: Self = Self(std::num::NonZeroU8::new(9).unwrap());
    pub const EXCEPTION: Self = Self(std::num::NonZeroU8::new(10).unwrap());
    pub const PROC: Self = Self(std::num::NonZeroU8::new(11).unwrap());
    pub const HASH: Self = Self(std::num::NonZeroU8::new(12).unwrap());
    pub const REGEXP: Self = Self(std::num::NonZeroU8::new(13).unwrap());
    pub const IO: Self = Self(std::num::NonZeroU8::new(14).unwrap());
    pub const METHOD: Self = Self(std::num::NonZeroU8::new(15).unwrap());
    pub const FIBER: Self = Self(std::num::NonZeroU8::new(16).unwrap());
    pub const ENUMERATOR: Self = Self(std::num::NonZeroU8::new(17).unwrap());
    pub const COMPLEX: Self = Self(std::num::NonZeroU8::new(19).unwrap());
    pub const BINDING: Self = Self(std::num::NonZeroU8::new(20).unwrap());
    pub const UMETHOD: Self = Self(std::num::NonZeroU8::new(21).unwrap());
    pub const MATCHDATA: Self = Self(std::num::NonZeroU8::new(22).unwrap());
    pub const RATIONAL: Self = Self(std::num::NonZeroU8::new(23).unwrap());
    pub const STRUCT: Self = Self(std::num::NonZeroU8::new(24).unwrap());
    pub const ARITHMETIC_SEQUENCE: Self = Self(std::num::NonZeroU8::new(25).unwrap());
    pub const IO_BUFFER: Self = Self(std::num::NonZeroU8::new(26).unwrap());
    pub const THREAD: Self = Self(std::num::NonZeroU8::new(27).unwrap());
    pub const ARGF: Self = Self(std::num::NonZeroU8::new(28).unwrap());
    /// GC wrapper for a promoted heap frame's raw `Box<[u64]>` buffer.
    /// Internal only — never exposed to Ruby. Deliberately NOT in
    /// `is_promotable`: frames are mutated without a write barrier
    /// (dynvar stores), so like Proc/Binding/Fiber they stay young and
    /// are re-walked on every minor GC.
    pub const FRAME: Self = Self(std::num::NonZeroU8::new(29).unwrap());
    /// `ObjectSpace::WeakMap` — see `rvalue/weakmap.rs`.
    pub const WEAKMAP: Self = Self(std::num::NonZeroU8::new(31).unwrap());
    /// An object whose payload is native data behind the `NativeData`
    /// trait (a libxml2 document, node, ...): the Ruby class is whatever
    /// the constructor gave it, the payload marks the Values it holds and
    /// is dropped with the object. Not promotable: the payload's Values
    /// are stored without a write barrier.
    pub const NATIVE: Self = Self(std::num::NonZeroU8::new(30).unwrap());
    /// `Encoding::Converter` — see `rvalue/converter.rs`.
    pub const CONVERTER: Self = Self(std::num::NonZeroU8::new(32).unwrap());
}

#[repr(C)]
pub union ObjKind {
    invalid: (),
    class: ManuallyDrop<ModuleInner>,
    object: [Option<Value>; OBJECT_INLINE_IVAR],
    bignum: ManuallyDrop<BignumInner>,
    float: f64,
    complex: ManuallyDrop<ComplexInner>,
    string: ManuallyDrop<RStringInner>,
    time: ManuallyDrop<TimeInner>,
    array: ManuallyDrop<ArrayInner>,
    range: ManuallyDrop<RangeInner>,
    exception: ManuallyDrop<Box<ExceptionInner>>,
    proc: ManuallyDrop<ProcInner>,
    /// The Hash payload. Its representation (inline pairs vs boxed map)
    /// is discriminated by the header's `ty_flags` byte, not by the
    /// payload itself — see `hash.rs`.
    hash: ManuallyDrop<HashBody>,
    regexp: ManuallyDrop<RegexpInner>,
    io: ManuallyDrop<IoInner>,
    method: ManuallyDrop<MethodInner>,
    umethod: ManuallyDrop<UMethodInner>,
    fiber: ManuallyDrop<FiberInner>,
    /// Boxed: ThreadInner (scheduler bookkeeping, saved error, joiner
    /// list) is far larger than the RValue cell.
    thread: ManuallyDrop<Box<ThreadInner>>,
    enumerator: ManuallyDrop<Box<EnumeratorInner>>,
    binding: ManuallyDrop<BindingInner>,
    matchdata: ManuallyDrop<MatchDataInner>,
    /// Inline, not boxed: two `IntegerRepr`s (32 bytes), so a Rational whose
    /// parts fit in an `i64` costs the cell and nothing else.
    rational: ManuallyDrop<RationalInner>,
    /// Slot-array storage for `Struct` subclass instances. Stored
    /// directly (not boxed) so up to `STRUCT_INLINE_SLOTS` members
    /// live inline in this union -- the JIT reuses the existing
    /// `RVALUE_OFFSET_INLINE` / `RVALUE_OFFSET_HEAP_PTR` constants to
    /// load slots without an extra Box deref. Same layout as
    /// `ArrayInner`'s `SmallVec<[Value; 5]>`.
    struct_inner: ManuallyDrop<StructInner>,
    arithmetic_sequence: ManuallyDrop<ArithmeticSequenceInner>,
    io_buffer: ManuallyDrop<Box<IoBufferInner>>,
    /// Boxed: keeps the walk state (queue, stream, encodings, in-place
    /// bookkeeping) off the fixed-size RValue cell.
    argf: ManuallyDrop<Box<ArgfInner>>,
    /// Boxed: the pair list is owned, and the cell stays pointer-sized.
    weakmap: ManuallyDrop<Box<WeakMapInner>>,
    converter: ManuallyDrop<Box<ConverterInner>>,
    /// Raw parts of a promoted heap frame's buffer (see `FrameInner`).
    frame: FrameInner,
    /// Native payload (`ObjTy::NATIVE`), a fat pointer to the boxed data.
    native: ManuallyDrop<Box<dyn NativeData>>,
}

/// The payload of an `ObjTy::NATIVE` object: data owned by native code
/// (a libxml2 tree, ...) that may hold Ruby values. `mark` reports those
/// to the GC; dropping the box releases the native resources.
pub trait NativeData: std::any::Any {
    fn mark(&self, alloc: &mut alloc::Allocator<RValue>);
    /// A shallow copy for `Object#dup` / `#clone`; kinds that cannot be
    /// copied answer `None`, and the copy is then a payload-less object
    /// (the Ruby side of such classes defines its own `dup`).
    fn dup(&self) -> Option<Box<dyn NativeData>> {
        None
    }
    fn as_any(&self) -> &dyn std::any::Any;
    fn as_any_mut(&mut self) -> &mut dyn std::any::Any;
}

/// The stand-in payload of a copied native object whose data cannot be
/// duplicated (see `NativeData::dup`).
struct EmptyNative;

impl NativeData for EmptyNative {
    fn mark(&self, _alloc: &mut alloc::Allocator<RValue>) {}
    fn as_any(&self) -> &dyn std::any::Any {
        self
    }
    fn as_any_mut(&mut self) -> &mut dyn std::any::Any {
        self
    }
}

/// The payload of an `ObjTy::FRAME` wrapper: the raw parts of the
/// `Box<[u64]>` buffer holding a promoted heap frame (see
/// `Lfp::move_frame_to_heap`). The wrapper gives the buffer a place in
/// the arena — a mark bit in the page bitmap and reclamation by the
/// ordinary sweep — replacing the old side-table
/// (`Allocator::heap_frames`). The buffer's LAST word holds this
/// wrapper's `Value` bits (the back-pointer `Lfp::mark` follows), and
/// the frame's LFP sits one word below it, so `lfp = base + (len-1)*8
/// - 8`.
#[derive(Clone, Copy)]
pub(crate) struct FrameInner {
    /// Base pointer of the original `Box<[u64]>` allocation.
    base: *mut u64,
    /// Total length in `u64` words, INCLUDING the trailing back-pointer
    /// word.
    len: usize,
}

impl FrameInner {
    /// The LFP of the frame this wrapper owns.
    fn lfp(&self) -> Lfp {
        // top word = back-pointer; LFP_OUTER is the word below it.
        // SAFETY: the wrapper owns the buffer; it is live for the
        // wrapper's lifetime.
        unsafe { Lfp::from_heap_buffer(self.base, self.len) }
    }
}

impl ObjKind {
    fn invalid() -> Self {
        Self { invalid: () }
    }

    fn class(class: ClassId, superclass: Option<Module>, class_type: ModuleType) -> Self {
        Self {
            class: ManuallyDrop::new(ModuleInner::new(class, superclass, None, class_type)),
        }
    }

    fn singleton_class(class: ClassId, superclass: Option<Module>, singleton: Value) -> Self {
        Self {
            class: ManuallyDrop::new(ModuleInner::new(
                class,
                superclass,
                Some(singleton),
                ModuleType::RealClass,
            )),
        }
    }

    fn object() -> Self {
        Self {
            object: [None; OBJECT_INLINE_IVAR],
        }
    }

    fn bignum(b: BignumInner) -> Self {
        Self {
            bignum: ManuallyDrop::new(b),
        }
    }

    fn float(float: f64) -> Self {
        Self { float }
    }

    fn complex(re: Real, im: Real) -> Self {
        Self {
            complex: ManuallyDrop::new(ComplexInner::new(re, im)),
        }
    }

    fn complex_from(complex: num::complex::Complex<Real>) -> Self {
        Self {
            complex: ManuallyDrop::new(ComplexInner::from(complex)),
        }
    }

    fn string_from_inner(inner: RStringInner) -> Self {
        Self {
            string: ManuallyDrop::new(inner),
        }
    }

    fn bytes_from_slice(slice: &[u8]) -> Self {
        Self {
            string: ManuallyDrop::new(RStringInner::bytes(slice)),
        }
    }

    fn bytes_from_vec(vec: Vec<u8>) -> Self {
        Self {
            string: ManuallyDrop::new(RStringInner::bytes_from_vec(vec)),
        }
    }

    fn string_from_string(s: String) -> Self {
        Self {
            string: ManuallyDrop::new(RStringInner::from_string(s)),
        }
    }

    fn string_from_string_scanned(s: String) -> Self {
        Self {
            string: ManuallyDrop::new(RStringInner::from_string_scanned(s)),
        }
    }

    fn string_from_str(s: &str) -> Self {
        Self {
            string: ManuallyDrop::new(RStringInner::from_str(s)),
        }
    }

    fn string_from_vec(vec: Vec<u8>) -> Self {
        Self {
            string: ManuallyDrop::new(RStringInner::from_vec_scanned(vec)),
        }
    }

    fn array(ary: ArrayInner) -> Self {
        Self {
            array: ManuallyDrop::new(ary),
        }
    }

    fn range(start: Value, end: Value, exclude_end: bool) -> Self {
        Self {
            range: ManuallyDrop::new(RangeInner::new(start, end, exclude_end)),
        }
    }

    fn range_uninit() -> Self {
        Self {
            range: ManuallyDrop::new(RangeInner::new_uninit()),
        }
    }

    fn exception(err: MonorubyErr) -> Self {
        Self {
            exception: ManuallyDrop::new(Box::new(ExceptionInner::new(err))),
        }
    }

    fn hash_body(body: HashBody) -> Self {
        Self {
            hash: ManuallyDrop::new(body),
        }
    }

    fn regexp(regexp: RegexpInner) -> Self {
        Self {
            regexp: ManuallyDrop::new(regexp),
        }
    }

    fn io(io: IoInner) -> Self {
        Self {
            io: ManuallyDrop::new(io),
        }
    }

    fn time(info: TimeInner) -> Self {
        Self {
            time: ManuallyDrop::new(info),
        }
    }

    fn proc(block_data: ProcInner) -> Self {
        Self {
            proc: ManuallyDrop::new(block_data),
        }
    }

    fn method(receiver: Value, func_id: FuncId, owner: ClassId) -> Self {
        Self {
            method: ManuallyDrop::new(MethodInner::new(receiver, func_id, owner)),
        }
    }

    fn method_named(
        receiver: Value,
        func_id: FuncId,
        owner: ClassId,
        lookup_name: IdentId,
        original_name: IdentId,
    ) -> Self {
        Self {
            method: ManuallyDrop::new(MethodInner::new_named(
                receiver,
                func_id,
                owner,
                lookup_name,
                original_name,
            )),
        }
    }

    fn method_missing_proxy(
        receiver: Value,
        mm_func_id: FuncId,
        target: IdentId,
        owner: ClassId,
    ) -> Self {
        Self {
            method: ManuallyDrop::new(MethodInner::new_method_missing(
                receiver, mm_func_id, target, owner,
            )),
        }
    }

    fn unbound_method_missing_proxy(mm_func_id: FuncId, target: IdentId, owner: ClassId) -> Self {
        Self {
            umethod: ManuallyDrop::new(UMethodInner::new_method_missing(mm_func_id, target, owner)),
        }
    }

    fn unbound_method(func_id: FuncId, owner: ClassId) -> Self {
        Self {
            umethod: ManuallyDrop::new(UMethodInner::new(func_id, owner)),
        }
    }

    fn unbound_method_named(
        func_id: FuncId,
        owner: ClassId,
        lookup_name: IdentId,
        original_name: IdentId,
        klass: ClassId,
    ) -> Self {
        Self {
            umethod: ManuallyDrop::new(UMethodInner::new_named(
                func_id,
                owner,
                lookup_name,
                original_name,
                klass,
            )),
        }
    }

    fn thread(inner: ThreadInner) -> Self {
        Self {
            thread: ManuallyDrop::new(Box::new(inner)),
        }
    }

    fn fiber(inner: FiberInner) -> Self {
        Self {
            fiber: ManuallyDrop::new(inner),
        }
    }

    fn enumerator(
        obj: Value,
        method: IdentId,
        pc: BytecodePtr,
        args: Vec<Value>,
        kw_args: Option<Hashmap>,
        size: EnumSize,
    ) -> Self {
        Self {
            enumerator: ManuallyDrop::new(Box::new(EnumeratorInner::new(
                obj, method, pc, args, kw_args, size,
            ))),
        }
    }

    fn binding(outer_lfp: Lfp, pc: Option<BytecodePtr>) -> Self {
        Self {
            binding: ManuallyDrop::new(BindingInner::from(outer_lfp, pc)),
        }
    }

    fn matchdata_from_inner(inner: MatchDataInner) -> Self {
        Self {
            matchdata: ManuallyDrop::new(inner),
        }
    }

    fn rational(inner: RationalInner) -> Self {
        Self {
            rational: ManuallyDrop::new(inner),
        }
    }

    fn io_buffer(inner: IoBufferInner) -> Self {
        Self {
            io_buffer: ManuallyDrop::new(Box::new(inner)),
        }
    }

    fn native(inner: Box<dyn NativeData>) -> Self {
        Self {
            native: ManuallyDrop::new(inner),
        }
    }

    fn converter(inner: ConverterInner) -> Self {
        Self {
            converter: ManuallyDrop::new(Box::new(inner)),
        }
    }

    fn weakmap(inner: WeakMapInner) -> Self {
        Self {
            weakmap: ManuallyDrop::new(Box::new(inner)),
        }
    }

    fn argf(inner: ArgfInner) -> Self {
        Self {
            argf: ManuallyDrop::new(Box::new(inner)),
        }
    }

    fn frame(base: *mut u64, len: usize) -> Self {
        Self {
            frame: FrameInner { base, len },
        }
    }

    fn arithmetic_sequence(begin: Value, end: Value, step: Value, exclude_end: bool) -> Self {
        Self {
            arithmetic_sequence: ManuallyDrop::new(ArithmeticSequenceInner::new(
                begin,
                end,
                step,
                exclude_end,
            )),
        }
    }
}

/// Heap-allocated objects.
#[repr(C)]
pub struct RValue {
    /// flags. 8 bytes
    header: Header,
    /// instance variable table. 8 bytes
    #[allow(clippy::box_collection)]
    var_table: Option<Box<MonoVec<Option<Value>>>>,
    /// object data. 48 bytes.
    pub kind: ObjKind,
}

impl std::fmt::Debug for RValue {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        // SAFETY: Accessing header.meta is safe because the union's meta field is always
        // valid to read when interpreting the header as metadata.
        let meta = unsafe { self.header.meta };
        if !self.header.is_live() {
            // SAFETY: Reading header.meta for debug output of dead objects.
            write!(f, "{:016x} DEAD: {:?}", self.id(), unsafe {
                self.header.meta
            })
        } else {
            write!(
                f,
                "{:016x} RValue {{ class:{:?} {} }}",
                self.id(),
                meta.class,
                if let Some(ty) = meta.ty {
                    // SAFETY: Union field access is safe here because we've checked the type via
                    // `ty` match, ensuring we only access the union variant that corresponds to
                    // the actual object type.
                    format!("{:?}({})", ty, unsafe {
                        match ty {
                            ObjTy::CLASS => format!("{:?}", self.kind.class),
                            ObjTy::MODULE => format!("{:?}", self.kind.class),
                            ObjTy::OBJECT => format!("{:?}", self.kind.object),
                            ObjTy::BIGNUM => format!("{:?}", self.kind.bignum),
                            ObjTy::FLOAT => format!("{:?}", self.kind.float),
                            ObjTy::STRING => {
                                format!("{}", String::from_utf8_lossy(self.kind.string.as_bytes()))
                            }
                            ObjTy::TIME => format!("{:?}", self.kind.time),
                            ObjTy::IO_BUFFER => format!("{:?}", self.kind.io_buffer),
                            ObjTy::ARGF => format!("{:?}", self.kind.argf),
                            ObjTy::WEAKMAP => format!("{:?}", self.kind.weakmap),
                            ObjTy::CONVERTER => format!("{:?}", self.kind.converter),
                            ObjTy::ARRAY => format!("{:?}", self.kind.array),
                            ObjTy::RANGE => format!("{:?}", self.kind.range),
                            ObjTy::EXCEPTION => format!("{:?}", self.kind.exception),
                            ObjTy::PROC => format!("{:?}", self.kind.proc),
                            ObjTy::HASH => format!("{:?}", self.as_hashmap()),
                            ObjTy::REGEXP => format!("{:?}", self.kind.regexp),
                            ObjTy::IO => format!("{:?}", self.kind.io),
                            ObjTy::METHOD => format!("{:?}", self.kind.method),
                            ObjTy::FIBER => format!("{:?}", self.kind.fiber),
                            ObjTy::THREAD => format!("{:?}", self.kind.thread),
                            ObjTy::ENUMERATOR => format!("{:?}", self.kind.enumerator),
                            ObjTy::COMPLEX => format!("{:?}", self.kind.complex),
                            ObjTy::BINDING => format!("{:?}", self.kind.binding),
                            ObjTy::UMETHOD => format!("{:?}", self.kind.umethod),
                            ObjTy::MATCHDATA => format!("{:?}", self.kind.matchdata),
                            ObjTy::STRUCT => format!("{:?}", self.kind.struct_inner),
                            ObjTy::ARITHMETIC_SEQUENCE => {
                                format!("{:?}", self.kind.arithmetic_sequence)
                            }
                            ObjTy::NATIVE => "<native>".to_string(),
                            _ => unreachable!(),
                        }
                    })
                } else {
                    "INVALID".to_string()
                },
            )
        }
    }
}

impl PartialEq for RValue {
    fn eq(&self, other: &Self) -> bool {
        self.id() == other.id()
    }
}

impl RValue {
    ///
    /// Exchange the payloads (and hence the child references) of two
    /// objects.
    ///
    /// Both objects end up owning a child set they did not have before,
    /// so both need the write barrier: either one may be an OLD object
    /// that was armed while childless (`remember_promoted` takes the
    /// `arm_barrier` branch when `young_child_exists()` is false), and a
    /// minor GC seeds OLD objects as already-marked and never scans them
    /// unless they are in the remembered set. `Array#initialize`'s block
    /// form hits exactly that: the receiver is allocated empty, stays
    /// rooted across the whole block loop (so it ages into OLD), and then
    /// receives every element at once through this swap.
    ///
    pub fn swap_kind(&mut self, other: &mut Self) {
        std::mem::swap(&mut self.kind, &mut other.kind);
        self.write_barrier_bulk();
        other.write_barrier_bulk();
    }

    pub(crate) fn debug(&self, store: &Store) -> String {
        // SAFETY: All as_* methods are called after ty() check, which verifies the object type.
        // This ensures we only access the correct union variant for each type.
        unsafe {
            match self.ty() {
                ObjTy::CLASS | ObjTy::MODULE => store.debug_class_name(self.as_class_id()),
                ObjTy::TIME => crate::builtins::time::time_inspect(store, self),
                ObjTy::ARRAY => self.as_array().debug(store),
                ObjTy::OBJECT => self.object_debug(store),
                ObjTy::RANGE => self.as_range().debug(store),
                ObjTy::PROC => self.proc_tos(),
                ObjTy::HASH => self.as_hashmap().debug(store),
                ObjTy::REGEXP if self.as_regex().initialized() => self.as_regex().tos(),
                ObjTy::IO => format!(
                    "#<{}:{}>",
                    store.get_class_name(self.class()),
                    self.as_io().kind().descriptor()
                ),
                ObjTy::EXCEPTION => self.as_exception().debug_message(store),
                ObjTy::METHOD => self.as_method().debug(store),
                ObjTy::FIBER => self.fiber_debug(store),
                ObjTy::ENUMERATOR => self.enumerator_inspect(store),
                ObjTy::CONVERTER => self.object_debug(store),
                ObjTy::COMPLEX => self.as_complex().debug(store),
                ObjTy::RATIONAL => self.as_rational().inspect(),
                ObjTy::BINDING => self.object_debug(store),
                ObjTy::UMETHOD => self.as_umethod().debug(store),
                ObjTy::MATCHDATA => self.as_match_data().inspect(),
                // Struct instances delegate `debug` to the same path as
                // OBJECT — `Struct#inspect` (Rust builtin) is what users
                // see; this is just for internal diagnostics.
                ObjTy::STRUCT => self.object_debug(store),
                // A Thread, and whatever else has nothing to say here:
                // the address form, never the bare address.
                _ => format!(
                    "#<{}:0x{:016x}>",
                    store.get_class_name(self.real_class(store).id()),
                    self.id()
                ),
            }
        }
    }

    pub(crate) fn to_s(&self, store: &Store) -> String {
        // SAFETY: Type is verified via ty() before accessing union variants through as_* methods.
        // Each branch only accesses the union field matching its type.
        unsafe {
            match self.ty() {
                ObjTy::CLASS | ObjTy::MODULE => store.get_class_name(self.as_class_id()),
                ObjTy::ARRAY => self.as_array().to_s(store, self.id()),
                ObjTy::OBJECT => self.object_tos(store),
                ObjTy::RANGE => self.as_range().to_s(store),
                ObjTy::PROC => self.proc_tos(),
                ObjTy::HASH => {
                    let mut set = HashSet::new();
                    set.insert(self.id());
                    self.hash_inspect(store, &mut set)
                }
                ObjTy::METHOD => self.as_method().to_s(store),
                // CRuby leaves `Enumerator#to_s` to `Kernel`, as it
                // does `IO#to_s`: only `#inspect` names the source.
                ObjTy::ENUMERATOR => self.object_tos(store),
                ObjTy::CONVERTER => self.object_tos(store),
                ObjTy::BINDING => self.object_tos(store),
                ObjTy::UMETHOD => self.as_umethod().to_s(store),
                ObjTy::MATCHDATA => self.as_match_data().to_s(),
                // CRuby leaves `IO#to_s` to `Kernel`, so a stream
                // stringifies to the address form; only `IO#inspect`
                // names the descriptor.
                ObjTy::IO => self.object_tos(store),
                // An extension's Data / TypedData object (or a native
                // payload object): `Kernel#to_s`'s address form, as for
                // CRuby's T_DATA.
                ObjTy::NATIVE => self.object_tos(store),
                _ => self.debug(store),
            }
        }
    }

    pub(crate) fn inspect(&self, store: &Store, set: &mut HashSet<u64>) -> String {
        // SAFETY: Type checking via ty() ensures we access only the correct union variant.
        unsafe {
            match self.ty() {
                ObjTy::OBJECT | ObjTy::NATIVE => self.object_inspect(store, set),
                ObjTy::EXCEPTION => {
                    let class_name = store.get_class_name(self.class());
                    let msg = self.as_exception().debug_message(store);
                    // CRuby: an empty message inspects as just the
                    // class name.
                    if msg.is_empty() {
                        class_name
                    } else {
                        format!("#<{class_name}: {msg}>")
                    }
                }
                ObjTy::REGEXP if self.as_regex().initialized() => self.as_regex().inspect(),
                ObjTy::MATCHDATA => self.as_match_data().inspect(),
                ObjTy::HASH => self.hash_inspect(store, set),
                ObjTy::ENUMERATOR => self.enumerator_inspect(store),
                ObjTy::RANGE => self.as_range().inspect(store, set),
                // A `Struct` / `Data` instance reached from inside
                // another object's inspect: render it as its own
                // `#inspect` would, not as the default `#<S:0x…>`.
                ObjTy::STRUCT => crate::builtins::data_class::render_struct_or_data(
                    store,
                    Value::from_rvalue_ref(self),
                    set,
                )
                .unwrap_or_else(|| self.to_s(store)),
                _ => self.to_s(store),
            }
        }
    }

    fn hash_inspect(&self, store: &Store, set: &mut HashSet<u64>) -> String {
        // SAFETY: ty() == HASH is verified by the caller.
        // SAFETY: caller verified ty() == HASH
        let inner = unsafe { self.as_hashmap() };
        if self.class() == SET_CLASS {
            // Set inspect: "Set[elem, ...]"
            let mut s = String::from("Set[");
            let mut first = true;
            for (k, _) in inner.iter() {
                if !first {
                    s.push_str(", ");
                }
                s.push_str(&k.inspect_inner(store, set));
                first = false;
            }
            s.push(']');
            s
        } else {
            // Hash inspect: delegates to existing implementation
            inner.inspect_inner(store, set)
        }
    }

    fn object_debug(&self, store: &Store) -> String {
        if let Some(name) = self.get_ivar(store, IdentId::_NAME) {
            name.debug_tos(store)
        } else {
            format!(
                "#<{}:0x{:016x}>",
                store.debug_class_name(self.real_class(store).id()),
                self.id()
            )
        }
    }

    fn object_tos(&self, store: &Store) -> String {
        if let Some(name) = self.get_ivar(store, IdentId::_NAME) {
            name.to_s(store)
        } else {
            format!(
                "#<{}:0x{:016x}>",
                store.get_class_name(self.real_class(store).id()),
                self.id()
            )
        }
    }

    fn object_inspect(&self, store: &Store, set: &mut HashSet<u64>) -> String {
        if let Some(name) = self.get_ivar(store, IdentId::_NAME) {
            name.to_s(store)
        } else {
            let mut s = String::new();
            for (i, (id, v)) in self.get_ivars(store).into_iter().enumerate() {
                s += if i == 0 { " " } else { ", " };
                s += &format!("{id}={}", v.inspect_inner(store, set));
            }
            format!(
                "#<{}:0x{:016x}{s}>",
                store.get_class_name(self.real_class(store).id()),
                self.id()
            )
        }
    }

    fn fiber_debug(&self, store: &Store) -> String {
        let fiber = unsafe { self.as_fiber() };
        let state = match fiber.state() {
            FiberState::Created => "created",
            FiberState::Terminated => "terminated",
            FiberState::Suspended => "suspended",
        };
        let func_id = fiber.func_id();
        format!(
            "#<Fiber:0x{:016x} {} ({state})>",
            self.id(),
            match func_id.and_then(|fid| store[fid].is_iseq()) {
                Some(iseq) => store[iseq].get_location(),
                None => "<internal>".to_string(),
            }
        )
    }

    /// `#<Enumerator: <recv>:<meth>(<args>)>` — the class name is the
    /// receiver's own, so `Enumerator::Product` / a user subclass shows
    /// up as itself, and an `allocate`d-but-not-`initialize`d enumerator
    /// reads `#<Enumerator: uninitialized>` (CRuby's `inspect_enumerator`).
    fn enumerator_inspect(&self, store: &Store) -> String {
        let name = self.real_class(store).id().get_name(store);
        let e = unsafe { self.as_enumerator() };
        if !e.is_initialized() {
            return format!("#<{name}: uninitialized>");
        }
        // `inspect_enumerator` renders the receiver and the positional
        // arguments with `rb_inspect`, and the keywords as `key: value`
        // with *`to_s`* on both halves — which is why `k: nil` comes out
        // as a bare `k: ` and `k: :v` as `k: v`. A keyword hash holding
        // a key that is not a Symbol cannot be written that way at all,
        // so the whole hash goes in as one positional instead.
        let mut list: Vec<String> = e.args.iter().map(|v| v.inspect(store)).collect();
        if let Some(kw) = &e.kw_args
            && !kw.is_empty()
        {
            if kw.iter().all(|(k, _)| k.is_symbol()) {
                for (k, v) in kw.iter() {
                    list.push(format!("{}: {}", k.to_s(store), v.to_s(store)));
                }
            } else {
                list.push(kw.as_val().inspect(store));
            }
        }
        let args = if list.is_empty() {
            String::new()
        } else {
            format!("({})", list.join(", "))
        };
        let obj = e.obj.inspect(store);
        format!("#<{name}: {obj}:{}{args}>", e.method)
    }

    fn proc_tos(&self) -> String {
        format!("#<Proc:0x{:016x}>", self.id())
    }
}

///
/// A dead object reached from a root means a stale edge somewhere in the
/// root set — abort like the old `assert!`, but dump the object header
/// and the mark chain first so a rare failure in CI (see issue #950)
/// identifies the offending root path.
///
#[cold]
#[coverage(off)] // crash handler: aborts the process, uncoverable in-test
fn dead_rvalue_abort(dead: &RValue, alloc: &alloc::Allocator<RValue>) -> ! {
    eprintln!(
        "DEAD RVALUE reached in mark: {:p} meta={:?}",
        dead as *const _,
        unsafe { dead.header.meta }
    );
    // The immediate referrer is the `mark_children` frame right below
    // this one in the backtrace. Print the enclosing *queue* entry too:
    // the walk defers deep children to the mark queue, which cuts the
    // ancestry above that entry out of the backtrace. "root set" means
    // the walk never left the roots — the stale edge is in one of them
    // (an unrooted temporary in a builtin, a stale frame slot), not in a
    // deferred object.
    match alloc.mark_referrer() {
        // SAFETY: the entry is the live, marked cell whose children are
        // being scanned right now.
        Some(from) => {
            let from = unsafe { from.as_ref() };
            eprintln!("  scanning from: {:p} ty={:?}", from as *const _, from.ty());
        }
        None => eprintln!("  scanning from: root set"),
    }
    eprintln!("{}", std::backtrace::Backtrace::force_capture());
    std::process::abort();
}

impl alloc::GC<RValue> for RValue {
    fn mark(&self, alloc: &mut alloc::Allocator<RValue>) {
        // Sets the mark bit and queues the object; the header is read
        // (`check_live`, ageing) and the children are scanned when
        // `Allocator::drain_mark_queue` gets to it. See `doc/gc.md`.
        alloc.mark(self);
    }
}

impl RValue {
    ///
    /// Whether the payload of the object whose header word is *header*
    /// may own memory outside its cell, or needs anything else done when
    /// the object dies (an fstring leaves its table). `false` is a
    /// promise that dropping the payload would do nothing; `true` only
    /// sends the cell to [`Self::release_owned`], which is always right.
    ///
    #[inline(always)]
    fn owns_memory(&self, header: u64) -> bool {
        let ty = (header >> 16) as u8;
        if ty < 64 && PLAIN_TYPE_MASK >> ty & 1 != 0 {
            return false;
        }
        // SAFETY: each arm reads the union variant of the object's type.
        unsafe {
            if ty == ObjTy::ARRAY.0.get() {
                // A view owns nothing, and neither does an inline buffer.
                self.kind.array.owns_buffer()
            } else if ty == ObjTy::STRING.0.get() {
                header as u32 & HEADER_FSTR_BIT != 0 || self.kind.string.owns_buffer()
            } else if ty == ObjTy::HASH.0.get() {
                // Inline pairs are plain Values (see `drop_hash_body`).
                hash::flags_is_boxed((header >> 24) as u8)
            } else if ty == ObjTy::STRUCT.0.get() {
                self.kind.struct_inner.owns_buffer()
            } else {
                true
            }
        }
    }

    ///
    /// The bytes of the object: its cell and the memory outside of it that
    /// goes with it when it dies (`release_owned`, whose list of types this
    /// follows). What it shares with others is not its own: the buffer of a
    /// String or an Array view is counted at the hidden root, the captured
    /// frame of a Proc at the frame.
    ///
    /// The tables of a class are in the [`Store`], and the size of the C
    /// data of an extension's object only the extension knows:
    /// `Globals::memsize_of` adds those.
    ///
    pub(crate) fn memsize(&self) -> usize {
        // SAFETY: each arm reads the union variant of the object's type.
        let payload = unsafe {
            match self.ty() {
                ObjTy::BIGNUM => self.kind.bignum.memsize(),
                ObjTy::STRING => self.kind.string.memsize(),
                ObjTy::ARRAY => self.kind.array.memsize(),
                ObjTy::EXCEPTION => self.kind.exception.memsize(),
                ObjTy::HASH => hash::body_memsize(self.header.ty_flags(), &self.kind.hash),
                ObjTy::REGEXP => self.kind.regexp.memsize(),
                ObjTy::FIBER => self.kind.fiber.memsize(),
                ObjTy::THREAD => self.kind.thread.memsize(),
                ObjTy::ENUMERATOR => self.kind.enumerator.memsize(),
                ObjTy::IO => self.kind.io.memsize(),
                ObjTy::IO_BUFFER => self.kind.io_buffer.memsize(),
                ObjTy::ARGF => self.kind.argf.memsize(),
                ObjTy::WEAKMAP => self.kind.weakmap.memsize(),
                ObjTy::CONVERTER => self.kind.converter.memsize(),
                ObjTy::NATIVE => std::mem::size_of_val(&**self.kind.native),
                ObjTy::FRAME => self.kind.frame.len * std::mem::size_of::<u64>(),
                ObjTy::RATIONAL => self.kind.rational.memsize(),
                ObjTy::STRUCT => self.kind.struct_inner.memsize(),
                ObjTy::MATCHDATA => self.kind.matchdata.memsize(),
                ObjTy::ARITHMETIC_SEQUENCE => self.kind.arithmetic_sequence.memsize(),
                _ => 0,
            }
        };
        let ivars = match &self.var_table {
            Some(table) => std::mem::size_of_val(&**table) + table.memsize(),
            None => 0,
        };
        std::mem::size_of::<RValue>() + ivars + payload
    }

    ///
    /// [`alloc::GCBox::release`] for a cell that may own memory outside
    /// itself: drop the payload by its type, and the ivar table.
    ///
    #[inline(never)]
    fn release_owned(&mut self) -> bool {
        // A LIVE flag over no type: not an object ([`Header::is_live`]).
        if !self.header.is_live() {
            return false;
        }
        // SAFETY: Type is verified via ty() before dropping. ManuallyDrop::drop is called only on
        // the union variant matching the object's actual type, ensuring proper cleanup.
        unsafe {
            match self.ty() {
                //ObjTy::INVALID => panic!("Invalid rvalue. (maybe GC problem) {:?}", &self),
                ObjTy::MODULE | ObjTy::CLASS => ManuallyDrop::drop(&mut self.kind.class),
                ObjTy::BIGNUM => ManuallyDrop::drop(&mut self.kind.bignum),
                ObjTy::STRING => {
                    // An fstring leaves the weak table with its cell.
                    if self.header.is_fstr() {
                        fstring::forget(self);
                    }
                    ManuallyDrop::drop(&mut self.kind.string)
                }
                ObjTy::TIME => ManuallyDrop::drop(&mut self.kind.time),
                ObjTy::ARRAY => ManuallyDrop::drop(&mut self.kind.array),
                ObjTy::EXCEPTION => ManuallyDrop::drop(&mut self.kind.exception),
                // The Hash payload's live union field is discriminated by
                // the header flags byte: only the boxed form owns heap
                // memory (inline pairs are plain Values).
                ObjTy::HASH => drop_hash_body(self.header.ty_flags(), &mut self.kind.hash),
                ObjTy::REGEXP => ManuallyDrop::drop(&mut self.kind.regexp),
                ObjTy::FIBER => ManuallyDrop::drop(&mut self.kind.fiber),
                ObjTy::THREAD => ManuallyDrop::drop(&mut self.kind.thread),
                ObjTy::ENUMERATOR => ManuallyDrop::drop(&mut self.kind.enumerator),
                ObjTy::BINDING => ManuallyDrop::drop(&mut self.kind.binding),
                ObjTy::IO => ManuallyDrop::drop(&mut self.kind.io),
                ObjTy::IO_BUFFER => ManuallyDrop::drop(&mut self.kind.io_buffer),
                ObjTy::ARGF => ManuallyDrop::drop(&mut self.kind.argf),
                ObjTy::WEAKMAP => ManuallyDrop::drop(&mut self.kind.weakmap),
                ObjTy::CONVERTER => ManuallyDrop::drop(&mut self.kind.converter),
                ObjTy::NATIVE => ManuallyDrop::drop(&mut self.kind.native),
                // SAFETY: `base`/`len` are exactly the raw parts of the
                // original `Box<[u64]>` (recorded at promotion); this
                // wrapper is unreachable, and the frame's only owner is
                // the wrapper, so no live `Lfp` aliases the buffer.
                ObjTy::FRAME => {
                    let f = self.kind.frame;
                    drop(Box::from_raw(std::ptr::slice_from_raw_parts_mut(
                        f.base, f.len,
                    )));
                }
                ObjTy::RATIONAL => ManuallyDrop::drop(&mut self.kind.rational),
                ObjTy::STRUCT => ManuallyDrop::drop(&mut self.kind.struct_inner),
                ObjTy::MATCHDATA => ManuallyDrop::drop(&mut self.kind.matchdata),
                ObjTy::ARITHMETIC_SEQUENCE => {
                    ManuallyDrop::drop(&mut self.kind.arithmetic_sequence)
                }
                // The plain types (`PLAIN_TYPES`), here for their ivar
                // table only.
                _ => {}
            }
            self.var_table = None;
        }
        true
    }
}

impl alloc::GCBox for RValue {
    ///
    /// Free RValue slot.
    ///
    /// note that free() can be called for already free'd rvalue's, because slots in free list
    /// are free'd in the next sweep phase once more.
    ///
    fn is_alive(&self) -> bool {
        self.header.is_live()
    }

    #[inline(always)]
    fn release(&mut self) -> bool {
        // One read of the header word tells a free cell — a `next` link
        // (cells are 64-byte aligned) or zero — from an object, and gives
        // the object's type and flags.
        let header = self.header.bits();
        if header & 0b1 == 0 {
            return false;
        }
        // Most dead cells own nothing outside themselves: no ivar table,
        // and a payload that is plain words or still in its inline form.
        // There is nothing to drop then, and no reason to leave the
        // sweep's loop.
        if self.var_table.is_none() && !self.owns_memory(header) {
            return true;
        }
        self.release_owned()
    }

    fn next(&self) -> Option<std::ptr::NonNull<RValue>> {
        let next = unsafe { self.header.next };
        assert!(
            unsafe {
                std::mem::transmute::<Option<std::ptr::NonNull<value::rvalue::RValue>>, u64>(next)
            } & 0b1
                != 1
        );
        next
    }

    fn set_next_none(&mut self) {
        self.header.next = None;
    }

    fn set_next(&mut self, next: *mut RValue) {
        self.header.next = Some(std::ptr::NonNull::new(next).unwrap());
    }

    fn new_invalid() -> Self {
        RValue {
            header: Header { next: None },
            kind: ObjKind::invalid(),
            var_table: None,
        }
    }

    #[coverage(off)] // the abort arm is uncoverable in-test
    fn check_live(&self, alloc: &mut alloc::Allocator<RValue>) {
        if !self.header.is_live() {
            dead_rvalue_abort(self, alloc);
        }
    }

    fn mark_children(&self, alloc: &mut alloc::Allocator<RValue>) {
        if let Some(v) = &self.var_table {
            v.iter().for_each(|v| {
                v.map(|v| {
                    v.mark(alloc);
                });
            });
        }
        // SAFETY: Type is checked via ty() match, ensuring we only access union variants that
        // match the actual object type. Each as_* method accesses the correct union field.
        unsafe {
            match self.ty() {
                ObjTy::CLASS | ObjTy::MODULE => self.as_module().mark(alloc),
                ObjTy::OBJECT => {
                    self.as_object().iter().for_each(|v| {
                        v.map(|v| {
                            v.mark(alloc);
                        });
                    });
                }
                ObjTy::BIGNUM => {}
                ObjTy::FLOAT => {}
                ObjTy::COMPLEX => self.as_complex().mark(alloc),
                ObjTy::RATIONAL => self.as_rational().mark(alloc),
                ObjTy::STRING => {
                    // A shared substring keeps its (hidden, frozen) root
                    // alive — the root owns the heap buffer it views.
                    if let Some(root) = self.as_rstring().shared_root() {
                        root.mark(alloc)
                    }
                }
                ObjTy::TIME => {}
                ObjTy::ARRAY => {
                    // A view keeps its (hidden, frozen) root alive — the
                    // root owns the buffer, and marks the elements itself.
                    if let Some(root) = self.as_array().shared_root() {
                        root.mark(alloc)
                    } else {
                        self.as_array().iter().for_each(|v| v.mark(alloc))
                    }
                }
                ObjTy::RANGE => self.as_range().mark(alloc),
                ObjTy::PROC => self.as_proc().mark(alloc),
                ObjTy::HASH => self.as_hashmap().mark(alloc),
                ObjTy::REGEXP => {}
                ObjTy::IO => self.as_io().mark(alloc),
                ObjTy::EXCEPTION => self.as_exception().mark(alloc),
                ObjTy::METHOD => self.as_method().mark(alloc),
                ObjTy::FIBER => self.as_fiber().mark(alloc),
                ObjTy::THREAD => self.as_thread().mark(alloc),
                ObjTy::ENUMERATOR => self.as_enumerator().mark(alloc),
                ObjTy::BINDING => self.as_binding().mark(alloc),
                ObjTy::UMETHOD => {}
                ObjTy::MATCHDATA => self.as_matchdata().mark(alloc),
                ObjTy::STRUCT => self.as_struct_inner().mark(alloc),
                ObjTy::ARITHMETIC_SEQUENCE => self.as_arithmetic_sequence().mark(alloc),
                ObjTy::IO_BUFFER => self.as_io_buffer().mark(alloc),
                ObjTy::ARGF => self.as_argf().mark(alloc),
                // Traces nothing: both halves of every pair are weak.
                ObjTy::WEAKMAP => self.as_weakmap().mark(alloc),
                // Traces nothing: a converter's state is encodings,
                // flags and byte buffers — it holds no `Value`.
                ObjTy::CONVERTER => {}
                ObjTy::NATIVE => self.kind.native.mark(alloc),
                // Walk the promoted frame's contents (locals, block,
                // svar, outer chain). Reaching the wrapper twice in one
                // cycle is cut off by the page bitmap before this runs.
                ObjTy::FRAME => self.kind.frame.lfp().mark_captured(alloc),
                _ => unreachable!("mark {:016x} {:?}", self.id(), self.ty()),
            }
        }
    }

    ///
    /// An object is safe to promote to the old generation only if it has
    /// **no outgoing `Value` references** at promotion time, so that a
    /// minor GC skipping it can never miss a live young object:
    ///
    /// - `var_table.is_none()` — no instance variables, and
    /// - a reference-free union kind (String bytes / Bignum / heap Float).
    ///
    /// Such an object can only gain a reference later via an instance
    /// variable, and the *first* ivar store always goes through the
    /// write barrier (`set_ivar_by_ivarid` / the JIT slow path that calls
    /// `set_ivar`), which then remembers it permanently. See
    /// `doc/gc.md`.
    ///
    fn is_promotable(&self) -> bool {
        // Pre-existing old→young edges (references the object held before
        // promotion) are handled by remember-on-promote (see
        // `young_child_exists`); new stores are handled by the write
        // barrier. An object kind is therefore promotable once *every*
        // Value-storing path on it is barrier protected.
        match self.ty() {
            // OBJECT and the leaves only store Values through ivars, and
            // every ivar store is now barriered — the interpreter via
            // `set_ivar`, and the JIT inline/heap stores via the emitted
            // barrier (`emit_write_barrier_rdi`). So they are promotable
            // in both modes.
            // Array/Struct element stores are barriered both in the
            // interpreter (Array wrapper / Value::set_struct_slot) and in
            // the JIT (array_index_assign / store_struct_slot_* emit the
            // barrier), so they are promotable in both modes.
            // Hash stores go through Hashmap::insert (the barriered wrapper)
            // in the interpreter, and Hash#[]= is not JIT-inlined (it calls
            // that builtin), so every Hash store is barriered too.
            // A class object holds exactly three Values — superclass,
            // singleton (the attached object) and origin (the prepend
            // iclass) — plus its class-level ivars. `singleton` is set once
            // at construction; the other two are written only through
            // `Module::{include, prepend_module, set_superclass}`, which
            // barrier, and the ivars through the same `set_ivar` path as
            // any object. So class objects promote like the rest, which is
            // what lets a minor GC stop re-marking every class in the
            // program (`ClassInfo::dirty`).
            ObjTy::OBJECT
            | ObjTy::STRING
            | ObjTy::BIGNUM
            | ObjTy::FLOAT
            | ObjTy::ARRAY
            | ObjTy::STRUCT
            | ObjTy::HASH
            | ObjTy::CLASS
            | ObjTy::MODULE
            // These three hold no `Value` at all — their payloads are a
            // `DateTime`, an `Arc<Regex>` plus source bytes, and a
            // `FuncId`/`ClassId`/`IdentId` triple. `mark_children` walks
            // nothing for them (they are the only kinds besides Bignum and
            // heap Float for which it is empty), so they satisfy even the
            // strictest form of the rule: an ivar is the only reference
            // they can ever gain, and that store is barriered.
            | ObjTy::TIME
            | ObjTy::REGEXP
            | ObjTy::UMETHOD
            // `RationalInner` is a pair of Rust integers (`i64` or boxed
            // `BigInt`) — its `mark` is a no-op, so it belongs with the
            // reference-free kinds above.
            | ObjTy::RATIONAL
            // Range and Complex do hold `Value`s, but every store into one
            // is accounted for: a Range is written only by
            // `Range#initialize`, which barriers (see `builtins/range.rs`),
            // and a Complex has no mutable accessor at all — it is built
            // once and never written again.
            | ObjTy::RANGE
            | ObjTy::COMPLEX => true,
            _ => false,
        }
    }

    fn promote_to_old(&mut self) {
        self.set_old();
    }

    fn age_and_check_promote(&mut self) -> bool {
        let age = self.header.age().saturating_add(1);
        self.header.set_age(age);
        age >= alloc::RGENGC_OLD_AGE
    }

    fn arm_barrier(&mut self) {
        self.header.arm_barrier();
    }

    fn enter_remembered(&mut self) {
        self.header.enter_remembered();
    }

    fn young_child_exists(&self, alloc: &alloc::Allocator<RValue>) -> bool {
        fn is_young(v: Value, alloc: &alloc::Allocator<RValue>) -> bool {
            v.try_rvalue().is_some_and(|rv| !alloc.is_old(rv))
        }
        if let Some(vt) = &self.var_table
            && vt.iter().filter_map(|o| *o).any(|v| is_young(v, alloc))
        {
            return true;
        }
        // SAFETY: only the promotable kinds below are ever passed here
        // (see `is_promotable`); each accesses its matching union field.
        unsafe {
            match self.ty() {
                // A shared (CoW) substring keeps its hidden frozen root
                // alive — `mark_children` marks it, so `young_child_exists`
                // MUST report it too. Otherwise a remembered old sharer with
                // a still-young root is dropped from the remembered set and
                // re-armed; a later minor GC then frees the unreachable root
                // while the sharer still points at it, and the next major's
                // `mark_children` walks that freed root ("Dead object").
                ObjTy::STRING => self
                    .as_rstring()
                    .shared_root()
                    .is_some_and(|root| is_young(root, alloc)),
                // Reference-free payloads: nothing but `var_table` (checked
                // above) can point anywhere. Without an arm here they would
                // fall to the conservative `_ => true` below and be
                // remembered on every promotion — which costs more than not
                // promoting them at all.
                ObjTy::BIGNUM
                | ObjTy::FLOAT
                | ObjTy::TIME
                | ObjTy::REGEXP
                | ObjTy::UMETHOD
                | ObjTy::RATIONAL => false,
                // Mirror each inner's `mark`.
                ObjTy::RANGE => self.as_range().young_child_exists(alloc),
                ObjTy::COMPLEX => self.as_complex().young_child_exists(alloc),
                ObjTy::OBJECT => self
                    .as_object()
                    .iter()
                    .filter_map(|o| *o)
                    .any(|v| is_young(v, alloc)),
                // Mirrors `mark` above: a view's only edge is its root
                // (see the STRING arm for why this must agree).
                ObjTy::ARRAY => match self.as_array().shared_root() {
                    Some(root) => is_young(root, alloc),
                    None => self.as_array().iter().any(|v| is_young(*v, alloc)),
                },
                ObjTy::STRUCT => self.as_struct_inner().iter().any(|v| is_young(*v, alloc)),
                ObjTy::HASH => self.as_hashmap().young_child_exists(alloc),
                // Mirrors `ModuleInner`'s `mark`: superclass, singleton,
                // origin.
                ObjTy::CLASS | ObjTy::MODULE => self.as_module().young_child_exists(alloc),
                // Any other (currently non-promoted) kind: conservatively
                // assume it points at young, so it is always remembered.
                _ => true,
            }
        }
    }
}

impl RValue {
    pub(crate) fn id(&self) -> u64 {
        self as *const RValue as u64
    }

    pub(crate) fn ty(&self) -> ObjTy {
        self.header.ty()
    }

    /// Raw pointer to the `ty_flags` byte, for the hash handles that
    /// pair it with the payload (the iteration guard mutates its bits
    /// through a shared borrow, `Cell`-style).
    pub(crate) fn ty_flags_ptr(&self) -> std::ptr::NonNull<u8> {
        // SAFETY: the byte after `ty` is `ty_flags` (checked below).
        unsafe {
            std::ptr::NonNull::new_unchecked(
                (self as *const RValue as *mut u8).add(RVALUE_OFFSET_TY + 1),
            )
        }
    }

    pub(crate) fn is_frozen(&self) -> bool {
        self.header.is_frozen()
    }

    /// Whether `ObjectSpace.define_finalizer` gave this object a
    /// finalizer that is still in force. Kept in step with the table by
    /// `globals::FinalizerTable`, the only writer.
    pub(crate) fn has_finalizer(&self) -> bool {
        self.header.has_finalizer()
    }

    /// How many collections the object has survived, up to the most the
    /// header counts.
    pub(crate) fn gc_age(&self) -> u8 {
        self.header.age()
    }

    pub(crate) fn has_object_id(&self) -> bool {
        self.header.has_object_id()
    }

    pub(crate) fn set_has_object_id(&mut self) {
        self.header.set_has_object_id()
    }

    /// Whether the cell, which may have been freed or reused since its
    /// address was taken, holds an object that has been given an id.
    pub(crate) fn is_live_with_object_id(&self) -> bool {
        self.header.is_live() && self.header.has_object_id() && !alloc::is_unswept_garbage(self)
    }

    pub(crate) fn set_has_finalizer(&mut self, on: bool) {
        self.header.set_has_finalizer(on)
    }

    pub(crate) fn set_frozen(&mut self) {
        self.header.set_frozen()
    }

    pub(crate) fn clear_frozen(&mut self) {
        self.header.clear_frozen()
    }

    /// Neither the frozen bit nor the chilled one: for a String, one a
    /// mutator has nothing to check or say about (a temporarily locked
    /// one carries the chilled bit, see `STR_TMPLOCK`).
    #[inline(always)]
    pub(crate) fn is_plainly_mutable(&self) -> bool {
        self.header.is_plainly_mutable()
    }

    /// Whether this is the hidden root of a shared buffer (`SHARED_ROOT`).
    pub(crate) fn is_hidden_root(&self) -> bool {
        matches!(self.ty(), ObjTy::STRING | ObjTy::ARRAY)
            && self.header.ty_flags() & SHARED_ROOT != 0
    }

    /// Set or clear `SHARED_ROOT`. `self` must be a String or an Array.
    pub(crate) fn set_hidden_root(&mut self, on: bool) {
        debug_assert!(matches!(self.ty(), ObjTy::STRING | ObjTy::ARRAY));
        let flags = self.header.ty_flags() & !SHARED_ROOT;
        self.header
            .set_ty_flags(flags | if on { SHARED_ROOT } else { 0 });
    }

    /// Whether this is a String under `rb_str_locktmp` (`STR_TMPLOCK`).
    pub(crate) fn is_str_tmplocked(&self) -> bool {
        // Only a String has the chilled bit, and a locked one always has.
        self.header.is_chilled() && self.header.ty_flags() & STR_TMPLOCK != 0
    }

    /// Set or clear `STR_TMPLOCK`. `self` must be a String.
    pub(crate) fn set_str_tmplocked(&mut self, on: bool) {
        debug_assert_eq!(self.ty(), ObjTy::STRING);
        debug_assert!(on != self.is_str_tmplocked());
        let flags = self.header.ty_flags();
        if on {
            debug_assert!(!self.header.is_chilled());
            self.header.set_ty_flags(flags | STR_TMPLOCK);
            self.header.set_chilled();
        } else {
            self.header.set_ty_flags(flags & !STR_TMPLOCK);
            self.header.clear_chilled();
        }
    }

    /// A frozen leaf in the process pool, outside this VM’s arena.
    pub(crate) fn is_process_string(&self) -> bool {
        // Arena cells stop ageing at RGENGC_OLD_AGE. Copies clear age
        // and FSTR_BIT together, including those made by the JIT.
        self.header.is_fstr() && self.header.age() == AGE_MAX
    }

    pub(crate) fn is_fstr(&self) -> bool {
        self.header.is_fstr()
    }

    /// See `Header::is_fstr`. Freezes the String as well.
    pub(crate) fn set_fstr(&mut self) {
        debug_assert_eq!(self.ty(), ObjTy::STRING);
        self.header.set_fstr()
    }

    /// Whether a table of instance variables was ever attached to this
    /// object (it may hold none by now).
    pub(crate) fn has_var_table(&self) -> bool {
        self.var_table.is_some()
    }

    pub(crate) fn is_chilled(&self) -> bool {
        // The bit of a temporarily locked String is the lock's (see
        // `STR_TMPLOCK`).
        self.header.is_chilled() && !self.is_str_tmplocked()
    }

    pub(crate) fn set_chilled(&mut self) {
        self.header.set_chilled()
    }

    pub(crate) fn clear_chilled(&mut self) {
        // The bit of a temporarily locked String is the lock's.
        if !self.is_str_tmplocked() {
            self.header.clear_chilled();
        }
    }

    pub(crate) fn is_chilled_literal(&self) -> bool {
        self.header.is_chilled_literal()
    }

    pub(crate) fn set_chilled_literal(&mut self) {
        self.header.set_chilled_literal()
    }

    // --- Generational GC flags ---
    //
    // Reserved accessors for the generational collector. They are wired
    // into the GC mark/sweep, promotion, and write-barrier paths in a
    // later phase; see `doc/gc.md`. Kept `dead_code`
    // until then so the header layout and API are stable up front.

    /// Object has been promoted to the old generation.
    #[allow(dead_code)]
    pub(crate) fn is_old(&self) -> bool {
        self.header.is_old()
    }

    #[allow(dead_code)]
    pub(crate) fn set_old(&mut self) {
        self.header.set_old()
    }

    #[allow(dead_code)]
    pub(crate) fn clear_old(&mut self) {
        self.header.clear_old()
    }

    /// Object whose mutation sites are not (yet) write-barrier protected
    /// ("shady"): never promoted, always scanned by minor GC.
    #[allow(dead_code)]
    pub(crate) fn is_wb_unprotected(&self) -> bool {
        self.header.is_wb_unprotected()
    }

    #[allow(dead_code)]
    pub(crate) fn set_wb_unprotected(&mut self) {
        self.header.set_wb_unprotected()
    }

    /// Old object that is not (yet) in the remembered set — a young store
    /// to it must take the barrier slow path.
    pub(crate) fn is_wb_armed(&self) -> bool {
        self.header.is_wb_armed()
    }

    /// Record `self` in the remembered set: disarm the barrier (clear
    /// WB_ARMED) and append it to the allocator's set.
    ///
    /// Kept out of line: it runs once per old object between two minor
    /// collections, while the barrier's bit test in front of it is in every
    /// store. Left to the optimizer, an unrelated change elsewhere in the
    /// crate decides whether this body is inlined into `Array::push` and
    /// the wrappers' `deref_mut`; when it is, the fast path gets longer and
    /// `deref_mut` stops being inlined into its callers (1% of an optcarrot
    /// run).
    #[cold]
    #[inline(never)]
    fn enter_remembered_set(&mut self) {
        self.header.enter_remembered();
        crate::alloc::ALLOC
            .with(|alloc| alloc.borrow_mut().remember(std::ptr::NonNull::from(&*self)));
    }

    ///
    /// Generational GC write barrier.
    ///
    /// Call *after* storing `child` into a reference-typed field of
    /// `self` (an ivar, an array/hash element, a struct slot, …). If
    /// `self` is old and not yet remembered (`is_wb_armed`) and `child`
    /// is a heap object, `self` is recorded in the remembered set so a
    /// subsequent minor GC can still reach `child` without scanning the
    /// whole old generation.
    ///
    /// Fast path is a single header-bit test (`is_wb_armed`): young
    /// objects *and* already-remembered old objects both return
    /// immediately without touching the allocator. We do not check the
    /// child's generation (remembering an old→old edge is a harmless
    /// over-approximation); immediates are skipped via `is_packed_value`.
    /// See `doc/gc.md`.
    ///
    #[inline]
    pub(crate) fn write_barrier(&mut self, child: Value) {
        if self.is_wb_armed() && !child.is_packed_value() {
            self.enter_remembered_set();
        }
    }

    ///
    /// Write barrier for bulk / multi-element stores (e.g. `Array#concat`,
    /// `Hash#[]=`), where checking each stored child individually is not
    /// worthwhile. Records `self` if armed, regardless of what was stored
    /// — a safe over-approximation. Same single-bit fast path.
    ///
    #[inline]
    pub(crate) fn write_barrier_bulk(&mut self) {
        if self.is_wb_armed() {
            self.enter_remembered_set();
        }
    }

    pub(crate) unsafe fn try_ty(&self) -> Option<ObjTy> {
        unsafe { self.header.meta.ty }
    }

    ///
    /// Get class object of *self.
    ///
    pub(crate) fn get_class_obj(&self, store: &Store) -> Module {
        store[self.class()].get_module()
    }

    pub(crate) fn real_class(&self, store: &Store) -> Module {
        self.get_class_obj(store).get_real_class()
    }

    pub(crate) fn get_ivar(&self, store: &Store, name: IdentId) -> Option<Value> {
        let class_id = self.class();
        let id = store[class_id].get_ivarid(name)?;
        self.get_ivar_by_ivarid(id)
    }

    /// The instance variables a program can see: the hidden (`/`-named)
    /// slots are left out, as in [`Store::get_ivars`].
    /// They come in the order the object got them
    /// ([`Store::ordered_ivars`]).
    pub(crate) fn get_ivars(&self, store: &Store) -> Vec<(IdentId, Value)> {
        if store.ivar_order(self).is_none() {
            return store[self.class()]
                .ivar_names()
                .filter(|(name, _)| !name.is_hidden_ivar())
                .filter_map(|(name, id)| self.get_ivar_by_ivarid(*id).map(|v| (*name, v)))
                .collect();
        }
        store
            .ordered_ivars(self)
            .into_iter()
            .filter(|(name, _, _)| !name.is_hidden_ivar())
            .map(|(name, _, v)| (name, v))
            .collect()
    }

    ///
    /// The elements of a literal template that the JIT may copy inline
    /// instead of calling `Value::value_deep_copy`, or `None` when the
    /// literal needs the general deep copy.
    ///
    /// Qualifying literals are short Arrays — short enough that the copy's
    /// slots live inline, so no heap buffer is needed — whose elements are
    /// all immediates. `Value::deep_copy` is the identity on an immediate,
    /// so for those a deep copy is a plain word copy. A template carrying
    /// instance variables is excluded, since the copy must clone them.
    ///
    /// The elements are safe to bake into machine code: they are
    /// immediates (never GC pointers), and the template itself is owned by
    /// the bytecode and never mutated.
    ///
    pub(crate) fn inline_copyable_array(&self) -> Option<Vec<Value>> {
        if self.ty() != ObjTy::ARRAY || self.var_table.is_some() {
            return None;
        }
        // SAFETY: the type check above proves the `array` variant is active.
        let ary = unsafe { &self.kind.array };
        if ary.len() > ARRAY_INLINE_CAPA || ary.iter().any(|e| e.try_rvalue().is_some()) {
            return None;
        }
        Some(ary.iter().copied().collect())
    }

    ///
    /// An all-immediate Array literal template too long for the inline
    /// buffer (`[0, 1, …, 9]`): its per-evaluation copy is the header and
    /// one exact-size copy of the element words, with none of the generic
    /// deep copy's per-element dispatch ([`Self::copy_immediate_array`]).
    ///
    pub(crate) fn heap_copyable_array(&self) -> bool {
        if self.ty() != ObjTy::ARRAY || self.var_table.is_some() {
            return false;
        }
        // SAFETY: the type check above proves the `array` variant is active.
        let ary = unsafe { &self.kind.array };
        ary.len() > ARRAY_INLINE_CAPA && ary.iter().all(|e| e.try_rvalue().is_none())
    }

    ///
    /// The copy [`Self::heap_copyable_array`] admits: what `deep_copy`
    /// makes of such a template (a newborn header, no ivars, the same
    /// immediates), built in one step.
    ///
    pub(crate) fn copy_immediate_array(&self) -> Self {
        debug_assert!(self.heap_copyable_array());
        RValue {
            header: self.header.newborn(),
            var_table: None,
            // SAFETY: `heap_copyable_array` (the caller's precondition)
            // proves the `array` variant is active.
            kind: ObjKind::array(ArrayInner::from_slice(unsafe { &self.kind.array })),
        }
    }

    ///
    /// [`Self::copy_immediate_array`] into a cell the JIT has just
    /// allocated and given the template's newborn header: the ivar table
    /// and the array, whose exact-size buffer is the one allocation left.
    ///
    /// # Safety
    /// `cell` is a freshly allocated cell whose header the caller wrote
    /// and whose body nothing has read; `self` is `heap_copyable_array`.
    /// No safepoint lies between the allocation and this call, so the
    /// collector never sees the body uninitialized.
    ///
    pub(crate) unsafe fn init_immediate_array_copy(&self, cell: *mut RValue) {
        debug_assert!(self.heap_copyable_array());
        // SAFETY: per the contract above; the fields are written in place
        // without reading (or dropping) the cell's stale contents.
        unsafe {
            std::ptr::addr_of_mut!((*cell).var_table).write(None);
            std::ptr::addr_of_mut!((*cell).kind)
                .write(ObjKind::array(ArrayInner::from_slice(&self.kind.array)));
        }
    }

    ///
    /// A String literal template the JIT may instantiate without the
    /// generic deep copy: see [`RStringInner::inline_copyable`]. A
    /// frozen template is excluded because copying it is
    /// `share_string_buffer`'s CoW job, not a byte copy.
    ///
    pub(crate) fn inline_copyable_string(&self) -> Option<(Vec<u8>, Encoding, u8)> {
        if self.ty() != ObjTy::STRING || self.var_table.is_some() || self.is_frozen() {
            return None;
        }
        // SAFETY: the type check above proves the `string` variant is active.
        unsafe { self.as_rstring() }.inline_copyable()
    }

    ///
    /// A bit per ivar slot this object has a value in (slots from 63 on
    /// share the top bit) — see [`Store::ivar_slots_present`]. Only an
    /// exception is asked (`MonorubyErr::ivars_at_raise`), and all of
    /// its ivars are in `var_table`: inline slots are an `OBJECT`'s.
    ///
    pub(crate) fn ivar_slot_bits(&self) -> u64 {
        debug_assert_ne!(self.ty(), ObjTy::OBJECT);
        let slots = self.var_table.iter().flat_map(|table| table.iter());
        slots
            .enumerate()
            .filter(|(_, v)| v.is_some())
            .fold(0, |bits, (i, _)| bits | 1u64 << i.min(63))
    }

    pub(crate) fn get_ivar_by_ivarid(&self, id: IvarId) -> Option<Value> {
        let mut i = id.into_usize();
        if self.ty() == ObjTy::OBJECT {
            if i < OBJECT_INLINE_IVAR {
                return self.as_object()[i];
            } else {
                i -= OBJECT_INLINE_IVAR;
            }
        }
        if let Some(v) = &self.var_table {
            if v.len() > i {
                return v[i];
            }
        }
        None
    }

    pub(crate) fn remove_ivar_by_ivarid(&mut self, id: IvarId) -> Option<Value> {
        let mut i = id.into_usize();
        if self.ty() == ObjTy::OBJECT {
            if i < OBJECT_INLINE_IVAR {
                let val = self.as_object()[i];
                self.as_object_mut()[i] = None;
                return val;
            } else {
                i -= OBJECT_INLINE_IVAR;
            }
        }
        if let Some(v) = &mut self.var_table {
            if v.len() > i {
                let val = v[i];
                v[i] = None;
                return val;
            }
        }
        None
    }

    pub(crate) fn set_ivar_by_ivarid(&mut self, id: IvarId, val: Value) {
        crate::ivar_ty::observe(self.class(), id, val);
        let mut i = id.into_usize();
        if self.ty() == ObjTy::OBJECT {
            if i < OBJECT_INLINE_IVAR {
                self.as_object_mut()[i] = Some(val);
                self.write_barrier(val);
                return;
            } else {
                i -= OBJECT_INLINE_IVAR;
            }
        }
        match &mut self.var_table {
            Some(v) => {
                if v.len() <= i {
                    v.resize_to_capacity(i + 1);
                }
                v[i] = Some(val);
            }
            None => {
                let mut v = MonoVec::with_capacity((i + 1).max(VAR_TABLE_MIN_CAPA));
                v.resize_to_capacity(i + 1);
                v[i] = Some(val);
                self.var_table = Some(Box::new(v));
            }
        }
        self.write_barrier(val);
    }

    /// Take over the instance variables that `from` keeps in its table.
    /// The two must have the same layout.
    pub(crate) fn copy_var_table(&mut self, from: &RValue) {
        self.var_table = from.var_table.clone();
        self.write_barrier_bulk();
    }

    pub(crate) fn extend_ivar(&mut self, heap_len: usize) {
        match &mut self.var_table {
            Some(v) => {
                v.resize_to_capacity(heap_len);
            }
            None => {
                let mut v = MonoVec::with_capacity(heap_len.max(VAR_TABLE_MIN_CAPA));
                v.resize_to_capacity(heap_len);
                self.var_table = Some(Box::new(v));
            }
        }
    }

    /// *escape*: the object may already be referenced from an ivar whose
    /// type state recorded its old class (see `ivar_ty::note_class_escape`);
    /// `false` only for an object created just now.
    pub(super) fn change_class(&mut self, new_class_id: ClassId, escape: bool) {
        if escape {
            crate::ivar_ty::note_class_escape(self.class());
        }
        self.header.change_class(new_class_id);
        // The ivars already held were observed under the old class; the
        // new class's type states must cover them too.
        let inline = if self.ty() == ObjTy::OBJECT {
            OBJECT_INLINE_IVAR
        } else {
            0
        };
        if inline != 0 {
            for i in 0..OBJECT_INLINE_IVAR {
                if let Some(v) = self.as_object()[i] {
                    crate::ivar_ty::observe(new_class_id, IvarId::new(i as u32), v);
                }
            }
        }
        if let Some(t) = &self.var_table {
            for (i, v) in t.iter().enumerate() {
                if let Some(v) = v {
                    crate::ivar_ty::observe(new_class_id, IvarId::new((inline + i) as u32), *v);
                }
            }
        }
    }

    pub(super) fn deep_copy(&self) -> Self {
        let mut header = self.header.newborn();
        header.sanitize_copied_ty_flags(unsafe { self.try_ty() });
        RValue {
            header,
            var_table: self.var_table.clone(),
            kind: unsafe {
                match self.ty() {
                    //ObjTy::INVALID => panic!("Invalid rvalue. (maybe GC problem) {:?}", &self),
                    ObjTy::CLASS | ObjTy::MODULE => {
                        let class = self.as_module();
                        ObjKind::class(class.id(), class.superclass(), class.class_type().clone())
                    }
                    ObjTy::OBJECT => ObjKind::object(),
                    ObjTy::BIGNUM => ObjKind::bignum((*self.kind.bignum).clone()),
                    ObjTy::FLOAT => ObjKind {
                        float: self.as_float(),
                    },
                    ObjTy::COMPLEX => ObjKind::complex(
                        self.as_complex().re().deep_copy(),
                        self.as_complex().im().deep_copy(),
                    ),
                    ObjTy::RATIONAL => ObjKind::rational((*self.as_rational()).clone()),
                    ObjTy::STRING => ObjKind::string_from_inner(self.as_rstring().clone()),
                    ObjTy::TIME => ObjKind::time(self.as_time().clone()),
                    ObjTy::IO_BUFFER => ObjKind::io_buffer(self.as_io_buffer().clone()),
                    ObjTy::ARGF => ObjKind::argf(self.as_argf().clone()),
                    ObjTy::NATIVE => ObjKind::native(
                        self.as_native()
                            .dup()
                            .unwrap_or_else(|| Box::new(EmptyNative)),
                    ),
                    ObjTy::ARRAY => {
                        // Sized up front: a literal past the inline
                        // capacity (`[0, 1, …, 9]`) is copied on every
                        // evaluation, and growing from empty cost three
                        // reallocations per copy — 80% of the copy.
                        // A frozen element (an fstring literal under
                        // `frozen_string_literal: true`) is the same
                        // object at every evaluation.
                        let v: Vec<Value> = self
                            .as_array()
                            .iter()
                            .map(|e| match e.try_rvalue() {
                                Some(rv) if !rv.is_frozen() => e.deep_copy(),
                                _ => *e,
                            })
                            .collect();
                        ObjKind::array(ArrayInner::from_vec(v))
                    }
                    ObjTy::RANGE => {
                        let lhs = self.as_range();
                        ObjKind::range(
                            lhs.start().deep_copy(),
                            lhs.end().deep_copy(),
                            lhs.exclude_end(),
                        )
                    }
                    ObjTy::ARITHMETIC_SEQUENCE => {
                        let lhs = self.as_arithmetic_sequence();
                        ObjKind::arithmetic_sequence(
                            lhs.begin().deep_copy(),
                            lhs.end().deep_copy(),
                            lhs.step().deep_copy(),
                            lhs.exclude_end(),
                        )
                    }
                    // The only Hash reaching here is the template of a
                    // constant literal (`HashmapInner::from_literal_pairs`):
                    // its keys are immediates or frozen Strings and its
                    // values immutable, so the copy shares them — as
                    // CRuby's `duphash` does — and only the table is
                    // cloned.
                    ObjTy::HASH => ObjKind {
                        hash: ManuallyDrop::new(self.as_hashmap().clone_body()),
                    },
                    ObjTy::REGEXP => {
                        let regexp = self.as_regex();
                        ObjKind::regexp(regexp.clone())
                    }
                    ObjTy::STRUCT => {
                        let inner = self.as_struct_inner();
                        let mut copy = StructInner::new(inner.len());
                        for (i, v) in inner.iter().enumerate() {
                            copy.set(i, v.deep_copy());
                        }
                        ObjKind {
                            struct_inner: ManuallyDrop::new(copy),
                        }
                    }
                    _ => unreachable!("deep_copy()"),
                }
            },
        }
    }

    pub(super) fn dup(&self) -> Self {
        let mut v = self.clone_value();
        // dup does not copy the frozen or chilled flag (clone does).
        v.header.clear_frozen();
        v.header.clear_chilled();
        v
    }

    pub(super) fn clone_value(&self) -> Self {
        // clone keeps frozen / chilled, but not the source's GC state.
        let mut header = self.header.newborn();
        // A hash copy keeps its representation bits but not the source's
        // ruby2_keywords flag or live iteration count.
        header.sanitize_copied_ty_flags(unsafe { self.try_ty() });
        RValue {
            header,
            var_table: self.var_table.clone(),
            kind: unsafe {
                if let Some(ty) = self.try_ty() {
                    match ty {
                        ObjTy::CLASS | ObjTy::MODULE => ObjKind {
                            class: self.kind.class.clone(),
                        },
                        ObjTy::OBJECT => ObjKind {
                            object: self.kind.object.clone(),
                        },
                        ObjTy::BIGNUM => ObjKind {
                            bignum: self.kind.bignum.clone(),
                        },
                        ObjTy::FLOAT => ObjKind {
                            float: self.kind.float,
                        },
                        ObjTy::COMPLEX => ObjKind {
                            complex: ManuallyDrop::new(self.kind.complex.dup()),
                        },
                        ObjTy::RATIONAL => ObjKind::rational((*self.kind.rational).clone()),
                        // A long String shares its buffer with the copy
                        // (`string_copy_inner`, spelled out so that the
                        // clone of a short one is built in place).
                        ObjTy::STRING => {
                            let src = Value::from_rvalue_ref(self);
                            if copy_shares_buffer(src) {
                                ObjKind::string_from_inner(share_whole(src))
                            } else {
                                ObjKind {
                                    string: self.kind.string.clone(),
                                }
                            }
                        }
                        ObjTy::TIME => ObjKind {
                            time: self.kind.time.clone(),
                        },
                        ObjTy::IO_BUFFER => ObjKind {
                            io_buffer: self.kind.io_buffer.clone(),
                        },
                        ObjTy::ARGF => ObjKind {
                            argf: self.kind.argf.clone(),
                        },
                        ObjTy::NATIVE => ObjKind::native(
                            self.as_native()
                                .dup()
                                .unwrap_or_else(|| Box::new(EmptyNative)),
                        ),
                        ObjTy::ARRAY => ObjKind {
                            array: self.kind.array.clone(),
                        },
                        ObjTy::RANGE => ObjKind {
                            range: self.kind.range.clone(),
                        },
                        ObjTy::PROC => ObjKind {
                            proc: self.kind.proc.clone(),
                        },
                        ObjTy::HASH => ObjKind {
                            hash: ManuallyDrop::new(self.as_hashmap().clone_body()),
                        },
                        ObjTy::REGEXP => ObjKind {
                            regexp: self.kind.regexp.clone(),
                        },
                        ObjTy::IO => ObjKind {
                            io: self.kind.io.clone(),
                        },
                        ObjTy::EXCEPTION => ObjKind {
                            exception: self.kind.exception.clone(),
                        },
                        ObjTy::METHOD => ObjKind {
                            method: self.kind.method.clone(),
                        },
                        ObjTy::UMETHOD => ObjKind {
                            umethod: self.kind.umethod.clone(),
                        },
                        ObjTy::MATCHDATA => ObjKind {
                            matchdata: self.kind.matchdata.clone(),
                        },
                        ObjTy::STRUCT => ObjKind {
                            struct_inner: ManuallyDrop::new((*self.kind.struct_inner).clone()),
                        },
                        ObjTy::ARITHMETIC_SEQUENCE => ObjKind {
                            arithmetic_sequence: ManuallyDrop::new(
                                (*self.kind.arithmetic_sequence).clone(),
                            ),
                        },
                        ObjTy::BINDING => ObjKind {
                            binding: ManuallyDrop::new((*self.kind.binding).clone()),
                        },
                        // A copy of a weak map starts empty, as
                        // CRuby's does: the pairs belong to the map
                        // the collector registered, not to this one.
                        ObjTy::WEAKMAP => ObjKind::weakmap(WeakMapInner::new()),
                        // A converter's whole state is copied — the
                        // pair, the flags and every buffer — which is
                        // what copying its instance variables did.
                        ObjTy::CONVERTER => ObjKind {
                            converter: ManuallyDrop::new((*self.kind.converter).clone()),
                        },
                        // CRuby allocates the copy and lets
                        // `Enumerator#initialize_copy` fill it in, which
                        // is where an uninitialized or running original
                        // is refused (#1624).
                        ObjTy::ENUMERATOR => ObjKind {
                            enumerator: ManuallyDrop::new(Box::new(EnumeratorInner::new_uninit())),
                        },
                        // A fiber's execution context cannot be copied:
                        // the copy is an uninitialized fiber, as CRuby's
                        // is (#1624).
                        ObjTy::FIBER => ObjKind {
                            fiber: ManuallyDrop::new(FiberInner::uninit()),
                        },
                        ty => unreachable!("{ty:?}"),
                    }
                } else {
                    unreachable!()
                }
            },
        }
    }

    pub(crate) fn class(&self) -> ClassId {
        if self.header.is_live() {
            self.header.class()
        } else {
            unreachable!("Dead object {:?}", self)
        }
    }

    #[allow(dead_code)]
    pub(crate) fn debug_class(&self) -> Option<ClassId> {
        if self.header.is_live() {
            Some(self.header.class())
        } else {
            None
        }
    }
}

//
// constructors.
//
impl RValue {
    /// *bigint* must be outside the fixnum range (`Value::bigint` normalizes).
    pub(super) fn new_bigint(bigint: BigInt) -> Self {
        RValue {
            header: Header::new(INTEGER_CLASS, ObjTy::BIGNUM),
            kind: ObjKind::bignum(BignumInner::from_bigint(bigint)),
            var_table: None,
        }
    }

    /// *i* must be outside the fixnum range (`Value::from_i128` normalizes).
    pub(super) fn new_int128(i: i128) -> Self {
        RValue {
            header: Header::new(INTEGER_CLASS, ObjTy::BIGNUM),
            kind: ObjKind::bignum(BignumInner::from_i128(i)),
            var_table: None,
        }
    }

    pub(super) fn new_float(f: f64) -> Self {
        RValue {
            header: Header::new(FLOAT_CLASS, ObjTy::FLOAT),
            kind: ObjKind::float(f),
            var_table: None,
        }
    }

    pub(super) fn new_complex(re: Real, im: Real) -> Self {
        RValue {
            header: Header::new(COMPLEX_CLASS, ObjTy::COMPLEX),
            kind: ObjKind::complex(re, im),
            var_table: None,
        }
    }

    pub(super) fn new_complex_from(complex: num::Complex<Real>) -> Self {
        RValue {
            header: Header::new(COMPLEX_CLASS, ObjTy::COMPLEX),
            kind: ObjKind::complex_from(complex),
            var_table: None,
        }
    }

    pub(super) fn new_rational(inner: RationalInner) -> Self {
        RValue {
            header: Header::new(RATIONAL_CLASS, ObjTy::RATIONAL),
            kind: ObjKind::rational(inner),
            var_table: None,
        }
    }

    ///
    /// Create new class object with *class_id*.
    ///
    pub(super) fn new_class(
        id: ClassId,
        superclass: Option<Module>,
        class_type: ModuleType,
    ) -> Self {
        RValue {
            header: Header::new(CLASS_CLASS, ObjTy::CLASS),
            kind: ObjKind::class(id, superclass, class_type),
            var_table: None,
        }
    }

    pub(super) fn new_singleton_class(
        id: ClassId,
        superclass: Option<Module>,
        singleton: Value,
    ) -> Self {
        RValue {
            header: Header::new(CLASS_CLASS, ObjTy::CLASS),
            kind: ObjKind::singleton_class(id, superclass, singleton),
            var_table: None,
        }
    }

    ///
    /// Create a new shared extension class (`ModuleType::Extension`).
    ///
    pub(super) fn new_extension_class(id: ClassId, superclass: Option<Module>) -> Self {
        RValue {
            header: Header::new(CLASS_CLASS, ObjTy::CLASS),
            kind: ObjKind::class(id, superclass, ModuleType::Extension),
            var_table: None,
        }
    }

    ///
    /// Create new module object with *class_id*.
    ///
    pub(super) fn new_module(id: ClassId, superclass: Option<Module>) -> Self {
        RValue {
            header: Header::new(MODULE_CLASS, ObjTy::MODULE),
            kind: ObjKind::class(id, superclass, ModuleType::RealClass),
            var_table: None,
        }
    }

    ///
    /// Create new iclass object with *class_id*.
    ///
    pub(super) fn new_iclass(id: ClassId, superclass: Option<Module>) -> Self {
        RValue {
            header: Header::new(MODULE_CLASS, ObjTy::MODULE),
            kind: ObjKind::class(id, superclass, ModuleType::IClass),
            var_table: None,
        }
    }

    ///
    /// Create new instance object of class *class_id*.
    ///
    pub(super) fn new_object(class_id: ClassId) -> Self {
        RValue {
            header: Header::new(class_id, ObjTy::OBJECT),
            kind: ObjKind::object(),
            var_table: None,
        }
    }

    /// Like `new_object`, but pre-sizes the spilled ivar table for
    /// classes known to use more than `OBJECT_INLINE_IVAR` ivars, so
    /// constructor ivar stores don't regrow it write by write.
    pub(super) fn new_object_with_ivar_capacity(class_id: ClassId, spill: usize) -> Self {
        RValue {
            header: Header::new(class_id, ObjTy::OBJECT),
            kind: ObjKind::object(),
            // The slots are filled up to the capacity (all `None`), so the
            // constructor's first store to each one meets the JIT's length
            // check and writes in place instead of calling into the runtime.
            var_table: if spill == 0 {
                None
            } else {
                let mut v = MonoVec::with_capacity(spill);
                v.resize_to_capacity(spill);
                Some(Box::new(v))
            },
        }
    }

    /// Create a `Struct` subclass instance with `len` slots, all
    /// initialised to nil. Used by `struct_alloc_func`.
    pub(super) fn new_struct_obj(class_id: ClassId, len: usize) -> Self {
        RValue {
            header: Header::new(class_id, ObjTy::STRUCT),
            kind: ObjKind {
                struct_inner: ManuallyDrop::new(StructInner::new(len)),
            },
            var_table: None,
        }
    }

    pub(super) fn new_string(s: String) -> Self {
        RValue {
            header: Header::new(STRING_CLASS, ObjTy::STRING),
            kind: ObjKind::string_from_string(s),
            var_table: None,
        }
    }

    /// Build a String RValue with the underlying `RStringInner`'s
    /// code range pre-classified. Used by bytecodegen literal
    /// emission and other long-lived string templates that get
    /// `deep_copy`-cloned many times.
    pub(super) fn new_string_scanned(s: String) -> Self {
        RValue {
            header: Header::new(STRING_CLASS, ObjTy::STRING),
            kind: ObjKind::string_from_string_scanned(s),
            var_table: None,
        }
    }

    /// A mutable String copy carries no frozen, chilled or fstring flags.
    pub(crate) fn dup_string_header() -> u64 {
        Header::new(STRING_CLASS, ObjTy::STRING).bits()
    }

    /// JIT equivalent of a fresh String with Symbol#to_s's mutation warning.
    pub(crate) fn symbol_string_header() -> u64 {
        let mut header = Header::new(STRING_CLASS, ObjTy::STRING);
        header.set_chilled();
        header.bits()
    }

    pub(super) fn new_string_from_inner(inner: RStringInner) -> Self {
        RValue {
            header: Header::new(STRING_CLASS, ObjTy::STRING),
            kind: ObjKind::string_from_inner(inner),
            var_table: None,
        }
    }

    pub(super) fn new_string_from_inner_with_class(inner: RStringInner, class_id: ClassId) -> Self {
        RValue {
            header: Header::new(class_id, ObjTy::STRING),
            kind: ObjKind::string_from_inner(inner),
            var_table: None,
        }
    }

    pub(super) fn new_string_from_str(s: &str) -> Self {
        RValue {
            header: Header::new(STRING_CLASS, ObjTy::STRING),
            kind: ObjKind::string_from_str(s),
            var_table: None,
        }
    }

    pub(super) fn new_string_from_vec(v: Vec<u8>) -> Self {
        RValue {
            header: Header::new(STRING_CLASS, ObjTy::STRING),
            kind: ObjKind::string_from_vec(v),
            var_table: None,
        }
    }

    pub(super) fn new_bytes(v: Vec<u8>) -> Self {
        RValue {
            header: Header::new(STRING_CLASS, ObjTy::STRING),
            kind: ObjKind::bytes_from_vec(v),
            var_table: None,
        }
    }

    pub(super) fn new_bytes_from_slice(slice: &[u8]) -> Self {
        RValue {
            header: Header::new(STRING_CLASS, ObjTy::STRING),
            kind: ObjKind::bytes_from_slice(slice),
            var_table: None,
        }
    }

    pub(super) fn new_array(ary: ArrayInner) -> Self {
        RValue {
            header: Header::new(ARRAY_CLASS, ObjTy::ARRAY),
            kind: ObjKind::array(ary),
            var_table: None,
        }
    }

    pub(super) fn new_array_with_class(ary: ArrayInner, class_id: ClassId) -> Self {
        RValue {
            header: Header::new(class_id, ObjTy::ARRAY),
            kind: ObjKind::array(ary),
            var_table: None,
        }
    }

    pub(super) fn new_array_from_vec_with_class(v: Vec<Value>, class_id: ClassId) -> Self {
        RValue {
            header: Header::new(class_id, ObjTy::ARRAY),
            kind: ObjKind::array(ArrayInner::from_vec(v)),
            var_table: None,
        }
    }

    /// The Hash representation bits live in the header's `ty_flags`
    /// byte; every Hash constructor funnels through here so flags and
    /// payload are installed together.
    fn new_hash_with_class(class_id: ClassId, inner: HashmapInner) -> Self {
        let (flags, body) = inner.into_parts();
        let mut header = Header::new(class_id, ObjTy::HASH);
        header.set_ty_flags(flags);
        RValue {
            header,
            kind: ObjKind::hash_body(body),
            var_table: None,
        }
    }

    pub(super) fn new_hash(map: RubyMap<Value, Value>) -> Self {
        Self::new_hash_with_class(HASH_CLASS, HashmapInner::new(map))
    }

    pub(super) fn new_hash_from_inner(inner: HashmapInner) -> Self {
        Self::new_hash_with_class(HASH_CLASS, inner)
    }

    pub(super) fn new_hash_with_class_and_default(class_id: ClassId, default: Value) -> Self {
        // `Hash.new` / `Set.new` without a default: the empty inline form
        // directly. Going through an empty `RubyMap` first and dropping it
        // cost ~100 Ir of a 505 Ir `Hash.new`.
        let inner = if default.is_nil() {
            HashmapInner::default()
        } else {
            HashmapInner::new_with_default(RubyMap::default(), default)
        };
        Self::new_hash_with_class(class_id, inner)
    }

    pub(super) fn new_hash_with_class_and_default_proc(
        class_id: ClassId,
        default_proc: Proc,
    ) -> Self {
        Self::new_hash_with_class(
            class_id,
            HashmapInner::new_with_default_proc(RubyMap::default(), default_proc),
        )
    }

    pub(super) fn new_regexp(regexp: RegexpInner) -> Self {
        RValue {
            header: Header::new(REGEXP_CLASS, ObjTy::REGEXP),
            kind: ObjKind::regexp(regexp),
            var_table: None,
        }
    }

    pub(super) fn new_regexp_with_class(regexp: RegexpInner, class_id: ClassId) -> Self {
        RValue {
            header: Header::new(class_id, ObjTy::REGEXP),
            kind: ObjKind::regexp(regexp),
            var_table: None,
        }
    }

    pub(super) fn new_exception(err: MonorubyErr) -> Self {
        let class_id = err.class_id();
        RValue {
            header: Header::new(class_id, ObjTy::EXCEPTION),
            kind: ObjKind::exception(err),
            var_table: None,
        }
    }

    pub(super) fn new_exception_with_class(err: MonorubyErr, class_id: ClassId) -> Self {
        RValue {
            header: Header::new(class_id, ObjTy::EXCEPTION),
            kind: ObjKind::exception(err),
            var_table: None,
        }
    }

    pub(super) fn new_io(io: IoInner) -> Self {
        RValue {
            header: Header::new(IO_CLASS, ObjTy::IO),
            kind: ObjKind::io(io),
            var_table: None,
        }
    }

    pub(super) fn new_io_with_class(io: IoInner, class_id: ClassId) -> Self {
        RValue {
            header: Header::new(class_id, ObjTy::IO),
            kind: ObjKind::io(io),
            var_table: None,
        }
    }

    pub(super) fn new_io_stdin() -> Self {
        Self::new_io(IoInner::stdin())
    }

    pub(super) fn new_io_stdout() -> Self {
        Self::new_io(IoInner::stdout())
    }

    pub(super) fn new_io_stderr() -> Self {
        Self::new_io(IoInner::stderr())
    }

    pub(super) fn new_file(
        file: std::fs::File,
        name: String,
        path_raw: Option<(Vec<u8>, crate::value::Encoding)>,
        readable: bool,
        writable: bool,
    ) -> Self {
        let inner = IoInner::file(file, name, path_raw, readable, writable);
        RValue {
            header: Header::new(FILE_CLASS, ObjTy::IO),
            kind: ObjKind::io(inner),
            var_table: None,
        }
    }

    pub(super) fn new_time(time: TimeInner) -> Self {
        RValue {
            header: Header::new(TIME_CLASS, ObjTy::TIME),
            kind: ObjKind::time(time),
            var_table: None,
        }
    }

    pub(super) fn new_time_with_class(time: TimeInner, class_id: ClassId) -> Self {
        RValue {
            header: Header::new(class_id, ObjTy::TIME),
            kind: ObjKind::time(time),
            var_table: None,
        }
    }

    pub(super) fn new_range(start: Value, end: Value, exclude_end: bool) -> Self {
        RValue {
            header: Header::new(RANGE_CLASS, ObjTy::RANGE),
            kind: ObjKind::range(start, end, exclude_end),
            var_table: None,
        }
    }

    /// A `Range.allocate`d, not-yet-initialized range (`Range#initialize`
    /// fills it in and rejects a second call).
    pub(super) fn new_range_uninit_with_class(class_id: ClassId) -> Self {
        RValue {
            header: Header::new(class_id, ObjTy::RANGE),
            kind: ObjKind::range_uninit(),
            var_table: None,
        }
    }

    pub(super) fn new_proc(block_data: ProcInner) -> Self {
        RValue {
            header: Header::new(PROC_CLASS, ObjTy::PROC),
            kind: ObjKind::proc(block_data),
            var_table: None,
        }
    }

    pub(super) fn new_method(receiver: Value, func_id: FuncId, owner: ClassId) -> Self {
        RValue {
            header: Header::new(METHOD_CLASS, ObjTy::METHOD),
            kind: ObjKind::method(receiver, func_id, owner),
            var_table: None,
        }
    }

    /// `flags`: [`METHOD_BOUND`] for a Method made by `UnboundMethod#bind`.
    /// CRuby binds a module's method through an iclass of the module
    /// (whether or not the receiver's class includes it), so such a
    /// Method is displayed by its owner alone and is not `==` to the one
    /// `receiver.method(name)` answers. [`METHOD_SUPER`] for one made by
    /// `Method#super_method`, whose class (CRuby's `METHOD::klass`) is
    /// its owner rather than the receiver's class. Kept in the header's
    /// `ty_flags` byte, which is written with the rest of the header:
    /// `bind` is on the path of every call of a wrapped method, and a
    /// field of its own would be one more store there.
    pub(super) fn new_method_named(
        receiver: Value,
        func_id: FuncId,
        owner: ClassId,
        lookup_name: IdentId,
        original_name: IdentId,
        flags: u8,
    ) -> Self {
        let mut header = Header::new(METHOD_CLASS, ObjTy::METHOD);
        header.set_ty_flags(flags);
        RValue {
            header,
            kind: ObjKind::method_named(receiver, func_id, owner, lookup_name, original_name),
            var_table: None,
        }
    }

    /// Whether this exception was made by `allocate` and no `initialize`
    /// has reached `Exception#initialize` since (CRuby's `exc_init`): it
    /// then has no `mesg` / `bt` to dump. Kept in the header's `ty_flags`
    /// byte, so marking it costs no store of its own.
    pub(crate) fn exception_is_uninitialized(&self) -> bool {
        debug_assert_eq!(self.ty(), ObjTy::EXCEPTION);
        self.header.ty_flags() & EXC_UNINITIALIZED != 0
    }

    pub(crate) fn set_exception_uninitialized(&mut self, uninit: bool) {
        debug_assert_eq!(self.ty(), ObjTy::EXCEPTION);
        let flags = self.header.ty_flags() & !EXC_UNINITIALIZED;
        self.header
            .set_ty_flags(flags | if uninit { EXC_UNINITIALIZED } else { 0 });
    }

    /// Whether `Exception#initialize` was given both `receiver:` and
    /// `key:`, and so set the receiver first (`KeyError.new`), where the
    /// VM's own KeyError sets the key first. `Marshal` dumps them in that
    /// order, as CRuby dumps instance variables in the order they were set.
    pub(crate) fn exception_receiver_first(&self) -> bool {
        debug_assert_eq!(self.ty(), ObjTy::EXCEPTION);
        self.header.ty_flags() & EXC_RECEIVER_FIRST != 0
    }

    pub(crate) fn set_exception_receiver_first(&mut self) {
        debug_assert_eq!(self.ty(), ObjTy::EXCEPTION);
        let flags = self.header.ty_flags();
        self.header.set_ty_flags(flags | EXC_RECEIVER_FIRST);
    }

    /// Whether this Method was made by `UnboundMethod#bind` (see
    /// [`Self::new_method_named`]).
    pub(crate) fn method_is_bound(&self) -> bool {
        debug_assert_eq!(self.ty(), ObjTy::METHOD);
        self.header.ty_flags() & METHOD_BOUND != 0
    }

    /// Whether this Method was made by `Method#super_method` (see
    /// [`Self::new_method_named`]).
    pub(crate) fn method_is_super(&self) -> bool {
        debug_assert_eq!(self.ty(), ObjTy::METHOD);
        self.header.ty_flags() & METHOD_SUPER != 0
    }

    pub(super) fn new_method_missing_proxy(
        receiver: Value,
        mm_func_id: FuncId,
        target: IdentId,
        owner: ClassId,
    ) -> Self {
        RValue {
            header: Header::new(METHOD_CLASS, ObjTy::METHOD),
            kind: ObjKind::method_missing_proxy(receiver, mm_func_id, target, owner),
            var_table: None,
        }
    }

    pub(super) fn new_unbound_method(func_id: FuncId, owner: ClassId) -> Self {
        RValue {
            header: Header::new(UMETHOD_CLASS, ObjTy::UMETHOD),
            kind: ObjKind::unbound_method(func_id, owner),
            var_table: None,
        }
    }

    pub(super) fn new_unbound_method_named(
        func_id: FuncId,
        owner: ClassId,
        lookup_name: IdentId,
        original_name: IdentId,
        klass: ClassId,
    ) -> Self {
        RValue {
            header: Header::new(UMETHOD_CLASS, ObjTy::UMETHOD),
            kind: ObjKind::unbound_method_named(func_id, owner, lookup_name, original_name, klass),
            var_table: None,
        }
    }

    pub(super) fn new_unbound_method_missing_proxy(
        mm_func_id: FuncId,
        target: IdentId,
        owner: ClassId,
    ) -> Self {
        RValue {
            header: Header::new(UMETHOD_CLASS, ObjTy::UMETHOD),
            kind: ObjKind::unbound_method_missing_proxy(mm_func_id, target, owner),
            var_table: None,
        }
    }

    pub(super) fn new_thread(class_id: ClassId, inner: ThreadInner) -> Self {
        RValue {
            header: Header::new(class_id, ObjTy::THREAD),
            kind: ObjKind::thread(inner),
            var_table: None,
        }
    }

    pub(super) fn new_fiber(inner: FiberInner) -> Self {
        Self::new_fiber_with_class(inner, FIBER_CLASS)
    }

    pub(super) fn new_fiber_with_class(inner: FiberInner, class_id: ClassId) -> Self {
        RValue {
            header: Header::new(class_id, ObjTy::FIBER),
            kind: ObjKind::fiber(inner),
            var_table: None,
        }
    }

    /// `class_id` is the *receiver* class of `Enumerator.new`, so a Ruby
    /// subclass (`Enumerator::Lazy`) gets an ENUMERATOR-typed RValue of its
    /// own class rather than a plain `Enumerator`. Every inherited native
    /// method (`#each`, `#next`, `#size`, …) therefore keeps working on it.
    pub(super) fn new_enumerator(
        class_id: ClassId,
        obj: Value,
        method: IdentId,
        pc: BytecodePtr,
        args: Vec<Value>,
        kw_args: Option<Hashmap>,
        size: EnumSize,
    ) -> Self {
        RValue {
            header: Header::new(class_id, ObjTy::ENUMERATOR),
            kind: ObjKind::enumerator(obj, method, pc, args, kw_args, size),
            var_table: None,
        }
    }

    /// The RValue `Enumerator.allocate` (and any subclass's) produces:
    /// ENUMERATOR-typed but not yet given a source. See
    /// `EnumeratorInner::initialized`.
    pub(super) fn new_uninit_enumerator(class_id: ClassId) -> Self {
        RValue {
            header: Header::new(class_id, ObjTy::ENUMERATOR),
            kind: ObjKind {
                enumerator: ManuallyDrop::new(Box::new(EnumeratorInner::new_uninit())),
            },
            var_table: None,
        }
    }

    pub(super) fn new_io_buffer(inner: IoBufferInner) -> Self {
        RValue {
            header: Header::new(IO_BUFFER_CLASS, ObjTy::IO_BUFFER),
            kind: ObjKind::io_buffer(inner),
            var_table: None,
        }
    }

    pub(super) fn new_native(class_id: ClassId, inner: Box<dyn NativeData>) -> Self {
        RValue {
            header: Header::new(class_id, ObjTy::NATIVE),
            kind: ObjKind::native(inner),
            var_table: None,
        }
    }

    pub(super) fn new_converter(class_id: ClassId, inner: ConverterInner) -> Self {
        RValue {
            header: Header::new(class_id, ObjTy::CONVERTER),
            kind: ObjKind::converter(inner),
            var_table: None,
        }
    }

    pub(super) fn new_weakmap(class_id: ClassId) -> Self {
        RValue {
            header: Header::new(class_id, ObjTy::WEAKMAP),
            kind: ObjKind::weakmap(WeakMapInner::new()),
            var_table: None,
        }
    }

    /// The payload of an `ObjectSpace::WeakKeyMap`: the same cell as a
    /// weak map, but holding its values strongly.
    pub(super) fn new_weakkeymap(class_id: ClassId) -> Self {
        RValue {
            header: Header::new(class_id, ObjTy::WEAKMAP),
            kind: ObjKind::weakmap(WeakMapInner::new_weak_keys()),
            var_table: None,
        }
    }

    pub(super) fn new_argf(class_id: ClassId, inner: ArgfInner) -> Self {
        RValue {
            header: Header::new(class_id, ObjTy::ARGF),
            kind: ObjKind::argf(inner),
            var_table: None,
        }
    }

    /// GC wrapper for a promoted heap frame (never exposed to Ruby;
    /// the class id is a placeholder — nothing dispatches on it).
    pub(super) fn new_frame(base: *mut u64, len: usize) -> Self {
        RValue {
            header: Header::new(OBJECT_CLASS, ObjTy::FRAME),
            kind: ObjKind::frame(base, len),
            var_table: None,
        }
    }

    pub(super) fn new_arithmetic_sequence(
        begin: Value,
        end: Value,
        step: Value,
        exclude_end: bool,
    ) -> Self {
        RValue {
            header: Header::new(ARITHMETIC_SEQUENCE_CLASS, ObjTy::ARITHMETIC_SEQUENCE),
            kind: ObjKind::arithmetic_sequence(begin, end, step, exclude_end),
            var_table: None,
        }
    }

    pub(super) fn new_binding(outer_lfp: Lfp, call_site_pc: Option<BytecodePtr>) -> Self {
        let outer_lfp = outer_lfp.move_frame_to_heap();
        assert!(!outer_lfp.on_stack());
        RValue {
            header: Header::new(BINDING_CLASS, ObjTy::BINDING),
            kind: ObjKind::binding(outer_lfp, call_site_pc),
            var_table: None,
        }
    }

    pub(crate) fn new_match_data_from_inner(inner: MatchDataInner) -> Self {
        RValue {
            header: Header::new(MATCHDATA_CLASS, ObjTy::MATCHDATA),
            kind: ObjKind::matchdata_from_inner(inner),
            var_table: None,
        }
    }
}

impl RValue {
    pub fn unpack(&self) -> RV<'_> {
        unsafe {
            if let Some(ty) = self.try_ty() {
                match ty {
                    ObjTy::BIGNUM => RV::BigInt(self.as_bignum()),
                    ObjTy::FLOAT => RV::Float(self.as_float()),
                    ObjTy::STRING => RV::String(self.as_rstring()),
                    ObjTy::COMPLEX => RV::Complex(self.as_complex()),
                    ObjTy::RATIONAL => RV::Rational(self.as_rational()),
                    _ => RV::Object(self),
                }
            } else {
                RV::Invalid
            }
        }
    }
}

impl RValue {
    /// This function is only used for system assertion.
    pub(crate) fn eq(store: &Store, lhs: &Self, rhs: &Self) -> bool {
        unsafe {
            match (lhs.ty(), rhs.ty()) {
                (ObjTy::BIGNUM, ObjTy::BIGNUM) => *lhs.kind.bignum == *rhs.kind.bignum,
                (ObjTy::FLOAT, ObjTy::FLOAT) => lhs.as_float() == rhs.as_float(),
                (ObjTy::RATIONAL, ObjTy::RATIONAL) => lhs.as_rational() == rhs.as_rational(),
                (ObjTy::COMPLEX, ObjTy::COMPLEX) => {
                    lhs.as_complex().re() == rhs.as_complex().re()
                        && lhs.as_complex().im() == rhs.as_complex().im()
                }
                // Bytes only, deliberately: the value this is compared
                // against was rebuilt by evaluating CRuby's printed
                // output, which carries no encoding, so every oracle
                // string arrives as UTF-8 however it was produced.
                // `RStringInner`'s own `PartialEq` is Ruby's `#eql?` and
                // does read the encoding (#1569); using it here would
                // fail every assertion over a BINARY result.
                (ObjTy::STRING, ObjTy::STRING) => {
                    lhs.as_rstring().as_bytes() == rhs.as_rstring().as_bytes()
                }
                (ObjTy::ARRAY, ObjTy::ARRAY) => {
                    let lhs = lhs.as_array();
                    let rhs = rhs.as_array();
                    lhs.len() == rhs.len()
                        && lhs
                            .iter()
                            .zip(rhs.iter())
                            .all(|(lhs, rhs)| Value::test_eq(store, *lhs, *rhs))
                }
                (ObjTy::RANGE, ObjTy::RANGE) => {
                    // Compare the endpoints structurally: a heap Float
                    // endpoint (e.g. Infinity, which no flonum encodes)
                    // must match by value, not by object identity.
                    let l = lhs.as_range();
                    let r = rhs.as_range();
                    Value::test_eq(store, l.start(), r.start())
                        && Value::test_eq(store, l.end(), r.end())
                        && l.exclude_end() == r.exclude_end()
                }
                (ObjTy::HASH, ObjTy::HASH) => {
                    let lhs = lhs.as_hashmap();
                    let rhs = rhs.as_hashmap();
                    lhs.len() == rhs.len()
                        && lhs.iter().zip(rhs.iter()).all(|(lhs, rhs)| {
                            Value::test_eq(store, lhs.0, rhs.0)
                                && Value::test_eq(store, lhs.1, rhs.1)
                        })
                }
                _ => false,
            }
        }
    }
}

impl RValue {
    fn as_object(&self) -> &[Option<value::Value>; OBJECT_INLINE_IVAR] {
        assert!(self.ty() == ObjTy::OBJECT);
        // SAFETY: Union field access is safe because we've verified ty() == ObjTy::OBJECT,
        // ensuring the object variant is the active union member.
        unsafe { &self.kind.object }
    }

    fn as_object_mut(&mut self) -> &mut [Option<value::Value>; OBJECT_INLINE_IVAR] {
        assert!(self.ty() == ObjTy::OBJECT);
        // SAFETY: Union field access is safe because we've verified ty() == ObjTy::OBJECT,
        // ensuring the object variant is the active union member.
        unsafe { &mut self.kind.object }
    }

    pub(super) unsafe fn as_module(&self) -> &ModuleInner {
        // SAFETY: Caller must ensure this RValue contains a MODULE or CLASS type.
        // Accessing the class union field is valid only when the type matches.
        unsafe { &self.kind.class }
    }

    pub(super) unsafe fn as_module_mut(&mut self) -> &mut ModuleInner {
        // SAFETY: Caller must ensure this RValue contains a MODULE or CLASS type.
        // Accessing the class union field is valid only when the type matches.
        unsafe { &mut self.kind.class }
    }

    unsafe fn as_class_id(&self) -> ClassId {
        // SAFETY: Caller must ensure this is a MODULE or CLASS. We delegate to as_module()
        // which accesses the class union field.
        unsafe { self.as_module().id() }
    }

    pub(super) unsafe fn as_float(&self) -> f64 {
        // SAFETY: Caller must ensure this RValue contains a FLOAT type.
        // Accessing the float union field is valid only when the type is FLOAT.
        unsafe { self.kind.float }
    }

    ///
    /// The Bignum as a `&BigInt`. An inline value (see [`BignumInner`]) is
    /// converted to the `Big` form in place, through the shared reference:
    /// the object heap is mutated through `Value` handles everywhere, every
    /// access runs under the GVL, and the conversion happens at most once
    /// per object and preserves its value, so no other reference observes
    /// a change of meaning.
    ///
    pub(super) unsafe fn as_bignum(&self) -> &BigInt {
        // SAFETY: Caller must ensure this RValue contains a BIGNUM type.
        // Accessing the bignum union field is valid only when the type is BIGNUM.
        unsafe {
            let inner: *mut BignumInner = &raw const *self.kind.bignum as *mut BignumInner;
            (*inner).materialize()
        }
    }

    /// The Bignum as an `i128`, when it fits one (never allocates).
    pub(super) unsafe fn bignum_as_i128(&self) -> Option<i128> {
        // SAFETY: Caller must ensure this RValue contains a BIGNUM type.
        unsafe { self.kind.bignum.as_i128() }
    }

    pub(super) unsafe fn as_complex(&self) -> &ComplexInner {
        // SAFETY: Caller must ensure this RValue contains a COMPLEX type.
        unsafe { &self.kind.complex }
    }

    pub(super) unsafe fn as_rational(&self) -> &RationalInner {
        // SAFETY: Caller must ensure this RValue contains a RATIONAL type.
        unsafe { &self.kind.rational }
    }

    pub(super) unsafe fn as_rstring(&self) -> &RStringInner {
        // SAFETY: Caller must ensure this RValue contains a STRING type.
        // Accessing the string union field is valid only when the type is STRING.
        unsafe { &self.kind.string }
    }

    pub(super) unsafe fn as_rstring_mut(&mut self) -> &mut RStringInner {
        // SAFETY: Caller must ensure this RValue contains a STRING type.
        // Accessing the string union field is valid only when the type is STRING.
        unsafe { &mut self.kind.string }
    }

    pub(super) unsafe fn as_str(&self) -> Option<&str> {
        // SAFETY: Caller must ensure this RValue contains a STRING type.
        // Returns None if the string contains invalid UTF-8.
        unsafe { self.kind.string.check_utf8().ok() }
    }

    /*pub(crate) fn as_string_mut(&mut self) -> &mut InnerVec {
        unsafe { &mut *self.kind.bytes }
    }*/

    pub(crate) unsafe fn as_array(&self) -> &ArrayInner {
        unsafe { &self.kind.array }
    }

    pub(super) unsafe fn as_array_mut(&mut self) -> &mut ArrayInner {
        unsafe { &mut self.kind.array }
    }

    pub(super) unsafe fn as_range(&self) -> &RangeInner {
        unsafe { &self.kind.range }
    }

    pub(super) unsafe fn as_range_mut(&mut self) -> &mut RangeInner {
        unsafe { &mut self.kind.range }
    }

    pub(super) unsafe fn as_exception(&self) -> &ExceptionInner {
        unsafe { &self.kind.exception }
    }

    pub(super) unsafe fn as_exception_mut(&mut self) -> &mut ExceptionInner {
        unsafe { &mut self.kind.exception }
    }

    pub(super) unsafe fn as_matchdata(&self) -> &MatchDataInner {
        unsafe { &self.kind.matchdata }
    }

    pub(crate) unsafe fn as_hashmap(&self) -> HashRef<'_> {
        unsafe { HashRef::from_rvalue(self) }
    }

    pub(crate) unsafe fn as_struct_inner(&self) -> &StructInner {
        unsafe { &self.kind.struct_inner }
    }

    pub(crate) unsafe fn as_struct_inner_mut(&mut self) -> &mut StructInner {
        unsafe { &mut self.kind.struct_inner }
    }

    pub(super) unsafe fn as_hashmap_mut(&mut self) -> HashRefMut<'_> {
        unsafe { HashRefMut::from_rvalue(self) }
    }

    pub(super) unsafe fn as_regex(&self) -> &RegexpInner {
        unsafe { &self.kind.regexp }
    }

    pub(super) unsafe fn as_regex_mut(&mut self) -> &mut RegexpInner {
        unsafe { &mut self.kind.regexp }
    }

    pub(super) unsafe fn as_io(&self) -> &IoInner {
        unsafe { &self.kind.io }
    }

    pub(super) unsafe fn as_io_mut(&mut self) -> &mut IoInner {
        unsafe { &mut self.kind.io }
    }

    pub(super) unsafe fn as_proc(&self) -> &ProcInner {
        unsafe { &self.kind.proc }
    }

    pub(super) unsafe fn as_proc_mut(&mut self) -> &mut ProcInner {
        unsafe { &mut self.kind.proc }
    }

    pub(crate) fn as_time(&self) -> &TimeInner {
        unsafe { &self.kind.time }
    }

    pub(crate) fn as_time_mut(&mut self) -> &mut TimeInner {
        unsafe { &mut self.kind.time }
    }

    pub(crate) fn as_method(&self) -> &MethodInner {
        assert_eq!(self.ty(), ObjTy::METHOD);
        unsafe { &self.kind.method }
    }

    pub(crate) fn as_umethod(&self) -> &UMethodInner {
        assert_eq!(self.ty(), ObjTy::UMETHOD);
        unsafe { &self.kind.umethod }
    }

    /// See `MethodInner::owner_nth`.
    pub(crate) fn set_method_owner_nth(&mut self, nth: u32) {
        assert_eq!(self.ty(), ObjTy::METHOD);
        // SAFETY: the kind is the one the type says, checked above.
        unsafe { (*self.kind.method).set_owner_nth(nth) }
    }

    /// See `UMethodInner::owner_nth`.
    pub(crate) fn set_umethod_owner_nth(&mut self, nth: u32) {
        assert_eq!(self.ty(), ObjTy::UMETHOD);
        // SAFETY: as above.
        unsafe { (*self.kind.umethod).set_owner_nth(nth) }
    }

    pub(super) unsafe fn as_thread(&self) -> &ThreadInner {
        assert_eq!(self.ty(), ObjTy::THREAD);
        unsafe { &self.kind.thread }
    }

    pub(super) unsafe fn as_thread_mut(&mut self) -> &mut ThreadInner {
        assert_eq!(self.ty(), ObjTy::THREAD);
        unsafe { &mut self.kind.thread }
    }

    pub(super) unsafe fn as_fiber(&self) -> &FiberInner {
        assert_eq!(self.ty(), ObjTy::FIBER);
        unsafe { &self.kind.fiber }
    }

    pub(super) unsafe fn as_fiber_mut(&mut self) -> &mut FiberInner {
        assert_eq!(self.ty(), ObjTy::FIBER);
        unsafe { &mut self.kind.fiber }
    }

    pub(super) unsafe fn as_enumerator(&self) -> &EnumeratorInner {
        unsafe { &self.kind.enumerator }
    }

    pub(super) unsafe fn as_enumerator_mut(&mut self) -> &mut EnumeratorInner {
        unsafe { &mut self.kind.enumerator }
    }

    pub(super) fn as_io_buffer(&self) -> &IoBufferInner {
        assert_eq!(self.ty(), ObjTy::IO_BUFFER);
        // SAFETY: type checked above.
        unsafe { &self.kind.io_buffer }
    }

    pub(super) fn as_io_buffer_mut(&mut self) -> &mut IoBufferInner {
        assert_eq!(self.ty(), ObjTy::IO_BUFFER);
        // SAFETY: type checked above.
        unsafe { &mut self.kind.io_buffer }
    }

    pub(crate) fn as_converter(&self) -> &ConverterInner {
        assert_eq!(self.ty(), ObjTy::CONVERTER);
        // SAFETY: the type check above pins the live union field.
        unsafe { &self.kind.converter }
    }

    pub(crate) fn as_converter_mut(&mut self) -> &mut ConverterInner {
        assert_eq!(self.ty(), ObjTy::CONVERTER);
        // SAFETY: as `as_converter`.
        unsafe { &mut self.kind.converter }
    }

    pub(crate) fn as_weakmap(&self) -> &WeakMapInner {
        assert_eq!(self.ty(), ObjTy::WEAKMAP);
        // SAFETY: the tag says this union field is the live one.
        unsafe { &self.kind.weakmap }
    }

    pub(crate) fn as_weakmap_mut(&mut self) -> &mut WeakMapInner {
        assert_eq!(self.ty(), ObjTy::WEAKMAP);
        // SAFETY: as `as_weakmap`.
        unsafe { &mut self.kind.weakmap }
    }

    pub(super) fn as_argf(&self) -> &ArgfInner {
        assert_eq!(self.ty(), ObjTy::ARGF);
        // SAFETY: type checked above.
        unsafe { &self.kind.argf }
    }

    pub(super) fn as_argf_mut(&mut self) -> &mut ArgfInner {
        assert_eq!(self.ty(), ObjTy::ARGF);
        // SAFETY: type checked above.
        unsafe { &mut self.kind.argf }
    }

    pub(crate) fn as_native(&self) -> &dyn NativeData {
        assert_eq!(self.ty(), ObjTy::NATIVE);
        // SAFETY: type checked above.
        unsafe { &**self.kind.native }
    }

    pub(crate) fn as_native_mut(&mut self) -> &mut dyn NativeData {
        assert_eq!(self.ty(), ObjTy::NATIVE);
        // SAFETY: type checked above.
        unsafe { &mut **self.kind.native }
    }

    /// Replace the native payload, dropping the old one (a copy made by
    /// `Object#dup` carries an `EmptyNative` until its constructor fills
    /// it in).
    pub(crate) fn replace_native(&mut self, inner: Box<dyn NativeData>) {
        assert_eq!(self.ty(), ObjTy::NATIVE);
        // SAFETY: type checked above; the old box is dropped exactly once.
        unsafe {
            ManuallyDrop::drop(&mut self.kind.native);
            self.kind.native = ManuallyDrop::new(inner);
        }
    }

    pub(super) unsafe fn as_arithmetic_sequence(&self) -> &ArithmeticSequenceInner {
        unsafe { &self.kind.arithmetic_sequence }
    }

    pub(super) unsafe fn as_arithmetic_sequence_mut(&mut self) -> &mut ArithmeticSequenceInner {
        unsafe { &mut self.kind.arithmetic_sequence }
    }

    pub(super) unsafe fn as_binding(&self) -> &BindingInner {
        unsafe { &self.kind.binding }
    }

    pub(super) unsafe fn as_binding_mut(&mut self) -> &mut BindingInner {
        unsafe { &mut self.kind.binding }
    }

    pub(super) unsafe fn as_match_data(&self) -> &MatchDataInner {
        unsafe { &self.kind.matchdata }
    }

    pub(super) unsafe fn as_match_data_mut(&mut self) -> &mut MatchDataInner {
        unsafe { &mut self.kind.matchdata }
    }
}

impl RValue {
    /// Pack `self` into `Value`(64-bit data representation).
    ///
    /// This method consumes `self` and allocates it on the heap, returning `Value`,
    /// a wrapped raw pointer.
    pub(crate) fn pack(self) -> Value {
        #[cfg(feature = "prof")]
        crate::prof::on_object_alloc(self.class());
        let ptr = alloc::ALLOC.with(|alloc| {
            let mut alloc = alloc.borrow_mut();
            let ptr = alloc.alloc(self);
            alloc.trace_alloc(ptr);
            ptr
        });
        Value::from_ptr(ptr)
    }
}

#[derive(Clone, Copy)]
#[repr(C)]
union Header {
    meta: Metadata,
    next: Option<std::ptr::NonNull<RValue>>,
}

#[derive(Debug, Clone, Copy)]
#[repr(C)]
struct Metadata {
    flag: u16,
    ty: Option<ObjTy>,
    /// Per-`ObjTy` metadata byte. Zero for most types; a HASH object
    /// keeps its small-hash representation bits here (see
    /// `hash::HashFlags`), which frees the whole 48-byte payload for
    /// three inline key-value pairs. All JIT type checks read `ty` with
    /// 1-byte loads (x86-64 `cmpb`, aarch64 `ldrb`), so this byte may
    /// hold arbitrary values. Copies sanitize the bits according to ty.
    ty_flags: u8,
    class: Option<ClassId>,
}

/// The types whose payload is plain words: nothing to drop, so the sweep
/// releases such a cell (when it has no ivar table) without a call
/// (`RValue::owns_memory`). A type belongs here only if the assertions
/// below hold for its payload; leaving one out is always correct, it
/// goes through `RValue::release_owned`.
const PLAIN_TYPES: [ObjTy; 7] = [
    ObjTy::OBJECT,
    ObjTy::FLOAT,
    ObjTy::RANGE,
    ObjTy::PROC,
    ObjTy::METHOD,
    ObjTy::UMETHOD,
    ObjTy::COMPLEX,
];

/// [`PLAIN_TYPES`] as a bit per `ObjTy` value.
const PLAIN_TYPE_MASK: u64 = {
    let mut mask = 0;
    let mut i = 0;
    while i < PLAIN_TYPES.len() {
        let ty = PLAIN_TYPES[i].0.get();
        assert!(ty < 64);
        mask |= 1 << ty;
        i += 1;
    }
    mask
};

const _: () = {
    assert!(!std::mem::needs_drop::<[Option<Value>; OBJECT_INLINE_IVAR]>());
    assert!(!std::mem::needs_drop::<f64>());
    assert!(!std::mem::needs_drop::<RangeInner>());
    assert!(!std::mem::needs_drop::<ProcInner>());
    assert!(!std::mem::needs_drop::<MethodInner>());
    assert!(!std::mem::needs_drop::<UMethodInner>());
    assert!(!std::mem::needs_drop::<ComplexInner>());
    // `Header::bits`, and how `RValue::release` reads it.
    assert!(std::mem::offset_of!(Metadata, ty_flags) == 3);
    assert!(std::mem::align_of::<RValue>() >= 2);
    assert!(std::mem::size_of::<Metadata>() == 8);
    assert!(std::mem::size_of::<Header>() == 8);
    assert!(std::mem::offset_of!(Metadata, flag) == 0);
};

// The C API layer's `rb_type` reads a cell's kind straight from this
// header (`monoruby_capi/include/ruby/ruby.h`, `RB_MONORUBY_CELL_*`).
const _: () = {
    assert!(std::mem::offset_of!(RValue, header) == 0);
    assert!(std::mem::offset_of!(Metadata, ty) == 2);
    assert!(ObjTy::BIGNUM.0.get() == 4);
    assert!(ObjTy::FLOAT.0.get() == 5);
    assert!(ObjTy::STRING.0.get() == 6);
    assert!(ObjTy::ARRAY.0.get() == 8);
    assert!(ObjTy::PROC.0.get() == 11);
    assert!(ObjTy::HASH.0.get() == 12);
    assert!(ObjTy::REGEXP.0.get() == 13);
    assert!(ObjTy::MATCHDATA.0.get() == 22);
};

impl Header {
    fn new(class: ClassId, ty: ObjTy) -> Self {
        match class {
            TRUE_CLASS | FALSE_CLASS | NIL_CLASS | SYMBOL_CLASS => {
                panic!("Invalid class for Header. class_id: {class:?}, ty: {ty:?}");
            }
            _ => {}
        }
        Header {
            meta: Metadata {
                flag: 1,
                ty: Some(ty),
                ty_flags: 0,
                class: Some(class),
            },
        }
    }

    /// The per-`ObjTy` metadata byte (see `Metadata::ty_flags`).
    fn ty_flags(&self) -> u8 {
        unsafe { self.meta.ty_flags }
    }

    fn set_ty_flags(&mut self, flags: u8) {
        self.meta.ty_flags = flags;
    }

    fn is_live(&self) -> bool {
        unsafe { self.meta.flag & 0b1 == 1 && self.meta.ty.is_some() }
    }

    /// The header as one word, for the sweep ([`RValue::release`]).
    #[inline(always)]
    fn bits(&self) -> u64 {
        // SAFETY: both fields of the union are eight initialized bytes
        // (`Metadata` has no padding, asserted below).
        unsafe { std::mem::transmute::<Header, u64>(*self) }
    }

    /// A copy of this header for a newborn object (`#dup` / `#clone` /
    /// literal instantiation): the generational-GC state — age (bits
    /// 8..13), OLD, WB_ARMED — and the finalizer and object-id bits are
    /// reset so the copy starts
    /// young and unbarriered, instead of inheriting the source's GC
    /// state without being registered in the page-side `old_bits` /
    /// remembered-set bookkeeping (issue #977). LIVE, WB_UNPROTECTED,
    /// and the frozen/chilled family survive; `dup` clears the latter
    /// itself.
    fn newborn(&self) -> Header {
        let mut header = *self;
        unsafe { header.meta.flag &= NEWBORN_FLAG_MASK };
        if header.ty() == ObjTy::STRING {
            header.set_ty_flags(header.ty_flags() & !FSTR_BIT);
        }
        header
    }

    /// The `ty_flags` of a copy (`dup` / `clone`) of an object of type
    /// *ty*, whose header `self` is a copy of. A Hash keeps its
    /// representation bits but not the source's ruby2_keywords flag or
    /// live iteration count; a copy of a temporarily locked String is not
    /// locked, and does not have the lock's chilled bit (see `STR_TMPLOCK`).
    fn sanitize_copied_ty_flags(&mut self, ty: Option<ObjTy>) {
        if matches!(ty, Some(ObjTy::STRING | ObjTy::ARRAY)) {
            self.set_ty_flags(self.ty_flags() & !SHARED_ROOT);
        }
        match ty {
            Some(ObjTy::HASH) => self.set_ty_flags(hash::sanitize_dup_flags(self.ty_flags())),
            Some(ObjTy::STRING) if self.ty_flags() & STR_TMPLOCK != 0 => {
                self.clear_chilled();
                self.set_ty_flags(self.ty_flags() & !STR_TMPLOCK);
            }
            _ => {}
        }
    }

    fn is_frozen(&self) -> bool {
        unsafe { self.meta.flag & 0b10 != 0 }
    }

    fn is_plainly_mutable(&self) -> bool {
        unsafe { self.meta.flag & (0b10 | MUTATION_CHECK) == 0 }
    }

    fn set_frozen(&mut self) {
        unsafe { self.meta.flag |= 0b10 }
    }

    fn clear_frozen(&mut self) {
        unsafe { self.meta.flag &= !0b10 }
        if self.ty() == ObjTy::STRING {
            self.set_ty_flags(self.ty_flags() & !FSTR_BIT);
        }
    }

    /// A String the interpreter shares by content or by owner — CRuby's
    /// `RSTRING_FSTR`: a frozen literal (`"lit".freeze`, `-str`, a
    /// `# frozen_string_literal: true` literal), a `Symbol#name`, a
    /// `Module#name`, and the frozen copy a Hash makes of an unfrozen
    /// String key. It is frozen, and — unlike any other frozen String,
    /// which gets a frozen one — it cannot be given a singleton class
    /// (`rb_singleton_class`: "can't define singleton").
    ///
    /// Both newborn paths clear membership even if the copy stays frozen.
    fn is_fstr(&self) -> bool {
        self.is_frozen() && self.ty() == ObjTy::STRING && self.ty_flags() & FSTR_BIT != 0
    }

    fn set_fstr(&mut self) {
        debug_assert_eq!(self.ty(), ObjTy::STRING);
        self.set_frozen();
        self.set_ty_flags(self.ty_flags() | FSTR_BIT);
    }

    /// A "chilled" string behaves like a mutable String but emits a
    /// deprecation warning (gated by `Warning[:deprecated]`) the first time
    /// it is mutated. monoruby produces chilled strings from `Symbol#to_s`
    /// and from source string literals in files without a
    /// `frozen_string_literal` pragma (ty_flags bit 3 marks the latter kind, whose
    /// warning wording differs). The flags are cleared on first mutation so
    /// the warning fires at most once per string. Only Strings are chilled.
    ///
    fn is_chilled(&self) -> bool {
        unsafe { self.meta.flag & MUTATION_CHECK != 0 }
    }

    fn set_chilled(&mut self) {
        debug_assert_eq!(self.ty(), ObjTy::STRING);
        unsafe { self.meta.flag |= MUTATION_CHECK }
    }

    fn clear_chilled(&mut self) {
        if self.ty() == ObjTy::STRING {
            unsafe { self.meta.flag &= !MUTATION_CHECK }
            self.set_ty_flags(self.ty_flags() & !CHILLED_LITERAL_BIT);
        }
    }

    fn is_chilled_literal(&self) -> bool {
        self.ty() == ObjTy::STRING && self.ty_flags() & CHILLED_LITERAL_BIT != 0
    }

    fn set_chilled_literal(&mut self) {
        self.set_chilled();
        self.set_ty_flags(self.ty_flags() | CHILLED_LITERAL_BIT);
    }

    // --- Generational GC flags (flag bits 3, 4, 6) ---
    //
    // bit3 `0b000_1000` = OLD            (promoted to old generation)
    // bit4 `0b001_0000` = WB_UNPROTECTED (shady; never promoted)
    // bits 5 and 7 are free. Remembered membership is OLD && !WB_ARMED.
    // bit6 `0b100_0000` = WB_ARMED       (see `is_wb_armed`)
    //
    // A freshly allocated object has `flag == 1`, so all these bits
    // start clear (young, barrier-untracked). See `doc/gc.md`.

    #[allow(dead_code)]
    fn is_old(&self) -> bool {
        unsafe { self.meta.flag & 0b0_1000 != 0 }
    }

    #[allow(dead_code)]
    fn set_old(&mut self) {
        unsafe { self.meta.flag |= 0b0_1000 }
    }

    #[allow(dead_code)]
    fn clear_old(&mut self) {
        unsafe { self.meta.flag &= !0b0_1000 }
    }

    #[allow(dead_code)]
    fn is_wb_unprotected(&self) -> bool {
        unsafe { self.meta.flag & 0b1_0000 != 0 }
    }

    #[allow(dead_code)]
    fn set_wb_unprotected(&mut self) {
        unsafe { self.meta.flag |= 0b1_0000 }
    }

    ///
    /// Generational GC write-barrier "armed" flag (bit 6, WB_ARMED): set
    /// iff the object is old and *not* in the remembered set, i.e. a
    /// young store to it must take the barrier slow path. Testing this
    /// single bit is what makes the JIT/Rust barrier fast path one
    /// instruction — young objects and already-remembered old objects
    /// both have it clear. There is no separate REMEMBERED bit:
    /// membership in the remembered set is `OLD && !WB_ARMED` (the set
    /// itself lives in `Allocator::remembered`), so `arm_barrier` /
    /// `enter_remembered` are single-bit flips of this flag. See
    /// `doc/gc.md`.
    ///
    fn is_wb_armed(&self) -> bool {
        unsafe { self.meta.flag & 0b100_0000 != 0 }
    }

    /// Old, not remembered: arm the barrier (set WB_ARMED). Also used to
    /// re-arm when the object is dropped from the remembered set.
    fn arm_barrier(&mut self) {
        unsafe { self.meta.flag |= 0b100_0000 }
    }

    /// Recorded in the remembered set: disarm the barrier (clear
    /// WB_ARMED; an old object with WB_ARMED clear *is* "remembered").
    /// The clear is not always a no-op: an old object demoted by a major
    /// GC keeps a stale WB_ARMED until re-promotion passes through here.
    fn enter_remembered(&mut self) {
        unsafe { self.meta.flag &= !0b100_0000 }
    }

    /// Generational GC age (number of collections survived), stored in
    /// bits 8..13 of `flag` (the byte next to `ty` belongs to the
    /// per-type metadata, `Metadata::ty_flags`; bits 14 and 15 are
    /// `OBJECT_ID_BIT` and `FINALIZER_BIT`). The low byte holds the
    /// live/frozen/chilled/OLD/WB_ARMED flags and is read by the write
    /// barrier; the age is untouched by those byte-wide flag tests. It
    /// saturates at `AGE_MAX`.
    fn age(&self) -> u8 {
        unsafe { ((self.meta.flag & !AGE_BYTE_FLAGS) >> 8) as u8 }
    }

    fn set_age(&mut self, age: u8) {
        let age = age.min(AGE_MAX) as u16;
        unsafe { self.meta.flag = (self.meta.flag & (0x00ff | AGE_BYTE_FLAGS)) | (age << 8) }
    }

    /// The object has been given an `object_id` (`OBJECT_ID_BIT`).
    fn has_object_id(&self) -> bool {
        unsafe { self.meta.flag & OBJECT_ID_BIT != 0 }
    }

    fn set_has_object_id(&mut self) {
        unsafe { self.meta.flag |= OBJECT_ID_BIT }
    }

    /// The object has an entry in the finalizer table (`FINALIZER_BIT`).
    fn has_finalizer(&self) -> bool {
        unsafe { self.meta.flag & FINALIZER_BIT != 0 }
    }

    fn set_has_finalizer(&mut self, on: bool) {
        unsafe {
            if on {
                self.meta.flag |= FINALIZER_BIT
            } else {
                self.meta.flag &= !FINALIZER_BIT
            }
        }
    }

    fn class(&self) -> ClassId {
        assert!(self.is_live(), "dead RVALUE. {:?}", unsafe { self.meta });
        unsafe { self.meta.class.unwrap() }
    }

    fn ty(&self) -> ObjTy {
        unsafe { self.meta.ty.unwrap() }
    }

    fn change_class(&mut self, class: ClassId) {
        self.meta.class = Some(class);
    }
}

#[cfg(test)]
mod header_flag_tests {
    use super::*;

    fn string_header() -> Header {
        Header::new(STRING_CLASS, ObjTy::STRING)
    }

    #[test]
    fn string_flags_and_jit_masks_agree() {
        let mut h = string_header();
        h.set_fstr();
        h.set_old();
        h.set_age(AGE_MAX);
        assert_eq!(h.ty_flags(), 1 << 2);
        assert_eq!(h.bits() as u32 & PROCESS_FSTRING_MASK, PROCESS_FSTRING_MASK);
        let copy = h.newborn();
        assert_eq!(copy.bits(), h.bits() & NEWBORN_LITERAL_MASK);
        assert!(copy.is_frozen());
        assert!(!copy.is_fstr());
        h.clear_frozen();
        h.set_frozen();
        assert!(!h.is_fstr());

        let mut literal = string_header();
        literal.set_chilled_literal();
        assert_eq!(literal.ty_flags(), 1 << 3);
        assert!(!literal.is_plainly_mutable());
        assert_eq!(literal.newborn().bits(), literal.bits() & NEWBORN_LITERAL_MASK);
        literal.clear_chilled();
        assert!(literal.is_plainly_mutable());
    }

    #[test]
    fn string_flags_do_not_alias_hash_metadata() {
        let mut h = Header::new(HASH_CLASS, ObjTy::HASH);
        // Boxed representation and ruby2_keywords overlap both String bits.
        h.set_ty_flags(0x0f);
        h.set_frozen();
        assert!(!h.is_fstr());
        assert!(!h.is_chilled_literal());
        assert_eq!(h.newborn().ty_flags(), 0x0f);
        h.clear_frozen();
        h.clear_chilled();
        assert_eq!(h.ty_flags(), 0x0f);
        h.sanitize_copied_ty_flags(Some(ObjTy::HASH));
        assert_eq!(h.ty_flags(), 7);
    }

    #[test]
    fn chilled_literal_survives_aging() {
        let mut h = string_header();
        h.set_chilled_literal();
        assert_eq!(h.age(), 0, "a fresh chilled literal must be age 0");
        for age in 1..=3 {
            h.set_age(age);
            assert!(h.is_chilled(), "aging cleared the chilled bit");
            assert!(h.is_chilled_literal(), "aging cleared the literal bit");
            assert_eq!(h.age(), age);
        }
    }

    #[test]
    fn clear_chilled_keeps_the_age() {
        let mut h = string_header();
        h.set_chilled_literal();
        h.set_age(3);
        h.clear_chilled();
        assert!(!h.is_chilled());
        assert!(!h.is_chilled_literal());
        assert_eq!(h.age(), 3, "clear_chilled corrupted the age counter");
    }

    // #2641: the finalizer bit shares the high byte with the age counter;
    // neither may disturb the other, and a copy starts without the bit.
    #[test]
    fn finalizer_bit_and_age_are_independent() {
        let mut h = string_header();
        h.set_has_finalizer(true);
        assert_eq!(h.age(), 0, "the finalizer bit read as an age");
        for age in [1, 3, AGE_MAX, 200, u8::MAX] {
            h.set_age(age);
            assert!(h.has_finalizer(), "aging cleared the finalizer bit");
            assert_eq!(h.age(), age.min(AGE_MAX));
        }
        assert!(!h.newborn().has_finalizer(), "a copy inherited the bit");
        h.set_has_finalizer(false);
        assert!(!h.has_finalizer());
        assert_eq!(h.age(), AGE_MAX, "clearing the bit changed the age");
        h.set_age(u8::MAX);
        assert!(!h.has_finalizer(), "a saturated age set the finalizer bit");
    }

    // #3061: so does the object-id bit, next to both.
    #[test]
    fn object_id_bit_age_and_finalizer_bit_are_independent() {
        let mut h = string_header();
        assert!(!h.has_object_id());
        h.set_has_object_id();
        assert_eq!(h.age(), 0, "the object-id bit read as an age");
        assert!(!h.has_finalizer());
        for age in [1, 3, AGE_MAX, 200, u8::MAX] {
            h.set_age(age);
            assert!(h.has_object_id(), "aging cleared the object-id bit");
            assert_eq!(h.age(), age.min(AGE_MAX));
        }
        h.set_has_finalizer(true);
        h.set_has_finalizer(false);
        assert!(h.has_object_id());
        assert!(!h.newborn().has_object_id(), "a copy inherited the bit");
        let mut h = string_header();
        h.set_age(u8::MAX);
        assert!(!h.has_object_id(), "a saturated age set the object-id bit");
    }

    // A `Symbol#to_s` chilled string (chilled, not literal-born) must not
    // turn into a "literal" one merely by surviving collections.
    #[test]
    fn aged_symbol_to_s_string_is_not_literal() {
        let mut h = string_header();
        h.set_chilled();
        for age in [1, 3] {
            h.set_age(age);
            assert!(h.is_chilled());
            assert!(!h.is_chilled_literal(), "odd age misread as literal-born");
        }
    }

    // Issue #977: a header copied for a newborn (`dup` / `clone` /
    // literal instantiation) must not inherit the source's GC state.
    #[test]
    fn newborn_resets_gc_state_and_keeps_the_rest() {
        let mut h = string_header();
        h.set_frozen();
        h.set_chilled_literal();
        h.set_old();
        h.enter_remembered();
        h.set_age(3);
        let n = h.newborn();
        assert_eq!(n.age(), 0, "newborn inherited the age counter");
        assert!(!n.is_old(), "newborn inherited the OLD bit");
        assert!(!n.is_wb_armed(), "newborn inherited WB_ARMED");
        assert!(n.is_live());
        assert!(n.is_frozen(), "newborn dropped the frozen bit");
        assert!(n.is_chilled(), "newborn dropped the chilled bit");
        assert!(n.is_chilled_literal(), "newborn dropped the literal bit");

        let mut h = string_header();
        h.set_old();
        h.arm_barrier();
        let n = h.newborn();
        assert!(!n.is_wb_armed(), "newborn born with the barrier armed");
    }

    // "In the remembered set" has no bit of its own: for an old object it
    // is exactly `!WB_ARMED`, and `arm_barrier` / `enter_remembered` are
    // single-bit flips of WB_ARMED.
    #[test]
    fn armed_and_remembered_are_one_bit() {
        let mut h = string_header();
        h.set_old();
        h.arm_barrier();
        assert!(h.is_wb_armed(), "promotion with no young child must arm");
        h.enter_remembered();
        assert!(!h.is_wb_armed(), "entering the set must disarm");
        h.arm_barrier();
        assert!(h.is_wb_armed(), "re-arming after set self-clean failed");
        assert!(h.is_old(), "barrier flips must not touch OLD");
        assert_eq!(h.age(), 0, "barrier flips must not touch the age");
    }
}

#[cfg(test)]
mod release_tests {
    use super::*;
    use crate::alloc::GCBox;

    /// Release *rv* as the sweep does a dead cell, and answer whether it
    /// took the path without a call (nothing to drop). Checks on the way
    /// that the cell reads as free afterwards, whatever its header then
    /// holds: zero, or the link to the next free cell.
    fn sweep(mut rv: RValue) -> bool {
        let plain = rv.var_table.is_none() && !rv.owns_memory(rv.header.bits());
        assert!(rv.release(), "an object must count as freed");
        // The sweep's part: the header becomes the free list's link.
        rv.set_next_none();
        assert!(!rv.release(), "a free cell is not freed twice");
        assert!(!rv.release_owned());
        let mut other = RValue::new_invalid();
        rv.set_next(&mut other);
        assert!(!rv.release(), "a linked free cell is not freed twice");
        assert!(!rv.release_owned());
        plain
    }

    const BIG: usize = 8 << 20;

    /// Build a cell owning a buffer of at least `BIG` bytes, release it,
    /// and check that the buffer went back to the allocator. The bytes
    /// are counted per thread (`alloc::thread_malloc_net`), so what the
    /// other tests of this process allocate meanwhile does not show.
    fn sweep_big(make: impl FnOnce() -> RValue) {
        let before = crate::alloc::thread_malloc_net();
        let rv = make();
        let held = crate::alloc::thread_malloc_net();
        assert!(
            held - before >= BIG as isize,
            "the cell owns {}",
            held - before
        );
        assert!(!sweep(rv), "a cell owning {BIG} bytes took the plain path");
        let left = crate::alloc::thread_malloc_net();
        assert_eq!(left, before, "{} bytes leaked", left - before);
    }

    #[test]
    fn cells_owning_nothing_are_released_in_place() {
        let v = Value::integer(1);
        assert!(sweep(RValue::new_object(OBJECT_CLASS)));
        assert!(sweep(RValue::new_float(1.0e300)));
        assert!(sweep(RValue::new_range(v, v, false)));
        assert!(sweep(RValue::new_complex(
            Real::from(1i64),
            Real::from(2i64)
        )));
        // Payloads still in their inline form.
        assert!(sweep(RValue::new_array(ArrayInner::from_slice(&[v, v, v]))));
        assert!(sweep(RValue::new_array(ArrayInner::new())));
        assert!(sweep(RValue::new_string_from_str("short")));
        assert!(sweep(RValue::new_hash(RubyMap::default())));
        assert!(sweep(RValue::new_struct_obj(
            OBJECT_CLASS,
            STRUCT_INLINE_SLOTS
        )));
    }

    #[test]
    fn cells_owning_memory_go_through_the_drop() {
        let v = Value::integer(1);
        assert!(!sweep(RValue::new_int128(1 << 100)));
        assert!(!sweep(RValue::new_array(ArrayInner::from_slice(
            &[v; ARRAY_INLINE_CAPA + 1]
        ))));
        assert!(!sweep(RValue::new_string(
            "x".repeat(STRING_INLINE_CAP + 1)
        )));
        assert!(!sweep(RValue::new_struct_obj(
            OBJECT_CLASS,
            STRUCT_INLINE_SLOTS + 1
        )));
        // A Hash with a default is boxed from the start.
        assert!(!sweep(RValue::new_hash_with_class_and_default(
            HASH_CLASS, v
        )));
        // An ivar table makes any type own memory, a plain one too.
        assert!(!sweep(RValue::new_object_with_ivar_capacity(
            OBJECT_CLASS,
            4
        )));
        let mut f = RValue::new_float(1.0e300);
        f.var_table = Some(Box::new(MonoVec::with_capacity(4)));
        assert!(!sweep(f));
        // An fstring owns its table entry, whatever its length. (This
        // one was never interned: `forget` finds nothing to remove.)
        let mut s = RValue::new_string_from_str("short");
        s.header.set_fstr();
        assert!(!sweep(s));
    }

    #[test]
    fn released_buffers_go_back_to_the_allocator() {
        sweep_big(|| {
            let mut bytes = Vec::with_capacity(BIG);
            bytes.push(b'x');
            RValue::new_bytes(bytes)
        });
        sweep_big(|| {
            let mut elems = Vec::with_capacity(BIG / 8);
            elems.push(Value::nil());
            RValue::new_array(ArrayInner::from_vec(elems))
        });
        sweep_big(|| RValue::new_struct_obj(OBJECT_CLASS, BIG / 8));
        sweep_big(|| RValue::new_object_with_ivar_capacity(OBJECT_CLASS, BIG / 8));
    }

    #[test]
    fn the_sweep_links_exactly_the_unmarked_cells() {
        // (cells of the word to sweep, mark bits). Cells 1 and 4 are
        // marked; the last case sweeps a whole word, whose cells past
        // the eighth are marked.
        for (bit, map) in [(8, 0b0001_0010u64), (3, 0b0001_0010), (64, !0b1110_1101)] {
            let mut cells: Vec<RValue> = (0..8).map(|_| RValue::new_object(OBJECT_CLASS)).collect();
            // Cell 6 is on the previous cycle's free list: unmarked, and
            // not an object.
            cells[6].set_next_none();
            let base = cells.as_mut_ptr();
            let mut anchor = RValue::new_invalid();
            let mut head = &mut anchor as *mut RValue;
            let (mut linked, mut freed) = (0, 0);
            crate::alloc::sweep_bits(bit, map, base, &mut head, &mut linked, &mut freed);
            // The caller ends the list at the last cell linked.
            // SAFETY: `head` is the anchor or one of `cells`.
            unsafe { (*head).set_next_none() };

            let dead: Vec<usize> = (0..bit.min(8)).filter(|i| map >> i & 1 == 0).collect();
            let mut list = vec![];
            let mut next = anchor.next();
            while let Some(cell) = next {
                // SAFETY: the list threads through `cells` only.
                unsafe {
                    list.push(cell.as_ptr().offset_from(base) as usize);
                    next = cell.as_ref().next();
                }
            }
            assert_eq!(list, dead, "bit {bit}");
            assert_eq!(linked, dead.len());
            assert_eq!(freed, dead.iter().filter(|i| **i != 6).count());
            for (i, cell) in cells.iter().enumerate() {
                assert_eq!(cell.is_alive(), !dead.contains(&i) && i != 6, "cell {i}");
            }

            // The forensics log names the same cells.
            let mut log = vec![];
            crate::alloc::log_swept(bit, map, base, &mut log);
            let addrs: Vec<usize> = dead
                .iter()
                .map(|i| base.wrapping_add(*i) as usize)
                .collect();
            assert_eq!(log, addrs);
        }
    }
}
