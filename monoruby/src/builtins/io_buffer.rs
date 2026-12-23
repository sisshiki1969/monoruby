use super::*;
use crate::codegen::jitgen::deopt_log::DeoptCause;
use crate::value::rvalue::{
    BUF_EXTERNAL, BUF_INTERNAL, BUF_LOCKED, BUF_MAPPED, BUF_PRIVATE, BUF_READONLY, BUF_SHARED,
    BufStorage, IoBufferInner,
};
use jitgen::{AbstractState, JitContext};

//
// IO::Buffer — a fixed-size byte buffer (CRuby 3.1+, io_buffer.c).
//
// Storage lives in `ObjTy::IO_BUFFER` (`IoBufferInner`): a zero page
// (null), an owned heap allocation (INTERNAL / anonymous MAPPED), a view
// into a Ruby String (`.for`), or a view into another buffer (`#slice`).
// Slices share bytes with — but lock independently of — their source.
//

fn page_size() -> usize {
    // SAFETY: sysconf is async-signal-safe and always valid for
    // _SC_PAGESIZE.
    let n = unsafe { libc::sysconf(libc::_SC_PAGESIZE) };
    if n > 0 { n as usize } else { 4096 }
}

pub(super) fn init(globals: &mut Globals) {
    let object_class = globals.object_class();
    let klass = globals.define_builtin_class(
        "Buffer",
        IO_BUFFER_CLASS,
        object_class,
        IO_CLASS,
        ObjTy::IO_BUFFER,
    );
    let _ = klass;
    globals.store[IO_BUFFER_CLASS].set_alloc_func(io_buffer_alloc_func);

    globals.set_constant_by_str(
        IO_BUFFER_CLASS,
        "EXTERNAL",
        Value::integer(BUF_EXTERNAL as i64),
    );
    globals.set_constant_by_str(
        IO_BUFFER_CLASS,
        "INTERNAL",
        Value::integer(BUF_INTERNAL as i64),
    );
    globals.set_constant_by_str(IO_BUFFER_CLASS, "MAPPED", Value::integer(BUF_MAPPED as i64));
    globals.set_constant_by_str(IO_BUFFER_CLASS, "SHARED", Value::integer(BUF_SHARED as i64));
    globals.set_constant_by_str(IO_BUFFER_CLASS, "LOCKED", Value::integer(BUF_LOCKED as i64));
    globals.set_constant_by_str(
        IO_BUFFER_CLASS,
        "PRIVATE",
        Value::integer(BUF_PRIVATE as i64),
    );
    globals.set_constant_by_str(
        IO_BUFFER_CLASS,
        "READONLY",
        Value::integer(BUF_READONLY as i64),
    );
    globals.set_constant_by_str(
        IO_BUFFER_CLASS,
        "PAGE_SIZE",
        Value::integer(page_size() as i64),
    );
    globals.set_constant_by_str(IO_BUFFER_CLASS, "DEFAULT_SIZE", Value::integer(65536));
    // Byte orders: flag bits next to the ones above, as in CRuby's
    // `enum rb_io_buffer_endian` (#2590).
    const LITTLE_ENDIAN: i64 = 4;
    const BIG_ENDIAN: i64 = 8;
    let host = if cfg!(target_endian = "little") {
        LITTLE_ENDIAN
    } else {
        BIG_ENDIAN
    };
    for (name, order) in [
        ("LITTLE_ENDIAN", LITTLE_ENDIAN),
        ("BIG_ENDIAN", BIG_ENDIAN),
        ("HOST_ENDIAN", host),
        ("NETWORK_ENDIAN", BIG_ENDIAN),
    ] {
        globals.set_constant_by_str(IO_BUFFER_CLASS, name, Value::integer(order));
    }
    globals.define_builtin_class_func(IO_BUFFER_CLASS, "size_of", size_of, 1);
    globals.define_builtin_func(IO_BUFFER_CLASS, "get_values", get_values, 2);
    globals.define_builtin_func(IO_BUFFER_CLASS, "set_values", set_values, 3);

    globals.define_builtin(
        IO_BUFFER_CLASS,
        builtin_sig("for", BUFFER_FOR_SIG).class_method(),
    );
    globals.define_builtin(
        IO_BUFFER_CLASS,
        builtin_sig("string", BUFFER_STRING_SIG).class_method(),
    );
    globals.define_builtin(
        IO_BUFFER_CLASS,
        builtin_sig("initialize", INITIALIZE_SIG).private(),
    );
    globals.define_builtin_func(IO_BUFFER_CLASS, "size", size, 0);
    globals.define_builtin_func(IO_BUFFER_CLASS, "valid?", valid_, 0);
    globals.define_builtin_func(IO_BUFFER_CLASS, "null?", null_, 0);
    globals.define_builtin_func(IO_BUFFER_CLASS, "empty?", empty_, 0);
    globals.define_builtin_func(IO_BUFFER_CLASS, "external?", external_, 0);
    globals.define_builtin_func(IO_BUFFER_CLASS, "internal?", internal_, 0);
    globals.define_builtin_func(IO_BUFFER_CLASS, "mapped?", mapped_, 0);
    globals.define_builtin_func(IO_BUFFER_CLASS, "shared?", shared_, 0);
    globals.define_builtin_func(IO_BUFFER_CLASS, "private?", private_, 0);
    globals.define_builtin_func(IO_BUFFER_CLASS, "readonly?", readonly_, 0);
    globals.define_builtin_func(IO_BUFFER_CLASS, "locked?", locked_, 0);
    globals.define_builtin_func(IO_BUFFER_CLASS, "locked", locked_block, 0);
    globals.define_builtin(IO_BUFFER_CLASS, builtin_sig("get_string", GET_STRING_SIG));
    globals.define_builtin(IO_BUFFER_CLASS, builtin_sig("set_string", SET_STRING_SIG));
    globals.define_builtin(IO_BUFFER_CLASS, builtin_sig("copy", COPY_SIG));
    globals.define_builtin(
        IO_BUFFER_CLASS,
        builtin_sig("initialize_copy", INITIALIZE_COPY_SIG).private(),
    );
    globals.define_builtin_func(IO_BUFFER_CLASS, "free", free, 0);
    globals.define_builtin_func(IO_BUFFER_CLASS, "transfer", transfer, 0);
    globals.define_builtin(IO_BUFFER_CLASS, builtin_sig("resize", RESIZE_SIG));
    globals.define_builtin(IO_BUFFER_CLASS, builtin_sig("slice", SLICE_SIG));
    globals.define_builtin(IO_BUFFER_CLASS, builtin_sig("clear", CLEAR_SIG));
    globals.define_builtin_func(IO_BUFFER_CLASS, "__address", __address, 0);
    globals.define_builtin_func(IO_BUFFER_CLASS, "to_s", to_s, 0);
    globals.define_builtin_func(IO_BUFFER_CLASS, "inspect", inspect, 0);
    globals.define_builtin(IO_BUFFER_CLASS, builtin_sig("<=>", CMP_SIG));
    globals.define_builtin_func(IO_BUFFER_CLASS, "hexdump", hexdump, 0);
    globals.define_builtin(
        IO_BUFFER_CLASS,
        builtin_sig("map", BUFFER_MAP_SIG).class_method(),
    );
    globals.define_builtin_func(IO_BUFFER_CLASS, "&", bit_and, 1);
    globals.define_builtin_func(IO_BUFFER_CLASS, "|", bit_or, 1);
    globals.define_builtin_func(IO_BUFFER_CLASS, "^", bit_xor, 1);
    globals.define_builtin_func(IO_BUFFER_CLASS, "~", bit_not, 0);
    globals.define_builtin_func(IO_BUFFER_CLASS, "and!", bit_and_inplace, 1);
    globals.define_builtin_func(IO_BUFFER_CLASS, "or!", bit_or_inplace, 1);
    globals.define_builtin_func(IO_BUFFER_CLASS, "xor!", bit_xor_inplace, 1);
    globals.define_builtin_func(IO_BUFFER_CLASS, "not!", bit_not_inplace, 0);
    globals.define_builtin(
        IO_BUFFER_CLASS,
        builtin_sig("get_value", GET_VALUE_SIG).inline(inline_gen2!(get_value_inline)),
    );
    globals.define_builtin(
        IO_BUFFER_CLASS,
        builtin_sig("set_value", SET_VALUE_SIG).inline(inline_gen2!(set_value_inline)),
    );
    globals.define_builtin(IO_BUFFER_CLASS, builtin("each", each, 1).max(3));
    globals.define_builtin(IO_BUFFER_CLASS, builtin_sig("values", VALUES_SIG));
    globals.define_builtin(IO_BUFFER_CLASS, builtin("each_byte", each_byte, 0).max(2));
}

/// A get/set_value type symbol: byte width, kind, endianness.
/// Lowercase multi-byte names are little-endian, uppercase big-endian
/// (`:U8`/`:S8` have no endianness).
#[derive(Clone, Copy, PartialEq, Eq)]
enum ValKind {
    Unsigned,
    Signed,
    Float,
}

fn parse_value_type(name: &str) -> Option<(usize, ValKind, bool)> {
    // (width, kind, big_endian)
    Some(match name {
        "U8" => (1, ValKind::Unsigned, false),
        "S8" => (1, ValKind::Signed, false),
        "u16" => (2, ValKind::Unsigned, false),
        "U16" => (2, ValKind::Unsigned, true),
        "s16" => (2, ValKind::Signed, false),
        "S16" => (2, ValKind::Signed, true),
        "u32" => (4, ValKind::Unsigned, false),
        "U32" => (4, ValKind::Unsigned, true),
        "s32" => (4, ValKind::Signed, false),
        "S32" => (4, ValKind::Signed, true),
        "u64" => (8, ValKind::Unsigned, false),
        "U64" => (8, ValKind::Unsigned, true),
        "s64" => (8, ValKind::Signed, false),
        "S64" => (8, ValKind::Signed, true),
        "f32" => (4, ValKind::Float, false),
        "F32" => (4, ValKind::Float, true),
        "f64" => (8, ValKind::Float, false),
        "F64" => (8, ValKind::Float, true),
        "u128" => (16, ValKind::Unsigned, false),
        "U128" => (16, ValKind::Unsigned, true),
        "s128" => (16, ValKind::Signed, false),
        "S128" => (16, ValKind::Signed, true),
        _ => return None,
    })
}

fn value_type_arg(globals: &Globals, v: Value) -> Result<(usize, ValKind, bool)> {
    // get/set_value sit on every wasm-style memory access, so resolve the
    // type symbol by interned id — `IdentId::get_name` allocates a String
    // per call, and that alone showed up at several percent of a DOOM run.
    // A linear scan of u32 ids, the common types first: SipHashing the
    // IdentId for a HashMap cost ~2% of the same run.
    static TABLE: std::sync::OnceLock<[(IdentId, (usize, ValKind, bool)); 22]> =
        std::sync::OnceLock::new();
    let table = TABLE.get_or_init(|| {
        [
            "u32", "u64", "U8", "S8", "u16", "U16", "s16", "S16", "U32", "s32", "S32", "U64",
            "s64", "S64", "f32", "F32", "f64", "F64", "u128", "U128", "s128", "S128",
        ]
        .map(|name| (IdentId::get_id(name), parse_value_type(name).unwrap()))
    });
    let Some(id) = v.try_symbol() else {
        return Err(MonorubyErr::wrong_argument_type(globals, v, "Symbol"));
    };
    table
        .iter()
        .find_map(|(tid, spec)| (*tid == id).then_some(*spec))
        .ok_or_else(|| MonorubyErr::argumenterr("Invalid type name!"))
}

fn beyond_end(offset: usize, size: usize) -> MonorubyErr {
    MonorubyErr::argumenterr(format!(
        "Type extends beyond end of buffer! (offset={offset} > size={size})"
    ))
}

///
/// ### IO::Buffer.size_of
///
/// - size_of(buffer_type) -> Integer
/// - size_of([buffer_type, ...]) -> Integer
///
#[monoruby_builtin]
fn size_of(
    _: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let mut total = 0;
    match arg0.try_array_ty() {
        Some(types) => {
            for ty in types.iter() {
                total += value_type_arg(globals, *ty)?.0;
            }
        }
        None => total = value_type_arg(globals, arg0)?.0,
    }
    Ok(Value::integer(total as i64))
}

///
/// ### IO::Buffer#get_values
///
/// - get_values(buffer_types, offset) -> Array
///
#[monoruby_builtin]
fn get_values(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
) -> Result<Value> {
    let Some(types) = arg0.try_array_ty() else {
        return Err(MonorubyErr::argumenterr(
            "Argument buffer_types should be an array!",
        ));
    };
    let mut offset = strict_index_arg(vm, globals, arg1, "Offset can't be negative!")?;
    let buf = lfp.self_val().as_iobuffer();
    let mut values = Vec::with_capacity(types.len());
    for ty in types.iter() {
        let (width, kind, big) = value_type_arg(globals, *ty)?;
        if offset + width > buf.size {
            return Err(beyond_end(offset, buf.size));
        }
        let bytes = buf.read_bytes()?;
        values.push(decode_value(&bytes[offset..offset + width], kind, big));
        offset += width;
    }
    Ok(Value::array_from_vec(values))
}

///
/// ### IO::Buffer#set_values
///
/// - set_values(buffer_types, offset, values) -> Integer (the offset past the last value)
///
#[monoruby_builtin]
fn set_values(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
    arg2: Value,
) -> Result<Value> {
    let Some(types) = arg0.try_array_ty() else {
        return Err(MonorubyErr::argumenterr(
            "Argument buffer_types should be an array!",
        ));
    };
    let mut offset = strict_index_arg(vm, globals, arg1, "Offset can't be negative!")?;
    let Some(values) = arg2.try_array_ty() else {
        return Err(MonorubyErr::argumenterr(
            "Argument values should be an array!",
        ));
    };
    if types.len() != values.len() {
        return Err(MonorubyErr::argumenterr(
            "Argument buffer_types and values should have the same length!",
        ));
    }
    let mut buf = lfp.self_val().as_iobuffer();
    check_writable(globals, &buf)?;
    // A value's conversion can run Ruby code that changes either Array.
    for i in 0..types.len() {
        let (Some(ty), Some(value)) = (types.get(i), values.get(i)) else {
            break;
        };
        let (width, kind, big) = value_type_arg(globals, *ty)?;
        if offset + width > buf.size {
            return Err(beyond_end(offset, buf.size));
        }
        let encoded = encode_value(vm, globals, *value, width, kind, big)?;
        buf.write_at(offset, &encoded[..width])?;
        offset += width;
    }
    Ok(Value::integer(offset as i64))
}

fn decode_value(bytes: &[u8], kind: ValKind, big: bool) -> Value {
    let width = bytes.len();
    if width == 16 {
        let wide: [u8; 16] = bytes.try_into().unwrap();
        let raw = if big {
            u128::from_be_bytes(wide)
        } else {
            u128::from_le_bytes(wide)
        };
        return Value::bigint(match kind {
            ValKind::Signed => num::BigInt::from(raw as i128),
            _ => num::BigInt::from(raw),
        });
    }
    let mut buf = [0u8; 8];
    buf[..width].copy_from_slice(bytes);
    let raw = if big {
        let mut b = [0u8; 8];
        b[8 - width..].copy_from_slice(bytes);
        u64::from_be_bytes(b)
    } else {
        u64::from_le_bytes(buf)
    };
    match kind {
        ValKind::Unsigned => Value::integer_from_u64(raw & mask(width)),
        ValKind::Signed => {
            let shift = 64 - width as u32 * 8;
            Value::integer(((raw << shift) as i64) >> shift)
        }
        ValKind::Float => match width {
            4 => Value::float(f32::from_bits(raw as u32) as f64),
            _ => Value::float(f64::from_bits(raw)),
        },
    }
}

fn mask(width: usize) -> u64 {
    if width == 8 {
        u64::MAX
    } else {
        (1u64 << (width * 8)) - 1
    }
}

/// Coerce an integer argument for `set_value` the way CRuby's per-type
/// converters do (io_buffer.c): widths below 8 go through
/// `NUM2UINT`/`NUM2INT` and then truncate, the 64-bit types through
/// `NUM2ULL`/`NUM2LL` — so `:u64` accepts the whole `[-2^63, 2^64)`
/// window (negative values wrap), and each type raises CRuby's own
/// RangeError message beyond its window. Returns the value's low bits,
/// already masked to `width`.
fn coerce_int_for_type(
    vm: &mut Executor,
    globals: &mut Globals,
    v: Value,
    width: usize,
    kind: ValKind,
) -> Result<u64> {
    use num::ToPrimitive;
    // Reduce to an i128 (every representable argument fits; a bignum
    // outside i128 is beyond every window below, and the messages there
    // don't depend on how far out it is, so i128::MAX stands in).
    let i: i128 = match v.unpack() {
        RV::Fixnum(i) => i as i128,
        RV::BigInt(b) => b.to_i128().unwrap_or(i128::MAX),
        RV::Float(f) => {
            // C double→integer conversion window of the underlying
            // converter; a float inside it truncates and then takes the
            // integer checks below.
            let (lo, hi, what) = match (width, kind) {
                (8, ValKind::Unsigned) => (-(2f64.powi(63)), 2f64.powi(64), "unsigned long long"),
                (8, _) => (-(2f64.powi(63)), 2f64.powi(63), "long long"),
                (_, ValKind::Unsigned) => (-(2f64.powi(63)), 2f64.powi(64), "integer"),
                _ => (-(2f64.powi(63)), 2f64.powi(63), "integer"),
            };
            if f.is_nan() || f < lo || f >= hi {
                return Err(MonorubyErr::rangeerr(format!(
                    "float {} out of range of {what}",
                    crate::executor::format::float_g_image(f)
                )));
            }
            f.trunc() as i128
        }
        _ => match v.coerce_to_int(vm, globals)?.unpack() {
            RV::Fixnum(i) => i as i128,
            RV::BigInt(b) => b.to_i128().unwrap_or(i128::MAX),
            _ => unreachable!(),
        },
    };
    match (width, kind) {
        (8, ValKind::Unsigned) => {
            // NUM2ULL: [-2^63, 2^64), negative wraps two's-complement.
            if (-(1i128 << 63)..(1i128 << 64)).contains(&i) {
                Ok(i as u64)
            } else if i < 0 && i > -(1i128 << 64) {
                Err(MonorubyErr::rangeerr(
                    "bignum out of range of unsigned long long",
                ))
            } else {
                Err(MonorubyErr::rangeerr(
                    "bignum too big to convert into 'unsigned long long'",
                ))
            }
        }
        (8, _) => {
            // NUM2LL: strict i64.
            if let Ok(i) = i64::try_from(i) {
                Ok(i as u64)
            } else {
                Err(MonorubyErr::rangeerr(
                    "bignum too big to convert into 'long long'",
                ))
            }
        }
        (_, ValKind::Unsigned) => {
            // NUM2UINT: the combined int/uint window wraps, anything
            // else that still fits the ulong converter reports the
            // value, and only a true ulong overflow blames the bignum.
            if (-(1i128 << 31)..(1i128 << 32)).contains(&i) {
                Ok((i as u64) & mask(width))
            } else if (-(1i128 << 63)..(1i128 << 64)).contains(&i) {
                let side = if i > 0 { "big" } else { "small" };
                Err(MonorubyErr::rangeerr(format!(
                    "integer {i} too {side} to convert to 'unsigned int'"
                )))
            } else if i < 0 && i > -(1i128 << 64) {
                Err(MonorubyErr::rangeerr("bignum out of range of unsigned long"))
            } else {
                Err(MonorubyErr::rangeerr(
                    "bignum too big to convert into 'unsigned long'",
                ))
            }
        }
        _ => {
            // NUM2INT: strict i32 window before truncating to width.
            if (-(1i128 << 31)..(1i128 << 31)).contains(&i) {
                Ok((i as u64) & mask(width))
            } else if i64::try_from(i).is_ok() {
                let side = if i > 0 { "big" } else { "small" };
                Err(MonorubyErr::rangeerr(format!(
                    "integer {i} too {side} to convert to 'int'"
                )))
            } else {
                Err(MonorubyErr::rangeerr("bignum too big to convert into 'long'"))
            }
        }
    }
}

fn encode_value(
    vm: &mut Executor,
    globals: &mut Globals,
    v: Value,
    width: usize,
    kind: ValKind,
    big: bool,
) -> Result<[u8; 16]> {
    if width == 16 {
        return encode_128(v, kind, big);
    }
    let raw: u64 = match kind {
        ValKind::Float => {
            let f = if let Some(f) = v.try_float() {
                f
            } else if matches!(v.unpack(), RV::Fixnum(_) | RV::BigInt(_)) {
                // Integer#to_f semantics — a bignum beyond i64 still
                // converts (losing precision), it does not raise.
                v.coerce_to_f64(vm, globals)?
            } else {
                // CRuby's rb_to_float message, with the lowercased
                // class word ("string", "nil", ...).
                let desc = if v.is_nil() {
                    "nil".to_string()
                } else {
                    v.get_real_class_name(globals).to_lowercase()
                };
                return Err(MonorubyErr::typeerr(format!(
                    "no implicit conversion to float from {desc}"
                )));
            };
            if width == 4 {
                (f as f32).to_bits() as u64
            } else {
                f.to_bits()
            }
        }
        _ => coerce_int_for_type(vm, globals, v, width, kind)?,
    };
    let mut out = [0u8; 16];
    if big {
        out[..width].copy_from_slice(&raw.to_be_bytes()[8 - width..]);
    } else {
        out[..width].copy_from_slice(&raw.to_le_bytes()[..width]);
    }
    Ok(out)
}

/// The 128-bit types (CRuby 4.0, #2894) take an Integer only, with no
/// conversion and no wrapping: `rb_integer_pack` after a range check.
fn encode_128(v: Value, kind: ValKind, big: bool) -> Result<[u8; 16]> {
    use num::{Signed, ToPrimitive};
    let wide = match v.unpack() {
        RV::Fixnum(i) => num::BigInt::from(i),
        RV::BigInt(b) => b.clone(),
        _ => return Err(MonorubyErr::typeerr("not an integer")),
    };
    let raw = if kind == ValKind::Signed {
        wide.to_i128().map(|i| i as u128).ok_or("signed")
    } else if wide.is_negative() {
        return Err(MonorubyErr::rangeerr(
            "negative integer cannot be converted to unsigned 128-bit integer",
        ));
    } else {
        wide.to_u128().ok_or("unsigned")
    };
    match raw {
        Ok(raw) if big => Ok(raw.to_be_bytes()),
        Ok(raw) => Ok(raw.to_le_bytes()),
        Err(sign) => Err(MonorubyErr::rangeerr(format!(
            "bignum too big to convert into '{sign} 128-bit integer'"
        ))),
    }
}

///
/// ### IO::Buffer#get_value
///
/// - get_value(type, offset) -> Integer | Float
///
#[monoruby_builtin]
fn get_value(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
) -> Result<Value> {
    let (width, kind, big) = value_type_arg(globals, arg0)?;
    let offset = strict_index_arg(vm, globals, arg1, "Offset can't be negative!")?;
    let buf = lfp.self_val().as_iobuffer();
    if offset + width > buf.size {
        return Err(MonorubyErr::argumenterr(format!(
            "Type extends beyond end of buffer! (offset={} > size={})",
            offset, buf.size
        )));
    }
    let bytes = buf.read_bytes()?;
    Ok(decode_value(&bytes[offset..offset + width], kind, big))
}

///
/// ### IO::Buffer#set_value
///
/// - set_value(type, offset, value) -> Integer (bytes written)
///
#[monoruby_builtin]
fn set_value(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
    arg2: Value,
) -> Result<Value> {
    let mut buf = lfp.self_val().as_iobuffer();
    check_writable(globals, &buf)?;
    let (width, kind, big) = value_type_arg(globals, arg0)?;
    let offset = strict_index_arg(vm, globals, arg1, "Offset can't be negative!")?;
    if offset + width > buf.size {
        return Err(MonorubyErr::argumenterr(format!(
            "Type extends beyond end of buffer! (offset={} > size={})",
            offset, buf.size
        )));
    }
    let encoded = encode_value(vm, globals, arg2, width, kind, big)?;
    buf.write_at(offset, &encoded[..width])?;
    // CRuby returns the offset just past the written value.
    Ok(Value::integer((offset + width) as i64))
}

// ---------------------------------------------------------------------------
// Inline JIT specializations for get_value / set_value
//
// wasm-derived code (dewasm's Ruby backend) performs every linear-memory
// access through `@buffer.get_value(:u32, addr)` / `set_value`, thousands
// of call sites per program, so the builtin round trip — frame setup, the
// type-symbol lookup, the strict offset conversion, the decode — was half
// of a DOOM tick. With the type a symbol literal, the access compiles to a
// bounds check and one typed load/store against the buffer's cached data
// pointer (`IoBufferInner`'s fast view). Little-endian integer types and
// `:f64` are inlined; the big-endian and `:f32` forms, and every buffer
// without a stable data pointer, take the builtin. The narrower
// `set_value` types deopt to the builtin for values outside CRuby's
// conversion window, so the builtin still raises the exact error.
//
// The 64-bit integer types answer a value that needs a Bignum out of
// line, through the helpers below, rather than by deopting. wasm code
// keeps every `i64` in a `:u64` slot, so a negative one (or any value of
// 2^62 and up) is no rarity there: dewasm's DOOM left its `i64` loads
// and stores ~140k times in 1,200 ticks, and since the class never
// changes (Integer either way) nothing recompiled them away. The helpers
// run no Ruby code, and the Bignum allocation does not collect, so the
// call is as safe in a frameless body as a leaf builtin's.
// ---------------------------------------------------------------------------

/// Cold path of an inlined `get_value(:u64, ..)`: the loaded bits as an
/// Integer, a Bignum when they do not fit a fixnum.
pub(crate) extern "C" fn io_buffer_u64_value(raw: u64) -> Value {
    Value::integer_from_u64(raw)
}

/// Cold path of an inlined `get_value(:s64, ..)`.
pub(crate) extern "C" fn io_buffer_s64_value(raw: u64) -> Value {
    Value::integer(raw as i64)
}

/// What [`io_buffer_u64_bits`] / [`io_buffer_s64_bits`] answer, in two
/// registers (rax:rdx / x0:x1): the bits to store, and whether there are
/// any.
#[repr(C)]
pub(crate) struct IoBufferBits {
    bits: u64,
    ok: u64,
}

/// Cold path of an inlined `set_value(:u64, .., v)` whose `v` is not a
/// fixnum: an Integer inside `NUM2ULL`'s window `[-2^63, 2^64)` gives its
/// two's-complement bits. Anything else (out of the window, a Float, an
/// object answering `to_int`) is `ok: 0`, and the store deopts to the
/// builtin, which converts or raises.
pub(crate) extern "C" fn io_buffer_u64_bits(v: Value) -> IoBufferBits {
    match v.as_i128() {
        Some(i) if (-(1i128 << 63)..(1i128 << 64)).contains(&i) => IoBufferBits { bits: i as u64, ok: 1 },
        _ => IoBufferBits { bits: 0, ok: 0 },
    }
}

/// [`io_buffer_u64_bits`] for `:s64`: `NUM2LL`'s window is `i64`.
pub(crate) extern "C" fn io_buffer_s64_bits(v: Value) -> IoBufferBits {
    match v.as_i128().and_then(|i| i64::try_from(i).ok()) {
        Some(i) => IoBufferBits { bits: i as u64, ok: 1 },
        None => IoBufferBits { bits: 0, ok: 0 },
    }
}

/// The (width, kind) of a `get_value` / `set_value` type-symbol literal in
/// `slot` that the JIT inlines, or `None` for anything the builtin keeps.
fn inline_value_type(state: &AbstractState, slot: SlotId) -> Option<(u8, ValKind)> {
    let id = state.is_symbol_literal(slot)?;
    let (width, kind, big) = parse_value_type(&id.get_name())?;
    if big || width > 8 || (kind == ValKind::Float && width != 8) {
        return None;
    }
    Some((width as u8, kind))
}

fn get_value_inline(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    recv_class: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    if recv_class.map(CachedClass::id) != Some(IO_BUFFER_CLASS) {
        return false;
    }
    let callsite = &store[callid];
    if !callsite.is_simple() || callsite.pos_num != 2 {
        return false;
    }
    let CallSiteInfo {
        recv, args, dst, ..
    } = *callsite;
    let Some(dst) = dst else {
        return false;
    };
    let Some((width, kind)) = inline_value_type(state, args) else {
        return false;
    };

    state.load(ir, recv, GP::Rdi);
    state.load_fixnum(ir, args + 1usize, GP::Rsi);
    let deopt = ir.new_deopt(state);
    match kind {
        ValKind::Float => {
            let fret = state.def_F(dst);
            ir.inline(move |r#gen, _, labels, base| {
                let d = r#gen.deopt_label(labels, deopt, DeoptCause::Value(GP::Rsi));
                r#gen.emit_io_buffer_read_f64(fret, &d, base);
            });
        }
        _ => {
            let signed = kind == ValKind::Signed;
            // A 64-bit value that needs a Bignum is built out of line.
            let big = match (width, signed) {
                (8, false) => io_buffer_u64_value as *const () as u64,
                (8, true) => io_buffer_s64_value as *const () as u64,
                _ => 0,
            };
            ir.inline(move |r#gen, _, labels, _| {
                let d = r#gen.deopt_label(labels, deopt, DeoptCause::Value(GP::Rsi));
                r#gen.emit_io_buffer_read_int(width, signed, big, &d);
            });
            if width == 8 {
                state.def_rax2acc(ir, dst);
            } else {
                state.def_reg2acc_fixnum(ir, GP::Rax, dst);
            }
        }
    }
    true
}

///
/// Whether `slot` holds a compile-time constant that already satisfies the
/// `NUM2UINT` / `NUM2INT` window `emit_io_buffer_write_int` tests for a
/// narrower-than-64-bit store.
///
/// A constant outside the window answers `false`, so the check stays and the
/// deopt hands the store to the builtin, which raises exactly as CRuby does.
/// The window itself is the emitter's: `[-2^31, 2^32)` unsigned,
/// `[-2^31, 2^31)` signed, read off the untagged value.
///
fn constant_fits_write_window(state: &AbstractState, slot: SlotId, signed: bool) -> bool {
    let Some(v) = state.is_fixnum_literal(slot) else {
        return false;
    };
    let v = v.get();
    let hi = if signed { 1i64 << 31 } else { 1i64 << 32 };
    (-(1i64 << 31)..hi).contains(&v)
}

fn set_value_inline(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    recv_class: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    if recv_class.map(CachedClass::id) != Some(IO_BUFFER_CLASS) {
        return false;
    }
    let callsite = &store[callid];
    if !callsite.is_simple() || callsite.pos_num != 3 {
        return false;
    }
    let CallSiteInfo {
        recv, args, dst, ..
    } = *callsite;
    let Some((width, kind)) = inline_value_type(state, args) else {
        return false;
    };

    let val_slot = args + 2usize;
    match kind {
        ValKind::Float => {
            // `load_fpr` destroys rdi: a value that is not already in an fpr
            // is converted through it. So the value reaches its register
            // before the receiver is put in rdi, never after.
            let xsrc = state.load_fpr(ir, val_slot);
            state.load(ir, recv, GP::Rdi);
            state.load_fixnum(ir, args + 1usize, GP::Rsi);
            let deopt = ir.new_deopt(state);
            ir.inline(move |r#gen, _, labels, base| {
                let d = r#gen.deopt_label(labels, deopt, DeoptCause::Value(GP::Rsi));
                r#gen.emit_io_buffer_write_f64(xsrc, &d, base);
            });
        }
        _ => {
            let signed = kind == ValKind::Signed;
            // Read the value's link mode *before* `load_fixnum` materializes
            // it: a constant it can see settles the store's range window here
            // rather than in five instructions per store.
            let check_range = !constant_fits_write_window(state, val_slot, signed);
            // A 64-bit store takes any Integer: a value not proven a
            // fixnum is tested in line, and a Bignum's bits come from the
            // helper out of line. Loaded first, as for `:f64`: boxing a
            // value held in an fpr may go through rdi.
            let big = if width == 8 && !state.is_fixnum(val_slot) {
                state.load(ir, val_slot, GP::Rdx);
                if signed {
                    io_buffer_s64_bits as *const () as u64
                } else {
                    io_buffer_u64_bits as *const () as u64
                }
            } else {
                0
            };
            state.load(ir, recv, GP::Rdi);
            state.load_fixnum(ir, args + 1usize, GP::Rsi);
            if big == 0 {
                state.load_fixnum(ir, val_slot, GP::Rdx);
            }
            let deopt = ir.new_deopt(state);
            ir.inline(move |r#gen, _, labels, _| {
                let d = r#gen.deopt_label(labels, deopt, DeoptCause::Value(GP::Rsi));
                r#gen.emit_io_buffer_write_int(width, signed, check_range, big, &d);
            });
        }
    }
    state.def_reg2acc_fixnum(ir, GP::Rax, dst);
    true
}

/// Iterate `(absolute_offset, decoded_value)` pairs of `type` starting at
/// `offset` for `count` items (or to the end of the buffer).
fn each_values(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    arg0: Value,
    arg1: Option<Value>,
    arg2: Option<Value>,
) -> Result<Vec<(usize, Value)>> {
    let buf = self_val.as_iobuffer();
    let (width, kind, big) = value_type_arg(globals, arg0)?;
    let mut offset = match arg1 {
        Some(v) => strict_index_arg(vm, globals, v, "Offset can't be negative!")?,
        None => 0,
    };
    let count = match arg2 {
        Some(v) if !v.is_nil() => Some(strict_index_arg(
            vm,
            globals,
            v,
            "Count can't be negative!",
        )?),
        _ => None,
    };
    let bytes = buf.read_bytes()?;
    if offset > bytes.len() {
        return Err(MonorubyErr::argumenterr(
            "The given offset is bigger than the buffer size!",
        ));
    }
    let mut out = Vec::new();
    match count {
        // An explicit count reads exactly that many items; running past
        // the end is an error (CRuby validates each read), while the
        // default form stops at the last whole item.
        Some(c) => {
            for _ in 0..c {
                if offset + width > bytes.len() {
                    return Err(MonorubyErr::argumenterr(format!(
                        "Type extends beyond end of buffer! (offset={} > size={})",
                        offset,
                        bytes.len()
                    )));
                }
                out.push((
                    offset,
                    decode_value(&bytes[offset..offset + width], kind, big),
                ));
                offset += width;
            }
        }
        None => {
            while offset + width <= bytes.len() {
                out.push((
                    offset,
                    decode_value(&bytes[offset..offset + width], kind, big),
                ));
                offset += width;
            }
        }
    }
    Ok(out)
}

///
/// ### IO::Buffer#each
///
/// - each(type, offset = 0, count = nil) {|offset, value| ... } -> self
/// - each(type, offset = 0, count = nil) -> Enumerator
///
#[monoruby_builtin]
fn each(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    let Some(bh) = lfp.block() else {
        let mut args = vec![lfp.arg(0)];
        for i in 1..3 {
            if let Some(v) = lfp.try_arg(i) {
                args.push(v);
            }
        }
        return vm.generate_enumerator(IdentId::get_id("each"), lfp.self_val(), args, pc);
    };
    let pairs = each_values(
        vm,
        globals,
        lfp.self_val(),
        lfp.arg(0),
        lfp.try_arg(1),
        lfp.try_arg(2),
    )?;
    // The values are all decoded up front, and the ones not yielded yet
    // (a Bignum for a large 64-bit integer, a heap Float) live only in
    // `pairs` while the block's `to_proc` and the block run: keep them in
    // an Array on the temp stack.
    vm.with_temp_scope(|vm| {
        vm.temp_array_new(pairs.len());
        for &(_, v) in &pairs {
            vm.temp_array_push(v);
        }
        let p = vm.get_block_data(globals, bh)?;
        for (off, v) in pairs {
            vm.invoke_block(globals, &p, &[Value::integer(off as i64), v])?;
        }
        Ok(lfp.self_val())
    })
}

///
/// ### IO::Buffer#values
///
/// - values(type, offset = 0, count = nil) -> Array
///
#[monoruby_builtin]
fn values(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
    arg2: Option<Value>,
) -> Result<Value> {
    let pairs = each_values(vm, globals, lfp.self_val(), arg0, arg1, arg2)?;
    Ok(Value::array_from_vec(
        pairs.into_iter().map(|(_, v)| v).collect(),
    ))
}

///
/// ### IO::Buffer#each_byte
///
/// - each_byte(offset = 0, count = nil) {|byte| ... } -> self
/// - each_byte(offset = 0, count = nil) -> Enumerator
///
#[monoruby_builtin]
fn each_byte(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let Some(bh) = lfp.block() else {
        let mut args = vec![];
        for i in 0..2 {
            if let Some(v) = lfp.try_arg(i) {
                args.push(v);
            }
        }
        return vm.generate_enumerator(IdentId::get_id("each_byte"), self_, args, pc);
    };
    let offset = match lfp.try_arg(0) {
        Some(v) => strict_index_arg(vm, globals, v, "Offset can't be negative!")?,
        None => 0,
    };
    let count = match lfp.try_arg(1) {
        Some(v) if !v.is_nil() => Some(strict_index_arg(vm, globals, v, "Count can't be negative!")?),
        _ => None,
    };
    let bytes = self_.as_iobuffer_inner().read_bytes()?;
    if offset > bytes.len() {
        return Err(MonorubyErr::argumenterr(
            "The given offset is bigger than the buffer size!",
        ));
    }
    // An overlong count clamps (unlike #each/#values, which validate).
    let end = count
        .map(|c| offset.saturating_add(c).min(bytes.len()))
        .unwrap_or(bytes.len());
    let p = vm.get_block_data(globals, bh)?;
    for &b in bytes.get(offset..end).unwrap_or(&[]) {
        vm.invoke_block(globals, &p, &[Value::integer(b as i64)])?;
    }
    Ok(self_)
}

/// Allocator: a null buffer; #initialize fills it in.
pub(crate) extern "C" fn io_buffer_alloc_func(class_id: ClassId, _: &mut Globals) -> Value {
    let mut v = Value::new_io_buffer(IoBufferInner::null());
    v.change_class_fresh(class_id);
    v
}

/// CRuby's `io_buffer_experimental`: the first buffer a process makes
/// says that the class is experimental. Once, and the once is used up
/// even while the category is off. CRuby says it in the alloc function;
/// that has no `Executor` here, so the class methods that make a buffer
/// say it (a buffer made by an instance method is never the first).
fn experimental(vm: &mut Executor, globals: &mut Globals) -> Result<()> {
    if std::mem::replace(&mut globals.io_buffer_warned, true)
        || !globals.warning_category_enabled(crate::globals::WarningCategory::Experimental)
    {
        return Ok(());
    }
    let class = globals.store[IO_BUFFER_CLASS].get_module().as_val();
    vm.invoke_method_inner(
        globals,
        IdentId::get_id("__experimental"),
        class,
        &[],
        None,
        None,
    )?;
    Ok(())
}

fn buffer_err(globals: &mut Globals, name: &str, msg: &str) -> MonorubyErr {
    // IO::Buffer's error classes are defined in startup.rb; raise by
    // constant lookup so `rescue IO::Buffer::LockedError` works.
    let id = IdentId::get_id(name);
    if let Some(class) = globals
        .store
        .get_constant_noautoload(IO_BUFFER_CLASS, id)
        .and_then(|v| v.is_class())
    {
        MonorubyErr::new(MonorubyErrKind::Other(class.id()), msg)
    } else {
        MonorubyErr::runtimeerr(msg)
    }
}

fn locked_err(globals: &mut Globals, msg: &str) -> MonorubyErr {
    buffer_err(globals, "LockedError", msg)
}

fn access_err(globals: &mut Globals, msg: &str) -> MonorubyErr {
    buffer_err(globals, "AccessError", msg)
}

/// A slice whose source no longer covers its span (freed, transferred,
/// or shrunk) raises InvalidatedError on data access.
fn ensure_view_valid(globals: &mut Globals, buf: &IoBufferInner) -> Result<()> {
    if buf.read_bytes().is_err() {
        return Err(buffer_err(
            globals,
            "InvalidatedError",
            "Buffer has been invalidated!",
        ));
    }
    Ok(())
}

fn check_writable(globals: &mut Globals, buf: &IoBufferInner) -> Result<()> {
    if buf.flags & BUF_READONLY != 0 {
        return Err(access_err(globals, "Buffer is not writable!"));
    }
    Ok(())
}

///
/// ### IO::Buffer#initialize
///
/// - new(size = DEFAULT_SIZE, flags = nil) -> IO::Buffer
///
#[monoruby_builtin]
fn initialize(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
    arg1: Option<Value>,
) -> Result<Value> {
    experimental(vm, globals)?;
    let size = match arg0 {
        None => 65536,
        Some(v) => {
            if !matches!(v.unpack(), RV::Fixnum(_) | RV::BigInt(_)) {
                return Err(MonorubyErr::typeerr("not an Integer"));
            }
            let s = v.coerce_to_int_i64(vm, globals)?;
            if s < 0 {
                return Err(MonorubyErr::argumenterr("Size can't be negative!"));
            }
            s as usize
        }
    };
    let flags = match arg1 {
        Some(v) if !v.is_nil() => {
            if v.try_fixnum().is_none() {
                return Err(MonorubyErr::typeerr("not an Integer"));
            }
            let f = v.coerce_to_int_i64(vm, globals)?;
            if f < 0 {
                return Err(MonorubyErr::argumenterr("Flags can't be negative!"));
            }
            Some(f as u32)
        }
        _ => None,
    };

    let inner = if size == 0 {
        IoBufferInner::null()
    } else {
        let flags = match flags {
            None => {
                if size < page_size() {
                    BUF_INTERNAL
                } else {
                    BUF_MAPPED
                }
            }
            Some(f) => {
                if f & (BUF_INTERNAL | BUF_MAPPED) == 0 {
                    return Err(buffer_err(
                        globals,
                        "AllocationError",
                        "Could not allocate buffer!",
                    ));
                }
                f
            }
        };
        IoBufferInner::owned(vec![0u8; size], flags)
    };
    *lfp.self_val().as_iobuffer_inner_mut() = inner;
    Ok(lfp.self_val())
}

///
/// ### IO::Buffer.for
///
/// - for(string) -> IO::Buffer (readonly view)
/// - for(string) {|buffer| ... } -> block result (mutable view; the
///   string is locked for the duration of the block)
///
#[monoruby_builtin]
fn buffer_for(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    s: Value,
) -> Result<Value> {
    let Some(rs) = s.is_rstring() else {
        return Err(MonorubyErr::no_implicit_conversion(
            globals,
            s,
            STRING_CLASS,
        ));
    };
    let size = rs.as_bytes().len();
    experimental(vm, globals)?;
    match lfp.block() {
        None => {
            // Without a block the buffer snapshots the string's bytes
            // (CRuby acquires a frozen copy): later mutation of the
            // original must not show through.
            let snapshot = RString::bytes(rs.as_bytes().to_vec());
            let inner = IoBufferInner::string_backed(snapshot, size, BUF_EXTERNAL | BUF_READONLY);
            Ok(Value::new_io_buffer(inner))
        }
        Some(bh) => {
            // Block form: writable unless the string is frozen. The
            // buffer is invalidated (nulled) when the block exits.
            let mut flags = BUF_EXTERNAL;
            if s.is_frozen() {
                flags |= BUF_READONLY;
            } else {
                // CRuby's `rb_str_modify` of a String the buffer will
                // write to: one locked by another buffer is refused.
                let mut s = s;
                s.ensure_string_mutable(vm, globals)?;
            }
            let inner = IoBufferInner::string_backed(rs, size, flags);
            let buf_val = Value::new_io_buffer(inner);
            // The buffer points into the String for the time of the
            // block: CRuby's `rb_str_locktmp`, undone in an ensure.
            let mut locked = s;
            let lock = flags & BUF_READONLY == 0;
            if lock {
                locked.set_str_tmplocked(true);
            }
            let result = vm.with_temp_scope(|vm| {
                vm.temp_push(buf_val);
                vm.invoke_block_once(globals, bh, &[buf_val])
            });
            let mut bv = buf_val;
            *bv.as_iobuffer_inner_mut() = IoBufferInner::null();
            if lock {
                locked.set_str_tmplocked(false);
            }
            result
        }
    }
}

///
/// ### IO::Buffer.string
///
/// - string(length) {|buffer| ... } -> String
///
/// Yields a zero-filled buffer of `length` bytes and returns its final
/// contents as a binary String.
#[monoruby_builtin]
fn buffer_string(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let len = arg0.coerce_to_int_i64(vm, globals)?;
    if len < 0 {
        return Err(MonorubyErr::argumenterr(
            "negative string size (or size too big)",
        ));
    }
    let bh = lfp
        .block()
        .ok_or_else(|| MonorubyErr::localjumperr("no block given"))?;
    experimental(vm, globals)?;
    let mut string = RString::bytes(vec![0u8; len as usize]);
    let inner = IoBufferInner::string_backed(string, len as usize, BUF_EXTERNAL);
    let buf_val = Value::new_io_buffer(inner);
    vm.with_temp_scope(|vm| {
        vm.temp_push(string.into());
        vm.temp_push(buf_val);
        vm.invoke_block_once(globals, bh, &[buf_val])
    })?;
    let mut bv = buf_val;
    *bv.as_iobuffer_inner_mut() = IoBufferInner::null();
    string.set_encoding(crate::value::Encoding::Ascii8);
    Ok(string.into())
}

#[monoruby_builtin]
fn size(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::integer(
        lfp.self_val().as_iobuffer_inner().size as i64,
    ))
}

#[monoruby_builtin]
fn valid_(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // A buffer is "valid" when its view is safe to use: null buffers
    // (including freed/transferred ones) are trivially valid; a slice is
    // valid while it still fits its source.
    let self_ = lfp.self_val();
    let buf = self_.as_iobuffer_inner();
    let ok = match &buf.storage {
        BufStorage::Slice { .. } | BufStorage::Str { .. } => buf.read_bytes().is_ok(),
        _ => true,
    };
    Ok(Value::bool(ok))
}

#[monoruby_builtin]
fn null_(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::bool(lfp.self_val().as_iobuffer().is_null()))
}

#[monoruby_builtin]
fn empty_(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::bool(lfp.self_val().as_iobuffer().size == 0))
}

macro_rules! flag_predicate {
    ($name:ident, $flag:expr) => {
        #[monoruby_builtin]
        fn $name(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
            Ok(Value::bool(lfp.self_val().as_iobuffer().flags & $flag != 0))
        }
    };
}
flag_predicate!(external_, BUF_EXTERNAL);
flag_predicate!(internal_, BUF_INTERNAL);
flag_predicate!(mapped_, BUF_MAPPED);
flag_predicate!(shared_, BUF_SHARED);
flag_predicate!(private_, BUF_PRIVATE);
flag_predicate!(readonly_, BUF_READONLY);

#[monoruby_builtin]
fn locked_(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::bool(lfp.self_val().as_iobuffer().locked))
}

///
/// ### IO::Buffer#locked
///
/// - locked {|buffer| ... } -> block result
///
#[monoruby_builtin]
fn locked_block(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let mut buf = lfp.self_val().as_iobuffer();
    if buf.locked {
        return Err(locked_err(globals, "Buffer already locked!"));
    }
    let bh = lfp
        .block()
        .ok_or_else(MonorubyErr::need_block)?;
    buf.locked = true;
    let result = vm.invoke_block_once(globals, bh, &[buf.into()]);
    // Unlocked however the block ends (CRuby 4.0; up to 3.4 an exception
    // raised inside the block left the buffer locked).
    buf.locked = false;
    result
}

/// Resolve (offset, length) arguments against the buffer size with
/// CRuby's error messages.
fn offset_length(
    vm: &mut Executor,
    globals: &mut Globals,
    offset: Option<Value>,
    length: Option<Value>,
    size: usize,
) -> Result<(usize, usize)> {
    let offset = match offset {
        Some(v) if !v.is_nil() => {
            let o = v.coerce_to_int_i64(vm, globals)?;
            if o < 0 {
                return Err(MonorubyErr::argumenterr("Offset can't be negative!"));
            }
            o as usize
        }
        _ => 0,
    };
    if offset > size {
        return Err(MonorubyErr::argumenterr(
            "The given offset is bigger than the buffer size!",
        ));
    }
    let length = match length {
        Some(v) if !v.is_nil() => {
            let l = v.coerce_to_int_i64(vm, globals)?;
            if l < 0 {
                return Err(MonorubyErr::argumenterr("Length can't be negative!"));
            }
            l as usize
        }
        _ => size - offset,
    };
    if offset + length > size {
        return Err(MonorubyErr::argumenterr(
            "Specified offset+length is bigger than the buffer size!",
        ));
    }
    Ok((offset, length))
}

///
/// ### IO::Buffer#get_string
///
/// - get_string(offset = 0, length = nil, encoding = Encoding::BINARY) -> String
///
#[monoruby_builtin]
fn get_string(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
    arg1: Option<Value>,
    arg2: Option<Value>,
) -> Result<Value> {
    let buf = lfp.self_val().as_iobuffer();
    ensure_view_valid(globals, &buf)?;
    let (offset, length) = offset_length(vm, globals, arg0, arg1, buf.size)?;
    let bytes = {
        let all = buf.read_bytes()?;
        all[offset..offset + length].to_vec()
    };
    let mut s = RString::bytes(bytes);
    // An Encoding object or an encoding name String; CRuby silently
    // falls back to BINARY for a name it does not know.
    let enc = match arg2 {
        Some(v) if !v.is_nil() => match v.is_str() {
            Some(name) => crate::value::Encoding::try_from_str(name).ok(),
            None => super::io::enc_obj_to_enum(globals, v),
        },
        _ => Some(crate::value::Encoding::Ascii8),
    };
    s.set_encoding(enc.unwrap_or(crate::value::Encoding::Ascii8));
    Ok(s.into())
}

///
/// ### IO::Buffer#set_string
///
/// - set_string(string, offset = 0, length = nil, source_offset = 0) -> Integer
///
/// Same argument shape and error set as #copy with the string as the
/// source. CRuby's check order: string conversion and strict index
/// extraction first, then writability, then the source-side range
/// checks, then the destination bounds.
#[monoruby_builtin]
fn set_string(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
    arg2: Option<Value>,
    arg3: Option<Value>,
) -> Result<Value> {
    let src = arg0.coerce_to_rstring(vm, globals)?;
    let offset = match arg1 {
        Some(v) => strict_index_arg(vm, globals, v, "Offset can't be negative!")?,
        None => 0,
    };
    let length = match arg2 {
        Some(v) if !v.is_nil() => {
            Some(strict_index_arg(vm, globals, v, "Length can't be negative!")?)
        }
        _ => None,
    };
    let source_offset = match arg3 {
        Some(v) => strict_index_arg(vm, globals, v, "Offset can't be negative!")?,
        None => 0,
    };

    let mut buf = lfp.self_val().as_iobuffer();
    check_writable(globals, &buf)?;
    ensure_view_valid(globals, &buf)?;

    let src_bytes = src.as_bytes();
    let source_size = src_bytes.len();
    if source_offset > source_size {
        return Err(MonorubyErr::argumenterr(
            "The given source offset is bigger than the source itself!",
        ));
    }
    let length = match length {
        Some(l) => {
            if source_offset.checked_add(l).is_none_or(|e| e > source_size) {
                return Err(MonorubyErr::argumenterr(
                    "The computed source range exceeds the size of the source buffer!",
                ));
            }
            l
        }
        None => source_size - source_offset,
    };
    if offset.checked_add(length).is_none_or(|e| e > buf.size) {
        return Err(MonorubyErr::argumenterr(
            "Specified offset+length is bigger than the buffer size!",
        ));
    }
    // The source string can be the buffer's own backing store
    // (`IO::Buffer.for(str) { |b| b.set_string(str, ...) }`); snapshot
    // that aliasing case, like #copy, so `write_at`'s `&mut` never
    // overlaps the borrowed source bytes.
    if src_bytes.as_ptr() as usize == buf.storage_root() {
        let data = src_bytes[source_offset..source_offset + length].to_vec();
        buf.write_at(offset, &data)?;
    } else {
        let data = &src_bytes[source_offset..source_offset + length];
        buf.write_at(offset, data)?;
    }
    Ok(Value::integer(length as i64))
}

/// Strict Integer extraction for offset/length/count arguments
/// (#copy, #set_string, #get_value/#set_value, #each/#values/#each_byte):
/// CRuby's io_buffer_extract_* take Integers only (no nil, no #to_int),
/// and reject negatives with a per-argument message.
fn strict_index_arg(
    vm: &mut Executor,
    globals: &mut Globals,
    v: Value,
    neg_msg: &str,
) -> Result<usize> {
    if !matches!(v.unpack(), RV::Fixnum(_) | RV::BigInt(_)) {
        return Err(MonorubyErr::typeerr("not an Integer"));
    }
    let n = v.coerce_to_int_i64(vm, globals)?;
    if n < 0 {
        return Err(MonorubyErr::argumenterr(neg_msg));
    }
    Ok(n as usize)
}

///
/// ### IO::Buffer#initialize_copy (the #dup / #clone hook)
///
/// CRuby materializes a writable INTERNAL copy of the source's bytes: a
/// mapped, external, readonly, or slice source all dup to a plain
/// internal buffer of the same size; a zero-size source stays null;
/// locked state does not transfer (and a locked source may be duped).
#[monoruby_builtin]
fn initialize_copy(
    _: &mut Executor,
    _: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let mut self_ = lfp.self_val();
    let src = arg0.as_iobuffer();
    let inner = if src.size == 0 {
        IoBufferInner::null()
    } else {
        IoBufferInner::owned(src.read_bytes()?.to_vec(), BUF_INTERNAL)
    };
    *self_.as_iobuffer_inner_mut() = inner;
    Ok(self_)
}

///
/// ### IO::Buffer#copy
///
/// - copy(source, offset = 0, length = nil, source_offset = 0) -> Integer
///
/// Copies `length` bytes (default: the rest of `source` past
/// `source_offset`) out of the `source` buffer into this buffer at
/// `offset`, returning the byte count. The source span is snapshotted
/// before writing, so overlapping self-copies behave like CRuby's
/// memmove. CRuby's check order is kept: source-side extraction and
/// range errors come before the writability check, which comes before
/// the destination bounds check; a locked buffer may still be written.
#[monoruby_builtin]
fn copy(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    source_v: Value,
    arg1: Option<Value>,
    arg2: Option<Value>,
    arg3: Option<Value>,
) -> Result<Value> {
    let Some(source) = source_v.try_iobuffer_inner() else {
        // CRuby renders nil as "nil", not "NilClass", here.
        return Err(MonorubyErr::wrong_argument_type(
            globals,
            source_v,
            "IO::Buffer",
        ));
    };
    let offset = match arg1 {
        Some(v) => strict_index_arg(vm, globals, v, "Offset can't be negative!")?,
        None => 0,
    };
    let length = match arg2 {
        Some(v) if !v.is_nil() => Some(strict_index_arg(
            vm,
            globals,
            v,
            "Length can't be negative!",
        )?),
        _ => None,
    };
    let source_offset = match arg3 {
        Some(v) => strict_index_arg(vm, globals, v, "Offset can't be negative!")?,
        None => 0,
    };

    let source_size = source.size;
    if source_offset > source_size {
        return Err(MonorubyErr::argumenterr(
            "The given source offset is bigger than the source itself!",
        ));
    }
    let length = match length {
        Some(l) => {
            if source_offset.checked_add(l).is_none_or(|e| e > source_size) {
                return Err(MonorubyErr::argumenterr(
                    "The computed source range exceeds the size of the source buffer!",
                ));
            }
            l
        }
        None => source_size - source_offset,
    };

    let mut buf = lfp.self_val().as_iobuffer();
    check_writable(globals, &buf)?;
    if offset.checked_add(length).is_none_or(|e| e > buf.size) {
        return Err(MonorubyErr::argumenterr(
            "Specified offset+length is bigger than the buffer size!",
        ));
    }

    // The common case — distinct buffers — copies straight from the
    // source's span. Only when both spans resolve to the same
    // allocation (a self-copy, slices of one buffer, views of one
    // String) can they overlap; snapshotting just that case keeps
    // memmove's overlap semantics without aliasing `write_at`'s
    // `&mut` with a borrow of the same bytes (which is UB — it
    // miscompiled to an infinite loop).
    if source.storage_root() == buf.storage_root() {
        let data = source.read_bytes()?[source_offset..source_offset + length].to_vec();
        buf.write_at(offset, &data)?;
    } else {
        let data = &source.read_bytes()?[source_offset..source_offset + length];
        buf.write_at(offset, data)?;
    }
    Ok(Value::integer(length as i64))
}

///
/// ### IO::Buffer#free
///
/// - free -> self
///
#[monoruby_builtin]
fn free(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let mut buf = lfp.self_val().as_iobuffer();
    if buf.locked {
        return Err(locked_err(globals, "Buffer is locked!"));
    }
    *buf = IoBufferInner::null();
    Ok(buf.into())
}

///
/// ### IO::Buffer#__address
///
/// - __address -> Integer | nil
///
/// monoruby extension (no CRuby counterpart): the base address of the
/// buffer's bytes, or nil when the storage has no stable address (a
/// string-backed view, a slice, an empty buffer). The address stays valid
/// while the buffer is alive and un-resized — the same stability contract
/// the JIT's inlined `get_value`/`set_value` rely on. Used by the FFI
/// shims (e.g. the gosu stub) to pass buffer memory to C without a copy.
#[monoruby_builtin]
fn __address(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    match lfp.self_val().as_iobuffer_inner().stable_address() {
        Some(addr) => Ok(Value::integer(addr as i64)),
        None => Ok(Value::nil()),
    }
}

///
/// ### IO::Buffer#transfer
///
/// - transfer -> IO::Buffer
///
/// Moves the storage into a fresh buffer; self becomes null.
#[monoruby_builtin]
fn transfer(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let mut self_ = lfp.self_val();
    if self_.as_iobuffer_inner().locked {
        return Err(locked_err(
            globals,
            "Cannot transfer ownership of locked buffer!",
        ));
    }
    let inner = std::mem::replace(self_.as_iobuffer_inner_mut(), IoBufferInner::null());
    // The nulled original keeps its flag bits (CRuby: "+0 NULL INTERNAL");
    // #free, by contrast, clears them.
    let nulled = self_.as_iobuffer_inner_mut();
    nulled.flags = inner.flags;
    nulled.refresh_fast();
    Ok(Value::new_io_buffer(inner))
}

///
/// ### IO::Buffer#resize
///
/// - resize(new_size) -> self
///
#[monoruby_builtin]
fn resize(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let mut buf = lfp.self_val().as_iobuffer();
    if buf.locked {
        return Err(locked_err(globals, "Cannot resize locked buffer!"));
    }
    if !matches!(arg0.unpack(), RV::Fixnum(_) | RV::BigInt(_)) {
        return Err(MonorubyErr::typeerr("not an Integer"));
    }
    let new_size = arg0.coerce_to_int_i64(vm, globals)?;
    if new_size < 0 {
        return Err(MonorubyErr::argumenterr("Size can't be negative!"));
    }
    let new_size = new_size as usize;
    match &buf.storage {
        BufStorage::Str { .. } | BufStorage::Slice { .. } => {
            return Err(access_err(globals, "Cannot resize external buffer!"));
        }
        // A shared file mapping cannot be resized; a PRIVATE one can
        // (its pages are copy-on-write and never written back anyway).
        BufStorage::FileMap { .. } if buf.flags & BUF_PRIVATE == 0 => {
            return Err(access_err(globals, "Cannot resize external buffer!"));
        }
        _ => {}
    }
    let mut bytes = buf.read_bytes()?.to_vec();
    bytes.resize(new_size, 0);
    let flags = if buf.is_null() {
        if new_size < page_size() {
            BUF_INTERNAL
        } else {
            BUF_MAPPED
        }
    } else {
        buf.flags
    };
    *buf = if new_size == 0 {
        IoBufferInner::null()
    } else {
        IoBufferInner::owned(bytes, flags)
    };
    Ok(buf.into())
}

///
/// ### IO::Buffer#slice
///
/// - slice(offset = 0, length = nil) -> IO::Buffer
///
/// A view sharing this buffer's bytes (writes go through), with an
/// independent lock state.
#[monoruby_builtin]
fn slice(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
    arg1: Option<Value>,
) -> Result<Value> {
    let buf = lfp.self_val().as_iobuffer();
    let (offset, length) = offset_length(vm, globals, arg0, arg1, buf.size)?;
    // A slice inherits only the passthrough flags (readonly), not the
    // storage-kind flags — matching CRuby, where `slice.internal?` is
    // false even for a slice of an internal buffer.
    let flags = buf.flags & BUF_READONLY;
    // A slice of a null buffer is itself null; a 0-length slice of a
    // live buffer is a real (non-null) view.
    if buf.is_null() {
        return Ok(Value::new_io_buffer(IoBufferInner::null()));
    }
    // Slices of string-backed buffers reference the String directly, so
    // they outlive a #free of the source buffer (while the String lives).
    if let BufStorage::Str { s, offset: base } = &buf.storage {
        return Ok(Value::new_io_buffer(IoBufferInner::string_backed_at(
            *s,
            base + offset,
            length,
            flags,
        )));
    }
    Ok(Value::new_io_buffer(IoBufferInner::slice_of(
        buf, offset, length, flags,
    )))
}

///
/// ### IO::Buffer#clear
///
/// - clear(value = 0, offset = 0, length = nil) -> self
///
#[monoruby_builtin]
fn clear(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
    arg1: Option<Value>,
    arg2: Option<Value>,
) -> Result<Value> {
    let mut buf = lfp.self_val().as_iobuffer();
    check_writable(globals, &buf)?;
    let value = match arg0 {
        Some(v) if !v.is_nil() => (v.coerce_to_int_i64(vm, globals)? & 0xff) as u8,
        _ => 0,
    };
    let size = buf.size;
    let (offset, length) = offset_length(vm, globals, arg1, arg2, size)?;
    buf.write_at(offset, &vec![value; length])?;
    Ok(buf.into())
}

/// Render the CRuby single-line description: address, size, flag names.
fn describe(buf: &IoBufferInner) -> String {
    /// The address shown in #to_s / #inspect is the *storage* base pointer
    /// (CRuby prints the mapped/allocated base): #transfer moves the storage
    /// to a new object, and transfer_spec asserts the description string —
    /// address included — carries over.
    fn buffer_addr(buf: &IoBufferInner) -> u64 {
        match &buf.storage {
            BufStorage::Owned(vec) => {
                if vec.is_empty() {
                    0
                } else {
                    vec.as_ptr() as u64
                }
            }
            BufStorage::FileMap { ptr, .. } => *ptr as u64,
            BufStorage::Str { s, offset } => s.as_bytes().as_ptr() as u64 + *offset as u64,
            BufStorage::Slice { parent, offset } => buffer_addr(parent) + *offset as u64,
        }
    }
    let addr = buffer_addr(buf);
    let mut s = format!("#<IO::Buffer 0x{:016x}+{}", addr, buf.size);
    if buf.is_null() {
        s.push_str(" NULL");
    }
    {
        if buf.flags & BUF_EXTERNAL != 0 {
            s.push_str(" EXTERNAL");
        }
        if buf.flags & BUF_INTERNAL != 0 {
            s.push_str(" INTERNAL");
        }
        if buf.flags & BUF_MAPPED != 0 {
            s.push_str(" MAPPED");
        }
        if matches!(buf.storage, BufStorage::FileMap { .. }) {
            s.push_str(" FILE");
        }
        if buf.flags & BUF_SHARED != 0 {
            s.push_str(" SHARED");
        }
        if buf.locked {
            s.push_str(" LOCKED");
        }
        if buf.flags & BUF_PRIVATE != 0 {
            s.push_str(" PRIVATE");
        }
        if buf.flags & BUF_READONLY != 0 {
            s.push_str(" READONLY");
        }
        if matches!(
            buf.storage,
            BufStorage::Str { .. } | BufStorage::Slice { .. }
        ) {
            s.push_str(" SLICE");
        }
    }
    s.push('>');
    s
}

#[monoruby_builtin]
fn to_s(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let buf = self_.as_iobuffer();
    Ok(Value::string(describe(&buf)))
}

fn hexdump_string(bytes: &[u8]) -> String {
    let mut out = String::new();
    for (i, chunk) in bytes.chunks(16).enumerate() {
        if i > 0 || !out.is_empty() {
            out.push('\n');
        }
        let hex: Vec<String> = chunk.iter().map(|b| format!("{:02x}", b)).collect();
        let ascii: String = chunk
            .iter()
            .map(|&b| {
                if (0x20..0x7f).contains(&b) {
                    b as char
                } else {
                    '.'
                }
            })
            .collect();
        out.push_str(&format!("0x{:08x}  {:<48}{}", i * 16, hex.join(" "), ascii));
    }
    out
}

#[monoruby_builtin]
fn hexdump(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let buf = self_.as_iobuffer_inner();
    let bytes = buf.read_bytes()?;
    Ok(Value::string(hexdump_string(&bytes)))
}

#[monoruby_builtin]
fn inspect(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let buf = self_.as_iobuffer_inner();
    let mut s = describe(buf);
    if !buf.is_null() {
        let bytes = buf.read_bytes()?;
        if !bytes.is_empty() {
            s.push('\n');
            s.push_str(&hexdump_string(&bytes));
        }
    }
    Ok(Value::string(s))
}

#[monoruby_builtin]
fn cmp(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    other: Value,
) -> Result<Value> {
    let self_ = lfp.self_val();
    if other
        .try_rvalue()
        .is_none_or(|rv| rv.ty() != ObjTy::IO_BUFFER)
    {
        return Err(MonorubyErr::typeerr(format!(
            "wrong argument type {} (expected IO::Buffer)",
            other.builtin_class_name(globals)
        )));
    }
    let a = self_.as_iobuffer_inner().read_bytes()?;
    let b = other.as_iobuffer_inner().read_bytes()?;
    let ord = a.cmp(&b);
    Ok(Value::integer(match ord {
        std::cmp::Ordering::Less => -1,
        std::cmp::Ordering::Equal => 0,
        std::cmp::Ordering::Greater => 1,
    }))
}

///
/// ### IO::Buffer.map
///
/// - map(file, size = nil, offset = 0, flags = 0) -> IO::Buffer
///
/// Maps `file` via mmap(2): MAP_SHARED (writes reach the file and other
/// processes) unless PRIVATE is requested, PROT_READ-only when READONLY
/// is requested. The mapping is released when the buffer is freed,
/// transferred away, or collected.
#[monoruby_builtin]
fn buffer_map(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    io_v: Value,
    arg1: Option<Value>,
    arg2: Option<Value>,
    arg3: Option<Value>,
) -> Result<Value> {
    experimental(vm, globals)?;
    let fd = if io_v.try_rvalue().is_some_and(|rv| rv.ty() == ObjTy::IO) {
        io_v.as_io_inner().fileno()?
    } else if globals
        .check_method(io_v, IdentId::get_id("fileno"))
        .is_some()
    {
        vm.invoke_method_inner(globals, IdentId::get_id("fileno"), io_v, &[], None, None)?
            .coerce_to_int_i64(vm, globals)? as i32
    } else {
        return Err(MonorubyErr::typeerr(format!(
            "expected IO or #fileno, {} given",
            io_v.get_real_class_name(globals)
        )));
    };

    let offset = match arg2 {
        Some(v) => {
            // An explicit nil (or any non-Integer) offset is a TypeError;
            // only an absent argument defaults to 0.
            let o = v.coerce_to_int_i64(vm, globals)?;
            if o < 0 {
                return Err(MonorubyErr::argumenterr("Offset can't be negative!"));
            }
            o
        }
        None => 0,
    };

    // SAFETY: fstat on a live fd with a valid out-pointer.
    let file_size = unsafe {
        let mut st: libc::stat = std::mem::zeroed();
        if libc::fstat(fd, &mut st) != 0 {
            let err = std::io::Error::last_os_error();
            return Err(MonorubyErr::errno_with_msg(
                &globals.store,
                &err,
                "io_buffer_map_file:fstat",
            ));
        }
        st.st_size
    };
    let size = match arg1 {
        Some(v) if !v.is_nil() => {
            // Strict Integer (no #to_int / Float coercion), like CRuby.
            if !matches!(v.unpack(), RV::Fixnum(_) | RV::BigInt(_)) {
                return Err(MonorubyErr::typeerr("not an Integer"));
            }
            let s = v.coerce_to_int_i64(vm, globals)?;
            if s < 0 {
                return Err(MonorubyErr::argumenterr("Size can't be negative!"));
            }
            if s == 0 {
                return Err(MonorubyErr::argumenterr("Size can't be zero!"));
            }
            // A mapping reaching past EOF would SIGBUS on access beyond
            // the last file-backed page; CRuby rejects it up front, with
            // the size blamed when the size alone is too big and the
            // offset blamed otherwise.
            if s > file_size {
                return Err(MonorubyErr::argumenterr(
                    "Size can't be larger than file size!",
                ));
            }
            if s + offset > file_size {
                return Err(MonorubyErr::argumenterr("Offset too large!"));
            }
            s as usize
        }
        _ => {
            if file_size <= offset {
                return Err(MonorubyErr::argumenterr(
                    "Invalid negative or zero file size!",
                ));
            }
            (file_size - offset) as usize
        }
    };

    let req_flags = match arg3 {
        Some(v) if !v.is_nil() => v.coerce_to_int_i64(vm, globals)? as u32,
        _ => 0,
    };
    let readonly = req_flags & BUF_READONLY != 0;
    let private = req_flags & BUF_PRIVATE != 0;

    let prot = if readonly {
        libc::PROT_READ
    } else {
        libc::PROT_READ | libc::PROT_WRITE
    };
    let map_flags = if private {
        libc::MAP_PRIVATE
    } else {
        libc::MAP_SHARED
    };
    // SAFETY: a fresh anonymous address is requested; fd/offset/size come
    // from the checks above. MAP_FAILED is handled.
    let ptr = unsafe {
        libc::mmap(
            std::ptr::null_mut(),
            size,
            prot,
            map_flags,
            fd,
            offset as libc::off_t,
        )
    };
    if ptr == libc::MAP_FAILED {
        let err = std::io::Error::last_os_error();
        return Err(MonorubyErr::errno_with_msg(
            &globals.store,
            &err,
            "io_buffer_map_file:mmap",
        ));
    }

    let mut flags = if private {
        BUF_MAPPED | BUF_PRIVATE
    } else {
        BUF_EXTERNAL | BUF_MAPPED | BUF_SHARED
    };
    if readonly {
        flags |= BUF_READONLY;
    }
    Ok(Value::new_io_buffer(IoBufferInner::file_map(
        ptr as *mut u8,
        size,
        flags,
    )))
}

/// Coerce the bitwise-op argument to a non-empty mask byte vector with
/// CRuby's messages ("nil", not "NilClass", in the TypeError).
fn mask_arg<'a>(globals: &mut Globals, v: &'a Value) -> Result<&'a [u8]> {
    let Some(buf) = v.try_iobuffer_inner() else {
        return Err(MonorubyErr::wrong_argument_type(globals, *v, "IO::Buffer"));
    };
    let mask = buf.read_bytes()?;
    if mask.is_empty() {
        return Err(buffer_err(globals, "MaskError", "Zero-length mask given!"));
    }
    Ok(mask)
}

fn bitwise_bytes(bytes: &[u8], mask: &[u8], op: impl Fn(u8, u8) -> u8) -> Vec<u8> {
    // The mask is applied cyclically: extra mask bytes are ignored, a
    // short mask repeats.
    bytes
        .iter()
        .enumerate()
        .map(|(i, b)| op(*b, mask[i % mask.len()]))
        .collect()
}

macro_rules! bitwise_new {
    ($name:ident, $op:expr) => {
        #[monoruby_builtin]
        fn $name(
            _: &mut Executor,
            globals: &mut Globals,
            lfp: Lfp,
            _: BytecodePtr,
        ) -> Result<Value> {
            let arg0 = lfp.arg(0);
            let mask = mask_arg(globals, &arg0)?;
            let buf = lfp.self_val().as_iobuffer();
            let bytes = buf.read_bytes()?;
            let out = bitwise_bytes(&bytes, &mask, $op);
            Ok(Value::new_io_buffer(IoBufferInner::owned(
                out,
                BUF_INTERNAL,
            )))
        }
    };
}
bitwise_new!(bit_and, |a, b| a & b);
bitwise_new!(bit_or, |a, b| a | b);
bitwise_new!(bit_xor, |a, b| a ^ b);

macro_rules! bitwise_inplace {
    ($name:ident, $op:expr) => {
        #[monoruby_builtin]
        fn $name(
            _: &mut Executor,
            globals: &mut Globals,
            lfp: Lfp,
            _: BytecodePtr,
        ) -> Result<Value> {
            let mut self_ = lfp.self_val();
            let arg0 = lfp.arg(0);
            // CRuby validates the mask (type, then emptiness) before the
            // writability of the receiver.
            let mask = mask_arg(globals, &arg0)?;
            // CRuby (`io_buffer_check_overlaps`): a mask sharing memory
            // with the receiver would be read while it is overwritten.
            let dst = self_.as_iobuffer_inner().read_bytes()?;
            let (d0, m0) = (dst.as_ptr() as usize, mask.as_ptr() as usize);
            let (d1, m1) = (d0 + dst.len(), m0 + mask.len());
            if !dst.is_empty() && d0 < m1 && m0 < d1 {
                return Err(buffer_err(
                    globals,
                    "MaskError",
                    "Mask overlaps source buffer!",
                ));
            }
            check_writable(globals, self_.as_iobuffer_inner())?;
            let bytes = self_.as_iobuffer_inner().read_bytes()?;
            let out = bitwise_bytes(&bytes, &mask, $op);
            self_.as_iobuffer_inner_mut().write_at(0, &out)?;
            Ok(self_)
        }
    };
}
bitwise_inplace!(bit_and_inplace, |a, b| a & b);
bitwise_inplace!(bit_or_inplace, |a, b| a | b);
bitwise_inplace!(bit_xor_inplace, |a, b| a ^ b);

#[monoruby_builtin]
fn bit_not(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let buf = lfp.self_val().as_iobuffer();
    let bytes = buf.read_bytes()?;
    let out: Vec<u8> = bytes.iter().map(|b| !b).collect();
    Ok(Value::new_io_buffer(IoBufferInner::owned(
        out,
        BUF_INTERNAL,
    )))
}

#[monoruby_builtin]
fn bit_not_inplace(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let mut buf = lfp.self_val().as_iobuffer();
    check_writable(globals, &buf)?;
    let bytes = buf.read_bytes()?;
    let out: Vec<u8> = bytes.iter().map(|b| !b).collect();
    buf.write_at(0, &out)?;
    Ok(buf.into())
}

#[cfg(test)]
mod tests;
