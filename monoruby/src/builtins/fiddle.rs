use std::ffi::c_void;

use super::*;
use crate::ext::BlockingCall;
use crate::value::coerce::CInt;
use jitgen::{AbstractState, JitContext};
use libffi::middle::{Arg, Cif, CodePtr, Ret, Type};
use monoruby_ext_sys::MrLayer;
use smallvec::SmallVec;
use crate::codegen::jitgen::deopt_log::DeoptCause;

// ---------------------------------------------------------------------------
// Fiddle type codes  (must match stdlib/fiddle.rb and gem/ffi_c.rb)
//
// We use CRuby's Fiddle convention: each canonical type has a small positive
// integer code, and the unsigned variant is its negation. opengl-bindings2
// and other CRuby-targeted gems write `-Fiddle::TYPE_INT` to mean
// "unsigned int", so we need the same convention.
//
// Platform aliases (INTPTR_T / SIZE_T / SSIZE_T / PTRDIFF_T / UINTPTR_T)
// alias to LONG / ULONG on x86-64 Linux; they are not separate Rust
// constants because match arms would collide.
// ---------------------------------------------------------------------------
const TYPE_VOID:       i64 =  0;
const TYPE_VOIDP:      i64 =  1;
const TYPE_CHAR:       i64 =  2;
const TYPE_UCHAR:      i64 = -2;
const TYPE_SHORT:      i64 =  3;
const TYPE_USHORT:     i64 = -3;
const TYPE_INT:        i64 =  4;
const TYPE_UINT:       i64 = -4;
const TYPE_LONG:       i64 =  5;
const TYPE_ULONG:      i64 = -5;
const TYPE_LONG_LONG:  i64 =  6;
const TYPE_ULONG_LONG: i64 = -6;
const TYPE_FLOAT:      i64 =  7;
const TYPE_DOUBLE:     i64 =  8;
// A pointer to a C string, as TYPE_VOIDP: as an argument, a String with a NUL
// in it is refused; as a result, it is read back as a String (nil for NULL).
const TYPE_CONST_STRING: i64 = 10;
// C's `bool`: one byte holding 0 or 1. As an argument or a result of a call
// it is true / false (any object is taken by its truth, as CRuby's Fiddle
// does); `___read` / `___write` deal in the byte.
const TYPE_BOOL:       i64 = 11;
// C's `long double`. It has no Ruby counterpart, so a value read comes back
// as its decimal digits in a String, and one to pass or store is a String of
// digits or a number.
const TYPE_LONG_DOUBLE: i64 = 12;
// A struct or union by value. In the arrays of types and as a return type it
// is written as an Array, `[size, alignment, element types...]` (see
// `c_type`), never as this number; the value is the address of the struct as
// an argument, and its bytes in a String as a result.
const TYPE_STRUCT:     i64 = 13;

// ---------------------------------------------------------------------------
// Argument storage (keeps values alive while libffi call is running)
//
// libffi::middle::Arg is just *mut c_void with no lifetime.
// We must keep CArg values alive (pinned in a Vec) for the duration of the
// call so the raw pointers stored inside Arg remain valid.
// ---------------------------------------------------------------------------

enum CArg {
    I8(i8),
    U8(u8),
    I16(i16),
    U16(u16),
    I32(i32),
    U32(u32),
    I64(i64),
    U64(u64),
    F32(f32),
    F64(f64),
    LongDouble(Box<LongDouble>),
    /// The address, never NULL, of a struct passed by value.
    Struct(*const u8),
}

impl CArg {
    /// Return a libffi Arg pointing into this CArg.
    /// SAFETY: `self` must not be moved or dropped while the Arg is in use.
    fn as_libffi_arg(&'_ self) -> Arg<'_> {
        match self {
            CArg::I8(v) => Arg::new(v),
            CArg::U8(v) => Arg::new(v),
            CArg::I16(v) => Arg::new(v),
            CArg::U16(v) => Arg::new(v),
            CArg::I32(v) => Arg::new(v),
            CArg::U32(v) => Arg::new(v),
            CArg::I64(v) => Arg::new(v),
            CArg::U64(v) => Arg::new(v),
            CArg::F32(v) => Arg::new(v),
            CArg::F64(v) => Arg::new(v),
            CArg::LongDouble(v) => Arg::new(&**v),
            // SAFETY: not NULL (`value_to_carg`), and only its address is
            // used: libffi copies the struct from there.
            CArg::Struct(p) => Arg::new(unsafe { &**p }),
        }
    }
}

// ---------------------------------------------------------------------------
// Type-code helpers
// ---------------------------------------------------------------------------

fn type_code_to_ret_ffi_type(ty: i64) -> Result<Type> {
    // INTPTR_T / PTRDIFF_T / SSIZE_T alias TYPE_LONG (positive 5);
    // UINTPTR_T / SIZE_T alias TYPE_ULONG (negative -5). Those alias paths
    // hit the LONG/ULONG arms automatically without separate constants.
    match ty {
        TYPE_VOID => Ok(Type::void()),
        TYPE_VOIDP | TYPE_CONST_STRING => Ok(Type::pointer()),
        TYPE_CHAR => Ok(Type::i8()),
        TYPE_UCHAR | TYPE_BOOL => Ok(Type::u8()),
        TYPE_SHORT => Ok(Type::i16()),
        TYPE_USHORT => Ok(Type::u16()),
        TYPE_INT => Ok(Type::i32()),
        TYPE_UINT => Ok(Type::u32()),
        TYPE_LONG | TYPE_LONG_LONG => Ok(Type::i64()),
        TYPE_ULONG | TYPE_ULONG_LONG => Ok(Type::u64()),
        TYPE_FLOAT => Ok(Type::f32()),
        TYPE_DOUBLE => Ok(Type::f64()),
        TYPE_LONG_DOUBLE => Ok(LongDouble::ffi_type()),
        _ => Err(MonorubyErr::runtimeerr(format!(
            "Fiddle: unsupported return type code {}",
            ty
        ))),
    }
}

/// A C type as the Ruby side writes it, for an argument or an element of a
/// struct (`ret` for a result, which may be void too): a type code, or the
/// Array `[size, alignment, element types...]` for a struct by value, whose
/// code is `TYPE_STRUCT`.
///
/// The size and the alignment are given rather than left for libffi to work
/// out, since a layout may place its fields elsewhere than C would (packed,
/// or at explicit offsets); libffi takes the elements to classify the struct
/// for the calling convention.
fn c_type(globals: &Globals, ty: Value, ret: bool) -> Result<(i64, Type)> {
    let Some(desc) = ty.try_array_ty() else {
        let code = ty.expect_integer(globals)?;
        let ffi_type = if ret {
            type_code_to_ret_ffi_type(code)?
        } else {
            type_code_to_arg_ffi_type(code)?
        };
        return Ok((code, ffi_type));
    };
    let bad = || MonorubyErr::argumenterr("Fiddle: malformed struct type");
    let [size, alignment, elements @ ..] = &desc[..] else {
        return Err(bad());
    };
    let size = size.expect_integer(globals)?;
    let alignment = alignment.expect_integer(globals)?;
    if size <= 0 || !(1..=1 << 15).contains(&alignment) || elements.is_empty() {
        return Err(bad());
    }
    let elements = elements
        .iter()
        .map(|&e| c_type(globals, e, false).map(|(_, t)| t))
        .collect::<Result<Vec<_>>>()?;
    let ffi_type = Type::structure(elements);
    // SAFETY: `Type::structure` has just allocated the record, and nothing
    // else refers to it.
    unsafe {
        let raw = ffi_type.as_raw_ptr();
        (*raw).size = size as usize;
        (*raw).alignment = alignment as u16;
    }
    Ok((TYPE_STRUCT, ffi_type))
}

/// The types of a list of arguments, as `c_type` has them.
fn c_arg_types(globals: &Globals, types: Array) -> Result<(Vec<i64>, Vec<Type>)> {
    let mut codes = Vec::with_capacity(types.len());
    let mut ffi_types = Vec::with_capacity(types.len());
    for ty in types.iter() {
        let (code, ffi_type) = c_type(globals, *ty, false)?;
        codes.push(code);
        ffi_types.push(ffi_type);
    }
    Ok((codes, ffi_types))
}

/// `fixed` is for a call of a variadic function: how many of the arguments
/// are its fixed ones. Some ABIs (arm64 macOS) pass the others differently.
fn new_cif(args: Vec<Type>, ret: Type, fixed: Option<usize>) -> Result<Cif> {
    match fixed {
        None => Cif::try_new(args, ret)
            .map_err(|_| MonorubyErr::runtimeerr("Fiddle: libffi cannot make this call")),
        // All that libffi refuses here is a type C promotes in this place
        // (`char`, `float`): FFI_BAD_ARGTYPE, 3.
        Some(n) => Cif::try_new_variadic(args, n, ret)
            .map_err(|_| MonorubyErr::runtimeerr("error creating CIF 3")),
    }
}

/// The optional `fixed` argument of `___prepare` and `___call`.
fn fixed_args(globals: &Globals, fixed: Option<Value>) -> Result<Option<usize>> {
    match fixed {
        Some(n) if !n.is_nil() => Ok(Some(n.expect_integer(globals)? as usize)),
        _ => Ok(None),
    }
}

/// The size of what a call through `cif` returns.
fn ret_size(cif: &Cif) -> usize {
    // SAFETY: a prepared CIF owns its types.
    unsafe { (*(*cif.as_raw_ptr()).rtype).size }
}

// ---------------------------------------------------------------------------
// long double
// ---------------------------------------------------------------------------

/// The bytes of a C `long double`: the 80-bit x87 format in 16 bytes on
/// x86-64, IEEE binary128 on aarch64 Linux, a plain `double` on Apple's
/// aarch64. Rust has no type for the first two; the C library, called
/// through libffi, converts from and to decimal digits.
#[repr(C, align(16))]
#[derive(Clone, Copy)]
struct LongDouble([u8; 16]);

/// Whether `long double` is `double`.
const LONG_DOUBLE_IS_DOUBLE: bool = cfg!(all(target_arch = "aarch64", target_vendor = "apple"));
const LONG_DOUBLE_SIZE: usize = if LONG_DOUBLE_IS_DOUBLE { 8 } else { 16 };

impl LongDouble {
    fn ffi_type() -> Type {
        // libffi has no `ffi_type_longdouble` where the two are the same.
        #[cfg(all(target_arch = "aarch64", target_vendor = "apple"))]
        return Type::f64();
        #[cfg(not(all(target_arch = "aarch64", target_vendor = "apple")))]
        return Type::longdouble();
    }

    /// The same number as `f`: every double is a long double.
    fn from_f64(f: f64) -> Self {
        let bits = f.to_bits();
        let mut buf = [0u8; 16];
        if LONG_DOUBLE_IS_DOUBLE {
            buf[..8].copy_from_slice(&bits.to_ne_bytes());
            return Self(buf);
        }
        const FRACTION: u64 = (1 << 52) - 1;
        const BIAS: u64 = 16383 - 1023;
        let (exp, fraction) = match ((bits >> 52) & 0x7ff, bits & FRACTION) {
            (0, 0) => (0, 0),
            // Subnormal as a double, but not in the wider exponent.
            (0, fraction) => {
                let shift = fraction.leading_zeros() as u64 - 11;
                (BIAS + 1 - shift, (fraction << shift) & FRACTION)
            }
            (0x7ff, fraction) => (0x7fff, fraction),
            (exp, fraction) => (exp + BIAS, fraction),
        };
        let sign_exp = ((bits >> 63) << 15 | exp) as u128;
        let wide: u128 = if cfg!(target_arch = "x86_64") {
            // x87 writes out the leading 1 of the mantissa.
            let one = u64::from(exp != 0) << 63;
            sign_exp << 64 | (one | fraction << 11) as u128
        } else {
            sign_exp << 112 | (fraction as u128) << 60
        };
        Self(wide.to_ne_bytes())
    }

    /// A String of digits, as BigDecimal writes them, or a number.
    #[cold]
    fn from_value(vm: &mut Executor, globals: &mut Globals, val: Value) -> Result<Self> {
        let Some(digits) = val.is_rstring_inner() else {
            return Ok(Self::from_f64(super::thread::num2dbl(vm, globals, val)?));
        };
        let digits = std::ffi::CString::new(digits.as_bytes())
            .map_err(|_| MonorubyErr::argumenterr("string contains null byte"))?;
        // Only its address is used: Rust cannot spell its return type.
        unsafe extern "C" {
            fn strtold();
        }
        let cif = Cif::new([Type::pointer(), Type::pointer()], Self::ffi_type());
        let mut res = Self([0; 16]);
        // SAFETY: `long double strtold(const char *, char **)`, given a C
        // string and NULL; `res` has room for a long double.
        unsafe {
            cif.call_return_into(
                CodePtr(strtold as *mut c_void),
                &[
                    Arg::new(&digits.as_ptr()),
                    Arg::new(&std::ptr::null::<c_void>()),
                ],
                Ret::new(&mut res),
            );
        }
        Ok(res)
    }

    /// The digits, 36 of them as the ffi gem has it: enough for every
    /// format.
    #[cold]
    fn to_value(self) -> Value {
        let mut buf = [0u8; 128];
        let cif = Cif::new_variadic(
            [
                Type::pointer(),
                Type::usize(),
                Type::pointer(),
                Self::ffi_type(),
            ],
            3,
            Type::i32(),
        );
        // SAFETY: `int snprintf(char *, size_t, const char *, ...)`, given
        // the long double its format asks for.
        let len: i32 = unsafe {
            cif.call(
                CodePtr(libc::snprintf as *mut c_void),
                &[
                    Arg::new(&buf.as_mut_ptr()),
                    Arg::new(&buf.len()),
                    Arg::new(&c"%.35Le".as_ptr()),
                    Arg::new(&self),
                ],
            )
        };
        let len = (len.max(0) as usize).min(buf.len() - 1);
        Value::bytes_from_slice(&buf[..len])
    }

    /// SAFETY: `ptr` must point to a long double; it need not be aligned.
    unsafe fn read(ptr: *const u8) -> Self {
        let mut buf = [0u8; 16];
        // SAFETY: as above; `buf` has room for either size.
        unsafe { std::ptr::copy_nonoverlapping(ptr, buf.as_mut_ptr(), LONG_DOUBLE_SIZE) };
        Self(buf)
    }

    /// SAFETY: `ptr` must have room for a long double; it need not be
    /// aligned.
    unsafe fn write(&self, ptr: *mut u8) {
        // SAFETY: as above.
        unsafe { std::ptr::copy_nonoverlapping(self.0.as_ptr(), ptr, LONG_DOUBLE_SIZE) };
    }
}

/// An address given as an Integer.
///
/// monoruby's Fixnum is an i63, so an address in `[2^62, 2^64)` arrives as a
/// BigInt even though it fits the word; `expect_integer` rejects those.
fn integer_arg_to_i64(globals: &Globals, val: Value) -> Result<i64> {
    match val.unpack() {
        RV::Fixnum(i) => Ok(i),
        RV::BigInt(b) => num::ToPrimitive::to_i64(b)
            .or_else(|| num::ToPrimitive::to_u64(b).map(|u| u as i64))
            .ok_or_else(|| {
                MonorubyErr::rangeerr("bignum too big to convert into a C integer")
            }),
        _ => Err(MonorubyErr::no_implicit_conversion(
            globals,
            val,
            INTEGER_CLASS,
        )),
    }
}

/// Convert a Ruby Value and a Fiddle type code into a `CArg`.
///
/// For `TYPE_VOIDP`, a Ruby String value is accepted: a pointer to its
/// actual byte buffer is passed to the C function. We mutate the String
/// to ensure a trailing NUL in spare capacity (so `strlen`-style reads
/// stop at `len`) but the visible content is unchanged. Writes the C
/// function makes within `[0, len)` are visible to subsequent Ruby reads
/// — this is required for callers like `glGenTextures(1, buf)` and
/// `memcpy(buf, src, n)` that fill `buf` in place.
///
/// For `TYPE_CONST_STRING`, the String a `to_str` answers is pushed on the temp
/// stack: the caller opens a temp scope around the conversion and the call.
///
/// `mut val` is taken by value (Value is Copy) so we can freely take an
/// `&mut` to its underlying RValue without disturbing the caller.
fn value_to_carg(
    vm: &mut Executor,
    globals: &mut Globals,
    mut val: Value,
    ty: i64,
) -> Result<CArg> {
    // Same alias note as type_code_to_ret_ffi_type: INTPTR_T family
    // collapses to LONG/ULONG codes in CRuby's convention.
    match ty {
        TYPE_VOID => Ok(CArg::I64(0)), // should not appear as argument
        TYPE_CHAR => Ok(CArg::I8(val.num2cint(vm, globals, CInt::Int)? as i8)),
        TYPE_UCHAR => Ok(CArg::U8(val.num2cint(vm, globals, CInt::UInt)? as u8)),
        TYPE_SHORT => Ok(CArg::I16(val.num2cint(vm, globals, CInt::Int)? as i16)),
        TYPE_USHORT => Ok(CArg::U16(val.num2cint(vm, globals, CInt::UInt)? as u16)),
        TYPE_BOOL => Ok(CArg::U8(val.as_bool() as u8)),
        TYPE_INT => Ok(CArg::I32(val.num2cint(vm, globals, CInt::Int)? as i32)),
        TYPE_UINT => Ok(CArg::U32(val.num2cint(vm, globals, CInt::UInt)? as u32)),
        TYPE_LONG => Ok(CArg::I64(val.num2cint(vm, globals, CInt::Long)?)),
        TYPE_LONG_LONG => Ok(CArg::I64(val.num2cint(vm, globals, CInt::LongLong)?)),
        TYPE_ULONG => Ok(CArg::U64(val.num2cint(vm, globals, CInt::ULong)? as u64)),
        TYPE_ULONG_LONG => Ok(CArg::U64(
            val.num2cint(vm, globals, CInt::ULongLong)? as u64
        )),
        TYPE_CONST_STRING if val.is_nil() => Ok(CArg::U64(0)),
        TYPE_CONST_STRING => {
            // As CRuby's `StringValueCStr`: what is not a String is asked for
            // one, and C must not see a shorter string than the caller passed.
            if val.is_rstring_inner().is_none() {
                val = val.coerce_to_rstring(vm, globals)?.into();
                vm.temp_push(val);
            }
            if val.as_rstring_inner().as_bytes().contains(&0) {
                return Err(MonorubyErr::argumenterr("string contains null byte"));
            }
            Ok(CArg::U64(fiddle_buffer(val) as u64))
        }
        TYPE_VOIDP => {
            // Accept: nil → NULL, Integer → address, String → raw bytes ptr
            match val.unpack() {
                RV::Fixnum(i) => Ok(CArg::U64(i as u64)),
                RV::BigInt(b) => Ok(CArg::U64(num::ToPrimitive::to_u64(b).unwrap_or(0))),
                RV::Nil => Ok(CArg::U64(0)),
                RV::String(_) => {
                    // Hand the C function the actual String buffer (so
                    // it can write back into Ruby-visible memory) but
                    // first ensure a trailing NUL in spare capacity
                    // (read-only callers like strlen need it). The
                    // String stays alive via the args slice in
                    // fiddle_call_inner, so the pointer is valid for
                    // the duration of the call.
                    let ptr = fiddle_buffer(val);
                    Ok(CArg::U64(ptr as u64))
                }
                _ => {
                    // Other objects (`Fiddle::Pointer`, `FFI::Pointer`,
                    // anything else wrapping an address): the address is
                    // what they answer to `to_i`, as it is in CRuby.
                    // Objects that have no such answer fall through to
                    // the usual "no implicit conversion" TypeError.
                    let addr = match vm.invoke_method_if_exists(
                        globals,
                        IdentId::get_id("to_i"),
                        val,
                        &[],
                        None,
                        None,
                    )? {
                        Some(v) => v.expect_integer(globals)?,
                        None => val.expect_integer(globals)?,
                    };
                    Ok(CArg::U64(addr as u64))
                }
            }
        }
        TYPE_FLOAT => {
            let f = super::thread::num2dbl(vm, globals, val)? as f32;
            Ok(CArg::F32(f))
        }
        TYPE_DOUBLE => {
            let f = super::thread::num2dbl(vm, globals, val)?;
            Ok(CArg::F64(f))
        }
        TYPE_LONG_DOUBLE => Ok(CArg::LongDouble(Box::new(LongDouble::from_value(
            vm, globals, val,
        )?))),
        TYPE_STRUCT => match value_to_carg(vm, globals, val, TYPE_VOIDP)? {
            CArg::U64(addr) if addr != 0 => Ok(CArg::Struct(addr as *const u8)),
            _ => Err(MonorubyErr::argumenterr(
                "Fiddle: NULL given for a struct passed by value",
            )),
        },
        _ => Err(MonorubyErr::runtimeerr(format!(
            "Fiddle: unsupported argument type code {}",
            ty
        ))),
    }
}

// ---------------------------------------------------------------------------
// Core libffi call
// ---------------------------------------------------------------------------

fn fiddle_call_inner(
    vm: &mut Executor,
    globals: &mut Globals,
    ptr: usize,
    args: &[Value],
    arg_types: Array,
    ret_type: Value,
    fixed: Option<usize>,
) -> Result<Value> {
    let (arg_type_codes, ffi_arg_types) = c_arg_types(globals, arg_types)?;
    let (ret_type_code, ffi_ret_type) = c_type(globals, ret_type, true)?;
    if args.len() != arg_type_codes.len() {
        return Err(MonorubyErr::argumenterr(format!(
            "Fiddle: args length ({}) != arg_types length ({})",
            args.len(),
            arg_type_codes.len()
        )));
    }

    // Build C-typed argument storage
    let c_args: Vec<CArg> = args
        .iter()
        .zip(arg_type_codes.iter())
        .map(|(&val, &ty)| value_to_carg(vm, globals, val, ty))
        .collect::<Result<_>>()?;

    let cif = new_cif(ffi_arg_types, ffi_ret_type, fixed)?;

    // Create Arg raw pointers into c_args.
    // SAFETY: c_args is not moved or dropped until after cif.call() returns.
    let ffi_args: Vec<Arg> = c_args.iter().map(|ca| ca.as_libffi_arg()).collect();

    let func = CodePtr(ptr as *mut c_void);

    // SAFETY: `c_args` outlives the call below, and `cif` was built from the
    // same type codes the arguments were marshalled with.
    // `___call` has no descriptor, so no string-return folding.
    let result = unsafe {
        call_with_cif(
            vm,
            globals,
            &cif,
            func,
            &ffi_args,
            ret_type_code,
            false,
        )
    }?;

    // Keep c_args alive until here
    drop(ffi_args);
    drop(c_args);

    Ok(result)
}

/// Perform the libffi call and return the raw result, normalised to 64 bits.
///
/// Kept separate from boxing so the same call can run without the GVL,
/// where it must not touch the Ruby heap: the call produces these bits, and
/// the caller, holding the GVL again, turns them into a Value with
/// [`bits_to_value`].
/// Floating-point returns travel as `f64::to_bits`, everything else as the
/// value widened to `i64` exactly the way its arm boxed it before. What does
/// not fit, a struct or a long double, is left in a `malloc`ed buffer whose
/// address the bits are, and which `bits_to_value` frees.
///
/// `*landing` is set to where [`leap`] can leave the C function to while it
/// runs. `None` when it was left so: there is no answer then.
///
/// SAFETY: the caller must keep the `CArg` storage that `ffi_args` points into
/// alive until this returns, and `cif` must have been built from the same type
/// codes the arguments were marshalled with.
#[inline(always)]
unsafe fn call_raw(
    cif: &Cif,
    func: CodePtr,
    ffi_args: &[Arg],
    ret_type_code: i64,
    landing: *mut *mut c_void,
) -> Option<i64> {
    let in_buffer = matches!(ret_type_code, TYPE_STRUCT | TYPE_LONG_DOUBLE);
    // libffi writes a whole word for a smaller integer.
    let mut word = 0u64;
    let ret: *mut c_void = if in_buffer {
        // Whole words, since a small struct comes back in registers.
        // SAFETY: a plain allocation.
        let buf = unsafe { libc::malloc(ret_size(cif).next_multiple_of(16)) };
        if buf.is_null() {
            std::alloc::handle_alloc_error(std::alloc::Layout::new::<LongDouble>());
        }
        buf
    } else {
        (&raw mut word).cast()
    };
    // SAFETY: the caller's contract. An `Arg` is a pointer to the argument,
    // and `ret` has room for the result.
    let left = unsafe {
        ffi_call_landing(
            cif.as_raw_ptr(),
            func.0,
            ret,
            ffi_args.as_ptr() as *mut *mut c_void,
            landing,
        )
    } != 0;
    if left {
        if in_buffer {
            // SAFETY: the buffer above, which nobody will read now.
            unsafe { libc::free(ret) };
        }
        return None;
    }
    Some(match ret_type_code {
        TYPE_VOID => 0,
        TYPE_CHAR => word as i8 as i64,
        TYPE_UCHAR | TYPE_BOOL => word as u8 as i64,
        TYPE_SHORT => word as i16 as i64,
        TYPE_USHORT => word as u16 as i64,
        TYPE_INT => word as i32 as i64,
        TYPE_UINT => word as u32 as i64,
        TYPE_LONG | TYPE_LONG_LONG | TYPE_VOIDP | TYPE_CONST_STRING | TYPE_ULONG
        | TYPE_ULONG_LONG | TYPE_DOUBLE => word as i64,
        // Widened to f64 here so the bit pattern is the one `Value::float`
        // would have received either way.
        TYPE_FLOAT => (f32::from_bits(word as u32) as f64).to_bits() as i64,
        TYPE_STRUCT | TYPE_LONG_DOUBLE => ret as i64,
        _ => unreachable!("`cif` was made for another return type"),
    })
}

/// `ffi_call(cif, func, rvalue, avalue)`, with `*landing` set to where
/// [`leap`] makes it return 1 from; 0 when the function has returned.
///
/// What `setjmp` around the call would do, but without another Rust frame
/// for the leap to skip, and for far fewer instructions: a function that
/// returns keeps the callee-saved registers, so they are saved here and only
/// a leap reads them back.
///
/// SAFETY: as `ffi_call`, and `landing` is writable.
#[cfg(target_arch = "x86_64")]
#[unsafe(naked)]
unsafe extern "C" fn ffi_call_landing(
    cif: *mut libffi::raw::ffi_cif,
    func: *mut c_void,
    rvalue: *mut c_void,
    avalue: *mut *mut c_void,
    landing: *mut *mut c_void,
) -> i32 {
    core::arch::naked_asm!(
        "push rbp",
        "mov rbp, rsp",
        "push rbx",
        "push r12",
        "push r13",
        "push r14",
        "push r15",
        "sub rsp, 8",
        "mov [r8], rsp",
        "call {ffi_call}",
        "xor eax, eax",
        "leave",
        "ret",
        ffi_call = sym libffi::raw::ffi_call,
    )
}

/// Leave the C function that the [`ffi_call_landing`] of *landing* runs.
///
/// SAFETY: it is still running, on this machine stack, and the frames above
/// it need no unwinding.
#[cfg(target_arch = "x86_64")]
#[unsafe(naked)]
unsafe extern "C" fn leap(landing: *mut c_void) -> ! {
    core::arch::naked_asm!(
        "lea rsp, [rdi + 8]",
        "pop r15",
        "pop r14",
        "pop r13",
        "pop r12",
        "pop rbx",
        "pop rbp",
        "mov eax, 1",
        "ret",
    )
}

/// See the x86-64 one.
#[cfg(target_arch = "aarch64")]
#[unsafe(naked)]
unsafe extern "C" fn ffi_call_landing(
    cif: *mut libffi::raw::ffi_cif,
    func: *mut c_void,
    rvalue: *mut c_void,
    avalue: *mut *mut c_void,
    landing: *mut *mut c_void,
) -> i32 {
    core::arch::naked_asm!(
        "stp x29, x30, [sp, #-160]!",
        "mov x29, sp",
        "stp x19, x20, [sp, #16]",
        "stp x21, x22, [sp, #32]",
        "stp x23, x24, [sp, #48]",
        "stp x25, x26, [sp, #64]",
        "stp x27, x28, [sp, #80]",
        "stp d8, d9, [sp, #96]",
        "stp d10, d11, [sp, #112]",
        "stp d12, d13, [sp, #128]",
        "stp d14, d15, [sp, #144]",
        "str x29, [x4]",
        "bl {ffi_call}",
        "mov w0, #0",
        "ldp x29, x30, [sp], #160",
        "ret",
        ffi_call = sym libffi::raw::ffi_call,
    )
}

/// See the x86-64 one.
#[cfg(target_arch = "aarch64")]
#[unsafe(naked)]
unsafe extern "C" fn leap(landing: *mut c_void) -> ! {
    core::arch::naked_asm!(
        "mov sp, x0",
        "ldp x19, x20, [sp, #16]",
        "ldp x21, x22, [sp, #32]",
        "ldp x23, x24, [sp, #48]",
        "ldp x25, x26, [sp, #64]",
        "ldp x27, x28, [sp, #80]",
        "ldp d8, d9, [sp, #96]",
        "ldp d10, d11, [sp, #112]",
        "ldp d12, d13, [sp, #128]",
        "ldp d14, d15, [sp, #144]",
        "mov w0, #1",
        "ldp x29, x30, [sp], #160",
        "ret",
    )
}

/// Box a raw result from [`call_raw`] as the Ruby value its type code means.
///
/// `ret_as_string` reads a pointer return back as a String; see the field of
/// the same name on [`PreparedFn`].
///
/// SAFETY: `bits` must be what `call_raw` returned for the same `cif` and
/// type code, boxed only once. With `ret_as_string` or `TYPE_CONST_STRING`,
/// it must be a pointer that is either NULL or a live NUL-terminated C string.
unsafe fn bits_to_value(cif: &Cif, bits: i64, ret_type_code: i64, ret_as_string: bool) -> Value {
    if ret_as_string || ret_type_code == TYPE_CONST_STRING {
        return unsafe { cstr_to_value(bits as u64) };
    }
    match ret_type_code {
        TYPE_VOID => Value::nil(),
        TYPE_BOOL => Value::bool(bits != 0),
        TYPE_FLOAT | TYPE_DOUBLE => Value::float(f64::from_bits(bits as u64)),
        TYPE_VOIDP | TYPE_ULONG | TYPE_ULONG_LONG => Value::integer_from_u64(bits as u64),
        // SAFETY: the buffer `call_raw` made for a result of this type.
        TYPE_STRUCT | TYPE_LONG_DOUBLE => unsafe {
            let buf = bits as *mut u8;
            let val = if ret_type_code == TYPE_STRUCT {
                Value::bytes_from_slice(std::slice::from_raw_parts(buf, ret_size(cif)))
            } else {
                LongDouble::read(buf).to_value()
            };
            libc::free(buf as *mut c_void);
            val
        },
        _ => Value::integer(bits),
    }
}

/// Call and box in one step, for the ordinary inline path, which holds the
/// GVL: closures may call back into Ruby on this thread meanwhile, and what
/// one raised is raised once the call returns.
///
/// A C function that raises itself (one of a C-API extension) is left at
/// once, for here ([`landing_layer`]).
///
/// SAFETY: as [`call_raw`].
#[inline(always)]
unsafe fn call_with_cif(
    vm: &mut Executor,
    globals: &mut Globals,
    cif: &Cif,
    func: CodePtr,
    ffi_args: &[Arg],
    ret_type_code: i64,
    ret_as_string: bool,
) -> Result<Value> {
    // A C-API extension's function called back through `foreign_ctx` roots
    // its values here until this call returns.
    let temp_base = vm.temp_len();
    let this = FiddleCall::new(vm, globals, None);
    let outer = this.enter(vm);
    // SAFETY: the caller's contract.
    let bits = unsafe { call_raw(cif, func, ffi_args, ret_type_code, this.landing.as_ptr()) };
    save_errno();
    let err = this.leave(vm, outer);
    vm.temp_clear(temp_base);
    let Some(bits) = bits else {
        let raised = vm.take_error();
        // A callback's was raised first, and would have left the C function
        // then if it could.
        return Err(err.unwrap_or(raised));
    };
    // SAFETY: what the call has just returned.
    let val = unsafe { bits_to_value(cif, bits, ret_type_code, ret_as_string) };
    match err {
        Some(err) => Err(err),
        None => Ok(val),
    }
}

// ---------------------------------------------------------------------------
// Builtin functions exposed to Ruby as Fiddle module-level functions
// ---------------------------------------------------------------------------

// ---------------------------------------------------------------------------
// Prepared calls
//
// `Cif::new` runs `ffi_prep_cif` *and* a `libc::malloc` for the type array, so
// building the CIF per call dominates the cost of a small foreign call: the
// naive path measures ~108ns fixed plus ~108ns per argument, against a C body
// that is often a single load. A call site's signature never changes, so it is
// prepared once and only the argument marshalling is repeated.
//
// A prepared record is `Box::leak`ed and its address handed to Ruby as an
// Integer, the same way `___dlopen` hands back a raw handle. They are created
// at attach time and live as long as the symbol they wrap, so there is nothing
// to reclaim. Leaking also makes the record immortal and therefore safe to
// share between threads: `ffi_call` only reads the CIF, so concurrent calls
// through one record do not race.
// ---------------------------------------------------------------------------

struct PreparedFn {
    ptr: CodePtr,
    cif: Cif,
    arg_codes: Vec<i64>,
    ret_code: i64,
    /// Return the `char *` result as a Ruby String rather than an address.
    ///
    /// A `:string` return is a pointer as far as libffi is concerned, so
    /// without this the Ruby layer has to follow every call with a second
    /// `___read_string` — two builtin round trips where one would do, on
    /// exactly the calls that are already the most common in a real binding
    /// (`sqlite3_column_text`, `sqlite3_column_name`, `sqlite3_errmsg`).
    ret_as_string: bool,
    /// Run this call with the GVL released.
    ///
    /// A C function that blocks in the kernel would otherwise keep every
    /// other Ruby thread waiting for the GVL until it returns. Declaring the
    /// call blocking sends it through `scheduler::run_foreign`, much like
    /// `File#flock`.
    blocking: bool,
}

/// Flags accepted as `___prepare`'s fourth argument.
///
/// A bitmask rather than a run of booleans: these are call-site properties a
/// binding knows at attach time, and there will be more of them.
/// Kept in sync with `gem/ffi_c.rb`.
const PREPARE_RETURN_STRING: i64 = 1;
const PREPARE_BLOCKING: i64 = 2;
const PREPARE_KNOWN_FLAGS: i64 = PREPARE_RETURN_STRING | PREPARE_BLOCKING;

/// A prepared call packaged to run without the GVL.
///
/// Holds only C-level data: the address of the leaked descriptor and the
/// already-marshalled arguments. The libffi `Arg` pointer array is built
/// by `run`, pointing into this call's own copy of `args`.
pub(crate) struct FfiWorkerCall {
    site: *const PreparedFn,
    args: SmallVec<[CArg; PREPARED_INLINE_ARGS]>,
}

// SAFETY: `site` addresses a `Box::leak`ed `PreparedFn`, so it outlives every
// thread, and `ffi_call` only reads the CIF — concurrent calls through one
// descriptor do not race. `args` is plain C data with no Ruby heap
// references. A `TYPE_VOIDP` argument may carry a raw pointer into a Ruby
// String's buffer, which stays valid because the allocator does not move
// objects and the parked caller's frame keeps the String reachable for the
// GC (`Executor::mark` walks the whole cfp chain).
unsafe impl Send for FfiWorkerCall {}

impl FfiWorkerCall {
    /// Perform the call. Runs without the GVL — must not touch the Ruby
    /// heap or any interpreter state.
    pub(crate) fn run(&self) -> i64 {
        // A callback the C function makes from here takes the GVL back
        // (`call_with_gvl`).
        // SAFETY: see the `Send` justification above.
        let pf: &PreparedFn = unsafe { &*self.site };
        let ffi_args: SmallVec<[Arg; PREPARED_INLINE_ARGS]> =
            self.args.iter().map(|ca| ca.as_libffi_arg()).collect();
        // SAFETY: `self.args` outlives `ffi_args`, and the CIF was built from
        // the codes those arguments were marshalled with.
        let mut landing = std::ptr::null_mut();
        let res =
            unsafe { call_raw(&pf.cif, pf.ptr, &ffi_args, pf.ret_code, &raw mut landing) };
        save_errno();
        res.expect("nothing may raise without the GVL, so no one is told of `landing`")
    }
}

/// Build a Ruby String from a C `char *`, mapping NULL to nil.
///
/// SAFETY: `ptr` must be either 0 or a NUL-terminated C string that stays
/// valid for the duration of the copy.
unsafe fn cstr_to_value(ptr: u64) -> Value {
    if ptr == 0 {
        return Value::nil();
    }
    // Of unknown encoding: BINARY, as CRuby's Fiddle and the ffi gem have it.
    let s = unsafe { std::ffi::CStr::from_ptr(ptr as *const libc::c_char) };
    Value::bytes_from_slice(s.to_bytes())
}

/// Largest argument count marshalled without spilling to the heap.
const PREPARED_INLINE_ARGS: usize = 8;

/// The libffi `Type` a value of type code `ty` is passed as.
///
/// This must agree with `value_to_carg`, which decides the `CArg` width: the
/// CIF is built once from the codes, so a disagreement would hand `ffi_call` a
/// value of a different width than the CIF promises.
fn type_code_to_arg_ffi_type(ty: i64) -> Result<Type> {
    Ok(match ty {
        TYPE_CHAR => Type::i8(),
        TYPE_UCHAR | TYPE_BOOL => Type::u8(),
        TYPE_SHORT => Type::i16(),
        TYPE_USHORT => Type::u16(),
        TYPE_INT => Type::i32(),
        TYPE_UINT => Type::u32(),
        TYPE_LONG | TYPE_LONG_LONG => Type::i64(),
        TYPE_VOIDP | TYPE_CONST_STRING | TYPE_ULONG | TYPE_ULONG_LONG => Type::u64(),
        TYPE_FLOAT => Type::f32(),
        TYPE_DOUBLE => Type::f64(),
        TYPE_LONG_DOUBLE => LongDouble::ffi_type(),
        // Should not appear, and passed as `value_to_carg` has it.
        TYPE_VOID => Type::i64(),
        _ => {
            return Err(MonorubyErr::runtimeerr(format!(
                "Fiddle: unsupported argument type code {}",
                ty
            )));
        }
    })
}

/// ### Fiddle.___prepare(ptr, arg_types, ret_type, flags = 0, fixed = nil) -> Integer
///
/// Build a reusable call descriptor for the function at `ptr` and return an
/// opaque id to pass to `___invoke`. Validates both the argument and the
/// return type codes up front, so `___invoke` never has to. `fixed` is
/// `___call`'s.
#[monoruby_builtin]
fn fiddle_prepare(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
    arg2: Value,
    arg3: Option<Value>,
    fixed: Option<Value>,
) -> Result<Value> {
    let ptr = arg0.expect_integer(globals)? as usize;
    // There is no legitimate call to address 0, and `___dlsym` hands back 0
    // for a symbol it could not resolve. Catching it here turns a segfault at
    // the first call into an error at attach time, where the symbol name is
    // still known.
    if ptr == 0 {
        return Err(MonorubyErr::argumenterr(
            "Fiddle: cannot prepare a call to a NULL function pointer",
        ));
    }
    let types_ary = arg1.expect_array_ty(globals)?;
    // Rejects an unsupported return type here rather than per call.
    let (ret_code, ret_type) = c_type(globals, arg2, true)?;
    let flags = match arg3 {
        Some(v) => v.expect_integer(globals)?,
        None => 0,
    };
    if flags & !PREPARE_KNOWN_FLAGS != 0 {
        return Err(MonorubyErr::argumenterr(format!(
            "Fiddle: unknown prepare flags {}",
            flags & !PREPARE_KNOWN_FLAGS
        )));
    }
    let ret_as_string = flags & PREPARE_RETURN_STRING != 0;
    let blocking = flags & PREPARE_BLOCKING != 0;
    // Only a pointer return can be read back as a string, and both facades
    // spell `:string` as VOIDP. Refusing anything else here keeps `___invoke`
    // from having to decide what a "string" of some other width would mean.
    if ret_as_string && ret_code != TYPE_VOIDP {
        return Err(MonorubyErr::argumenterr(
            "Fiddle: a string return requires the VOIDP return type code",
        ));
    }

    let (arg_codes, arg_types) = c_arg_types(globals, types_ary)?;

    // `___invoke` passes arguments in fixed frame slots, so a signature wider
    // than that cannot be served. Reject it here rather than at call time: a
    // successful prepare then *guarantees* `___invoke` works, which is what
    // lets the Ruby facades treat a raised prepare as "fall back to ___call".
    if arg_codes.len() > PREPARED_INLINE_ARGS {
        return Err(MonorubyErr::argumenterr(format!(
            "Fiddle: cannot prepare a call with more than {} arguments (got {})",
            PREPARED_INLINE_ARGS,
            arg_codes.len()
        )));
    }

    let prepared = Box::new(PreparedFn {
        ptr: CodePtr(ptr as *mut c_void),
        cif: new_cif(arg_types, ret_type, fixed_args(globals, fixed)?)?,
        arg_codes,
        ret_code,
        ret_as_string,
        blocking,
    });

    Ok(Value::integer(Box::leak(prepared) as *mut PreparedFn as i64))
}

/// ### Fiddle.___invoke(id, *args) -> Object
///
/// Call a function prepared by `___prepare`. Arguments are read straight out
/// of the frame, so a call allocates nothing on the Ruby side and — up to
/// `PREPARED_INLINE_ARGS` — nothing on the Rust side either.
#[monoruby_builtin]
fn fiddle_invoke(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    vm.with_temp_scope(|vm| invoke_prepared(vm, globals, lfp))
}

#[inline(always)]
fn invoke_prepared(vm: &mut Executor, globals: &mut Globals, lfp: Lfp) -> Result<Value> {
    let id = lfp.arg(0).expect_integer(globals)?;
    // SAFETY: `id` is the address of a leaked PreparedFn handed out by
    // `___prepare`, so the record is live for the rest of the process. The
    // primitives are private to monoruby's own Ruby layer (`___`-prefixed and
    // undocumented), which only ever passes back an id it was given.
    let pf: &PreparedFn = unsafe { &*(id as *const PreparedFn) };

    let n = pf.arg_codes.len();
    // Trailing slots are optional, so an unsupplied one reads back as None
    // rather than shortening the frame.
    if n < PREPARED_INLINE_ARGS && lfp.try_arg(n + 1).is_some() {
        return Err(MonorubyErr::argumenterr(format!(
            "Fiddle: too many arguments (expected {})",
            n
        )));
    }

    let mut c_args: SmallVec<[CArg; PREPARED_INLINE_ARGS]> = SmallVec::with_capacity(n);
    for (i, &ty) in pf.arg_codes.iter().enumerate() {
        let Some(v) = lfp.try_arg(i + 1) else {
            return Err(MonorubyErr::argumenterr(format!(
                "Fiddle: wrong number of arguments (given {}, expected {})",
                i, n
            )));
        };
        c_args.push(value_to_carg(vm, globals, v, ty)?);
    }
    // A call the binding declared blocking runs with the GVL released, so
    // one slow C call does not hold up every other thread on this
    // interpreter. Releasing and retaking the lock is not free, which is why
    // it is opt-in per function rather than the default.
    if pf.blocking {
        let call = FfiWorkerCall {
            site: pf as *const PreparedFn,
            args: c_args,
        };
        // As in `call_with_cif`.
        let temp_base = vm.temp_len();
        let bits = crate::scheduler::run_foreign(vm, globals, None, || call.run());
        vm.temp_clear(temp_base);
        let bits = bits?;
        // SAFETY: the call has returned, so the pointer a string return
        // yields is whatever the C function produced — the same contract the
        // inline path relies on.
        return Ok(unsafe { bits_to_value(&pf.cif, bits, pf.ret_code, pf.ret_as_string) });
    }

    let ffi_args: SmallVec<[Arg; PREPARED_INLINE_ARGS]> =
        c_args.iter().map(|ca| ca.as_libffi_arg()).collect();

    // SAFETY: `c_args` is still alive, and the CIF was built from the same
    // type codes these arguments were marshalled with.
    let result = unsafe {
        call_with_cif(
            vm,
            globals,
            &pf.cif,
            pf.ptr,
            &ffi_args,
            pf.ret_code,
            pf.ret_as_string,
        )
    }?;

    // Keep the CArg storage alive until the call has returned.
    drop(ffi_args);
    drop(c_args);

    Ok(result)
}

/// ### Fiddle.___call(ptr, args, arg_types, ret_type, fixed = nil) -> Object
///
/// Low-level foreign-function call using libffi.
/// - ptr       : Integer  – function address from dlsym
/// - args      : Array    – Ruby argument values
/// - arg_types : Array    – the type of each argument, as `c_type` reads it
/// - ret_type  : the type of the return value, likewise
/// - fixed     : Integer  – for a variadic function, how many of the arguments
///   are its fixed ones (`new_cif`), else nil
///
/// Builds the CIF on every call. Prefer `___prepare` + `___invoke` on a hot
/// path; this entry point remains for call sites whose signature is not known
/// until the call itself.
#[monoruby_builtin]
fn fiddle_call(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
    arg2: Value,
    arg3: Value,
    fixed: Option<Value>,
) -> Result<Value> {
    let ptr = arg0.expect_integer(globals)? as usize;
    let args_ary = arg1.expect_array_ty(globals)?;
    let types_ary = arg2.expect_array_ty(globals)?;
    let fixed = fixed_args(globals, fixed)?;
    let args: Vec<Value> = args_ary.iter().copied().collect();

    vm.with_temp_scope(|vm| {
        fiddle_call_inner(vm, globals, ptr, &args, types_ary, arg3, fixed)
    })
}

/// What `___read` / `___write` add to the type code of an integer wider than
/// a byte to have it in the byte order that is not the machine's.
const TYPE_SWAPPED: i64 = 0x100;

/// Split a `___read` / `___write` type code into the plain code and whether
/// the bytes are to be swapped. (The unsigned codes are negative.)
fn split_swapped(code: i64) -> (i64, bool) {
    if code > TYPE_SWAPPED / 2 {
        (code - TYPE_SWAPPED, true)
    } else {
        (code, false)
    }
}

/// ### Fiddle.___read(ptr, type_code) -> Integer | Float
///
/// Read a single typed value from memory at `ptr`, which need not be
/// aligned for the type (a packed struct).
#[monoruby_builtin]
fn fiddle_read(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
) -> Result<Value> {
    /// SAFETY: the caller vouches for `size_of::<T>()` readable bytes at `ptr`.
    unsafe fn load<T>(ptr: usize) -> T {
        unsafe { (ptr as *const T).read_unaligned() }
    }
    let ptr = integer_arg_to_i64(globals, arg0)? as usize;
    let code = arg1.expect_integer(globals)?;
    if ptr == 0 {
        return Err(MonorubyErr::runtimeerr("Fiddle.___read: NULL pointer"));
    }
    let (ty, swap) = split_swapped(code);
    let order16 = |v: u16| if swap { v.swap_bytes() } else { v };
    let order32 = |v: u32| if swap { v.swap_bytes() } else { v };
    let order64 = |v: u64| if swap { v.swap_bytes() } else { v };
    // SAFETY: the caller of this low-level primitive passes an address that
    // holds a value of the type.
    let result = unsafe {
        match ty {
            TYPE_CHAR => Value::integer(load::<i8>(ptr) as i64),
            TYPE_UCHAR | TYPE_BOOL => Value::integer(load::<u8>(ptr) as i64),
            TYPE_SHORT => Value::integer(order16(load(ptr)) as i16 as i64),
            TYPE_USHORT => Value::integer(order16(load(ptr)) as i64),
            TYPE_INT => Value::integer(order32(load(ptr)) as i32 as i64),
            TYPE_UINT => Value::integer(order32(load(ptr)) as i64),
            TYPE_LONG | TYPE_LONG_LONG => Value::integer(order64(load(ptr)) as i64),
            // Reinterpreting as i64 would report every address / unsigned
            // value with bit 63 set as a negative Integer.
            TYPE_VOIDP | TYPE_ULONG | TYPE_ULONG_LONG => {
                Value::integer_from_u64(order64(load(ptr)))
            }
            TYPE_FLOAT => Value::float(load::<f32>(ptr) as f64),
            TYPE_DOUBLE => Value::float(load::<f64>(ptr)),
            TYPE_LONG_DOUBLE => LongDouble::read(ptr as *const u8).to_value(),
            _ => {
                return Err(MonorubyErr::runtimeerr(format!(
                    "Fiddle.___read: unsupported type code {code}"
                )));
            }
        }
    };
    Ok(result)
}

/// ### Fiddle.___write(ptr, type_code, value) -> Integer
///
/// Write a single typed value to memory at `ptr`, which need not be aligned
/// for the type. The value is converted as CRuby converts an argument of
/// the C type (`NUM2INT`, `NUM2DBL`, …) before anything is written.
/// Returns `ptr` so callers can chain.
#[monoruby_builtin]
fn fiddle_write(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
    val: Value,
) -> Result<Value> {
    /// SAFETY: the caller vouches for `size_of::<T>()` writable bytes at `ptr`.
    unsafe fn store<T>(ptr: usize, v: T) {
        unsafe { (ptr as *mut T).write_unaligned(v) }
    }
    let ptr = integer_arg_to_i64(globals, arg0)? as usize;
    let code = arg1.expect_integer(globals)?;
    if ptr == 0 {
        return Err(MonorubyErr::runtimeerr("Fiddle.___write: NULL pointer"));
    }
    let (ty, swap) = split_swapped(code);
    let kind = match ty {
        TYPE_CHAR | TYPE_SHORT | TYPE_INT => CInt::Int,
        TYPE_UCHAR | TYPE_BOOL | TYPE_USHORT | TYPE_UINT => CInt::UInt,
        TYPE_LONG => CInt::Long,
        TYPE_VOIDP | TYPE_ULONG => CInt::ULong,
        TYPE_LONG_LONG => CInt::LongLong,
        TYPE_ULONG_LONG => CInt::ULongLong,
        TYPE_FLOAT | TYPE_DOUBLE => {
            let f = super::thread::num2dbl(vm, globals, val)?;
            // SAFETY: as below.
            unsafe {
                if ty == TYPE_FLOAT {
                    store(ptr, f as f32)
                } else {
                    store(ptr, f)
                }
            }
            return Ok(arg0);
        }
        TYPE_LONG_DOUBLE => {
            let ld = LongDouble::from_value(vm, globals, val)?;
            // SAFETY: as below.
            unsafe { ld.write(ptr as *mut u8) };
            return Ok(arg0);
        }
        _ => {
            return Err(MonorubyErr::runtimeerr(format!(
                "Fiddle.___write: unsupported type code {code}"
            )));
        }
    };
    let bits = val.num2cint(vm, globals, kind)?;
    // SAFETY: the caller of this low-level primitive passes an address with
    // room for a value of the type.
    unsafe {
        match ty {
            TYPE_CHAR | TYPE_UCHAR | TYPE_BOOL => store(ptr, bits as u8),
            TYPE_SHORT | TYPE_USHORT => {
                let v = bits as u16;
                store(ptr, if swap { v.swap_bytes() } else { v })
            }
            TYPE_INT | TYPE_UINT => {
                let v = bits as u32;
                store(ptr, if swap { v.swap_bytes() } else { v })
            }
            _ => store(ptr, if swap { bits.swap_bytes() } else { bits }),
        }
    }
    Ok(arg0) // return ptr
}

// ---------------------------------------------------------------------------
// Inline JIT specializations for ___read / ___write
//
// When the type code is a constant Fixnum at compile time, the JIT can emit a
// direct typed load/store against the memory pointed to by `ptr`, skipping the
// type-code dispatch and the libffi-free Rust path. NULL pointers deopt to the
// interpreter so the regular builtin raises the runtime error.
//
// Widths up to 32 bits always fit monoruby's i63 Fixnum, so those need no
// range check. The 64-bit types (LONG / LONG_LONG / ULONG / ULONG_LONG /
// VOIDP) do not: a value outside `[-2^62, 2^62)` — for unsigned, anything
// `>= 2^62` — has to become a Bignum. Rather than give up on inlining them,
// the emitted code takes the common in-range case and deopts to the builtin
// on the values that need boxing (which the builtin now handles: it accepts
// and produces Bignums for these types).
// ---------------------------------------------------------------------------

#[derive(Clone, Copy)]
enum ReadKind {
    I8,
    U8,
    I16,
    U16,
    I32,
    U32,
    I64,
    U64,
    F64,
}

fn fiddle_read_inline(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() || callsite.pos_num != 2 {
        return false;
    }
    let CallSiteInfo { args, dst, .. } = *callsite;
    let Some(dst) = dst else {
        return false;
    };

    let Some(ty_lit) = state.is_fixnum_literal(args + 1usize) else {
        return false;
    };
    let kind = match ty_lit.get() {
        TYPE_CHAR => ReadKind::I8,
        TYPE_UCHAR | TYPE_BOOL => ReadKind::U8,
        TYPE_SHORT => ReadKind::I16,
        TYPE_USHORT => ReadKind::U16,
        TYPE_INT => ReadKind::I32,
        TYPE_UINT => ReadKind::U32,
        TYPE_LONG | TYPE_LONG_LONG => ReadKind::I64,
        TYPE_VOIDP | TYPE_ULONG | TYPE_ULONG_LONG => ReadKind::U64,
        TYPE_DOUBLE => ReadKind::F64,
        _ => return false,
    };

    state.load_fixnum(ir, args, GP::Rdi);
    let deopt = ir.new_deopt(state);

    match kind {
        ReadKind::F64 => {
            let fret = state.def_F(dst);
            ir.inline(move |r#gen, _, labels, base| {
                let d = r#gen.deopt_label(labels, deopt, DeoptCause::Value(GP::Rdi));
                r#gen.emit_fiddle_read_f64(fret, &d, base);
            });
        }
        _ => {
            // (byte width, signed) for the typed integer load.
            let (width, signed) = match kind {
                ReadKind::I8 => (1, true),
                ReadKind::U8 => (1, false),
                ReadKind::I16 => (2, true),
                ReadKind::U16 => (2, false),
                ReadKind::I32 => (4, true),
                ReadKind::U32 => (4, false),
                ReadKind::I64 => (8, true),
                ReadKind::U64 => (8, false),
                ReadKind::F64 => unreachable!(),
            };
            ir.inline(move |r#gen, _, labels, _| {
                let d = r#gen.deopt_label(labels, deopt, DeoptCause::Value(GP::Rdi));
                r#gen.emit_fiddle_read_int(width, signed, &d);
            });
            state.def_reg2acc_fixnum(ir, GP::Rax, dst);
        }
    }
    true
}

#[derive(Clone, Copy)]
enum WriteKind {
    /// Byte width, and whether the C type is signed.
    Int(u8, bool),
    F64,
}

fn fiddle_write_inline(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() || callsite.pos_num != 3 {
        return false;
    }
    let CallSiteInfo { args, dst, .. } = *callsite;

    let Some(ty_lit) = state.is_fixnum_literal(args + 1usize) else {
        return false;
    };
    let kind = match ty_lit.get() {
        TYPE_CHAR => WriteKind::Int(1, true),
        TYPE_UCHAR | TYPE_BOOL => WriteKind::Int(1, false),
        TYPE_SHORT => WriteKind::Int(2, true),
        TYPE_USHORT => WriteKind::Int(2, false),
        TYPE_INT => WriteKind::Int(4, true),
        TYPE_UINT => WriteKind::Int(4, false),
        TYPE_LONG | TYPE_LONG_LONG => WriteKind::Int(8, true),
        TYPE_VOIDP | TYPE_ULONG | TYPE_ULONG_LONG => WriteKind::Int(8, false),
        TYPE_DOUBLE => WriteKind::F64,
        _ => return false,
    };

    let val_slot = args + 2usize;

    match kind {
        WriteKind::F64 => {
            // `load_fpr` destroys rdi: a value that is not already in an fpr
            // is converted through it. So the value reaches its register
            // before the address is put in rdi, never after.
            let xsrc = state.load_fpr(ir, val_slot);
            state.load_fixnum(ir, args, GP::Rdi);
            let deopt = ir.new_deopt(state);
            ir.inline(move |r#gen, _, labels, base| {
                let d = r#gen.deopt_label(labels, deopt, DeoptCause::Value(GP::Rdi));
                r#gen.emit_fiddle_write_f64(xsrc, &d, base);
            });
        }
        WriteKind::Int(width, signed) => {
            // A type narrower than 64 bits takes what `NUM2INT` /
            // `NUM2UINT` do; the builtin raises for the rest. Every fixnum
            // fits a 64-bit type.
            let check_range =
                width < 8 && !super::io_buffer::constant_fits_write_window(state, val_slot, signed);
            state.load_fixnum(ir, args, GP::Rdi);
            state.load_fixnum(ir, val_slot, GP::Rsi);
            let deopt = ir.new_deopt(state);
            ir.inline(move |r#gen, _, labels, _| {
                let d = r#gen.deopt_label(labels, deopt, DeoptCause::Value(GP::Rdi));
                r#gen.emit_fiddle_write_int(width, signed, check_range, &d);
            });
        }
    }

    state.def_reg2acc_fixnum(ir, GP::Rax, dst);
    true
}

/// ### Fiddle.___read_string(ptr, len = nil) -> String | nil
///
/// Read a null-terminated C string from `ptr`, looking at no more than `len`
/// bytes when given: the string ends there if there is no NUL before.
/// Returns nil if `ptr` is 0 (NULL).
#[monoruby_builtin]
fn fiddle_read_string(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    len: Option<Value>,
) -> Result<Value> {
    let ptr = arg0.expect_integer(globals)? as u64;
    if ptr != 0
        && let Some(len) = len
        && !len.is_nil()
    {
        let len = len.expect_integer(globals)? as usize;
        // SAFETY: the caller vouches for `len` readable bytes at `ptr`, up to
        // a NUL: `strnlen` reads nothing behind one.
        let bytes = unsafe {
            let len = libc::strnlen(ptr as *const libc::c_char, len);
            std::slice::from_raw_parts(ptr as *const u8, len)
        };
        return Ok(Value::bytes_from_slice(bytes));
    }
    // SAFETY: the caller passes an address it obtained from C and vouches
    // that it points at a live NUL-terminated string.
    Ok(unsafe { cstr_to_value(ptr) })
}

/// ### Fiddle.___read_bytes(ptr, len) -> String
///
/// Read exactly `len` bytes from `ptr` into a binary Ruby String.
#[monoruby_builtin]
fn fiddle_read_bytes(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
) -> Result<Value> {
    let ptr = arg0.expect_integer(globals)? as *const u8;
    let len = arg1.expect_integer(globals)? as usize;
    if ptr.is_null() {
        return Err(MonorubyErr::runtimeerr(
            "Fiddle.___read_bytes: NULL pointer",
        ));
    }
    let slice = unsafe { std::slice::from_raw_parts(ptr, len) };
    Ok(Value::bytes_from_slice(slice))
}

/// ### Fiddle.___write_bytes(ptr, bytes) -> Integer
///
/// Copy a Ruby String's raw bytes to `ptr`.  Returns `ptr`.
#[monoruby_builtin]
fn fiddle_write_bytes(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    bytes_val: Value,
) -> Result<Value> {
    let ptr = arg0.expect_integer(globals)? as *mut u8;
    let src = bytes_val.expect_bytes(globals)?;
    if ptr.is_null() {
        return Err(MonorubyErr::runtimeerr(
            "Fiddle.___write_bytes: NULL pointer",
        ));
    }
    unsafe { std::ptr::copy_nonoverlapping(src.as_ptr(), ptr, src.len()) };
    Ok(arg0)
}

/// ### Fiddle.___str_addr(str) -> Integer
///
/// The address of `str`'s own byte buffer, as `Fiddle::Pointer.to_ptr`
/// hands it out (`Fiddle::Pointer[str]`): the pointer a C function is
/// given when the String is passed for a `TYPE_VOIDP` argument, so what
/// is written through it is what the String reads back. As there, the
/// buffer is NUL-terminated in its spare capacity first, and it stays at
/// this address as long as the String is alive and unmodified -- keeping
/// it alive is the caller's business (`Fiddle::Pointer` holds on to it).
#[monoruby_builtin]
fn fiddle_str_addr(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    val: Value,
) -> Result<Value> {
    if val.is_rstring_inner().is_none() {
        return Err(MonorubyErr::no_implicit_conversion(
            globals,
            val,
            crate::STRING_CLASS,
        ));
    }
    let ptr = fiddle_buffer(val);
    Ok(Value::integer(ptr as i64))
}

fn fiddle_buffer(mut v: Value) -> *mut u8 {
    if v.is_process_string() {
        crate::rvalue::fstring::native_ptr(v)
    } else {
        v.as_rstring_inner_mut().nul_terminated_buf_ptr()
    }
}

/// ### Fiddle.___free(ptr)
///
/// Free heap memory allocated by Fiddle.malloc / Kernel.___malloc.
#[monoruby_builtin]
fn fiddle_free(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let ptr = arg0.expect_integer(globals)? as *mut libc::c_void;
    if !ptr.is_null() {
        unsafe { libc::free(ptr) };
    }
    Ok(Value::nil())
}

// ---------------------------------------------------------------------------
// Blocks: C memory that a `Fiddle::Pointer` frees
// ---------------------------------------------------------------------------

/// The payload of a `Fiddle::BlockHandle`: C memory and the function that
/// frees it, which runs when the handle is collected, as CRuby's
/// `Fiddle::Pointer` calls its `freefunc`. The `size` bytes weigh on the
/// malloc-driven GC trigger while the handle has them.
struct FiddleBlock {
    ptr: std::cell::Cell<*mut libc::c_void>,
    size: usize,
    free: unsafe extern "C" fn(*mut libc::c_void),
}

impl FiddleBlock {
    /// Give the memory up: from here on the handle frees nothing. False if
    /// it already had.
    fn disown(&self) -> bool {
        let owned = !self.ptr.replace(std::ptr::null_mut()).is_null();
        if owned {
            alloc::count_external_memory(-(self.size as isize));
        }
        owned
    }
}

impl Drop for FiddleBlock {
    fn drop(&mut self) {
        let ptr = self.ptr.get();
        if self.disown() {
            // SAFETY: whoever made the pointer named `free` as the function
            // that frees the memory at `ptr`, and it has not been called:
            // the handle still had the memory.
            unsafe { (self.free)(ptr) };
        }
    }
}

impl NativeData for FiddleBlock {
    fn mark(&self, _: &mut alloc::Allocator<RValue>) {}
    fn as_any(&self) -> &dyn std::any::Any {
        self
    }
    fn as_any_mut(&mut self) -> &mut dyn std::any::Any {
        self
    }
}

/// `Fiddle::ClosureHandle` and `Fiddle::BlockHandle`, which
/// `Kernel.__fiddle_setup` defines: the primitives that make one are
/// methods of the module it was handed, so they exist by then.
fn handle_classes() -> (ClassId, ClassId) {
    crate::vm::FIDDLE_HANDLE_CLASSES
        .get()
        .unwrap_or((OBJECT_CLASS, OBJECT_CLASS))
}

/// ### Fiddle.___block_new(ptr, size, free) -> BlockHandle
///
/// A handle that calls the C function at `free` with `ptr` when it is
/// collected, unless `___block_disown` was called on it. `size` is only
/// counted.
#[monoruby_builtin]
fn fiddle_block_new(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    ptr: Value,
    size: Value,
    free: Value,
) -> Result<Value> {
    let ptr = integer_arg_to_i64(globals, ptr)? as usize as *mut libc::c_void;
    let size = size.expect_integer(globals)?.max(0) as usize;
    let free = integer_arg_to_i64(globals, free)? as usize;
    if free == 0 {
        return Err(MonorubyErr::runtimeerr(
            "Fiddle.___block_new: NULL function",
        ));
    }
    // SAFETY: the caller of this low-level primitive passes the address of
    // a C function that takes a pointer; it is not NULL.
    let free =
        unsafe { std::mem::transmute::<usize, unsafe extern "C" fn(*mut libc::c_void)>(free) };
    if !ptr.is_null() {
        alloc::count_external_memory(size as isize);
    }
    Ok(Value::new_native(
        handle_classes().1,
        Box::new(FiddleBlock {
            ptr: std::cell::Cell::new(ptr),
            size,
            free,
        }),
    ))
}

/// ### Fiddle.___block_disown(handle) -> bool
///
/// Take the memory from the handle, so that it does not free it. False if
/// it had been taken before.
#[monoruby_builtin]
fn fiddle_block_disown(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    v: Value,
) -> Result<Value> {
    let Some(block) = v.try_native::<FiddleBlock>() else {
        return Err(MonorubyErr::typeerr(format!(
            "wrong argument type {} (expected Fiddle::BlockHandle)",
            v.get_real_class_name(&globals.store)
        )));
    };
    Ok(Value::bool(block.disown()))
}

/// Low byte of a Symbol's `VALUE` in the C API layer, as in CRuby; the ID
/// is above it.
const CAPI_SYMBOL_FLAG: u64 = 0x0c;

/// ### Fiddle.___value_to_word(object) -> Integer
///
/// The `VALUE` a C extension gets for `object`: the word of the C API layer
/// (`R` in monoruby_capi/src/capi.c), which has CRuby's layout.
#[monoruby_builtin]
fn fiddle_value_to_word(
    _vm: &mut Executor,
    _globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    v: Value,
) -> Result<Value> {
    let word: u64 = match v.id() {
        FALSE_VALUE => 0x00,
        TRUE_VALUE => 0x14,
        id => match v.try_symbol() {
            Some(sym) => (u32::from(sym) as u64) << 8 | CAPI_SYMBOL_FLAG,
            None => id,
        },
    };
    Ok(Value::integer(word as i64))
}

/// ### Fiddle.___word_to_value(word) -> object
///
/// The object of a `VALUE` ([`fiddle_value_to_word`]), an ArgumentError
/// for a word that is none: an address is looked up in the heap.
#[monoruby_builtin]
fn fiddle_word_to_value(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    word: Value,
) -> Result<Value> {
    let word = integer_arg_to_i64(globals, word)? as u64;
    let v = match word {
        0x00 => Some(Value::bool(false)),
        0x14 => Some(Value::bool(true)),
        NIL_VALUE => Some(Value::nil()),
        _ if word & 0b01 != 0 || word & 0b11 == 0b10 => Some(Value::from_u64(word)),
        _ if word & 0xff == CAPI_SYMBOL_FLAG => u32::try_from(word >> 8)
            .ok()
            .and_then(IdentId::try_from_raw)
            .map(Value::symbol),
        _ => super::object_space::object_at(word as usize),
    };
    v.ok_or_else(|| MonorubyErr::argumenterr(format!("0x{word:x} is not the VALUE of an object")))
}

// ---------------------------------------------------------------------------
// Module initialisation
// ---------------------------------------------------------------------------

// ---------------------------------------------------------------------------
// Closures: a C function pointer that calls a Ruby callable
//
// `___closure_new(arg_codes, ret_code, callable)` makes a libffi closure and
// wraps it in a native object (`Fiddle::ClosureHandle`) that owns it and
// marks the callable; `___closure_addr` is the function pointer to hand to C,
// valid for as long as the handle is alive and not `___closure_free`d. The
// Ruby layers (`Fiddle::Closure` in stdlib/fiddle.rb, FFI callbacks in
// gem/ffi_c.rb) convert the raw arguments (Integers and Floats) to their own
// objects and the result back.
//
// A callback runs Ruby only on a Ruby thread that is inside a call into C:
// a foreign call (`___invoke` / `___call`), which is what synchronous C
// APIs (`qsort`, libvips' `vips_argument_map`) do, or a method of an
// extension (#2608: a closure's address handed to a C function of another
// gem). Each such call registers the `Executor` and `Globals` it runs on
// as its fiber's callback target for its duration (`call_with_cif`,
// `ext::enter`), innermost last.
//
// A region that releases the GVL (a function declared blocking, an
// extension's `rb_thread_call_without_gvl`) hides the target
// (`hide_callback_target`), and a callback from there takes the GVL back
// for as long as it runs (`call_with_gvl`, #3005), as CRuby's does. A
// callback from a thread that is no Ruby thread finds neither: a closure
// of `FFI`'s hands it to a Ruby thread and waits for it, as ffi_c.so's do
// (`ForeignCall`); any other warns once and returns 0.
//
// The calls into C a fiber is inside are that fiber's own: a fiber can be
// switched away from in the middle of one (a block an extension's `each`
// yields to, driven by `Enumerator#next`), and the fiber that runs next
// must neither see it nor leave its own behind. So they are kept in the
// fiber's `Executor` (`Executor::callback_scope`), and what is
// thread-local is only which `Executor` is running (`RUNNING`), noted by
// every call into C and every fiber switch.
//
// A Ruby exception (or `break` / `throw`) cannot unwind the C frames between
// the closure and the call into C. It is stashed in the `Executor`
// (`stash_callback_error`, where the collector sees it), the callback
// returns 0, later callbacks of the same call return 0 without running
// Ruby, and the call raises it once it returns — what the sqlite3
// extension does for `create_function`. CRuby unwinds those C frames at
// once (a `longjmp`), so there the rest of the C function does not run.
// ---------------------------------------------------------------------------

/// The interpreter a thread that is inside C can be called back into. The
/// `vm` and `globals` words of an `MrContext` are one of these, so an
/// extension call registers the context it has built anyway.
#[repr(C)]
pub(crate) struct CallbackTarget {
    vm: *mut Executor,
    globals: *mut Globals,
}

/// A foreign call Fiddle made, or a call that released the GVL.
struct FiddleCall {
    target: CallbackTarget,
    /// For an extension's call that released the GVL: which.
    blocking: Option<BlockingCall>,
    /// Where an exception leaves the C function to: [`ffi_call_landing`]'s
    /// (null: this call has released the GVL).
    landing: std::cell::Cell<*mut c_void>,
}

/// The calls into C a fiber is inside.
#[derive(Clone, Copy, Debug)]
pub(crate) struct CallbackScope {
    /// The innermost call into C not yet returned from (null: none). Its
    /// address also names the call
    /// (`Executor::stash_callback_error`).
    target: *const CallbackTarget,
    /// The innermost of them that is a [`FiddleCall`].
    fiddle: *const FiddleCall,
}

impl CallbackScope {
    pub(crate) const NONE: Self = Self {
        target: std::ptr::null(),
        fiddle: std::ptr::null(),
    };
}

thread_local! {
    /// The `Executor` running on this thread: the one the thread started
    /// with, or that of the last call into C or fiber switch (null: none
    /// yet or no longer, or the thread has released the GVL).
    static RUNNING: std::cell::Cell<*mut Executor> =
        const { std::cell::Cell::new(std::ptr::null_mut()) };
    /// The last number `callback_context` gave out.
    static CALLBACK_SERIAL: std::cell::Cell<u64> = const { std::cell::Cell::new(0) };
    /// `errno` as the last foreign call of this thread left it
    /// (`Fiddle.last_error`, `FFI.errno`): by the time Ruby code asks, the
    /// interpreter's own system calls have overwritten the real one.
    static LAST_ERRNO: std::cell::Cell<i32> = const { std::cell::Cell::new(0) };
}

/// The fiber of `vm` is about to call into C on `target`'s interpreter
/// (its own), holding the GVL: closures called from there run Ruby on it.
/// Returns the target to put back with [`leave_foreign`] when the call
/// returns.
///
/// `target` must stay valid, and its interpreter untouched by the caller,
/// until then.
#[inline(always)]
pub(crate) fn enter_foreign(
    vm: &mut Executor,
    target: *const CallbackTarget,
) -> *const CallbackTarget {
    RUNNING.with(|c| c.set(vm));
    std::mem::replace(&mut vm.callback_scope.target, target)
}

/// The call into C that [`enter_foreign`] announced has returned.
#[inline(always)]
pub(crate) fn leave_foreign(vm: &mut Executor, outer: *const CallbackTarget) {
    vm.callback_scope.target = outer;
}

/// Hides the interpreter from this thread's callbacks for as long as it
/// lives: the thread is about to release the GVL, and a callback made
/// from the C code it runs meanwhile must not touch the interpreter.
pub(crate) struct HiddenCallbackTarget(*mut Executor);

pub(crate) fn hide_callback_target() -> HiddenCallbackTarget {
    HiddenCallbackTarget(RUNNING.with(|c| c.replace(std::ptr::null_mut())))
}

impl Drop for HiddenCallbackTarget {
    fn drop(&mut self) {
        RUNNING.with(|c| c.set(self.0));
    }
}

/// The fiber of `vm` runs on this thread from here on: a fiber switch is
/// about to go to it, or has come back to it. (A fiber that yields or
/// ends gives no notice, a compiled `Fiber.yield` being a jump: the side
/// it returns to says so.) Also for the root executor of a thread
/// (`Executor::init_stack_limit`).
#[inline(always)]
pub(crate) fn fiber_running(vm: &mut Executor) {
    RUNNING.with(|c| c.set(vm));
}

/// The `Executor` running on this thread (`RUNNING`).
pub(crate) fn running_executor() -> Option<std::ptr::NonNull<Executor>> {
    std::ptr::NonNull::new(RUNNING.with(|c| c.get()))
}

/// Forgets the `Executor` running on this thread when it goes out of
/// scope. For whoever owns a thread's root `Executor`: C code can still
/// ask for it once Ruby is over (a function registered with `atexit`, or
/// a signal handler).
pub(crate) struct ForgetRunning;

impl Drop for ForgetRunning {
    fn drop(&mut self) {
        RUNNING.with(|c| c.set(std::ptr::null_mut()));
    }
}

fn save_errno() {
    let e = std::io::Error::last_os_error().raw_os_error().unwrap_or(0);
    LAST_ERRNO.with(|c| c.set(e));
}

/// ### Fiddle.___last_errno -> Integer
#[monoruby_builtin]
fn fiddle_last_errno(_: &mut Executor, _: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::integer(LAST_ERRNO.with(|c| c.get()) as i64))
}

/// ### Fiddle.___set_errno(errno) -> Integer
///
/// Set the C `errno` of this thread (ffi_c.so's `FFI::LastError.error=`,
/// which leaves what `error` answers alone).
#[monoruby_builtin]
fn fiddle_set_errno(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    errno: Value,
) -> Result<Value> {
    let e = errno.coerce_to_int_i64(vm, globals)? as i32;
    // SAFETY: the address of this thread's `errno`.
    unsafe {
        #[cfg(target_os = "linux")]
        {
            *libc::__errno_location() = e;
        }
        #[cfg(target_os = "macos")]
        {
            *libc::__error() = e;
        }
    }
    #[cfg(not(any(target_os = "linux", target_os = "macos")))]
    let _ = e;
    Ok(errno)
}

/// ### Fiddle.___set_last_errno(errno) -> Integer
#[monoruby_builtin]
fn fiddle_set_last_errno(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    errno: Value,
) -> Result<Value> {
    let e = errno.coerce_to_int_i64(vm, globals)? as i32;
    LAST_ERRNO.with(|c| c.set(e));
    Ok(errno)
}

/// The interpreter this thread may call back into, when it is inside a
/// call into C that holds the GVL, and a number naming that call. For C
/// code that is not one of Fiddle's own closures: a function of a C-API
/// extension that Fiddle or a method of another extension (#3086) called
/// through a pointer (`MrApi::foreign_ctx`).
///
/// The number is given out here, the first time it is asked for, so that
/// the calls nobody asks about, nearly all, do not pay for one.
pub(crate) fn callback_context() -> Option<(*mut Executor, *mut Globals, u64)> {
    let target = callback_target()?;
    let call = target as *const CallbackTarget as usize;
    // SAFETY: the caller of the call into C holds the executor exclusively
    // and does not touch it until it returns.
    let serial = unsafe { &mut *target.vm }.callback_serial(call, || {
        CALLBACK_SERIAL.with(|s| {
            s.set(s.get() + 1);
            s.get()
        })
    });
    Some((target.vm, target.globals, serial))
}

/// The innermost call into C, when an extension's method made it (its
/// `MrContext`'s `vm` word) and not Fiddle.
pub(crate) fn extension_target() -> Option<*const CallbackTarget> {
    let target: *const CallbackTarget = callback_target()?;
    running_fiddle_call().is_none().then_some(target)
}

/// The innermost call into C, when Fiddle made it, or it is one that
/// released the GVL.
fn running_fiddle_call() -> Option<&'static FiddleCall> {
    let target = callback_target()?;
    // SAFETY: as in `callback_target`.
    let call = unsafe { (*target.vm).callback_scope.fiddle.as_ref() }?;
    std::ptr::eq(&call.target, target).then_some(call)
}

/// The machine-stack address of what the innermost call into C has
/// registered, which is above all the frames of the C code it runs, and the
/// interpreter's `Globals`.
pub(crate) fn innermost_call() -> Option<(usize, *mut Globals)> {
    let target = callback_target()?;
    Some((std::ptr::from_ref(target).addr(), target.globals))
}

/// The innermost call into C as one more layer, when Fiddle made it and
/// holds the GVL: what an exception raised in its C function leaves it by
/// (`MrApi::running_layer`).
pub(crate) fn landing_layer() -> Option<*const MrLayer> {
    unsafe extern "C" fn cur() -> *mut c_void {
        std::ptr::null_mut()
    }
    unsafe extern "C" fn set_cur(_: *mut c_void) {}
    unsafe extern "C" fn leave() {
        let call = running_fiddle_call().expect("`landing_layer` has just found it");
        // SAFETY: `ffi_call_landing` is running, and the frames up to it are
        // C's and libffi's.
        unsafe { leap(call.landing.get()) }
    }
    static LANDING: MrLayer = MrLayer {
        cur,
        set_cur,
        leave,
    };
    (!running_fiddle_call()?.landing.get().is_null()).then_some(&raw const LANDING)
}

/// Have `f(data)` run when the call into C that [`callback_context`]
/// tells of returns (`MrApi::foreign_return`). False outside one.
pub(crate) fn on_foreign_return(f: unsafe extern "C" fn(*mut c_void), data: *mut c_void) -> bool {
    let Some(target) = callback_target() else {
        return false;
    };
    let call = target as *const CallbackTarget as usize;
    // SAFETY: as in `callback_context`.
    unsafe { &mut *target.vm }.note_callback_return(call, f, data);
    true
}

impl FiddleCall {
    fn new(vm: &mut Executor, globals: &mut Globals, blocking: Option<BlockingCall>) -> Self {
        Self {
            target: CallbackTarget {
                vm: vm as *mut _,
                globals: globals as *mut _,
            },
            blocking,
            landing: std::cell::Cell::new(std::ptr::null_mut()),
        }
    }

    /// The call is about to be made: the innermost call into C of this
    /// fiber until [`Self::leave`], so that nested foreign calls (a
    /// callback that calls C again) unwind correctly. `self` must stay
    /// where it is until then.
    #[inline(always)]
    fn enter(&self, vm: &mut Executor) -> CallbackScope {
        RUNNING.with(|c| c.set(vm));
        std::mem::replace(
            &mut vm.callback_scope,
            CallbackScope {
                target: &self.target,
                fiddle: self,
            },
        )
    }

    /// The call has returned: what a callback raised, for the caller to
    /// raise. (An error is the rare case and a `MonorubyErr` is large:
    /// only move one when there is one.)
    #[inline(always)]
    fn leave(&self, vm: &mut Executor, outer: CallbackScope) -> Option<MonorubyErr> {
        vm.callback_scope = outer;
        if vm.has_callback_notes() {
            vm.take_callback_error(&self.target as *const CallbackTarget as usize)
        } else {
            None
        }
    }
}

/// Run a foreign call as [`call_with_cif`] does, but by `call`, which
/// releases the GVL for the C code it runs: callbacks made from there take
/// it back ([`call_with_gvl`]).
pub(crate) fn with_blocking_context(
    vm: &mut Executor,
    globals: &mut Globals,
    blocking: Option<BlockingCall>,
    call: impl FnOnce(&mut Executor) -> i64,
) -> Result<i64> {
    let this = FiddleCall::new(vm, globals, blocking);
    let outer = this.enter(vm);
    let res = call(vm);
    match this.leave(vm, outer) {
        Some(err) => Err(err),
        None => Ok(res),
    }
}

/// The innermost call into C of the fiber running on this thread, if the
/// thread holds the GVL.
#[inline]
fn callback_target() -> Option<&'static CallbackTarget> {
    // SAFETY: the executor of the fiber running on this thread, set by the
    // call into C a callback comes from and by every fiber switch since;
    // and the target registered by a call into C of that fiber which has
    // not returned (it outlives the callback, not more).
    unsafe {
        let vm = RUNNING.with(|c| c.get()).as_ref()?;
        vm.callback_scope.target.as_ref()
    }
}

/// Run `f`, a callback made from the C code of `target`'s call, and keep
/// its error for that call to raise. Whether `f` ran and did not fail.
///
/// `f` gets raw pointers, and no `&mut` of the two is live while it runs:
/// one that runs C code ([`call_with_gvl`]) has them modified behind its
/// back, through the `MrContext` that code finds for itself. A `&mut`
/// parameter would tell the compiler that this does not happen, and it did
/// use the `has_error()` read here for the error taken after the C code
/// had raised (#3027).
#[inline]
fn call_back(
    target: &CallbackTarget,
    f: impl FnOnce(*mut Executor, *mut Globals) -> Result<()>,
) -> bool {
    let call = target as *const CallbackTarget as usize;
    let (vm, globals) = (target.vm, target.globals);
    // After a callback of this call has failed, and under an extension's
    // method that goes on after a C API function has: Ruby does not run.
    // SAFETY: the caller of the call into C holds the executor exclusively
    // and does not touch it until it returns. (The same below.)
    if unsafe { (*vm).callback_failed(call) || (*vm).has_error() } {
        return false;
    }
    match f(vm, globals) {
        Ok(()) => true,
        Err(err) => {
            // SAFETY: as above; `f` has returned.
            unsafe { (*vm).stash_callback_error(call, err) };
            false
        }
    }
}

/// Run `f` as [`call_back`] does, from C code that this thread runs with
/// the GVL released: the GVL is taken back for it. `None` when the thread
/// is not inside such a call; otherwise with the extension's call it is
/// (none for one of Fiddle's).
pub(crate) fn call_with_gvl(
    f: impl FnOnce(*mut Executor, *mut Globals) -> Result<()>,
) -> Option<(bool, Option<BlockingCall>)> {
    use crate::scheduler;
    scheduler::with_gvl_again(|| {
        // None: a system call of the interpreter's own that called back.
        let target = callback_target()?;
        let ok = call_back(target, |vm, globals| {
            f(vm, globals)?;
            // SAFETY: `call_back`'s pointers, and `f` has returned.
            let (vm, globals) = unsafe { (&mut *vm, &mut *globals) };
            // What was queued since the last poll point: the thread is
            // about to block again, where it would be noticed late.
            let cur = scheduler::current_thread(vm);
            scheduler::deliver_pending_now(vm, globals, cur, true)
        });
        // SAFETY: the fiber is the one that released the GVL, and its
        // innermost call into C is the one that did (`in_foreign_call`).
        let blocking = unsafe { (*(*target.vm).callback_scope.fiddle).blocking };
        Some((ok, blocking))
    })?
}

/// What a closure calls: the Ruby callable and its C signature.
struct ClosureData {
    callable: Value,
    arg_codes: Vec<i64>,
    ret_code: i64,
    /// The write end of the pipe on which `FFI`'s dispatcher thread waits
    /// for the [`ForeignCall`]s of this closure (`FFI::AsyncDispatcher`,
    /// which `callable` keeps alive).
    dispatcher: Option<i32>,
}

/// A call of a closure on a thread that is no Ruby thread, which cannot run
/// Ruby. It lies on that thread's stack: the thread sends its address to
/// the dispatcher and sleeps until a Ruby thread has run it
/// ([`fiddle_foreign_run`]).
struct ForeignCall {
    cif: *const libffi::low::ffi_cif,
    result: *mut u64,
    args: *const *const c_void,
    data: *const ClosureData,
    done: std::sync::Mutex<bool>,
    cond: std::sync::Condvar,
}

impl ForeignCall {
    /// Send the call to the dispatcher that reads `fd` and wait until it
    /// has been run. False if it could not be sent.
    fn dispatch(&self, fd: i32) -> bool {
        let addr = (self as *const Self as usize).to_ne_bytes();
        // SAFETY: a write of a local; one this short goes into a pipe whole.
        while unsafe { libc::write(fd, addr.as_ptr() as *const _, addr.len()) } < 0 {
            if std::io::Error::last_os_error().kind() != std::io::ErrorKind::Interrupted {
                return false;
            }
        }
        let done = self.done.lock().unwrap();
        drop(self.cond.wait_while(done, |done| !*done).unwrap());
        true
    }
}

/// ### Fiddle.___foreign_run(address) -> nil
///
/// Run a callback made on a thread Ruby did not create, on this one, and
/// let that thread go on. `address` is what the dispatcher read from the
/// pipe given to `___closure_new`, and good for one call.
#[monoruby_builtin]
fn fiddle_foreign_run(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    addr: i64,
) -> Result<Value> {
    // SAFETY: a `ForeignCall` whose thread stays in `dispatch` until `done`,
    // and with it libffi's arguments and result; its closure is one C still
    // calls, so the program keeps it.
    let call = unsafe { &*(addr as usize as *const ForeignCall) };
    let res = unsafe {
        run_closure(
            vm,
            globals,
            &*call.cif,
            &mut *call.result,
            call.args,
            &*call.data,
        )
    };
    // Also when the callback raised or its thread was killed: the C thread
    // gets 0. Notified under the lock, since `call` is gone once the other
    // side has it.
    let mut done = call.done.lock().unwrap();
    *done = true;
    call.cond.notify_one();
    drop(done);
    res?;
    Ok(Value::nil())
}

/// The payload of a `Fiddle::ClosureHandle`. `closure` borrows `data`
/// (libffi hands the closure's userdata back to `closure_handler`), so it is
/// declared first and dropped first.
struct FiddleClosure {
    closure: std::cell::RefCell<Option<libffi::middle::Closure<'static>>>,
    data: Box<ClosureData>,
}

impl NativeData for FiddleClosure {
    fn mark(&self, alloc: &mut alloc::Allocator<RValue>) {
        crate::alloc::GC::mark(&self.data.callable, alloc);
    }
    fn as_any(&self) -> &dyn std::any::Any {
        self
    }
    fn as_any_mut(&mut self) -> &mut dyn std::any::Any {
        self
    }
}

impl FiddleClosure {
    fn code_addr(&self) -> u64 {
        match &*self.closure.borrow() {
            Some(c) => *c.code_ptr() as usize as u64,
            None => 0,
        }
    }
}

/// The raw C value of argument `i` as a Ruby Integer or Float.
///
/// SAFETY: `arg` points at a value of the C type `code` names, as libffi
/// promises for a closure built from that signature.
unsafe fn closure_arg_to_value(arg: *const c_void, code: i64, size: usize) -> Value {
    unsafe {
        match code {
            TYPE_CHAR => Value::integer(*(arg as *const i8) as i64),
            TYPE_UCHAR => Value::integer(*(arg as *const u8) as i64),
            TYPE_SHORT => Value::integer(*(arg as *const i16) as i64),
            TYPE_USHORT => Value::integer(*(arg as *const u16) as i64),
            TYPE_BOOL => Value::bool(*(arg as *const u8) != 0),
            TYPE_INT => Value::integer(*(arg as *const i32) as i64),
            TYPE_UINT => Value::integer(*(arg as *const u32) as i64),
            TYPE_LONG | TYPE_LONG_LONG => Value::integer(*(arg as *const i64)),
            TYPE_ULONG | TYPE_ULONG_LONG | TYPE_VOIDP => {
                Value::integer_from_u64(*(arg as *const u64))
            }
            TYPE_FLOAT => Value::float(*(arg as *const f32) as f64),
            TYPE_DOUBLE => Value::float(*(arg as *const f64)),
            TYPE_LONG_DOUBLE => LongDouble::read(arg as *const u8).to_value(),
            TYPE_STRUCT => {
                Value::bytes_from_slice(std::slice::from_raw_parts(arg as *const u8, size))
            }
            _ => Value::nil(),
        }
    }
}

/// Store the callable's result in libffi's return buffer. Integral results
/// narrower than a register are widened to `ffi_arg`, as libffi requires.
///
/// SAFETY: `result` is libffi's return buffer for a closure whose return
/// type is `code` (at least `ffi_arg`-sized for the integral types).
unsafe fn store_closure_result(
    vm: &mut Executor,
    globals: &mut Globals,
    result: *mut u64,
    code: i64,
    size: usize,
    val: Value,
) -> Result<()> {
    if code == TYPE_VOID {
        return Ok(());
    }
    if code == TYPE_STRUCT {
        // Its bytes; anything else leaves the zeros that are there.
        if let Some(bytes) = val.is_rstring_inner() {
            let bytes = bytes.as_bytes();
            let len = bytes.len().min(size);
            unsafe { std::ptr::copy_nonoverlapping(bytes.as_ptr(), result as *mut u8, len) };
        }
        return Ok(());
    }
    let bits: u64 = match value_to_carg(vm, globals, val, code)? {
        CArg::I8(v) => v as i64 as u64,
        CArg::U8(v) => v as u64,
        CArg::I16(v) => v as i64 as u64,
        CArg::U16(v) => v as u64,
        CArg::I32(v) => v as i64 as u64,
        CArg::U32(v) => v as u64,
        CArg::I64(v) => v as u64,
        CArg::U64(v) => v,
        CArg::F32(v) => {
            unsafe { *(result as *mut f32) = v };
            return Ok(());
        }
        CArg::F64(v) => v.to_bits(),
        CArg::LongDouble(v) => {
            unsafe { v.write(result as *mut u8) };
            return Ok(());
        }
        CArg::Struct(_) => unreachable!(),
    };
    unsafe { *result = bits };
    Ok(())
}

unsafe extern "C" fn closure_handler(
    cif: &libffi::low::ffi_cif,
    result: &mut u64,
    args: *const *const c_void,
    data: &ClosureData,
) {
    if data.ret_code == TYPE_STRUCT {
        // The caller's own struct, maybe, which may be shorter than a word.
        // SAFETY: libffi's buffer for a result of the closure's type.
        unsafe { std::ptr::write_bytes(result as *mut u64 as *mut u8, 0, (*cif.rtype).size) };
    } else {
        *result = 0;
    }
    let f = |vm: *mut Executor, globals: *mut Globals| {
        // SAFETY: `call_back`'s pointers, which only `run_closure` uses
        // until it returns; libffi's own arguments, for a closure of this
        // signature.
        unsafe { run_closure(&mut *vm, &mut *globals, cif, result, args, data) }
    };
    if let Some(target) = callback_target() {
        call_back(target, f);
    } else if call_with_gvl(f).is_none() {
        let call = ForeignCall {
            cif,
            result,
            args,
            data,
            done: std::sync::Mutex::new(false),
            cond: std::sync::Condvar::new(),
        };
        if data.dispatcher.is_some_and(|fd| call.dispatch(fd)) {
            return;
        }
        static WARNED: std::sync::Once = std::sync::Once::new();
        WARNED.call_once(|| {
            eprintln!(
                "monoruby: a C callback was called from a thread that is not in a foreign \
                 call or an extension's method (a thread Ruby did not create); it was not \
                 run and returned 0"
            );
        });
    }
}

/// SAFETY: as [`closure_handler`]'s, called by libffi.
#[inline(always)]
unsafe fn run_closure(
    vm: &mut Executor,
    globals: &mut Globals,
    cif: &libffi::low::ffi_cif,
    result: &mut u64,
    args: *const *const c_void,
    data: &ClosureData,
) -> Result<()> {
    let n = data.arg_codes.len();
    let mut argv = Vec::with_capacity(n);
    for (i, &code) in data.arg_codes.iter().enumerate() {
        // SAFETY: libffi passes one pointer per declared argument.
        let v = unsafe {
            closure_arg_to_value(*args.add(i), code, (**cif.arg_types.add(i)).size)
        };
        vm.temp_push(v);
        argv.push(v);
    }
    let res = vm.invoke_method_inner(
        globals,
        IdentId::get_id("call"),
        data.callable,
        &argv,
        None,
        None,
    );
    for _ in 0..n {
        vm.temp_pop();
    }
    // SAFETY: libffi's return buffer; written only on success.
    unsafe { store_closure_result(vm, globals, result, data.ret_code, (*cif.rtype).size, res?) }
}

/// ### Fiddle.___closure_new(arg_codes, ret_code, callable, dispatcher = nil) -> ClosureHandle
///
/// `dispatcher` is the file descriptor to which a call from a thread Ruby
/// did not create is sent ([`ForeignCall`]).
#[monoruby_builtin]
fn fiddle_closure_new(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
    callable: Value,
    dispatcher: Option<i64>,
) -> Result<Value> {
    let codes_ary = arg0.expect_array_ty(globals)?;
    let (arg_codes, arg_types) = c_arg_types(globals, codes_ary)?;
    let (ret_code, ret_type) = c_type(globals, arg1, true)?;
    let cif = new_cif(arg_types, ret_type, None)?;
    let data = Box::new(ClosureData {
        callable,
        arg_codes,
        ret_code,
        dispatcher: dispatcher.map(|fd| fd as i32),
    });
    // SAFETY: `data` is boxed and owned by the same `FiddleClosure` as the
    // closure, which is dropped first (field order), so the reference never
    // outlives what it points to.
    let data_ref: &'static ClosureData = unsafe { &*(&*data as *const ClosureData) };
    let closure = libffi::middle::Closure::new(cif, closure_handler, data_ref);
    let class_id = handle_classes().0;
    Ok(Value::new_native(
        class_id,
        Box::new(FiddleClosure {
            closure: std::cell::RefCell::new(Some(closure)),
            data,
        }),
    ))
}

fn expect_closure<'a>(globals: &Globals, v: &'a Value) -> Result<&'a FiddleClosure> {
    v.try_native::<FiddleClosure>().ok_or_else(|| {
        MonorubyErr::typeerr(format!(
            "wrong argument type {} (expected Fiddle::ClosureHandle)",
            v.get_real_class_name(&globals.store)
        ))
        .quoting(&globals.store, *v)
    })
}

/// ### Fiddle.___closure_addr(handle) -> Integer
///
/// The function pointer, or 0 once the closure has been freed.
#[monoruby_builtin]
fn fiddle_closure_addr(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    v: Value,
) -> Result<Value> {
    Ok(Value::integer_from_u64(
        expect_closure(globals, &v)?.code_addr(),
    ))
}

/// ### Fiddle.___closure_free(handle) -> nil
///
/// Release the closure now rather than when the handle is collected. As in
/// CRuby, calling the function pointer afterwards is undefined.
#[monoruby_builtin]
fn fiddle_closure_free(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    v: Value,
) -> Result<Value> {
    expect_closure(globals, &v)?.closure.borrow_mut().take();
    Ok(Value::nil())
}

pub(super) fn init(globals: &mut Globals, kernel: ClassId) {
    globals.define_builtin(
        kernel,
        builtin_sig("__fiddle_setup", FIDDLE_SETUP_SIG).class_method(),
    );
}

/// ### Kernel.__fiddle_setup(fiddle) -> nil
///
/// Put the native-call primitives (`___call`, `___read`, …), the handle
/// classes and the `SIZEOF_*` constants on the module *fiddle*.
///
/// `Fiddle` is no constant until `require "fiddle"`, as in CRuby, where a
/// program asks `defined?(Fiddle)` whether the library is loaded (#3283):
/// stdlib/fiddle.rb opens the module and hands it here, as the json gem's
/// stand-ins hand their classes to `String.__json_setup_parser`.
#[monoruby_builtin]
fn fiddle_setup(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    fiddle: Value,
) -> Result<Value> {
    let Some(fiddle) = fiddle.is_class_or_module() else {
        return Err(MonorubyErr::wrong_argument_type(
            &globals.store,
            fiddle,
            "Module",
        ));
    };
    define_primitives(globals, fiddle.id());
    Globals::class_version_inc();
    Ok(Value::nil())
}

fn define_primitives(globals: &mut Globals, fiddle: ClassId) {
    // Low-level primitives used by stdlib/fiddle.rb and gem/ffi_c.rb.
    //
    // This is *the* shared native-call API of monoruby: `Fiddle` owns the
    // primitives, and every higher-level facade (Fiddle's own Ruby classes,
    // FFI in gem/ffi_c.rb, and the FFI-free bridges such as
    // gem/sqlite3/sqlite3_native.rb) is a thin Ruby layer on top of it.
    // Registering them once here also means the JIT inliners below
    // (`___read` / `___write`) benefit every caller rather than just Fiddle.
    globals.define_builtin(
        fiddle,
        builtin_sig("___call", FIDDLE_CALL_SIG).module_function(),
    );
    // Closures (C function pointers that call a Ruby callable).
    let object = globals.store.object_class();
    let closure = globals.define_class("ClosureHandle", object, fiddle).id();
    // C memory freed with the object that holds it.
    let block = globals.define_class("BlockHandle", object, fiddle).id();
    crate::vm::FIDDLE_HANDLE_CLASSES.set(Some((closure, block)));
    globals.define_builtin(
        fiddle,
        builtin_sig("___closure_new", FIDDLE_CLOSURE_NEW_SIG).module_function(),
    );
    globals.define_builtin(
        fiddle,
        builtin_sig("___closure_addr", FIDDLE_CLOSURE_ADDR_SIG).module_function(),
    );
    globals.define_builtin(
        fiddle,
        builtin_sig("___foreign_run", FIDDLE_FOREIGN_RUN_SIG).module_function(),
    );
    globals.define_builtin(
        fiddle,
        builtin_sig("___closure_free", FIDDLE_CLOSURE_FREE_SIG).module_function(),
    );
    globals.define_builtin(
        fiddle,
        builtin_sig("___block_new", FIDDLE_BLOCK_NEW_SIG).module_function(),
    );
    globals.define_builtin(
        fiddle,
        builtin_sig("___block_disown", FIDDLE_BLOCK_DISOWN_SIG).module_function(),
    );
    globals.define_builtin(
        fiddle,
        builtin_sig("___value_to_word", FIDDLE_VALUE_TO_WORD_SIG).module_function(),
    );
    globals.define_builtin(
        fiddle,
        builtin_sig("___word_to_value", FIDDLE_WORD_TO_VALUE_SIG).module_function(),
    );
    // Prepared calls: build the CIF once, then invoke with the arguments
    // passed positionally (no Array, no per-call ffi_prep_cif).
    globals.define_builtin(
        fiddle,
        builtin_sig("___prepare", FIDDLE_PREPARE_SIG).module_function(),
    );
    globals.define_builtin(
        fiddle,
        builtin("___invoke", fiddle_invoke, 1)
            .max(1 + PREPARED_INLINE_ARGS)
            .module_function(),
    );
    globals.define_builtin(
        fiddle,
        builtin_sig("___read", FIDDLE_READ_SIG)
            .module_function()
            .inline(inline_gen2!(fiddle_read_inline)),
    );
    globals.define_builtin(
        fiddle,
        builtin_sig("___write", FIDDLE_WRITE_SIG)
            .module_function()
            .inline(inline_gen2!(fiddle_write_inline)),
    );
    globals.define_builtin(
        fiddle,
        builtin_sig("___read_string", FIDDLE_READ_STRING_SIG).module_function(),
    );
    globals.define_builtin(
        fiddle,
        builtin_sig("___read_bytes", FIDDLE_READ_BYTES_SIG).module_function(),
    );
    globals.define_builtin(
        fiddle,
        builtin_sig("___write_bytes", FIDDLE_WRITE_BYTES_SIG).module_function(),
    );
    globals.define_builtin(
        fiddle,
        builtin_sig("___free", FIDDLE_FREE_SIG).module_function(),
    );
    globals.define_builtin(
        fiddle,
        builtin_sig("___str_addr", FIDDLE_STR_ADDR_SIG).module_function(),
    );

    // dlopen / dlsym / malloc (implementations live in kernel.rs, but they
    // belong to the same primitive set, so expose them here too — a facade
    // then needs no namespace other than `Fiddle`).
    globals.define_builtin(
        fiddle,
        builtin("___dlopen", kernel::dlopen, 1)
            .max(2)
            .module_function(),
    );
    globals.define_builtin_module_func(fiddle, "___dlsym", kernel::dlsym, 2);
    globals.define_builtin_module_func(fiddle, "___dlerror", kernel::dlerror, 0);
    globals.define_builtin_module_func(fiddle, "___last_errno", fiddle_last_errno, 0);
    globals.define_builtin_module_func(fiddle, "___set_last_errno", fiddle_set_last_errno, 1);
    globals.define_builtin_module_func(fiddle, "___set_errno", fiddle_set_errno, 1);
    globals.define_builtin(
        fiddle,
        builtin("___malloc", kernel::malloc, 1)
            .max(2)
            .module_function(),
    );

    // SIZEOF constants for x86-64 Linux
    for (name, size) in [
        ("SIZEOF_VOIDP", 8i64),
        ("SIZEOF_CHAR", 1),
        ("SIZEOF_SHORT", 2),
        ("SIZEOF_INT", 4),
        ("SIZEOF_LONG", 8),
        ("SIZEOF_LONG_LONG", 8),
        ("SIZEOF_FLOAT", 4),
        ("SIZEOF_DOUBLE", 8),
        ("SIZEOF_BOOL", 1),
        ("SIZEOF_INTPTR_T", 8),
        ("SIZEOF_UINTPTR_T", 8),
        ("SIZEOF_PTRDIFF_T", 8),
        ("SIZEOF_SIZE_T", 8),
        ("SIZEOF_SSIZE_T", 8),
    ] {
        globals.set_constant_by_str(fiddle, name, Value::integer(size));
    }
}

#[cfg(test)]
mod tests;
