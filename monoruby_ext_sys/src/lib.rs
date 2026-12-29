//! The C ABI between monoruby and a dynamically loaded extension.
//!
//! An extension is a shared library (`libfoo.so` / `libfoo.dylib`) exporting
//! `int Init_foo(MrContext *ctx)`. monoruby `dlopen`s it when Ruby code
//! `require`s `foo.so`, calls `Init_foo`, and from then on the extension's
//! methods run like any builtin. Everything the extension needs from the
//! interpreter comes through the [`MrApi`] table the context points at —
//! the extension never links against monoruby, and this crate has no
//! dependencies, so an extension in Rust depends on it alone.
//!
//! This is *not* the CRuby C API: a [`MrValue`] has monoruby's bit layout,
//! errors are returned, never unwound, and the interpreter is reached only
//! through the table. `doc/native_extension_loading.md` §4 has the design;
//! `include/monoruby_ext.h` is this file for C.
//!
//! # Rules an extension must keep
//!
//! 1. Never link the `monoruby` crate — call through `ctx->api`.
//! 2. Never unwind across the boundary: report an error with
//!    [`MrApi::raise`] / [`MrApi::raise_kind`] and return [`MR_UNDEF`].
//!    A Rust extension catches panics itself.
//! 3. Every [`MrValue`] the extension holds across a call back into Ruby
//!    ([`MrApi::funcall`], [`MrApi::yield_block`], [`MrApi::call_blocking`])
//!    is either on the temp stack ([`MrApi::temp_push`]), reachable from a
//!    native object's `mark`, or pinned ([`MrApi::gc_pin`]). Values in C
//!    memory the collector cannot see are otherwise reclaimed under it.
//! 4. A call that may block in the kernel goes through
//!    [`MrApi::call_blocking`], so the other Ruby threads keep running.
//! 5. `Init_foo` is called once, when the library is loaded.
//!
//! # Versioning
//!
//! [`MrApi::abi_version`] is [`MR_ABI_VERSION`]; monoruby refuses an
//! extension whose `Init_` reports a mismatch (it returns non-zero after
//! checking). Entries are only ever appended to the table, and
//! [`MrApi::size`] says how many bytes of it the running monoruby fills.

#![no_std]
#![allow(non_camel_case_types)]

use core::ffi::{c_char, c_int, c_void};

/// The current ABI version. Bumped when an existing entry changes
/// meaning; appending entries does not bump it.
pub const MR_ABI_VERSION: u32 = 1;

/// A Ruby value, with monoruby's tagged 64-bit layout. Opaque to the
/// extension except for the immediates below and `0`.
pub type MrValue = u64;

/// An interned name, from [`MrApi::intern`] — monoruby's `IdentId`.
/// Interning is per process and permanent, so one taken during `Init_`
/// stays valid for every later call, in any interpreter on any thread.
/// `MR_NO_SYM` is the one invalid value.
pub type MrSym = u32;

/// Not a name. [`MrApi::intern`] returns it only for input that is not
/// UTF-8.
pub const MR_NO_SYM: MrSym = 0;

/// Not a value. Returned by a method to mean "an error is pending"
/// (after `raise`), and by lookups to mean "absent".
pub const MR_UNDEF: MrValue = 0;
/// `nil`.
pub const MR_NIL: MrValue = 0x04;
/// `false`.
pub const MR_FALSE: MrValue = 0x14;
/// `true`.
pub const MR_TRUE: MrValue = 0x1c;

/// The interpreter-side context of one call into the extension. Only
/// `api` is for the extension; the rest is monoruby's, valid for the
/// duration of the call the context was handed to (including from any C
/// callback that runs inside that call).
#[repr(C)]
pub struct MrContext {
    pub api: *const MrApi,
    pub vm: *mut c_void,
    pub globals: *mut c_void,
    pub frame: *mut c_void,
    pub pc: *mut c_void,
}

/// An extension method. `argv[0..argc]` are the positional arguments
/// (the receiver is `self_`); `block` is the block handle (`MR_UNDEF`
/// when none was given), usable with `yield_block` / `block_to_proc`
/// during this call. Returns the result, or `MR_UNDEF` with an error
/// pending.
pub type MrMethodFn = unsafe extern "C" fn(
    ctx: *mut MrContext,
    self_: MrValue,
    argc: c_int,
    argv: *const MrValue,
    block: MrValue,
) -> MrValue;

/// `Init_<name>`: returns 0 on success. Any other value (or a pending
/// error) fails the `require` with LoadError.
pub type MrInitFn = unsafe extern "C" fn(ctx: *mut MrContext) -> c_int;

/// An extension method registered with [`MrApi::define_method_data`]:
/// [`MrMethodFn`] plus the `data` pointer given at registration, so one
/// function can serve many methods (the CRuby C API layer dispatches
/// every `rb_define_method` through one of these).
pub type MrMethodDataFn = unsafe extern "C" fn(
    ctx: *mut MrContext,
    self_: MrValue,
    argc: c_int,
    argv: *const MrValue,
    block: MrValue,
    data: *mut c_void,
) -> MrValue;

/// A function `call_blocking` runs on a worker thread. It must not touch
/// Ruby values or the API.
pub type MrBlockingFn = unsafe extern "C" fn(arg: *mut c_void) -> i64;

/// The getter of a global variable hooked with [`MrApi::gvar_hook`]:
/// called with the `data` given at registration, it returns the
/// variable's value, or `MR_UNDEF` with an error pending.
pub type MrGvarGetFn = unsafe extern "C" fn(ctx: *mut MrContext, data: *mut c_void) -> MrValue;

/// The setter of such a variable: returns 0, or -1 with an error pending.
pub type MrGvarSetFn =
    unsafe extern "C" fn(ctx: *mut MrContext, data: *mut c_void, val: MrValue) -> c_int;

/// The collector's cursor, handed to a native object's `mark`; only
/// `gc_mark` takes it.
#[repr(C)]
pub struct MrMarker {
    _private: [u8; 0],
}

/// The callbacks of one kind of native object. The address of the
/// `MrNativeOps` is the kind's identity: `native_data(obj, ops)` answers
/// NULL for an object of another kind, so keep one static instance per
/// kind.
#[repr(C)]
pub struct MrNativeOps {
    /// For diagnostics.
    pub name: *const c_char,
    /// Report every `MrValue` the payload holds with `gc_mark`. NULL when
    /// it holds none.
    pub mark: Option<unsafe extern "C" fn(data: *mut c_void, marker: *mut MrMarker)>,
    /// Release the payload; called when the object is collected or its
    /// payload replaced by `native_set`. NULL when nothing needs freeing.
    pub free: Option<unsafe extern "C" fn(data: *mut c_void)>,
    /// A shallow copy for `Object#dup` / `#clone`, or NULL when the kind
    /// cannot be copied — the copy is then a payload-less object, and
    /// `native_data` answers NULL for it until `native_set`.
    pub dup: Option<unsafe extern "C" fn(data: *mut c_void) -> *mut c_void>,
}

// SAFETY: the table is immutable data (a name pointer and function
// pointers), kept in a `static` by the extension and only ever read.
unsafe impl Sync for MrNativeOps {}

/// What `type_of` answers.
#[repr(u32)]
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum MrType {
    Undef = 0,
    Nil = 1,
    True = 2,
    False = 3,
    Integer = 4,
    Float = 5,
    Symbol = 6,
    String = 7,
    Array = 8,
    Hash = 9,
    Class = 10,
    Module = 11,
    Proc = 12,
    Exception = 13,
    /// An object with a native payload (`native_new`).
    Native = 14,
    /// Anything else.
    Object = 15,
}

/// The built-in exception classes `raise_kind` takes, so the common
/// errors need no constant lookup.
#[repr(u32)]
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum MrErrorKind {
    Runtime = 0,
    Argument = 1,
    Type = 2,
    Range = 3,
    Index = 4,
    IO = 5,
    NotImplemented = 6,
    Frozen = 7,
    Load = 8,
}

/// `define_method` flags.
pub const MR_METHOD_PRIVATE: u32 = 1;
/// Define on the singleton class (a class method).
pub const MR_METHOD_SINGLETON: u32 = 2;
/// A function this platform does not have (CRuby's `rb_f_notimplement`):
/// `respond_to?` and `method_defined?` answer false for the method.
pub const MR_METHOD_NOTIMPLEMENTED: u32 = 4;
/// `define_class` flag: instances carry a native payload
/// (`native_new` / `native_set` / `native_data`).
pub const MR_CLASS_NATIVE: u32 = 1;
/// `define_method` argc: any number of arguments; the method sees them
/// all in `argv`.
pub const MR_ARGC_VARIADIC: c_int = -1;
/// `class_set_alloc` flag: instances carry a native payload.
pub const MR_ALLOC_NATIVE: u32 = 1;
/// `class_set_alloc` flag: no allocator (`new` raises).
pub const MR_ALLOC_UNDEF: u32 = 2;
/// `class_set_alloc` flag, with [`MR_ALLOC_NATIVE`]: give the class the
/// native allocator even if its allocator was undefined (CRuby's
/// `rb_define_alloc_func`). Without it an undefined allocator stays
/// undefined.
pub const MR_ALLOC_DEFINE: u32 = 4;
/// `class_set_alloc` flag, with [`MR_ALLOC_NATIVE`]: a Data object is
/// being made of the class. As CRuby's `rb_data_object_check`, a class
/// other than `Object` that still has the default allocator loses it;
/// the call then returns 1, for the caller to warn.
pub const MR_ALLOC_DATA: u32 = 8;

/// The table. `abi_version` and `size` first; the rest in this order,
/// appended to and never reordered.
#[repr(C)]
pub struct MrApi {
    pub abi_version: u32,
    pub size: u32,

    // ---- errors --------------------------------------------------------
    /// Raise `exc_class.new(msg)`; the extension then returns `MR_UNDEF`.
    pub raise: unsafe extern "C" fn(
        ctx: *mut MrContext,
        exc_class: MrValue,
        msg: *const c_char,
        len: usize,
    ),
    /// Raise one of the built-in kinds.
    pub raise_kind: unsafe extern "C" fn(
        ctx: *mut MrContext,
        kind: MrErrorKind,
        msg: *const c_char,
        len: usize,
    ),
    /// Whether an error is pending (a callee's `MR_UNDEF` left one).
    pub error_pending: unsafe extern "C" fn(ctx: *mut MrContext) -> c_int,
    /// Take the pending error as an exception object (`MR_UNDEF` when
    /// none), clearing it — to stash one across C frames that cannot
    /// carry it, then `raise_exception` it afterwards.
    pub error_take: unsafe extern "C" fn(ctx: *mut MrContext) -> MrValue,
    /// Raise an exception object (one from `error_take`, or built with
    /// `funcall`).
    pub raise_exception: unsafe extern "C" fn(ctx: *mut MrContext, exc: MrValue),

    // ---- classes -------------------------------------------------------
    /// `Object`.
    pub object_class: unsafe extern "C" fn(ctx: *mut MrContext) -> MrValue,
    /// `outer::name` (`outer` = `MR_UNDEF` for the top level), defined
    /// with `superclass` (`MR_UNDEF` = `Object`) if it does not exist yet,
    /// reopened if it does. `MR_CLASS_NATIVE` for a class whose instances
    /// hold a payload.
    pub define_class: unsafe extern "C" fn(
        ctx: *mut MrContext,
        outer: MrValue,
        name: *const c_char,
        superclass: MrValue,
        flags: u32,
    ) -> MrValue,
    /// As `define_class`, for a module.
    pub define_module:
        unsafe extern "C" fn(ctx: *mut MrContext, outer: MrValue, name: *const c_char) -> MrValue,
    /// Define `name` on `klass`: `argc` positional arguments, at most 15
    /// as in CRuby (`MR_ARGC_VARIADIC` for any number), `MR_METHOD_*`
    /// flags.
    pub define_method: unsafe extern "C" fn(
        ctx: *mut MrContext,
        klass: MrValue,
        name: *const c_char,
        f: MrMethodFn,
        argc: c_int,
        flags: u32,
    ),
    /// `outer::name`, or `MR_UNDEF` when undefined (no autoload, no error).
    pub const_get:
        unsafe extern "C" fn(ctx: *mut MrContext, outer: MrValue, name: *const c_char) -> MrValue,
    pub const_set: unsafe extern "C" fn(
        ctx: *mut MrContext,
        outer: MrValue,
        name: *const c_char,
        val: MrValue,
    ),

    // ---- values --------------------------------------------------------
    pub type_of: unsafe extern "C" fn(ctx: *mut MrContext, v: MrValue) -> MrType,
    pub class_of: unsafe extern "C" fn(ctx: *mut MrContext, v: MrValue) -> MrValue,
    pub is_kind_of: unsafe extern "C" fn(ctx: *mut MrContext, v: MrValue, klass: MrValue) -> c_int,
    pub int_new: unsafe extern "C" fn(i: i64) -> MrValue,
    /// `v` as an integer, converting with `to_int` as CRuby's `NUM2LL`
    /// does. 1 on success; 0 with a TypeError pending.
    pub int_get: unsafe extern "C" fn(ctx: *mut MrContext, v: MrValue, out: *mut i64) -> c_int,
    pub float_new: unsafe extern "C" fn(f: f64) -> MrValue,
    pub float_get: unsafe extern "C" fn(ctx: *mut MrContext, v: MrValue, out: *mut f64) -> c_int,
    /// A UTF-8 String.
    pub str_new: unsafe extern "C" fn(ctx: *mut MrContext, ptr: *const u8, len: usize) -> MrValue,
    /// A BINARY (ASCII-8BIT) String.
    pub bytes_new: unsafe extern "C" fn(ctx: *mut MrContext, ptr: *const u8, len: usize) -> MrValue,
    /// The bytes of a String, valid until the String is next mutated or
    /// Ruby runs. NULL with a TypeError pending when `v` is not a String.
    pub str_ptr:
        unsafe extern "C" fn(ctx: *mut MrContext, v: MrValue, len: *mut usize) -> *const u8,
    /// The name of a String's encoding (`"UTF-8"`, `"ASCII-8BIT"`, ...)
    /// as a String; `MR_UNDEF` with a TypeError pending for a non-String.
    pub str_encoding: unsafe extern "C" fn(ctx: *mut MrContext, v: MrValue) -> MrValue,
    pub sym_new: unsafe extern "C" fn(ctx: *mut MrContext, ptr: *const u8, len: usize) -> MrValue,
    /// A Symbol's name as a String.
    pub sym_to_str: unsafe extern "C" fn(ctx: *mut MrContext, v: MrValue) -> MrValue,
    pub ary_new: unsafe extern "C" fn(ctx: *mut MrContext) -> MrValue,
    pub ary_push: unsafe extern "C" fn(ctx: *mut MrContext, ary: MrValue, v: MrValue) -> c_int,
    pub ary_len: unsafe extern "C" fn(ctx: *mut MrContext, ary: MrValue) -> usize,
    /// `MR_UNDEF` out of range.
    pub ary_get: unsafe extern "C" fn(ctx: *mut MrContext, ary: MrValue, idx: usize) -> MrValue,
    pub hash_new: unsafe extern "C" fn(ctx: *mut MrContext) -> MrValue,
    pub hash_set:
        unsafe extern "C" fn(ctx: *mut MrContext, hash: MrValue, key: MrValue, v: MrValue) -> c_int,
    /// `MR_UNDEF` when absent.
    pub hash_get: unsafe extern "C" fn(ctx: *mut MrContext, hash: MrValue, key: MrValue) -> MrValue,
    /// `nil` when unset. `name` includes the `@`.
    pub ivar_get:
        unsafe extern "C" fn(ctx: *mut MrContext, obj: MrValue, name: *const c_char) -> MrValue,
    pub ivar_set: unsafe extern "C" fn(
        ctx: *mut MrContext,
        obj: MrValue,
        name: *const c_char,
        v: MrValue,
    ) -> c_int,
    /// `v.inspect` (without calling Ruby).
    pub inspect: unsafe extern "C" fn(ctx: *mut MrContext, v: MrValue) -> MrValue,
    /// Whether `v` has a method `name` (private ones included), by
    /// lookup alone — no `respond_to?` / `respond_to_missing?` runs.
    pub respond_to: unsafe extern "C" fn(ctx: *mut MrContext, v: MrValue, name: *const c_char) -> c_int,

    // ---- native objects ------------------------------------------------
    /// An instance of `klass` (defined with `MR_CLASS_NATIVE`) owning
    /// `data`, released and marked through `ops`.
    pub native_new: unsafe extern "C" fn(
        ctx: *mut MrContext,
        klass: MrValue,
        data: *mut c_void,
        ops: *const MrNativeOps,
    ) -> MrValue,
    /// The payload of `obj` if it is a native object of kind `ops`
    /// (NULL `ops` = any kind); NULL otherwise, with no error.
    pub native_data: unsafe extern "C" fn(
        ctx: *mut MrContext,
        obj: MrValue,
        ops: *const MrNativeOps,
    ) -> *mut c_void,
    /// Give `obj` (an instance of a native class, e.g. one `new`
    /// allocated before `initialize`) the payload `data`, freeing the
    /// old one. 0 on success; -1 with a TypeError pending.
    pub native_set: unsafe extern "C" fn(
        ctx: *mut MrContext,
        obj: MrValue,
        data: *mut c_void,
        ops: *const MrNativeOps,
    ) -> c_int,

    // ---- GC ------------------------------------------------------------
    /// From a native object's `mark` only.
    pub gc_mark: unsafe extern "C" fn(marker: *mut MrMarker, v: MrValue),
    /// Root `v` for the rest of the current call (the temp stack is
    /// truncated when the call returns).
    pub temp_push: unsafe extern "C" fn(ctx: *mut MrContext, v: MrValue),
    pub temp_len: unsafe extern "C" fn(ctx: *mut MrContext) -> usize,
    pub temp_truncate: unsafe extern "C" fn(ctx: *mut MrContext, len: usize),
    /// Root `v` until `gc_unpin` (counted: pin twice, unpin twice).
    pub gc_pin: unsafe extern "C" fn(ctx: *mut MrContext, v: MrValue),
    pub gc_unpin: unsafe extern "C" fn(ctx: *mut MrContext, v: MrValue),

    // ---- calling Ruby --------------------------------------------------
    /// `recv.name(*argv, &block)`, private methods included. `MR_UNDEF`
    /// with the error pending on a raise.
    pub funcall: unsafe extern "C" fn(
        ctx: *mut MrContext,
        recv: MrValue,
        name: *const c_char,
        argc: c_int,
        argv: *const MrValue,
        block: MrValue,
    ) -> MrValue,
    /// Yield to the block handle a method received.
    pub yield_block: unsafe extern "C" fn(
        ctx: *mut MrContext,
        block: MrValue,
        argc: c_int,
        argv: *const MrValue,
    ) -> MrValue,
    /// The block handle as a Proc object, to keep beyond the call.
    pub block_to_proc: unsafe extern "C" fn(ctx: *mut MrContext, block: MrValue) -> MrValue,
    pub proc_call: unsafe extern "C" fn(
        ctx: *mut MrContext,
        proc_: MrValue,
        argc: c_int,
        argv: *const MrValue,
    ) -> MrValue,

    // ---- threads -------------------------------------------------------
    /// Run `f(arg)` on the calling kernel thread with the GVL released.
    /// 0 with `f`'s result in `out`; -1 with an error pending when the
    /// call was interrupted.
    pub call_blocking: unsafe extern "C" fn(
        ctx: *mut MrContext,
        f: MrBlockingFn,
        arg: *mut c_void,
        out: *mut i64,
    ) -> c_int,

    // ---- misc ----------------------------------------------------------
    /// `RUBY_VERSION`, NUL-terminated, static.
    pub ruby_version: unsafe extern "C" fn() -> *const c_char,

    // ---- appended after the first release ------------------------------
    /// Intern `ptr[0..len]`, giving the [`MrSym`] that names it, or
    /// `MR_NO_SYM` if it is not UTF-8. Interning hashes the bytes under
    /// a lock, so do it once — in `Init_`, or into a cache — rather
    /// than per call.
    pub intern: unsafe extern "C" fn(ctx: *mut MrContext, ptr: *const u8, len: usize) -> MrSym,
    /// [`MrApi::funcall`] with the name already interned. This is the
    /// one to use from a loop: `funcall` has to build a `&str` from the
    /// C string and intern it on every call, which is most of what a
    /// call into Ruby costs once the callee is small.
    ///
    /// `sym` must be one [`MrApi::intern`] gave out — a fabricated one
    /// names nothing and the interpreter will read past its table, the
    /// same way a fabricated `MrValue` is not a value. `MR_NO_SYM`
    /// alone is rejected, with an ArgumentError.
    pub funcall_sym: unsafe extern "C" fn(
        ctx: *mut MrContext,
        recv: MrValue,
        sym: MrSym,
        argc: c_int,
        argv: *const MrValue,
        block: MrValue,
    ) -> MrValue,

    // ---- appended for the CRuby C API layer (`monoruby_capi/`) ---------
    /// [`MrApi::define_method`] with a `data` pointer handed back to `f`
    /// on every call. `data` must outlive the interpreter (the method is
    /// never undefined from the extension's side).
    pub define_method_data: unsafe extern "C" fn(
        ctx: *mut MrContext,
        klass: MrValue,
        name: *const c_char,
        f: MrMethodDataFn,
        data: *mut c_void,
        argc: c_int,
        flags: u32,
    ),
    /// The bytes of a String as CRuby's `RSTRING_PTR` gives them: the
    /// String's own buffer (detached first if it shares another's), with
    /// a NUL after the last byte, writable in place at the same length.
    /// Valid until the String is next resized or collected. NULL with a
    /// TypeError pending when `v` is not a String.
    pub str_cptr: unsafe extern "C" fn(ctx: *mut MrContext, v: MrValue, len: *mut usize) -> *mut u8,
    /// Set a String's length. Truncating keeps the buffer; growing
    /// within the buffer's capacity keeps the bytes there (what the
    /// extension wrote through `str_cptr` after an earlier, longer
    /// `str_resize`); growing past it pads with NUL bytes. 0 on success;
    /// -1 with an error pending (not a String, frozen).
    pub str_resize: unsafe extern "C" fn(ctx: *mut MrContext, v: MrValue, len: usize) -> c_int,
    /// Append `ptr[0..len]` to a String, keeping its encoding. 0 on
    /// success; -1 with an error pending.
    pub str_cat:
        unsafe extern "C" fn(ctx: *mut MrContext, v: MrValue, ptr: *const u8, len: usize) -> c_int,
    /// The elements of an Array, read-only, valid until the Array is next
    /// changed. NULL with a TypeError pending for a non-Array.
    pub ary_ptr:
        unsafe extern "C" fn(ctx: *mut MrContext, ary: MrValue, len: *mut usize) -> *const MrValue,
    /// Root whatever `*addr` holds at each collection, until
    /// `gc_unregister_address` — CRuby's `rb_gc_register_address`, for a
    /// C global that is assigned after it is registered.
    pub gc_register_address: unsafe extern "C" fn(ctx: *mut MrContext, addr: *const MrValue),
    pub gc_unregister_address: unsafe extern "C" fn(ctx: *mut MrContext, addr: *const MrValue),
    /// Change how `klass`, an already defined class, allocates:
    /// [`MR_ALLOC_NATIVE`] makes its instances native objects (created
    /// payload-less by `new` / `allocate`, as for a class defined with
    /// [`MR_CLASS_NATIVE`]), [`MR_ALLOC_UNDEF`] removes its allocator
    /// (`new` raises TypeError). [`MR_ALLOC_NATIVE`] keeps an undefined
    /// allocator undefined unless [`MR_ALLOC_DEFINE`] is given too;
    /// [`MR_ALLOC_DATA`] is CRuby's `rb_data_object_check`. Only before
    /// any instance exists. 0 on success, 1 when [`MR_ALLOC_DATA`]
    /// undefined the allocator; -1 with a TypeError pending.
    pub class_set_alloc: unsafe extern "C" fn(ctx: *mut MrContext, klass: MrValue, flags: u32) -> c_int,
    /// Detach the payload of a native object without freeing it: the
    /// object is payload-less afterwards and the caller owns `data`.
    /// NULL (no error) when `obj` is not a native object or has no
    /// payload.
    pub native_take: unsafe extern "C" fn(ctx: *mut MrContext, obj: MrValue) -> *mut c_void,
    /// `super(*argv, &block)` from the extension method the context
    /// belongs to: the next definition of that method's name along the
    /// receiver's ancestor chain, as a `super` in a Ruby method body.
    /// `MR_UNDEF` with the error pending (NoMethodError when there is
    /// none, or outside a method call).
    pub call_super: unsafe extern "C" fn(
        ctx: *mut MrContext,
        argc: c_int,
        argv: *const MrValue,
        block: MrValue,
    ) -> MrValue,

    // ---- regexp (appended for `ruby/re.h`) ------------------------------
    /// `rb_reg_prepare_re`: the Onigmo `regex_t` of the Regexp `re`,
    /// compiled for a match on the String `str` — under the codec
    /// monoruby itself would match `str`'s bytes with, so the extension
    /// can run `onig_search` / `onig_match` on `str`'s raw bytes with
    /// it. NULL with the error pending when `re` is not a Regexp, `str`
    /// not a String, or the two encodings are incompatible (what
    /// `Regexp#match` raises). The buffer belongs to monoruby (one per
    /// (pattern, options, codec), kept for the life of the process):
    /// never `onig_free` it.
    pub regexp_prepare: unsafe extern "C" fn(ctx: *mut MrContext, re: MrValue, str: MrValue) -> *mut c_void,
    /// `RREGEXP_PTR`: the `regex_t` of `re` under its own codec, for the
    /// pattern-level queries (`onig_foreach_name`,
    /// `onig_number_of_captures`, …). Owned by monoruby as above.
    pub regexp_ptr: unsafe extern "C" fn(ctx: *mut MrContext, re: MrValue) -> *mut c_void,
    /// The Onigmo entry points linked into monoruby, for the layer's
    /// `ruby/onigmo.h` wrappers (an extension's `.so` cannot resolve
    /// them against the binary).
    pub onig_api: unsafe extern "C" fn() -> *const MrOnigApi,
    /// `rb_enc_precise_mbclen`: the width of the character of the
    /// encoding named `name` (a canonical `Encoding#name`) that starts
    /// at `p`, bounded by `e`, in Onigmo's convention: the byte length
    /// when a character is found, -1 for an invalid sequence, -1-n when
    /// n more bytes are needed. An unknown name is a byte per character.
    pub enc_precise_mbclen: unsafe extern "C" fn(
        ctx: *mut MrContext,
        name: *const c_char,
        p: *const u8,
        e: *const u8,
    ) -> c_int,
    /// `rb_keyword_given_p`: whether the call that entered the running
    /// extension method passed keyword arguments (which the method
    /// received as its last positional Hash). 0 when the method was not
    /// entered by a call instruction (`Init_`, a call from C).
    pub keyword_given: unsafe extern "C" fn(ctx: *mut MrContext) -> c_int,
    /// `rb_enc_codepoint_len`: the code point of the character of the
    /// encoding named `name` that starts at `p`, bounded by `e`, its
    /// byte length stored through `len`; -1 when no character of that
    /// encoding starts there (an empty range included). An unknown name
    /// is a byte per character.
    pub enc_codepoint: unsafe extern "C" fn(
        ctx: *mut MrContext,
        name: *const c_char,
        p: *const u8,
        e: *const u8,
        len: *mut c_int,
    ) -> i64,
    /// `rb_backref_get`: `$~` of the Ruby frame the running extension
    /// method was called from (nil when none), the frame CRuby's
    /// `rb_backref_get` reads too, since a C method shares its caller's.
    pub backref_get: unsafe extern "C" fn(ctx: *mut MrContext) -> MrValue,
    /// `rb_backref_set`: set that frame's `$~` (a MatchData or nil), as
    /// an extension does to restore what its own matching clobbered.
    pub backref_set: unsafe extern "C" fn(ctx: *mut MrContext, md: MrValue),
    /// [`MrApi::call_blocking`] with an unblock function: CRuby's
    /// `rb_thread_call_without_gvl`. An interrupt aimed at the calling
    /// thread while `f` runs — `Thread#wakeup`, `#raise`, `#kill`, or on
    /// the main thread a trapped signal — calls `ubf(ubf_arg)` once, with
    /// the interpreter's lock held, from the interrupting thread; it must
    /// make `f` return and must not touch the interpreter. `ubf` NULL
    /// registers none; [`MR_UBF_IO`] (`RUBY_UBF_IO`) registers no
    /// function but lets the interrupt's signal cut a blocking syscall
    /// in `f` short with `EINTR` (1:1 thread model).
    pub call_blocking_ubf: unsafe extern "C" fn(
        ctx: *mut MrContext,
        f: MrBlockingFn,
        arg: *mut c_void,
        ubf: *mut c_void,
        ubf_arg: *mut c_void,
        out: *mut i64,
    ) -> c_int,
    /// `rb_define_hooked_variable` and its relatives: from now on a read
    /// of the global variable `name` (its `$`-prefixed name, from
    /// `intern`) calls `getter(ctx, data)` and an assignment calls
    /// `setter(ctx, data, val)`; `setter` NULL makes the variable
    /// read-only (assignment raises NameError), `getter` NULL reads as
    /// nil. Whatever entry the name had is replaced. The hooks hold no
    /// value the collector sees: one they keep stays alive through
    /// `gc_register_address` or `gc_pin`, like any C global.
    pub gvar_hook: unsafe extern "C" fn(
        ctx: *mut MrContext,
        name: MrSym,
        data: *mut c_void,
        getter: Option<MrGvarGetFn>,
        setter: Option<MrGvarSetFn>,
    ),
    /// `rb_lastline_get`: `$_` of the Ruby frame the running extension
    /// method was called from (nil when none), the frame whose `$~`
    /// [`MrApi::backref_get`] reads.
    pub lastline_get: unsafe extern "C" fn(ctx: *mut MrContext) -> MrValue,
    /// `rb_lastline_set`: set that frame's `$_`, as `IO#gets` does.
    pub lastline_set: unsafe extern "C" fn(ctx: *mut MrContext, v: MrValue),
    /// Whether `v` is frozen (`OBJ_FROZEN`), without calling `frozen?`.
    pub obj_frozen: unsafe extern "C" fn(ctx: *mut MrContext, v: MrValue) -> c_int,
    /// `rb_gv_get`: the global variable `name` (`"$/"`, with the `$`),
    /// read as Ruby code reads it, hooks included.
    pub gvar_get: unsafe extern "C" fn(ctx: *mut MrContext, name: *const c_char) -> MrValue,
    /// `rb_gv_set`: assign it, through its setter; -1 with the error
    /// pending when the setter refuses (a read-only or type-checked one).
    pub gvar_set:
        unsafe extern "C" fn(ctx: *mut MrContext, name: *const c_char, v: MrValue) -> c_int,
    /// `rb_funcallv_kw`: [`MrApi::funcall_sym`], passing the last of
    /// `argv` as keywords when `kw_splat` is non-zero and it is a Hash.
    pub funcall_kw: unsafe extern "C" fn(
        ctx: *mut MrContext,
        recv: MrValue,
        sym: MrSym,
        argc: c_int,
        argv: *const MrValue,
        block: MrValue,
        kw_splat: c_int,
    ) -> MrValue,
    /// `RSTRING_PTR`: [`MrApi::str_cptr`] for a String with a buffer of
    /// its own; for one viewing a shared buffer, the bytes in place
    /// (stable across calls, not NUL-terminated, not to be written
    /// before a `str_cptr`).
    pub str_rptr: unsafe extern "C" fn(ctx: *mut MrContext, v: MrValue, len: *mut usize) -> *mut u8,
    /// `rb_str_subseq`: bytes `beg..beg + len` (clamped) as a new String
    /// of the same encoding.
    pub str_subseq: unsafe extern "C" fn(ctx: *mut MrContext, v: MrValue, beg: i64, len: i64) -> MrValue,
    /// The name of a String's encoding, NUL-terminated and living for the
    /// process, one pointer per encoding; NULL with a TypeError pending
    /// for a non-String.
    pub str_enc_name: unsafe extern "C" fn(ctx: *mut MrContext, v: MrValue) -> *const c_char,
    /// `force_encoding(name)`: 0; -1 with an error pending (frozen, not a
    /// String); -2 when `name` is not resolved here (ask Ruby instead).
    /// A Regexp takes the encoding too (`rb_enc_associate`, CRuby's
    /// `ENCODING_SET`): `Regexp#encoding` answers it from then on.
    pub str_set_enc: unsafe extern "C" fn(ctx: *mut MrContext, v: MrValue, name: *const c_char) -> c_int,
    /// A String's code range, computed and cached: 1 7-bit, 2 valid,
    /// 3 broken; -1 with a TypeError pending for a non-String.
    pub str_coderange: unsafe extern "C" fn(ctx: *mut MrContext, v: MrValue) -> c_int,
    /// `rb_str_dup`: an unfrozen copy (sharing the buffer copy-on-write)
    /// with the same encoding; a subclass instance goes through `dup`.
    pub str_dup: unsafe extern "C" fn(ctx: *mut MrContext, v: MrValue) -> MrValue,
    /// `rb_str_capacity`: the bytes the buffer `str_rptr` hands out can
    /// hold before a resize moves it (one is kept back for the NUL);
    /// -1 with a TypeError pending for a non-String.
    pub str_capacity: unsafe extern "C" fn(ctx: *mut MrContext, v: MrValue) -> i64,
    /// `rb_thread_current`: the running Thread.
    pub thread_current: unsafe extern "C" fn(ctx: *mut MrContext) -> MrValue,
    /// `rb_thread_local_aref`: `thread[sym]` (the fiber-local), read
    /// without a method call; nil when unset.
    pub thread_local_aref: unsafe extern "C" fn(ctx: *mut MrContext, thread: MrValue, sym: MrSym) -> MrValue,
    /// `rb_obj_freeze`: what `Kernel#freeze` does, without dispatching.
    pub obj_freeze: unsafe extern "C" fn(ctx: *mut MrContext, v: MrValue),
    /// The C API layer's `struct rb_io` view of an IO object: 0 with `out`
    /// filled; -1 with a TypeError pending for anything but an IO.
    pub io_state: unsafe extern "C" fn(ctx: *mut MrContext, io: MrValue, out: *mut MrIoState) -> c_int,
    /// Write an extension's changes to that view back: a closed IO given a
    /// descriptor takes it over (`MakeOpenFile`, then `fptr->fd = fd`);
    /// `mode` dropping FMODE_READABLE / FMODE_WRITABLE closes that side
    /// for the interpreter; the other mode bits are kept for the next
    /// `io_state`; `rbuf_consumed` buffered bytes are dropped. 0, or -1
    /// with a TypeError pending.
    pub io_update: unsafe extern "C" fn(ctx: *mut MrContext, io: MrValue, fd: c_int, mode: c_int, rbuf_consumed: usize) -> c_int,
    /// `rb_str_modify`: the String's bytes become its own to write (a
    /// shared view is detached) and its cached code range is dropped. The
    /// buffer past the length is left alone: an extension may have written
    /// there (after `rb_str_modify_expand`) before `rb_str_set_len`. 0, or
    /// -1 with an error pending.
    pub str_modify: unsafe extern "C" fn(ctx: *mut MrContext, v: MrValue) -> c_int,
    /// `rb_obj_class`: the class of `v`, past a singleton class (and an
    /// include class), as `Kernel#class` answers without dispatching.
    pub obj_class: unsafe extern "C" fn(ctx: *mut MrContext, v: MrValue) -> MrValue,
    /// `rb_check_symbol_cstr` / `rb_check_id_cstr`: the name's symbol if
    /// it is already interned, without interning it; [`MR_NO_SYM`]
    /// otherwise (and for a name that is not UTF-8).
    pub intern_check:
        unsafe extern "C" fn(ctx: *mut MrContext, ptr: *const u8, len: usize) -> MrSym,
    /// `rb_obj_respond_to`: whether `v` responds to `sym`, private and
    /// protected methods counting when `include_all` is nonzero. A
    /// `respond_to?` the program defined is called (with `include_all`
    /// only when nonzero and the method takes it); the builtin one is
    /// answered without a call — the method table, then a
    /// `respond_to_missing?` the program defined. 1 or 0, or -1 with an
    /// error pending.
    ///
    /// `include_all` is a bit set: bit 0 is the flag above, and bit 1
    /// (`MR_RESPOND_TO_FUNCALL` in the C header) asks as the probe of
    /// `rb_check_funcall` does — the method table is read with no
    /// refinement, as the `rb_funcall` that follows will read it, where
    /// `rb_obj_respond_to` itself sees the refinements of the Ruby code
    /// that called into the extension.
    pub obj_respond_to: unsafe extern "C" fn(
        ctx: *mut MrContext,
        v: MrValue,
        sym: MrSym,
        include_all: c_int,
    ) -> c_int,
    /// `rb_check_funcall`: call `sym` on `recv` if it answers to it, by
    /// CRuby's protocol — a `respond_to?` the program defined is asked
    /// first, a method that exists (private ones included) is called,
    /// and otherwise a `respond_to_missing?` and then a `method_missing`
    /// the program defined. `*answered` is set to 1 and the result
    /// returned, or to 0 (and nil returned) when the object does not
    /// answer; [`MR_UNDEF`] with an error pending.
    pub check_funcall: unsafe extern "C" fn(
        ctx: *mut MrContext,
        recv: MrValue,
        sym: MrSym,
        argc: c_int,
        argv: *const MrValue,
        answered: *mut c_int,
    ) -> MrValue,
    /// `rb_hash_aref`: `hash[key]` without a dispatch of `[]` — the
    /// stored value, or on a miss the `default` method's answer (read
    /// directly while `default` is the builtin one). [`MR_UNDEF`] with
    /// an error pending (`hash` not a Hash, or `hash` / `eql?` /
    /// the default proc raised).
    pub hash_aref:
        unsafe extern "C" fn(ctx: *mut MrContext, hash: MrValue, key: MrValue) -> MrValue,
    /// `rb_ivar_get` by name symbol: as [`MrApi::ivar_get`], with the
    /// name already interned. The caller maps a hidden name (no `@`)
    /// to the `/` spelling itself.
    pub ivar_get_sym:
        unsafe extern "C" fn(ctx: *mut MrContext, obj: MrValue, sym: MrSym) -> MrValue,
    /// `rb_ivar_set` by name symbol: as [`MrApi::ivar_set`], with the
    /// name already interned.
    pub ivar_set_sym:
        unsafe extern "C" fn(ctx: *mut MrContext, obj: MrValue, sym: MrSym, v: MrValue) -> c_int,
    /// `rb_str_buf_append`: append the String `src` to the String
    /// `dst` as `String#<<` does (frozen check, encoding negotiation,
    /// `Encoding::CompatibilityError`), without a dispatch. 0, or -1
    /// with an error pending.
    pub str_append: unsafe extern "C" fn(ctx: *mut MrContext, dst: MrValue, src: MrValue) -> c_int,
    /// `rb_str_new(NULL, len)`: an ASCII-8BIT String of `len` bytes whose
    /// contents are unspecified, as CRuby leaves them, with room for the
    /// terminator `RSTRING_PTR` writes. The caller writes the bytes it
    /// keeps (a `recv` buffer) and `rb_str_set_len`s the rest away.
    pub bytes_new_uninit: unsafe extern "C" fn(ctx: *mut MrContext, len: usize) -> MrValue,
    /// `rb_define_dummy_encoding`: define a dummy encoding named `name`
    /// (a replica of ASCII-8BIT, flagged dummy), appended to
    /// `Encoding.list` and given its `Encoding::` constants. Its index,
    /// or -1 with an error pending (the name is taken: ArgumentError;
    /// 256 encodings already: EncodingError).
    pub enc_define_dummy: unsafe extern "C" fn(ctx: *mut MrContext, name: *const c_char) -> c_int,
    /// `rb_enc_alias`: make `alias` another name of the encoding `orig`
    /// names. The encoding's index; -1 when `orig` names nothing (no
    /// error); -2 with an error pending (`alias` is taken).
    pub enc_alias: unsafe extern "C" fn(
        ctx: *mut MrContext,
        alias: *const c_char,
        orig: *const c_char,
    ) -> c_int,
    /// A new Array of the `len` values at `ptr`, in one copy (a row of
    /// a result set, say, where a push per column cost ~120 Ir each).
    /// MR_UNDEF with a TypeError pending if any of them is MR_UNDEF.
    pub ary_new_from_values:
        unsafe extern "C" fn(ctx: *mut MrContext, ptr: *const MrValue, len: usize) -> MrValue,
    /// `rb_integer_pack`'s bytes: the low `n` bytes of the Integer `v`,
    /// least significant first, into `out` — its two's complement when
    /// `two_comp` is set, its absolute value otherwise. Answers `v`'s sign
    /// (-1, 0, 1), doubled when the absolute value does not fit (CRuby's
    /// overflow rule); `c_int::MIN` with a TypeError pending when `v` is
    /// not an Integer.
    pub int_pack_le: unsafe extern "C" fn(
        ctx: *mut MrContext,
        v: MrValue,
        out: *mut u8,
        n: usize,
        two_comp: c_int,
    ) -> c_int,
    /// `rb_integer_unpack`'s value: the Integer whose `n` bytes at
    /// `bytes`, least significant first, are its absolute value — or,
    /// with `two_comp`, its two's complement, read as negative when the
    /// top bit is set. `negative` makes the result negative: the
    /// absolute value negated, or with `two_comp` the bytes less
    /// `2**(8n)` whatever the top bit (CRuby's reading).
    pub int_unpack_le: unsafe extern "C" fn(
        ctx: *mut MrContext,
        bytes: *const u8,
        n: usize,
        two_comp: c_int,
        negative: c_int,
    ) -> MrValue,
    /// The bit length of the Integer `v`'s absolute value (what
    /// `rb_absint_size` derives its byte count from); -1 with a
    /// TypeError pending when `v` is not an Integer.
    pub int_abs_bit_length: unsafe extern "C" fn(ctx: *mut MrContext, v: MrValue) -> i64,
    /// `rb_range_new`: a frozen Range, after `range_init`'s check that
    /// two non-nil ends answer `<=>` (ArgumentError "bad value for range"
    /// otherwise). No dispatch of `Range.new` / `initialize`.
    pub range_new: unsafe extern "C" fn(
        ctx: *mut MrContext,
        beg: MrValue,
        end: MrValue,
        exclude_end: c_int,
    ) -> MrValue,
    /// `rb_hash_fetch`: `Hash#fetch(key)` without a dispatch — the value,
    /// or MR_UNDEF with a KeyError pending (its `receiver` and `key` set).
    pub hash_fetch:
        unsafe extern "C" fn(ctx: *mut MrContext, hash: MrValue, key: MrValue) -> MrValue,
    /// `rb_hash_aset`: `Hash#[]=` without a dispatch — a new String key
    /// is copied and frozen (not under `compare_by_identity`), as
    /// [`MrApi::hash_set`] does not. 0, or -1 with an error pending.
    pub hash_aset:
        unsafe extern "C" fn(ctx: *mut MrContext, hash: MrValue, key: MrValue, v: MrValue) -> c_int,
    /// `rb_hash_size`: the number of pairs; -1 with a TypeError pending
    /// when `hash` is not a Hash.
    pub hash_size: unsafe extern "C" fn(ctx: *mut MrContext, hash: MrValue) -> i64,
    /// `rb_ary_store`: `ary[idx] = v` for an Integer index, a negative
    /// one counted from the end (IndexError past the start), the gap
    /// filled with nil. 0, or -1 with an error pending.
    pub ary_store:
        unsafe extern "C" fn(ctx: *mut MrContext, ary: MrValue, idx: i64, v: MrValue) -> c_int,
    /// The builtin `owner#sym` monoruby had installed once its own
    /// builtins were defined, run on `recv` without a method lookup:
    /// a monkey patch of the method, a prepended module or a subclass's
    /// override does not reach it, and its visibility is not checked —
    /// what a CRuby C function that does its work without a method call
    /// (`rb_ary_clear`, `rb_hash_delete`, `rb_mod_name`, …) is. `owner`
    /// is the class the C function belongs to. Where monoruby defines no
    /// such builtin it is
    /// [`MrApi::funcall_sym`]. `block` as there; with `kw_splat` set, a
    /// trailing Hash is passed as keywords, as by [`MrApi::funcall_kw`].
    /// The search starts at `owner` and goes up its ancestors (`Kernel#dup`
    /// for `owner` `Array`), skipping what the program defined; for a call
    /// on `owner` itself it starts at `owner`'s singleton class
    /// (`Time.at`, `GC.start`).
    pub call_builtin: unsafe extern "C" fn(
        ctx: *mut MrContext,
        owner: MrValue,
        sym: MrSym,
        recv: MrValue,
        argc: c_int,
        argv: *const MrValue,
        block: MrValue,
        kw_splat: c_int,
    ) -> MrValue,
    /// `rb_reg_nth_match`: group `nth` of the MatchData `md` (negative
    /// counts from the end, and reaching 0 or before it is nil, as in
    /// re.c), nil for a group that did not take part or is out of range,
    /// or for `md` nil.
    pub match_nth: unsafe extern "C" fn(ctx: *mut MrContext, md: MrValue, nth: c_int) -> MrValue,
    /// `rb_str_to_inum`: with `badcheck` the Integer `Kernel#Integer(str,
    /// base)` answers (ArgumentError for a malformed one), else
    /// `String#to_i(base)`. [`MR_UNDEF`] with an error pending.
    pub str_to_inum: unsafe extern "C" fn(
        ctx: *mut MrContext,
        str: MrValue,
        base: c_int,
        badcheck: c_int,
    ) -> MrValue,
    /// `rb_hash_delete`: remove `key` from `hash` without a dispatch of
    /// `delete` (a frozen Hash raises). The value it had, or [`MR_UNDEF`]
    /// with `*found` 0 when there was none; [`MR_UNDEF`] with `*found` 1
    /// and an error pending when the removal raised.
    pub hash_delete: unsafe extern "C" fn(
        ctx: *mut MrContext,
        hash: MrValue,
        key: MrValue,
        found: *mut c_int,
    ) -> MrValue,
    /// `rb_time_nano_new`: a local Time `sec` seconds and `nsec`
    /// nanoseconds after the epoch, without a call of `Time.at`.
    /// [`MR_UNDEF`] with an error pending out of range.
    pub time_new: unsafe extern "C" fn(ctx: *mut MrContext, sec: i64, nsec: i64) -> MrValue,
    /// `rb_obj_alloc`: an instance of the class `klass` from its
    /// allocator, without a call of `allocate` (TypeError for a module, a
    /// singleton class or a class whose allocator is undefined).
    pub obj_alloc: unsafe extern "C" fn(ctx: *mut MrContext, klass: MrValue) -> MrValue,
    /// What the calling OS thread is to the interpreter, for C code that
    /// was entered with no context: a function of the extension called
    /// through a pointer by Fiddle or by other C code, not by a Ruby
    /// call of the extension. Takes no context for that reason.
    ///
    /// - `0`: not a thread of the interpreter.
    /// - `1`: a Ruby thread, but with nothing to call the interpreter
    ///   through (it is not inside a call into C, or that call released
    ///   the GVL).
    /// - `2`: a Ruby thread inside a call into C that holds the GVL: one
    ///   of Fiddle's, or of a method of another extension. `*out` is
    ///   then a context for calling back, valid until the innermost such
    ///   call returns, and `*serial` a number that differs between two
    ///   such calls of the thread. Values rooted with `temp_push`
    ///   through it stay rooted until that call returns.
    ///
    /// Either pointer may be null.
    pub foreign_ctx: unsafe extern "C" fn(out: *mut MrContext, serial: *mut u64) -> c_int,
    /// CRuby's `rb_thread_call_with_gvl`: called from C code that a
    /// blocking call of this thread runs without the GVL
    /// ([`MrApi::call_blocking`], or a Fiddle function declared
    /// blocking), take the GVL back, run `f(arg)` and release it again.
    /// `f` returns 0, or nonzero with an error pending in the
    /// interpreter; it must return, not `longjmp` out.
    ///
    /// - `0`: the thread is in no such call (it holds the GVL, or is no
    ///   Ruby thread); `f` was not run.
    /// - `1`: `f` ran.
    /// - `-1`: `f` failed, or an earlier callback of the same blocking
    ///   call had and `f` was not run. The blocking call raises the error
    ///   once its function returns, which should be soon; `*region` is
    ///   the `arg` that function was given if it is `region_f` (the
    ///   caller's own, which it can then leave at once), else null.
    ///
    /// A null `f` only asks: `1` when the thread is in a blocking call
    /// without the GVL, else `0`. `region` may be null.
    pub call_with_gvl: unsafe extern "C" fn(
        f: Option<unsafe extern "C" fn(*mut c_void) -> c_int>,
        arg: *mut c_void,
        region_f: Option<MrBlockingFn>,
        region: *mut *mut c_void,
    ) -> c_int,
    /// Say how large the payloads of the kind `ops` are
    /// (`ObjectSpace.memsize_of`): `size` is given one and answers its
    /// bytes. It must neither call into the interpreter nor `longjmp`.
    /// Objects of a kind without one are counted by their cell alone.
    pub native_set_size: unsafe extern "C" fn(
        ctx: *mut MrContext,
        ops: *const MrNativeOps,
        size: unsafe extern "C" fn(data: *mut c_void) -> usize,
    ),
    /// Have `f(data)` run when the call into C that
    /// [`MrApi::foreign_ctx`] tells of on this thread returns, on this
    /// thread and with the context still valid: the end of what the
    /// caller keeps for that call. `f` must not raise. `-1`, and `f` is
    /// never run, where `foreign_ctx` does not answer `2`; else `0`.
    pub foreign_return: unsafe extern "C" fn(
        f: unsafe extern "C" fn(data: *mut c_void),
        data: *mut c_void,
    ) -> c_int,
    /// The block given to the method whose call [`MrApi::foreign_ctx`]
    /// tells of, or `MR_UNDEF`.
    pub foreign_block: unsafe extern "C" fn() -> MrValue,
    /// Tell of this extension's copy of the C API layer, which `layer`
    /// describes for as long as the extension is loaded.
    pub layer_register: unsafe extern "C" fn(ctx: *mut MrContext, layer: *const MrLayer),
    /// The layer whose frame C code with the stack pointer `sp` runs under:
    /// the innermost of all the frames that belong to the innermost call
    /// into C. A layer without a frame, which can only be left, when there
    /// is none and Fiddle made that call to a function that may raise; null
    /// when there is none at all.
    pub running_layer: unsafe extern "C" fn(sp: *const c_void) -> *const MrLayer,
    /// [`MrApi::define_method_data`] for a method that stands for the C
    /// function `func` (`rb_define_method`): two methods of one class and
    /// arity over the same `func` are `==`, each with a name of its own.
    pub define_method_func: unsafe extern "C" fn(
        ctx: *mut MrContext,
        klass: MrValue,
        name: *const c_char,
        f: MrMethodDataFn,
        data: *mut c_void,
        func: *const c_void,
        argc: c_int,
        flags: u32,
    ),
    /// `rb_call_super_kw`: [`MrApi::call_super`], with the last of `argv`
    /// passed as keywords when `kw_splat` is set and it is a Hash. Both
    /// call `method_missing` where there is no superclass method.
    pub call_super_kw: unsafe extern "C" fn(
        ctx: *mut MrContext,
        argc: c_int,
        argv: *const MrValue,
        block: MrValue,
        kw_splat: c_int,
    ) -> MrValue,
    /// `rb_errinfo`: the exception being handled in C code, which is `$!`
    /// too where no `rescue` clause runs. A boxed non-local exit
    /// ([`MrApi::error_take`]) is answered only when `raw` is set, and is
    /// nil without it. Kept per fiber, and alive, by the interpreter,
    /// which clears it when an error reaches Ruby code.
    pub errinfo_get: unsafe extern "C" fn(ctx: *mut MrContext, raw: c_int) -> MrValue,
    /// `rb_set_errinfo`, without its type check.
    pub errinfo_set: unsafe extern "C" fn(ctx: *mut MrContext, v: MrValue),
    /// `rb_str_modify_expand`: [`MrApi::str_modify`] with room for
    /// `additional` bytes after the ones there. Nonzero with an error
    /// pending.
    pub str_modify_expand:
        unsafe extern "C" fn(ctx: *mut MrContext, v: MrValue, additional: usize) -> c_int,
    /// `rb_str_locktmp` / `rb_str_unlocktmp`: no write to the String goes
    /// through while it is locked. Nonzero with an error pending (locked
    /// already, or not locked).
    pub str_tmplock: unsafe extern "C" fn(ctx: *mut MrContext, v: MrValue, on: c_int) -> c_int,
    /// `rb_block_lambda`: a block literal as a lambda; a Proc given as the
    /// block is answered as it is.
    pub block_lambda: unsafe extern "C" fn(ctx: *mut MrContext, block: MrValue) -> MrValue,
    /// Make `proc`, a fresh `Method#to_proc` of a C function, what
    /// `rb_proc_new` answers: no lambda.
    pub proc_no_lambda: unsafe extern "C" fn(ctx: *mut MrContext, proc: MrValue),
    /// `rb_iter_break_value`, called from a method: sets the pending error
    /// that does what `break val` in the innermost running Ruby block
    /// would, or a LocalJumpError.
    pub iter_break: unsafe extern "C" fn(ctx: *mut MrContext, val: MrValue),
    /// `rb_const_remove`: the constant's value, `MR_UNDEF` when `outer`
    /// itself has none of that name. The name is not checked.
    pub const_remove:
        unsafe extern "C" fn(ctx: *mut MrContext, outer: MrValue, name: *const c_char) -> MrValue,
    /// `rb_eFatal`, the class no constant names.
    pub fatal_class: unsafe extern "C" fn(ctx: *mut MrContext) -> MrValue,
    /// `rb_class_new`: an unnamed subclass, for which `inherited` is not
    /// called.
    pub class_new: unsafe extern "C" fn(ctx: *mut MrContext, superclass: MrValue) -> MrValue,
    /// `rb_frame_callee`: the name the running method was called by (an
    /// alias's own), as a Symbol; `MR_UNDEF` outside a method.
    pub frame_callee: unsafe extern "C" fn(ctx: *mut MrContext) -> MrValue,
    /// `rb_io_get_write_io`: the IO that is written to when `io` is, the
    /// write side of a duplex `popen` stream and `io` itself for any
    /// other object. Runs no Ruby.
    pub io_write_io: unsafe extern "C" fn(ctx: *mut MrContext, io: MrValue) -> MrValue,
}

/// A copy of the C API layer, as the interpreter and the other copies see it
/// ([`MrApi::layer_register`]). None of the functions calls the interpreter.
#[repr(C)]
pub struct MrLayer {
    /// The innermost frame of it on this thread, an address on the machine
    /// stack; null when there is none.
    pub cur: unsafe extern "C" fn() -> *mut c_void,
    /// Make that `frame`, one `cur` has answered, or none.
    pub set_cur: unsafe extern "C" fn(frame: *mut c_void),
    /// Leave the running C functions for that frame, an exception being
    /// pending in the interpreter. Does not return.
    pub leave: unsafe extern "C" fn(),
}

/// Set in [`MrIoState::mode`] next to the FMODE_* bits for an IO object
/// that was allocated and never initialized — CRuby's `RFile` with a NULL
/// `fptr`, which `rb_io_check_initialized` raises "uninitialized stream"
/// for. Never passed back to [`MrApi::io_update`].
pub const MR_IO_UNINIT: c_int = 1 << 30;

/// [`MrApi::io_state`]'s result. `mode` holds CRuby's FMODE_* bits, and
/// [`MR_IO_UNINIT`].
#[repr(C)]
#[derive(Debug, Clone, Copy)]
pub struct MrIoState {
    pub fd: c_int,
    pub mode: c_int,
    /// Bytes read from the descriptor and not yet consumed; valid until
    /// the interpreter next runs.
    pub rbuf: *const u8,
    pub rbuf_len: usize,
}

/// [`MrApi::call_blocking_ubf`]'s `ubf` for "no function, interrupt the
/// syscall" — the value of CRuby's `RUBY_UBF_IO` / `RUBY_UBF_PROCESS`.
pub const MR_UBF_IO: usize = usize::MAX;

/// Onigmo's own functions, with the types of `onigmo.h` erased to
/// `c_void` (`regex_t *`, `OnigRegion *`) — the header the extension
/// compiles against declares the real ones, and the layer's wrappers
/// cast. Signatures are Onigmo 6.2's; `OnigPosition` is `isize`.
#[repr(C)]
pub struct MrOnigApi {
    pub search: unsafe extern "C" fn(
        reg: *mut c_void,
        str: *const u8,
        end: *const u8,
        start: *const u8,
        range: *const u8,
        region: *mut c_void,
        option: u32,
    ) -> isize,
    pub match_at: unsafe extern "C" fn(
        reg: *mut c_void,
        str: *const u8,
        end: *const u8,
        at: *const u8,
        region: *mut c_void,
        option: u32,
    ) -> isize,
    pub region_new: unsafe extern "C" fn() -> *mut c_void,
    pub region_init: unsafe extern "C" fn(region: *mut c_void),
    pub region_free: unsafe extern "C" fn(region: *mut c_void, free_self: c_int),
    pub region_clear: unsafe extern "C" fn(region: *mut c_void),
    pub region_copy: unsafe extern "C" fn(to: *mut c_void, from: *const c_void),
    pub region_resize: unsafe extern "C" fn(region: *mut c_void, n: c_int) -> c_int,
    pub region_set: unsafe extern "C" fn(region: *mut c_void, at: c_int, beg: c_int, end: c_int) -> c_int,
    pub free: unsafe extern "C" fn(reg: *mut c_void),
    pub name_to_backref_number: unsafe extern "C" fn(
        reg: *mut c_void,
        name: *const u8,
        name_end: *const u8,
        region: *const c_void,
    ) -> c_int,
    /// `func(name, name_end, ngroups, group_nums, reg, arg)`.
    pub foreach_name: unsafe extern "C" fn(
        reg: *mut c_void,
        func: unsafe extern "C" fn(*const u8, *const u8, c_int, *mut c_int, *mut c_void, *mut c_void) -> c_int,
        arg: *mut c_void,
    ) -> c_int,
    pub number_of_names: unsafe extern "C" fn(reg: *const c_void) -> c_int,
    pub number_of_captures: unsafe extern "C" fn(reg: *const c_void) -> c_int,
    pub number_of_capture_histories: unsafe extern "C" fn(reg: *const c_void) -> c_int,
    /// `onig_error_code_to_str(buf, code)` without the optional
    /// `OnigErrorInfo` (only `onig_new` produces one, and the extension
    /// never compiles a pattern of its own through this table).
    pub error_code_to_str: unsafe extern "C" fn(buf: *mut u8, code: isize) -> c_int,
    /// The interpreter's `OnigEncodingType` for an encoding name
    /// (ASCII-8BIT's when Onigmo has no codec for it); never null. The C
    /// API layer copies it into the `rb_encoding` record of that name.
    pub encoding: unsafe extern "C" fn(name: *const c_char) -> *const c_void,
}

unsafe impl Sync for MrOnigApi {}
