use super::*;
use std::{
    ffi::OsString,
    os::unix::ffi::{OsStrExt, OsStringExt},
    path::PathBuf,
};

pub(crate) mod argf;
mod arithmetic_sequence;
pub(crate) mod array;
mod crypt;
mod binding;
mod bool_class;
pub(crate) mod class;
mod dir;
pub(crate) mod encoding;
pub(crate) mod errno;
pub(crate) mod enumerator;
mod exception;
mod false_class;
mod fiber;
pub(crate) mod fiddle;
mod file;
mod fnmatch;
mod gc;
pub(crate) mod hash;
mod io;
mod io_buffer;
mod io_console;
mod coverage;
mod json;
pub(crate) mod kernel;
mod main_object;
mod marshal;
mod match_data;
mod math;
mod method;
mod module;
mod nil_class;
mod numeric;
mod object;
pub(crate) mod proc;
pub(crate) mod process;
mod ractor;
mod random;
pub(crate) mod range;
mod regexp;
pub(crate) use module::{
    autoload_feature_in_flight, autoload_pending, autoload_running_here, is_const_name_bytes,
};
pub(crate) use exception::{mesg_value, set_mesg_or_default};
pub(crate) use regexp::{
    check_match_encoding, check_regexp_preprocess, prepare_match, regexp_inner_from_parts,
    regexp_inner_from_string,
};
mod set;
pub(crate) mod spawn;
pub(crate) mod string;
pub(crate) mod struct_class;
pub(crate) mod data_class;
pub(crate) mod symbol;
mod object_space;
mod thread;
pub(crate) use thread::fiber_local_table;
pub(crate) mod time;
pub(crate) mod tracepoint;
pub(crate) mod iseq;
mod prism;
mod true_class;
mod warning;
#[cfg(test)]
mod declared_args_tests;

#[cfg(target_arch = "x86_64")]
use crate::codegen::jitgen::AbstractState;
use codegen::jitgen::asmir::*;
pub use monoasm::*;
use monoruby_attr::monoruby_builtin;
use num::ToPrimitive;
pub(crate) use kernel::object_send;
pub(crate) use numeric::complex::{
    exact_parts_op as complex_exact_parts_op, has_exact_part as complex_has_exact_part,
    native_product_has_nan as complex_product_has_nan, native_safe_mul as complex_safe_mul,
};
pub(crate) use kernel::{basic_obj_respond_to, class_responds_to, respond_to_question};
pub(crate) use kernel::collect_backtrace;
pub(crate) use method::source_path_line as method_source_path_line;
pub(crate) use kernel::{
    CheckedName, SEND_SIG, checked_name, old_style_backtrace, parse_kernel_float,
    parse_kernel_integer, send_unknown_name,
};
pub(crate) use process::signal_name_to_number;
pub(crate) use io::{write_error_str, write_side_io};
pub(crate) use fiber::{close_scheduler, thread_fiber_scheduler};
pub use time::TimeInner;

//
// Builtin methods.
//

/// The default source encoding an `eval`'d String contributes when it
/// has no `# encoding:` magic comment: the string's own encoding
/// (CRuby). `None` for UTF-8 (the default anyway) and non-String
/// receivers, so callers can pass the result straight through.
pub(crate) fn eval_src_encoding(code: Value) -> Option<String> {
    let inner = code.is_rstring_inner()?;
    let enc = inner.encoding();
    if enc == crate::value::rvalue::Encoding::UTF8 {
        None
    } else {
        Some(enc.name().to_string())
    }
}

/// The file name argument of an `eval` (`Kernel#eval`, `Binding#eval`,
/// `instance_eval`, `class_eval`), with its encoding left for the parse
/// that follows: the eval'd code's path — `__FILE__`, its backtrace
/// lines — is that String, in the encoding it came in (#2096), whether its
/// bytes are UTF-8 text or not (#3150).
pub(crate) fn eval_file_name(
    vm: &mut Executor,
    globals: &mut Globals,
    name: Value,
) -> Result<PathBuf> {
    let name = name.coerce_to_rstring(vm, globals)?;
    crate::parser::set_eval_name_encoding(Some(name.encoding()));
    Ok(OsString::from_vec(name.as_bytes().to_vec()).into())
}

/// The file name of an `eval` that is given none: `(eval at FILE:LINE)`,
/// from the call in the frame *caller*. It is BINARY unless FILE is not
/// ASCII, and then in the encoding of that.
pub(crate) fn default_eval_file_name(globals: &Globals, caller: Cfp, pc: BytecodePtr) -> PathBuf {
    let mut name = b"(eval at ".to_vec();
    let mut encoding = Encoding::Ascii8;
    match globals.store.get_caller_loc(caller, Some(pc)) {
        Some((source, line)) => {
            let file = source.path.as_os_str().as_bytes();
            if !file.is_ascii() {
                encoding = source.path_encoding();
            }
            name.extend_from_slice(file);
            name.extend_from_slice(format!(":{line})").as_bytes());
        }
        None => name.extend_from_slice(b"<internal>:0)"),
    }
    crate::parser::set_eval_name_encoding(Some(encoding));
    OsString::from_vec(name).into()
}

/// The source bytes of an `eval` argument. A String's bytes are taken
/// verbatim — non-UTF-8 bytes in its literals (a `# encoding:`-tagged
/// eval source) must reach the parser unmangled, and `coerce_to_string`
/// would escape them. Non-String receivers keep the `to_str` coercion.
pub(crate) fn eval_source_bytes(
    vm: &mut Executor,
    globals: &mut Globals,
    code: Value,
) -> Result<Vec<u8>> {
    if let Some(inner) = code.is_rstring_inner() {
        Ok(inner.as_bytes().to_vec())
    } else {
        Ok(code.coerce_to_string(vm, globals)?.into_bytes())
    }
}

pub(crate) fn init_builtins(globals: &mut Globals) {
    object::init(globals);
    let module = globals.define_builtin_class_under_obj("Module", MODULE_CLASS, ObjTy::MODULE);
    globals.define_builtin_class("Class", CLASS_CLASS, module, OBJECT_CLASS, ObjTy::CLASS);
    true_class::init(globals);
    false_class::init(globals);
    nil_class::init(globals);
    bool_class::init(globals);
    module::init(globals);
    class::init(globals);

    let kernel = kernel::init(globals);
    exception::init(globals);
    errno::init(globals);
    numeric::init(globals);
    string::init(globals);
    array::init(globals);
    hash::init(globals);
    regexp::init(globals);
    range::init(globals);
    proc::init(globals);
    method::init(globals);
    fiber::init(globals);
    enumerator::init(globals);
    arithmetic_sequence::init(globals);
    time::init(globals);
    io::init(globals);
    io_buffer::init(globals);
    io_console::init(globals);
    struct_class::init(globals);
    data_class::init(globals);
    file::init(globals);
    argf::init(globals);
    fiddle::init(globals, kernel.id());
    marshal::init(globals);
    math::init(globals);
    process::init(globals);
    thread::init(globals);
    gc::init(globals);
    warning::init(globals);
    ractor::init(globals);
    random::init(globals);
    symbol::init(globals);
    binding::init(globals);
    tracepoint::init(globals, kernel.id());
    iseq::init(globals, kernel.id());
    dir::init(globals);
    match_data::init(globals);
    set::init(globals);
    json::init(globals);
    coverage::init(globals);
    crypt::init(globals);
    prism::init(globals, kernel.id());
    object_space::init(globals);
    main_object::init(globals);
    globals.object_class().include_module(kernel).unwrap();
}

/// Parse `s` as a floating-point number using CRuby's `String#to_f`
/// rules: leading whitespace and an optional sign are allowed,
/// underscores may sit *between* two digits (a leading `_` or `__`
/// terminates the run), and any trailing junk is silently dropped.
/// Returns `(value, had_trailing_junk)` so callers like
/// `Kernel#Float` can reject the strict-mode case while `String#to_f`
/// ignores it.
///
/// Internally we walk the input once, build a normalized
/// `[+-]?DIGITS[.DIGITS][eEXP]` string with the underscores stripped,
/// and hand the result to Rust's `f64::from_str` so the final
/// conversion uses the same correctly-rounded path Ruby relies on.
fn parse_f64(s: &str) -> (f64, bool) {
    // CRuby's `ISSPACE` also counts the vertical tab, which Rust's
    // `is_ascii_whitespace` leaves out.
    let trimmed = s.trim_start_matches(|c: char| c.is_ascii_whitespace() || c == '\u{b}');
    let mut iter = trimmed.chars().peekable();
    let mut buf = String::with_capacity(trimmed.len());

    if let Some(&c) = iter.peek() {
        if c == '+' || c == '-' {
            buf.push(c);
            iter.next();
        }
    }

    /// Consume a digit run, tolerating `_` between two digit
    /// characters. Returns true if at least one digit was consumed.
    fn consume_digits(
        iter: &mut std::iter::Peekable<std::str::Chars<'_>>,
        out: &mut String,
    ) -> bool {
        let mut any = false;
        loop {
            match iter.peek() {
                Some(c) if c.is_ascii_digit() => {
                    out.push(*c);
                    iter.next();
                    any = true;
                }
                Some(&'_') if any => {
                    // `_` is only accepted when the previous char was
                    // a digit *and* the next is also a digit. Peek
                    // ahead to verify the trailing side; on failure
                    // (e.g. `1_e10` or `1__0`) leave the `_` in place
                    // so the outer parser stops here.
                    let mut clone = iter.clone();
                    clone.next();
                    if matches!(clone.peek(), Some(c) if c.is_ascii_digit()) {
                        iter.next();
                        continue;
                    }
                    break;
                }
                _ => break,
            }
        }
        any
    }

    let any_int = consume_digits(&mut iter, &mut buf);

    if iter.peek() == Some(&'.') {
        let mut clone = iter.clone();
        clone.next();
        if matches!(clone.peek(), Some(c) if c.is_ascii_digit()) {
            buf.push('.');
            iter.next();
            consume_digits(&mut iter, &mut buf);
        } else if any_int {
            // A dot may stand alone after an integer run: `"1."` is
            // 1.0 and `"1.e-2"` is 0.01 (both accepted by `Float()`
            // too). Rust's parser wants a digit after the dot, so
            // normalise to `.0` — the exponent, if any, still applies.
            buf.push_str(".0");
            iter.next();
        }
    }

    if matches!(iter.peek(), Some(&'e') | Some(&'E')) {
        let mut clone = iter.clone();
        clone.next();
        if matches!(clone.peek(), Some(&'+') | Some(&'-')) {
            clone.next();
        }
        if matches!(clone.peek(), Some(c) if c.is_ascii_digit()) {
            buf.push('e');
            iter.next();
            if matches!(iter.peek(), Some(&'+') | Some(&'-')) {
                buf.push(*iter.peek().unwrap());
                iter.next();
            }
            consume_digits(&mut iter, &mut buf);
        }
    }

    let err = iter.peek().is_some();
    let f = if any_int || buf.contains('.') {
        // Strip the optional leading sign for the actual parse — Rust's
        // `f64::from_str` accepts it but we want the all-zero short
        // circuit to avoid `-0`-vs-`+0` weirdness on empty mantissas.
        buf.parse::<f64>().unwrap_or(0.0)
    } else {
        0.0
    };
    (f, err)
}

/// These Ruby bodies implement methods with native signatures in CRuby.
/// Record the bodies once at bootstrap, so aliases and twins share the
/// metadata while user overrides retain their own parameters and location.
pub(crate) fn init_native_reflection(globals: &mut Globals) {
    let enumerable = globals
        .store
        .get_constant_noautoload(OBJECT_CLASS, IdentId::get_id("Enumerable"))
        .expect("missing Enumerable")
        .as_class_id();
    for (class, name) in [
        (CLASS_CLASS, "new"),
        (ARRAY_CLASS, "[]"),
        (COMPLEX_CLASS, "numerator"),
        (COMPLEX_CLASS, "denominator"),
        (NUMERIC_CLASS, "nonzero?"),
        (STRING_CLASS, "bytes"),
        (enumerable, "map"),
        (HASH_CLASS, "select"),
    ] {
        let id = IdentId::get_id(name);
        let fid = globals
            .store
            .check_method_for_class(class, id)
            .and_then(|entry| entry.func_id())
            .unwrap_or_else(|| panic!("missing Ruby builtin {name}"));
        globals.store[fid].set_native_reflection();
    }
}

///
/// Mark the builtins a frameless callee's body may call
/// (`globals::LeafCall`). Each one listed was read for the three things a
/// leaf must not do: run Ruby code (a dispatch, a block, a coercion of an
/// argument outside the form the entry names), reach a safepoint, or look
/// at a frame other than its own.
///
pub(crate) fn init_leaf_builtins(globals: &mut Globals) {
    use crate::globals::LeafCall::{self, *};
    let table: &[(ClassId, bool, &[&str], LeafCall)] = &[
        (THREAD_CLASS, true, &["current"], Always),
        (FIBER_CLASS, true, &["current"], Always),
        (BASIC_OBJECT_CLASS, false, &["==", "equal?"], Always),
        // `Kernel#class` / `#nil?` and `Object#frozen?`, as an Object
        // finds them.
        (OBJECT_CLASS, false, &["class", "nil?", "frozen?"], Always),
        (NIL_CLASS, false, &["nil?"], Always),
        (FLOAT_CLASS, false, &["to_s", "abs"], Always),
        (INTEGER_CLASS, false, &["to_s"], IntArgs),
        (SYMBOL_CLASS, false, &["to_s"], Always),
        (ARRAY_CLASS, false, &["empty?", "size", "length"], Always),
        (ARRAY_CLASS, false, &["__first", "__last", "pop", "shift"], IntArgs),
        (HASH_CLASS, false, &["empty?", "size", "length"], Always),
        (
            STRING_CLASS,
            false,
            &["empty?", "size", "length", "bytesize", "to_sym", "__strscan_match"],
            Always,
        ),
        (STRING_CLASS, false, &["byteslice", "getbyte"], IntArgs),
    ];
    for (class, singleton, names, leaf) in table {
        let class = if *singleton {
            globals.store.get_metaclass(*class).id()
        } else {
            *class
        };
        for name in *names {
            if let Some(fid) = globals
                .store
                .check_method_for_class(class, IdentId::get_id(name))
                .and_then(|e| e.func_id())
                && matches!(globals.store[fid].kind, FuncKind::Builtin { .. })
            {
                globals.store.set_leaf_builtin(fid, *leaf);
            }
        }
    }
    if let Some(fid) = globals
        .store
        .check_method_for_class(BASIC_OBJECT_CLASS, IdentId::_EQ)
        .and_then(|e| e.func_id())
        && matches!(globals.store[fid].kind, FuncKind::Builtin { .. })
    {
        globals.store.set_identity_eq_fid(fid);
    }
}
