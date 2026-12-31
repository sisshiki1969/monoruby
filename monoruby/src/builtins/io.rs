use super::encoding::IoEcopts;
use super::file::{FilePath, open_path, read_onto};
use super::*;
use crate::value::coerce::CInt;
use crate::value::rvalue::io::{Fed, NewlineMode};
use crate::value::transcode::XmlMode;

//
// IO class
//

pub(super) fn init(globals: &mut Globals) {
    globals.define_builtin_class_under_obj("IO", IO_CLASS, ObjTy::IO);
    // `IO.new` and `IO.open` are Ruby (builtins/io.rb): allocate, then
    // dispatch `initialize`, as Class#new does it.
    globals.define_builtin(
        IO_CLASS,
        builtin_sig("initialize", IO_INITIALIZE_SIG).private(),
    );
    globals.store[IO_CLASS].set_alloc_func(io_alloc_func);
    globals.define_builtin(IO_CLASS, builtin_sig("<<", SHL_SIG));
    globals.define_builtin(IO_CLASS, builtin_sig("puts", PUTS_SIG));
    globals.define_builtin(IO_CLASS, builtin_sig("print", PRINT_SIG));
    globals.define_builtin(IO_CLASS, builtin_sig("printf", PRINTF_SIG));
    globals.define_builtin_func(IO_CLASS, "flush", flush, 0);
    globals.define_builtin_func(IO_CLASS, "inspect", io_inspect, 0);
    globals.define_builtin(IO_CLASS, builtin_sig("gets", GETS_SIG));
    globals.define_builtin(IO_CLASS, builtin_sig("readline", READLINE_SIG));
    globals.define_builtin(IO_CLASS, builtin("isatty", isatty, 0).aliases(&["tty?"]));
    globals.define_builtin_func(IO_CLASS, "close", close, 0);
    globals.define_builtin_func(IO_CLASS, "close_write", close_write, 0);
    globals.define_builtin_func(IO_CLASS, "close_read", close_read, 0);
    globals.define_builtin_func(IO_CLASS, "closed?", closed_, 0);
    globals.define_builtin_func(IO_CLASS, "sync", io_sync, 0);
    globals.define_builtin(IO_CLASS, builtin_sig("sync=", ASSIGN_SYNC_SIG));
    globals.define_builtin(IO_CLASS, builtin_sig("seek", SEEK_SIG));
    globals.define_builtin(IO_CLASS, builtin_sig("read", READ_SIG));
    // `IO.read(path, length = nil, offset = 0, **opts)`: the options are
    // keywords only, so a fourth positional Hash is an ArgumentError.
    globals.define_builtin(
        IO_CLASS,
        builtin("read", io_class_read, 1)
            .max(3)
            .kw(super::file::OPEN_KW)
            .kw_rest()
            .class_method(),
    );
    globals.define_builtin(
        IO_CLASS,
        builtin_sig("readlines", IO_CLASS_READLINES_SIG).class_method(),
    );
    globals.define_builtin(
        IO_CLASS,
        builtin_sig("sysopen", IO_SYSOPEN_SIG).class_method(),
    );
    globals.define_builtin(IO_CLASS, builtin("pipe", io_pipe, 0).max(3).class_method());
    globals.define_builtin(IO_CLASS, builtin_sig("popen", IO_POPEN_SIG).class_method());
    globals.define_builtin_func(IO_CLASS, "pid", io_pid, 0);
    globals.define_builtin_func(IO_CLASS, "fileno", io_fileno, 0);
    globals.define_builtin_alias(IO_CLASS, "to_i", "fileno");
    globals.define_builtin(IO_CLASS, builtin_sig("fcntl", IO_FCNTL_SIG));
    globals.define_builtin(IO_CLASS, builtin_sig("ioctl", IO_IOCTL_SIG));
    globals.define_builtin(
        IO_CLASS,
        builtin_sig("initialize_copy", IO_INITIALIZE_COPY_SIG),
    );
    globals.define_builtin(IO_CLASS, builtin_sig("reopen", IO_REOPEN_SIG));
    globals.define_builtin_func(IO_CLASS, "to_io", io_to_io, 0);
    globals.define_builtin(IO_CLASS, builtin_sig("write", IO_WRITE_METHOD_SIG));
    globals.define_builtin(IO_CLASS, builtin_sig("syswrite", IO_SYSWRITE_SIG));
    globals.define_builtin(IO_CLASS, builtin_sig("pread", IO_PREAD_SIG));
    globals.define_builtin(IO_CLASS, builtin_sig("pwrite", IO_PWRITE_SIG));
    globals.define_builtin(IO_CLASS, builtin_sig("sysread", IO_SYSREAD_SIG));
    globals.define_builtin(IO_CLASS, builtin_sig("__read_raw", IO_READ_RAW_SIG));
    globals.define_builtin(IO_CLASS, builtin_sig("__write_raw", IO_WRITE_RAW_SIG));
    globals.define_builtin(IO_CLASS, builtin_sig("readpartial", IO_READPARTIAL_SIG));
    globals.define_builtin(IO_CLASS, builtin_sig("read_nonblock", IO_READ_NONBLOCK_SIG));
    globals.define_builtin(
        IO_CLASS,
        builtin_sig("write_nonblock", IO_WRITE_NONBLOCK_SIG),
    );
    globals.define_builtin(IO_CLASS, builtin_sig("readlines", IO_READLINES_SIG));
    globals.define_builtin_func(IO_CLASS, "binmode", io_binmode, 0);
    globals.define_builtin_func(IO_CLASS, "binmode?", io_binmode_, 0);
    globals.define_builtin(IO_CLASS, builtin_sig("autoclose=", IO_AUTOCLOSE_SET_SIG));
    globals.define_builtin_func(IO_CLASS, "autoclose?", io_autoclose_, 0);
    globals.define_builtin(IO_CLASS, builtin_sig("advise", IO_ADVISE_SIG));
    globals.define_builtin(IO_CLASS, builtin("pos", io_pos, 0).aliases(&["tell"]));
    globals.define_builtin(IO_CLASS, builtin_sig("pos=", IO_POS_SET_SIG));
    globals.define_builtin_func(IO_CLASS, "rewind", io_rewind, 0);
    globals.define_builtin(IO_CLASS, builtin("eof?", io_eof_, 0).aliases(&["eof"]));
    globals.define_builtin_func(IO_CLASS, "getbyte", io_getbyte, 0);
    globals.define_builtin_func(IO_CLASS, "getc", io_getc, 0);
    globals.define_builtin(IO_CLASS, builtin_sig("ungetc", IO_UNGETC_SIG));
    globals.define_builtin(IO_CLASS, builtin_sig("ungetbyte", IO_UNGETBYTE_SIG));
    globals.define_builtin(IO_CLASS, builtin_sig("sysseek", IO_SYSSEEK_SIG));
    globals.define_builtin_func(IO_CLASS, "lineno", io_lineno, 0);
    globals.define_builtin(IO_CLASS, builtin_sig("lineno=", IO_LINENO_SET_SIG));
    globals.define_builtin(IO_CLASS, builtin("path", io_path, 0).aliases(&["to_path"]));
    globals.define_builtin_func(IO_CLASS, "fsync", io_fsync, 0);
    globals.define_builtin_func(IO_CLASS, "fdatasync", io_fdatasync, 0);
    globals.define_builtin_func(IO_CLASS, "close_on_exec?", io_close_on_exec_, 0);
    globals.define_builtin(
        IO_CLASS,
        builtin_sig("close_on_exec=", IO_CLOSE_ON_EXEC_SET_SIG),
    );
    globals.define_builtin(
        IO_CLASS,
        builtin_sig("select", IO_SELECT_SIG).class_method(),
    );
    globals.define_builtin(
        IO_CLASS,
        builtin("foreach", io_foreach, 1)
            .max(3)
            .kw_rest()
            .class_method(),
    );
    globals.define_builtin(
        IO_CLASS,
        builtin_sig("copy_stream", IO_COPY_STREAM_SIG).class_method(),
    );
    globals.define_builtin(
        IO_CLASS,
        builtin_sig("__closed_stream_error?", CLOSED_STREAM_ERROR_P_SIG).class_method(),
    );
    globals.define_builtin(IO_CLASS, builtin("set_encoding", set_encoding, 1).max(3));
    globals.define_builtin_func(IO_CLASS, "set_encoding_by_bom", set_encoding_by_bom, 0);
    globals.define_builtin_func(IO_CLASS, "external_encoding", external_encoding, 0);
    globals.define_builtin_func(IO_CLASS, "internal_encoding", internal_encoding, 0);
    globals.define_builtin(IO_CLASS, builtin_sig("wait", IO_WAIT_SIG));
    globals.define_builtin(
        IO_CLASS,
        builtin_sig("__scheduler_wait", IO_SCHEDULER_WAIT_SIG)
            .class_method()
            .private(),
    );
    globals.define_builtin(
        IO_CLASS,
        builtin_sig("__wait", IO_WAIT_MASK_SIG)
            .class_method()
            .private(),
    );
    globals.define_builtin_func(IO_CLASS, "timeout", io_timeout, 0);
    globals.define_builtin(IO_CLASS, builtin_sig("timeout=", IO_SET_TIMEOUT_SIG));
    globals.define_builtin(IO_CLASS, builtin_sig("wait_readable", IO_WAIT_READABLE_SIG));
    globals.define_builtin(IO_CLASS, builtin_sig("wait_writable", IO_WAIT_WRITABLE_SIG));
    globals.define_builtin(IO_CLASS, builtin_sig("wait_priority", IO_WAIT_PRIORITY_SIG));
    // (IO::READABLE / PRIORITY / WRITABLE, the event masks of `IO#wait`,
    //  are defined in `builtins/io.rb`.)
    // (The `open(2)` flags, RDONLY and the rest, are File::Constants',
    //  which IO includes: `builtins/file.rb`.)
    // (IO::SEEK_SET / SEEK_CUR / SEEK_END are already defined elsewhere
    //  in startup; do not re-define here.)
    let stdin = Value::new_io_stdin();
    globals.set_constant_by_str(OBJECT_CLASS, "STDIN", stdin);
    globals.set_gvar(IdentId::get_id("$stdin"), stdin);

    let stdout = Value::new_io_stdout();
    globals.set_constant_by_str(OBJECT_CLASS, "STDOUT", stdout);
    globals.set_gvar(IdentId::get_id("$stdout"), stdout);

    let stderr = Value::new_io_stderr();
    globals.set_constant_by_str(OBJECT_CLASS, "STDERR", stderr);
    globals.set_gvar(IdentId::get_id("$stderr"), stderr);
}

///
/// ### IO#initialize
///
/// - initialize(fd, mode = nil, **opts) -> self
///
/// (Re)associates the receiver with the file descriptor `fd`.
#[monoruby_builtin]
fn io_initialize(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    fd: Value,
    mode: Option<Value>,
    #[kw_rest] kw_rest: Option<Value>,
) -> Result<Value> {
    let kw = kw_rest.and_then(|v| v.try_hash_ty());
    vm.with_temp_scope(|vm| io_init_from_fd(vm, globals, lfp.self_val(), fd, mode, kw))?;
    Ok(lfp.self_val())
}

/// Fetch a keyword from the (optional) kwrest Hash of `IO.new`-family
/// callsites, mapping an explicit `nil` to `None`.
pub(super) fn kw_opt(
    vm: &mut Executor,
    globals: &mut Globals,
    kw: &Option<crate::value::Hashmap>,
    name: &str,
) -> Result<Option<Value>> {
    let Some(h) = kw else { return Ok(None) };
    Ok(h.get(Value::symbol(IdentId::get_id(name)), vm, globals)?
        .filter(|v| !v.is_nil()))
}

/// A mode string, or the encodings of one, is a C string to CRuby
/// (`StringValueCStr`).
pub(super) fn check_mode_null_byte(mode: &str) -> Result<()> {
    if mode.as_bytes().contains(&0) {
        return Err(MonorubyErr::argumenterr("string contains null byte"));
    }
    Ok(())
}

/// Parse a CRuby fmode string `[rwa]['+'|'b'|'t'|'x']*[:ext[:int]]`.
/// Returns `(base ("r"/"w"/"a" [+ "+"]), binmode, textmode, enc_part)`.
fn parse_fmode(s: &str) -> Result<(String, bool, bool, Option<String>)> {
    check_mode_null_byte(s)?;
    let invalid = || MonorubyErr::argumenterr(format!("invalid access mode {s}"));
    let (m, enc) = match s.split_once(':') {
        Some((a, b)) => (a, Some(b.to_string())),
        None => (s, None),
    };
    let mut chars = m.chars();
    let first = chars.next().ok_or_else(invalid)?;
    if !matches!(first, 'r' | 'w' | 'a') {
        return Err(invalid());
    }
    let (mut plus, mut bin, mut text) = (false, false, false);
    for c in chars {
        match c {
            '+' if !plus => plus = true,
            'b' if !bin && !text => bin = true,
            't' if !text && !bin => text = true,
            'x' if first == 'w' => {}
            _ => return Err(invalid()),
        }
    }
    let mut base = first.to_string();
    if plus {
        base.push('+');
    }
    Ok((base, bin, text, enc))
}

/// CRuby's `extract_binmode`: the `binmode:` / `textmode:` options read
/// against the `b` / `t` the mode string already carries (`bin_str` /
/// `text_str`). A keyword matching the flag the mode set is "specified
/// twice", a keyword against the *other* flag is "both textmode and
/// binmode specified", and a `false` keyword sets nothing. Answers the
/// `(FMODE_BINMODE, FMODE_TEXTMODE)` pair.
pub(super) fn extract_binmode(
    vm: &mut Executor,
    globals: &mut Globals,
    kw: &Option<crate::value::Hashmap>,
    bin_str: bool,
    text_str: bool,
) -> Result<(bool, bool)> {
    let kw_bin = kw_opt(vm, globals, kw, "binmode")?;
    let kw_text = kw_opt(vm, globals, kw, "textmode")?;
    let mut bin = bin_str;
    let mut text = text_str;
    let both = || {
        Err(MonorubyErr::argumenterr(
            "both textmode and binmode specified",
        ))
    };
    if let Some(v) = kw_text {
        if text {
            return Err(MonorubyErr::argumenterr("textmode specified twice"));
        }
        if bin {
            return both();
        }
        if v.as_bool() {
            text = true;
        }
    }
    if let Some(v) = kw_bin {
        if bin {
            return Err(MonorubyErr::argumenterr("binmode specified twice"));
        }
        if text {
            return both();
        }
        if v.as_bool() {
            bin = true;
        }
    }
    if bin && text {
        return both();
    }
    Ok((bin, text))
}

/// The body of `IO#initialize`, and of `File#initialize` given a
/// descriptor (CRuby's `rb_io_initialize` + `rb_io_extract_modeenc`):
/// validates the fd, resolves mode/binmode/encodings from the positional
/// mode argument and the keyword options `kw` (with all the "specified
/// twice" conflict checks), and (re)associates `obj` with the descriptor.
pub(super) fn io_init_from_fd(
    vm: &mut Executor,
    globals: &mut Globals,
    mut obj: Value,
    fd: Value,
    pos_mode: Option<Value>,
    kw: Option<crate::value::Hashmap>,
) -> Result<()> {
    // fd: implicit #to_int conversion (TypeError for nil/String/IO).
    let fd = fd.num2long(vm, globals)?;
    let fd_i32 = fd as i32;

    // `invalid:` / `undef:` / `replace:` for what the stream reads.
    let ecopts = super::encoding::io_read_ecopts(vm, globals, 0, kw)?;

    // Mode: positional arg vs `mode:` option — both given is an error.
    let pos_mode = pos_mode.filter(|v| !v.is_nil());
    let kw_mode = kw_opt(vm, globals, &kw, "mode")?;
    if pos_mode.is_some() && kw_mode.is_some() {
        return Err(MonorubyErr::argumenterr("mode specified twice"));
    }
    // A mode value is an Integer of File::Constants flags (#to_int) or
    // else a String (#to_str, whose TypeError is the one for neither):
    // `rb_io_extract_modeenc` asks `rb_check_to_integer` first.
    let mode_str: Option<String> = match pos_mode.or(kw_mode) {
        None => None,
        Some(v) => {
            if let Some(s) = v.is_str() {
                Some(s.to_string())
            } else if let Some(flags) = v.check_to_int(vm, globals)? {
                let flags = flags.num2long(vm, globals)?;
                let m = super::file::mode_string_from_flags(flags);
                // The internal no-truncate spellings ("w-"/"-w") only
                // affect File-open truncation; wrapping an existing fd
                // never truncates, so they mean plain write-only here.
                Some(match m.as_str() {
                    "w-" | "-w" => "w".to_string(),
                    _ => m,
                })
            } else {
                Some(v.coerce_to_string(vm, globals)?)
            }
        }
    };

    let (fd_r, fd_w) = fd_rw_mode(fd_i32);
    let (base, bin_str, text_str, menc) = match &mode_str {
        Some(s) => parse_fmode(s)?,
        None => {
            // Default mode from the descriptor's own access mode.
            let base = match (fd_r, fd_w) {
                (true, true) => "r+",
                (false, true) => "w",
                _ => "r",
            };
            (base.to_string(), false, false, None)
        }
    };

    let (binmode, fmode_text) = extract_binmode(vm, globals, &kw, bin_str, text_str)?;
    if binmode && newline_decorator_given(vm, globals, kw)? {
        return Err(MonorubyErr::argumenterr("newline decorator with binary mode"));
    }

    // Encodings: the mode string's suffix and the options, read (and
    // rejected) before the descriptor is touched.
    let names = open_enc_names(vm, globals, menc.as_deref(), kw)?;
    // A "BOM|utf-..." external asks for byte-order-mark detection; the
    // name after the prefix is the fallback when the stream has no BOM.
    let bom = names.is_some_and(|n| n.bom);

    let (readable, writable) = match base.as_str() {
        "r" => (true, false),
        "w" | "a" => (false, true),
        _ => (true, true), // "r+", "w+", "a+"
    };
    // Without a mode `rb_io_extract_modeenc` checks the encodings as for
    // `"r"`; the descriptor's own access mode is taken only afterwards.
    let mode_readable = mode_str.is_none() || readable;
    let (slot, i) =
        resolve_open_encodings(globals, names, binmode, mode_readable, readable, writable)?;

    // The descriptor itself is looked at only now: `rb_io_initialize`
    // reads the mode and the options (`rb_io_extract_modeenc`) first, so
    // an unknown `external_encoding:` is reported even for a bad one.
    // SAFETY: F_GETFD reads no memory.
    if fd_i32 < 0 || unsafe { libc::fcntl(fd_i32, libc::F_GETFD) } == -1 {
        let err = std::io::Error::from_raw_os_error(libc::EBADF);
        // CRuby's message is the bare strerror ("Bad file descriptor").
        return Err(MonorubyErr::errno_plain(&globals.store, &err));
    }

    // The requested access mode must be satisfiable by the fd itself.
    if (readable && !fd_r) || (writable && !fd_w) {
        let err = std::io::Error::from_raw_os_error(libc::EINVAL);
        return Err(MonorubyErr::errno_plain(&globals.store, &err));
    }

    // `:autoclose` / `:path` options; never double-own an fd another
    // monoruby IO already closes (see OWNED_FDS in value/rvalue/io.rs).
    let autoclose = kw_opt(vm, globals, &kw, "autoclose")?
        .map(|v| v.as_bool())
        .unwrap_or(true);
    let (name, has_path) = match kw_opt(vm, globals, &kw, "path")? {
        Some(p) => (p.coerce_to_string(vm, globals)?, true),
        None => (format!("fd {}", fd), false),
    };
    let effective_autoclose = autoclose && !fd_is_owned(fd_i32);
    let io_inner = IoInner::from_raw_fd_autoclose(
        fd_i32,
        name,
        has_path,
        readable,
        writable,
        effective_autoclose,
    );
    *obj.as_io_inner_mut() = io_inner;

    store_io_encodings(globals, obj, slot, i);
    set_io_ecopts(globals, obj, ecopts)?;
    // Without a mode, `rb_io_initialize` takes the fmode from the
    // descriptor's own flags (`rb_io_oflags_fmode`), which carry neither
    // FMODE_BINMODE nor FMODE_TEXTMODE: `binmode: true` alone still picks
    // the encodings above, but `binmode?` stays false, and only
    // the write decorators that change bytes are still there.
    if binmode {
        if mode_str.is_some() {
            obj.as_io_inner_mut().set_binmode();
        }
    } else {
        if let Some(h) = kw
            && let Some(nl) = newline_decorator_of(vm, globals, h)?
            && (mode_str.is_some() || matches!(nl, NewlineMode::Crlf | NewlineMode::Cr))
        {
            obj.as_io_inner_mut().set_newline(nl);
        }
        if readable && mode_str.is_some() && reads_universal_newline(vm, globals, fmode_text, kw)? {
            obj.as_io_inner_mut().set_universal_newline(true);
        }
    }
    // FMODE_SETENC_BY_BOM is one more bit of the fmode a missing mode
    // replaces: `encoding: "BOM|UTF-8"` alone names the encoding and
    // leaves the mark in the stream.
    if bom && mode_str.is_some() {
        set_encoding_by_bom_at_open(vm, globals, obj, readable)?;
    }
    Ok(())
}

/// Query a raw fd's access mode via `fcntl(F_GETFL)` and map `O_ACCMODE`
/// to `(readable, writable)`. Falls back to `(true, true)` if the query
/// fails so we never spuriously reject I/O on a valid fd.
pub(super) fn fd_rw_mode(fd: i32) -> (bool, bool) {
    let flags = unsafe { libc::fcntl(fd, libc::F_GETFL) };
    if flags == -1 {
        return (true, true);
    }
    match flags & libc::O_ACCMODE {
        libc::O_RDONLY => (true, false),
        libc::O_WRONLY => (false, true),
        _ => (true, true),
    }
}

// ----------------------------------------------------------------------
// IO external/internal encoding (state + reporting; no content transcode)
//
// Mirrors CRuby's `rb_io_ext_int_to_encs`: an IO's encodings are resolved
// once at creation (and again on `#set_encoding`) from the explicit
// encodings (mode-string suffix / options / args) and the *current*
// `Encoding.default_{external,internal}`. The resolved values are stored
// as ivars so they survive `#close`. The only case that tracks the
// default live is "no explicit encodings, default_internal unset, read
// mode" (CRuby leaves `io->encs.enc` unset and reads default_external on
// demand).
// ----------------------------------------------------------------------

/// `IdentId`s the read paths would otherwise re-intern on every call.
/// Interning takes the global identifier table's lock and hashes the
/// name; `IO#gets` did it six or seven times per line.


#[derive(Clone, Copy)]
pub(super) enum ExtSlot {
    Fixed(Value),
    /// Track `Encoding.default_external` live.
    Dynamic,
    Nil,
}

/// Encoding *object* (preserving identity, unlike the `Encoding` enum
/// which folds e.g. IBM866 -> ASCII-8BIT) for a name.
fn enc_by_name(globals: &Globals, name: &str) -> Option<Value> {
    super::encoding::find_encoding_object(globals, name)
}

/// `Encoding.default_external` object (UTF-8 if unset).
///
/// The unset fallback resolves `Encoding::UTF_8` by constant id — NOT
/// through `find_encoding_object`, which scans every constant under
/// `Encoding` normalizing names and made each read on an
/// `ExtEnc::Dynamic` stream (any plain `File.open(name)`) ~40× slower.
pub(super) fn enc_default_external_obj(globals: &mut Globals) -> Value {
    if let Some(v) = globals.get_gvar(IdentId::GVAR_DEFAULT_EXTERNAL)
        && !v.is_nil()
    {
        return v;
    }
    let enc_class = super::encoding::encoding_class(globals);
    globals
        .store
        .get_constant_noautoload(enc_class, IdentId::UTF_8)
        .unwrap_or(Value::nil())
}

/// `Encoding.default_internal` object, or `None` if unset.
pub(super) fn enc_default_internal_obj(globals: &mut Globals) -> Option<Value> {
    let v = globals.get_gvar(IdentId::GVAR_DEFAULT_INTERNAL)?;
    if v.is_nil() {
        None
    } else {
        Some(v)
    }
}

fn enc_norm(s: &str) -> String {
    s.to_uppercase().replace(['-', '_'], "")
}

fn enc_is_binary(globals: &Globals, v: Value) -> bool {
    super::encoding::encoding_object_name(globals, v)
        .map(|n| {
            let u = n.to_uppercase();
            u == "ASCII-8BIT" || u == "BINARY"
        })
        .unwrap_or(false)
}

fn enc_same(globals: &Globals, a: Value, b: Value) -> bool {
    if a.id() == b.id() {
        return true;
    }
    match (
        super::encoding::encoding_object_name(globals, a),
        super::encoding::encoding_object_name(globals, b),
    ) {
        (Some(x), Some(y)) => enc_norm(&x) == enc_norm(&y),
        _ => false,
    }
}

/// Normalize a user-facing encoding argument: Encoding objects, nil and
/// Strings pass through; anything else is offered `#to_str` (the String
/// result feeds the by-name lookup downstream).
fn coerce_enc_arg(vm: &mut Executor, globals: &mut Globals, v: Value) -> Result<Value> {
    if v.is_nil()
        || v.is_str().is_some()
        || v.class() == super::encoding::encoding_class(globals)
    {
        return Ok(v);
    }
    Ok(v.check_string_type(vm, globals)?.unwrap_or(v))
}

/// CRuby's `rb_io_ext_int_to_encs` external/internal resolution,
/// operating on Encoding objects.
fn resolve_io_encodings(
    globals: &Globals,
    explicit_ext: Option<Value>,
    explicit_int: Option<Value>,
    binmode: bool,
    readable: bool,
    writable: bool,
    de: Value,
    di: Option<Value>,
) -> (ExtSlot, Option<Value>) {
    resolve_io_encodings_bom(
        globals,
        explicit_ext,
        explicit_int,
        binmode,
        readable,
        writable,
        de,
        di,
        false,
    )
}

/// [`resolve_io_encodings`], told whether the external encoding came
/// behind `BOM|` (`FMODE_SETENC_BY_BOM`): a conversion between an
/// encoding and itself then stays, because the mark may still change the
/// external one.
#[allow(clippy::too_many_arguments)]
fn resolve_io_encodings_bom(
    globals: &Globals,
    explicit_ext: Option<Value>,
    explicit_int: Option<Value>,
    binmode: bool,
    readable: bool,
    writable: bool,
    de: Value,
    di: Option<Value>,
    bom: bool,
) -> (ExtSlot, Option<Value>) {
    // `b`/binmode forces a BINARY external only when no encoding at all
    // was given (CRuby's `has_enc` check: an explicit *internal* encoding
    // also disables the binary default).
    let ext = if explicit_ext.is_none() && explicit_int.is_none() && binmode {
        enc_by_name(globals, "ASCII-8BIT")
    } else {
        explicit_ext
    };
    if let Some(e) = ext {
        // `rb_io_ext_int_to_encs` with no internal encoding given takes
        // `Encoding.default_internal`, so `set_encoding("UTF-8")` under a
        // default internal transcodes to it.
        let mut i = explicit_int.or(di);
        if enc_is_binary(globals, e) || (!bom && i.is_some_and(|x| enc_same(globals, x, e))) {
            i = None;
        }
        return (ExtSlot::Fixed(e), i);
    }
    if explicit_int.is_none() {
        match di {
            // A BINARY `Encoding.default_external` cannot be transcoded
            // from, so CRuby ignores the default internal and leaves the
            // stream tracking `default_external` rather than pinning it.
            Some(_) if enc_is_binary(globals, de) => {
                if readable && !writable {
                    (ExtSlot::Dynamic, None)
                } else {
                    (ExtSlot::Nil, None)
                }
            }
            Some(di) => {
                let i = if enc_same(globals, di, de) { None } else { Some(di) };
                (ExtSlot::Fixed(de), i)
            }
            None => {
                // Only a read-*only* stream inherits (and keeps
                // tracking) Encoding.default_external; read-write and
                // write-only streams report nil until an encoding is
                // set explicitly (CRuby).
                if readable && !writable {
                    (ExtSlot::Dynamic, None)
                } else {
                    (ExtSlot::Nil, None)
                }
            }
        }
    } else {
        let it = explicit_int.unwrap();
        let i = if enc_is_binary(globals, de) || (!bom && enc_same(globals, it, de)) {
            None
        } else {
            Some(it)
        };
        (ExtSlot::Fixed(de), i)
    }
}

/// Persist a resolved encoding pair on the IO object.
fn store_io_encodings(_globals: &mut Globals, mut io: Value, ext: ExtSlot, int: Option<Value>) {
    let (state, obj) = match ext {
        ExtSlot::Fixed(v) => (ExtEnc::Fixed, Some(v)),
        ExtSlot::Dynamic => (ExtEnc::Dynamic, None),
        ExtSlot::Nil => (ExtEnc::Nil, None),
    };
    let inner = io.as_io_inner_mut();
    inner.end_write_conversion();
    inner.set_ext_enc(state, obj);
    inner.set_int_enc(int.filter(|v| !v.is_nil()));
}

/// The stream's external encoding when it is a *concrete, non-binary*
/// one — i.e. neither unset, nor nil, nor "follow
/// `Encoding.default_external`", nor ASCII-8BIT. Both callers use it to
/// answer "has a real external encoding already been chosen?".
fn fixed_ext_encoding(globals: &mut Globals, io: Value) -> Option<Value> {
    let inner = io.as_io_inner();
    if inner.ext_state() != ExtEnc::Fixed {
        return None;
    }
    let e = inner.ext_enc()?;
    if e.is_nil() || enc_is_binary(globals, e) {
        None
    } else {
        Some(e)
    }
}

/// The encodings an open, `IO#set_encoding` or `IO.pipe` *names*, before
/// the defaults are applied (the arguments of CRuby's
/// `rb_io_ext_int_to_encs`).
#[derive(Clone, Copy, Default)]
pub(super) struct EncNames {
    pub(super) ext: Option<Value>,
    pub(super) int: Option<Value>,
    /// The internal encoding was given as "no conversion" (`"-"`,
    /// `internal_encoding: nil`, or the external encoding once more), so
    /// `Encoding.default_internal` does not stand in for it.
    pub(super) no_int: bool,
    /// The external name came behind `BOM|`.
    pub(super) bom: bool,
}

/// CRuby's `rb_warn`: `file:line: warning: msg` through `Kernel#warn`,
/// which `$VERBOSE = nil` silences. The location is the Ruby frame that
/// called into the builtin.
fn io_warn(vm: &mut Executor, globals: &mut Globals, msg: &str) -> Result<()> {
    if globals
        .get_gvar(IdentId::GVAR_VERBOSE)
        .is_some_and(|v| v.is_nil())
    {
        return Ok(());
    }
    let loc = vm
        .nearest_caller_location(&globals.store)
        .map(|l| format!("{l}: "))
        .unwrap_or_default();
    let msg = Value::string(format!("{loc}warning: {msg}"));
    let main = globals.main_object;
    vm.invoke_method_inner(globals, IdentId::get_id("warn"), main, &[msg], None, None)?;
    Ok(())
}

/// `unsupported_encoding` of io.c: an unknown name where a mode string's
/// suffix, `encoding:`, `IO#set_encoding` or `IO.pipe` wants one is
/// warned about and left to the default — never an error.
fn unsupported_encoding(vm: &mut Executor, globals: &mut Globals, name: &str) -> Result<()> {
    io_warn(vm, globals, &format!("Unsupported encoding {name} ignored"))
}

/// What a name is to the encoding table.
enum NamedEnc {
    Found(Value),
    /// `"internal"` while `Encoding.default_internal` is nil. CRuby keeps
    /// the name registered with an index that stands for no encoding
    /// (`UNSPECIFIED_ENCODING`), so it is neither an error nor worth a
    /// warning: the argument just counts as not given.
    Unspecified,
    Unknown,
}

fn named_enc(globals: &mut Globals, name: &str) -> NamedEnc {
    match enc_by_name(globals, name) {
        Some(v) => NamedEnc::Found(v),
        None if name.eq_ignore_ascii_case("internal") => NamedEnc::Unspecified,
        None => NamedEnc::Unknown,
    }
}

/// The encoding a String names, when the name is a known one: the usual
/// argument, answered without copying the name or asking what else the
/// value could be. Everything else (an Encoding, `"ext:int"`, `"-"`, an
/// unknown name, a `#to_str` object) is left to the caller.
fn known_enc(globals: &Globals, v: Value) -> Option<Value> {
    enc_by_name(globals, v.is_str()?)
}

/// CRuby's `rb_to_encoding`, answering the `Encoding` object: an
/// Encoding is itself, anything else is a name (`#to_str`), and an
/// unknown name is an `ArgumentError`. `external_encoding:`,
/// `internal_encoding:` and `Dir`'s `encoding:` are read this way.
/// `None` is the name that stands for no encoding ([`NamedEnc`]).
pub(super) fn to_encoding_obj(
    vm: &mut Executor,
    globals: &mut Globals,
    v: Value,
) -> Result<Option<Value>> {
    if let Some(e) = known_enc(globals, v) {
        return Ok(Some(e));
    }
    if super::encoding::is_encoding_object(globals, v) {
        return Ok(Some(v));
    }
    let name = super::encoding::encoding_name_arg(vm, globals, v)?;
    match named_enc(globals, &String::from_utf8_lossy(name.as_bytes())) {
        NamedEnc::Found(v) => Ok(Some(v)),
        NamedEnc::Unspecified => Ok(None),
        NamedEnc::Unknown => Err(super::encoding::unknown_encoding_name(vm, globals, v)?),
    }
}

/// A name where an unknown one is an `ArgumentError`.
fn enc_by_name_or_raise(globals: &mut Globals, name: &str) -> Result<Option<Value>> {
    match named_enc(globals, name) {
        NamedEnc::Found(v) => Ok(Some(v)),
        NamedEnc::Unspecified => Ok(None),
        NamedEnc::Unknown => Err(MonorubyErr::argumenterr(format!(
            "unknown encoding name - {name}"
        ))),
    }
}

/// A name where an unknown one is only warned about
/// ([`unsupported_encoding`]).
fn enc_by_name_or_warn(
    vm: &mut Executor,
    globals: &mut Globals,
    name: &str,
) -> Result<Option<Value>> {
    match named_enc(globals, name) {
        NamedEnc::Found(v) => Ok(Some(v)),
        NamedEnc::Unspecified => Ok(None),
        NamedEnc::Unknown => {
            unsupported_encoding(vm, globals, name)?;
            Ok(None)
        }
    }
}

/// `find_encoding` of io.c (`IO#set_encoding`'s and `IO.pipe`'s own
/// arguments): as [`to_encoding_obj`], but an unknown name is warned
/// about and answers `None`.
fn find_encoding_or_warn(
    vm: &mut Executor,
    globals: &mut Globals,
    v: Value,
) -> Result<Option<Value>> {
    if let Some(e) = known_enc(globals, v) {
        return Ok(Some(e));
    }
    if super::encoding::is_encoding_object(globals, v) {
        return Ok(Some(v));
    }
    let name = v.coerce_to_string(vm, globals)?;
    enc_by_name_or_warn(vm, globals, &name)
}

/// CRuby's `parse_mode_enc`: `"ext"`, `"ext:int"` or `"ext:-"`, the
/// external name optionally behind `BOM|`. The *last* colon separates
/// the two names. A name that is unknown, empty or longer than CRuby's
/// `ENCODING_MAXNAMELEN` is warned about and left unset.
fn parse_mode_enc(vm: &mut Executor, globals: &mut Globals, estr: &str) -> Result<EncNames> {
    check_mode_null_byte(estr)?;
    const MAX_NAME_LEN: usize = 63;
    let colon = estr.rfind(':');
    let int_name = colon.map(|p| &estr[p + 1..]);
    let mut estr = estr;
    let mut ext_len = colon.unwrap_or(estr.len());
    let mut bom = false;
    // `io_encname_bom_p`: the prefix counts only with a name after it.
    if ext_len > 4 && estr.as_bytes()[..4].eq_ignore_ascii_case(b"bom|") {
        estr = &estr[4..];
        ext_len -= 4;
        if estr.len() >= 4 && estr.as_bytes()[..4].eq_ignore_ascii_case(b"utf-") {
            bom = true;
        } else {
            io_warn(
                vm,
                globals,
                &format!("BOM with non-UTF encoding {estr} is nonsense"),
            )?;
        }
    }
    let ext = if ext_len == 0 || ext_len > MAX_NAME_LEN {
        // CRuby never cuts the name out in this case, so the warning
        // shows the internal name too.
        unsupported_encoding(vm, globals, estr)?;
        None
    } else {
        enc_by_name_or_warn(vm, globals, &estr[..ext_len])?
    };
    let mut int = None;
    let mut no_int = false;
    match int_name {
        None => {}
        Some("-") => no_int = true,
        Some(name) => match enc_by_name_or_warn(vm, globals, name)? {
            None => {}
            // The external encoding once more is no conversion (under a
            // BOM the external one may still change, so it stays).
            Some(i) if !bom && ext.is_some_and(|e| e.id() == i.id()) => no_int = true,
            Some(i) => int = Some(i),
        },
    }
    Ok(EncNames {
        ext,
        int,
        no_int,
        bom,
    })
}

/// CRuby's `rb_io_extract_encoding_option`: the encodings an options
/// Hash names, `None` when it names none.
///
/// - `external_encoding:` / `internal_encoding:` are `rb_to_encoding`:
///   an unknown name raises. `internal_encoding: nil` and `"-"` ask for
///   no conversion; `external_encoding: nil` is as if absent.
/// - `encoding:` is an Encoding, or a String read by
///   [`parse_mode_enc`]. It is dropped, with a warning, when either of
///   the other two is given.
fn extract_encoding_option(
    vm: &mut Executor,
    globals: &mut Globals,
    kw: Option<crate::value::Hashmap>,
) -> Result<Option<EncNames>> {
    let Some(h) = kw else { return Ok(None) };
    let encoding = h.get(Value::symbol(IdentId::get_id("encoding")), vm, globals)?;
    let extenc = h.get(
        Value::symbol(IdentId::get_id("external_encoding")),
        vm,
        globals,
    )?;
    let intenc = h.get(
        Value::symbol(IdentId::get_id("internal_encoding")),
        vm,
        globals,
    )?;
    encoding_option_names(vm, globals, encoding, extenc, intenc)
}

/// [`extract_encoding_option`] for the three option values already
/// taken out of the Hash (`None` for an absent key).
fn encoding_option_names(
    vm: &mut Executor,
    globals: &mut Globals,
    encoding: Option<Value>,
    extenc: Option<Value>,
    intenc: Option<Value>,
) -> Result<Option<EncNames>> {
    let encoding = encoding.filter(|v| !v.is_nil());
    let extenc = extenc.filter(|v| !v.is_nil());
    let encoding = match encoding {
        Some(e) if extenc.is_some() || intenc.is_some() => {
            // The name is shown as the encoding's own when it is one.
            let shown = match e.is_str() {
                Some(s) => enc_by_name(globals, s)
                    .and_then(|o| super::encoding::encoding_object_name(globals, o))
                    .unwrap_or_else(|| s.to_string()),
                None => super::encoding::encoding_object_name(globals, e)
                    .unwrap_or_else(|| e.to_s(globals)),
            };
            let used = if extenc.is_some() {
                "external"
            } else {
                "internal"
            };
            io_warn(
                vm,
                globals,
                &format!("Ignoring encoding parameter '{shown}': {used}_encoding is used"),
            )?;
            None
        }
        other => other,
    };
    let ext = match extenc {
        Some(v) => to_encoding_obj(vm, globals, v)?,
        None => None,
    };
    let mut int = None;
    let mut no_int = false;
    if let Some(v) = intenc {
        if v.is_nil() {
            no_int = true;
        } else if let Some(i) = known_enc(globals, v) {
            int = Some(i);
        } else if super::encoding::is_encoding_object(globals, v) {
            int = Some(v);
        } else {
            let name = v.coerce_to_string(vm, globals)?;
            if name == "-" {
                no_int = true;
            } else {
                int = enc_by_name_or_raise(globals, &name)?;
            }
        }
        if let (Some(e), Some(i)) = (ext, int)
            && e.id() == i.id()
        {
            int = None;
            no_int = true;
        }
    }
    if let Some(e) = encoding {
        // A lone known name is what [`parse_mode_enc`] would answer too.
        let ext = match known_enc(globals, e) {
            Some(found) => Some(found),
            None if super::encoding::is_encoding_object(globals, e) => Some(e),
            None => None,
        };
        if ext.is_some() {
            return Ok(Some(EncNames {
                ext,
                ..Default::default()
            }));
        }
        let s = e.coerce_to_string(vm, globals)?;
        return parse_mode_enc(vm, globals, &s).map(Some);
    }
    if ext.is_some() || int.is_some() || no_int {
        return Ok(Some(EncNames {
            ext,
            int,
            no_int,
            bom: false,
        }));
    }
    Ok(None)
}

/// The encoding half of CRuby's `rb_io_extract_modeenc`: what a mode
/// string's `:ext[:int]` suffix (`mode_enc`, the text after the first
/// colon) and the options name between them. Naming encodings both ways
/// is an error — raised after both were read, so an unknown name in
/// either is still reported first. `None` is "no encoding given", which
/// is what lets binary mode choose ASCII-8BIT.
fn open_enc_names(
    vm: &mut Executor,
    globals: &mut Globals,
    mode_enc: Option<&str>,
    kw: Option<crate::value::Hashmap>,
) -> Result<Option<EncNames>> {
    let from_mode = match mode_enc {
        Some(e) => Some(parse_mode_enc(vm, globals, e)?),
        None => None,
    };
    let from_opts = extract_encoding_option(vm, globals, kw)?;
    one_enc_spec(from_mode, from_opts)
}

/// The mode string's encodings or the options', never both.
fn one_enc_spec(
    from_mode: Option<EncNames>,
    from_opts: Option<EncNames>,
) -> Result<Option<EncNames>> {
    if from_mode.is_some() && from_opts.is_some() {
        return Err(MonorubyErr::argumenterr("encoding specified twice"));
    }
    Ok(from_mode.or(from_opts))
}

/// CRuby's `rb_io_ext_int_to_encs` for what [`open_enc_names`] answered,
/// under the given default external / internal encodings. Binary mode
/// reads ASCII-8BIT only when no encoding was named at all: a named one
/// that turned out unknown still leaves the default.
fn resolve_names_with(
    globals: &Globals,
    names: Option<EncNames>,
    binmode: bool,
    readable: bool,
    writable: bool,
    de: Value,
    di: Option<Value>,
) -> (ExtSlot, Option<Value>) {
    match names {
        None => resolve_io_encodings(globals, None, None, binmode, readable, writable, de, di),
        Some(n) => {
            let di = if n.no_int { None } else { di };
            resolve_io_encodings_bom(
                globals, n.ext, n.int, false, readable, writable, de, di, n.bom,
            )
        }
    }
}

/// The encoding half of CRuby's `validate_enc_binmode`, for a resolved
/// pair ([`resolve_io_encodings`]; `de` is `Encoding.default_external`):
/// a readable stream in text mode cannot split characters of an external
/// encoding that is not ASCII-compatible, unless what it reads is
/// converted to an internal one.
fn check_enc_binmode(
    globals: &Globals,
    slot: ExtSlot,
    int: Option<Value>,
    de: Value,
    readable: bool,
    binmode: bool,
) -> Result<()> {
    if !readable || binmode || int.is_some() {
        return Ok(());
    }
    let ext = match slot {
        ExtSlot::Fixed(e) => e,
        ExtSlot::Dynamic | ExtSlot::Nil => de,
    };
    if super::encoding::encoding_object_ascii_compatible(globals, ext) {
        return Ok(());
    }
    Err(MonorubyErr::argumenterr(
        "ASCII incompatible encoding needs binmode",
    ))
}

/// [`resolve_named_encodings`] for an open, ending as
/// `rb_io_extract_modeenc` ends: in `validate_enc_binmode`
/// ([`check_enc_binmode`]). This runs before the file, the descriptor or
/// the command is touched, so a refused open creates, truncates and runs
/// nothing.
///
/// `mode_readable` is what the *mode* says: an open that names none
/// counts as `"r"` here, whatever the descriptor it wraps allows.
pub(super) fn resolve_open_encodings(
    globals: &mut Globals,
    names: Option<EncNames>,
    binmode: bool,
    mode_readable: bool,
    readable: bool,
    writable: bool,
) -> Result<(ExtSlot, Option<Value>)> {
    let de = enc_default_external_obj(globals);
    let di = enc_default_internal_obj(globals);
    let (slot, int) = resolve_names_with(globals, names, binmode, readable, writable, de, di);
    // Behind `BOM|` CRuby keeps a conversion between an encoding and
    // itself (the mark may still change the external one), and that pair
    // passes the check as any conversion does.
    let pair_kept =
        names.is_some_and(|n| n.bom && (n.int.is_some() || (!n.no_int && di.is_some())));
    if !pair_kept {
        check_enc_binmode(globals, slot, int, de, mode_readable, binmode)?;
    }
    Ok((slot, int))
}

/// CRuby's `io_encoding_set`: the encodings `IO#set_encoding(v1, v2)` and
/// `IO.pipe(v1, v2)` name (`None` for nil or an absent argument).
///
/// One argument is an Encoding or a `"ext[:int]"` String
/// ([`parse_mode_enc`]; a `BOM|` prefix is dropped). Two arguments are
/// stored as the pair they are, with no default standing in for either,
/// and an unknown name among them is warned about rather than raised:
/// an unknown external leaves the internal one as the external
/// encoding, and an unknown internal one leaves a conversion to
/// `default_external` (`de`), which is what CRuby's `io_read_encoding`
/// answers for the slot left empty.
fn encoding_set_names(
    vm: &mut Executor,
    globals: &mut Globals,
    v1: Option<Value>,
    v2: Option<Value>,
    de: Value,
) -> Result<EncNames> {
    let Some(v2) = v2 else {
        return match v1 {
            None => Ok(EncNames::default()),
            Some(v) => {
                // A lone known name is what [`parse_mode_enc`] answers too.
                let ext = match known_enc(globals, v) {
                    Some(found) => Some(found),
                    None if super::encoding::is_encoding_object(globals, v) => Some(v),
                    None => None,
                };
                if ext.is_some() {
                    return Ok(EncNames {
                        ext,
                        ..Default::default()
                    });
                }
                let s = v.coerce_to_string(vm, globals)?;
                let mut names = parse_mode_enc(vm, globals, &s)?;
                names.bom = false;
                Ok(names)
            }
        };
    };
    // The external encoding has to be given before the internal one.
    let Some(v1) = v1 else {
        return Err(MonorubyErr::typeerr(
            "no implicit conversion of nil into String",
        ));
    };
    let ext = find_encoding_or_warn(vm, globals, v1)?;
    let (int, dash) = if let Some(i) = known_enc(globals, v2) {
        (Some(i), false)
    } else if super::encoding::is_encoding_object(globals, v2) {
        (Some(v2), false)
    } else {
        let name = v2.coerce_to_string(vm, globals)?;
        if name == "-" {
            (None, true)
        } else {
            (enc_by_name_or_warn(vm, globals, &name)?, false)
        }
    };
    let (ext, int) = match (ext, int) {
        (Some(e), Some(i)) if e.id() == i.id() => (Some(e), None),
        (Some(e), None) if !dash && !enc_same(globals, e, de) => (Some(e), Some(de)),
        (None, Some(i)) => (Some(i), None),
        pair => pair,
    };
    Ok(EncNames {
        ext,
        int,
        no_int: true,
        bom: false,
    })
}

/// The mode string's base and its `:ext[:int]` suffix.
fn split_mode_enc(mode: &str) -> (&str, Option<&str>) {
    match mode.split_once(':') {
        Some((base, enc)) => (base, Some(enc)),
        None => (mode, None),
    }
}

/// The encodings and the binary flag an open with a mode string and an
/// options Hash asks for (`File#initialize`). This runs *before* the
/// file is opened, as `rb_io_extract_modeenc` does: an unknown
/// `external_encoding:` must not leave a created or truncated file
/// behind.
pub(super) fn parse_open_encodings(
    vm: &mut Executor,
    globals: &mut Globals,
    mode: &str,
    kw: Option<crate::value::Hashmap>,
) -> Result<(Option<EncNames>, bool)> {
    check_mode_null_byte(mode)?;
    let (base, mode_enc) = split_mode_enc(mode);
    let mut binmode = base.contains('b');
    // `binmode: true` is the option spelling of the mode string's `b`,
    // and it has to reach `set_binmode` the same way.
    if kw_opt(vm, globals, &kw, "binmode")?.is_some_and(|v| v.as_bool()) {
        binmode = true;
    }
    let names = open_enc_names(vm, globals, mode_enc, kw)?;
    Ok((names, binmode))
}

/// Resolve `(mode, ext, int)` for `IO.read`. When `:open_args` is given
/// it fully determines mode/encoding and the other options are ignored
/// (CRuby semantics).
fn class_read_opts(
    vm: &mut Executor,
    globals: &mut Globals,
    opts: Option<crate::value::Hashmap>,
) -> Result<(String, Option<Value>, Option<Value>, Option<EncNames>)> {
    let mut mode = "r".to_string();
    // No options at all still goes through the encoding resolution below:
    // `Encoding.default_external` alone can be one a text-mode read
    // cannot take.
    let mut hash = opts;
    if let Some(h) = opts {
        // `open_args: [mode, opts]` stands for the mode and the options
        // alike.
        if let Some(oa) = h.get(Value::symbol(IdentId::get_id("open_args")), vm, globals)?
            && let Some(ary) = oa.try_array_ty()
        {
            hash = None;
            for v in ary.iter() {
                if let Some(s) = v.is_str() {
                    mode = s.to_string();
                } else if let Some(hh) = v.try_hash_ty() {
                    hash = Some(hh);
                }
            }
        }
        if let Some(m) = kw_opt(vm, globals, &hash, "mode")?
            && let Some(s) = m.is_str()
        {
            mode = s.to_string();
        }
    }
    // `b` (or `binmode: true`) with no encoding given reads BINARY, as
    // `File.open(path, "rb")` does (`rb_io_extract_modeenc`).
    let (names, binmode) = parse_open_encodings(vm, globals, &mode, hash)?;
    // `validate_enc_binmode` too, before the file is opened: a read in
    // text mode with an external encoding that is not ASCII-compatible is
    // refused without creating or truncating anything.
    let base = mode.split(':').next().unwrap_or("");
    let readable = base.contains('r') || base.contains('+');
    class_read_validate_encs(globals, names, binmode, readable)?;
    let (ext, int) = match names {
        // The callers take `Encoding.default_internal` for an internal
        // encoding left out, and convert nothing between an encoding and
        // itself — which is how "no conversion" is said to them.
        Some(n) if n.no_int && n.int.is_none() => {
            let ext = n.ext.unwrap_or_else(|| enc_default_external_obj(globals));
            (Some(ext), Some(ext))
        }
        Some(n) => (n.ext, n.int),
        None if binmode => (enc_by_name(globals, "ASCII-8BIT"), None),
        None => (None, None),
    };
    Ok((mode, ext, int, names.filter(|n| n.bom)))
}

/// `validate_enc_binmode` for a class-level reader, from the names alone.
/// The full resolution ([`resolve_open_encodings`]) would answer a pair
/// these readers do not use — they keep encoding *objects* and resolve
/// them per read — and asking it for one cost `File.read` some 1,600
/// instructions in name normalization. What the check needs is only
/// whether a conversion survives `rb_io_ext_int_to_encs`, which is
/// whether the internal encoding differs from the external one.
fn class_read_validate_encs(
    globals: &mut Globals,
    names: Option<EncNames>,
    binmode: bool,
    readable: bool,
) -> Result<()> {
    if !readable || binmode {
        return Ok(());
    }
    // Each default is asked for only when it is the answer: reading
    // its entry of the global variable table means interning the name
    // first, which is most of what a reader that names its encodings
    // would pay here.
    let int = match names {
        // An internal encoding left out is `Encoding.default_internal`,
        // unless the names said there is none (`"-"`, or two given).
        Some(n) if n.no_int => n.int,
        Some(n) => n.int.or_else(|| enc_default_internal_obj(globals)),
        None => enc_default_internal_obj(globals),
    };
    let ext = match names.and_then(|n| n.ext) {
        Some(e) => e,
        None => enc_default_external_obj(globals),
    };
    if int.is_some_and(|i| i.id() != ext.id() && !enc_same(globals, i, ext)) {
        // A conversion survives `rb_io_ext_int_to_encs`: characters of
        // the external encoding are never handed out whole.
        return Ok(());
    }
    if super::encoding::encoding_object_ascii_compatible(globals, ext) {
        return Ok(());
    }
    Err(MonorubyErr::argumenterr(
        "ASCII incompatible encoding needs binmode",
    ))
}

/// What a class-level reader's `BOM|` request settles on once the head of
/// the stream is known: the mark's encoding, or — with no mark — the
/// internal encoding alone, as `io_set_encoding_by_bom` leaves the stream
/// (see [`set_encoding_by_bom_at_open`]). The answer is in the readers'
/// own convention, where an internal encoding equal to the external one
/// says "convert nothing" (and keeps `Encoding.default_internal` out).
fn class_read_bom_encs(
    globals: &mut Globals,
    names: EncNames,
    detected: Option<Value>,
) -> (Option<Value>, Option<Value>) {
    let de = enc_default_external_obj(globals);
    let declared = names.ext.unwrap_or(de);
    let converted = if names.no_int {
        None
    } else {
        names.int.or_else(|| enc_default_internal_obj(globals))
    };
    match (detected, converted) {
        (Some(e), Some(i)) if !enc_same(globals, i, e) => (Some(e), Some(i)),
        (Some(e), _) => (Some(e), Some(e)),
        (None, Some(i)) => (Some(i), Some(i)),
        (None, None) => (Some(declared), Some(declared)),
    }
}

/// [`check_enc_binmode`] for a class-level reader's pair, after a `BOM|`
/// request settled it ([`class_read_bom_encs`]).
fn class_read_check_binmode(
    globals: &mut Globals,
    ext: Option<Value>,
    int: Option<Value>,
    binmode: bool,
) -> Result<()> {
    let de = enc_default_external_obj(globals);
    let e = ext.unwrap_or(de);
    let i = int.filter(|i| !enc_same(globals, *i, e));
    check_enc_binmode(globals, ExtSlot::Fixed(e), i, de, true, binmode)
}

/// An IO keeps its conversion options ([`IoEcopts`], CRuby's
/// `encs.ecflags` and `encs.ecopts`) in the hidden instance variable
/// `/ecopts` ([`IdentId::_IO_ECOPTS`]) as `[flags, replace, fallback]`,
/// rather than in `IoInner`, whose RValue cell has no byte to spare. It
/// is absent (or nil) for the default, and read only when a read or a
/// write actually converts.
fn io_ecopts(globals: &Globals, io: Value) -> IoEcopts {
    let Some(ary) = globals
        .store
        .get_ivar(io, IdentId::_IO_ECOPTS)
        .and_then(|v| v.try_array_ty())
    else {
        return IoEcopts::default();
    };
    let object = |i: usize| ary.get(i).copied().filter(|v| !v.is_nil());
    IoEcopts {
        flags: ary.first().and_then(|v| v.try_fixnum()).unwrap_or(0),
        replace: object(1),
        fallback: object(2),
    }
}

/// Store what [`super::encoding::io_read_ecopts`] settled on `io`, the
/// `replace:` String as a frozen copy (`rb_str_new_frozen`). The default
/// (no flags, no objects) adds nothing to a stream that never had
/// options.
fn set_io_ecopts(globals: &mut Globals, io: Value, ecopts: IoEcopts) -> Result<()> {
    let val = if ecopts.is_default() {
        if globals.store.get_ivar(io, IdentId::_IO_ECOPTS).is_none() {
            return Ok(());
        }
        Value::nil()
    } else {
        let replace = match ecopts.replace {
            Some(r) if r.is_frozen() => r,
            Some(r) => {
                let mut copy = Value::string_from_inner(r.as_rstring_inner().clone());
                copy.set_frozen();
                copy
            }
            None => Value::nil(),
        };
        Value::array_from_vec(vec![
            Value::integer(ecopts.flags),
            replace,
            ecopts.fallback.unwrap_or_default(),
        ])
    };
    globals.store.set_ivar(io, IdentId::_IO_ECOPTS, val)
}

/// Whether an options Hash asks for a newline decorator: `newline:`, or
/// one of the booleans `universal_newline:` / `crlf_newline:` /
/// `cr_newline:` / `lf_newline:` set true (`rb_econv_prepare_options`).
/// A binary-mode stream refuses one (`rb_io_extract_modeenc`).
pub(super) fn newline_decorator_given(
    vm: &mut Executor,
    globals: &mut Globals,
    hash: Option<crate::value::Hashmap>,
) -> Result<bool> {
    let Some(h) = hash else { return Ok(false) };
    if h.get(Value::symbol(IdentId::get_id("newline")), vm, globals)?
        .is_some_and(|v| !v.is_nil())
    {
        return Ok(true);
    }
    for key in ["universal_newline", "crlf_newline", "cr_newline", "lf_newline"] {
        if h.get(Value::symbol(IdentId::get_id(key)), vm, globals)?
            .is_some_and(|v| v.as_bool())
        {
            return Ok(true);
        }
    }
    Ok(false)
}

/// Whether a class-level reader (`IO.read`, `IO.readlines`,
/// `IO.foreach`) converts newlines (#1875): the same rule as an opened
/// stream ([`reads_universal_newline`]), read off the `mode:` it settled
/// on and its options Hash — the one inside `:open_args` when given.
fn class_reads_universal_newline(
    vm: &mut Executor,
    globals: &mut Globals,
    mode: &str,
    opts: Option<crate::value::Hashmap>,
) -> Result<bool> {
    let mut hash = opts;
    if let Some(h) = opts
        && let Some(oa) = h.get(Value::symbol(IdentId::get_id("open_args")), vm, globals)?
        && let Some(ary) = oa.try_array_ty()
    {
        hash = ary.iter().find_map(|v| v.try_hash_ty());
    }
    let base = mode.split(':').next().unwrap_or("");
    let binmode = base.contains('b')
        || match hash {
            Some(h) => h
                .get(Value::symbol(IdentId::get_id("binmode")), vm, globals)?
                .is_some_and(|v| v.as_bool()),
            None => false,
        };
    if binmode {
        if newline_decorator_given(vm, globals, hash)? {
            return Err(MonorubyErr::argumenterr("newline decorator with binary mode"));
        }
        return Ok(false);
    }
    reads_universal_newline(vm, globals, base.contains('t'), hash)
}

/// The read-conversion options (`invalid:` / `undef:` / `replace:`) of a
/// class-level reader's options Hash; with `:open_args`, those of the
/// Hash inside it.
fn class_read_ecopts(
    vm: &mut Executor,
    globals: &mut Globals,
    opts: Option<crate::value::Hashmap>,
) -> Result<IoEcopts> {
    let Some(h) = opts else {
        return Ok(IoEcopts::default());
    };
    if let Some(oa) = h.get(Value::symbol(IdentId::get_id("open_args")), vm, globals)?
        && let Some(ary) = oa.try_array_ty()
    {
        let inner = ary.iter().find_map(|v| v.try_hash_ty());
        return super::encoding::io_read_ecopts(vm, globals, 0, inner);
    }
    super::encoding::io_read_ecopts(vm, globals, 0, Some(h))
}

/// Store the encodings an open settled on before it touched the file
/// (`encs`, from [`resolve_open_encodings`]; `bom` and `binmode` as
/// [`parse_open_encodings`] read them) on the freshly opened stream, with
/// the rest of what the mode and the options ask of it, with the options
/// Hash `opts` and the `ecopts` read from it already.
pub(super) fn init_io_encodings(
    vm: &mut Executor,
    globals: &mut Globals,
    mut io: Value,
    mode: &str,
    readable: bool,
    (slot, i): (ExtSlot, Option<Value>),
    bom: bool,
    binmode: bool,
    opts: Option<Value>,
    ecopts: IoEcopts,
) -> Result<()> {
    let base = mode.split(':').next().unwrap_or("");
    store_io_encodings(globals, io, slot, i);
    if binmode {
        io.as_io_inner_mut().set_binmode();
    }
    // `invalid:` / `undef:` / `replace:` for what the stream reads
    // (`rb_io_extract_modeenc` keeps them in `encs.ecflags` / `ecopts`).
    let hash = opts.and_then(|v| v.try_hash_ty());
    set_io_ecopts(globals, io, ecopts)?;
    if let Some(h) = hash
        && let Some(nl) = newline_decorator_of(vm, globals, h)?
    {
        io.as_io_inner_mut().set_newline(nl);
    }
    let textmode = base.contains('t');
    if readable && !binmode && reads_universal_newline(vm, globals, textmode, hash)? {
        io.as_io_inner_mut().set_universal_newline(true);
    }
    // A "BOM|utf-..." encoding: peek the stream for a byte-order mark;
    // a detected BOM is consumed and *overrides* the external encoding.
    if bom {
        set_encoding_by_bom_at_open(vm, globals, io, readable)?;
    }
    Ok(())
}

/// Whether a stream opened in this mode with these options converts
/// newlines on read (#1875): CRuby's `rb_io_extract_modeenc` starts a
/// readable text-mode stream (`"t"`, `textmode: true`) with the universal
/// newline decorator, and `rb_econv_prepare_options` replaces the
/// decorator by `newline:` when given, otherwise by the boolean
/// `universal_newline:` / `crlf_newline:` / `cr_newline:` / `lf_newline:`
/// when any of them is given. Only the universal one acts on reads (the
/// others are write decorators, masked off for the read converter).
pub(super) fn reads_universal_newline(
    vm: &mut Executor,
    globals: &mut Globals,
    textmode: bool,
    hash: Option<crate::value::Hashmap>,
) -> Result<bool> {
    let Some(h) = hash else {
        return Ok(textmode);
    };
    let get = |vm: &mut Executor, globals: &mut Globals, key: &str| {
        h.get(Value::symbol(IdentId::get_id(key)), vm, globals)
            .map(|v| v.filter(|v| !v.is_nil()))
    };
    let textmode = textmode || get(vm, globals, "textmode")?.is_some_and(|v| v.as_bool());
    if let Some(v) = get(vm, globals, "newline")? {
        return Ok(v.try_symbol().is_some_and(|s| s.get_name() == "universal"));
    }
    let mut given = false;
    let mut universal = false;
    for key in ["universal_newline", "crlf_newline", "cr_newline", "lf_newline"] {
        if let Some(v) = get(vm, globals, key)? {
            given = true;
            if key == "universal_newline" && v.as_bool() {
                universal = true;
            }
        }
    }
    Ok(if given { universal } else { textmode })
}

/// The newline decorator an options Hash replaces the stream's with, if
/// it names one (`rb_econv_prepare_options`): `newline:` when given,
/// otherwise the booleans `universal_newline:` / `crlf_newline:` /
/// `cr_newline:` / `lf_newline:` when any of them is non-nil. `None`
/// leaves the stream's decorator as it is.
fn newline_decorator_of(
    vm: &mut Executor,
    globals: &mut Globals,
    h: crate::value::Hashmap,
) -> Result<Option<crate::value::rvalue::io::NewlineMode>> {
    let get = |vm: &mut Executor, globals: &mut Globals, key: &str| {
        h.get(Value::symbol(IdentId::get_id(key)), vm, globals)
            .map(|v| v.filter(|v| !v.is_nil()))
    };
    if let Some(v) = get(vm, globals, "newline")? {
        let name = v.try_symbol().map(|s| s.get_name());
        return Ok(Some(match name.as_deref() {
            Some("universal") => NewlineMode::Universal,
            Some("crlf") => NewlineMode::Crlf,
            Some("cr") => NewlineMode::Cr,
            Some("lf") => NewlineMode::Lf,
            Some(other) => {
                return Err(MonorubyErr::argumenterr(format!(
                    "unexpected value for newline option: {other}"
                )));
            }
            None => {
                return Err(MonorubyErr::argumenterr(
                    "unexpected value for newline option",
                ));
            }
        }));
    }
    let mut given = None;
    for (key, mode) in [
        ("universal_newline", NewlineMode::Universal),
        ("crlf_newline", NewlineMode::Crlf),
        ("cr_newline", NewlineMode::Cr),
        ("lf_newline", NewlineMode::Lf),
    ] {
        if let Some(v) = get(vm, globals, key)? {
            if v.as_bool() && given.is_none_or(|g| g == NewlineMode::None) {
                given = Some(mode);
            } else {
                given.get_or_insert(NewlineMode::None);
            }
        }
    }
    Ok(given)
}

/// Allocator for `IO` and its subclasses.
pub(crate) extern "C" fn io_alloc_func(class_id: ClassId, _: &mut Globals) -> Value {
    Value::new_io_with_class(IoInner::uninit(), class_id)
}

/// Apply the IO's external-encoding conversion to a to-be-written value
/// (CRuby's `do_writeconv`): with a fixed, non-BINARY external encoding
/// that differs from the string's own, the string is transcoded through
/// `String#encode` dispatch — so the conversion rules and error classes
/// (Encoding::UndefinedConversionError for an unconvertible BINARY
/// source, invalid-byte errors, ...) match String#encode exactly.
/// Returns the bytes to write. `syswrite`/`write_nonblock` deliberately
/// bypass this (they are raw fd writes).
pub(super) fn bytes_for_write(
    vm: &mut Executor,
    globals: &mut Globals,
    io: Value,
    v: Value,
) -> Result<Vec<u8>> {
    let sval = if v.is_rstring().is_some() {
        v
    } else {
        Value::string(vm.to_s(globals, v)?)
    };
    // The write half of a `popen("r+")` is a stream of its own in CRuby
    // (`tied_io_for_writing`), one that is never given the encodings,
    // the options or the newline decorator of the IO it belongs to.
    if io.as_io_inner().is_duplex_pipe() {
        return Ok(sval.is_rstring().unwrap().to_vec());
    }
    let ecopts = io_ecopts(globals, io);
    // The `newline:` write decorator applies whatever the encodings do
    // (CRuby converts on output even in binary / ASCII-8BIT mode).
    let newline = io.as_io_inner().newline();
    let ext = fixed_ext_encoding(globals, io);
    let ext_enc = ext.and_then(|ext| enc_obj_to_enum(globals, ext));
    let partner = ext_enc.and_then(super::encoding::asciicompat_encoding_of);
    // Nothing to convert, unless an option asks for the text to be
    // looked at all the same (`invalid: :replace` scrubs), or the text
    // continues one that is in the middle of an escape sequence.
    if ecopts.xml().is_none()
        && (ext.is_none()
            || ecopts.is_default()
                && partner.is_none()
                && Some(sval.as_rstring_inner().encoding()) == ext_enc)
    {
        let inner = sval.as_rstring_inner();
        if ext.is_none() && newline != NewlineMode::None && !inner.encoding().is_ascii_compatible()
        {
            return Err(MonorubyErr::argumenterr(format!(
                "ASCII incompatible string written for text mode IO without encoding conversion: {}",
                inner.encoding().name()
            )));
        }
        return Ok(newline.apply(inner.as_bytes()).into_owned());
    }
    write_conversion(vm, globals, io, sval, ext, partner, ecopts)
}

/// [`bytes_for_write`] for a write that goes through a converter.
///
/// An encoding with an ASCII-compatible partner (UTF-16, ISO-2022-JP,
/// ...) is written in two steps: `rb_str_encode` to the partner, with
/// all of the stream's options, and then the stream's converter, so an
/// error of the first step names that conversion alone. That converter
/// lives as long as the stream; each write is a one-shot conversion
/// here, and [`WriteConv`] is what one leaves to the next. A write that
/// raises leaves it as it was.
#[inline(never)]
fn write_conversion(
    vm: &mut Executor,
    globals: &mut Globals,
    mut io: Value,
    sval: Value,
    ext: Option<Value>,
    partner: Option<&'static str>,
    ecopts: IoEcopts,
) -> Result<Vec<u8>> {
    let newline = io.as_io_inner().newline();
    let xml = ecopts.xml();
    if sval.as_rstring_inner().is_empty() {
        return Ok(vec![]);
    }
    let mut text = match (ext, partner) {
        (None, _) => {
            // Only the decorators, over the bytes as they are.
            let bytes = sval.as_rstring_inner().as_bytes();
            newline
                .apply(&match xml {
                    Some(mode) => super::encoding::xml_escape_bytes(bytes, mode),
                    None => bytes.to_vec(),
                })
                .into_owned()
        }
        (Some(ext), _) => {
            let to = match partner {
                Some(partner) => Value::string_from_str(partner),
                None => ext,
            };
            let kw = writeconv_keywords(vm, globals, ecopts, newline)?;
            let encoded =
                vm.invoke_method_inner(globals, IdentId::get_id("encode"), sval, &[to], None, kw)?;
            let mut text = match encoded.is_rstring() {
                Some(r) => r.to_vec(),
                None => encoded.to_s(&globals.store).into_bytes(),
            };
            // The quotes `String#encode` put around this piece belong
            // around the whole of what the stream writes.
            if matches!(xml, Some(XmlMode::Attr)) && text.len() >= 2 {
                text.pop();
                text.remove(0);
            }
            text
        }
    };
    if xml.is_none() && partner.is_none() {
        return Ok(text);
    }
    let mut conv = io.as_io_inner_mut().write_conversion();
    if matches!(xml, Some(XmlMode::Attr)) && !conv.quoted && !text.is_empty() {
        text.insert(0, b'"');
        conv.quoted = true;
    }
    let quote: &[u8] = if conv.quoted { b"\"" } else { b"" };
    let (Some(partner), Some(dst)) = (partner, ext.and_then(|e| enc_obj_to_enum(globals, e)))
    else {
        conv.end = quote.to_vec();
        io.as_io_inner_mut().set_write_conversion(conv);
        return Ok(text);
    };
    let partner = crate::value::Encoding::try_from_str(partner)?;
    let last_step = |vm: &mut Executor, globals: &mut Globals, text: Vec<u8>| {
        let text = Value::string_from_inner(crate::value::RStringInner::from_encoding_scanned(
            &text, partner,
        ));
        super::encoding::encode_from_partner(vm, globals, text, dst, &ecopts)
    };
    let mut bytes = std::mem::take(&mut conv.held);
    bytes.append(&mut text);
    if dst.name() == "CP50220"
        && let [.., 0x8e, 0xb6..=0xc4 | 0xca..=0xce] = bytes[..]
    {
        conv.held = bytes.split_off(bytes.len() - 2);
    }
    let bytes = last_step(vm, globals, bytes)?;
    let mut end = conv.held.clone();
    end.extend_from_slice(quote);
    let end = if end.is_empty() {
        end
    } else {
        last_step(vm, globals, end)?
    };
    let bytes = match dst.name() {
        "ISO-2022-JP" | "ISO-2022-JP-KDDI" | "CP50220" | "CP50221" => {
            let bytes = conv.continue_escapes(bytes);
            conv.end = conv.finish_escapes(end);
            bytes
        }
        name => {
            let bom: &[u8] = match name {
                "UTF-16" => b"\xfe\xff",
                "UTF-32" => b"\0\0\xfe\xff",
                _ => b"",
            };
            let bytes = conv.continue_bom(bytes, bom);
            conv.end = conv.clone().continue_bom(end, bom);
            bytes
        }
    };
    io.as_io_inner_mut().set_write_conversion(conv);
    Ok(bytes)
}

/// A stream's conversion options and its newline decorator as the
/// keywords of the `String#encode` call [`write_conversion`] converts
/// with; `None` when it has none.
fn writeconv_keywords(
    vm: &mut Executor,
    globals: &mut Globals,
    ecopts: IoEcopts,
    newline: NewlineMode,
) -> Result<Option<Hashmap>> {
    use super::encoding::{IO_INVALID_REPLACE, IO_UNDEF_REPLACE};
    let newline = match newline {
        NewlineMode::Crlf => Some("crlf"),
        NewlineMode::Cr => Some("cr"),
        NewlineMode::None | NewlineMode::Lf | NewlineMode::Universal => None,
    };
    if ecopts.is_default() && newline.is_none() {
        return Ok(None);
    }
    let sym = |s: &str| Value::symbol_from_str(s);
    let xml = ecopts.xml().map(|mode| match mode {
        XmlMode::Attr => "attr",
        _ => "text",
    });
    let mut map = RubyMap::default();
    for (key, value) in [
        (
            "invalid",
            (ecopts.flags & IO_INVALID_REPLACE != 0).then(|| sym("replace")),
        ),
        (
            "undef",
            (ecopts.flags & IO_UNDEF_REPLACE != 0).then(|| sym("replace")),
        ),
        ("replace", ecopts.replace),
        ("fallback", ecopts.fallback),
        ("xml", xml.map(sym)),
        ("newline", newline.map(sym)),
    ] {
        if let Some(value) = value {
            map.insert(sym(key), value, vm, globals)?;
        }
    }
    Ok(Some(Hashmap::new(Value::hash(map))))
}

/// CRuby's `rb_write_error_str`: what the default `Warning.warn` (and a
/// thread's `report_on_exception` text) is written with. While `$stderr`
/// is still the process's own standard error the bytes go out as they
/// are, past the stream's encoding conversion — under `-E EXT:INT` a
/// warning is not transcoded even though `$stderr.write` would be
/// (#1848). A replaced `$stderr` gets an ordinary `#write`.
pub(crate) fn write_error_str(vm: &mut Executor, globals: &mut Globals, msg: Value) -> Result<()> {
    let stderr = globals
        .get_gvar(IdentId::get_id("$stderr"))
        .unwrap_or_default();
    if stderr.ty() == Some(ObjTy::IO)
        && matches!(stderr.as_io_inner().kind(), IoKind::Stderr)
        && let Some(bytes) = msg.is_rstring().map(|r| r.to_vec())
    {
        let mut done = 0;
        let mut io = stderr;
        // A write(2) of its own in CRuby, which no fiber scheduler's
        // `io_write` sees.
        plain_io_region(vm, globals, stderr, libc::POLLOUT, Limit::Never, |store| {
            io.as_io_inner_mut().write(&bytes, &mut done, store)
        })?;
        return Ok(());
    }
    vm.invoke_method_inner(globals, IdentId::get_id("write"), stderr, &[msg], None, None)?;
    Ok(())
}

///
/// ### Kernel#__write_error_str (monoruby intrinsic)
///
/// [`write_error_str`] for the Ruby-level `Warning.warn`.
#[monoruby_builtin]
pub(super) fn kernel_write_error_str(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    write_error_str(vm, globals, lfp.arg(0))?;
    Ok(Value::nil())
}

///
/// ### IO#<<
///
/// - self << object -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/=3c=3c.html]
#[monoruby_builtin]
fn shl(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let bytes = bytes_for_write(vm, globals, lfp.self_val(), arg0)?;
    write_region(vm, globals, lfp.self_val(), &bytes)?;
    Ok(lfp.self_val())
}

/// CRuby `rb_str_end_with_asciichar(line, '\n')`: whether the line's
/// last *character* is a newline. In an ASCII-compatible encoding that
/// is the last byte; in UTF-16 / UTF-32 it is the last unit.
fn ends_with_ascii_newline(bytes: &[u8], enc: crate::value::Encoding) -> bool {
    use crate::value::Encoding as E;
    match enc {
        E::Utf16Le => bytes.ends_with(&[0x0a, 0x00]),
        E::Utf16Be => bytes.ends_with(&[0x00, 0x0a]),
        E::Utf32Le => bytes.ends_with(&[0x0a, 0x00, 0x00, 0x00]),
        E::Utf32Be => bytes.ends_with(&[0x00, 0x00, 0x00, 0x0a]),
        _ => bytes.ends_with(b"\n"),
    }
}

///
/// ### IO#puts
///
/// - puts(*obj) -> nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/puts.html]
#[monoruby_builtin]
fn puts(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    io_puts(vm, globals, lfp.self_val(), rest)
}

/// `rb_io_writev`'s warning for a `write` that takes exactly one
/// argument, shown under `$VERBOSE` (and the deprecated category) unless
/// `out` is `$stderr`.
pub(crate) fn warn_unary_write(vm: &mut Executor, globals: &mut Globals, out: Value) -> Result<()> {
    if !globals
        .get_gvar(IdentId::GVAR_VERBOSE)
        .is_some_and(|v| v.as_bool())
        || globals
            .get_gvar(IdentId::GVAR_STDERR)
            .is_some_and(|e| e.id() == out.id())
    {
        return Ok(());
    }
    let singleton = globals.store[out.class()].get_module().is_singleton_like();
    let (name, sep) = if singleton {
        (out.inspect(&globals.store), '.')
    } else {
        (out.get_real_class_name(&globals.store), '#')
    };
    vm.warn_deprecated_caller(
        globals,
        &format!(
            "warning: {name}{sep}write is outdated interface which accepts just one argument"
        ),
    )
}

/// Whether `fid` is IO's own `write`.
pub(crate) fn is_builtin_write(globals: &Globals, fid: FuncId) -> bool {
    let builtin_write: BuiltinFn = io_write_method;
    globals.store[fid].native_address() == Some(builtin_write as *const u8 as u64)
}

/// CRuby's `rb_io_puts` on `out`, which need not be an IO: every line
/// goes to its `#write`.
pub(crate) fn io_puts(
    vm: &mut Executor,
    globals: &mut Globals,
    out: Value,
    args: Array,
) -> Result<Value> {
    // CRuby's rb_io_puts: a real Array recurses; any other non-String is
    // first offered `#to_ary` (an Array result recurses, `nil` falls back
    // to `#to_s`, anything else is the usual conversion TypeError).
    // The collector rides on the VM temp stack (the last entry, a rooted
    // Array): elements can be freshly created (`"[...]"` markers) or come
    // from a `#to_ary` result that nothing else references, and they must
    // survive the later `#to_ary` / `#to_s` / `#write` re-entries.
    fn decompose(
        vm: &mut Executor,
        globals: &mut Globals,
        root_idx: usize,
        val: Value,
        seen: &mut Vec<u64>,
    ) -> Result<()> {
        if let Some(ary) = val.try_array_ty() {
            let id = val.id();
            if seen.contains(&id) {
                let marker = Value::string("[...]".to_string());
                vm.temp_at(root_idx).as_array().push(marker);
            } else {
                seen.push(id);
                for i in 0..ary.len() {
                    // Re-read each element: the recursion can run Ruby
                    // that mutates `ary`.
                    let Some(v) = ary.get(i).copied() else { break };
                    decompose(vm, globals, root_idx, v, seen)?;
                }
                seen.pop();
            }
            return Ok(());
        }
        // `rb_check_funcall`, not a method-table probe: CRuby offers
        // `#to_ary` through `respond_to?` and `method_missing` too, so an
        // object that only implements `method_missing` still sees the
        // call before `#to_s` is used.
        if val.is_rstring().is_none()
            && let Some(converted) =
                crate::coerce::check_funcall(vm, globals, val, IdentId::get_id("to_ary"))?
        {
            if converted.try_array_ty().is_some() {
                // Root the fresh `#to_ary` result while its elements are
                // walked (nested `#to_ary`s can run Ruby in between).
                // The push is rolled back by `with_temp_scope` below.
                vm.temp_push(converted);
                return decompose(vm, globals, root_idx, converted, seen);
            }
            if !converted.is_nil() {
                return Err(MonorubyErr::typeerr(format!(
                    "can't convert {} to Array ({}#to_ary gives {})",
                    val.get_real_class_name(&globals.store),
                    val.get_real_class_name(&globals.store),
                    converted.get_real_class_name(&globals.store)
                ))
                .quoting_both(&globals.store, val, converted));
            }
        }
        vm.temp_at(root_idx).as_array().push(val);
        Ok(())
    }
    vm.with_temp_scope(|vm| {
        let mut seen = Vec::new();
        let no_args = args.is_empty();
        vm.temp_array_new(None);
        let root_idx = vm.temp_len() - 1;
        for v in args.iter().cloned() {
            decompose(vm, globals, root_idx, v, &mut seen)?;
        }

        let self_val = out;
        let write_id = IdentId::get_id("write");
        // `rb_io_writev(out, [line, "\n"])`: IO's own `write` takes the
        // two at once, which is one String here; a `write` of another's
        // gets them as two arguments, or in two calls when it takes
        // exactly one.
        let (own_write, unary) = match globals.check_method(out, write_id) {
            Some(fid) => (
                is_builtin_write(globals, fid),
                globals.store[fid].arity() == 1,
            ),
            None => (false, false),
        };
        if no_args {
            // puts with no args writes a newline. (An empty *array* argument
            // decomposes to nothing and writes nothing — only the genuinely
            // argument-less call gets the bare newline.)
            let newline = Value::string_from_str("\n");
            vm.invoke_method_inner(globals, write_id, self_val, &[newline], None, None)?;
        } else {
            let len = vm.temp_at(root_idx).as_array().len();
            for i in 0..len {
                let v = vm.temp_at(root_idx).as_array()[i];
                // Bytes and encoding, not a Rust `String`: a line that
                // is not UTF-8 has to reach `#write` as the bytes that
                // went in, where `String::from_utf8_lossy` would put
                // replacement characters (#1516).
                // CRuby's `rb_obj_as_string`: a String as it is, anything
                // else through its (possibly Ruby-defined) `to_s`. `nil`
                // is no exception — its empty line is what `NilClass#to_s`
                // answers (#1929).
                let line = vm.obj_as_string(globals, v)?;
                let line = line.as_rstring_inner();
                let (bytes, enc) = (line.as_bytes().to_vec(), line.encoding());
                // `rb_io_puts` asks whether the line ends with the
                // *character* `\n`, which in a wide encoding is more
                // than one byte, and appends `rb_default_rs` — a
                // US-ASCII newline — when it does not.
                let needs_newline = !ends_with_ascii_newline(&bytes, enc);
                if !own_write {
                    if bytes.is_empty() {
                        let nl = Value::string_from_str("\n");
                        vm.invoke_method_inner(globals, write_id, out, &[nl], None, None)?;
                        continue;
                    }
                    let line = Value::string_from_inner(RStringInner::from_encoding(&bytes, enc));
                    vm.temp_push(line);
                    if !needs_newline {
                        vm.invoke_method_inner(globals, write_id, out, &[line], None, None)?;
                        continue;
                    }
                    let nl = Value::string_from_str("\n");
                    vm.temp_push(nl);
                    if unary {
                        warn_unary_write(vm, globals, out)?;
                        vm.invoke_method_inner(globals, write_id, out, &[line], None, None)?;
                        vm.invoke_method_inner(globals, write_id, out, &[nl], None, None)?;
                    } else {
                        vm.invoke_method_inner(globals, write_id, out, &[line, nl], None, None)?;
                    }
                    continue;
                }
                let (line, extra) = if needs_newline && enc.is_ascii_compatible() {
                    let mut b = bytes;
                    b.push(b'\n');
                    (b, false)
                } else {
                    (bytes, needs_newline)
                };
                let write_str =
                    Value::string_from_inner(RStringInner::from_encoding(&line, enc));
                vm.invoke_method_inner(globals, write_id, self_val, &[write_str], None, None)?;
                if extra {
                    let nl = Value::string_from_str("\n");
                    vm.invoke_method_inner(globals, write_id, self_val, &[nl], None, None)?;
                }
            }
        }
        // No flush: `rb_io_puts` is `#write` and nothing more, so the
        // stream's own policy (`IO#sync`, or a TTY, which writes through)
        // decides when the bytes leave. Flushing here made every `puts`
        // hit the kernel, which is CRuby's behaviour only for a TTY.
        Ok(Value::nil())
    })
}

///
/// ### IO#print
///
/// - print(*arg) -> nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/print.html]
#[monoruby_builtin]
fn print(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    io_print(vm, globals, lfp.self_val(), &rest)?;
    Ok(Value::nil())
}

/// CRuby's `rb_io_print` on `out`, which need not be an IO: each object
/// is handed to its `#write` as it is (`#write` converts it), the output
/// field separator `$,` between objects and the output record separator
/// `$\` after them, both only when non-nil. With no objects it writes
/// `$_`, the caller's frame-local last-read line (resolved past this
/// native frame), nil included.
pub(crate) fn io_print(
    vm: &mut Executor,
    globals: &mut Globals,
    out: Value,
    args: &[Value],
) -> Result<()> {
    let write_id = IdentId::get_id("write");
    let lastline;
    let args = if args.is_empty() {
        lastline = [vm.get_last_read_line()];
        &lastline[..]
    } else {
        args
    };
    if args.len() > 1 && !globals.ofs().is_nil() {
        vm.warn_deprecated_caller(globals, "warning: $, is set to non-nil value")?;
    }
    for (i, v) in args.iter().cloned().enumerate() {
        let sep = globals.ofs();
        if i > 0 && !sep.is_nil() {
            vm.invoke_method_inner(globals, write_id, out, &[sep], None, None)?;
        }
        vm.invoke_method_inner(globals, write_id, out, &[v], None, None)?;
    }
    let rs = globals.ors();
    if !rs.is_nil() {
        vm.invoke_method_inner(globals, write_id, out, &[rs], None, None)?;
    }
    Ok(())
}

///
/// ### IO#printf
///
/// - printf(format, *arg) -> nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/printf.html]
#[monoruby_builtin]
fn printf(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] all: Array,
) -> Result<Value> {
    // `rb_io_printf` hands everything to `rb_f_sprintf`, which misses
    // the format when there is none.
    let Some((fmt_val, args)) = all.split_first() else {
        return Err(MonorubyErr::argumenterr("too few arguments"));
    };
    let fmt_val = *fmt_val;
    // A binary or broken argument reaches the fd as its own bytes.
    let fmt_inner = match fmt_val.is_rstring_inner() {
        Some(inner) => inner.clone(),
        None => {
            let s = fmt_val.coerce_to_string(vm, globals)?;
            RStringInner::from_encoding_scanned(s.as_bytes(), Encoding::UTF8)
        }
    };
    let out = vm.sprintf(globals, &fmt_inner, args)?;
    let buf = bytes_for_write(vm, globals, lfp.self_val(), out)?;
    write_region(vm, globals, lfp.self_val(), &buf)?;

    Ok(Value::nil())
}

///
/// ### IO#flush
///
/// - flush -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/flush.html]
#[monoruby_builtin]
fn flush(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let mut self_ = lfp.self_val();
    if self_.as_io_inner_mut().owes_write() {
        // The descriptor may be full until another thread or fiber reads.
        flush_pending(vm, globals, self_)?;
    } else {
        self_.as_io_inner_mut().flush(&globals.store)?;
    }
    self_.as_io_inner_mut().give_back_read_ahead();

    Ok(lfp.self_val())
}

/// Parse the `(sep = $/, limit = nil)` positional arguments shared by
/// `IO#gets` and the other line readers, plus the `chomp:` keyword sitting
/// in arg slot `kw_chomp_idx`.
///
/// Returns `(separator, limit, chomp)`: `separator == None` slurps to EOF
/// (explicit `nil`, or `$/ == nil`); `limit == None` is unlimited (absent
/// or negative). A single non-String argument is taken as the limit
/// (coerced with `#to_int`); with two arguments the first must be a
/// String (`#to_str`). A limit outside `i64` raises `RangeError`.
pub(super) fn getline_args(
    vm: &mut Executor,
    globals: &mut Globals,
    arg0: Option<Value>,
    arg1: Option<Value>,
    arg2: Option<Value>,
) -> Result<(Option<Vec<u8>>, Option<usize>, bool, SepSrc)> {
    let (sep, limit_arg, src) = getline_sep_args(vm, globals, arg0, arg1)?;
    let limit = getline_limit(vm, globals, limit_arg)?;
    let chomp = arg2.is_some_and(|v| v.as_bool());
    Ok((sep, limit, chomp, src))
}

/// Where the separator of a line read came from, for
/// [`line_split`]'s check of it against the stream's read encoding
/// (CRuby's `check_getline_args`).
#[derive(Clone, Copy)]
pub(crate) enum SepSrc {
    /// `rb_default_rs` — no separator given while `$/` is the `"\n"` it
    /// starts as — or none at all (`nil`). The one separator a stream in
    /// any encoding takes: it is re-encoded for the stream.
    Default,
    /// A String given as the argument, or assigned to `$/`: its encoding,
    /// and whether it is 7-bit.
    Given(crate::value::Encoding, bool),
}

impl SepSrc {
    fn given(rs: &RStringInner) -> Self {
        // CRuby's `is_ascii_string`: no String in an encoding that is
        // not ASCII-compatible is 7-bit, whatever its bytes are.
        let enc = rs.encoding();
        SepSrc::Given(enc, enc.is_ascii_compatible() && rs.as_bytes().is_ascii())
    }

    /// The source of `$/`, as it is now.
    pub(crate) fn of_rs(globals: &Globals) -> Self {
        let rs = globals.rs();
        match rs.is_rstring() {
            Some(s) if rs.id() != globals.default_rs().id() => SepSrc::given(&s),
            _ => SepSrc::Default,
        }
    }
}

/// The `(sep = $/, limit = nil)` pair of a line reader: the separator's
/// bytes (`None` slurps), the limit as given, and the separator's source.
fn getline_sep_args(
    vm: &mut Executor,
    globals: &mut Globals,
    arg0: Option<Value>,
    arg1: Option<Value>,
) -> Result<(Option<Vec<u8>>, Option<Value>, SepSrc)> {
    let given = |rs: &RStringInner| (Some(rs.as_bytes().to_vec()), SepSrc::given(rs));
    Ok(match (arg0, arg1) {
        // Default separator: `$/` — "\n" unless reassigned; nil slurps.
        (None, _) => (globals.rs_bytes(), None, SepSrc::of_rs(globals)),
        (Some(v0), None) => {
            if v0.is_nil() {
                (None, None, SepSrc::Default)
            } else if let Some(rs) = v0.is_rstring() {
                let (sep, src) = given(&rs);
                (sep, None, src)
            } else if let Some(rs) = v0.check_string_type(vm, globals)? {
                let (sep, src) = given(rs.as_rstring_inner());
                (sep, None, src)
            } else {
                (globals.rs_bytes(), Some(v0), SepSrc::of_rs(globals))
            }
        }
        (Some(v0), Some(v1)) => {
            if v0.is_nil() {
                (None, Some(v1), SepSrc::Default)
            } else {
                let rs = v0.coerce_to_rstring(vm, globals)?;
                let (sep, src) = given(&rs);
                (sep, Some(v1), src)
            }
        }
    })
}

/// The limit of a line reader, as `extract_getline_args` reads it: `nil`
/// is no limit (`gets(" ", nil)`), anything else goes through NUM2LONG
/// and a negative one is no limit either.
pub(super) fn getline_limit(
    vm: &mut Executor,
    globals: &mut Globals,
    limit_arg: Option<Value>,
) -> Result<Option<usize>> {
    match limit_arg {
        Some(v) if !v.is_nil() => {
            let l = v.num2long(vm, globals)?;
            Ok(if l < 0 { None } else { Some(l as usize) })
        }
        _ => Ok(None),
    }
}

/// Apply `chomp: true` to a line read with `sep`.
///
/// - default/custom separator: remove one trailing `sep` (for `"\n"`,
///   `"\r\n"` is removed as a unit, like `String#chomp`);
/// - paragraph mode (`""`): remove the one `"\n\n"` that terminated the
///   paragraph (a final paragraph cut short by EOF keeps its bytes);
/// - `nil` separator: no-op — CRuby only chomps at a separator boundary,
///   and a slurped read has none.
pub(super) fn chomp_line(buf: &mut Vec<u8>, sep: Option<&[u8]>, _limit: Option<usize>) {
    match sep {
        None => {}
        Some([]) => {
            if buf.ends_with(b"\n\n") {
                buf.truncate(buf.len() - 2);
            }
        }
        Some(s) => {
            if buf.ends_with(s) {
                buf.truncate(buf.len() - s.len());
                if s == b"\n" && buf.ends_with(b"\r") {
                    buf.pop();
                }
            }
        }
    }
}

/// [`chomp_line`], handing back what it took off the end when the line
/// is about to be converted to an internal encoding: a conversion error
/// has to be located — and the stream rewound — on the line as it was
/// read ([`read_conv`]'s `tail`). Without a conversion nothing is kept.
/// A line read by [`WideLines`] is chomped by its separator in the
/// external encoding.
fn chomp_line_for(
    buf: &mut Vec<u8>,
    sep: Option<&[u8]>,
    limit: Option<usize>,
    converts: bool,
    wide: Option<&WideLines>,
) -> Vec<u8> {
    if let Some(w) = wide {
        let before = buf.len();
        let mut removed = vec![];
        if let Some(s) = &w.sep
            && !s.is_empty()
            && before % w.unit == 0
            && buf.ends_with(s)
        {
            let mut cut = before - s.len();
            if w.newline_sep && buf[..cut].ends_with(&w.cr) {
                cut -= w.cr.len();
            }
            removed = buf.split_off(cut);
        }
        return removed;
    }
    if !converts {
        chomp_line(buf, sep, limit);
        return vec![];
    }
    let span = match sep {
        None => 0,
        Some([]) => 2,
        Some(s) => s.len() + 1,
    };
    let from = buf.len().saturating_sub(span);
    let suffix = buf[from..].to_vec();
    chomp_line(buf, sep, limit);
    suffix[buf.len() - from..].to_vec()
}

/// How a line read splits a stream whose external encoding is UTF-16 or
/// UTF-32: by the separator *in the external encoding*, on code-unit
/// boundaries ([`IoInner::getline_units`]). Every other stream splits on
/// the separator's own bytes.
pub(super) struct WideLines {
    /// The separator in the external encoding; `None` reads to EOF.
    sep: Option<Vec<u8>>,
    /// What `chomp:` takes off ahead of a `"\n"` separator: `"\r"` in
    /// the external encoding when the stream converts what it reads. One
    /// that converts nothing is chomped by CRuby as bytes, and loses the
    /// lone byte `"\r"` (which is the low half of a UTF-16BE `"\r"`, and
    /// never the last byte of a little-endian one).
    cr: Vec<u8>,
    newline_sep: bool,
    /// Paragraph mode: `sep` is two line feeds.
    paragraph: bool,
    unit: usize,
}

/// CRuby's `check_getline_args`, and how the line read it admits splits
/// the stream: the [`WideLines`] of one in UTF-16 / UTF-32, or `None` for
/// a split on the bytes of `sep`.
///
/// A separator has to be in the stream's *read* encoding — the internal
/// one when there is one, else the external — unless it is 7-bit and that
/// encoding is ASCII-compatible; `"encoding mismatch"` otherwise. The
/// default separator is exempt and re-encoded instead (#2220). `sep`
/// comes back in the external encoding, which is what the stream's bytes
/// are split by ahead of any conversion — or in the internal one for a
/// stream [`reads_in_steps`] names.
#[inline(always)]
pub(super) fn line_split(
    globals: &Globals,
    sep: &mut Option<Vec<u8>>,
    src: SepSrc,
    ext: crate::value::Encoding,
    intl: Option<crate::value::Encoding>,
    universal: bool,
) -> Result<Option<WideLines>> {
    use crate::value::Encoding as E;
    // The default separator on a stream that is not UTF-16 / UTF-32 —
    // nearly every line read — is settled by this test.
    if matches!(src, SepSrc::Default)
        && !matches!(ext, E::Utf16Le | E::Utf16Be | E::Utf32Le | E::Utf32Be)
        && reads_in_steps(ext, intl, universal).is_none()
    {
        return Ok(None);
    }
    line_split_of(globals, sep, src, ext, intl, universal)
}

fn line_split_of(
    globals: &Globals,
    sep: &mut Option<Vec<u8>>,
    src: SepSrc,
    ext: crate::value::Encoding,
    intl: Option<crate::value::Encoding>,
    universal: bool,
) -> Result<Option<WideLines>> {
    use crate::value::Encoding as E;
    let read_enc = intl.unwrap_or(ext);
    let converts = read_converts(ext, intl);
    let transcode = |b: &[u8], from: E| {
        crate::value::transcode_bytes_with_opts(
            b,
            from,
            ext,
            &crate::value::transcode::TranscodeOpts::default(),
            &globals.store,
        )
        .ok()
    };
    // Whether `sep` holds the separator in the external encoding already.
    let mut in_ext = false;
    if let SepSrc::Given(enc_rs, ascii) = src
        && let Some(s) = sep.as_ref()
    {
        if enc_rs != read_enc && (!ascii || (!s.is_empty() && !read_enc.is_ascii_compatible())) {
            return Err(MonorubyErr::argumenterr(format!(
                "encoding mismatch: {} IO with {} RS",
                read_enc.name(),
                enc_rs.name()
            )));
        }
        if !converts || reads_in_steps(ext, intl, universal).is_some() {
            in_ext = true;
        } else if !(ascii && ext.is_ascii_compatible())
            && let Some(t) = transcode(s, read_enc)
        {
            // Given in the internal encoding, looked for in the external.
            *sep = Some(t);
            in_ext = true;
        }
    }
    // Such a stream is split by its converted characters.
    if let Some(intl) = reads_in_steps(ext, intl, universal) {
        if !in_ext && let Some(s) = sep {
            *s = ascii_in(s, intl, &globals.store);
        }
        return Ok(None);
    }
    let unit = match ext {
        E::Utf16Le | E::Utf16Be => 2,
        E::Utf32Le | E::Utf32Be => 4,
        _ => return Ok(None),
    };
    // What is left is 7-bit: the default separator, paragraph mode, or a
    // separator the stream's own encoding has no character for.
    // (Widened by hand: `IO#each_line` comes here once a line, and a
    // transcoder set up for one "\n" cost ~800 instructions each time.)
    let enc = |b: &[u8]| {
        if !b.is_ascii() {
            return transcode(b, E::UTF8);
        }
        let at = match ext {
            E::Utf16Le | E::Utf32Le => 0,
            _ => unit - 1,
        };
        let mut wide = vec![0; b.len() * unit];
        for (i, &c) in b.iter().enumerate() {
            wide[i * unit + at] = c;
        }
        Some(wide)
    };
    let Some(newline) = enc(b"\n") else {
        return Ok(None);
    };
    let sep_ext = match sep.as_deref() {
        None => None,
        // Paragraph mode: split at a blank line.
        Some([]) => Some([newline.as_slice(), newline.as_slice()].concat()),
        Some(s) if in_ext => Some(s.to_vec()),
        Some(s) => match enc(s) {
            Some(s) => Some(s),
            None => return Ok(None),
        },
    };
    let cr = if converts {
        match enc(b"\r") {
            Some(cr) => cr,
            None => return Ok(None),
        }
    } else {
        b"\r".to_vec()
    };
    Ok(Some(WideLines {
        newline_sep: sep_ext.as_deref() == Some(newline.as_slice()),
        paragraph: sep.as_deref() == Some(b"".as_slice()),
        sep: sep_ext,
        cr,
        unit,
    }))
}

/// Read one line off `io` for `IO#gets` and its relatives: split on the
/// separator's bytes, or as `wide` says. `conv` is the stream's read
/// conversion (external, internal) when it has one: a limit then counts
/// bytes of the converted line ([`IoInner::getline_conv_limit`]).
#[inline]
fn getline_with(
    mut io: Value,
    sep: Option<&[u8]>,
    limit: Option<usize>,
    ext: crate::value::Encoding,
    wide: Option<&WideLines>,
    conv: Option<(crate::value::Encoding, crate::value::Encoding)>,
    store: &Store,
) -> Result<Option<Vec<u8>>> {
    if let Some(limit) = limit
        && limit > 0
        && let Some((ext, intl)) = conv
        && !io.as_io_inner().universal_newline()
    {
        return getline_conv_limit(io, sep, limit, wide, (ext, intl), store);
    }
    match wide {
        Some(w) => {
            io.as_io_inner_mut()
                .getline_units(w.sep.as_deref(), limit, w.unit, w.paragraph, ext)
        }
        None => io.as_io_inner_mut().getline(sep, limit, ext),
    }
}

#[cold]
#[inline(never)]
fn getline_conv_limit(
    mut io: Value,
    sep: Option<&[u8]>,
    limit: usize,
    wide: Option<&WideLines>,
    (ext, intl): (crate::value::Encoding, crate::value::Encoding),
    store: &Store,
) -> Result<Option<Vec<u8>>> {
    use crate::value::Encoding as E;
    let (sep, lf): (Option<&[u8]>, Option<&[u8]>) = match wide {
        Some(w) => (
            w.sep.as_deref(),
            w.sep
                .as_deref()
                .filter(|_| w.paragraph)
                .map(|s| &s[..w.unit]),
        ),
        None => match sep {
            Some([]) => (Some(b"\n\n".as_slice()), Some(b"\n".as_slice())),
            sep => (sep, None),
        },
    };
    let ascii_to_ascii = ext.is_ascii_compatible() && intl.is_ascii_compatible();
    let unicode = |e: E| {
        matches!(
            e,
            E::Utf8(_) | E::Utf16Le | E::Utf16Be | E::Utf32Le | E::Utf32Be
        )
    };
    let opts = crate::value::transcode::TranscodeOpts::default();
    // What one character of `ext` converts to, in bytes. A character
    // that does not convert counts as itself: the conversion of the line
    // reports it.
    let conv_len = |ch: &[u8]| -> usize {
        if ascii_to_ascii && ch.len() == 1 && ch[0] < 0x80 {
            return 1;
        }
        if matches!(intl, E::Utf8(_))
            && unicode(ext)
            && let Some(c) = crate::value::rvalue::enc_codepoint(ext, ch).and_then(char::from_u32)
        {
            return c.len_utf8();
        }
        crate::value::transcode_bytes_with_opts(ch, ext, intl, &opts, store)
            .map_or(ch.len(), |b| b.len())
    };
    io.as_io_inner_mut()
        .getline_conv_limit(sep, lf, limit, ext, conv_len)
}

/// The read conversion of a stream with these encodings, for
/// [`getline_with`]: `(external, internal)` when it transcodes.
fn conv_pair(
    ext: crate::value::Encoding,
    intl: Option<crate::value::Encoding>,
) -> Option<(crate::value::Encoding, crate::value::Encoding)> {
    intl.filter(|&i| i != ext).map(|i| (ext, i))
}

/// Whether a read with these encodings transcodes what it reads.
fn read_converts(ext: crate::value::Encoding, intl: Option<crate::value::Encoding>) -> bool {
    intl.is_some_and(|i| i != ext)
}

/// Whether a line read off the stream counts in `lineno` / `$.`: not
/// when the limit cut it short (CRuby's `nolimit`, #2261). `ended` is
/// whether it ends with its separator, which is looked for before the
/// limit; `len` its length in the encoding it is returned in.
fn line_counts(ended: bool, len: usize, limit: Option<usize>) -> bool {
    ended || limit.is_none_or(|l| len < l)
}

/// Whether `buf`, a line as [`getline_with`] read it, ends with the
/// separator it was split by.
fn ends_with_sep(buf: &[u8], sep: Option<&[u8]>, wide: Option<&WideLines>) -> bool {
    let sep = match wide {
        Some(w) => w.sep.as_deref(),
        None => sep,
    };
    match sep {
        None => false,
        Some([]) => buf.ends_with(b"\n\n"),
        Some(s) => buf.ends_with(s),
    }
}

/// Whether `buf`, a line as [`getline_with`] read it, is short of both
/// its separator and its limit, which is to say the end of the stream
/// cut it.
fn short_line(
    buf: &[u8],
    sep: Option<&[u8]>,
    limit: Option<usize>,
    wide: Option<&WideLines>,
) -> bool {
    limit.is_none_or(|l| buf.len() < l) && !ends_with_sep(buf, sep, wide)
}

/// Bump the IO's line counter and `$.` after a successful line read.
fn bump_lineno(globals: &mut Globals, mut io: Value) -> Result<()> {
    let n = io.as_io_inner_mut().bump_lineno();
    let n = super::argf::lineno_after_io_line(globals, io, n);
    globals.set_lineno(Value::integer(n));
    Ok(())
}

/// Run a blocking IO operation with CRuby-like interrupt semantics.
///
/// The interruptible read primitives (see value/rvalue/io.rs) surface
/// "EINTR with a pending signal" as the internal
/// `MonorubyErr::signal_interrupt` marker instead of silently retrying the
/// syscall (which is what makes a blocked read un-killable by SIGTERM).
/// This wrapper catches the marker and runs the VM poll point: the default
/// disposition raises the converted `SignalException` out of the read,
/// while a `Signal.trap` handler runs and — when it returns normally —
/// the operation is restarted (bytes consumed before the interrupt were
/// pushed back by the primitives, so no data is lost).
///
/// A signal that was already pending on entry is drained up front: it was
/// delivered before the syscall (re-)entered the kernel, so it can never
/// EINTR it, and the operation could otherwise block forever with the
/// signal sitting in the bitmap (same reasoning as `Kernel#sleep`).
/// Additionally, for fd-backed operations: when other threads are live
/// and the operation would block (fd not ready, nothing
/// buffered), park the current thread on the fd with the GVL released so
/// the other threads run in the meantime, instead of blocking the whole
/// process. Readiness is re-checked after every wake (spurious wakeups
/// and error/hangup revents fall through to `f`, which surfaces the real
/// outcome).
///
/// The entry check alone would leave an operation that consumes the
/// available data and then needs more (e.g. `read(n)` beyond what a pipe
/// holds) blocking the process mid-way. To cover the middle of the
/// operation too, `f` runs with the fd in temporary non-blocking mode
/// (`NonblockGuard`) while other threads are live: a kernel entry
/// that would block returns `EAGAIN`, the primitives push back what was
/// already consumed and surface the internal would-block marker, and the
/// thread parks on the fd before restarting `f`. With no other
/// live threads the marker can still surface — from an fd left
/// permanently non-blocking by `read_nonblock`/`write_nonblock` — and is
/// waited out with a plain (signal-interruptible) `poll(2)`, matching
/// CRuby, where buffered IO on a non-blocking fd still blocks the caller.
/// Bridge for error classes: the read/write primitives below `IoInner`
/// have no `Store`, so raw OS errors surface as
/// `RuntimeError("… (os error N)")` instead of the `Errno::*` class
/// CRuby raises (e.g. `read` on a listening socket must be
/// `Errno::ENOTCONN`). Rebuild such errors here, where `globals` is in
/// reach, by parsing the errno std::io::Error stably formats into the
/// message. Every blocking-region operation gets the right class on
/// every platform this way.
///
/// An error the IO layer built with [`MonorubyErr::os_error_pending`]
/// carries the errno and CRuby's message already. For any other, the
/// errno comes out of the ` (os error N)` tail, which is dropped: the
/// message is the description, as CRuby's for a stream with no path.
fn errnoify(globals: &Globals, mut err: MonorubyErr) -> MonorubyErr {
    if !matches!(err.kind(), MonorubyErrKind::Runtime) {
        return err;
    }
    if let Some((errno, crate::globals::OS_ERRNO_PAYLOAD)) = err.payload {
        let io_err = std::io::Error::from_raw_os_error(errno.try_fixnum().unwrap_or(0) as i32);
        let mut e = MonorubyErr::from_io_err(&globals.store, &io_err, err.message().to_string());
        if err.raw_message.is_some() {
            e.raw_message = err.raw_message.take();
        }
        return e;
    }
    let msg = err.message();
    if let Some(pos) = msg.rfind(" (os error ")
        && let Some(end) = msg[pos..].find(')')
        && let Ok(errno) = msg[pos + 11..pos + end].parse::<i32>()
    {
        let io_err = std::io::Error::from_raw_os_error(errno);
        return MonorubyErr::from_io_err(&globals.store, &io_err, msg[..pos].to_string());
    }
    err
}

/// A would-block wait handed to the fiber scheduler: in a non-blocking
/// fiber with a scheduler installed, `scheduler.io_wait(io, events, nil)`
/// (CRuby's rb_io_maybe_wait) parks the fiber instead of the thread.
/// `Ok(true)`: the scheduler says the fd is ready, retry the operation;
/// `Ok(false)`: no scheduler to ask, the caller waits itself; a falsy
/// answer from the scheduler is `IO::TimeoutError`, in the words of
/// `limit`. (The scheduler is not told of `IO#timeout`, as in CRuby.)
///
/// A wait for room is handed over with the IO of the write side
/// ([`write_side_io`]).
pub(crate) fn scheduler_wait_fd(
    vm: &mut Executor,
    globals: &mut Globals,
    io: Value,
    events: i16,
    limit: Limit,
) -> Result<bool> {
    let mut mask: i64 = 0;
    if events & libc::POLLIN as i16 != 0 {
        mask |= 1;
    }
    if events & libc::POLLPRI as i16 != 0 {
        mask |= 2;
    }
    if events & libc::POLLOUT as i16 != 0 {
        mask |= 4;
    }
    let Some(res) = scheduler_io_wait(vm, globals, io, mask, None, mask & 4 != 0)? else {
        return Ok(false);
    };
    if res.as_bool() {
        return Ok(true);
    }
    Err(limit.error(globals))
}

/// What `IO#timeout` means to an operation that waits for the descriptor.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum Limit {
    /// Nothing: it waits for as long as it takes (`IO#readpartial`,
    /// `IO#sysread`, `IO.copy_stream` between descriptors).
    Never,
    /// Every wait of a read or a write ends after that time.
    Call,
    /// Likewise for writing out what is buffered (`IO#flush`), which has a
    /// message of its own.
    Flush,
}

impl Limit {
    /// How long a wait of `io` for `events` may take. The timeout of a
    /// two-way `popen` is its reading side's, as in CRuby, where the other
    /// side is an IO of its own.
    #[inline]
    fn of(
        self,
        vm: &mut Executor,
        globals: &mut Globals,
        io: Value,
        events: i16,
    ) -> Result<Option<std::time::Duration>> {
        let inner = io.as_io_inner();
        if !inner.has_timeout()
            || self == Limit::Never
            || events & libc::POLLOUT != 0 && inner.tied_write_fd().is_some()
        {
            return Ok(None);
        }
        stream_timeout(vm, globals, io)
    }

    #[cold]
    fn error(self, globals: &Globals) -> MonorubyErr {
        let msg = match self {
            Limit::Flush => "Timed out waiting for IO to become writable!",
            Limit::Never | Limit::Call => "Blocking operation timed out!",
        };
        match io_wait_class(globals, "TimeoutError") {
            Some(class) => MonorubyErr::new(MonorubyErrKind::Other(class), msg.to_string()),
            None => MonorubyErr::ioerr(msg),
        }
    }
}

/// Write out what `io` still buffers, waiting for room when the descriptor
/// is full (CRuby's `io_fflush`).
fn flush_pending(vm: &mut Executor, globals: &mut Globals, mut io: Value) -> Result<()> {
    flush_region(vm, globals, io, |store| {
        io.as_io_inner_mut().flush(store)
    })
}

/// What every read does first (`rb_io_check_char_readable`): the peer may
/// have to see what is still buffered for it before it has an answer to
/// read. A stream that is not open for reading is left to the read itself,
/// which refuses it.
///
/// [`blocking_io_region`] does this for a wait for input; the reads that
/// can answer without one call it themselves.
fn flush_before_read(vm: &mut Executor, globals: &mut Globals, mut io: Value) -> Result<()> {
    if io.as_io_inner_mut().owes_write() && io.as_io_inner().is_readable() {
        flush_pending(vm, globals, io)?;
    }
    Ok(())
}

/// [`flush_before_read`] for a read into `buffer`, a String that `to_str`
/// can have made: it is kept alive while the flush parks the thread.
fn flush_before_read_into(
    vm: &mut Executor,
    globals: &mut Globals,
    io: Value,
    buffer: Option<Value>,
) -> Result<()> {
    vm.with_temp_scope(|vm| {
        if let Some(b) = buffer {
            vm.temp_push(b);
        }
        flush_before_read(vm, globals, io)
    })
}

#[inline]
pub(crate) fn blocking_io_region<T>(
    vm: &mut Executor,
    globals: &mut Globals,
    io: Value,
    events: i16,
    f: impl FnMut(&Store) -> Result<T>,
) -> Result<T> {
    io_region(vm, globals, io, events, true, Limit::Call, None, f)
}

/// [`blocking_io_region`] for the write of `data` to `io`
/// (`IoInner::write`). What the descriptor does not take at once, the
/// wait for it writes by itself where it can, without the GVL
/// ([`unlocked`]): `data` is the caller's own, out of the reach of any
/// Ruby thread.
pub(crate) fn write_region(
    vm: &mut Executor,
    globals: &mut Globals,
    mut io: Value,
    data: &[u8],
) -> Result<()> {
    let done = std::cell::Cell::new(0);
    let unsent = unlocked::Unsent { data, done: &done };
    io_region(
        vm,
        globals,
        io,
        libc::POLLOUT,
        true,
        Limit::Call,
        Some(&unsent),
        |store| {
            let mut progress = done.get();
            let res = io.as_io_inner_mut().write(data, &mut progress, store);
            done.set(progress);
            res
        },
    )
}

/// [`blocking_io_region`] for writing out what `io` has buffered.
fn flush_region<T>(
    vm: &mut Executor,
    globals: &mut Globals,
    io: Value,
    f: impl FnMut(&Store) -> Result<T>,
) -> Result<T> {
    io_region(vm, globals, io, libc::POLLOUT, true, Limit::Flush, None, f)
}

/// [`blocking_io_region`] for `IO#readpartial` and `IO#sysread`, which
/// `IO#timeout` does not bound.
fn partial_read_region<T>(
    vm: &mut Executor,
    globals: &mut Globals,
    io: Value,
    f: impl FnMut(&Store) -> Result<T>,
) -> Result<T> {
    io_region(vm, globals, io, libc::POLLIN, true, Limit::Never, None, f)
}

/// [`blocking_io_region`] for an operation CRuby does not hand to a fiber
/// scheduler's `io_read` / `io_write` (`IO.copy_stream`, which reads and
/// writes the descriptors itself).
fn plain_io_region<T>(
    vm: &mut Executor,
    globals: &mut Globals,
    io: Value,
    events: i16,
    limit: Limit,
    f: impl FnMut(&Store) -> Result<T>,
) -> Result<T> {
    io_region(vm, globals, io, events, false, limit, None, f)
}

/// What a [`blocking_io_region`] keeps while a fiber scheduler does its
/// reads and writes. Boxed and worked on out of line: the region of a
/// program without a scheduler pays one test for it.
struct HookedRegion {
    hooks: SchedulerIo,
    /// What the scheduler answered to the read the last run of the
    /// operation asked for.
    fed: Option<Fed>,
    /// The scheduler lacks `io_read` or `io_write`, and no IO::Buffer was
    /// made in the process so far: the first system call the operation
    /// would make for the lack of the hook is held back, for the warning
    /// CRuby gives there ([`scheduler_has_no_hook`]).
    probe: bool,
}

impl HookedRegion {
    /// The region of the current fiber, where its scheduler defines
    /// `io_read` or `io_write`, or still has to be warned about.
    #[inline]
    fn of(vm: &mut Executor, globals: &mut Globals) -> Result<Option<Box<Self>>> {
        match current_scheduler(vm) {
            Some(scheduler) => Self::with(vm, globals, scheduler),
            None => Ok(None),
        }
    }

    #[cold]
    #[inline(never)]
    fn with(
        vm: &mut Executor,
        globals: &mut Globals,
        scheduler: Value,
    ) -> Result<Option<Box<Self>>> {
        let hooks = scheduler_io_hooks_of(vm, globals, scheduler)?;
        let probe = !(hooks.read && hooks.write) && !globals.io_buffer_warned;
        Ok((hooks.read || hooks.write || probe).then(|| {
            Box::new(HookedRegion {
                hooks,
                fed: None,
                probe,
            })
        }))
    }

    /// Before a run of the operation: its `read(2)`s and `write(2)`s are
    /// the scheduler's from here on (`value/rvalue/io/buf.rs` has how).
    #[cold]
    #[inline(never)]
    fn begin(&mut self) {
        use crate::value::rvalue::io::{sched_begin, sched_probe_writes};
        // A read that is only asked about is one that is not fed.
        sched_begin(
            self.hooks.read || self.probe,
            self.hooks.write,
            self.fed.take(),
        );
        if self.probe && !self.hooks.write {
            sched_probe_writes();
        }
    }

    /// After a run of the operation, which stopped at a read it could
    /// not do when `would_block`: the scheduler writes what the run
    /// wrote and reads what it asked for. `true` when the operation is
    /// to run again, with what was read.
    #[cold]
    #[inline(never)]
    fn end(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
        mut io: Value,
        would_block: bool,
    ) -> Result<bool> {
        let done = crate::value::rvalue::io::sched_end();
        // Fed and not read: the next bytes of the stream still.
        if !done.unread.is_empty() {
            let _ = io.as_io_inner_mut().unget(&done.unread);
        }
        if !done.outbox.is_empty() {
            scheduler_write(vm, globals, io, self.hooks.scheduler, done.outbox)?;
        }
        if would_block && (done.write_asked || done.asked.is_some() && !self.hooks.read) {
            // The system call is the stream's own to make, the next time
            // round.
            self.probe = false;
            scheduler_has_no_hook(vm, globals)?;
            return Ok(true);
        }
        if let Some(size) = done.asked
            && would_block
        {
            self.fed = scheduler_read(vm, globals, io, self.hooks.scheduler, size, None)?;
            return Ok(true);
        }
        Ok(false)
    }

    /// The region is left before the operation ran again: what was read
    /// for it stays the next bytes of the stream.
    #[cold]
    #[inline(never)]
    fn give_back(&mut self, mut io: Value) {
        if let Some(Fed::Data(bytes)) = self.fed.take() {
            let _ = io.as_io_inner_mut().unget(&bytes);
        }
    }
}

#[inline(always)]
fn io_region<T>(
    vm: &mut Executor,
    globals: &mut Globals,
    io: Value,
    events: i16,
    hooked: bool,
    limit: Limit,
    unsent: Option<&unlocked::Unsent>,
    mut f: impl FnMut(&Store) -> Result<T>,
) -> Result<T> {
    if events & libc::POLLIN != 0 {
        flush_before_read(vm, globals, io)?;
    }
    // In a non-blocking fiber, the `read(2)`s and `write(2)`s of the
    // operation are the scheduler's where it defines `io_read` /
    // `io_write`.
    let mut hooks = if hooked {
        HookedRegion::of(vm, globals)?
    } else {
        None
    };
    // `IO#timeout` bounds each wait, not the whole operation.
    let timeout = limit.of(vm, globals, io, events)?;
    let mut deadline = None;
    // What a read that went on during the wait ended with ([`unlocked`]):
    // the operation's next read meets it.
    let mut read_ended: Option<crate::value::rvalue::io::Fed> = None;
    loop {
        // Asked once per attempt (#3303); a trap handler run below can
        // start a thread, so that path asks again.
        let mut others = crate::scheduler::has_other_live_threads();
        // Entry parking (wait for readiness *before* attempting the
        // operation) is kept only for the std streams: their open file
        // description is shared with the parent shell, so the
        // would-block emulation's non-blocking flag must never touch
        // them, and parking first is the only way not to block the
        // process. Every other fd attempts the operation first — a
        // would-block parks below, and an fd that can never signal
        // readiness (e.g. `read` on a *listening* socket, which poll
        // only wakes for an incoming connection) surfaces its real
        // error — `Errno::ENOTCONN` / `EINVAL` per platform — instead
        // of hanging (ruby/spec: `TCPServer#gets raises
        // Errno::ENOTCONN`).
        //
        // With a timeout the wait is what the time is measured by, other
        // threads or not.
        if (others || timeout.is_some())
            && !(events & libc::POLLIN != 0 && io.as_io_inner().has_buffered_data())
            && !io.as_io_inner().is_closed()
            && let Ok(fd) = io.as_io_inner().wait_fd_for(events)
            && (0..=2).contains(&fd)
            && poll_single_fd(io, events, 0)? == 0
        {
            match timeout {
                None => crate::scheduler::wait_fd(vm, globals, fd, events, None)?,
                Some(dur) => wait_limited(vm, globals, io, events, dur, limit, &mut deadline)?,
            }
            continue;
        }
        if crate::codegen::signal_table::PENDING_SIGNALS.load(std::sync::atomic::Ordering::Relaxed)
            != 0
        {
            if crate::executor::execute_gc(vm, globals).is_none() {
                if let Some(hooks) = &mut hooks {
                    hooks.give_back(io);
                }
                return Err(vm.take_error());
            }
            others = crate::scheduler::has_other_live_threads();
        }
        // Mid-operation would-block emulation. Skipped for the std streams
        // (fds 0-2): their open file description is shared with the parent
        // shell and other processes, and a non-blocking flag leaked by an
        // abnormal exit mid-operation would corrupt *their* IO — the classic
        // "nonblocking stdout" bug. Std streams keep entry-only parking.
        //
        // With a fiber scheduler to ask, the other fibers are what the
        // operation must not stop, other threads or not.
        let guard = if (others || timeout.is_some() || current_scheduler(vm).is_some())
            && !io.as_io_inner().is_closed()
            && let Ok(fd) = io.as_io_inner().wait_fd_for(events)
            && fd > 2
        {
            crate::value::rvalue::NonblockGuard::set(fd)
        } else {
            None
        };
        // The only thread blocks in the operation itself (nothing parks
        // it): when the fd is not ready, the profiler records the
        // operation as a wait.
        #[cfg(feature = "prof")]
        let wait = if crate::prof::waits_on()
            && !others
            && !(events & libc::POLLIN != 0 && io.as_io_inner().has_buffered_data())
            && !io.as_io_inner().is_closed()
            && poll_single_fd(io, events, 0).is_ok_and(|r| r == 0)
        {
            crate::prof::wait_begin()
        } else {
            None
        };
        #[cfg(test)]
        crate::scheduler::native::before_block_hook(crate::scheduler::native::BlockSite::IoCall);
        let fed = match &mut hooks {
            Some(hooks) => {
                hooks.begin();
                false
            }
            None => match read_ended.take() {
                Some(fed) => {
                    crate::value::rvalue::io::feed_next_read(fed);
                    true
                }
                None => false,
            },
        };
        // The run leaves a note of where it stopped, for the wait.
        crate::value::rvalue::io::take_wait_hint();
        let res = f(&globals.store);
        if fed {
            crate::value::rvalue::io::sched_end();
        }
        #[cfg(feature = "prof")]
        crate::prof::wait_end(wait, crate::prof::Wait::Io);
        // Restore the fd's blocking mode *before* parking: while this
        // thread is parked, other threads (or a spawned child) may
        // use the same fd and must see it in its original mode.
        drop(guard);
        if let Some(hooks) = &mut hooks {
            let would_block = matches!(&res, Err(err) if err.is_would_block_interrupt());
            if hooks.end(vm, globals, io, would_block)? {
                continue;
            }
        }
        match res {
            Err(err) if err.is_signal_interrupt() => {
                if crate::executor::execute_gc(vm, globals).is_none() {
                    return Err(vm.take_error());
                }
            }
            Err(err) if err.is_would_block_interrupt() => {
                let fd = io.as_io_inner().wait_fd_for(events)?;
                if scheduler_wait_fd(vm, globals, io, events, limit)? {
                    // The side of a duplex pipe that was waited for can
                    // have been closed: a closed stream to the operation,
                    // not one that was never open for it.
                    let inner = io.as_io_inner();
                    if events & libc::POLLOUT != 0 && !inner.is_writable()
                        || events & libc::POLLIN != 0 && !inner.is_readable()
                    {
                        return Err(MonorubyErr::ioerr("closed stream"));
                    }
                    continue;
                }
                match timeout {
                    None => {
                        // The only thread has the GVL to itself: its
                        // wait needs no more than to be woken.
                        let hint = crate::value::rvalue::io::take_wait_hint();
                        if !others || hint == crate::value::rvalue::io::WaitHint::None {
                            crate::scheduler::wait_fd(vm, globals, fd, events, None)?;
                            continue;
                        }
                        match unlocked::wait(vm, globals, io, fd, events, hint, unsent) {
                            Ok(unlocked::Waited::Not) => {
                                crate::scheduler::wait_fd(vm, globals, fd, events, None)?
                            }
                            Ok(unlocked::Waited::Done) => {}
                            Ok(unlocked::Waited::ReadEnded(fed)) => read_ended = Some(fed),
                            Err(err) => return Err(errnoify(globals, err)),
                        }
                    }
                    Some(dur) => wait_limited(vm, globals, io, events, dur, limit, &mut deadline)?,
                }
            }
            Err(err) => return Err(errnoify(globals, err)),
            res => return res,
        }
    }
}

/// The wait of an [`io_region`] on a stream with a timeout (`dur`), whose
/// descriptor was just found not ready: IO::TimeoutError when the time is
/// up. The operation is tried again after it whether the descriptor is ready
/// or not (macOS's poll(2) does not tell the end of a FIFO), so `deadline`
/// stays until it is.
#[cold]
fn wait_limited(
    vm: &mut Executor,
    globals: &mut Globals,
    io: Value,
    events: i16,
    dur: std::time::Duration,
    limit: Limit,
    deadline: &mut Option<std::time::Instant>,
) -> Result<()> {
    let now = std::time::Instant::now();
    if deadline.is_none() {
        // An enormous timeout is no deadline.
        *deadline = now.checked_add(dur);
    }
    if deadline.is_some_and(|dl| now >= dl) {
        return Err(limit.error(globals));
    }
    let fd = io.as_io_inner().wait_fd_for(events)?;
    crate::scheduler::wait_fd(vm, globals, fd, events, *deadline)?;
    if poll_single_fd(io, events, 0)? != 0 {
        *deadline = None;
    }
    Ok(())
}

/// Shared body of `IO#gets` / `IO#readline`: read one line per the parsed
/// arguments, update lineno / `$.` / `$_`, and return the tagged String
/// (nil at EOF).
fn gets_inner(
    vm: &mut Executor,
    globals: &mut Globals,
    self_: Value,
    arg0: Option<Value>,
    arg1: Option<Value>,
    arg2: Option<Value>,
) -> Result<Value> {
    let (mut sep, limit, chomp, src) = getline_args(vm, globals, arg0, arg1, arg2)?;
    let (ext, intl) = io_encodings(globals, self_);
    let universal = self_.as_io_inner().universal_newline();
    let wide = line_split(globals, &mut sep, src, ext, intl, universal)?;
    let args = LineArgs {
        sep: sep.as_deref(),
        limit,
        chomp,
        ext,
        intl,
        wide: wide.as_ref(),
    };
    let Some((s, counts)) = read_line(vm, globals, self_, &args)? else {
        vm.set_last_read_line(Value::nil());
        return Ok(Value::nil());
    };
    if counts {
        bump_lineno(globals, self_)?;
    }
    // `$_` is frame-local: set it on the calling Ruby scope's
    // LEP (the builtin's own native frame is skipped).
    vm.set_last_read_line(s);
    Ok(s)
}

/// How a stream is read by lines.
pub(super) struct LineArgs<'a> {
    /// The separator, `None` for the rest of the stream and empty for
    /// paragraphs.
    pub sep: Option<&'a [u8]>,
    pub limit: Option<usize>,
    pub chomp: bool,
    pub ext: crate::value::Encoding,
    pub intl: Option<crate::value::Encoding>,
    pub wide: Option<&'a WideLines>,
}

/// The next line of `io`, and whether it counts for `lineno` / `$.`;
/// `None` at the end of the stream.
#[inline]
pub(super) fn read_line(
    vm: &mut Executor,
    globals: &mut Globals,
    io: Value,
    args: &LineArgs,
) -> Result<Option<(Value, bool)>> {
    let &LineArgs {
        sep,
        limit,
        chomp,
        ext,
        intl,
        wide,
    } = args;
    flush_before_read(vm, globals, io)?;
    if let Some(intl) = reads_in_steps(ext, intl, io.as_io_inner().universal_newline()) {
        return read_line_in_steps(vm, globals, io, (ext, intl), args);
    }
    // The two cheap tests first: the search of the table was 80 to 140
    // instructions of every `gets` on a stream that converts nothing.
    if let Some(sep) = sep
        && !sep.is_empty()
        && reads_through_converter(io, ext, intl)
        && sep.iter().all(|b| XML_ESCAPE_BYTES.contains(b))
        && io_ecopts(globals, io).xml().is_some()
    {
        return read_line_of_chars(vm, globals, io, sep, args);
    }
    if let Some(i) = intl
        && read_converts(ext, intl)
        && io.as_io_inner().char_pending_len() > 0
    {
        return match sep {
            Some(sep) => read_line_of_chars(vm, globals, io, sep, args),
            None => read_pending_rest(vm, globals, io, i, args),
        };
    }
    let line = blocking_io_region(vm, globals, io, libc::POLLIN, |store| {
        getline_with(io, sep, limit, ext, wide, conv_pair(ext, intl), store)
    })?;
    let at_end = line
        .as_deref()
        .is_none_or(|buf| short_line(buf, sep, limit, wide));
    let mut ended = false;
    let piece = match line {
        Some(mut buf) => {
            ended = limit.is_some() && ends_with_sep(&buf, sep, wide);
            let tail = if chomp {
                chomp_line_for(&mut buf, sep, limit, read_converts(ext, intl), wide)
            } else {
                vec![]
            };
            // Converted before the line counts: a conversion error
            // leaves `lineno` / `$.` alone, as in CRuby.
            Some(read_conv(vm, globals, io, buf, &tail, ext, intl)?)
        }
        None => None,
    };
    let line = xml_piece(globals, io, piece, (ext, intl), at_end, limit)?;
    Ok(line.map(|s| (s, line_counts(ended, s.as_rstring_inner().len(), limit))))
}

/// The bytes `xml:` escapes, and those it writes for them (with the zeros
/// of a wide encoding). A separator made of anything else is found in the
/// text as it is read.
const XML_ESCAPE_BYTES: &[u8] = b"\0&<>\"'#;0123456789ABCDEFxampltgquos";

/// [`read_line`] up to the separator `sep` (`args.sep`) over the
/// characters the stream converts to, as CRuby's line reader works on
/// them: for a line that starts with characters `ungetc` left converted,
/// and for a separator the escapes of `xml:` can hold or hide. The
/// separator counts where a character starts, and may lie across the
/// end of what was pushed back. Kept out of line, so the common read
/// path stays small.
#[cold]
#[inline(never)]
fn read_line_of_chars(
    vm: &mut Executor,
    globals: &mut Globals,
    io: Value,
    sep: &[u8],
    args: &LineArgs,
) -> Result<Option<(Value, bool)>> {
    let &LineArgs {
        limit, chomp, ext, ..
    } = args;
    let enc = args.intl.unwrap_or(ext);
    let tagged = |bytes: Vec<u8>| {
        let mut s = Value::string_from_vec(bytes);
        s.as_rstring_inner_mut().set_encoding(enc);
        s
    };
    if limit == Some(0) {
        return Ok(Some((tagged(vec![]), false)));
    }
    let to_read_enc = |bytes: &[u8], from: crate::value::Encoding| {
        let opts = crate::value::transcode::TranscodeOpts::default();
        crate::value::transcode_bytes_with_opts(bytes, from, enc, &opts, &globals.store)
            .unwrap_or_else(|_| bytes.to_vec())
    };
    let newline = to_read_enc(b"\n", crate::value::Encoding::UTF8);
    let cr = to_read_enc(b"\r", crate::value::Encoding::UTF8);
    let paragraph = sep.is_empty();
    // The separator as the stream's bytes are split by it, in the
    // external encoding ([`line_split`]).
    let sep = match args.wide.and_then(|w| w.sep.as_deref()) {
        _ if paragraph => newline.repeat(2),
        Some(wide) => to_read_enc(wide, ext),
        None => to_read_enc(sep, ext),
    };
    if paragraph {
        swallow_newlines(vm, globals, io, &newline)?;
    }
    let mut line = vec![];
    let mut ended = false;
    let mut eof = false;
    while !ended && limit.is_none_or(|l| line.len() < l) {
        let c = read_char(vm, globals, io)?;
        if c.is_nil() {
            eof = true;
            break;
        }
        line.extend_from_slice(c.as_rstring_inner().as_bytes());
        ended = line.ends_with(&sep) && {
            let at = line.len() - sep.len();
            char_boundary_from(enc, &line, at) == at
        };
    }
    if line.is_empty() {
        return Ok(None);
    }
    let counts = line_counts(ended, line.len(), limit);
    if paragraph && !eof {
        swallow_newlines(vm, globals, io, &newline)?;
    }
    if ended && chomp {
        line.truncate(line.len() - sep.len());
        if sep == newline && line.ends_with(&cr) {
            line.truncate(line.len() - cr.len());
        }
    }
    Ok(Some((tagged(line), counts)))
}

/// The internal encoding of a stream that is read through one converter
/// from its start on: what it holds cannot be converted a piece at a time
/// ([`super::encoding::has_read_state`]), or its newlines are converted
/// (`universal`) and are not the bytes `"\r"` and `"\n"`, as those of
/// UTF-16 are not.
#[inline]
pub(super) fn reads_in_steps(
    ext: crate::value::Encoding,
    intl: Option<crate::value::Encoding>,
    universal: bool,
) -> Option<crate::value::Encoding> {
    intl.filter(|&i| {
        i != ext
            && (super::encoding::has_read_state(ext) || universal && !ext.is_ascii_compatible())
    })
}

/// How far [`fill_chars`] reads the stream before it converts.
#[derive(Clone, Copy, PartialEq)]
enum Fill {
    /// Until there is a character: a byte-oriented read after it goes on
    /// where the character ended.
    Char,
    /// Through the next byte that a line feed is written with (or
    /// `"\r"`, when newlines are converted), which ends a line or is part
    /// of another character; from there on as `Char`.
    Line(u8),
    /// To the end of the stream.
    Rest,
}

/// CRuby's `more_char` for a stream [`reads_in_steps`] names: convert
/// some more of it into the stream's pending characters. `false` at the
/// end of the stream, with nothing more to come.
///
/// An error the converter meets behind other characters is raised by
/// the next call, and the call after that reads on behind it.
#[cold]
#[inline(never)]
fn fill_chars(
    vm: &mut Executor,
    globals: &mut Globals,
    mut io: Value,
    (ext, intl): (crate::value::Encoding, crate::value::Encoding),
    mut fill: Fill,
) -> Result<bool> {
    use super::encoding::{IO_XML_READ_CLOSED, stream_converter, stream_error, stream_step};
    loop {
        if io.as_io_inner().read_converter_owes_error() {
            let mut conv = io.as_io_inner_mut().take_read_converter().unwrap();
            conv.take_deferred();
            io.as_io_inner_mut().set_read_converter(conv.clone());
            return Err(stream_error(vm, globals, conv));
        }
        let bytes = blocking_io_region(vm, globals, io, libc::POLLIN, |_store| {
            let io = io.as_io_inner_mut();
            match fill {
                Fill::Char => io.read_buffered(Some(1)),
                Fill::Line(newline) => io.read_to_newline_byte(newline),
                Fill::Rest => io.read_buffered(None),
            }
        })?;
        fill = Fill::Char;
        let at_end = bytes.is_empty();
        let mut conv = match io.as_io_inner_mut().take_read_converter() {
            Some(conv) => conv,
            None => {
                let ecopts = io_ecopts(globals, io);
                // The quotes of `xml: :attr` are around the text even
                // when it is empty, but they are read once.
                if at_end
                    && (!matches!(ecopts.xml(), Some(XmlMode::Attr))
                        || ecopts.flags & IO_XML_READ_CLOSED != 0)
                {
                    return Ok(false);
                }
                let universal = io.as_io_inner().universal_newline();
                match stream_converter(globals, ext, intl, &ecopts, universal) {
                    Ok(conv) => conv,
                    Err(err) => {
                        io.as_io_inner_mut().unget(&bytes)?;
                        return Err(err);
                    }
                }
            }
        };
        let step = stream_step(globals, &mut conv, (!at_end).then_some(&bytes));
        if !step.rest.is_empty() {
            io.as_io_inner_mut().unget(&step.rest)?;
        }
        io.as_io_inner_mut().append_char_pending(&step.out);
        match step.error {
            Some((result, _)) if !step.out.is_empty() => {
                conv.set_deferred(result, Default::default());
                io.as_io_inner_mut().set_read_converter(conv);
                return Ok(true);
            }
            Some(_) => {
                io.as_io_inner_mut().set_read_converter(conv.clone());
                return Err(stream_error(vm, globals, conv));
            }
            None if at_end => {
                // `clear_readconv`: what is appended to the file later is
                // read from the initial state.
                let ecopts = io_ecopts(globals, io);
                if matches!(ecopts.xml(), Some(XmlMode::Attr)) {
                    let flags = ecopts.flags | IO_XML_READ_CLOSED;
                    set_io_ecopts(globals, io, IoEcopts { flags, ..ecopts })?;
                }
                return Ok(!step.out.is_empty());
            }
            None => {
                io.as_io_inner_mut().set_read_converter(conv);
                if !step.out.is_empty() {
                    return Ok(true);
                }
            }
        }
    }
}

/// [`read_line`] for a stream [`reads_in_steps`] names, over the
/// characters it converts to.
#[cold]
#[inline(never)]
fn read_line_in_steps(
    vm: &mut Executor,
    globals: &mut Globals,
    mut io: Value,
    encs: (crate::value::Encoding, crate::value::Encoding),
    args: &LineArgs,
) -> Result<Option<(Value, bool)>> {
    let &LineArgs { limit, chomp, .. } = args;
    let enc = encs.1;
    let tagged = |bytes: Vec<u8>| {
        let mut s = Value::string_from_vec(bytes);
        s.as_rstring_inner_mut().set_encoding(enc);
        s
    };
    if limit == Some(0) {
        return Ok(Some((tagged(vec![]), false)));
    }
    let newline = ascii_in(b"\n", enc, &globals.store);
    let cr = ascii_in(b"\r", enc, &globals.store);
    let paragraph = args.sep == Some(b"".as_slice());
    let sep = if paragraph {
        Some(newline.repeat(2))
    } else {
        args.sep.map(<[u8]>::to_vec)
    };
    if paragraph {
        swallow_newlines(vm, globals, io, &newline)?;
    }
    let mut line = vec![];
    // Up to where `line` has been looked through.
    let mut at = 0;
    let mut ended = false;
    let mut eof = false;
    // A line that ends with a line feed is converted whole. When the
    // byte `"\n"` did not end it, the end can be a few bytes away (the
    // zeros of a little-endian line feed): those are read one by one.
    let (whole, by_lines) = match &sep {
        None => (limit.is_none(), false),
        Some(sep) => (false, limit.is_none() && sep.ends_with(&newline)),
    };
    let mut near = 0;
    loop {
        let text = io.as_io_inner_mut().take_char_pending(None);
        if text.is_empty() {
            let fill = if whole {
                Fill::Rest
            } else if by_lines && near == 0 {
                near = 4;
                // The byte that is not a zero: 0x25 in IBM037.
                let newline = ascii_in(b"\n", encs.0, &globals.store);
                Fill::Line(newline.into_iter().rfind(|&b| b != 0).unwrap_or(b'\n'))
            } else {
                near = near.max(1) - 1;
                Fill::Char
            };
            if !fill_chars(vm, globals, io, encs, fill)? {
                eof = true;
                break;
            }
            continue;
        }
        line.extend_from_slice(&text);
        if sep.is_none() && limit.is_none() {
            at = line.len();
            continue;
        }
        while !ended && at < line.len() && limit.is_none_or(|l| at < l) {
            at += char_width_at(enc, &line[at..]);
            ended = sep.as_ref().is_some_and(|sep| {
                line[..at].ends_with(sep) && {
                    let start = at - sep.len();
                    char_boundary_from(enc, &line, start) == start
                }
            });
        }
        if ended || limit.is_some_and(|l| at >= l) {
            break;
        }
    }
    io.as_io_inner_mut().restore_char_pending(&line[at..]);
    line.truncate(at);
    if line.is_empty() {
        return Ok(None);
    }
    let counts = line_counts(ended, line.len(), limit);
    if paragraph && !eof {
        swallow_newlines(vm, globals, io, &newline)?;
    }
    if ended && chomp {
        let sep = sep.unwrap();
        line.truncate(line.len() - sep.len());
        if sep == newline && line.ends_with(&cr) {
            line.truncate(line.len() - cr.len());
        }
    }
    Ok(Some((tagged(line), counts)))
}

/// The rest of a stream [`reads_in_steps`] names, converted, for an
/// unsized `IO#read`; an error comes with what was read ahead of it.
#[cold]
#[inline(never)]
fn read_rest_in_steps(
    vm: &mut Executor,
    globals: &mut Globals,
    mut io: Value,
    encs: (crate::value::Encoding, crate::value::Encoding),
) -> (RStringInner, Result<()>) {
    let mut text = vec![];
    let res = loop {
        text.extend(io.as_io_inner_mut().take_char_pending(None));
        match fill_chars(vm, globals, io, encs, Fill::Rest) {
            Ok(true) => {}
            Ok(false) => break Ok(()),
            Err(err) => break Err(err),
        }
    };
    (RStringInner::from_encoding(&text, encs.1), res)
}

/// ASCII text in `enc`.
fn ascii_in(text: &[u8], enc: crate::value::Encoding, store: &Store) -> Vec<u8> {
    use crate::value::Encoding as E;
    if enc.is_ascii_compatible() {
        return text.to_vec();
    }
    let opts = crate::value::transcode::TranscodeOpts::default();
    crate::value::transcode_bytes_with_opts(text, E::UTF8, enc, &opts, store)
        .unwrap_or_else(|_| text.to_vec())
}

/// CRuby's `swallow`: skip the line feeds (`newline`) `io` is at.
fn swallow_newlines(
    vm: &mut Executor,
    globals: &mut Globals,
    mut io: Value,
    newline: &[u8],
) -> Result<()> {
    loop {
        let c = read_char(vm, globals, io)?;
        if c.is_nil() {
            return Ok(());
        }
        let c = c.as_rstring_inner();
        if c.as_bytes() != newline {
            io.as_io_inner_mut().restore_char_pending(c.as_bytes());
            return Ok(());
        }
    }
}

/// [`read_line`] without a separator on a stream converting to the
/// internal encoding `intl`, with characters `ungetc` left converted: they
/// are the start of what is read, up to the limit rounded up to a whole
/// character.
#[cold]
#[inline(never)]
fn read_pending_rest(
    vm: &mut Executor,
    globals: &mut Globals,
    mut io: Value,
    intl: crate::value::Encoding,
    args: &LineArgs,
) -> Result<Option<(Value, bool)>> {
    let &LineArgs {
        limit, ext, wide, ..
    } = args;
    let mut line = io.as_io_inner_mut().take_char_pending(None);
    if let Some(limit) = limit
        && limit <= line.len()
    {
        let rest = line.split_off(char_boundary_from(intl, &line, limit));
        io.as_io_inner_mut().restore_char_pending(&rest);
    } else {
        let more = limit.map(|l| l - line.len());
        let conv = Some((ext, intl));
        let raw = match blocking_io_region(vm, globals, io, libc::POLLIN, |store| {
            getline_with(io, None, more, ext, wide, conv, store)
        }) {
            Ok(raw) => raw,
            Err(err) => {
                io.as_io_inner_mut().restore_char_pending(&line);
                return Err(err);
            }
        };
        let at_end = raw
            .as_deref()
            .is_none_or(|raw| short_line(raw, None, more, wide));
        let piece = match raw {
            Some(raw) => Some(read_conv(vm, globals, io, raw, &[], ext, Some(intl))?),
            None => None,
        };
        if let Some(piece) = xml_piece(globals, io, piece, (ext, Some(intl)), at_end, more)? {
            line.extend_from_slice(piece.as_rstring_inner().as_bytes());
        }
    }
    let counts = line_counts(false, line.len(), limit);
    let mut s = Value::string_from_vec(line);
    s.as_rstring_inner_mut().set_encoding(intl);
    Ok(Some((s, counts)))
}

/// The first character boundary at or after byte `at` of `bytes` in
/// `enc` (at most `bytes.len()`): a line limit cuts whole characters.
fn char_boundary_from(enc: crate::value::Encoding, bytes: &[u8], at: usize) -> usize {
    let mut pos = 0;
    while pos < at && pos < bytes.len() {
        pos += char_width_at(enc, &bytes[pos..]);
    }
    pos.min(bytes.len())
}

/// The width of the character at the start of `bytes` in `enc`: a whole
/// character, or one byte of an invalid sequence (`rb_enc_precise_mbclen`
/// as `IO#getc` uses it).
fn char_width_at(enc: crate::value::Encoding, bytes: &[u8]) -> usize {
    if bytes[0] < 0x80 && enc.is_ascii_compatible() {
        return 1;
    }
    match precise_mbclen(enc, bytes, 0) {
        PreciseLen::Char(n) => n.clamp(1, bytes.len()),
        _ => 1,
    }
}

///
/// ### IO#gets
///
/// - gets(rs = $/, limit = nil, chomp: false) -> String | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/gets.html]
#[monoruby_builtin]
fn gets(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
    arg1: Option<Value>,
    #[kw] chomp: Option<Value>,
    #[kw_rest] _kw_rest: Option<Value>,
) -> Result<Value> {
    gets_inner(vm, globals, lfp.self_val(), arg0, arg1, chomp)
}

///
/// ### IO#readline
///
/// - readline(rs = $/, limit = nil, chomp: false) -> String
///
/// Like `#gets`, but raises `EOFError` at end of file. Implemented
/// natively (not as a Ruby wrapper over `#gets`) so `$_` is assigned in
/// the *caller's* frame, like CRuby's C implementation.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/readline.html]
#[monoruby_builtin]
fn readline(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
    arg1: Option<Value>,
    #[kw] chomp: Option<Value>,
    #[kw_rest] _kw_rest: Option<Value>,
) -> Result<Value> {
    let line = gets_inner(vm, globals, lfp.self_val(), arg0, arg1, chomp)?;
    if line.is_nil() {
        return Err(MonorubyErr::eoferr(&globals.store, "end of file reached"));
    }
    Ok(line)
}

///
/// ### IO#isatty
///
/// - isatty -> bool
/// - tty? -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/isatty.html]
#[monoruby_builtin]
fn isatty(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    ensure_io_open(lfp.self_val())?;
    Ok(Value::bool(lfp.self_val().as_io_inner_mut().isatty()))
}

/// Close `io` unless it is closed already, letting go of the fibers that
/// wait on it, and answer the child of a popen stream, not waited for yet.
///
/// A flush that fails still closes the stream and is raised afterwards, as
/// `fptr_finalize_flush` does. One that is interrupted (`Thread#raise`, a
/// trap that raises) leaves it open, with what it holds.
fn close_stream(vm: &mut Executor, globals: &mut Globals, mut io: Value) -> Result<Option<u32>> {
    if io.as_io_inner().is_closed() {
        return Ok(None);
    }
    if let Some(stream) = write_side_owner(globals, io) {
        close_popen_write(vm, globals, stream)?;
        return Ok(None);
    }
    let failed = flush_for_close(vm, globals, io)?;
    if io.as_io_inner().is_closed() {
        // Closed by another thread or fiber while this one waited.
        return Ok(None);
    }
    let (child, kind) = io.as_io_inner_mut().close_detaching(&globals.store)?;
    if let IoKind::Popen(_) = &kind {
        close_write_side_io(globals, io);
    }
    let interrupted = interrupt_fiber_waits(vm, globals, io, ANY_EVENT);
    drop(kind);
    interrupted?;
    match failed {
        Some(err) => Err(err),
        None => Ok(child),
    }
}

/// Close the write side of `io`, a duplex `popen` stream.
fn close_popen_write(vm: &mut Executor, globals: &mut Globals, mut io: Value) -> Result<()> {
    let failed = flush_for_close(vm, globals, io)?;
    let writer = io.as_io_inner_mut().popen_close_write();
    close_write_side_io(globals, io);
    let interrupted = interrupt_fiber_waits(vm, globals, io, 4);
    drop(writer);
    interrupted?;
    failed.map_or(Ok(()), Err)
}

/// Write out what `io` still holds, before it is closed, waiting for room
/// as `IO#write` does. The answer is the `Errno::*` of a write that failed,
/// the rest of the buffer then being given up; what interrupts the wait is
/// the `Err`.
fn flush_for_close(
    vm: &mut Executor,
    globals: &mut Globals,
    mut io: Value,
) -> Result<Option<MonorubyErr>> {
    if !io.as_io_inner().is_writable() {
        return Ok(None);
    }
    io.as_io_inner_mut().end_write_conversion();
    if !io.as_io_inner_mut().owes_write() {
        return Ok(None);
    }
    flush_region(vm, globals, io, |store| {
        let inner = io.as_io_inner_mut();
        match inner.flush_on_close(store) {
            Ok(()) => Ok(None),
            Err(err) if err.is_signal_interrupt() || err.is_would_block_interrupt() => Err(err),
            Err(err) => {
                inner.discard_write();
                Ok(Some(err))
            }
        }
    })
}

///
/// ### IO#close
///
/// - close -> nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/close.html]
#[monoruby_builtin]
fn close(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // CRuby's `IO#close` is idempotent — closing an already-closed
    // stream is a no-op that returns nil (no IOError). A stream that was
    // never initialized is not a closed one, though.
    lfp.self_val().as_io_inner().check_initialized()?;
    close_and_wait(vm, globals, lfp.self_val())?;
    Ok(Value::nil())
}

/// [`close_stream`], and wait for the child of a `popen` stream, whose
/// status is `$?` then.
fn close_and_wait(vm: &mut Executor, globals: &mut Globals, io: Value) -> Result<()> {
    // The child is reaped outside the GVL: the wait runs as long as the
    // child does, and holding the GVL across it stops every other Ruby
    // thread for that long.
    if let Some(pid) = close_stream(vm, globals, io)?
        && let Some((_, status_obj)) = crate::builtins::process::wait_popen_child(vm, globals, pid)?
    {
        crate::scheduler::set_last_status(vm, status_obj);
    }
    Ok(())
}

///
/// ### IO#closed?
///
/// ### IO#close_write
#[monoruby_builtin]
fn close_write(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let io = self_.as_io_inner();
    match io.kind() {
        IoKind::Popen(_) if io.is_duplex_pipe() => close_popen_write(vm, globals, self_)?,
        // The one side a `popen` stream has, whichever it is, is all of
        // the stream (CRuby's `FMODE_DUPLEX`).
        IoKind::Popen(_) => close_and_wait(vm, globals, self_)?,
        // CRuby: no-op on an already-closed stream.
        IoKind::Closed(..) => {}
        // CRuby: a stream that is not readable (nothing left once the
        // write side goes) is simply closed; only a readable non-duplex
        // stream refuses.
        _ if io.is_readable() => {
            return Err(MonorubyErr::ioerr("closing non-duplex IO for writing"));
        }
        _ => {
            io.check_initialized()?;
            close_stream(vm, globals, self_)?;
        }
    }
    Ok(Value::nil())
}

/// ### IO#close_read
#[monoruby_builtin]
fn close_read(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let mut self_ = lfp.self_val();
    let io = self_.as_io_inner_mut();
    match io.kind() {
        IoKind::Popen(_) if !io.is_duplex_pipe() => close_and_wait(vm, globals, self_)?,
        IoKind::Popen(_) => {
            let reader = io.popen_close_read();
            // The stream is the write side itself from here on.
            close_write_side_io(globals, self_);
            let interrupted = interrupt_fiber_waits(vm, globals, self_, 1);
            drop(reader);
            interrupted?;
        }
        // CRuby: no-op on an already-closed stream.
        IoKind::Closed(..) => {}
        // CRuby: a stream that is not writable is simply closed; only a
        // writable non-duplex stream refuses.
        _ if io.is_writable() => {
            return Err(MonorubyErr::ioerr("closing non-duplex IO for reading"));
        }
        _ => {
            io.check_initialized()?;
            close_stream(vm, globals, self_)?;
        }
    }
    Ok(Value::nil())
}

/// - closed? -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/closed=3f.html]
#[monoruby_builtin]
fn closed_(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let io = self_.as_io_inner();
    io.check_initialized()?;
    Ok(Value::bool(io.is_closed()))
}

///
/// ### IO#sync
///
/// - sync -> bool
///
/// True when every write reaches the fd before returning. Defaults to
/// true only for the process's stderr, as in CRuby. A TTY writes through
/// regardless (CRuby's `FMODE_TTY`), which `#sync` does not report.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/sync.html]
#[monoruby_builtin]
fn io_sync(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    ensure_io_open(lfp.self_val())?;
    Ok(Value::bool(lfp.self_val().as_io_inner().sync()))
}

///
/// ### IO#sync=
///
/// - sync=(bool) -> bool
///
/// Changes the policy for *subsequent* writes; anything already buffered
/// stays buffered until the next flush, matching CRuby.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/sync=3d.html]
#[monoruby_builtin]
fn assign_sync(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    ensure_io_open(lfp.self_val())?;
    let sync = arg0.as_bool();
    lfp.self_val().as_io_inner_mut().set_sync(sync);
    Ok(arg0)
}

///
/// ### IO#seek
///
/// - seek(offset, whence = IO::SEEK_SET) -> 0
///
/// `whence` may be an Integer (`IO::SEEK_SET` = 0, `IO::SEEK_CUR` = 1,
/// `IO::SEEK_END` = 2) or one of the symbols `:SET`, `:CUR`, `:END`
/// (also `:START` / `:BEGIN` for 0).
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/seek.html]
#[monoruby_builtin]
fn seek(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    ensure_io_open(lfp.self_val())?;
    let offset = arg0.num2long(vm, globals)?;
    let whence = parse_whence(vm, globals, arg1)?;
    let mut self_ = lfp.self_val();
    flush_buffered(vm, globals, self_)?;
    self_.as_io_inner_mut().clear_pushback();
    self_
        .as_io_inner_mut()
        .seek_for(offset, whence, &globals.store, "rb_io_seek")?;
    Ok(Value::integer(0))
}

///
/// ### IO#read
///
/// - read(length = nil, outbuf = "") -> String | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/read.html
///
/// ### IO#inspect
///
/// - inspect -> String
///
/// `#<CLASS:DESCRIPTOR>`, with the receiver's own class: a stream over a
/// bare descriptor inspects as `#<IO:<STDOUT>>`, a `File` as
/// `#<File:/path>`. Defined here rather than inherited from `Kernel` so
/// that `IO.instance_method(:inspect).owner` is `IO`, as CRuby's is.
/// `IO#to_s` is deliberately *not* aliased to it — CRuby leaves `to_s`
/// to `Kernel`, so it still renders the address form.
///
#[monoruby_builtin]
fn io_inspect(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let name = globals.store.get_class_name(self_.class());
    // `rb_io_inspect`: with no `rb_io_t` there is nothing to describe,
    // and the object prints as any other does (`rb_any_to_s`).
    if self_.as_io_inner().is_uninit() {
        return Ok(Value::string_sprintf(format!(
            "#<{name}:0x{:016x}>",
            self_.id()
        )));
    }
    Ok(Value::string_sprintf(format!(
        "#<{name}:{}>",
        self_.as_io_inner().kind().descriptor()
    )))
}

#[monoruby_builtin]
fn read(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
    arg1: Option<Value>,
) -> Result<Value> {
    let length = match arg0 {
        Some(v) => {
            if v.is_nil() {
                None
            } else {
                let length = v.num2long(vm, globals)?;
                if length < 0 {
                    return Err(MonorubyErr::argumenterr(format!(
                        "negative length {length} given"
                    )));
                }
                Some(length as usize)
            }
        }
        None => None,
    };
    // Output buffer: its content is replaced with the read bytes, and it
    // becomes the return value. Frozen buffers raise even when there is
    // nothing to read (CRuby checks before reading).
    let outbuf = match arg1 {
        // A #to_str-convertible object: the converted String becomes
        // the buffer (and the return value).
        Some(v) if !v.is_nil() => Some(v.coerce_to_rstring(vm, globals)?.as_val()),
        _ => None,
    };
    if length.is_none()
        && !lfp.self_val().as_io_inner().is_closed()
        && let encs = io_encodings(globals, lfp.self_val())
        && let universal = lfp.self_val().as_io_inner().universal_newline()
        && let Some(intl) = reads_in_steps(encs.0, encs.1, universal)
    {
        return vm.with_temp_scope(|vm| {
            if let Some(mut b) = outbuf {
                vm.temp_push(b);
                b.ensure_string_mutable(vm, globals)?;
            }
            let (text, res) = read_rest_in_steps(vm, globals, lfp.self_val(), (encs.0, intl));
            match outbuf {
                Some(mut out) => {
                    if res.is_ok() || !text.is_empty() {
                        out.replace_with_inner(text);
                    }
                    res.map(|_| out)
                }
                None => res.map(|_| Value::string_from_inner(text)),
            }
        });
    }
    // A String `to_str` made is referenced only by `outbuf`, while the
    // chilled-String warning can write to a Ruby `$stderr` and the read
    // can park the thread (letting another thread collect) or run signal
    // handlers: keep it on the temp stack until the read is done.
    let buf = vm.with_temp_scope(|vm| {
        if let Some(mut b) = outbuf {
            vm.temp_push(b);
            b.ensure_string_mutable(vm, globals)?;
        }
        // A sized read is byte oriented: refused while `ungetc` left
        // converted characters pending (`rb_io_check_byte_readable`).
        if length.is_some() && !lfp.self_val().as_io_inner().is_closed() {
            lfp.self_val().as_io_inner().check_byte_readable()?;
        }
        if length == Some(0) {
            // `read(0)` never blocks and returns "" (CRuby) — entering the
            // blocking region would park on POLLIN waiting for data that a
            // zero-length read must not consume (the net-http fixture calls
            // `client.read(0)` for `Content-Length: 0` requests).
            lfp.self_val().as_io_inner().ensure_readable()?;
            flush_before_read(vm, globals, lfp.self_val())?;
            Ok(Vec::new())
        } else {
            blocking_io_region(vm, globals, lfp.self_val(), libc::POLLIN, |_store| {
                lfp.self_val().as_io_inner_mut().read(length)
            })
        }
    })?;
    // `read_all` goes through the read converter, so its newline
    // decorator; a sized read (`io_fread`) takes the bytes as they are.
    // Characters `ungetc` pushed back are already converted: they go in
    // front of what the rest converts to.
    let pending = if length.is_none() {
        lfp.self_val().as_io_inner_mut().take_char_pending(None)
    } else {
        vec![]
    };
    let buf = if length.is_none() && lfp.self_val().as_io_inner().universal_newline() {
        crate::value::rvalue::io::universal_newline_bytes(buf)
    } else {
        buf
    };
    let eof_nil = buf.is_empty() && length.is_some() && length != Some(0);
    match outbuf {
        Some(mut out) => {
            if length.is_some() {
                // Sized read: raw bytes; the buffer keeps its own encoding.
                let enc = out.as_rstring_inner().encoding();
                *out.as_rstring_inner_mut() = RStringInner::from_encoding(&buf, enc);
            } else {
                // Unsized read: the buffer takes the transcoded content
                // and its encoding (like the no-buffer return value).
                let (ext, intl) = io_encodings(globals, lfp.self_val());
                let tagged = match read_conv_keeping(vm, globals, lfp.self_val(), buf, &[], ext, intl) {
                    Ok(s) => s,
                    Err(e) => {
                        let (err, done) = *e;
                        // What was converted ahead of the error is left
                        // in the buffer.
                        if let Some(done) = done {
                            let done = prepend_pending(done, &pending);
                            out.replace_with_inner((*done.as_rstring_inner()).clone());
                        }
                        return Err(err);
                    }
                };
                let tagged = xml_piece(globals, lfp.self_val(), Some(tagged), (ext, intl), true, None)?
                    .unwrap_or(tagged);
                let tagged = prepend_pending(tagged, &pending);
                out.replace_with_inner((*tagged.as_rstring_inner()).clone());
            }
            if eof_nil { Ok(Value::nil()) } else { Ok(out) }
        }
        None => {
            if eof_nil {
                return Ok(Value::nil());
            }
            let self_ = lfp.self_val();
            let mut s = tagged_read_string(vm, globals, self_, buf, length.is_some())?;
            if length.is_none() {
                let encs = io_encodings(globals, self_);
                s = xml_piece(globals, self_, Some(s), encs, true, None)?.unwrap_or(s);
            }
            Ok(prepend_pending(s, &pending))
        }
    }
}

/// Put the characters `ungetc` left converted (`pending`, already in the
/// string's encoding) in front of what a read converted.
fn prepend_pending(mut s: Value, pending: &[u8]) -> Value {
    if !pending.is_empty() {
        let inner = s.as_rstring_inner_mut();
        let enc = inner.encoding();
        let mut bytes = pending.to_vec();
        bytes.extend_from_slice(inner.as_bytes());
        *inner = RStringInner::from_encoding(&bytes, enc);
    }
    s
}

///
/// ### IO.read
///
/// - read(path) -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/s/read.html]
#[monoruby_builtin]
fn io_class_read(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    // Keep the path as raw bytes: an errno message must quote the path
    // exactly as given, even when it is not valid UTF-8.
    let filename = FilePath::new(&*lfp.arg(0).coerce_to_path_rstring(vm, globals)?);

    // The options come in as keywords (`mode:`, `encoding:`, …), which
    // `open_kw_hash` folds back into one Hash: a fresh one, held only by
    // a Rust local, while reading the options can warn (`Warning.warn`
    // runs Ruby). Root it on the temp stack for the whole read.
    // The keywords follow the path, `length` and `offset` slots.
    let kws: [Option<Value>; super::file::OPEN_KW.len()] =
        std::array::from_fn(|i| lfp.try_arg(3 + i));
    let rest = lfp.try_arg(3 + super::file::OPEN_KW.len());
    let opts = super::file::open_kw_hash(vm, globals, &kws, rest)?;
    let len = vm.temp_len();
    if let Some(h) = opts {
        vm.temp_push(h);
    }
    let res = io_class_read_with(
        vm,
        globals,
        lfp.try_arg(1),
        lfp.try_arg(2),
        filename,
        opts.map(|h| h.as_hash()),
    );
    vm.temp_clear(len);
    res
}

/// [`io_class_read`] once the path and the options Hash are in hand.
fn io_class_read_with(
    vm: &mut Executor,
    globals: &mut Globals,
    arg1: Option<Value>,
    arg2: Option<Value>,
    filename: FilePath,
    opts: Option<crate::value::Hashmap>,
) -> Result<Value> {
    use std::io::{Seek, SeekFrom};
    // CRuby validates the offset before the length, so
    // `IO.read(path, -1, -1)` reports the offset.
    // offset = arg2 (Integer); nil / absent => 0.
    let offset = match arg2 {
        Some(v) if v.try_fixnum().is_some() => {
            let n = v.try_fixnum().unwrap();
            if n < 0 {
                return Err(MonorubyErr::argumenterr(format!("negative offset {n} given")));
            }
            n as u64
        }
        _ => 0,
    };
    // length = arg1 (Integer); nil / Hash / absent => whole file.
    let length = match arg1 {
        Some(v) if v.try_fixnum().is_some() => {
            let n = v.try_fixnum().unwrap();
            if n < 0 {
                return Err(MonorubyErr::argumenterr(format!("negative length {n} given")));
            }
            Some(n as usize)
        }
        _ => None,
    };

    let (mode, ext_obj, int_obj, bom) = class_read_opts(vm, globals, opts)?;
    let binmode = mode.split(':').next().unwrap_or("").contains('b');
    let ecopts = class_read_ecopts(vm, globals, opts)?;
    let universal = class_reads_universal_newline(vm, globals, &mode, opts)?;
    // A write/append-only mode can't be used for reading.
    reject_unreadable_mode(vm, globals, &filename, &mode)?;

    let mut file = open_path(vm, globals, &filename, libc::O_RDONLY)?;
    if offset > 0 {
        file.seek(SeekFrom::Start(offset)).map_err(|err| {
            MonorubyErr::errno_with_path(&globals.store, &err, "rb_io_seek", &filename)
        })?;
    }

    // A `BOM|` encoding: the mark is taken off the head of the stream
    // before anything is read from it — a sized read starts after it, as
    // on a stream opened that way.
    let (mut ext_obj, mut int_obj) = (ext_obj, int_obj);
    let mut buf = Vec::new();
    if let Some(names) = bom {
        read_onto(vm, globals, &mut file, &filename, Some(4), &mut buf)?;
        let mark = bom_at(&buf).map(|(len, name)| {
            buf.drain(..len);
            name
        });
        let detected = mark.and_then(|name| enc_by_name(globals, name));
        (ext_obj, int_obj) = class_read_bom_encs(globals, names, detected);
        class_read_check_binmode(globals, ext_obj, int_obj, binmode)?;
    }

    if let Some(n) = length {
        let n = n as usize;
        let left = n.saturating_sub(buf.len()) as u64;
        read_onto(vm, globals, &mut file, &filename, Some(left), &mut buf)?;
        buf.truncate(n);
        if buf.is_empty() && n > 0 {
            return Ok(Value::nil());
        }
        // A sized read is always ASCII-8BIT.
        let mut s = Value::string_from_vec(buf);
        s.as_rstring_inner_mut()
            .set_encoding(crate::value::Encoding::Ascii8);
        return Ok(s);
    }

    read_onto(vm, globals, &mut file, &filename, None, &mut buf)?;

    use crate::value::Encoding as E;
    let ext = match ext_obj {
        Some(o) => enc_obj_to_enum(globals, o).unwrap_or(E::UTF8),
        None => {
            let de = enc_default_external_obj(globals);
            enc_obj_to_enum(globals, de).unwrap_or(E::UTF8)
        }
    };
    // An unset internal encoding is `Encoding.default_internal`, as for
    // any stream opened for reading.
    let intl = int_obj
        .or_else(|| enc_default_internal_obj(globals))
        .and_then(|o| enc_obj_to_enum(globals, o))
        .filter(|_| !matches!(ext, E::Ascii8));
    // The newlines of a source that is not ASCII-compatible are only
    // seen once it is converted (#3049).
    let newlines_after = universal && read_converts(ext, intl) && !ext.is_ascii_compatible();
    if universal && !newlines_after {
        buf = crate::value::rvalue::io::universal_newline_bytes(buf);
    }
    let mut topts = super::encoding::io_transcode_opts(&globals.store, &ecopts);
    topts.universal_newline = newlines_after;
    let (out, final_enc) = match intl {
        converts
            if let to = converts.unwrap_or(ext)
                && (to != ext || universal)
                && let Some(mode) = ecopts.xml() =>
        {
            let mut out =
                super::encoding::read_with_xml(vm, globals, &buf, (ext, to), mode, &topts)?;
            if matches!(mode, XmlMode::Attr) {
                let quote = super::encoding::xml_quote(&globals.store, to);
                out.splice(0..0, quote.iter().copied());
                out.extend_from_slice(&quote);
            }
            (out, to)
        }
        Some(i) if i != ext => match convert_read_bytes(globals, &buf, &[], ext, i, &topts) {
            Ok(b) => (b, i),
            Err(e) => return Err(e.0),
        },
        _ => (buf, ext),
    };
    let mut s = Value::string_from_vec(out);
    s.as_rstring_inner_mut().set_encoding(final_enc);
    Ok(s)
}

///
/// ### IO.readlines
///
/// - readlines(path, [NOT SUPPORTED] sep = $/, [NOT SUPPORTED] limit = nil) -> [String]
///
/// Reads the entire file at `path` as a list of lines. Trailing arguments
/// that are Hashes (CRuby option / keyword forms like `chomp: true`) are
/// accepted but currently ignored.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/s/readlines.html]
#[monoruby_builtin]
fn io_class_readlines(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
    arg2: Option<Value>,
    #[kw_rest] kw_rest: Option<Value>,
) -> Result<Value> {
    let path = FilePath::new(&*arg0.coerce_to_path_rstring(vm, globals)?);
    let ary = Value::array_empty();
    vm.with_temp_scope(|vm| {
        // Root the result lines across the per-line allocations.
        vm.temp_push(ary);
        // Read through the getline machinery, as `IO.foreach`: each line
        // that counts is `$.` (#2263). No Ruby code runs between two
        // lines, so `$.` is set once at the end.
        let mut lineno = 0i64;
        let result = class_each_line(
            vm,
            globals,
            arg1,
            arg2,
            kw_rest,
            path,
            "readlines",
            |_, _, line, counts| {
                if counts {
                    lineno += 1;
                }
                ary.as_array().push(line);
                Ok(())
            },
        );
        if lineno > 0 {
            globals.set_lineno(Value::integer(lineno));
        }
        result.map(|_| ary)
    })
}

/// The line loop of `IO.readlines` and `IO.foreach`: open `path` with
/// the options in `lfp` (`class_getline_args`), and hand each line to
/// `on_line` with whether it counts for `$.` (a line the limit cut does
/// not). The file is closed when the loop ends, by error or not; `name`
/// is the method named in the limit error.
fn class_each_line(
    vm: &mut Executor,
    globals: &mut Globals,
    sep_arg: Option<Value>,
    limit_arg: Option<Value>,
    opts: Option<Value>,
    path: FilePath,
    name: &str,
    mut on_line: impl FnMut(&mut Executor, &mut Globals, Value, bool) -> Result<()>,
) -> Result<()> {
    let (mut sep, limit, chomp, (mode, ext_obj, int_obj, bom), ecopts, sep_src) =
        class_getline_args(vm, globals, sep_arg, limit_arg, opts)?;
    let universal =
        class_reads_universal_newline(vm, globals, &mode, opts.and_then(|v| v.try_hash_ty()))?;
    if limit == Some(0) {
        return Err(MonorubyErr::argumenterr(format!(
            "invalid limit: 0 for {name}"
        )));
    }
    reject_unreadable_mode(vm, globals, &path, &mode)?;
    let file = open_path(vm, globals, &path, libc::O_RDONLY)?;
    let mut io_val = Value::new_file(file, path.display(), Some(path.raw()), true, false);
    set_io_ecopts(globals, io_val, ecopts)?;
    // A `BOM|` encoding: the mark at the head of the stream is taken off
    // and names the external encoding (#2217). The fresh IO is rooted
    // while that read runs, and closed when the pair it settles on turns
    // out to be one a text-mode read cannot take.
    let (ext_obj, int_obj) = if let Some(names) = bom {
        let binmode = mode.split(':').next().unwrap_or("").contains('b');
        let settled = vm.with_temp_scope(|vm| {
            vm.temp_push(io_val);
            let detected = consume_bom(vm, globals, io_val)?;
            let (ext, int) = class_read_bom_encs(globals, names, detected);
            class_read_check_binmode(globals, ext, int, binmode)?;
            Ok((ext, int))
        });
        match settled {
            Ok(pair) => pair,
            Err(e) => {
                let _ = io_val.as_io_inner_mut().close(&globals.store);
                return Err(e);
            }
        }
    } else {
        (ext_obj, int_obj)
    };
    if universal {
        io_val.as_io_inner_mut().set_universal_newline(true);
    }
    let (ext, intl) = resolve_encs(globals, ext_obj, int_obj);
    let wide = match line_split(globals, &mut sep, sep_src, ext, intl, universal) {
        Ok(wide) => wide,
        Err(e) => {
            let _ = io_val.as_io_inner_mut().close(&globals.store);
            return Err(e);
        }
    };
    if read_converts(ext, intl) {
        // The stream can hold characters it has converted already, and
        // is read a character at a time behind a paragraph.
        if ext_obj.is_some() {
            io_val
                .as_io_inner_mut()
                .set_ext_enc(ExtEnc::Fixed, ext_obj);
        }
        let int = int_obj.or_else(|| enc_default_internal_obj(globals));
        io_val.as_io_inner_mut().set_int_enc(int);
    }
    let args = LineArgs {
        sep: sep.as_deref(),
        limit,
        chomp,
        ext,
        intl,
        wide: wide.as_ref(),
    };
    vm.with_temp_scope(|vm| {
        // Root the transient File IO across the per-line work below.
        vm.temp_push(io_val);
        let result = (|| {
            while let Some((line, counts)) = read_line(vm, globals, io_val, &args)? {
                on_line(vm, globals, line, counts)?;
            }
            Ok(())
        })();
        // Close the fd now — leaving it to GC lets descriptors pile up.
        let _ = io_val.as_io_inner_mut().close(&globals.store);
        result
    })
}

/// A write/append-only open mode can't be read from. CRuby still *opens*
/// the file with that mode first — truncating it for "w", creating it if
/// absent — before raising, so replicate the side effect and then fail.
fn reject_unreadable_mode(
    vm: &mut Executor,
    globals: &mut Globals,
    path: &FilePath,
    mode: &str,
) -> Result<()> {
    let base = mode.split(':').next().unwrap_or("").replace('b', "");
    let flag = match base.as_str() {
        "w" => libc::O_TRUNC,
        "a" => libc::O_APPEND,
        _ => return Ok(()),
    };
    let oflags = libc::O_WRONLY | libc::O_CREAT | flag;
    // An open error is moot; the read error wins.
    let _ = super::file::try_sysopen(vm, globals, &path.raw().0, oflags, 0o666)?;
    Err(MonorubyErr::ioerr("not opened for reading"))
}

/// Parse `(sep, limit, chomp, open-options)` for `IO.foreach` /
/// `IO.readlines`.
///
/// Positional `sep` / `limit` sit in arg slots 1..3 with the same rules
/// as `IO#gets` — so a *positional* options Hash lands in the sep/limit
/// coercions and raises TypeError, like CRuby. Keywords arrive as the
/// `**kwrest` Hash in slot 3 (registration `&[], kw_rest = true`), which
/// keeps them distinguishable from a positional Hash, tolerates unknown
/// keys, and feeds `class_read_opts` directly (`chomp:` plus the open
/// options `mode:` / `encoding:` / …).
fn class_getline_args(
    vm: &mut Executor,
    globals: &mut Globals,
    arg1: Option<Value>,
    arg2: Option<Value>,
    arg3: Option<Value>,
) -> Result<(
    Option<Vec<u8>>,
    Option<usize>,
    bool,
    (String, Option<Value>, Option<Value>, Option<EncNames>),
    IoEcopts,
    SepSrc,
)> {
    let opts = arg3.and_then(|v| v.try_hash_ty());
    let mut chomp = false;
    if let Some(h) = &opts
        && let Some(c) = h.get(Value::symbol(IdentId::get_id("chomp")), vm, globals)?
    {
        chomp = c.as_bool();
    }
    let (sep, limit_arg, src) = getline_sep_args(vm, globals, arg1, arg2)?;
    let limit = getline_limit(vm, globals, limit_arg)?;
    let open = class_read_opts(vm, globals, opts)?;
    let ecopts = class_read_ecopts(vm, globals, opts)?;
    Ok((sep, limit, chomp, open, ecopts, src))
}

///
/// ### IO.foreach
///
/// - foreach(path, sep = "\n") {|line| ... } -> nil
/// - foreach(path, sep = "\n") -> Enumerator
///
/// Opens the file at `path`, reads each line separated by `sep`,
/// and yields each line to the block. Without a block, returns an Enumerator.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/s/foreach.html]
#[monoruby_builtin]
fn io_foreach(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    // Without a block, return an Enumerator replaying this method
    // (size nil, like CRuby). Only the *passed* positional slots are
    // captured, and the `**kwrest` Hash is re-sent as keywords — passing
    // it positionally would hit the sep/limit TypeError coercions.
    let bh = match lfp.block() {
        Some(bh) => bh,
        None => {
            let mut args = vec![lfp.arg(0)];
            for i in 1..3 {
                if let Some(v) = lfp.try_arg(i) {
                    args.push(v);
                }
            }
            let kw = lfp.try_arg(3).and_then(|v| v.try_hash_ty());
            return vm.generate_enumerator_with_kw(
                IdentId::get_id("foreach"),
                lfp.self_val(),
                args,
                kw,
                pc,
            );
        }
    };
    let path = FilePath::new(&*lfp.arg(0).coerce_to_path_rstring(vm, globals)?);
    let p = vm.get_block_data(globals, bh)?;
    // CRuby's foreach reads through the getline machinery, which updates
    // `$.` and `$_` per line (and leaves `$_` nil at EOF). A line the
    // limit cut leaves `$.` alone.
    let mut lineno = 0i64;
    vm.with_temp_scope(|vm| {
        class_each_line(
            vm,
            globals,
            lfp.try_arg(1),
            lfp.try_arg(2),
            lfp.try_arg(3),
            path,
            "foreach",
            |vm, globals, line, counts| {
                if counts {
                    lineno += 1;
                    globals.set_lineno(Value::integer(lineno));
                }
                vm.set_last_read_line(line);
                vm.invoke_block(globals, &p, &[line])?;
                Ok(())
            },
        )
    })?;
    vm.set_last_read_line(Value::nil());
    Ok(Value::nil())
}

///
/// ### IO.pipe
///
/// ### IO.sysopen
///
/// - sysopen(path, mode = "r", perm = 0666) -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/s/sysopen.html]
#[monoruby_builtin]
fn io_sysopen(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
    arg2: Option<Value>,
) -> Result<Value> {
    use std::os::fd::IntoRawFd;
    // `#to_path` (then `#to_str`) converts the path, and a nil mode /
    // permission falls back to the default, as in CRuby.
    let path = super::file::to_raw_path(vm, globals, arg0)?;
    let oflags = match arg1.filter(|m| !m.is_nil()) {
        // An Integer (through `#to_int`) is the flags of open(2).
        Some(m) => match m.check_to_int(vm, globals)? {
            Some(flags) => flags.num2cint(vm, globals, CInt::Int)?,
            None => {
                let mode = m.coerce_to_str(vm, globals)?;
                super::file::oflags_from_mode_string(&mode)?.0
            }
        },
        None => libc::O_RDONLY as i64,
    };
    let perm = match arg2.filter(|p| !p.is_nil()) {
        Some(p) => p.num2cint(vm, globals, CInt::UInt)?,
        None => 0o666,
    };
    let (path, enc) = path.raw();
    let fd = super::file::sysopen(vm, globals, (&path, enc), oflags as i32, perm as u32)?;
    Ok(Value::integer(fd.into_raw_fd() as i64))
}

/// - pipe -> [read_io, write_io]
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/s/pipe.html]
#[monoruby_builtin]
fn io_pipe(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    vm.with_temp_scope(|vm| pipe_body(vm, globals, lfp))
}

/// `IO.pipe` inside the scope that roots its temporaries.
fn pipe_body(vm: &mut Executor, globals: &mut Globals, lfp: Lfp) -> Result<Value> {
    let class = lfp.self_val().as_class_id();

    // Optional read-end encodings: (ext), (ext, int), ("ext:int"), each a
    // String (#to_str) or an Encoding; a trailing options Hash carries the
    // read end's conversion options (`invalid: :replace`, ...).
    let mut enc_args: Vec<Value> = Vec::new();
    for i in 0..2 {
        if let Some(v) = lfp.try_arg(i)
            && v.try_hash_ty().is_none()
        {
            enc_args.push(v);
        }
    }
    while enc_args.last().is_some_and(|v| v.is_nil()) {
        enc_args.pop();
    }
    // Read as `#set_encoding` reads its arguments: an unknown name is
    // warned about, not raised, and an internal encoding after a nil
    // external one is a TypeError.
    let de = enc_default_external_obj(globals);
    let names = if enc_args.is_empty() {
        None
    } else {
        Some(encoding_set_names(
            vm,
            globals,
            enc_args.first().copied().filter(|v| !v.is_nil()),
            enc_args.get(1).copied(),
            de,
        )?)
    };

    // The read end's conversion options, as `#set_encoding` takes them
    // (`io_encoding_set`): read from the Hash when two encodings or an
    // `"ext:int"` String were given.
    let takes_opts = enc_args.len() >= 2
        || enc_args
            .first()
            .is_some_and(|v| v.class() != super::encoding::encoding_class(globals));
    let opts_hash = (0..3)
        .filter_map(|i| lfp.try_arg(i))
        .find_map(|v| v.try_hash_ty())
        .filter(|_| takes_opts);
    let ecopts = super::encoding::io_read_ecopts(vm, globals, 0, opts_hash)?;
    // The read end's encodings, checked as `io_encoding_set` checks them
    // (`validate_enc_binmode`; `binmode: true` is applied only afterwards
    // and does not help). CRuby closes the pipe it had made when this
    // raises; here nothing is made yet.
    let read_encs = match names {
        Some(n) if n.ext.is_some() || n.int.is_some() => {
            let di = enc_default_internal_obj(globals);
            let (slot, i) = resolve_names_with(globals, names, false, true, false, de, di);
            check_enc_binmode(globals, slot, i, de, true, false)?;
            Some((slot, i))
        }
        _ => None,
    };

    // CLOEXEC by default, like CRuby: pipe ends do not leak across
    // exec unless explicitly redirected (or close_on_exec = false).
    let fds: [libc::c_int; 2] = match crate::builtins::spawn::pipe_cloexec() {
        Ok((r, w)) => [r, w],
        Err(err) => {
            return Err(MonorubyErr::errno_with_msg(&globals.store, &err, "pipe(2)"));
        }
    };
    // Non-blocking, both ends, as in CRuby (#3304). A child that gets
    // one as a standard stream has the flag cleared before its `exec`
    // (`stdfd_clear_nonblock` in `spawn.rs`).
    for fd in fds {
        crate::builtins::spawn::set_nonblock(fd);
    }

    // Allocate + dispatch #initialize (NOT `new`: a redefined `new` must
    // not be called, but a redefined #initialize must — see
    // core/io/pipe_spec "does not use IO.new method").
    let init_id = IdentId::get_id("initialize");
    let make_end = |vm: &mut Executor, globals: &mut Globals, fd: i32, mode: &str| -> Result<Value> {
        let obj = Value::new_io_with_class(IoInner::uninit(), class);
        vm.invoke_method_inner(
            globals,
            init_id,
            obj,
            &[Value::integer(fd as i64), Value::string_from_str(mode)],
            None,
            None,
        )?;
        Ok(obj)
    };
    // An `#initialize` that raises (a redefined one, or the read end's
    // under an `Encoding.default_external` no text-mode stream can read)
    // must not leave the descriptors open: `rb_io_s_pipe` closes them.
    let close_fd = |fd: i32| {
        // SAFETY: closing a descriptor of the pipe made above, which no
        // IO object took over.
        unsafe { libc::close(fd) };
    };
    let mut read_io = match make_end(vm, globals, fds[0], "r") {
        Ok(io) => io,
        Err(e) => {
            close_fd(fds[0]);
            close_fd(fds[1]);
            return Err(e);
        }
    };
    // `read_io` lives only in this Rust local while the second
    // `#initialize` (and later the block) runs Ruby — root both ends.
    vm.with_temp_scope(|vm| {
    vm.temp_push(read_io);
    let mut write_io = match make_end(vm, globals, fds[1], "w") {
        Ok(io) => io,
        Err(e) => {
            close_fd(fds[1]);
            let _ = read_io.as_io_inner_mut().close(&globals.store);
            return Err(e);
        }
    };
    vm.temp_push(write_io);
    // CRuby's `rb_io_s_pipe` marks the write end synchronous. It is not a
    // nicety: both ends usually live in one process, so a buffered write
    // would leave the reader blocked on data that never reaches the pipe.
    write_io.as_io_inner_mut().set_sync(true);

    // The read end carries the requested (or default) encodings; the
    // write end carries none — `#initialize` with mode "w" already left
    // it encoding-less.
    if let Some((slot, i)) = read_encs {
        store_io_encodings(globals, read_io, slot, i);
    }
    set_io_ecopts(globals, read_io, ecopts)?;

    match lfp.block() {
        Some(bh) => {
            let r = vm.invoke_block_once(globals, bh, &[read_io, write_io]);
            // Both ends close at block exit (idempotent for ends the
            // block already closed), success or raise. What a close
            // raises takes the place of the block's answer (`rb_ensure`).
            // A close can run Ruby (a fiber scheduler's hook), so that
            // answer is rooted.
            match &r {
                Ok(v) => vm.temp_push(*v),
                Err(e) => e.for_each_value(|v| vm.temp_push(v)),
            }
            let read_closed = close_stream(vm, globals, read_io);
            if let Err(e) = &read_closed {
                e.for_each_value(|v| vm.temp_push(v));
            }
            close_stream(vm, globals, write_io)?;
            read_closed?;
            r
        }
        None => Ok(Value::array2(read_io, write_io)),
    }
    })
}

/// `rb_check_hash_type` for the `idx`th argument of `IO.popen`: the
/// argument itself when it is a Hash, what its `to_hash` answers when it
/// has one, `None` otherwise.
///
/// A converted Hash replaces the argument in the rest Array, which keeps
/// it alive for the rest of the call.
fn popen_hash_arg(
    vm: &mut Executor,
    globals: &mut Globals,
    arg0: Value,
    idx: usize,
) -> Result<Option<Value>> {
    let mut rest = arg0.as_array();
    let arg = rest[idx];
    if arg.try_hash_ty().is_some() {
        return Ok(Some(arg));
    }
    if arg.is_rstring().is_some() || arg.try_array_ty().is_some() {
        return Ok(None);
    }
    let Some(hash) = arg.check_hash_type(vm, globals)? else {
        return Ok(None);
    };
    let hash: Value = hash.into();
    rest.set_index(idx as i64, hash)?;
    Ok(Some(hash))
}

/// ### IO.popen
///
/// - IO.popen(command) -> IO
/// - IO.popen(command) {|io| ... } -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/s/popen.html]
#[monoruby_builtin]
fn io_popen(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    vm.with_temp_scope(|vm| popen_body(vm, globals, lfp.self_val(), rest.as_val(), lfp.block()))
}

/// [`io_popen`]'s work, inside its temp scope: what this pushes on the
/// temp stack stays rooted until the call returns.
fn popen_body(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    arg0: Value,
    block: Option<BlockHandler>,
) -> Result<Value> {
    // CRuby's `rb_io_s_popen`: `IO.popen([env,] cmd [, mode] [, opts])`.
    // A trailing Hash is the options, then a leading one the environment.
    // Either may be an object that converts with `to_hash`
    // (`rb_check_hash_type`, #2139), as `ENV` itself does.
    let mut args: Vec<Value> = arg0.as_array().iter().copied().collect();
    let mut opts: Option<Value> = None;
    if args.len() > 1
        && let Some(h) = popen_hash_arg(vm, globals, arg0, args.len() - 1)?
    {
        args.pop();
        opts = Some(h);
    }
    let mut env_hash: Option<Value> = None;
    if args.len() > 1
        && let Some(h) = popen_hash_arg(vm, globals, arg0, 0)?
    {
        args.remove(0);
        env_hash = Some(h);
    }
    if !(1..=2).contains(&args.len()) {
        let ex = opts.is_some() as usize;
        return Err(MonorubyErr::wrong_number_of_arg_range(
            args.len() + ex,
            1 + ex..=2 + ex,
        ));
    }
    let cmd_val = args[0];

    // The options are the exec options (`rb_execarg_extract_options`:
    // `chdir:`, `err:`, fd keys, ...), which go to the child, and the
    // rest, the stream's own (`encoding:`, `mode:`, `binmode:`, ...).
    let mut exec_opts = RubyMap::default();
    let mut io_opts: Vec<(Value, Value)> = vec![];
    if let Some(h) = opts {
        // The pairs wait in `exec_opts` and `io_opts` while Ruby runs (a
        // redirect key's own `#hash` as it goes in, the mode's `to_str`,
        // `chdir:`'s `to_path`, ...), and that Ruby may delete them from
        // the caller's Hash, after which a collection would free them: keep
        // them on the temp stack. They are copied out before the first
        // insert, so that no Ruby runs while the Hash is walked.
        let pairs: Vec<(Value, Value)> = h.as_hash().iter().collect();
        for &(k, v) in &pairs {
            vm.temp_push(k);
            vm.temp_push(v);
        }
        for (k, v) in pairs {
            if super::spawn::is_exec_option_key(k) {
                exec_opts.insert(k, v, vm, globals)?;
            } else {
                io_opts.push((k, v));
            }
        }
    }
    let io_opt = |name: &str| {
        io_opts
            .iter()
            .find(|(k, _)| k.try_symbol().is_some_and(|s| s.get_name() == name))
            .map(|(_, v)| *v)
            .filter(|v| !v.is_nil())
    };

    // The mode, its text / binary flags and the newline decorator, all
    // settled before the child starts (CRuby's `rb_io_extract_modeenc`,
    // #1895): a positional mode and `mode:` together are an error, as are
    // text and binary mode together, and a decorator on a binary stream.
    let positional_mode = args.get(1).copied().filter(|m| !m.is_nil());
    let mode = match (positional_mode, io_opt("mode")) {
        (Some(_), Some(_)) => return Err(MonorubyErr::argumenterr("mode specified twice")),
        // An Integer mode is open(2) flags, as for `File.open` (#2145):
        // only the access mode matters to a pipe.
        (Some(m), None) | (None, Some(m)) if let Some(flags) = m.try_fixnum() => {
            match (flags as i32) & libc::O_ACCMODE {
                libc::O_WRONLY => "w",
                libc::O_RDWR => "r+",
                _ => "r",
            }
            .to_string()
        }
        (Some(m), None) | (None, Some(m)) => m.coerce_to_str(vm, globals)?,
        (None, None) => "r".to_string(),
    };
    check_mode_null_byte(&mode)?;
    let base = mode.split(':').next().unwrap_or("");
    let readable = base.contains('r') || base.contains('+');
    let writable = base.contains('w') || base.contains('+');
    // The keys read here and below are never exec options, so the options
    // Hash as given (rooted by the argument list) answers for them.
    let io_hashmap = opts.and_then(|h| h.try_hash_ty());
    let (binmode, textmode) = extract_binmode(
        vm,
        globals,
        &io_hashmap,
        base.contains('b'),
        base.contains('t'),
    )?;
    if binmode && newline_decorator_given(vm, globals, io_hashmap)? {
        return Err(MonorubyErr::argumenterr(
            "newline decorator with binary mode",
        ));
    }
    let newline = match io_hashmap {
        Some(h) => newline_decorator_of(vm, globals, h)?,
        None => None,
    }
    .or((textmode && readable).then_some(NewlineMode::Universal));
    // `invalid:` / `undef:` / `replace:` for what the stream reads, as
    // for any other stream, and refused before the child starts when
    // they make no sense (#2682).
    let ecopts = super::encoding::io_read_ecopts(vm, globals, 0, io_hashmap)?;
    // The encodings for the read end, from the mode string's suffix or
    // the options, also before the child starts: an unknown
    // `external_encoding:` raises without running the command.
    // The option values are the ones taken out of the Hash above (and
    // rooted there): Ruby that ran since may have emptied the Hash.
    let enc_names = {
        let from_mode = match split_mode_enc(&mode).1 {
            Some(e) => Some(parse_mode_enc(vm, globals, e)?),
            None => None,
        };
        let taken = |name: &str| {
            io_opts
                .iter()
                .find(|(k, _)| k.try_symbol().is_some_and(|s| s.get_name() == name))
                .map(|(_, v)| *v)
        };
        let (encoding, extenc, intenc) = (
            taken("encoding"),
            taken("external_encoding"),
            taken("internal_encoding"),
        );
        let from_opts = encoding_option_names(vm, globals, encoding, extenc, intenc)?;
        one_enc_spec(from_mode, from_opts)?
    };
    let (slot, int_enc) =
        resolve_open_encodings(globals, enc_names, binmode, readable, readable, !readable)?;

    let fork = cmd_val.try_array_ty().is_none()
        && cmd_val.is_rstring().is_some_and(|s| s.as_bytes() == b"-");
    let (pid, reader, writer) = if fork {
        // `IO.popen("-")`: the environment and exec options do not apply.
        match popen_fork(vm, globals, block, readable, writable)? {
            Some(child) => child,
            // The child: `nil`, or the block's run.
            None => return Ok(Value::nil()),
        }
    } else {
        // The spawn arguments: `[env,] command..., exec_opts`. The Array
        // form carries its own leading environment (which the outer one
        // replaces, as `rb_execarg_setenv`) and trailing options.
        let mut items: Vec<Value> = vec![];
        let mut inner_opts: Option<Value> = None;
        let accept_shell = if let Some(ary) = cmd_val.try_array_ty() {
            let mut elems: Vec<Value> = ary.iter().copied().collect();
            // Ruby may empty the caller's Array (a redirect key's `#hash`
            // while the options merge below) before `parse_exec_args` reads
            // these, after which a collection would free them: keep them on
            // the temp stack too.
            for &v in &elems {
                vm.temp_push(v);
            }
            if elems.first().is_some_and(|v| v.try_hash_ty().is_some()) {
                let inner = elems.remove(0);
                env_hash.get_or_insert(inner);
            }
            if elems.len() > 1 && elems.last().is_some_and(|v| v.try_hash_ty().is_some()) {
                inner_opts = elems.pop();
            }
            if elems.is_empty() {
                return Err(MonorubyErr::argumenterr(
                    "wrong number of arguments (given 0, expected 1+)",
                ));
            }
            items.extend(elems);
            false
        } else {
            // The String as it is, bytes and encoding: a command need not
            // be UTF-8, and `parse_exec_args` reads it by its encoding.
            let cmd = cmd_val.coerce_to_rstring(vm, globals)?.as_val();
            vm.temp_push(cmd);
            items.push(cmd);
            true
        };
        if let Some(env) = env_hash {
            items.insert(0, env);
        }
        if let Some(inner) = inner_opts {
            let mut merged = RubyMap::default();
            let pairs: Vec<(Value, Value)> = inner
                .as_hash()
                .iter()
                .chain(exec_opts.iter().map(|(k, v)| (*k, *v)))
                .collect();
            // As with the outer options, a redirect key's `#hash` may delete
            // the inner Hash's pairs while they wait here.
            for &(k, v) in &pairs {
                vm.temp_push(k);
                vm.temp_push(v);
            }
            for (k, v) in pairs {
                merged.insert(k, v, vm, globals)?;
            }
            exec_opts = merged;
        }
        if !exec_opts.is_empty() {
            let h = Value::hash(exec_opts);
            vm.temp_push(h);
            items.push(h);
        }
        // `parse_exec_args` runs Ruby while it walks `items` (`to_path` on
        // `chdir:`, `to_str` on the environment, `to_int` on `umask:`), and
        // all of them are rooted by now: the command String and the
        // exec-options Hash made above, which nothing else refers to, and
        // what came from the caller's Array are on the temp stack, an outer
        // environment Hash is in the argument list.
        let spec = super::spawn::parse_exec_args(vm, globals, &items, accept_shell)?;
        let (pid, reader, writer) = super::spawn::do_popen(vm, globals, &spec, readable, writable)?;
        (pid as u32, reader, writer)
    };

    // Instantiate as the receiver class (a subclass' popen yields the
    // subclass), and install the resolved encodings on the read end.
    let class_id = self_val.as_class_id();
    let io_val = Value::new_io_with_class(IoInner::popen(pid, reader, writer), class_id);
    {
        store_io_encodings(globals, io_val, slot, int_enc);
        let mut io = io_val;
        if binmode {
            io.as_io_inner_mut().set_binmode();
        } else if let Some(nl) = newline {
            io.as_io_inner_mut().set_newline(nl);
        }
    }
    set_io_ecopts(globals, io_val, ecopts)?;

    if let Some(bh) = block {
        // The IO lives only in `io_val` while a Ruby `to_proc` of the block
        // runs, while the block runs (it may drop its parameter) and while
        // the Process::Status construction below re-enters Ruby; so do the
        // block's value and the Values its error carries (a raised
        // exception object) after it. Root them all on the temp stack.
        vm.with_temp_scope(|vm| {
            vm.temp_push(io_val);
            let data = vm.get_block_data(globals, bh)?;
            let res = vm.invoke_block(globals, &data, &[io_val]);
            match &res {
                Ok(v) => vm.temp_push(*v),
                Err(e) => e.for_each_value(|v| vm.temp_push(v)),
            }
            // Waited for outside the GVL, as `IO#close` does, or by the
            // fiber scheduler's `#process_wait` where there is one.
            let child = close_stream(vm, globals, io_val)?;
            // What that hook raises is this call's error, and takes the
            // place of the block's own value and of what the block
            // raised alike: CRuby closes from an `rb_ensure`.
            if let Some(pid) = child
                && let Some((_, status_obj)) =
                    crate::builtins::process::wait_popen_child(vm, globals, pid)?
            {
                crate::scheduler::set_last_status(vm, status_obj);
            }
            res
        })
    } else {
        Ok(io_val)
    }
}

/// `IO.popen("-")`: fork, the child's stdin and/or stdout on fresh pipes
/// (CRuby's `pipe_open` without a command, then `popen_finish`). The fork
/// goes through `Process._fork` by name, as `Kernel#fork` does. The
/// parent gets the child's pid and its own pipe ends; the child gets
/// `None` — after running the block with `nil`, if there is one, and
/// leaving by `_exit(0)` without the exit sequence (an exception in the
/// block is dropped, as under CRuby's `rb_protect`).
fn popen_fork(
    vm: &mut Executor,
    globals: &mut Globals,
    block: Option<BlockHandler>,
    readable: bool,
    writable: bool,
) -> Result<
    Option<(
        u32,
        Option<std::os::fd::OwnedFd>,
        Option<std::os::fd::OwnedFd>,
    )>,
> {
    use std::os::fd::{AsRawFd, FromRawFd, IntoRawFd, OwnedFd};
    let pipe = |globals: &Globals| {
        super::spawn::pipe_cloexec()
            .map(|(r, w)| {
                // SAFETY: fresh descriptors, owned from here on.
                unsafe { (OwnedFd::from_raw_fd(r), OwnedFd::from_raw_fd(w)) }
            })
            .map_err(|err| MonorubyErr::errno_plain(&globals.store, &err))
    };
    let stdin_pipe = if writable { Some(pipe(globals)?) } else { None };
    let stdout_pipe = if readable { Some(pipe(globals)?) } else { None };
    let process_mod = globals
        .store
        .get_constant_noautoload(OBJECT_CLASS, IdentId::get_id("Process"))
        .ok_or_else(|| MonorubyErr::runtimeerr("Process module not found"))?;
    let pid_val = vm.invoke_method_inner(
        globals,
        IdentId::get_id("_fork"),
        process_mod,
        &[],
        None,
        None,
    )?;
    let pid = pid_val.num2long(vm, globals)?;
    if pid != 0 {
        return Ok(Some((
            pid as u32,
            stdout_pipe.map(|(r, _)| r),
            stdin_pipe.map(|(_, w)| w),
        )));
    }
    // ===== child =====
    // `popen_redirect`: the child ends onto stdin / stdout.
    let onto = |fd: OwnedFd, target: i32| {
        if fd.as_raw_fd() == target {
            // Already there (the parent had that descriptor closed):
            // keep it, without its close-on-exec flag.
            let fd = fd.into_raw_fd();
            // SAFETY: our own descriptor.
            unsafe { libc::fcntl(fd, libc::F_SETFD, 0) };
        } else {
            // SAFETY: dup2 of our own descriptor; `fd` closes on drop.
            unsafe { libc::dup2(fd.as_raw_fd(), target) };
        }
    };
    if let Some((r, w)) = stdin_pipe {
        drop(w);
        onto(r, 0);
    }
    if let Some((r, w)) = stdout_pipe {
        drop(r);
        onto(w, 1);
    }
    // `rb_io_synchronized(orig_stdout)`: the parent is reading.
    crate::rvalue::io::stdout_buf().set_sync(true);
    let Some(bh) = block else {
        return Ok(None);
    };
    let _ = vm
        .get_block_data(globals, bh)
        .and_then(|data| vm.invoke_block(globals, &data, &[Value::nil()]));
    crate::rvalue::io::flush_std_streams();
    crate::fork::flush_coverage_profile();
    // SAFETY: leaving the forked child without the exit sequence, as
    // CRuby's `popen_finish` does.
    unsafe { libc::_exit(0) }
}

/// ### IO#pid
///
/// - pid -> Integer | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/pid.html]
#[monoruby_builtin]
fn io_pid(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    ensure_io_open(lfp.self_val())?;
    let self_ = lfp.self_val();
    match self_.as_io_inner().pid() {
        Some(pid) => Ok(Value::integer(pid as i64)),
        None => Ok(Value::nil()),
    }
}

/// ### IO#fileno
///
/// - fileno -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/fileno.html]
#[monoruby_builtin]
fn io_fileno(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let fd = self_.as_io_inner().fileno()?;
    Ok(Value::integer(fd as i64))
}

///
/// ### IO#fcntl
/// - fcntl(cmd, arg = 0) -> Integer
///
/// Thin wrapper over fcntl(2). `arg` is an Integer, or a String holding
/// the struct the command takes — a packed `struct flock` for the record
/// locking commands, which the kernel reads, and writes back into for
/// `F_GETLK`, as in CRuby.
///
/// `F_SETLKW` waits in the kernel for the lock, with no fd to poll, so
/// it runs with the GVL released (see `native_pool`); every other command
/// is immediate and runs inline.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/fcntl.html]
#[monoruby_builtin]
fn io_fcntl(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let fd = self_.as_io_inner().fileno()?;
    let cmd = arg0.num2long(vm, globals)? as i32;
    let arg = arg1.filter(|v| !v.is_nil());
    if let Some(v) = arg
        && let Some(mut s) = v.is_rstring()
    {
        if v.is_frozen() {
            return Err(MonorubyErr::cant_modify_frozen(&globals.store, v));
        }
        let ret = if fcntl_waits(cmd) {
            let comp = crate::native_pool::run_blocking(
                vm,
                globals,
                crate::native_pool::NativeOp::Fcntl {
                    fd,
                    cmd,
                    arg: s.as_bytes().to_vec(),
                },
            )?;
            if comp.ret == -1 {
                let err = std::io::Error::from_raw_os_error(comp.errno);
                return Err(MonorubyErr::errno_with_msg(&globals.store, &err, "fcntl"));
            }
            comp.ret as i32
        } else {
            // SAFETY: fcntl(2) with a pointer third argument, aimed at
            // this String's own buffer — the command may write back into
            // it (`F_GETLK`), which is what CRuby lets it do. Nothing
            // re-enters Ruby while the borrow is live.
            unsafe { libc::fcntl(fd, cmd, s.as_bytes_mut().as_mut_ptr()) }
        };
        if ret == -1 {
            let err = std::io::Error::last_os_error();
            return Err(MonorubyErr::errno_with_msg(&globals.store, &err, "fcntl"));
        }
        return Ok(Value::integer(ret as i64));
    }
    let arg = match arg {
        Some(v) => v.num2long(vm, globals)?,
        None => 0,
    };
    // SAFETY: fcntl(2) with an integer third argument; no memory is
    // passed, so there are no aliasing concerns.
    let ret = unsafe { libc::fcntl(fd, cmd, arg as libc::c_long) };
    if ret == -1 {
        let err = std::io::Error::last_os_error();
        return Err(MonorubyErr::errno_with_msg(&globals.store, &err, "fcntl"));
    }
    Ok(Value::integer(ret as i64))
}

/// Whether `cmd` is an `fcntl(2)` command that waits in the kernel, and
/// so must not run on the interpreter thread.
fn fcntl_waits(cmd: i32) -> bool {
    if cmd == libc::F_SETLKW {
        return true;
    }
    // The open-file-description locks (Linux 3.15+) have the same
    // blocking form; `libc` only exposes the constant on Linux.
    #[cfg(target_os = "linux")]
    if cmd == libc::F_OFD_SETLKW {
        return true;
    }
    false
}

///
/// ### IO#ioctl
/// - ioctl(cmd, arg = 0) -> Integer
///
/// Thin wrapper over ioctl(2) with an integer argument, or a String
/// used as the in/out buffer. Raises `IOError` on a
/// closed stream and the matching `Errno::*` (e.g. `Errno::ENOTTY`) on
/// syscall failure.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/ioctl.html]
#[monoruby_builtin]
fn io_ioctl(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let fd = self_.as_io_inner().fileno()?;
    let cmd = arg0.coerce_to_int_i64(vm, globals)?;
    // A String argument is a buffer the kernel reads and writes (CRuby
    // `setup_narg`): it is grown to the command's payload size plus a
    // sentinel byte that must survive the call.
    if let Some(mut arg) = arg1
        && arg.is_rstring_inner().is_some()
    {
        arg.ensure_not_frozen(&globals.store)?;
        let len = ioctl_narg_len(cmd as u64);
        let mut bytes = arg.as_rstring_inner().as_bytes().to_vec();
        if bytes.len() < len + 1 {
            bytes.resize(len + 1, 0);
        }
        let last = bytes.len() - 1;
        bytes[last] = IOCTL_NARG_SENTINEL;
        // SAFETY: `bytes` is a live buffer of at least `len + 1` bytes,
        // the most the command writes (its encoded payload size, or the
        // 256-byte default for an unstructured request).
        let ret = unsafe {
            libc::ioctl(
                fd,
                cmd as libc::c_ulong,
                bytes.as_mut_ptr() as *mut libc::c_void,
            )
        };
        if ret == -1 {
            let err = std::io::Error::last_os_error();
            return Err(MonorubyErr::errno_with_msg(&globals.store, &err, "ioctl"));
        }
        if bytes[last] != IOCTL_NARG_SENTINEL {
            return Err(MonorubyErr::argumenterr("return value overflowed string"));
        }
        bytes[last] = 0;
        let enc = arg.as_rstring_inner().encoding();
        *arg.as_rstring_inner_mut() = RStringInner::from_encoding(&bytes, enc);
        return Ok(Value::integer(ret as i64));
    }
    let arg = match arg1 {
        Some(v) if v.is_nil() || v == Value::bool(false) => 0,
        Some(v) if v == Value::bool(true) => 1,
        Some(v) => v.num2long(vm, globals)?,
        None => 0,
    };
    // SAFETY: ioctl(2) with an integer third argument; no memory is
    // passed, so there are no aliasing concerns.
    let ret = unsafe { libc::ioctl(fd, cmd as libc::c_ulong, arg as libc::c_long) };
    if ret == -1 {
        let err = std::io::Error::last_os_error();
        return Err(MonorubyErr::errno_with_msg(&globals.store, &err, "ioctl"));
    }
    Ok(Value::integer(ret as i64))
}

/// CRuby's `NARG_SENTINEL`, written past the end of an `ioctl` buffer to
/// catch a kernel write that overran it.
const IOCTL_NARG_SENTINEL: u8 = 17;

/// The payload size of an `ioctl` request (CRuby `ioctl_narg_len`): the
/// size field of a structured Linux request number, at least 256 bytes;
/// 256 for anything else.
fn ioctl_narg_len(cmd: u64) -> usize {
    const DEFAULT_IOCTL_NARG_LEN: usize = 256;
    if cfg!(target_os = "linux") && cmd & 0xFFFF_0000 != 0 {
        (((cmd >> 16) & 0x3fff) as usize).max(DEFAULT_IOCTL_NARG_LEN)
    } else {
        DEFAULT_IOCTL_NARG_LEN
    }
}

///
/// ### IO#initialize_copy (the #dup / #clone hook)
///
/// A duplicated IO wraps a dup(2) of the descriptor: a distinct fd
/// sharing the open file description (offset, status flags) with the
/// original, close-on-exec and autoclose both set (CRuby). Raises
/// IOError when the source is closed.
#[monoruby_builtin]
fn io_initialize_copy(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    other: Value,
) -> Result<Value> {
    let mut self_ = lfp.self_val();
    // What belongs to the original only: the waits on it, and the other
    // side of a duplex pipe.
    close_write_side_io(globals, self_);
    for name in [fiber_waits_id(), write_side_id()] {
        if globals.store.get_ivar(self_, name).is_some() {
            globals.store.set_ivar(self_, name, Value::nil())?;
        }
    }
    let fd = other.as_io_inner().fileno()?;
    // `rb_io_flush`: what the original has buffered was written before
    // anything the copy will write, and what it has read ahead is still
    // to be read, by the copy too. (A stream that cannot seek keeps its
    // read-ahead.)
    //
    // The copy shares the original's descriptor until it has its own;
    // it lets go of it first, for the original to be the only owner.
    *self_.as_io_inner_mut() = IoInner::closed(None);
    let mut orig = other;
    if orig.as_io_inner().is_writable() {
        flush_region(vm, globals, other, |store| {
            orig.as_io_inner_mut().flush(store)
        })?;
    }
    orig.as_io_inner_mut().give_back_read_ahead();
    if let Some(dup) = other.as_io_inner().dup_popen() {
        let mut dup =
            dup.map_err(|err| MonorubyErr::errno_with_msg(&globals.store, &err, "dup"))?;
        dup.copy_state_from(other.as_io_inner());
        *self_.as_io_inner_mut() = dup;
        return Ok(self_);
    }
    // SAFETY: dup(2) of a validated fd.
    let newfd = unsafe { libc::dup(fd) };
    if newfd == -1 {
        let err = std::io::Error::last_os_error();
        return Err(MonorubyErr::errno_with_msg(&globals.store, &err, "dup"));
    }
    // SAFETY: setting FD_CLOEXEC on the fd we just created.
    unsafe { libc::fcntl(newfd, libc::F_SETFD, libc::FD_CLOEXEC) };
    let (readable, writable) = {
        let inner = other.as_io_inner();
        (inner.is_readable(), inner.is_writable())
    };
    let path = other.as_io_inner().path();
    let has_path = path.is_some();
    let mut dup = IoInner::from_raw_fd_autoclose(
        newfd,
        path.unwrap_or_default(),
        has_path,
        readable,
        writable,
        true,
    )
    .with_path_raw(other.as_io_inner().path_raw().cloned());
    // `#lineno`, the encodings and binmode are per-object state that the
    // copy inherits (and then advances independently).
    dup.copy_state_from(other.as_io_inner());
    dup.set_sync(other.as_io_inner().sync());
    *self_.as_io_inner_mut() = dup;
    Ok(self_)
}

///
/// ### IO#reopen
/// - reopen(io) -> self
/// - reopen(path, mode = <receiver's current mode>, **opts) -> self
///
/// Re-associates the receiver with another stream. The IO form
/// `dup2(2)`s the other stream's fd onto the receiver's fd number
/// (sharing the open file description, hence the position) and the
/// receiver takes on the other IO's class/path/mode/encodings; the path
/// form has `freopen(3)` semantics — the receiver's fd number is
/// re-pointed at a fresh open of `path`, positioned at 0. A mode or
/// options given to the path form are read as an open's are, and
/// replace the stream's mode and encodings ([`io_reopen_path`]);
/// an argument after the first keeps the IO form from being taken,
/// `to_path` or `to_str` then standing in for a path (#2215).
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/reopen.html]
#[monoruby_builtin]
fn io_reopen(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
    #[kw_rest] kw_rest: Option<Value>,
) -> Result<Value> {
    let is_io = |v: Value| v.try_rvalue().is_some_and(|rv| rv.ty() == ObjTy::IO);
    if arg1.is_none() {
        // IO form. A real IO argument is used as-is — CRuby's
        // rb_io_check_io short-circuits on T_FILE without calling
        // #to_io (the reopen spec pins this down). Other objects
        // convert via #to_io when they respond; a wrong-typed result
        // raises TypeError. Objects with neither fall through to the
        // path form (#to_path / #to_str coercion).
        if is_io(arg0) {
            return io_reopen_io(vm, globals, lfp.self_val(), arg0);
        }
        if let Some(conv) =
            crate::coerce::check_funcall(vm, globals, arg0, IdentId::get_id("to_io"))?
        {
            if !is_io(conv) {
                // CRuby's conversion error spells this "to IO", not
                // the generic coercion helper's "into", and names the
                // real class (not a singleton).
                let class = globals.store.get_class_name(arg0.real_class(&globals.store).id());
                let gives = globals.store.get_class_name(conv.real_class(&globals.store).id());
                return Err(MonorubyErr::typeerr(format!(
                    "can't convert {class} to IO ({class}#to_io gives {gives})"
                ))
                .quoting_both(&globals.store, arg0, conv));
            }
            return io_reopen_io(vm, globals, lfp.self_val(), conv);
        }
    }
    vm.with_temp_scope(|vm| io_reopen_path(vm, globals, lfp.self_val(), arg0, arg1, kw_rest))
}

/// `IO#reopen(other_io)`: `dup2(2)` the other stream's fd onto the
/// receiver's fd number and adopt the other IO's mode, path, and
/// class.
fn io_reopen_io(
    vm: &mut Executor,
    globals: &mut Globals,
    self_: Value,
    other: Value,
) -> Result<Value> {
    let mut self_ = self_;
    let mut other = other;
    ensure_io_open(other)?;
    ensure_io_open(self_)?;
    if self_.id() == other.id() {
        return Ok(self_);
    }
    // Logical position of the other stream (fd offset minus its
    // buffered lookahead / pushback), captured before the fd surgery.
    // CRuby's io_reopen seeks both streams there afterwards so the
    // shared description continues from the *visible* position, not
    // from wherever buffered readahead left the fd.
    let other_pos = if other.as_io_inner().is_readable() {
        let pb = other.as_io_inner().pushback_len() as i64;
        other
            .as_io_inner_mut()
            .seek(0, 1)
            .ok()
            .map(|p| (p as i64 - pb).max(0))
    } else {
        None
    };
    // Flush both write sides before re-pointing the descriptor.
    if self_.as_io_inner().is_writable() {
        self_.as_io_inner_mut().end_write_conversion();
        flush_buffered(vm, globals, self_)?;
    }
    if other.as_io_inner().is_writable() {
        flush_buffered(vm, globals, other)?;
    }
    // The wait for room may have seen them closed.
    ensure_io_open(other)?;
    ensure_io_open(self_)?;
    let fd1 = self_.as_io_inner().fileno()?;
    let fd2 = other.as_io_inner().fileno()?;
    if fd1 != fd2 {
        // SAFETY: dup2 of two validated open fds — atomically closes
        // the receiver's old description and re-points its fd number.
        if unsafe { libc::dup2(fd2, fd1) } == -1 {
            let err = std::io::Error::last_os_error();
            return Err(MonorubyErr::errno_with_msg(&globals.store, &err, "dup2"));
        }
        if fd1 > 2 {
            // CRuby resets close-on-exec to true on non-STDIO fds
            // (dup2 always clears it).
            // SAFETY: setting FD_CLOEXEC on the fd we just dup2'ed.
            unsafe { libc::fcntl(fd1, libc::F_SETFD, libc::FD_CLOEXEC) };
        }
    }
    let (readable, writable) = {
        let o = other.as_io_inner();
        (o.is_readable(), o.is_writable())
    };
    let other_path = match other.as_io_inner().path_raw() {
        Some(raw) => Some(raw.clone()),
        None => other
            .as_io_inner()
            .path()
            .map(|path| (path.into_bytes(), crate::value::Encoding::UTF8)),
    };
    rebuild_reopened_inner(&mut self_, fd1, other_path, readable, writable);
    // `fptr->mode = orig->mode | (fptr->mode & FMODE_PREP); fptr->encs =
    // orig->encs`: the receiver takes the other stream's mode bits and
    // encodings wholesale — its FMODE_SIGNAL_ON_EPIPE among them, so
    // `STDOUT.reopen(pipe_w)` raises a plain `Errno::EPIPE` like the pipe
    // itself would. Only `#lineno`, which is no part of `fptr->mode`,
    // stays the receiver's.
    let (signal_on_epipe, binmode, newline, ext_state, ext, int) = {
        let o = other.as_io_inner();
        (
            o.signal_on_epipe(),
            o.binmode(),
            o.newline(),
            o.ext_state(),
            o.ext_enc(),
            o.int_enc(),
        )
    };
    {
        let inner = self_.as_io_inner_mut();
        let prep = inner.is_prep();
        inner.reset_mode_bits(binmode, newline, prep);
        inner.set_signal_on_epipe(signal_on_epipe);
        inner.set_ext_enc(ext_state, ext);
        inner.set_int_enc(int);
    }
    // `encs` carries the read-conversion options too.
    let ecopts = io_ecopts(globals, other);
    set_io_ecopts(globals, self_, ecopts)?;
    if let Some(pos) = other_pos {
        // Both fds now share one description; seeking re-syncs the
        // kernel offset to the logical position and drops both sides'
        // stale read buffers.
        let _ = self_.as_io_inner_mut().seek(pos, 0);
        let _ = other.as_io_inner_mut().seek(pos, 0);
    }
    // The receiver takes on the other IO's (real) class — CRuby's
    // RBASIC_SET_CLASS in io_reopen; `@io.reopen(file).should.instance_of?(File)`.
    let real = other.real_class(&globals.store).id();
    let from = self_.class();
    if from != real {
        // An ivar's slot number belongs to the class: the values move to
        // the slots the new class has for their names.
        let ivars: Vec<(IdentId, Value)> = globals
            .store
            .ordered_ivars(self_.rvalue())
            .into_iter()
            .map(|(name, _, v)| (name, v))
            .collect();
        // Compiled code that is running a method of the receiver, or that
        // has proved its class, would go on using the old slots.
        CODEGEN.with(|codegen| codegen.borrow_mut().chain_deopt_all(vm.cfp()));
        crate::ivar_ty::note_relayout();
        self_.change_class(real);
        globals.store.relayout_ivars(self_, from);
        globals.store.keep_ivar_order(self_, &ivars);
    }
    Ok(self_)
}

/// What a mode and options hand `IO#reopen(path, mode, **opts)` before
/// the stream is touched: `rb_io_extract_modeenc`'s answer for the path
/// form, down to the newline decorator and the read-conversion options.
struct ReopenMode {
    /// Flags for the fresh `open(2)`.
    oflags: i32,
    readable: bool,
    writable: bool,
    binmode: bool,
    newline: crate::value::rvalue::io::NewlineMode,
    /// The resolved external / internal encodings
    /// ([`resolve_open_encodings`]).
    encs: (ExtSlot, Option<Value>),
    /// `invalid:` / `undef:` / `replace:` ([`set_io_ecopts`]).
    ecopts: IoEcopts,
}

/// `rb_io_extract_modeenc` as `IO#reopen`'s path form calls it: every
/// error it can raise (an unknown encoding name, a mode conflict, a bad
/// `newline:` / `invalid:` value, a text-mode read of an
/// ASCII-incompatible encoding) is raised here, before the receiver's
/// stream is disturbed.
fn reopen_extract(
    vm: &mut Executor,
    globals: &mut Globals,
    pos_mode: Option<Value>,
    kw: Option<crate::value::Hashmap>,
) -> Result<ReopenMode> {
    let kw_mode = kw_opt(vm, globals, &kw, "mode")?;
    if pos_mode.is_some() && kw_mode.is_some() {
        return Err(MonorubyErr::argumenterr("mode specified twice"));
    }
    // The mode is an Integer of open(2) flags (through `to_int`, which
    // `rb_check_to_integer` asks for first) or else a String; with
    // neither given it is `"r"`.
    let (mut oflags, bin_str, text_str, menc) = match pos_mode.or(kw_mode) {
        None => (libc::O_RDONLY as i64, false, false, None),
        Some(v) => {
            if v.is_str().is_none()
                && let Some(n) = v.check_to_int(vm, globals)?
            {
                (n.num2long(vm, globals)?, false, false, None)
            } else {
                let s = v.coerce_to_string(vm, globals)?;
                let (flags, _) = super::file::oflags_from_mode_string(&s)?;
                let (_, bin, text, enc) = parse_fmode(&s)?;
                (flags, bin, text, enc)
            }
        }
    };
    // `flags:` ORs extra open(2) bits onto whatever the mode asked for.
    if let Some(f) = kw_opt(vm, globals, &kw, "flags")? {
        oflags |= f.num2long(vm, globals)?;
    }
    let access = (oflags as i32) & libc::O_ACCMODE;
    let readable = access == libc::O_RDONLY || access == libc::O_RDWR;
    let writable = access == libc::O_WRONLY || access == libc::O_RDWR;
    let (binmode, textmode) = extract_binmode(vm, globals, &kw, bin_str, text_str)?;
    if binmode && newline_decorator_given(vm, globals, kw)? {
        return Err(MonorubyErr::argumenterr(
            "newline decorator with binary mode",
        ));
    }
    // `perm:` is not read at all here: `rb_io_reopen` hands the
    // extraction no `vperm` and opens with 0666.
    let names = open_enc_names(vm, globals, menc.as_deref(), kw)?;
    let ecopts = super::encoding::io_read_ecopts(vm, globals, 0, kw)?;
    let mut newline = match kw {
        Some(h) if !binmode => newline_decorator_of(vm, globals, h)?.unwrap_or(NewlineMode::None),
        _ => NewlineMode::None,
    };
    if !binmode
        && newline == NewlineMode::None
        && readable
        && reads_universal_newline(vm, globals, textmode, kw)?
    {
        newline = NewlineMode::Universal;
    }
    let encs = resolve_open_encodings(globals, names, binmode, readable, readable, writable)?;
    Ok(ReopenMode {
        oflags: oflags as i32,
        readable,
        writable,
        binmode,
        newline,
        encs,
        ecopts,
    })
}

/// `rb_io_fmode_modestr`: how CRuby spells a stream's own access mode in
/// the message of a refused stdio reopen.
fn fmode_modestr(
    readable: bool,
    writable: bool,
    append: bool,
    create: bool,
    binmode: bool,
    textmode: bool,
) -> String {
    let base = if append {
        if readable && writable { "a+" } else { "a" }
    } else if readable && writable {
        if create { "w+" } else { "r+" }
    } else if writable {
        "w"
    } else {
        "r"
    };
    let bt = if binmode {
        "b"
    } else if textmode {
        "t"
    } else {
        ""
    };
    match base.strip_suffix('+') {
        Some(b) => format!("{b}{bt}+"),
        None => format!("{base}{bt}"),
    }
}

/// `IO#reopen(path, mode = nil, **opts)`: freopen(3) semantics. Opens
/// `path` and re-points the receiver's fd number at it (or installs a
/// fresh fd when the receiver is closed — allowed for the path form).
///
/// A mode or options replace the stream's whole mode and encoding
/// state (`fptr->mode = fmode; fptr->encs = convconfig`); with neither,
/// everything the receiver had — access mode, binmode, newline
/// decorator, encodings, conversion options, `sync` — is kept.
fn io_reopen_path(
    vm: &mut Executor,
    globals: &mut Globals,
    mut self_: Value,
    arg0: Value,
    arg1: Option<Value>,
    arg2: Option<Value>,
) -> Result<Value> {
    // The `**opts` Hash stays in its frame slot, so it is rooted across
    // the conversions below (`to_path`, the mode's `to_str` / `to_int`,
    // `flags:`'s `to_int`).
    let kw_hash = arg2.filter(|v| v.try_hash_ty().is_some());
    // `rb_scan_args`'s ":" hands `rb_io_reopen` nil for `**{}`, and
    // whether anything is extracted at all hangs on that nil.
    let kw = kw_hash.map(|h| h.as_hash()).filter(|h| !h.is_empty());
    let pos_mode = arg1.filter(|v| !v.is_nil());
    // `FilePathValue(fname)` runs before the mode and the options are
    // read.
    let path = super::file::to_raw_path(vm, globals, arg0)?;
    let mode = if pos_mode.is_some() || kw.is_some() {
        Some(reopen_extract(vm, globals, pos_mode, kw)?)
    } else {
        None
    };
    let was_open = !self_.as_io_inner().is_closed();
    // F_GETFL recovers O_APPEND, which monoruby's inner doesn't store.
    let was_append = was_open && {
        let fd = self_.as_io_inner().fileno()?;
        // SAFETY: F_GETFL on the receiver's open fd; reads no memory.
        unsafe { libc::fcntl(fd, libc::F_GETFL) & libc::O_APPEND != 0 }
    };
    let (readable, writable, oflags) = match &mode {
        Some(m) => (m.readable, m.writable, m.oflags),
        None => {
            // `oflags = rb_io_fmode_oflags(fptr->mode)`: the receiver's
            // own mode opens the new file. A write-only non-append
            // receiver is treated as "w" (create + truncate), matching
            // the common `File.open(_, "w")` origin.
            let (r, w) = {
                let i = self_.as_io_inner();
                (i.is_readable(), i.is_writable())
            };
            let oflags = match (r, w, was_append) {
                (_, false, _) => libc::O_RDONLY,
                (false, true, true) => libc::O_WRONLY | libc::O_CREAT | libc::O_APPEND,
                (false, true, false) => libc::O_WRONLY | libc::O_CREAT | libc::O_TRUNC,
                (true, true, true) => libc::O_RDWR | libc::O_CREAT | libc::O_APPEND,
                (true, true, false) => libc::O_RDWR,
            };
            (r || !w, w, oflags)
        }
    };
    // `sync` lives in the write buffer, which the rebuild below replaces:
    // keep it when the mode was not replaced (a replaced one drops
    // FMODE_SYNC with the rest).
    let was_sync = was_open && mode.is_none() && self_.as_io_inner().sync();
    if let Some(m) = &mode {
        let inner = self_.as_io_inner();
        // One of the process's own three streams may *gain* an access
        // mode but not lose one — its C `FILE *` has to stay usable.
        if inner.is_prep() {
            let (old_r, old_w) = (inner.is_readable(), inner.is_writable());
            if (old_r && !m.readable) || (old_w && !m.writable) {
                let name = inner.kind().descriptor().to_string();
                let old = fmode_modestr(old_r, old_w, was_append, false, inner.binmode(), false);
                let new = fmode_modestr(
                    m.readable,
                    m.writable,
                    m.oflags & libc::O_APPEND != 0,
                    m.oflags & libc::O_CREAT != 0,
                    m.binmode,
                    m.newline == crate::value::rvalue::io::NewlineMode::Universal,
                );
                return Err(MonorubyErr::argumenterr(format!(
                    "{name} can't change access mode from \"{old}\" to \"{new}\""
                )));
            }
        }
        // `fptr->mode = fmode; fptr->encs = convconfig`, *before* the
        // open: a failed open leaves the receiver with the new mode and
        // encodings, as on CRuby. (The access bits are the exception —
        // they belong to the stream the rebuild below installs.)
        self_
            .as_io_inner_mut()
            .reset_mode_bits(m.binmode, m.newline, false);
        store_io_encodings(globals, self_, m.encs.0, m.encs.1);
        set_io_ecopts(globals, self_, m.ecopts)?;
    }
    let file = open_path(vm, globals, &path, oflags)?;
    if was_open {
        if self_.as_io_inner().is_writable() {
            self_.as_io_inner_mut().end_write_conversion();
            flush_buffered(vm, globals, self_)?;
        }
        let fd1 = self_.as_io_inner().fileno()?;
        let tmpfd = std::os::fd::AsRawFd::as_raw_fd(&file);
        if fd1 != tmpfd {
            // SAFETY: dup2 onto the receiver's own open fd number;
            // `file` (tmpfd) is closed when it drops below.
            if unsafe { libc::dup2(tmpfd, fd1) } == -1 {
                let err = std::io::Error::last_os_error();
                return Err(MonorubyErr::errno_with_msg(&globals.store, &err, "dup2"));
            }
        }
        if fd1 > 2 {
            // SAFETY: setting FD_CLOEXEC on the receiver's fd.
            unsafe { libc::fcntl(fd1, libc::F_SETFD, libc::FD_CLOEXEC) };
        }
        rebuild_reopened_inner(&mut self_, fd1, Some(path.raw()), readable, writable);
    } else {
        // Closed receiver: adopt the fresh fd directly.
        let fd = std::os::fd::IntoRawFd::into_raw_fd(file);
        let inner = self_.as_io_inner_mut();
        let mut fresh = IoInner::from_raw_fd_autoclose(
            fd,
            path.display(),
            true,
            readable,
            writable,
            true,
        )
        .with_path_raw(Some(path.raw()));
        fresh.copy_state_from(inner);
        *inner = fresh;
    }
    if was_sync {
        self_.as_io_inner_mut().set_sync(true);
    }
    Ok(self_)
}

/// Swap the receiver's `IoInner` for a fresh wrapper of `fd` (new
/// buffer, no pushback, new mode/path) without disturbing fd-close
/// responsibility. Only File-backed receivers are rebuilt: the stdio
/// singletons keep their variant (their writes go through the process
/// fd, which dup2 already re-pointed — the redirection works without
/// touching the wrapper), and popen wrappers keep their child
/// bookkeeping.
fn rebuild_reopened_inner(
    self_: &mut Value,
    fd: i32,
    path: Option<(Vec<u8>, crate::value::Encoding)>,
    readable: bool,
    writable: bool,
) {
    let inner = self_.as_io_inner_mut();
    // The write side of a `popen` stream goes on writing to the descriptor
    // of the stream.
    if !matches!(inner.kind(), IoKind::File(_)) || inner.is_write_side() {
        return;
    }
    let was_autoclose = inner.is_autoclose();
    // Release the old wrapper's claim on the fd number without closing
    // it (the number now holds the new description); the new wrapper
    // re-registers ownership if it had it.
    inner.set_autoclose(false);
    let name = path
        .as_ref()
        .map(|(path, _)| String::from_utf8_lossy(path).into_owned());
    let mut fresh = IoInner::from_raw_fd_autoclose(
        fd,
        name.unwrap_or_default(),
        path.is_some(),
        readable,
        writable,
        was_autoclose,
    )
    .with_path_raw(path);
    // The stream is replaced, the *object* is not: `#lineno`, the
    // encodings and binmode survive a reopen (they were instance
    // variables before, which this swap left untouched).
    fresh.copy_state_from(inner);
    *inner = fresh;
}

///
/// ### IO#to_io
/// - to_io -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/to_io.html]
#[monoruby_builtin]
fn io_to_io(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(lfp.self_val())
}

///
/// ### IO#readlines
/// - readlines(rs = $/, [NOT SUPPORTED] limit, [NOT SUPPORTED] chomp: false) -> [String]
///
/// Reads all remaining lines from the stream and returns them as an Array
/// of String.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/readlines.html]
#[monoruby_builtin]
fn io_readlines(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
    arg1: Option<Value>,
    #[kw(chomp)] chomp_: Option<Value>,
    #[kw_rest] _kw_rest: Option<Value>,
) -> Result<Value> {
    let (mut sep, limit, chomp, src) = getline_args(vm, globals, arg0, arg1, chomp_)?;
    if limit == Some(0) {
        return Err(MonorubyErr::argumenterr("invalid limit: 0 for readlines"));
    }
    let self_ = lfp.self_val();
    let (ext, intl) = io_encodings(globals, self_);
    let universal = self_.as_io_inner().universal_newline();
    let wide = line_split(globals, &mut sep, src, ext, intl, universal)?;
    // The lines go into an Array on the temp stack as they are read. Each
    // read can park the thread, letting another thread collect, or run
    // signal handlers, and a collection there would free the lines a Rust
    // `Vec` held.
    vm.with_temp_scope(|vm| {
        vm.temp_array_new(None);
        let args = LineArgs {
            sep: sep.as_deref(),
            limit,
            chomp,
            ext,
            intl,
            wide: wide.as_ref(),
        };
        while let Some((line, counts)) = read_line(vm, globals, self_, &args)? {
            vm.temp_array_push(line);
            if counts {
                bump_lineno(globals, self_)?;
            }
        }
        Ok(vm.temp_pop())
    })
}

///
/// ### IO#binmode
/// - binmode -> self
///
/// On platforms with text-mode/binary-mode distinction, switches the stream
/// to binary mode. monoruby treats all streams as binary, so this is a
/// no-op that returns self.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/binmode.html]
#[monoruby_builtin]
fn io_binmode(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_ = lfp.self_val();
    ensure_io_open(self_)?;
    ascii8bit_binmode(globals, self_)?;
    Ok(self_)
}

/// CRuby's `io_ascii8bit_binmode`: binary mode, external = ASCII-8BIT,
/// internal = nil. `IO#binmode`, and `IO.copy_stream` on its
/// destination.
fn ascii8bit_binmode(globals: &mut Globals, mut io: Value) -> Result<()> {
    let bin = enc_by_name(globals, "ASCII-8BIT")
        .map(ExtSlot::Fixed)
        .unwrap_or(ExtSlot::Nil);
    store_io_encodings(globals, io, bin, None);
    io.as_io_inner_mut().set_binmode();
    if let Some(mut side) = own_ivar(globals, io, write_side_id()) {
        side.as_io_inner_mut().set_binmode();
    }
    // `encs.ecflags = 0; encs.ecopts = Qnil`.
    set_io_ecopts(globals, io, IoEcopts::default())
}

///
/// ### IO#binmode?
/// - binmode? -> bool
///
/// True once the stream has been put in binary mode (opened with a `b`
/// mode flag or via `#binmode`).
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/binmode=3f.html]
#[monoruby_builtin]
fn io_binmode_(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    ensure_io_open(lfp.self_val())?;
    Ok(Value::bool(lfp.self_val().as_io_inner().binmode()))
}

///
/// ### IO#autoclose=
/// - autoclose=(bool) -> bool
///
/// Set the autoclose flag. When `false`, the fd is NOT closed when the IO
/// is closed or garbage-collected — the caller is then responsible for the
/// fd's lifetime. Required by the `File.new(other.fileno, ...)` pattern
/// (e.g. `logger/log_device.rb#fixup_mode`) where the original IO must
/// relinquish ownership of the fd to the new wrapper.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/autoclose=3d.html]
#[monoruby_builtin]
fn io_autoclose_set(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    ensure_io_open(lfp.self_val())?;
    let value = arg0.as_bool();
    lfp.self_val().as_io_inner().set_autoclose(value);
    Ok(Value::bool(value))
}

///
/// ### IO#autoclose?
/// - autoclose? -> bool
///
/// Returns the current autoclose flag. Defaults to `true`; only changes via
/// `IO#autoclose=`. Stdio / popen / closed IOs always report `true` because
/// their fd lifetime is not owned by the IO object.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/autoclose=3f.html]
#[monoruby_builtin]
fn io_autoclose_(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    ensure_io_open(lfp.self_val())?;
    Ok(Value::bool(lfp.self_val().as_io_inner().is_autoclose()))
}

///
/// ### IO#advise
/// - advise(advice, offset = 0, length = 0) -> nil
///
/// `posix_fadvise(2)` hint. Recognized advice symbols: `:normal`,
/// `:sequential`, `:random`, `:willneed`, `:dontneed`, `:noreuse`. Other
/// values raise `RuntimeError`. monoruby validates the arguments but
/// does not actually issue the syscall.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/advise.html]
#[monoruby_builtin]
fn io_advise(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
    arg2: Option<Value>,
) -> Result<Value> {
    ensure_io_open(lfp.self_val())?;
    let sym = arg0.try_symbol().ok_or_else(|| {
        MonorubyErr::typeerr(format!(
            "no implicit conversion of {} into Symbol",
            arg0.builtin_class_name(globals),
        ))
        .quoting(globals, arg0)
    })?;
    let name = sym.get_name();
    match name.as_str() {
        "normal" | "sequential" | "random" | "willneed" | "dontneed" | "noreuse" => {}
        _ => {
            return Err(MonorubyErr::not_implemented_err(
                &globals.store,
                format!("Unsupported advice: :{}", name),
            ));
        }
    }
    // `offset` and `len` default to 0, and nil is the default.
    for arg in [arg1, arg2].into_iter().flatten() {
        if !arg.is_nil() {
            arg.num2long(vm, globals)?;
        }
    }
    Ok(Value::nil())
}

///
/// ### IO#pos / IO#tell
/// - pos -> Integer
/// - tell -> Integer
///
/// Returns the current byte offset of the stream.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/pos.html]
#[monoruby_builtin]
fn io_pos(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    ensure_io_open(lfp.self_val())?;
    let mut self_ = lfp.self_val();
    flush_buffered(vm, globals, self_)?;
    let pos = self_
        .as_io_inner_mut()
        .tell_for(&globals.store, "rb_io_tell")?;
    Ok(Value::integer(pos))
}

///
/// ### IO#pos=
/// - pos=(n) -> Integer
///
/// Seeks to absolute byte offset `n`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/pos=3d.html]
#[monoruby_builtin]
fn io_pos_set(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    ensure_io_open(lfp.self_val())?;
    let n = arg0.num2long(vm, globals)?;
    let mut self_ = lfp.self_val();
    flush_buffered(vm, globals, self_)?;
    self_.as_io_inner_mut().clear_pushback();
    self_
        .as_io_inner_mut()
        .seek_for(n, 0, &globals.store, "rb_io_set_pos")?;
    Ok(Value::integer(n))
}

///
/// ### IO#rewind
/// - rewind -> 0
///
/// Seeks to the beginning of the stream.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/rewind.html]
#[monoruby_builtin]
fn io_rewind(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    ensure_io_open(lfp.self_val())?;
    let mut self_ = lfp.self_val();
    flush_buffered(vm, globals, self_)?;
    self_.as_io_inner_mut().clear_pushback();
    self_
        .as_io_inner_mut()
        .seek_for(0, 0, &globals.store, "rb_io_rewind")?;
    // `rb_io_rewind` also drops the read converter, and with it what
    // `ungetc` left converted.
    self_.as_io_inner_mut().clear_char_pending();
    let lineno = self_.as_io_inner().lineno();
    super::argf::io_rewound(globals, self_, lineno);
    self_.as_io_inner_mut().set_lineno(0);
    Ok(Value::integer(0))
}

///
/// ### IO#eof? / IO#eof
/// - eof? -> bool
/// - eof -> bool
///
/// Returns `true` when the stream cursor is past the last byte. For seekable
/// streams the test is non-destructive; for pipes/stdin a successfully read
/// byte may be consumed.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/eof.html]
#[monoruby_builtin]
fn io_eof_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let mut self_ = lfp.self_val();
    flush_before_read(vm, globals, self_)?;
    let io = self_.as_io_inner_mut();
    if io.has_buffered_data() {
        return Ok(Value::bool(false));
    }
    // Read 1 byte; if empty, we're at EOF.
    let buf = blocking_io_region(vm, globals, lfp.self_val(), libc::POLLIN, |_store| {
        lfp.self_val().as_io_inner_mut().read_eof_probe()
    })?;
    let io = self_.as_io_inner_mut();
    if buf.is_empty() {
        return Ok(Value::bool(true));
    }
    // Make the probe non-destructive: seek back where possible, and on an
    // unseekable stream (pipe/socket/stdin) unread the byte into the
    // pushback buffer. CRuby's eof? may block reading a pipe but keeps
    // what it read in the IO buffer for the next read — discarding it
    // here made `expect`'s select/eof?/getc loop lose the first byte of
    // every pattern and drain the stream without ever matching.
    if io.seek(-1, 1).is_err() {
        io.unget(&buf)?;
    }
    Ok(Value::bool(false))
}

///
/// ### IO#getbyte
/// - getbyte -> Integer | nil
///
/// Reads one byte, returning its value as an Integer or `nil` at EOF.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/getbyte.html]
#[monoruby_builtin]
fn io_getbyte(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let buf = blocking_io_region(vm, globals, lfp.self_val(), libc::POLLIN, |_store| {
        let mut self_ = lfp.self_val();
        let io = self_.as_io_inner_mut();
        io.check_byte_readable()?;
        io.read_buffered(Some(1))
    })?;
    if buf.is_empty() {
        Ok(Value::nil())
    } else {
        Ok(Value::integer(buf[0] as i64))
    }
}

/// Read one character of `enc` from the stream, as CRuby's `io_getc`
/// cuts it: a whole character, one byte of a malformed sequence, or
/// what the end of the stream left of a character. Empty at the end.
///
/// With `convert` (the internal encoding, and whether a malformed sequence
/// is replaced) the bytes are for the read converter, which wants to see
/// such a sequence up to the byte that broke it.
fn read_char_bytes(
    io: &mut IoInner,
    enc: crate::value::Encoding,
    convert: Option<(crate::value::Encoding, bool, &Store)>,
) -> Result<Vec<u8>> {
    let mut buf = io.read_buffered(Some(1))?;
    if buf.is_empty() || (buf[0] < 0x80 && enc.is_ascii_compatible()) {
        return Ok(buf);
    }
    loop {
        let settled = match (precise_mbclen(enc, &buf, 0), convert) {
            (PreciseLen::Char(_), _) => true,
            (PreciseLen::NeedMore, _) => false,
            (PreciseLen::Invalid, None) => {
                if buf.len() > 1 {
                    io.unget(&buf[1..])?;
                    buf.truncate(1);
                }
                true
            }
            // The transcoder can still be in the middle of what it takes
            // for one sequence.
            (PreciseLen::Invalid, Some((intl, replaces, store))) => {
                let tail = super::encoding::malformed_tail(&buf, enc, intl, store);
                // An error names the bytes that broke the sequence; a
                // replacement leaves them to be read again.
                if let Some(again @ 1..) = tail
                    && replaces
                {
                    let end = buf.len() - again;
                    io.unget(&buf[end..])?;
                    buf.truncate(end);
                }
                tail.is_some()
            }
        };
        if settled {
            return Ok(buf);
        }
        match io.read_buffered(Some(1)) {
            Ok(next) if next.is_empty() => return Ok(buf),
            Ok(next) => buf.extend_from_slice(&next),
            Err(err) => {
                // The interrupted read is run again from the character's
                // first byte.
                if err.is_signal_interrupt() || err.is_would_block_interrupt() {
                    let _ = io.unget(&buf);
                }
                return Err(err);
            }
        }
    }
}

///
/// ### IO#getc
/// - getc -> String | nil
///
/// Reads one character in the stream's external encoding and returns it
/// as a String (transcoded to the internal encoding when one is set),
/// or `nil` at EOF.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/getc.html]
#[monoruby_builtin]
fn io_getc(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    read_char(vm, globals, lfp.self_val())
}

/// The next character of `self_`, `nil` at its end.
fn read_char(vm: &mut Executor, globals: &mut Globals, self_: Value) -> Result<Value> {
    flush_before_read(vm, globals, self_)?;
    let mut io = self_;
    let (ext, intl) = io_encodings(globals, self_);
    // The encoding of what is read: the internal one when the reads
    // convert.
    let enc = match intl {
        Some(i) if read_converts(ext, intl) => i,
        _ => ext,
    };
    let tagged = |bytes: Vec<u8>| {
        let mut s = Value::string_from_vec(bytes);
        s.as_rstring_inner_mut().set_encoding(enc);
        s
    };
    let in_steps = reads_in_steps(ext, intl, io.as_io_inner().universal_newline()).is_some();
    loop {
        // A character `ungetc` left converted comes out as it was given,
        // and so does one that was converted ahead.
        if self_.as_io_inner().char_pending_len() > 0 {
            let c = io
                .as_io_inner_mut()
                .take_pending_char(|text| char_width_at(enc, text));
            return Ok(tagged(c));
        }
        if in_steps {
            if !fill_chars(vm, globals, self_, (ext, enc), Fill::Char)? {
                return Ok(Value::nil());
            }
            continue;
        }
        let replaces = enc != ext
            && io_ecopts(globals, self_).flags & super::encoding::IO_INVALID_REPLACE != 0;
        let mut buf = blocking_io_region(vm, globals, self_, libc::POLLIN, |store| {
            let convert = (enc != ext).then_some((enc, replaces, store));
            read_char_bytes(io.as_io_inner_mut(), ext, convert)
        })?;
        if buf == b"\r" && self_.as_io_inner().universal_newline() {
            // The decorator holds the `"\r"` until the next byte says
            // whether it was a `"\r\n"`; either way it reads as `"\n"`.
            let next = blocking_io_region(vm, globals, self_, libc::POLLIN, |_store| {
                io.as_io_inner_mut().read_buffered(Some(1))
            })?;
            if !next.is_empty() && next != b"\n" {
                io.as_io_inner_mut().unget(&next)?;
            }
            buf = b"\n".to_vec();
        }
        let at_end = buf.is_empty();
        let c = if at_end {
            None
        } else {
            Some(read_conv(vm, globals, self_, buf, &[], ext, intl)?)
        };
        let c = xml_piece(globals, self_, c, (ext, intl), false, Some(1))?;
        let Some(mut c) = c else {
            return Ok(Value::nil());
        };
        let text = c.as_rstring_inner().as_bytes();
        if text.is_empty() {
            // Replaced by nothing: the next character is the answer.
            if at_end {
                return Ok(Value::nil());
            }
            continue;
        }
        // A malformed sequence and what broke it can be two characters.
        let width = char_width_at(enc, text);
        if enc != ext && width < text.len() {
            let text = text.to_vec();
            io.as_io_inner_mut().restore_char_pending(&text[width..]);
            c = tagged(text[..width].to_vec());
        }
        return Ok(c);
    }
}

///
/// ### IO#ungetbyte
/// - ungetbyte(string or integer) -> nil
///
/// Pushes bytes back so the next read returns them first. An Integer is
/// reduced modulo 256 (never raises RangeError); `nil` is a no-op.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/ungetbyte.html]
#[monoruby_builtin]
fn io_ungetbyte(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg: Value,
) -> Result<Value> {
    if arg.is_nil() {
        return Ok(Value::nil());
    }
    let bytes = if arg.is_integer() {
        vec![(arg.coerce_to_pack_u64(vm, globals)? & 0xff) as u8]
    } else {
        // Raw bytes, not `coerce_to_string`'s `\xHH` rendering.
        match arg.is_rstring_inner() {
            Some(inner) => inner.as_bytes().to_vec(),
            None => arg
                .coerce_to_rstring(vm, globals)?
                .as_bytes()
                .to_vec(),
        }
    };
    if !lfp.self_val().as_io_inner().is_closed() {
        lfp.self_val().as_io_inner().check_byte_readable()?;
    }
    lfp.self_val().as_io_inner_mut().unget(&bytes)?;
    Ok(Value::nil())
}

///
/// ### IO#ungetc
/// - ungetc(string or integer) -> nil
///
/// Pushes a character back so the next read returns it first. An Integer
/// is interpreted as a codepoint.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/ungetc.html]
#[monoruby_builtin]
fn io_ungetc(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg: Value,
) -> Result<Value> {
    if arg.is_nil() {
        return Err(MonorubyErr::typeerr(
            "no implicit conversion of nil into Integer",
        ));
    }
    // Reads that convert (an internal encoding, or the universal newline
    // decorator) take a pushed-back character as already converted.
    let (ext, intl) = io_encodings(globals, lfp.self_val());
    let converts = read_converts(ext, intl);
    let converted = converts || lfp.self_val().as_io_inner().universal_newline();
    let bytes = if arg.is_integer() {
        let cp = (arg.coerce_to_pack_u64(vm, globals)? & 0xffff_ffff) as u32;
        // CRuby's `rb_io_ungetc` builds the character in the stream's
        // read encoding (`io_read_encoding`: the internal one when the
        // reads convert, otherwise the external one), so `ungetc(130)` on
        // an IBM437 stream pushes the single byte 130, not U+0082's UTF-8
        // form.
        let enc = match intl {
            Some(i) if converts => Some(i),
            _ => io_external_encoding(globals, lfp.self_val()),
        };
        match enc {
            Some(e) if !e.is_utf8_compatible() && cp < 0x100 => vec![cp as u8],
            _ => match char::from_u32(cp) {
                Some(c) => c.to_string().into_bytes(),
                None => vec![cp as u8],
            },
        }
    } else {
        // The raw bytes: `coerce_to_string` renders a non-UTF-8 String
        // through `\xHH` escapes, which would push those characters
        // back instead of the bytes they stand for.
        match arg.is_rstring_inner() {
            Some(inner) => inner.as_bytes().to_vec(),
            None => arg
                .coerce_to_rstring(vm, globals)?
                .as_bytes()
                .to_vec(),
        }
    };
    lfp.self_val()
        .as_io_inner_mut()
        .unget_char(&bytes, converted)?;
    Ok(Value::nil())
}

/// The stream's resolved external `Encoding`, or `None` when it has
/// none (a write-only stream, or one explicitly set to nil).
fn io_external_encoding(globals: &mut Globals, io: Value) -> Option<crate::value::Encoding> {
    let obj = read_io_encoding(globals, io, false);
    if obj.is_nil() {
        return None;
    }
    enc_obj_to_enum(globals, obj)
}

///
/// ### IO#sysseek
/// - sysseek(offset, whence = IO::SEEK_SET) -> Integer
///
/// Seeks via `lseek(2)` directly, bypassing any user-space buffering.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/sysseek.html]
#[monoruby_builtin]
fn io_sysseek(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    ensure_io_open(lfp.self_val())?;
    // As for `sysread`: seeking the fd under a non-empty read buffer
    // would silently drop the bytes it holds.
    if lfp.self_val().as_io_inner().read_data_buffered() {
        return Err(MonorubyErr::ioerr("sysseek for buffered IO"));
    }
    let offset = arg0.num2long(vm, globals)?;
    let whence = parse_whence(vm, globals, arg1)?;
    let mut self_ = lfp.self_val();
    let pos = self_
        .as_io_inner_mut()
        .seek(offset, whence)
        .map_err(|e| self_.as_io_inner().errno_for(&globals.store, &e, "rb_io_sysseek"))?;
    Ok(Value::integer(pos as i64))
}

/// Parse a `whence` argument for `#seek` / `#sysseek`: an Integer
/// (`IO::SEEK_SET` = 0, `IO::SEEK_CUR` = 1, `IO::SEEK_END` = 2) or one of
/// the symbols `:SET` / `:START` / `:BEGIN` / `:CUR` / `:END`.
fn parse_whence(vm: &mut Executor, globals: &mut Globals, arg: Option<Value>) -> Result<i32> {
    match arg {
        None => Ok(0),
        Some(v) => {
            if let Some(sym) = v.try_symbol() {
                let name = sym.get_name();
                match name.as_str() {
                    "SET" | "START" | "BEGIN" => Ok(0),
                    "CUR" => Ok(1),
                    "END" => Ok(2),
                    // CRuby falls through to #to_int for unknown symbols.
                    _ => Err(MonorubyErr::typeerr(
                        "no implicit conversion of Symbol into Integer",
                    )),
                }
            } else {
                Ok(v.num2long(vm, globals)? as i32)
            }
        }
    }
}

///
/// ### IO#lineno
/// - lineno -> Integer
///
/// Returns the current line number: incremented by each `gets`/`readline`
/// (and the default-separator `each_line`), reset to 0 by `rewind`, and
/// overridable via `lineno=`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/lineno.html]
#[monoruby_builtin]
fn io_lineno(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    lfp.self_val().as_io_inner().ensure_readable()?;
    Ok(Value::integer(lfp.self_val().as_io_inner().lineno()))
}

///
/// ### IO#lineno=
/// - lineno=(n) -> Integer
///
/// Stores `n` as the value returned by subsequent `lineno` reads.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/lineno=3d.html]
#[monoruby_builtin]
fn io_lineno_set(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    lfp.self_val().as_io_inner().ensure_readable()?;
    let n = arg0.num2long(vm, globals)?;
    if n > i32::MAX as i64 || n < i32::MIN as i64 {
        return Err(MonorubyErr::rangeerr(format!(
            "integer {n} too big to convert to `int'"
        )));
    }
    lfp.self_val().as_io_inner_mut().set_lineno(n);
    Ok(Value::integer(n))
}

///
/// ### IO#path / IO#to_path
/// - path -> String | nil
/// - to_path -> String | nil
///
/// Returns the path associated with the IO, the pseudo-path for the
/// standard streams (`<STDIN>` etc.), or `nil` for pipes/`popen`/raw fds
/// without an explicit `path:` and for closed streams.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/path.html]
#[monoruby_builtin]
fn io_path(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let io = lfp.self_val();
    if let Some((bytes, enc)) = io.as_io_inner().path_raw() {
        return Ok(super::file::path_value(bytes, *enc));
    }
    Ok(match io.as_io_inner().path() {
        Some(p) => Value::string(p),
        None => Value::nil(),
    })
}

///
/// ### IO#fsync
/// - fsync -> 0
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/fsync.html]
#[monoruby_builtin]
fn io_fsync(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    flush_buffered(vm, globals, lfp.self_val())?;
    let ret = lfp.self_val().as_io_inner_mut().fsync(false, &globals.store)?;
    Ok(Value::integer(ret as i64))
}

///
/// ### IO#fdatasync
/// - fdatasync -> 0
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/fdatasync.html]
#[monoruby_builtin]
fn io_fdatasync(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    flush_buffered(vm, globals, lfp.self_val())?;
    let ret = lfp.self_val().as_io_inner_mut().fsync(true, &globals.store)?;
    Ok(Value::integer(ret as i64))
}

///
/// ### IO#close_on_exec?
/// - close_on_exec? -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/close_on_exec=3f.html]
#[monoruby_builtin]
fn io_close_on_exec_(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(Value::bool(lfp.self_val().as_io_inner().close_on_exec()?))
}

///
/// ### IO#close_on_exec=
/// - close_on_exec = bool -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/close_on_exec=3d.html]
#[monoruby_builtin]
fn io_close_on_exec_set(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    v: Value,
) -> Result<Value> {
    lfp.self_val().as_io_inner().set_close_on_exec(v.as_bool())?;
    Ok(v)
}

/// ### IO#write
///
/// - write(*str) -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/write.html]
#[monoruby_builtin]
fn io_write_method(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] args: Array,
) -> Result<Value> {
    let mut total = 0i64;
    for v in args.iter().cloned() {
        let bytes = bytes_for_write(vm, globals, lfp.self_val(), v)?;
        total += bytes.len() as i64;
        write_region(vm, globals, lfp.self_val(), &bytes)?;
    }
    Ok(Value::integer(total))
}

/// ### IO#syswrite
///
/// - syswrite(string) -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/syswrite.html]
#[monoruby_builtin]
fn io_syswrite(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    // `rb_io_syswrite` checks writability up front, whatever the length.
    lfp.self_val().as_io_inner().ensure_writable()?;
    // CRuby warns (rather than raising) when a buffered `IO#write` has
    // not reached the kernel yet: `syswrite` would land before it.
    if lfp.self_val().as_io_inner().write_data_buffered() {
        vm.ruby_warn_caller(globals, "warning: syswrite for buffered IO")?;
    }
    let mut self_ = lfp.self_val();
    let io = self_.as_io_inner_mut();
    let bytes = if let Some(b) = arg0.try_bytes() {
        b.to_vec()
    } else {
        let s = vm.to_s(globals, arg0)?;
        s.into_bytes()
    };
    io.give_back_read_ahead();
    // One write(2), which is the fiber scheduler's where it defines
    // `io_write`: what it wrote is the answer, short or not.
    if !bytes.is_empty()
        && let Some(scheduler) = scheduler_defining(vm, globals, "io_write")?
    {
        return scheduler_write_at(
            vm,
            globals,
            self_,
            scheduler,
            &bytes,
            None,
            "rb_io_syswrite",
        );
    }
    let written = plain_io_region(vm, globals, self_, libc::POLLOUT, Limit::Call, |store| {
        let fd = self_.as_io_inner().wait_fd_for(libc::POLLOUT)?;
        loop {
            // SAFETY: fd is a valid file descriptor, bytes is a valid buffer.
            let written =
                unsafe { libc::write(fd, bytes.as_ptr() as *const libc::c_void, bytes.len()) };
            if written >= 0 {
                return Ok(written);
            }
            let err = std::io::Error::last_os_error();
            match err.kind() {
                // Signal handlers are installed without SA_RESTART: the
                // region runs the poll point and comes back.
                std::io::ErrorKind::Interrupted => {
                    if crate::codegen::signal_table::PENDING_SIGNALS
                        .load(std::sync::atomic::Ordering::Relaxed)
                        != 0
                    {
                        return Err(MonorubyErr::signal_interrupt());
                    }
                }
                std::io::ErrorKind::WouldBlock => return Err(MonorubyErr::would_block_interrupt()),
                _ => {
                    return Err(self_
                        .as_io_inner()
                        .errno_for(store, &err, "rb_io_syswrite"));
                }
            }
        }
    })?;
    Ok(Value::integer(written as i64))
}

/// One system call on the descriptor of `io` that waits for `events`:
/// retried on `EINTR` once the interrupts ran. The stream's buffers and a fiber scheduler's `io_read` /
/// `io_write` have no part in it.
fn raw_fd_call(
    vm: &mut Executor,
    globals: &mut Globals,
    io: Value,
    events: i16,
    func: &str,
    mut call: impl FnMut(i32) -> isize,
) -> Result<usize> {
    // A descriptor that is non-blocking by itself (a pipe, a socket,
    // `nonblock = true`) answers `EAGAIN`, as in CRuby: `IO::Buffer#read`
    // is then `-EAGAIN`, which a scheduler's `io_read` hands back, and
    // the read waits by `io_wait`. What is waited out here is only the
    // flag the region sets for the sake of the other threads.
    let own_nonblock = io.as_io_inner().wait_fd_for(events).is_ok_and(|fd| {
        // SAFETY: reads the flags of a descriptor of this stream.
        let flags = unsafe { libc::fcntl(fd, libc::F_GETFL) };
        flags >= 0 && flags & libc::O_NONBLOCK != 0
    });
    plain_io_region(vm, globals, io, events, Limit::Never, |store| {
        let fd = io.as_io_inner().wait_fd_for(events)?;
        let n = call(fd);
        if n >= 0 {
            return Ok(n as usize);
        }
        let err = std::io::Error::last_os_error();
        match err.kind() {
            std::io::ErrorKind::Interrupted => Err(MonorubyErr::signal_interrupt()),
            std::io::ErrorKind::WouldBlock if !own_nonblock => {
                Err(MonorubyErr::would_block_interrupt())
            }
            _ => Err(io.as_io_inner().errno_for(store, &err, func)),
        }
    })
}

///
/// ### IO#__read_raw
///
/// - __read_raw(maxlen) -> String
///
/// One `read(2)` of at most `maxlen` bytes from the descriptor, past
/// whatever the stream has buffered; empty at the end of the stream.
/// What `IO::Buffer#read` reads with (CRuby's `io_buffer_read_internal`).
///
#[monoruby_builtin]
fn io_read_raw(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    maxlen: i64,
) -> Result<Value> {
    let self_ = lfp.self_val();
    self_.as_io_inner().ensure_readable()?;
    let mut buf = vec![0u8; maxlen.max(0) as usize];
    let n = raw_fd_call(vm, globals, self_, libc::POLLIN, "read", |fd| {
        // SAFETY: `buf` has room for its length.
        unsafe { libc::read(fd, buf.as_mut_ptr().cast(), buf.len()) }
    })?;
    buf.truncate(n);
    Ok(Value::bytes(buf))
}

///
/// ### IO#__write_raw
///
/// - __write_raw(string) -> Integer
///
/// One `write(2)` of `string` to the descriptor, past whatever the stream
/// has buffered; how many bytes were written. What `IO::Buffer#write`
/// writes with (CRuby's `io_buffer_write_internal`).
///
#[monoruby_builtin]
fn io_write_raw(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    string: Value,
) -> Result<Value> {
    let self_ = lfp.self_val();
    self_.as_io_inner().ensure_writable()?;
    let bytes = string.expect_bytes(&globals.store)?.to_vec();
    let n = raw_fd_call(vm, globals, self_, libc::POLLOUT, "write", |fd| {
        // SAFETY: `bytes` is that long.
        unsafe { libc::write(fd, bytes.as_ptr().cast(), bytes.len()) }
    })?;
    Ok(Value::integer(n as i64))
}

/// The output buffer argument of a read that goes around the IO's own
/// buffer (`pread`, `sysread`, `readpartial`, `read_nonblock`): CRuby's
/// `io_setstrbuf`, which converts it (`to_str`) and makes it modifiable
/// (`rb_str_modify`: a frozen or temporarily locked String is refused)
/// before anything is read.
fn read_outbuf(
    vm: &mut Executor,
    globals: &mut Globals,
    arg: Option<Value>,
) -> Result<Option<Value>> {
    let Some(arg) = arg.filter(|v| !v.is_nil()) else {
        return Ok(None);
    };
    let mut buf = arg.coerce_to_rstring(vm, globals)?.as_val();
    if buf.is_chilled() {
        // A String `to_str` made is referenced only from here, and the
        // chilled String's warning can run Ruby.
        vm.with_temp_scope(|vm| {
            vm.temp_push(buf);
            buf.ensure_string_mutable(vm, globals)
        })?;
    } else {
        buf.ensure_str_unlocked_and_unfrozen(&globals.store)?;
    }
    Ok(Some(buf))
}

///
/// ### IO#pread
/// - pread(maxlen, offset) -> String
/// - pread(maxlen, offset, out_buffer) -> out_buffer
///
/// Reads `maxlen` bytes starting at `offset` without changing the
/// stream's file position (pread(2)).
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/pread.html]
#[monoruby_builtin]
fn io_pread(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
    arg2: Option<Value>,
) -> Result<Value> {
    // CRuby reads the length with NUM2SIZET, so a Bignum that does not
    // fit is named after `unsigned long long`; one that does but exceeds
    // a `long` is the negative size below, like a negative Fixnum.
    let maxlen = match arg0.unpack() {
        RV::BigInt(b) if b.bits() > 64 => {
            return Err(MonorubyErr::rangeerr(
                "bignum too big to convert into 'unsigned long long'",
            ));
        }
        RV::BigInt(b) if *b < num::BigInt::from(i64::MIN) => {
            return Err(MonorubyErr::rangeerr(
                "bignum out of range of unsigned long long",
            ));
        }
        RV::BigInt(_) => -1,
        _ => arg0.coerce_to_int_i64(vm, globals)?,
    };
    if maxlen < 0 {
        return Err(MonorubyErr::argumenterr(
            "negative string size (or size too big)",
        ));
    }
    let offset = arg1.num2long(vm, globals)?;
    // Coerce the optional output buffer to a String up front (via
    // #to_str) so a non-String buffer raises before any I/O. CRuby
    // fills and returns the coerced String, not the original arg.
    let buffer = read_outbuf(vm, globals, arg2)?;
    lfp.self_val().as_io_inner().ensure_readable()?;
    lfp.self_val().as_io_inner().check_byte_readable()?;
    // A positional read goes to the fd directly, so anything still sitting
    // in the write buffer has to land first or `pread` reads stale bytes
    // (CRuby flushes via `rb_io_check_char_readable`).
    flush_before_read_into(vm, globals, lfp.self_val(), buffer)?;

    // maxlen == 0: return "" (or the buffer unchanged) without
    // touching the file — the offset is ignored even if out of range.
    if maxlen == 0 {
        return Ok(match buffer {
            Some(v) => v,
            None => Value::string_from_vec(vec![]),
        });
    }

    let fd = lfp.self_val().as_io_inner().fileno()?;
    let mut buf = vec![0u8; maxlen as usize];
    // In a non-blocking fiber whose scheduler defines `io_pread`, the
    // read is the scheduler's (`rb_fiber_scheduler_io_pread_memory`).
    let n = if let Some(scheduler) = scheduler_defining(vm, globals, "io_pread")? {
        let io = lfp.self_val();
        let fed = vm.with_temp_scope(|vm| {
            if let Some(b) = buffer {
                vm.temp_push(b);
            }
            loop {
                if let Some(fed) =
                    scheduler_read(vm, globals, io, scheduler, buf.len(), Some(offset))?
                {
                    break Ok(fed);
                }
            }
        })?;
        match fed {
            Fed::Data(bytes) => {
                buf[..bytes.len()].copy_from_slice(&bytes);
                bytes.len() as isize
            }
            Fed::Fail(errno) => {
                let err = std::io::Error::from_raw_os_error(errno);
                return Err(io
                    .as_io_inner()
                    .errno_for(&globals.store, &err, "rb_io_pread"));
            }
        }
    } else {
        // SAFETY: fd is valid, buf has `maxlen` bytes of capacity.
        let n = unsafe {
            libc::pread(
                fd,
                buf.as_mut_ptr() as *mut libc::c_void,
                maxlen as usize,
                offset as libc::off_t,
            )
        };
        if n < 0 {
            let err = std::io::Error::last_os_error();
            return Err(lfp.self_val().as_io_inner().errno_for(&globals.store, &err, "rb_io_pread"));
        }
        n
    };
    if n == 0 {
        // CRuby empties the caller's buffer before raising at EOF.
        if let Some(mut v) = buffer {
            v.ensure_not_frozen(&globals.store)?;
            let enc = v.as_rstring_inner().encoding();
            *v.as_rstring_inner_mut() = RStringInner::from_encoding(&[], enc);
        }
        return Err(MonorubyErr::eoferr(&globals.store, "end of file reached"));
    }
    buf.truncate(n as usize);
    match buffer {
        Some(mut v) => {
            // Preserve the supplied buffer's encoding (CRuby contract).
            let enc = v.as_rstring_inner().encoding();
            *v.as_rstring_inner_mut() = RStringInner::from_encoding(&buf, enc);
            Ok(v)
        }
        None => Ok(Value::bytes(buf)),
    }
}

///
/// ### IO#pwrite
/// - pwrite(string, offset) -> Integer
///
/// Writes `string` at `offset` without changing the stream's file
/// position (pwrite(2)); returns the number of bytes written.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/pwrite.html]
#[monoruby_builtin]
fn io_pwrite(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
) -> Result<Value> {
    let bytes = if let Some(b) = arg0.try_bytes() {
        b.to_vec()
    } else {
        vm.to_s(globals, arg0)?.into_bytes()
    };
    let offset = arg1.num2long(vm, globals)?;
    // CRuby's `rb_io_pwrite` leaves the write buffer alone: the
    // positional write goes straight to the fd, and buffered bytes land
    // at the stream's own offset when they are flushed.
    let mut self_ = lfp.self_val();
    self_.as_io_inner().ensure_writable()?;
    self_.as_io_inner_mut().give_back_read_ahead();
    let fd = self_.as_io_inner().fileno()?;
    // The scheduler's in a non-blocking fiber, where it defines
    // `io_pwrite` (`rb_fiber_scheduler_io_pwrite_memory`).
    if !bytes.is_empty()
        && let Some(scheduler) = scheduler_defining(vm, globals, "io_pwrite")?
    {
        return scheduler_write_at(
            vm,
            globals,
            self_,
            scheduler,
            &bytes,
            Some(offset),
            "rb_io_pwrite",
        );
    }
    // SAFETY: fd is valid, bytes is a valid buffer of `bytes.len()`.
    let n = unsafe {
        libc::pwrite(
            fd,
            bytes.as_ptr() as *const libc::c_void,
            bytes.len(),
            offset as libc::off_t,
        )
    };
    if n < 0 {
        let err = std::io::Error::last_os_error();
        return Err(lfp
            .self_val()
            .as_io_inner()
            .errno_for(&globals.store, &err, "rb_io_pwrite"));
    }
    Ok(Value::integer(n as i64))
}

///
/// ### IO#sysread
/// - sysread(maxlen) -> String
/// - sysread(maxlen, outbuf) -> outbuf
///
/// Low-level read of up to `maxlen` bytes via a single underlying
/// read. Raises `EOFError` at end of file.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/sysread.html]
#[monoruby_builtin]
fn io_sysread(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    maxlen: i64,
    arg1: Option<Value>,
) -> Result<Value> {
    if maxlen < 0 {
        // `rb_io_sysread` has no check of its own: the message is the
        // buffer's (`io_setstrbuf` → `rb_str_new`).
        return Err(MonorubyErr::argumenterr(
            "negative string size (or size too big)",
        ));
    }
    let buffer = read_outbuf(vm, globals, arg1)?;
    if lfp.self_val().as_io_inner().is_closed() {
        return Err(lfp.self_val().as_io_inner().closed_error());
    }
    lfp.self_val().as_io_inner().check_byte_readable()?;
    // `rb_io_sysread` refuses to read past what the buffered path has
    // already taken from the fd (or what `ungetc` pushed back): the two
    // views of the stream position would disagree.
    if lfp.self_val().as_io_inner().read_data_buffered() {
        return Err(MonorubyErr::ioerr("sysread for buffered IO"));
    }
    if maxlen == 0 {
        // CRuby returns "" — and leaves a supplied buffer untouched.
        return Ok(match buffer {
            Some(v) => v,
            None => Value::string_from_vec(vec![]),
        });
    }
    // A buffer `to_str` made is referenced only by `buffer`, and the read
    // can park the thread (letting another thread collect) or run signal
    // handlers: keep it on the temp stack across the read.
    let buf = vm.with_temp_scope(|vm| {
        if let Some(b) = buffer {
            vm.temp_push(b);
        }
        if let Some(scheduler) = current_scheduler(vm)
            && let Some(bytes) =
                scheduler_sysread(vm, globals, lfp.self_val(), scheduler, maxlen as usize)?
        {
            return Ok(bytes);
        }
        partial_read_region(vm, globals, lfp.self_val(), |_store| {
            lfp.self_val().as_io_inner_mut().sysread(maxlen as usize)
        })
    })?;
    if buf.is_empty() {
        if let Some(mut v) = buffer {
            let enc = v.as_rstring_inner().encoding();
            *v.as_rstring_inner_mut() = RStringInner::from_encoding(&[], enc);
        }
        return Err(MonorubyErr::eoferr(&globals.store, "end of file reached"));
    }
    match buffer {
        Some(mut v) => {
            let enc = v.as_rstring_inner().encoding();
            *v.as_rstring_inner_mut() = RStringInner::from_encoding(&buf, enc);
            Ok(v)
        }
        None => Ok(Value::bytes(buf)),
    }
}

///
/// ### IO#readpartial
/// - readpartial(maxlen, outbuf = nil) -> String | outbuf
///
/// Reads at most `maxlen` bytes, returning as soon as any data is
/// available (blocking only when nothing is buffered yet). Raises
/// `EOFError` at end of file. Reads through the buffered reader, so
/// ungetc pushback and already-buffered bytes are honoured.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/readpartial.html]
#[monoruby_builtin]
fn io_readpartial(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    maxlen: i64,
    arg1: Option<Value>,
) -> Result<Value> {
    if maxlen < 0 {
        return Err(MonorubyErr::argumenterr(format!(
            "negative length {maxlen} given"
        )));
    }
    let buffer = read_outbuf(vm, globals, arg1)?;
    if lfp.self_val().as_io_inner().is_closed() {
        return Err(lfp.self_val().as_io_inner().closed_error());
    }
    lfp.self_val().as_io_inner().check_byte_readable()?;
    if maxlen == 0 {
        flush_before_read_into(vm, globals, lfp.self_val(), buffer)?;
        // CRuby's readpartial(0) clears and returns a supplied buffer.
        return Ok(match buffer {
            Some(mut v) => {
                let enc = v.as_rstring_inner().encoding();
                *v.as_rstring_inner_mut() = RStringInner::from_encoding(&[], enc);
                v
            }
            None => Value::string_from_vec(vec![]),
        });
    }
    // A buffer `to_str` made is referenced only by `buffer`, and the read
    // can park the thread (letting another thread collect) or run signal
    // handlers: keep it on the temp stack across the read.
    let buf = vm.with_temp_scope(|vm| {
        if let Some(b) = buffer {
            vm.temp_push(b);
        }
        partial_read_region(vm, globals, lfp.self_val(), |store| {
            lfp.self_val()
                .as_io_inner_mut()
                .readpartial(maxlen as usize, store)
        })
    })?;
    if buf.is_empty() {
        if let Some(mut v) = buffer {
            let enc = v.as_rstring_inner().encoding();
            *v.as_rstring_inner_mut() = RStringInner::from_encoding(&[], enc);
        }
        return Err(MonorubyErr::eoferr(&globals.store, "end of file reached"));
    }
    match buffer {
        Some(mut v) => {
            let enc = v.as_rstring_inner().encoding();
            *v.as_rstring_inner_mut() = RStringInner::from_encoding(&buf, enc);
            Ok(v)
        }
        None => Ok(Value::bytes(buf)),
    }
}

/// Resolve a nested `IO::<name>` exception class id (for the
/// `*WaitReadable` / `*WaitWritable` classes defined in startup.rb).
/// Shared with the socket builtins' `*_nonblock` methods.
pub(super) fn io_wait_class(globals: &Globals, name: &str) -> Option<ClassId> {
    let io = globals
        .store
        .get_constant_noautoload(OBJECT_CLASS, IdentId::get_id("IO"))?
        .is_class_or_module()?;
    globals
        .store
        .get_constant(io.id(), IdentId::get_id(name))?
        .loaded_value()?
        .is_class_or_module()
        .map(|m| m.id())
}

///
/// ### IO#read_nonblock
/// - read_nonblock(maxlen, outbuf = nil, exception: true) -> String | outbuf | :wait_readable | nil
///
/// A single non-blocking read. When the read would block: raises
/// `IO::EAGAINWaitReadable` (default) or returns `:wait_readable`
/// (`exception: false`). At end of file: raises `EOFError` (default)
/// or returns `nil`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/read_nonblock.html]
/// Validate the `exception:` keyword of `read_nonblock`/`write_nonblock`:
/// CRuby (`rb_opts_exception_p`) accepts only literal `true`/`false` and
/// raises ArgumentError otherwise — before any IO is attempted, so the
/// ArgumentError takes precedence over EOF/closed-stream conditions.
fn nonblock_exception_kw(store: &Store, v: Option<Value>) -> Result<bool> {
    let Some(v) = v else { return Ok(true) };
    if v == Value::bool(true) {
        Ok(true)
    } else if v == Value::bool(false) {
        Ok(false)
    } else {
        Err(MonorubyErr::argumenterr(format!(
            "expected true or false as exception: {}",
            v.inspect(store)
        )))
    }
}

#[monoruby_builtin]
fn io_read_nonblock(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    maxlen: i64,
    arg1: Option<Value>,
    #[kw(exception)] exception_: Option<Value>,
) -> Result<Value> {
    if maxlen < 0 {
        return Err(MonorubyErr::argumenterr(format!(
            "negative length {} given",
            maxlen
        )));
    }
    let buffer = read_outbuf(vm, globals, arg1)?;
    // `exception:` keyword is at slot 2 (positional max 2).
    let exception = nonblock_exception_kw(&globals.store, exception_)?;
    if lfp.self_val().as_io_inner().is_closed() {
        return Err(lfp.self_val().as_io_inner().closed_error());
    }
    lfp.self_val().as_io_inner().check_byte_readable()?;
    flush_before_read_into(vm, globals, lfp.self_val(), buffer)?;
    if maxlen == 0 {
        // CRuby clears the supplied buffer and hands it back.
        return Ok(match buffer {
            Some(mut v) => {
                let enc = v.as_rstring_inner().encoding();
                *v.as_rstring_inner_mut() = RStringInner::from_encoding(&[], enc);
                v
            }
            None => Value::string_from_vec(vec![]),
        });
    }
    let mut self_ = lfp.self_val();
    // What is buffered is answered with no read, so with no hook.
    let scheduler = if current_scheduler(vm).is_some() && !self_.as_io_inner().has_buffered_data() {
        scheduler_defining(vm, globals, "io_read")?
    } else {
        None
    };
    let mut outcome = self_.as_io_inner_mut().read_nonblock(
        maxlen as usize,
        &globals.store,
        scheduler.is_none(),
    )?;
    if let NonblockRead::Unbuffered = outcome
        && let Some(scheduler) = scheduler
    {
        // The one read is the fiber scheduler's: what it answers is the
        // outcome, with nothing waited for.
        outcome = match scheduler_read_once(vm, globals, self_, scheduler, maxlen as usize, None)? {
            Ok(data) if data.is_empty() => NonblockRead::Eof,
            Ok(data) => NonblockRead::Data(data),
            Err(libc::EAGAIN) => NonblockRead::WouldBlock,
            Err(errno) => {
                let err = std::io::Error::from_raw_os_error(errno);
                return Err(self_.as_io_inner().errno_for(
                    &globals.store,
                    &err,
                    "io_read_nonblock",
                ));
            }
        };
    }
    match outcome {
        NonblockRead::Unbuffered => unreachable!(),
        NonblockRead::Data(buf) => match buffer {
            Some(mut v) => {
                let enc = v.as_rstring_inner().encoding();
                *v.as_rstring_inner_mut() = RStringInner::from_encoding(&buf, enc);
                Ok(v)
            }
            None => Ok(Value::bytes(buf)),
        },
        NonblockRead::Eof => {
            // CRuby empties a supplied buffer before signalling EOF.
            if let Some(mut v) = buffer {
                let enc = v.as_rstring_inner().encoding();
                *v.as_rstring_inner_mut() = RStringInner::from_encoding(&[], enc);
            }
            if exception {
                Err(MonorubyErr::eoferr(&globals.store, "end of file reached"))
            } else {
                Ok(Value::nil())
            }
        }
        NonblockRead::WouldBlock => {
            if exception {
                let cid = io_wait_class(globals, "EAGAINWaitReadable")
                    .ok_or_else(|| MonorubyErr::ioerr("IO::EAGAINWaitReadable not defined"))?;
                Err(MonorubyErr::new(
                    MonorubyErrKind::Other(cid),
                    "Resource temporarily unavailable - read would block".to_string(),
                ))
            } else {
                Ok(Value::symbol(IdentId::get_id("wait_readable")))
            }
        }
    }
}

///
/// ### IO#write_nonblock
/// - write_nonblock(string, exception: true) -> Integer | :wait_writable
///
/// A single non-blocking write; returns the number of bytes written.
/// When the write would block: raises `IO::EAGAINWaitWritable`
/// (default) or returns `:wait_writable` (`exception: false`).
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/write_nonblock.html]
#[monoruby_builtin]
fn io_write_nonblock(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    #[kw(exception)] exception_: Option<Value>,
) -> Result<Value> {
    let bytes = if let Some(b) = arg0.try_bytes() {
        b.to_vec()
    } else {
        vm.to_s(globals, arg0)?.into_bytes()
    };
    // `exception:` keyword is at slot 1 (positional max 1).
    let exception = nonblock_exception_kw(&globals.store, exception_)?;
    if lfp.self_val().as_io_inner().is_closed() {
        return Err(lfp.self_val().as_io_inner().closed_error());
    }
    // CRuby's `io_fflush`, which waits: what is written here must not
    // overtake what is buffered.
    if lfp.self_val().as_io_inner().is_writable() {
        flush_buffered(vm, globals, lfp.self_val())?;
    }
    let outcome = lfp
        .self_val()
        .as_io_inner_mut()
        .write_nonblock(&bytes, &globals.store)?;
    match outcome {
        NonblockWrite::Written(n) => Ok(Value::integer(n as i64)),
        NonblockWrite::WouldBlock => {
            if exception {
                let cid = io_wait_class(globals, "EAGAINWaitWritable")
                    .ok_or_else(|| MonorubyErr::ioerr("IO::EAGAINWaitWritable not defined"))?;
                Err(MonorubyErr::new(
                    MonorubyErrKind::Other(cid),
                    "Resource temporarily unavailable - write would block".to_string(),
                ))
            } else {
                Ok(Value::symbol(IdentId::get_id("wait_writable")))
            }
        }
    }
}

#[inline(always)]
fn is_io(v: Value) -> bool {
    v.try_rvalue().is_some_and(|rv| rv.ty() == ObjTy::IO)
}

/// CRuby's `rb_io_get_io`: `v` when it is an IO, otherwise what its
/// `#to_io` answers, which has to be one.
#[inline(always)]
fn io_get_io(vm: &mut Executor, globals: &mut Globals, v: Value) -> Result<Value> {
    if is_io(v) {
        return Ok(v);
    }
    io_convert(vm, globals, v)
}

fn io_convert(vm: &mut Executor, globals: &mut Globals, v: Value) -> Result<Value> {
    match crate::coerce::convert_type(vm, globals, v, IdentId::get_id("to_io"), "IO", is_io)? {
        Some(io) => Ok(io),
        None => Err(MonorubyErr::typeerr(format!(
            "no implicit conversion of {} into IO",
            v.builtin_class_name(globals)
        ))
        .quoting(globals, v)),
    }
}

/// The word of an `fd_set`'s bit array (C's `fd_mask`).
#[cfg(target_os = "macos")]
type FdMask = i32;
#[cfg(not(target_os = "macos"))]
type FdMask = libc::c_ulong;

/// The words of a `libc::fd_set`.
const FD_SET_WORDS: usize = size_of::<libc::fd_set>() / size_of::<FdMask>();

/// A descriptor set for select(2) that grows with the largest descriptor
/// put in it, as CRuby's `rb_fdset_t` does. A `libc::fd_set` holds
/// `FD_SETSIZE` (1024) descriptors and `libc::FD_SET` indexes past its
/// end for a larger one (#2196), while the kernel takes a bit array of any
/// length and reads `nfds` bits of it.
///
/// The bits are in `small`, which is an `fd_set` in all but name, until a
/// descriptor does not fit there; from then on they are in `big`.
struct FdSet {
    small: [FdMask; FD_SET_WORDS],
    big: Vec<FdMask>,
}

impl Default for FdSet {
    fn default() -> Self {
        Self {
            small: [0; FD_SET_WORDS],
            big: Vec::new(),
        }
    }
}

impl FdSet {
    const BITS: usize = FdMask::BITS as usize;

    #[inline]
    fn set(&mut self, fd: i32) {
        let Ok(fd) = usize::try_from(fd) else {
            return;
        };
        let (word, bit) = (fd / Self::BITS, 1 << (fd % Self::BITS));
        if self.big.is_empty() && word < FD_SET_WORDS {
            self.small[word] |= bit;
        } else {
            self.set_big(word, bit);
        }
    }

    #[cold]
    fn set_big(&mut self, word: usize, bit: FdMask) {
        if self.big.is_empty() {
            self.big.extend_from_slice(&self.small);
        }
        if self.big.len() <= word {
            self.big.resize(word + 1, 0);
        }
        self.big[word] |= bit;
    }

    #[inline]
    fn is_set(&self, fd: i32) -> bool {
        let Ok(fd) = usize::try_from(fd) else {
            return false;
        };
        let words = if self.big.is_empty() {
            &self.small[..]
        } else {
            &self.big[..]
        };
        words
            .get(fd / Self::BITS)
            .is_some_and(|w| w & (1 << (fd % Self::BITS)) != 0)
    }

    /// Empty the set, with room for the descriptors below `nfds`.
    fn reset(&mut self, nfds: i32) {
        let words = (nfds.max(0) as usize).div_ceil(Self::BITS);
        self.big.clear();
        if words <= FD_SET_WORDS {
            self.small = [0; FD_SET_WORDS];
        } else {
            self.big.resize(words, 0);
        }
    }

    fn as_mut_ptr(&mut self) -> *mut libc::fd_set {
        if self.big.is_empty() {
            self.small.as_mut_ptr().cast()
        } else {
            self.big.as_mut_ptr().cast()
        }
    }
}

#[cfg(target_os = "macos")]
unsafe extern "C" {
    /// select(2) for descriptor sets of any length. Darwin's plain `select`
    /// fails with `EINVAL` once `nfds` is above `FD_SETSIZE`; this is the
    /// entry a C program compiled with `_DARWIN_UNLIMITED_SELECT` gets,
    /// CRuby among them.
    #[link_name = "select$DARWIN_EXTSN"]
    fn select_unlimited(
        nfds: libc::c_int,
        readfds: *mut libc::fd_set,
        writefds: *mut libc::fd_set,
        errorfds: *mut libc::fd_set,
        timeout: *mut libc::timeval,
    ) -> libc::c_int;
}
#[cfg(not(target_os = "macos"))]
use libc::select as select_unlimited;

/// Which of `IO.select`'s three lists an entry is in.
#[derive(Clone, Copy)]
enum SelectList {
    Read,
    Write,
    Error,
}

type SelectFdList = smallvec::SmallVec<[i32; 8]>;

/// The descriptors one `IO.select` waits on, read off its three lists
/// before the wait.
#[derive(Default)]
struct SelectFds {
    read: SelectFdList,
    write: SelectFdList,
    error: SelectFdList,
    /// The descriptors of the read list whose IO holds data it has read
    /// from the kernel already (CRuby's `fds[3]`). Such an IO is ready
    /// now, whatever the descriptor says (`rb_io_read_pending`): the
    /// kernel side may be drained while unread bytes sit in the buffer,
    /// and waiting on the descriptor would sleep through data the caller
    /// could read at once (the `expect` library's select-then-getc loop
    /// hangs exactly there).
    pending: FdSet,
    has_pending: bool,
}

impl SelectFds {
    /// select(2)'s `nfds`: one above the largest descriptor.
    fn nfds(&self) -> i32 {
        [&self.read, &self.write, &self.error]
            .into_iter()
            .flatten()
            .copied()
            .max()
            .map_or(0, |fd| fd + 1)
    }
}

/// One select(2) call over the descriptors of `fds`, waiting as long as
/// `timeout` says (null: until something is ready). Answers how many
/// descriptors it found ready and leaves exactly those in `ready`, one
/// set per list.
fn select_once(
    fds: &SelectFds,
    nfds: i32,
    ready: &mut [FdSet; 3],
    timeout: *mut libc::timeval,
) -> std::io::Result<i32> {
    // select(2) overwrites the sets, so they are filled in for each call.
    let lists = [&fds.read, &fds.write, &fds.error];
    for (set, list) in ready.iter_mut().zip(lists) {
        set.reset(nfds);
        for &fd in list {
            set.set(fd);
        }
    }
    let set_ptr = |set: &mut FdSet, list: &SelectFdList| {
        if list.is_empty() {
            std::ptr::null_mut()
        } else {
            set.as_mut_ptr()
        }
    };
    let [readfds, writefds, errorfds] = ready;
    // SAFETY: each set is null or a bit array `reset` sized for `nfds`
    // descriptors, which is all select(2) reads and writes of it; the
    // caller's timeout is null or a valid timeval.
    let found = unsafe {
        select_unlimited(
            nfds,
            set_ptr(readfds, &fds.read),
            set_ptr(writefds, &fds.write),
            set_ptr(errorfds, &fds.error),
            timeout,
        )
    };
    if found > 0 {
        return Ok(found);
    }
    let res = if found < 0 {
        Err(std::io::Error::last_os_error())
    } else {
        Ok(0)
    };
    // What a failed or timed-out select(2) leaves in the sets is not
    // the same everywhere.
    for set in ready {
        set.reset(0);
    }
    res
}

/// Wait until select(2) finds one of the descriptors of `fds` ready, which
/// `ready` then holds per list; `false` when `timeout` passes first (`None`:
/// there is no end to the wait). `check` is asked before every look at the
/// descriptors but the first, and its error ends the wait.
///
/// The thread does not block in select(2): other threads want to run
/// meanwhile, and on the main thread a signal must end the wait even when
/// it arrives just before the syscall, where it interrupts nothing (#2816)
/// — which only the scheduler's park sees to. So ask select(2) with a zero
/// timeout, and sleep on the scheduler's fd poller in between.
///
/// select(2) stays the judge of what is ready, as in CRuby. The poller is
/// poll(2), which reports a hangup or an error whatever was asked, and
/// which of those make a descriptor readable, writable or exceptional
/// differs between select(2) and poll(2) and from one system to the next (a
/// closed pipe in the error list, the read end of a finished pipe in the
/// write list, `POLLPRI` for any data in a pipe on macOS).
fn wait_by_select(
    vm: &mut Executor,
    globals: &mut Globals,
    fds: &SelectFds,
    ready: &mut [FdSet; 3],
    timeout: Option<std::time::Duration>,
    check: impl Fn() -> Result<()>,
) -> Result<bool> {
    let nfds = fds.nfds();
    // Whether select(2) finds anything ready right now. An
    // interrupted call found nothing; the interrupt is delivered
    // when the thread parks.
    let mut probe = |globals: &Globals| -> Result<bool> {
        let mut zero = libc::timeval {
            tv_sec: 0,
            tv_usec: 0,
        };
        match select_once(fds, nfds, ready, &mut zero) {
            Ok(n) => Ok(n > 0),
            Err(err) if err.raw_os_error() == Some(libc::EINTR) => Ok(false),
            Err(err) => Err(MonorubyErr::errno_plain(&globals.store, &err)),
        }
    };
    if probe(globals)? {
        return Ok(true);
    }
    // An enormous timeout (e.g. select(..., 2**62)) must not
    // overflow Instant arithmetic: treat it as "no deadline".
    let deadline = timeout.and_then(|dur| std::time::Instant::now().checked_add(dur));
    // What the poller waits on. An entry leaves once poll(2)
    // reports something for it that select(2) does not count as
    // ready: a wait on it would return at once, every time. From
    // then on select(2) is asked again at intervals, since
    // nothing reports a change of that descriptor any more.
    const REPROBE: std::time::Duration = std::time::Duration::from_millis(100);
    let mut dropped = false;
    //
    // A descriptor has one entry, whatever lists it is on: macOS's poll(2)
    // reports nothing for the first of two entries of one descriptor, and
    // the wait would not end.
    let mut waits: Vec<libc::pollfd> = vec![];
    for (list, events) in [
        (&fds.read, libc::POLLIN),
        (&fds.write, libc::POLLOUT),
        (&fds.error, libc::POLLPRI),
    ] {
        for &fd in list {
            match waits.iter_mut().find(|w| w.fd == fd) {
                Some(w) => w.events |= events,
                None => waits.push(libc::pollfd {
                    fd,
                    events,
                    revents: 0,
                }),
            }
        }
    }
    loop {
        let now = std::time::Instant::now();
        if let Some(dl) = deadline
            && now >= dl
        {
            return Ok(false);
        }
        // SAFETY: `waits` is a valid array of its length; zero
        // timeout.
        let reported = unsafe { libc::poll(waits.as_mut_ptr(), waits.len() as libc::nfds_t, 0) };
        if reported > 0 {
            // Either something became ready since the probe, or
            // poll(2) reports what select(2) does not count. The
            // probe that follows tells which.
            if probe(globals)? {
                return Ok(true);
            }
            waits.retain(|w| w.revents == 0);
            dropped = true;
        }
        let until = match (dropped, deadline) {
            (false, dl) => dl,
            (true, Some(dl)) => Some(dl.min(now + REPROBE)),
            (true, None) => Some(now + REPROBE),
        };
        if waits.is_empty() {
            let dur = until.map(|dl| dl.saturating_duration_since(now));
            crate::scheduler::sleep(vm, globals, dur)?;
        } else {
            let pairs: Vec<(i32, i16)> = waits.iter().map(|w| (w.fd, w.events)).collect();
            crate::scheduler::wait_fds(vm, globals, &pairs, until)?;
        }
        check()?;
        if probe(globals)? {
            return Ok(true);
        }
    }
}

/// The Array given as one of `IO.select`'s lists; `nil` is no list.
fn select_list(globals: &Globals, arg: Value) -> Result<Option<Array>> {
    if arg.is_nil() {
        return Ok(None);
    }
    match arg.try_array_ty() {
        Some(ary) => Ok(Some(ary)),
        None => Err(MonorubyErr::typeerr(format!(
            "wrong argument type {} (expected Array)",
            arg.builtin_class_name(globals)
        ))
        .quoting(globals, arg)),
    }
}

/// Put the descriptors of one of `IO.select`'s lists into `fds`.
///
/// The list is walked by index and its length read again at every step,
/// as CRuby's loop over `RARRAY_LEN` / `RARRAY_AREF` does: an entry that
/// is not an IO is converted through `#to_io`, and that code may change
/// the Array. A copy of the entries taken up front kept on reading the
/// ones it had removed, which nothing else may hold by then (#2154).
fn select_collect(
    vm: &mut Executor,
    globals: &mut Globals,
    arg: Value,
    which: SelectList,
    fds: &mut SelectFds,
) -> Result<()> {
    let Some(ary) = select_list(globals, arg)? else {
        return Ok(());
    };
    let mut i = 0;
    while i < ary.len() {
        let io = io_get_io(vm, globals, ary[i])?;
        // No Ruby runs between the conversion and the last use of `io`.
        let inner = io.as_io_inner();
        match which {
            SelectList::Read => {
                let fd = inner.fileno()?;
                if inner.has_buffered_data() {
                    fds.pending.set(fd);
                    fds.has_pending = true;
                }
                fds.read.push(fd);
            }
            // The side written to, when the IO has a descriptor for
            // each (CRuby's `GetWriteIO`).
            SelectList::Write => fds.write.push(match inner.tied_write_fd() {
                Some(wfd) => wfd,
                None => inner.fileno()?,
            }),
            SelectList::Error => {
                fds.error.push(inner.fileno()?);
                if let Some(wfd) = inner.tied_write_fd() {
                    fds.error.push(wfd);
                }
            }
        }
        i += 1;
    }
    Ok(())
}

/// `IO.select`'s answer: for each list, its entries whose descriptor is
/// in the matching set of `ready` (or, for the read list, in `pending`).
///
/// The lists are read again here, entry by entry, and each entry is
/// converted again, as in CRuby: what a `#to_io` did to a list during
/// the first walk shows in the answer, and an entry is answered as it
/// was given, not as converted.
fn select_result(
    vm: &mut Executor,
    globals: &mut Globals,
    lists: [Value; 3],
    ready: &[FdSet; 3],
    pending: &FdSet,
) -> Result<Value> {
    vm.with_temp_scope(|vm| {
        // The answer, and a slot for the entry being converted: its
        // `#to_io` may take it out of the list, which may be all that
        // holds it.
        let res = Value::array_with_capacity(3);
        let slot = vm.temp_len() + 1;
        vm.temp_push(res);
        vm.temp_push(Value::nil());
        for (which, arg) in lists.into_iter().enumerate() {
            let list = Value::array_empty();
            res.as_array().push(list);
            let Some(ary) = arg.try_array_ty() else {
                continue;
            };
            let mut i = 0;
            while i < ary.len() {
                let obj = ary[i];
                vm.temp_set(slot, obj);
                let io = io_get_io(vm, globals, obj)?;
                let inner = io.as_io_inner();
                let hit = match which {
                    0 => {
                        let fd = inner.fileno()?;
                        ready[0].is_set(fd) || pending.is_set(fd)
                    }
                    1 => ready[1].is_set(match inner.tied_write_fd() {
                        Some(wfd) => wfd,
                        None => inner.fileno()?,
                    }),
                    _ => {
                        ready[2].is_set(inner.fileno()?)
                            || inner
                                .tied_write_fd()
                                .is_some_and(|wfd| ready[2].is_set(wfd))
                    }
                };
                if hit {
                    list.as_array().push(obj);
                }
                i += 1;
            }
        }
        Ok(res)
    })
}

/// ### IO.select
///
/// - IO.select(read_array [, write_array [, error_array [, timeout]]]) -> array or nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/s/select.html]
#[monoruby_builtin]
fn io_select(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    read_arg: Value,
    arg1: Option<Value>,
    arg2: Option<Value>,
    arg3: Option<Value>,
) -> Result<Value> {
    let write_arg = arg1.unwrap_or(Value::nil());
    let error_arg = arg2.unwrap_or(Value::nil());
    let timeout_arg = arg3.unwrap_or(Value::nil());

    // Parse timeout: nil and, since Ruby 4.0, Float::INFINITY block
    // forever.
    let mut timeout = if timeout_arg.is_nil() || timeout_arg.try_float() == Some(f64::INFINITY) {
        None
    } else {
        let dur = super::kernel::time_interval(vm, globals, timeout_arg)?;
        Some(libc::timeval {
            tv_sec: dur.as_secs().min(libc::time_t::MAX as u64) as libc::time_t,
            tv_usec: dur.subsec_micros() as libc::suseconds_t,
        })
    };

    // The descriptors to wait on. The lists themselves are read again
    // for the answer (`select_result`); nothing of them is kept here.
    let mut fds = SelectFds::default();
    select_collect(vm, globals, read_arg, SelectList::Read, &mut fds)?;
    select_collect(vm, globals, write_arg, SelectList::Write, &mut fds)?;
    select_collect(vm, globals, error_arg, SelectList::Error, &mut fds)?;
    if fds.has_pending {
        // No blocking when there is buffered data.
        timeout = Some(libc::timeval {
            tv_sec: 0,
            tv_usec: 0,
        });
    }

    // All sets empty: a sleep. Without a timeout, with other live
    // threads, this parks forever (until killed/woken) with status
    // "sleep", like CRuby; on a lone thread nothing could ever wake us,
    // so return nil immediately.
    if fds.read.is_empty() && fds.write.is_empty() && fds.error.is_empty() {
        if timeout.is_none() && !crate::scheduler::has_other_live_threads() {
            return Ok(Value::nil());
        }
        let dur = timeout.map(|tv| {
            std::time::Duration::new(
                tv.tv_sec.max(0) as u64,
                (tv.tv_usec.clamp(0, 999_999) as u32) * 1000,
            )
        });
        crate::scheduler::sleep(vm, globals, dur)?;
        return Ok(Value::nil());
    }

    // The descriptors found ready, per list.
    let mut ready: [FdSet; 3] = Default::default();
    let timeout = timeout.map(|tv| {
        std::time::Duration::new(
            tv.tv_sec.max(0) as u64,
            (tv.tv_usec.clamp(0, 999_999) as u32) * 1000,
        )
    });
    if !wait_by_select(vm, globals, &fds, &mut ready, timeout, || Ok(()))? && !fds.has_pending {
        return Ok(Value::nil());
    }

    select_result(
        vm,
        globals,
        [read_arg, write_arg, error_arg],
        &ready,
        &fds.pending,
    )
}

///
/// ### IO#set_encoding
///
/// - set_encoding(ext_enc) -> self
/// - set_encoding(ext_enc, int_enc) -> self
/// - set_encoding(ext_enc, int_enc, opt) -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/set_encoding.html]
#[monoruby_builtin]
fn set_encoding(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    vm.with_temp_scope(|vm| set_encoding_body(vm, globals, lfp))
}

/// `IO#set_encoding` inside the scope that roots what `to_str` answers:
/// a fresh String that only a Rust local holds, while the next
/// conversion runs Ruby again.
fn set_encoding_body(vm: &mut Executor, globals: &mut Globals, lfp: Lfp) -> Result<Value> {
    let self_ = lfp.self_val();
    self_.as_io_inner().check_initialized()?;
    // Signature: set_encoding(ext, int = nil, **opts) — a third
    // positional is only legal as the options Hash.
    if let Some(a2) = lfp.try_arg(2)
        && a2.try_hash_ty().is_none()
    {
        return Err(MonorubyErr::argumenterr(
            "wrong number of arguments (given 3, expected 1..2)",
        ));
    }
    // The trailing options Hash may sit in either optional slot.
    let opts = (1..=2)
        .rev()
        .find_map(|i| lfp.try_arg(i).and_then(|a| a.try_hash_ty()));
    validate_newline_option(vm, globals, self_, opts)?;
    let (names, de, takes_opts) =
        set_encoding_names(vm, globals, lfp.arg(0), lfp.try_arg(1))?;
    let (ext, int) = (names.ext, names.int);
    let readable = self_.as_io_inner().is_readable();
    let writable = self_.as_io_inner().is_writable();
    let di = if names.no_int {
        None
    } else {
        enc_default_internal_obj(globals)
    };
    let (slot, i) = resolve_io_encodings(globals, ext, int, false, readable, writable, de, di);
    // `io_encoding_set`: the options are read (`rb_econv_prepare_options`)
    // when the encodings came as two arguments or as one `"ext:int"`
    // String; a lone Encoding or nil drops `replace:` and ignores the
    // Hash. The `invalid:` / `undef:` choices already made stay either
    // way — CRuby only ever sets those bits.
    let prev = io_ecopts(globals, self_).flags;
    let ecopts =
        super::encoding::io_read_ecopts(vm, globals, prev, if takes_opts { opts } else { None })?;
    // A readable text-mode stream cannot decode a non-ASCII-compatible
    // external encoding unless a conversion to an internal encoding is
    // set up (CRuby's `validate_enc_binmode`, which looks at the
    // *resolved* pair: an internal encoding taken from
    // `Encoding.default_internal` counts too).
    let binmode = self_.as_io_inner().binmode();
    check_enc_binmode(globals, slot, i, de, readable, binmode)?;
    store_io_encodings(globals, self_, slot, i);
    set_io_ecopts(globals, self_, ecopts)?;
    // `io_encoding_set` ends in `clear_codeconv`: the read converter
    // goes, and with it the characters `ungetc` left converted.
    let mut io = self_;
    io.as_io_inner_mut().clear_char_pending();
    // The options also replace the newline decorator (#1895), under the
    // same rule as `invalid:` / `undef:`: only when they are read at all.
    if takes_opts
        && let Some(h) = opts
        && let Some(nl) = newline_decorator_of(vm, globals, h)?
    {
        io.as_io_inner_mut().set_newline(nl);
    }
    Ok(self_)
}

/// The coercion and name resolution of [`set_encoding`]'s arguments;
/// the caller has the scope this roots the coerced names in.
/// Answers the names, the default external encoding, and whether the
/// options Hash is read (`io_encoding_set`; see the caller).
fn set_encoding_names(
    vm: &mut Executor,
    globals: &mut Globals,
    arg0_val: Value,
    arg1_opt: Option<Value>,
) -> Result<(EncNames, Value, bool)> {
    let arg0 = coerce_enc_arg(vm, globals, arg0_val)?;
    vm.temp_push(arg0);
    let arg1 = match arg1_opt {
        Some(a) if !a.is_nil() && a.try_hash_ty().is_none() => {
            let a = coerce_enc_arg(vm, globals, a)?;
            vm.temp_push(a);
            Some(a)
        }
        _ => None,
    };
    // `set_encoding(nil, enc)` is a TypeError: the external encoding
    // has to be given before the internal one.
    if arg0.is_nil() && arg1.is_some() {
        return Err(MonorubyErr::typeerr(
            "no implicit conversion of nil into String",
        ));
    }
    // CRuby resolves each name through `StringValueCStr`, so an
    // embedded NUL is rejected before the name is looked up at all.
    for a in [Some(arg0), arg1].into_iter().flatten() {
        if let Some(s) = a.is_rstring_inner()
            && s.as_bytes().contains(&0)
        {
            if !s.encoding().is_ascii_compatible() {
                return Err(MonorubyErr::argumenterr(
                    "invalid encoding name (non ASCII)",
                ));
            }
            return Err(MonorubyErr::argumenterr("invalid encoding name (NUL byte)"));
        }
    }
    let de = enc_default_external_obj(globals);
    let names = encoding_set_names(vm, globals, Some(arg0).filter(|v| !v.is_nil()), arg1, de)?;
    let takes_opts = arg0.is_str().is_some()
        || arg1_opt.is_some_and(|a| !a.is_nil() && a.try_hash_ty().is_none());
    Ok((names, de, takes_opts))
}

/// Check the `newline:` option `IO#set_encoding` accepts: one of the
/// four decorator symbols, and never together with binary mode.
fn validate_newline_option(
    vm: &mut Executor,
    globals: &mut Globals,
    io: Value,
    opts: Option<crate::value::Hashmap>,
) -> Result<()> {
    let Some(h) = opts else { return Ok(()) };
    // The boolean spellings of a decorator (`universal_newline: true`,
    // `crlf_newline:`, `cr_newline:`) are newline decorators too.
    if io.as_io_inner().binmode() {
        for key in ["universal_newline", "crlf_newline", "cr_newline"] {
            if h.get(Value::symbol(IdentId::get_id(key)), vm, globals)?
                .is_some_and(|v| v.as_bool())
            {
                return Err(MonorubyErr::argumenterr(
                    "newline decorator with binary mode",
                ));
            }
        }
    }
    let Some(v) = h
        .get(Value::symbol(IdentId::get_id("newline")), vm, globals)?
        .filter(|v| !v.is_nil())
    else {
        return Ok(());
    };
    match v.try_symbol() {
        Some(sym)
            if matches!(
                sym.get_name().as_str(),
                "universal" | "lf" | "crlf" | "cr"
            ) => {}
        // CRuby names the offending Symbol but not an offending String.
        Some(sym) => {
            return Err(MonorubyErr::argumenterr(format!(
                "unexpected value for newline option: {}",
                sym.get_name()
            )));
        }
        None => {
            return Err(MonorubyErr::argumenterr(
                "unexpected value for newline option",
            ));
        }
    }
    if io.as_io_inner().binmode() {
        return Err(MonorubyErr::argumenterr("newline decorator with binary mode"));
    }
    Ok(())
}

///
/// ### IO#set_encoding_by_bom
/// - set_encoding_by_bom -> Encoding | nil
///
/// Peeks the leading byte-order mark, and if one is present sets the
/// external encoding accordingly and consumes the BOM bytes (leaving
/// the rest of the stream readable). Returns the detected `Encoding`,
/// or `nil` when there is no BOM or the stream isn't readable.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/set_encoding_by_bom.html]
#[monoruby_builtin]
fn set_encoding_by_bom(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_ = lfp.self_val();
    self_.as_io_inner().check_initialized()?;
    if !self_.as_io_inner().is_readable() {
        return Ok(Value::nil());
    }
    // Preconditions (CRuby `rb_io_set_encoding_by_bom`): the stream
    // must be in binmode, with no external/internal encoding already
    // chosen — a BOM determines the external encoding from scratch.
    let binmode = self_.as_io_inner().binmode();
    if !binmode {
        return Err(MonorubyErr::argumenterr(
            "ASCII incompatible encoding needs binmode",
        ));
    }
    if self_.as_io_inner().int_enc().is_some() {
        return Err(MonorubyErr::argumenterr("encoding conversion is set"));
    }
    if let Some(ext) = fixed_ext_encoding(globals, self_) {
        let name = super::encoding::encoding_object_name(globals, ext)
            .unwrap_or_else(|| "UTF-8".to_string());
        return Err(MonorubyErr::argumenterr(format!(
            "encoding is set to {name} already"
        )));
    }
    match detect_and_consume_bom(vm, globals, self_)? {
        Some(enc) => Ok(enc),
        None => Ok(Value::nil()),
    }
}

/// CRuby's `io_set_encoding_by_bom` as an open with a `BOM|` encoding
/// ends in it. A mark at the head of a readable stream is consumed and
/// names the external encoding ([`detect_and_consume_bom`]). Without one
/// the *external* half of a conversion is dropped (`encs.enc2 = NULL`),
/// which leaves the internal encoding as the stream's only one: after
/// `"r:BOM|UTF-8:EUC-JP"` on a file with no mark, `external_encoding` is
/// EUC-JP and nothing is converted. That is what CRuby does, on a stream
/// that is not readable too.
fn set_encoding_by_bom_at_open(
    vm: &mut Executor,
    globals: &mut Globals,
    io: Value,
    readable: bool,
) -> Result<()> {
    if readable && detect_and_consume_bom(vm, globals, io)?.is_some() {
        return Ok(());
    }
    if let Some(int) = io.as_io_inner().int_enc() {
        store_io_encodings(globals, io, ExtSlot::Fixed(int), None);
    }
    Ok(())
}

/// The byte-order mark `head` starts with: how many bytes it takes and
/// the encoding it names. Four bytes are enough to tell every mark apart
/// (UTF-16LE and UTF-32LE share the `FF FE` prefix).
fn bom_at(head: &[u8]) -> Option<(usize, &'static str)> {
    match head.first()? {
        0xEF if head.len() >= 3 && head[1] == 0xBB && head[2] == 0xBF => Some((3, "UTF-8")),
        0x00 if head.len() >= 4 && head[1] == 0x00 && head[2] == 0xFE && head[3] == 0xFF => {
            Some((4, "UTF-32BE"))
        }
        0xFF if head.len() >= 2 && head[1] == 0xFE => {
            if head.len() >= 4 && head[2] == 0x00 && head[3] == 0x00 {
                Some((4, "UTF-32LE"))
            } else {
                Some((2, "UTF-16LE"))
            }
        }
        0xFE if head.len() >= 2 && head[1] == 0xFF => Some((2, "UTF-16BE")),
        _ => None,
    }
}

/// Take a byte-order mark off the head of `io`, answering the encoding it
/// names. Without one every byte read is pushed back.
fn consume_bom(vm: &mut Executor, globals: &mut Globals, mut io: Value) -> Result<Option<Value>> {
    // Read up to 4 bytes — enough for [`bom_at`] to decide.
    let head = blocking_io_region(vm, globals, io, libc::POLLIN, |_store| {
        io.as_io_inner_mut().read(Some(4))
    })?;
    let Some((consume, name)) = bom_at(&head) else {
        // No BOM: push everything back and report nothing.
        io.as_io_inner_mut().unget(&head)?;
        return Ok(None);
    };
    // Consume the BOM, push the trailing bytes back for later reads.
    io.as_io_inner_mut().unget(&head[consume..])?;
    let enc = enc_by_name(globals, name)
        .ok_or_else(|| MonorubyErr::runtimeerr(format!("encoding {name} not found")))?;
    Ok(Some(enc))
}

/// Peek the stream head for a byte-order mark. A detected BOM is
/// consumed and installs its encoding as the external encoding
/// (returned as `Some`); otherwise every byte is pushed back and the
/// stored encodings stay untouched.
fn detect_and_consume_bom(
    vm: &mut Executor,
    globals: &mut Globals,
    io: Value,
) -> Result<Option<Value>> {
    let Some(enc) = consume_bom(vm, globals, io)? else {
        return Ok(None);
    };
    // `io_encoding_set(fptr, extenc, rb_io_internal_encoding(io), Qnil)`:
    // the internal encoding stays, and so do the `invalid:` / `undef:`
    // choices, but not the `replace:` string.
    let int = io
        .as_io_inner()
        .int_enc()
        .filter(|&i| !enc_same(globals, i, enc));
    // `io_encoding_set` ends in `validate_enc_binmode`: a UTF-16 or
    // UTF-32 mark found on a text-mode stream that converts to nothing
    // is refused. (`IO#set_encoding_by_bom` asks for binary mode first.)
    let binmode = io.as_io_inner().binmode();
    check_enc_binmode(globals, ExtSlot::Fixed(enc), int, enc, true, binmode)?;
    store_io_encodings(globals, io, ExtSlot::Fixed(enc), int);
    let ecopts = IoEcopts {
        flags: io_ecopts(globals, io).flags,
        ..IoEcopts::default()
    };
    set_io_ecopts(globals, io, ecopts)?;
    Ok(Some(enc))
}

/// An Encoding object -> the internal `Encoding` enum (folding the
/// names the enum doesn't represent distinctly down to ASCII-8BIT).
pub(super) fn enc_obj_to_enum(globals: &Globals, v: Value) -> Option<crate::value::Encoding> {
    // Borrow the name out of the Encoding object's ivar rather than
    // cloning it: this runs three times per `IO#getc` / `IO#gets`.
    let name_v = globals.store.get_ivar(v, IdentId::_ENCODING)?;
    let name = name_v.is_str()?;
    crate::value::Encoding::try_from_str(name).ok()
}

/// The `(external, internal)` pair the class-level readers (`IO.readlines`,
/// `IO.foreach`) and `Dir` resolve from optional encoding objects: an
/// unset external is `Encoding.default_external`, an unset internal
/// `Encoding.default_internal`, and a BINARY external converts to
/// nothing.
fn resolve_encs(
    globals: &mut Globals,
    ext_obj: Option<Value>,
    int_obj: Option<Value>,
) -> (crate::value::Encoding, Option<crate::value::Encoding>) {
    use crate::value::Encoding as E;
    let ext = match ext_obj {
        Some(o) => enc_obj_to_enum(globals, o).unwrap_or(E::UTF8),
        None => {
            let de = enc_default_external_obj(globals);
            enc_obj_to_enum(globals, de).unwrap_or(E::UTF8)
        }
    };
    // An unset internal encoding falls back to Encoding.default_internal
    // (this is what makes IO.readlines & friends honor it).
    let intl = int_obj
        .or_else(|| enc_default_internal_obj(globals))
        .and_then(|o| enc_obj_to_enum(globals, o))
        .filter(|_| !matches!(ext, E::Ascii8));
    (ext, intl)
}

/// Tag `bytes` with the resolved encodings, transcoding external ->
/// internal when it can and keeping the external-tagged bytes when it
/// cannot. This is `rb_external_str_new_with_enc`'s rule, which a
/// directory entry follows; a *read* raises instead (`read_conv`).
pub(super) fn tag_with_encs_lossy(
    globals: &mut Globals,
    bytes: Vec<u8>,
    ext_obj: Option<Value>,
    int_obj: Option<Value>,
) -> Value {
    let (ext, intl) = resolve_encs(globals, ext_obj, int_obj);
    let (out, final_enc) = match intl {
        Some(i) if i != ext => {
            let topts = crate::value::transcode::TranscodeOpts::default();
            match crate::value::transcode_bytes_with_opts(&bytes, ext, i, &topts, &globals.store) {
                Ok(b) => (b, i),
                Err(_) => (bytes, ext),
            }
        }
        _ => (bytes, ext),
    };
    let mut s = Value::string_from_vec(out);
    s.as_rstring_inner_mut().set_encoding(final_enc);
    s
}

/// CRuby's read conversion (`readconv`) of what one read took off `io`:
/// the bytes tagged with the external encoding, or — when an internal
/// encoding is set and differs — transcoded to it with the stream's
/// `invalid:` / `undef:` / `replace:` options.
///
/// A conversion error is raised, as `fill_cbuf` raises it, and leaves
/// the stream where CRuby's converter leaves it: what was converted
/// ahead of the error is lost with the exception (CRuby has moved it
/// into the String being built), the offending bytes are consumed, and
/// everything after them — the read-again bytes first — is pushed
/// back for the next read. `tail` is what the caller stripped off the
/// end of `bytes` (a chomped separator): it was read too, so it is
/// converted with the rest when an error has to be located, and pushed
/// back with it.
fn read_conv(
    vm: &mut Executor,
    globals: &mut Globals,
    io: Value,
    bytes: Vec<u8>,
    tail: &[u8],
    ext: crate::value::Encoding,
    intl: Option<crate::value::Encoding>,
) -> Result<Value> {
    read_conv_keeping(vm, globals, io, bytes, tail, ext, intl).map_err(|e| e.0)
}

/// [`read_conv`], handing back with an error what was converted ahead of
/// it, tagged with the internal encoding: `IO#read` into a buffer leaves
/// that in the buffer (CRuby converts straight into it).
fn read_conv_keeping(
    vm: &mut Executor,
    globals: &mut Globals,
    mut io: Value,
    bytes: Vec<u8>,
    tail: &[u8],
    ext: crate::value::Encoding,
    intl: Option<crate::value::Encoding>,
) -> std::result::Result<Value, Box<(MonorubyErr, Option<Value>)>> {
    if reads_through_converter(io, ext, intl)
        && let ecopts = io_ecopts(globals, io)
        && let Some(mode) = ecopts.xml()
    {
        return read_conv_xml(vm, globals, io, bytes, tail, (ext, intl.unwrap_or(ext)), mode, ecopts);
    }
    let (out, final_enc) = match intl {
        Some(i) if i != ext => {
            let owned;
            let ecopts = io_ecopts(globals, io);
            let opts = if ecopts.is_default() {
                &crate::value::transcode::TranscodeOpts::DEFAULT
            } else {
                owned = super::encoding::io_transcode_opts(&globals.store, &ecopts);
                &owned
            };
            match convert_read_bytes(globals, &bytes, tail, ext, i, opts) {
                Ok(b) => (b, i),
                Err(e) => {
                    let (err, rest, done) = *e;
                    if !rest.is_empty()
                        && let Err(e) = io.as_io_inner_mut().unget(&rest)
                    {
                        return Err(Box::new((e, None)));
                    }
                    let mut s = Value::string_from_vec(done);
                    s.as_rstring_inner_mut().set_encoding(i);
                    return Err(Box::new((err, Some(s))));
                }
            }
        }
        _ => (bytes, ext),
    };
    let mut s = Value::string_from_vec(out);
    s.as_rstring_inner_mut().set_encoding(final_enc);
    Ok(s)
}

/// Whether what `io` reads goes through CRuby's read converter
/// (`NEED_READCONV`): it changes the encoding, or the newlines. Only
/// then are the stream's options looked at.
fn reads_through_converter(
    io: Value,
    ext: crate::value::Encoding,
    intl: Option<crate::value::Encoding>,
) -> bool {
    read_converts(ext, intl) || io.as_io_inner().universal_newline()
}

/// [`read_conv_keeping`] for a stream opened with `xml:`.
#[cold]
#[inline(never)]
#[allow(clippy::too_many_arguments)]
fn read_conv_xml(
    vm: &mut Executor,
    globals: &mut Globals,
    mut io: Value,
    bytes: Vec<u8>,
    tail: &[u8],
    (ext, intl): (crate::value::Encoding, crate::value::Encoding),
    mode: XmlMode,
    ecopts: IoEcopts,
) -> std::result::Result<Value, Box<(MonorubyErr, Option<Value>)>> {
    let tagged = |bytes: Vec<u8>| {
        let mut s = Value::string_from_vec(bytes);
        s.as_rstring_inner_mut().set_encoding(intl);
        s
    };
    let opts = super::encoding::io_transcode_opts(&globals.store, &ecopts);
    let err = match super::encoding::read_with_xml(vm, globals, &bytes, (ext, intl), mode, &opts) {
        Ok(out) => return Ok(tagged(out)),
        Err(err) => err,
    };
    // Malformed bytes. A character without a cell in `intl` is no error
    // here, so the search for the place must not stop at one.
    let opts = crate::value::transcode::TranscodeOpts {
        undef_replace: true,
        ..super::encoding::io_transcode_opts(&globals.store, &ecopts)
    };
    let (_, rest, done) = *locate_read_error(
        globals,
        err.clone(),
        &bytes,
        tail,
        ext,
        intl,
        &opts,
    );
    if !rest.is_empty()
        && let Err(e) = io.as_io_inner_mut().unget(&rest)
    {
        return Err(Box::new((e, None)));
    }
    let done = if intl.is_ascii_compatible() {
        super::encoding::xml_escape_bytes(&done, mode)
    } else {
        done
    };
    Err(Box::new((err, Some(tagged(done)))))
}

/// What one read of characters answers on a stream opened with `xml:`,
/// from the piece `piece` it read and converted (`None` at the end of
/// the stream): the quotes of `:attr` around everything the stream
/// reads, the closing one with the piece that reaches the end
/// (`at_end`), and no more than `limit` bytes, in whole characters, the
/// escapes having made the piece longer than what was read for it. What
/// is over is left for the next read. Any other stream's piece is
/// answered as it is.
///
/// CRuby writes both quotes again for every read past the end; here
/// they are read once.
fn xml_piece(
    globals: &mut Globals,
    io: Value,
    piece: Option<Value>,
    (ext, intl): (crate::value::Encoding, Option<crate::value::Encoding>),
    at_end: bool,
    limit: Option<usize>,
) -> Result<Option<Value>> {
    if !reads_through_converter(io, ext, intl) {
        return Ok(piece);
    }
    let ecopts = io_ecopts(globals, io);
    match ecopts.xml() {
        None => Ok(piece),
        Some(mode) => xml_piece_of(
            globals,
            io,
            piece,
            intl.unwrap_or(ext),
            at_end,
            limit,
            (mode, ecopts),
        ),
    }
}

/// [`xml_piece`] of a stream that has the option.
#[cold]
#[inline(never)]
fn xml_piece_of(
    globals: &mut Globals,
    mut io: Value,
    piece: Option<Value>,
    enc: crate::value::Encoding,
    at_end: bool,
    limit: Option<usize>,
    (mode, ecopts): (XmlMode, IoEcopts),
) -> Result<Option<Value>> {
    use super::encoding::{IO_XML_READ_CLOSED, IO_XML_READ_OPEN};
    let mut bytes = match piece {
        Some(s) => s.as_rstring_inner().as_bytes().to_vec(),
        None => vec![],
    };
    if matches!(mode, XmlMode::Attr) {
        let quote = super::encoding::xml_quote(&globals.store, enc);
        let mut flags = ecopts.flags;
        if flags & IO_XML_READ_OPEN == 0 {
            bytes.splice(0..0, quote.iter().copied());
            flags |= IO_XML_READ_OPEN;
        }
        if (at_end || piece.is_none()) && flags & IO_XML_READ_CLOSED == 0 {
            bytes.extend_from_slice(&quote);
            flags |= IO_XML_READ_CLOSED;
        }
        if flags != ecopts.flags {
            set_io_ecopts(globals, io, IoEcopts { flags, ..ecopts })?;
        }
    }
    if bytes.is_empty() && piece.is_none() {
        return Ok(None);
    }
    if let Some(limit) = limit
        && limit < bytes.len()
    {
        let rest = bytes.split_off(char_boundary_from(enc, &bytes, limit));
        io.as_io_inner_mut().restore_char_pending(&rest);
    }
    let mut s = Value::string_from_vec(bytes);
    s.as_rstring_inner_mut().set_encoding(enc);
    Ok(Some(s))
}

/// The conversion [`read_conv`] runs: `bytes` from `ext` to `intl`, or
/// the error, the bytes the stream has to be rewound by (everything
/// after the offending sequence, read-again bytes first) and what was
/// converted ahead of the error.
fn convert_read_bytes(
    globals: &Globals,
    bytes: &[u8],
    tail: &[u8],
    ext: crate::value::Encoding,
    intl: crate::value::Encoding,
    opts: &crate::value::transcode::TranscodeOpts,
) -> std::result::Result<Vec<u8>, Box<(MonorubyErr, Vec<u8>, Vec<u8>)>> {
    match crate::value::transcode_bytes_with_opts(bytes, ext, intl, opts, &globals.store) {
        Ok(b) => Ok(b),
        Err(err) => Err(locate_read_error(
            globals, err, bytes, tail, ext, intl, opts,
        )),
    }
}

/// [`convert_read_bytes`]'s error path: where in the read the conversion
/// stopped, which is where the stream resumes.
#[cold]
#[inline(never)]
fn locate_read_error(
    globals: &Globals,
    err: MonorubyErr,
    bytes: &[u8],
    tail: &[u8],
    ext: crate::value::Encoding,
    intl: crate::value::Encoding,
    opts: &crate::value::transcode::TranscodeOpts,
) -> Box<(MonorubyErr, Vec<u8>, Vec<u8>)> {
    use crate::value::transcode::{StreamConvertResult as R, stream_convert};
    let mut full = bytes.to_vec();
    full.extend_from_slice(tail);
    match crate::value::transcode_bytes_with_opts(&full, ext, intl, opts, &globals.store) {
        // Only what was stripped off made it convert; the error still
        // stands where it was found.
        Ok(_) => Box::new((err, tail.to_vec(), vec![])),
        Err(err) => {
            let (res, consumed, done, meta) =
                stream_convert(&full, ext, intl, None, false, opts, &globals.store);
            let rest = match res {
                R::InvalidByteSequence | R::UndefinedConversion => {
                    let mut rest = meta.source_readagain().to_vec();
                    rest.extend_from_slice(&full[consumed.min(full.len())..]);
                    rest
                }
                // A sequence the end cut short is consumed whole.
                _ => vec![],
            };
            Box::new((err, rest, done))
        }
    }
}

/// Build the String returned by a read: tag it with the IO's external
/// encoding, transcoding external -> internal when an internal encoding
/// is set (see [`read_conv`]). `sized` reads (an explicit byte count)
/// return ASCII-8BIT, matching CRuby.
fn tagged_read_string(
    vm: &mut Executor,
    globals: &mut Globals,
    io: Value,
    bytes: Vec<u8>,
    sized: bool,
) -> Result<Value> {
    use crate::value::Encoding as E;
    if sized {
        let mut s = Value::string_from_vec(bytes);
        s.as_rstring_inner_mut().set_encoding(E::Ascii8);
        return Ok(s);
    }
    let (ext, intl) = io_encodings(globals, io);
    read_conv(vm, globals, io, bytes, &[], ext, intl)
}

/// The stream's `(external, internal)` encodings, resolved once.
///
/// Callers that need them anyway (`IO#getc`, `IO#gets`) resolve here and
/// hand the result to [`read_conv`]: going back through
/// `tagged_read_string` would repeat the ivar reads and the name parse
/// two more times per character or line.
pub(super) fn io_encodings(
    globals: &mut Globals,
    io: Value,
) -> (crate::value::Encoding, Option<crate::value::Encoding>) {
    use crate::value::Encoding as E;
    let mut ext_v = read_io_encoding(globals, io, false);
    if ext_v.is_nil() {
        // A stream with no external encoding of its own — one opened for
        // writing too ("r+", "w+"), or set to nil — reads in
        // `Encoding.default_external` as it is at the read (CRuby's
        // `io_read_encoding`), whatever `#external_encoding` answers.
        ext_v = enc_default_external_obj(globals);
    }
    let int_v = read_io_encoding(globals, io, true);
    let ext = enc_obj_to_enum(globals, ext_v).unwrap_or(E::UTF8);
    let intl = if int_v.is_nil() {
        None
    } else {
        enc_obj_to_enum(globals, int_v)
    };
    (ext, intl)
}

/// Read `/enc_ext` / `/enc_int`, resolving the live-default marker.
fn read_io_encoding(globals: &mut Globals, io: Value, internal: bool) -> Value {
    let inner = io.as_io_inner();
    if internal {
        return inner.int_enc().unwrap_or_default();
    }
    match inner.ext_state() {
        ExtEnc::Fixed => inner.ext_enc().unwrap_or_default(),
        ExtEnc::Nil => Value::nil(),
        // Explicitly following `Encoding.default_external`, or never set
        // at all — both resolve it now, so a later change to it is seen.
        // Exception: the write-only stdio streams, where CRuby reports
        // `nil` until one is set explicitly with `#set_encoding`.
        ExtEnc::Dynamic => enc_default_external_obj(globals),
        ExtEnc::Unset => {
            if matches!(inner.kind(), IoKind::Stdout | IoKind::Stderr) {
                Value::nil()
            } else {
                enc_default_external_obj(globals)
            }
        }
    }
}

///
/// ### IO#external_encoding
/// - external_encoding -> Encoding | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/external_encoding.html]
#[monoruby_builtin]
fn external_encoding(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    // CRuby dereferences the missing `rb_io_t` here and crashes; raise
    // what every other method does.
    lfp.self_val().as_io_inner().check_initialized()?;
    Ok(read_io_encoding(globals, lfp.self_val(), false))
}

///
/// ### IO#internal_encoding
/// - internal_encoding -> Encoding | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/internal_encoding.html]
#[monoruby_builtin]
fn internal_encoding(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    lfp.self_val().as_io_inner().check_initialized()?;
    Ok(read_io_encoding(globals, lfp.self_val(), true))
}

fn io_timeout_ivar() -> IdentId {
    IdentId::get_id("/timeout")
}

///
/// ### IO#timeout
///
/// - timeout -> duration or nil
///
/// The bound on a wait for the stream: of `IO#wait` and its relatives
/// called without one, of the waits of reads and writes ([`Limit`]), and of
/// a C extension that waits with the IO's own timeout (`rb_io_wait` with
/// `RUBY_IO_TIMEOUT_DEFAULT`: the socket extension's accept / connect /
/// recv).
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/timeout.html]
#[monoruby_builtin]
fn io_timeout(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    lfp.self_val().as_io_inner().check_initialized()?;
    Ok(globals
        .store
        .get_ivar(lfp.self_val(), io_timeout_ivar())
        .unwrap_or_default())
}

///
/// ### IO#timeout=
///
/// - timeout = duration or nil
#[monoruby_builtin]
fn io_set_timeout(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    t: Value,
) -> Result<Value> {
    lfp.self_val().as_io_inner().check_initialized()?;
    if !t.is_nil() {
        super::kernel::time_interval(vm, globals, t)?;
    }
    globals.store.set_ivar(lfp.self_val(), io_timeout_ivar(), t)?;
    lfp.self_val()
        .as_io_inner_mut()
        .set_has_timeout(!t.is_nil());
    Ok(t)
}

/// Raise `IOError: closed stream` if the receiver IO is closed.
///
/// Shared guard for the query / positioning methods CRuby rejects on a
/// closed stream (`#pos`, `#pos=`, `#seek`, `#rewind`, `#sysseek`,
/// `#lineno`, `#lineno=`, `#pid`, `#tty?`, `#binmode`, `#binmode?`,
/// `#autoclose?`, `#autoclose=`, `#advise`, `#sync=`). Without this the
/// underlying syscalls fail with `Errno::EBADF` or silently return.
fn ensure_io_open(self_val: Value) -> Result<()> {
    if self_val.as_io_inner().is_closed() {
        return Err(self_val.as_io_inner().closed_error());
    }
    Ok(())
}

/// The descriptors a wait of the `IO#wait*` family for `events` (a mask of
/// `IO::READABLE` 1, `IO::PRIORITY` 2, `IO::WRITABLE` 4) looks at, each with
/// its part of the mask.
///
/// It is one, except for a two-way `popen`, which is written to through a
/// pipe of its own. CRuby looks at the reading side there whatever was
/// asked, so its wait for `IO::WRITABLE` never ends (and `#wait_writable`
/// is an IOError); here the writing side answers for that event.
fn wait_sides(io: Value, events: i32) -> Result<Vec<(i32, i32)>> {
    ensure_io_open(io)?;
    let inner = io.as_io_inner();
    let mut sides = vec![];
    match inner.tied_write_fd() {
        Some(writer) if events & 4 != 0 => {
            if events != 4 {
                sides.push((inner.fileno()?, events & !4));
            }
            sides.push((writer, 4));
        }
        _ => sides.push((inner.fileno()?, events)),
    }
    Ok(sides)
}

/// The fd wait of the `IO#wait*` family (CRuby's `rb_io_wait` without a
/// fiber scheduler): the mask of the events that are ready, 0 once `timeout`
/// has passed. A closed stream is an IOError.
///
/// The mask is not cut down to `events`: the end of a pipe is readable to
/// who waits for `IO::WRITABLE`, and a broken one readable and writable.
///
/// It parks on the fd with the GVL released (deadline-bounded) instead
/// of issuing a poll(2) under the GVL. A plain poll freezes every other
/// thread for the whole timeout, and the peer this wait is waiting *for*
/// is typically one of them (e.g. net/protocol's `rbuf_fill` waiting on a
/// spec's in-process server thread); and on the main thread, lone or
/// not, only the park ends on a signal that arrives just before the
/// syscall (#2816).
fn wait_io_events(
    vm: &mut Executor,
    globals: &mut Globals,
    io: Value,
    events: i32,
    timeout: Option<std::time::Duration>,
) -> Result<i32> {
    // CRuby asks poll(2) on Linux and select(2) on macOS, and they answer
    // differently for a hangup or an error; macOS's poll(2) also reports
    // `POLLPRI` for any data in a pipe (#3324).
    if cfg!(target_os = "macos") {
        wait_io_events_by_select(vm, globals, io, events, timeout)
    } else {
        wait_io_events_by_poll(vm, globals, io, events, timeout)
    }
}

/// [`wait_io_events`] with poll(2) as the judge of what is ready.
fn wait_io_events_by_poll(
    vm: &mut Executor,
    globals: &mut Globals,
    io: Value,
    events: i32,
    timeout: Option<std::time::Duration>,
) -> Result<i32> {
    // An enormous timeout is no deadline.
    let deadline = timeout.and_then(|dur| std::time::Instant::now().checked_add(dur));
    loop {
        // The sides are asked for every time: the stream may have been
        // closed, or lost its writing side, while the thread was parked.
        let mut fds: Vec<libc::pollfd> = wait_sides(io, events)?
            .into_iter()
            .map(|(fd, events)| libc::pollfd {
                fd,
                events: poll_events_of(events),
                revents: 0,
            })
            .collect();
        // SAFETY: `fds` is a valid array of its length; zero timeout.
        let ret = unsafe { libc::poll(fds.as_mut_ptr(), fds.len() as libc::nfds_t, 0) };
        if ret < 0 {
            let err = std::io::Error::last_os_error();
            if err.raw_os_error() != Some(libc::EINTR) {
                return Err(MonorubyErr::errno_plain(&globals.store, &err));
            }
        } else if ret > 0 {
            let mut mask = 0;
            let writer = io.as_io_inner().tied_write_fd();
            for pfd in &fds {
                if pfd.revents & libc::POLLNVAL != 0 {
                    let err = std::io::Error::from_raw_os_error(libc::EBADF);
                    return Err(MonorubyErr::errno_plain(&globals.store, &err));
                }
                let ready = wait_events_of(pfd.revents);
                // A broken writing side does not make the stream readable.
                mask |= if Some(pfd.fd) == writer {
                    ready & 4
                } else {
                    ready
                };
            }
            return Ok(mask);
        }
        if let Some(dl) = deadline
            && std::time::Instant::now() >= dl
        {
            return Ok(0);
        }
        let pairs: Vec<(i32, i16)> = fds.iter().map(|pfd| (pfd.fd, pfd.events)).collect();
        crate::scheduler::wait_io_fds(vm, globals, &pairs, deadline)?;
    }
}

/// [`wait_io_events`] with select(2) as the judge of what is ready.
fn wait_io_events_by_select(
    vm: &mut Executor,
    globals: &mut Globals,
    io: Value,
    events: i32,
    timeout: Option<std::time::Duration>,
) -> Result<i32> {
    let sides = wait_sides(io, events)?;
    let mut fds = SelectFds::default();
    let mut ready: [FdSet; 3] = Default::default();
    for &(fd, events) in &sides {
        for (list, event) in [(&mut fds.read, 1), (&mut fds.write, 4), (&mut fds.error, 2)] {
            if events & event != 0 {
                list.push(fd);
            }
        }
    }
    // The descriptor may be waited for with a sleep, which its close does
    // not end.
    let check = || {
        if io.as_io_inner().is_closed() {
            return Err(MonorubyErr::ioerr("stream closed in another thread"));
        }
        Ok(())
    };
    if !wait_by_select(vm, globals, &fds, &mut ready, timeout, check)? {
        return Ok(0);
    }
    let [read, write, error] = &ready;
    let mut mask = 0;
    for (fd, _) in sides {
        for (set, event) in [(read, 1), (write, 4), (error, 2)] {
            if set.is_set(fd) {
                mask |= event;
            }
        }
    }
    Ok(mask)
}

/// Poll `self_val`'s descriptor for `events`, waiting up to `timeout_ms`
/// (negative: without end). Returns the ready revents, 0 on a timeout or an
/// interrupted call.
fn poll_single_fd(self_val: Value, events: i16, timeout_ms: i32) -> Result<i16> {
    if self_val.as_io_inner().is_closed() {
        return Err(self_val.as_io_inner().closed_error());
    }
    let fd = self_val.as_io_inner().wait_fd_for(events)?;
    let mut pfd = libc::pollfd {
        fd,
        events,
        revents: 0,
    };
    // SAFETY: `poll` accepts a pointer to an array of pollfd; we pass
    // exactly one element with length 1.
    let ret = unsafe { libc::poll(&mut pfd, 1, timeout_ms) };
    if ret < 0 {
        let err = std::io::Error::last_os_error();
        if err.raw_os_error() == Some(libc::EINTR) {
            return Ok(0);
        }
        return Err(MonorubyErr::ioerr(format!("poll failed: {err}")));
    }
    if (pfd.revents & (libc::POLLNVAL as i16)) != 0 {
        return Err(MonorubyErr::ioerr("closed stream"));
    }
    Ok(pfd.revents)
}

/// Parse an `IO#wait` mode Symbol (`:r`, `:read`, `:readable`,
/// `:w`, `:write`, `:writable`, `:rw`, `:read_write`,
/// `:readable_writable`) into the corresponding
/// `IO::READABLE`/`WRITABLE` event bits (CRuby's `wait_mode_sym`).
fn mode_symbol_to_events(name: &str) -> Option<i32> {
    match name {
        "r" | "read" | "readable" => Some(1),
        "w" | "write" | "writable" => Some(4),
        "rw" | "read_write" | "readable_writable" => Some(1 | 4),
        _ => None,
    }
}

/// The poll(2) events of an `IO#wait` mask. The bits are poll(2)'s own on
/// Linux, and CRuby hands the mask over as it is there, unknown ones
/// included.
fn poll_events_of(events: i32) -> i16 {
    if cfg!(target_os = "linux") {
        return events as i16;
    }
    let mut poll_events = 0;
    for (event, poll_event) in [(1, libc::POLLIN), (2, libc::POLLPRI), (4, libc::POLLOUT)] {
        if events & event != 0 {
            poll_events |= poll_event;
        }
    }
    poll_events
}

/// The `IO#wait` mask of what poll(2) reported (CRuby's `POLLIN_SET`,
/// `POLLOUT_SET` and `POLLEX_SET`): a hangup is readable, an error readable
/// and writable.
fn wait_events_of(revents: i16) -> i32 {
    const IN: i16 =
        libc::POLLRDNORM | libc::POLLRDBAND | libc::POLLIN | libc::POLLHUP | libc::POLLERR;
    const OUT: i16 = libc::POLLWRBAND | libc::POLLWRNORM | libc::POLLOUT | libc::POLLERR;
    let mut events = 0;
    if revents & IN != 0 {
        events |= 1;
    }
    if revents & libc::POLLPRI != 0 {
        events |= 2;
    }
    if revents & OUT != 0 {
        events |= 4;
    }
    events
}

/// In a non-blocking fiber with a fiber scheduler installed, the wait is
/// the scheduler's: `scheduler.io_wait(io, events, timeout)` (CRuby's
/// rb_io_wait), with the timeout as the caller gave it. `None` when
/// there is no scheduler to ask, or the fiber is blocking.
///
/// The wait belongs to `io`, which is what a `#close` looks at. With
/// `write_side`, what the scheduler is given is the IO that is written to.
fn scheduler_io_wait(
    vm: &mut Executor,
    globals: &mut Globals,
    io: Value,
    events: i64,
    timeout: Option<Value>,
    write_side: bool,
) -> Result<Option<Value>> {
    let Some(scheduler) = current_scheduler(vm) else {
        return Ok(None);
    };
    let waited = if write_side {
        write_side_io(globals, io)?
    } else {
        io
    };
    let waits = fiber_waits(globals, io)?;
    // The entry is made and taken out in Ruby (`builtins/io.rb`), which
    // is what the fiber's own `ensure` does when it is raised in.
    let args = [
        waits,
        scheduler,
        waited,
        Value::integer(events),
        timeout.unwrap_or_default(),
    ];
    let res = vm.invoke_method_inner(
        globals,
        IdentId::get_id("__fiber_wait"),
        globals.store[IO_CLASS].get_module().as_val(),
        &args,
        None,
        None,
    )?;
    Ok(Some(res))
}

/// `IO.__scheduler_wait(io, events, timeout)`: the answer of the fiber
/// scheduler to a wait, `false` for a timeout of its own. The C API's
/// `rb_io_wait` under a scheduler.
#[monoruby_builtin]
fn io_scheduler_wait(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    io: Value,
    events: i64,
    timeout: Value,
) -> Result<Value> {
    Ok(scheduler_io_wait(vm, globals, io, events, Some(timeout), false)?.unwrap_or_default())
}

/// The fiber scheduler that reads and writes for the current fiber
/// ([`scheduler_io_hooks`]).
pub(super) struct SchedulerIo {
    scheduler: Value,
    /// It defines `io_read`.
    pub(super) read: bool,
    /// It defines `io_write`.
    write: bool,
}

/// Whether the reads and the writes of the current fiber are its
/// scheduler's: CRuby's `rb_fiber_scheduler_io_read_memory` and
/// `rb_fiber_scheduler_io_write_memory` ask a scheduler that responds to
/// `io_read` / `io_write`, and do the system call themselves otherwise.
#[inline]
pub(super) fn scheduler_io_hooks(
    vm: &mut Executor,
    globals: &mut Globals,
) -> Result<Option<SchedulerIo>> {
    match current_scheduler(vm) {
        Some(scheduler) => Ok(Some(scheduler_io_hooks_of(vm, globals, scheduler)?)),
        None => Ok(None),
    }
}

#[cold]
fn scheduler_io_hooks_of(
    vm: &mut Executor,
    globals: &mut Globals,
    scheduler: Value,
) -> Result<SchedulerIo> {
    let read = scheduler_responds(vm, globals, scheduler, "io_read")?;
    let write = scheduler_responds(vm, globals, scheduler, "io_write")?;
    Ok(SchedulerIo {
        scheduler,
        read,
        write,
    })
}

/// A read or a write of a non-blocking fiber that its scheduler has no
/// hook for, and that is about to be made by a system call.
///
/// CRuby makes the IO::Buffer of the memory before it asks the scheduler
/// (`rb_fiber_scheduler_io_read_memory` and its relatives call
/// `rb_io_buffer_new`, then the function that looks for the hook), so the
/// first such read or write of a process says that IO::Buffer is
/// experimental although no buffer is seen by anyone (#3352).
#[cold]
pub(super) fn scheduler_has_no_hook(vm: &mut Executor, globals: &mut Globals) -> Result<()> {
    super::io_buffer::experimental(vm, globals)
}

/// `rb_respond_to(scheduler, name)`.
fn scheduler_responds(
    vm: &mut Executor,
    globals: &mut Globals,
    scheduler: Value,
    name: &str,
) -> Result<bool> {
    let name = IdentId::get_id(name);
    match globals.check_method(scheduler, IdentId::RESPOND_TO_) {
        Some(fid) if Some(fid) != globals.store.respond_to_fid() => Ok(vm
            .invoke_func_inner(globals, fid, scheduler, &[Value::symbol(name)], None, None)?
            .as_bool()),
        _ => crate::builtins::basic_obj_respond_to(
            vm,
            globals,
            scheduler,
            name,
            false,
            RefinementSetId::EMPTY,
        ),
    }
}

/// The list of the waits on `io` that a fiber scheduler was asked for
/// ([`fiber_waits_id`]).
fn fiber_waits(globals: &mut Globals, io: Value) -> Result<Value> {
    if let Some(waits) = own_ivar(globals, io, fiber_waits_id()) {
        return Ok(waits);
    }
    let waits = Value::array_empty();
    globals.store.set_ivar(io, fiber_waits_id(), waits)?;
    Ok(waits)
}

/// A read of up to `size` bytes of `io` that the fiber scheduler does:
/// `scheduler.io_read(io, buffer, 0, 0)`, or `io_pread(io, buffer, from,
/// 0, 0)` for a read at the position `from` (`IO.__fiber_read` in
/// `builtins/io.rb`). `None` when the read is to be asked for again, after
/// an `EINTR` or the wait an `EAGAIN` calls for.
fn scheduler_read(
    vm: &mut Executor,
    globals: &mut Globals,
    io: Value,
    scheduler: Value,
    size: usize,
    from: Option<i64>,
) -> Result<Option<Fed>> {
    Ok(
        match scheduler_read_once(vm, globals, io, scheduler, size, from)? {
            Ok(data) => Some(Fed::Data(data)),
            Err(libc::EINTR) => None,
            Err(libc::EAGAIN) => {
                scheduler_wait_fd(vm, globals, io, libc::POLLIN, Limit::Never)?;
                None
            }
            Err(errno) => Some(Fed::Fail(errno)),
        },
    )
}

/// `IO#sysread` of up to `size` bytes of `io` where the fiber scheduler
/// reads: one `io_read`, whose answer is the outcome. `rb_io_sysread`
/// hands a negative one to `rb_sys_fail` as it is, so an `-EAGAIN` or an
/// `-EINTR` raises there, where the buffered reads wait or ask again
/// ([`scheduler_read`], #3310). `None` where the scheduler has no
/// `io_read`.
#[cold]
fn scheduler_sysread(
    vm: &mut Executor,
    globals: &mut Globals,
    io: Value,
    scheduler: Value,
    size: usize,
) -> Result<Option<Vec<u8>>> {
    if !scheduler_responds(vm, globals, scheduler, "io_read")? {
        // A read with bytes buffered is refused, with no system call.
        if !io.as_io_inner().has_buffered_data() {
            scheduler_has_no_hook(vm, globals)?;
        }
        return Ok(None);
    }
    flush_before_read(vm, globals, io)?;
    match scheduler_read_once(vm, globals, io, scheduler, size, None)? {
        Ok(bytes) => Ok(Some(bytes)),
        Err(errno) => {
            let err = std::io::Error::from_raw_os_error(errno);
            Err(io
                .as_io_inner()
                .errno_for(&globals.store, &err, "rb_io_sysread"))
        }
    }
}

/// One `io_read` (or, with `from`, `io_pread`) of the fiber scheduler for
/// up to `size` bytes of `io`: the bytes it read, or the `errno` it
/// answered.
fn scheduler_read_once(
    vm: &mut Executor,
    globals: &mut Globals,
    io: Value,
    scheduler: Value,
    size: usize,
    from: Option<i64>,
) -> Result<std::result::Result<Vec<u8>, i32>> {
    let waits = fiber_waits(globals, io)?;
    let args = [
        waits,
        scheduler,
        io,
        Value::integer(size as i64),
        from.map(Value::integer).unwrap_or_default(),
    ];
    let res = vm.invoke_method_inner(
        globals,
        IdentId::get_id("__fiber_read"),
        globals.store[IO_CLASS].get_module().as_val(),
        &args,
        None,
        None,
    )?;
    if let Some(bytes) = res.is_rstring_inner() {
        return Ok(Ok(bytes.as_bytes().to_vec()));
    }
    Ok(Err(res.try_fixnum().map_or(libc::EIO, |n| -n as i32)))
}

/// `File.read` and its relatives where the fiber scheduler reads
/// (`hooks.read`): up to `limit` bytes of the descriptor `fd`, which is
/// open on `path`, onto `buf`. The scheduler is handed a File of the
/// same open file. As CRuby's `io_fread` it is asked for what a regular
/// file has left, and by the buffer where that is not known.
pub(super) fn scheduler_read_onto(
    vm: &mut Executor,
    globals: &mut Globals,
    hooks: &SchedulerIo,
    fd: i32,
    path: &FilePath,
    limit: u64,
    buf: &mut Vec<u8>,
) -> Result<()> {
    use std::os::fd::FromRawFd;
    let fail = |globals: &Globals, err: &std::io::Error| {
        MonorubyErr::errno_with_path(&globals.store, err, "io_fread", path)
    };
    // SAFETY: `fd` is open.
    let dup = unsafe { libc::dup(fd) };
    if dup < 0 {
        return Err(fail(globals, &std::io::Error::last_os_error()));
    }
    // SAFETY: `dup` is a descriptor nothing else owns.
    let file = unsafe { std::fs::File::from_raw_fd(dup) };
    let rest = |file: &std::fs::File| {
        use std::io::Seek;
        let mut file = file;
        let len = file.metadata().ok().filter(|m| m.is_file())?.len();
        Some(len.saturating_sub(file.stream_position().ok()?))
    };
    let mut known = rest(&file);
    let mut io = Value::new_file(file, path.display(), Some(path.raw()), true, false);
    let res = vm.with_temp_scope(|vm| {
        vm.temp_push(io);
        let mut left = limit;
        while left > 0 {
            let want = match known {
                Some(rest) if rest > 0 => rest,
                _ => crate::value::rvalue::io::IO_BUF_CAPA as u64,
            }
            .min(left)
            .min(isize::MAX as u64 >> 8) as usize;
            match scheduler_read(vm, globals, io, hooks.scheduler, want, None)? {
                None => {}
                Some(Fed::Fail(errno)) => {
                    return Err(fail(globals, &std::io::Error::from_raw_os_error(errno)));
                }
                Some(Fed::Data(bytes)) if bytes.is_empty() => break,
                Some(Fed::Data(bytes)) => {
                    left -= bytes.len() as u64;
                    known = known.map(|rest| rest.saturating_sub(bytes.len() as u64));
                    buf.extend_from_slice(&bytes);
                }
            }
        }
        Ok(())
    });
    let _ = io.as_io_inner_mut().close(&globals.store);
    res
}

/// One `scheduler.io_write(io, buffer, 0, 0)` of `bytes`, or
/// `io_pwrite(io, buffer, from, 0, 0)` for a write at the position `from`
/// (`IO.__fiber_write`): how many bytes it wrote, or `-errno`.
fn scheduler_write_once(
    vm: &mut Executor,
    globals: &mut Globals,
    io: Value,
    scheduler: Value,
    bytes: &[u8],
    from: Option<i64>,
) -> Result<i64> {
    let target = write_side_io(globals, io)?;
    let waits = fiber_waits(globals, io)?;
    let args = [
        waits,
        scheduler,
        target,
        Value::bytes_from_slice(bytes),
        from.map(Value::integer).unwrap_or_default(),
    ];
    let res = vm.invoke_method_inner(
        globals,
        IdentId::get_id("__fiber_write"),
        globals.store[IO_CLASS].get_module().as_val(),
        &args,
        None,
        None,
    )?;
    Ok(res.try_fixnum().unwrap_or(-(libc::EIO as i64)))
}

/// One write of `bytes` that the fiber scheduler does for `syswrite`
/// (`from` is `None`) or `pwrite`: how many bytes it wrote. `func` names
/// the operation in the message of a failure.
fn scheduler_write_at(
    vm: &mut Executor,
    globals: &mut Globals,
    io: Value,
    scheduler: Value,
    bytes: &[u8],
    from: Option<i64>,
    func: &str,
) -> Result<Value> {
    loop {
        let n = scheduler_write_once(vm, globals, io, scheduler, bytes, from)?;
        match -n as i32 {
            _ if n >= 0 => return Ok(Value::integer(n.min(bytes.len() as i64))),
            libc::EINTR => {}
            libc::EAGAIN => {
                scheduler_wait_fd(vm, globals, io, libc::POLLOUT, Limit::Never)?;
            }
            errno => {
                let err = std::io::Error::from_raw_os_error(errno);
                return Err(io.as_io_inner().errno_for(&globals.store, &err, func));
            }
        }
    }
}

/// The fiber scheduler of the current fiber where it defines `name`, a
/// hook for one operation (`io_pread`, `io_pwrite`, the `io_write` of
/// `syswrite`), which the caller is about to make itself otherwise
/// ([`scheduler_has_no_hook`]).
fn scheduler_defining(
    vm: &mut Executor,
    globals: &mut Globals,
    name: &str,
) -> Result<Option<Value>> {
    let Some(scheduler) = current_scheduler(vm) else {
        return Ok(None);
    };
    if scheduler_responds(vm, globals, scheduler, name)? {
        return Ok(Some(scheduler));
    }
    scheduler_has_no_hook(vm, globals)?;
    Ok(None)
}

/// What `io` has buffered for writing goes out before an operation that
/// finds nothing left to write then (a seek, `fsync`). [`IoInner::flush`]
/// by itself cannot wait for room in the descriptor.
pub(super) fn flush_buffered(vm: &mut Executor, globals: &mut Globals, io: Value) -> Result<()> {
    if io.as_io_inner().write_data_buffered() {
        flush_pending(vm, globals, io)?;
    }
    Ok(())
}

/// The writes to `io` an operation made, which the fiber scheduler does:
/// `scheduler.io_write(io, buffer, 0, 0)` for each (`IO.__fiber_write`),
/// again with the rest when it wrote less.
fn scheduler_write(
    vm: &mut Executor,
    globals: &mut Globals,
    io: Value,
    scheduler: Value,
    chunks: Vec<Vec<u8>>,
) -> Result<()> {
    for chunk in chunks {
        let mut rest = chunk.as_slice();
        while !rest.is_empty() {
            let written = scheduler_write_once(vm, globals, io, scheduler, rest, None)?;
            if written > 0 {
                rest = &rest[(written as usize).min(rest.len())..];
                continue;
            }
            match -written as i32 {
                libc::EINTR => {}
                // Nothing written is no room.
                0 | libc::EAGAIN => {
                    scheduler_wait_fd(vm, globals, io, libc::POLLOUT, Limit::Never)?;
                }
                errno => {
                    let err = std::io::Error::from_raw_os_error(errno);
                    return Err(io.as_io_inner().errno_for(
                        &globals.store,
                        &err,
                        "rb_sys_fail_on_write",
                    ));
                }
            }
        }
    }
    Ok(())
}

/// The fiber scheduler a wait of the current fiber goes to: the thread's,
/// in a non-blocking fiber.
#[inline]
fn current_scheduler(vm: &mut Executor) -> Option<Value> {
    let scheduler = crate::builtins::thread_fiber_scheduler(vm)?;
    (!vm.is_fiber_blocking()).then_some(scheduler)
}

/// The hidden instance variable of an IO holding the waits on it that a
/// fiber scheduler was asked for and that are not over (CRuby's
/// `rb_io::blocking_operations`).
fn fiber_waits_id() -> IdentId {
    IdentId::get_id("/__fiber_waits")
}

/// A hidden instance variable of `io` that its copies do not take over:
/// [`io_initialize_copy`] leaves `nil` in them.
fn own_ivar(globals: &Globals, io: Value, name: IdentId) -> Option<Value> {
    globals.store.get_ivar(io, name).filter(|v| !v.is_nil())
}

/// The hidden instance variable of a duplex `popen` stream holding its
/// [`write_side_io`], and of that one holding the stream.
fn write_side_id() -> IdentId {
    IdentId::get_id("/__write_side")
}

/// The IO that is written to when `io` is: another object, whose
/// `#fileno` is the pipe to the child's stdin, for a duplex `popen`
/// stream, and `io` itself for any other (CRuby's `GetWriteIO`).
///
/// CRuby keeps the two sides of such a stream as two IOs
/// (`tied_io_for_writing`). Here the stream has both descriptors, so the
/// second object is made when it is first asked for, over the descriptor
/// and the write buffer of the stream ([`IoInner::write_side`]). It keeps
/// the stream alive, is closed with its write side, and closes that when
/// it is closed itself.
pub(crate) fn write_side_io(globals: &mut Globals, io: Value) -> Result<Value> {
    if !io.as_io_inner().is_duplex_pipe() {
        return Ok(io);
    }
    if let Some(side) = own_ivar(globals, io, write_side_id()) {
        return Ok(side);
    }
    let Some(inner) = io.as_io_inner().write_side() else {
        return Ok(io);
    };
    // A plain IO, whatever subclass `popen` was called on.
    let side = Value::new_io_with_class(inner, IO_CLASS);
    globals.store.set_ivar(io, write_side_id(), side)?;
    globals.store.set_ivar(side, write_side_id(), io)?;
    Ok(side)
}

/// The duplex `popen` stream that `io` is the [`write_side_io`] of.
fn write_side_owner(globals: &Globals, io: Value) -> Option<Value> {
    if !io.as_io_inner().is_write_side() {
        return None;
    }
    own_ivar(globals, io, write_side_id())
}

/// Close the [`write_side_io`] of a duplex `popen` stream that has no
/// other side any more. (A copy that is being made has the original's in
/// its instance variable, which is left alone.)
fn close_write_side_io(globals: &Globals, io: Value) {
    if let Some(mut side) = own_ivar(globals, io, write_side_id())
        && write_side_owner(globals, side).is_some_and(|owner| owner.id() == io.id())
    {
        side.as_io_inner_mut().close_kind();
    }
}

/// `IO::READABLE | IO::PRIORITY | IO::WRITABLE`.
const ANY_EVENT: i64 = 7;

/// Let go of the fibers that wait on `io` for one of `events` through a
/// fiber scheduler, as `io` has been closed: each gets its scheduler's
/// `#fiber_interrupt` with an IOError, and the closing fiber waits until
/// they have left (CRuby's `rb_thread_io_close_interrupt` and
/// `rb_thread_io_close_wait`). The descriptor is still open meanwhile, so
/// that a scheduler can take its number out of what it watches.
fn interrupt_fiber_waits(
    vm: &mut Executor,
    globals: &mut Globals,
    io: Value,
    events: i64,
) -> Result<()> {
    let Some(waits) = own_ivar(globals, io, fiber_waits_id()) else {
        return Ok(());
    };
    if waits.as_array().is_empty() {
        return Ok(());
    }
    vm.invoke_method_inner(
        globals,
        IdentId::get_id("__interrupt_fiber_waits"),
        globals.store[IO_CLASS].get_module().as_val(),
        &[waits, Value::integer(events)],
        None,
        None,
    )?;
    Ok(())
}

/// The wait itself of `IO#wait` and its relatives (CRuby's
/// `io_wait_event`): `nil` on a timeout, else the IO (`return_io`) or the
/// mask of the events that are ready; `false` when something is ready but
/// none of `events` (the end of a pipe, to who waits to write). A fiber
/// scheduler answers in the place of the descriptor; an answer of its that
/// is no Integer is the TypeError `RB_NUM2INT` raises.
///
/// It looks at the descriptor only: what the stream has read ahead is the
/// caller's to look at ([`IoInner::has_buffered_data`]).
fn io_wait_event(
    vm: &mut Executor,
    globals: &mut Globals,
    io: Value,
    events: i32,
    timeout: Option<Value>,
    return_io: bool,
) -> Result<Value> {
    let mask = match scheduler_io_wait(vm, globals, io, events as i64, timeout, false)? {
        Some(res) if !res.as_bool() => return Ok(Value::nil()),
        Some(res) => match res.try_fixnum() {
            Some(mask) => {
                if mask & events as i64 != 0 && !return_io {
                    return Ok(res);
                }
                mask as i32
            }
            None => {
                return Err(MonorubyErr::no_implicit_conversion(
                    &globals.store,
                    res,
                    INTEGER_CLASS,
                ));
            }
        },
        None => {
            let timeout = wait_timeout(vm, globals, io, timeout)?;
            let mask = wait_io_events(vm, globals, io, events, timeout)?;
            if mask == 0 {
                return Ok(Value::nil());
            }
            mask
        }
    };
    Ok(if mask & events == 0 {
        Value::bool(false)
    } else if return_io {
        io
    } else {
        Value::integer(mask as i64)
    })
}

/// How long a wait for `io` may take: `timeout`, or what `IO#timeout` says
/// where it is `nil` or left out.
fn wait_timeout(
    vm: &mut Executor,
    globals: &mut Globals,
    io: Value,
    timeout: Option<Value>,
) -> Result<Option<std::time::Duration>> {
    match timeout {
        Some(timeout) if !timeout.is_nil() => {
            super::kernel::time_interval(vm, globals, timeout).map(Some)
        }
        _ => stream_timeout(vm, globals, io),
    }
}

/// `IO#timeout` of `io` as a duration.
fn stream_timeout(
    vm: &mut Executor,
    globals: &mut Globals,
    io: Value,
) -> Result<Option<std::time::Duration>> {
    if !io.as_io_inner().has_timeout() {
        return Ok(None);
    }
    match globals.store.get_ivar(io, io_timeout_ivar()) {
        Some(timeout) if !timeout.is_nil() => {
            super::kernel::time_interval(vm, globals, timeout).map(Some)
        }
        _ => Ok(None),
    }
}

/// `IO.__wait(io, events, timeout)`: CRuby's `rb_io_wait` where no fiber
/// scheduler is set, for the C API layer. The mask of the ready events,
/// whatever was asked, or `false` on a timeout.
#[monoruby_builtin]
fn io_wait_mask(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    io: Value,
    events: Value,
    timeout: Value,
) -> Result<Value> {
    let timeout = wait_timeout(vm, globals, io, Some(timeout))?;
    let events = events.num2int(vm, globals)?;
    let mask = wait_io_events(vm, globals, io, events, timeout)?;
    Ok(if mask == 0 {
        Value::bool(false)
    } else {
        Value::integer(mask as i64)
    })
}

///
/// ### IO#wait
///
/// - wait(events, timeout) -> Integer | false | nil
/// - wait(*event_or_timeout) -> self | true | false | nil
///
/// Two arguments, neither of them a Symbol, are an event mask and a
/// timeout, and the answer is the mask of the ready events. In any other
/// shape a Symbol (`:r`, `:w`, `:rw`, ...) adds its events, a non-Symbol
/// is the timeout, the events default to `IO::READABLE`, and the answer
/// is the IO. What the stream has read ahead makes it readable whatever
/// the descriptor says: `true`, or `IO::READABLE` in the mask form.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/wait.html]
#[monoruby_builtin]
fn io_wait(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] args: Array,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let return_io = args.len() != 2 || args.iter().any(|a| a.try_symbol().is_some());

    let mut events: i32 = 0;
    let mut timeout: Option<Value> = None;
    if return_io {
        for arg in args.iter().copied() {
            if let Some(sym) = arg.try_symbol() {
                let name = sym.get_name();
                match mode_symbol_to_events(&name) {
                    Some(bits) => events |= bits,
                    None => {
                        return Err(MonorubyErr::argumenterr(format!(
                            "unsupported mode: {name}"
                        )));
                    }
                }
            } else if timeout.is_none() {
                super::kernel::time_interval(vm, globals, arg)?;
                timeout = Some(arg);
            } else {
                return Err(MonorubyErr::argumenterr("timeout given more than once"));
            }
        }
        if events == 0 {
            events = 1;
        }
    } else {
        events = args[0].num2int(vm, globals)?;
        if events <= 0 {
            return Err(MonorubyErr::argumenterr(
                "Events must be positive integer!",
            ));
        }
        timeout = Some(args[1]);
    }

    let inner = self_val.as_io_inner();
    if inner.is_closed() {
        return Err(inner.closed_error());
    }
    if events & 1 != 0 && inner.has_buffered_data() {
        return Ok(if return_io {
            Value::bool(true)
        } else {
            Value::integer(1)
        });
    }
    io_wait_event(vm, globals, self_val, events, timeout, return_io)
}

///
/// ### IO#wait_readable
///
/// - wait_readable(timeout = nil) -> self | true | false | nil
///
/// `true` at once when the stream has read ahead of its reader.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/wait_readable.html]
#[monoruby_builtin]
fn io_wait_readable(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let self_val = lfp.self_val();
    self_val.as_io_inner().ensure_readable()?;
    flush_before_read(vm, globals, self_val)?;
    if self_val.as_io_inner().has_buffered_data() {
        return Ok(Value::bool(true));
    }
    io_wait_event(vm, globals, self_val, 1, arg0, true)
}

///
/// ### IO#wait_writable
///
/// - wait_writable(timeout = nil) -> self | false | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/wait_writable.html]
#[monoruby_builtin]
fn io_wait_writable(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let self_val = lfp.self_val();
    self_val.as_io_inner().ensure_writable()?;
    io_wait_event(vm, globals, self_val, 4, arg0, true)
}

///
/// ### IO#wait_priority
///
/// - wait_priority(timeout = nil) -> self | true | false | nil
///
/// `true` at once when the stream has read ahead of its reader.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/wait_priority.html]
#[monoruby_builtin]
fn io_wait_priority(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let self_val = lfp.self_val();
    self_val.as_io_inner().ensure_readable()?;
    flush_before_read(vm, globals, self_val)?;
    if self_val.as_io_inner().has_buffered_data() {
        return Ok(Value::bool(true));
    }
    io_wait_event(vm, globals, self_val, 2, arg0, true)
}

///
/// ### IO.copy_stream
///
/// - IO.copy_stream(src, dst) -> Integer
/// - IO.copy_stream(src, dst, copy_length) -> Integer
/// - IO.copy_stream(src, dst, copy_length, src_offset) -> Integer
///
/// Streams from `src` to `dst` in chunks: `src`/`dst` are IOs, file names
/// (String / `#to_path`), or arbitrary objects speaking the read
/// (`#readpartial(len, buf)` / `#read(len, buf)`) or write (`#write`)
/// protocol. Returns the number of bytes copied.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/s/copy_stream.html]
#[monoruby_builtin]
fn io_copy_stream(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
    arg2: Option<Value>,
    arg3: Option<Value>,
) -> Result<Value> {
    vm.with_temp_scope(|vm| copy_stream_body(vm, globals, arg0, arg1, arg2, arg3))
}

/// Whether the exception given is the one a closed stream raises, which
/// the block form of `IO.open` takes for "closed already" (CRuby's
/// `ignore_closed_stream`): one whose own message, not what `#message`
/// answers, is exactly "closed stream".
#[monoruby_builtin]
fn closed_stream_error_p(
    _: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    exc: Value,
) -> Result<Value> {
    let Some(ex) = exc.is_exception() else {
        return Ok(Value::bool(false));
    };
    // A message that is no String is not that one, whatever it reads as.
    let closed = ex.mesg.is_none_or(|mesg| mesg.is_rstring().is_some())
        && super::exception::message_value(&globals.store, exc)
            .as_rstring_inner()
            .as_bytes()
            == b"closed stream";
    Ok(Value::bool(closed))
}

/// [`io_copy_stream`]'s work, inside its temp scope: what this pushes on
/// the temp stack stays rooted until the copy is over.
fn copy_stream_body(
    vm: &mut Executor,
    globals: &mut Globals,
    arg0: Value,
    arg1: Value,
    arg2: Option<Value>,
    arg3: Option<Value>,
) -> Result<Value> {
    const CHUNK: usize = 16 * 1024;
    const DST_FLAGS: i32 = libc::O_WRONLY | libc::O_CREAT | libc::O_TRUNC;

    let copy_length: Option<u64> = match arg2 {
        // A negative length is no length, and a negative offset no offset,
        // as in CRuby.
        Some(v) if !v.is_nil() => u64::try_from(v.num2long(vm, globals)?).ok(),
        _ => None,
    };
    let src_offset: Option<u64> = match arg3 {
        Some(v) if !v.is_nil() => u64::try_from(v.num2long(vm, globals)?).ok(),
        _ => None,
    };

    // What a copy endpoint is: a real IO, a file path, or an object
    // speaking the read/write protocol.
    enum Src {
        Io(Value),
        Path(FilePath),
        Obj(Value, IdentId), // reader method: readpartial or read
    }
    enum Dst {
        Io(Value),
        Path(FilePath),
        Obj(Value),
    }

    let is_io = |v: Value| v.try_rvalue().is_some_and(|rv| rv.ty() == ObjTy::IO);
    // CRuby's endpoint resolution order: an IO (or anything `#to_io`
    // converts, e.g. Tempfile) is used as an IO *before* the `#to_path` /
    // String file-name form is considered.
    let to_io = |vm: &mut Executor, globals: &mut Globals, v: Value| -> Result<Value> {
        if !is_io(v)
            && let Some(converted) =
                crate::coerce::check_funcall(vm, globals, v, IdentId::get_id("to_io"))?
            && is_io(converted)
        {
            return Ok(converted);
        }
        Ok(v)
    };
    let src_v = to_io(vm, globals, arg0)?;
    // A `to_io` can make a fresh IO that only `src_v` refers to, and Ruby
    // runs from here on (the destination's conversions, an object end's
    // `#write`) while the copy also parks the thread: root it.
    vm.temp_push(src_v);
    let src = if is_io(src_v) {
        src_v.as_io_inner().ensure_readable()?;
        src_v.as_io_inner().check_byte_readable()?;
        Src::Io(src_v)
    } else if src_v.is_rstring().is_some()
        || globals.check_method(src_v, IdentId::TO_PATH).is_some()
    {
        Src::Path(FilePath::new(&*src_v.coerce_to_path_rstring(vm, globals)?))
    } else {
        // Object protocol: #readpartial is preferred over #read.
        let rp = IdentId::get_id("readpartial");
        let rd = IdentId::get_id("read");
        let m = if globals.check_method(src_v, rp).is_some() {
            rp
        } else if globals.check_method(src_v, rd).is_some() {
            rd
        } else {
            return Err(MonorubyErr::typeerr(format!(
                "no implicit conversion of {} into IO",
                src_v.builtin_class_name(globals)
            ))
            .quoting(globals, src_v));
        };
        Src::Obj(src_v, m)
    };

    let dst_v = to_io(vm, globals, arg1)?;
    // Likewise for a destination `to_io` made.
    vm.temp_push(dst_v);
    let dst = if is_io(dst_v) {
        dst_v.as_io_inner().ensure_writable()?;
        Dst::Io(dst_v)
    } else if dst_v.is_rstring().is_some()
        || globals.check_method(dst_v, IdentId::TO_PATH).is_some()
    {
        Dst::Path(FilePath::new(&*dst_v.coerce_to_path_rstring(vm, globals)?))
    } else if globals.check_method(dst_v, IdentId::get_id("write")).is_some() {
        Dst::Obj(dst_v)
    } else {
        return Err(MonorubyErr::typeerr(format!(
            "no implicit conversion of {} into IO",
            dst_v.builtin_class_name(globals)
        ))
        .quoting(globals, dst_v));
    };

    // Length 0: copy nothing. The source is never read and no `#write`
    // is dispatched, but a destination named by path is still created
    // and truncated, as CRuby's `copy_stream` opens it either way.
    if copy_length == Some(0) {
        if let Dst::Path(path) = &dst {
            open_path(vm, globals, path, DST_FLAGS)?;
        }
        return Ok(Value::integer(0));
    }

    // A path source is opened (and closed on scope exit) as a plain
    // read-only IO; the transient Value is GC-rooted below.
    let mut src_io_owned: Option<Value> = None;
    let mut src_val = match &src {
        Src::Io(v) => Some(*v),
        Src::Path(p) => {
            let file = open_path(vm, globals, p, libc::O_RDONLY)?;
            let v = Value::new_file(file, p.display(), Some(p.raw()), true, false);
            // Other threads run while the destination is opened.
            vm.temp_push(v);
            src_io_owned = Some(v);
            Some(v)
        }
        Src::Obj(..) => None,
    };
    let mut dst_io_owned: Option<Value> = None;
    let mut dst_val = match &dst {
        Dst::Io(v) => Some(*v),
        Dst::Path(p) => {
            let file = open_path(vm, globals, p, DST_FLAGS)?;
            let v = Value::new_file(file, p.display(), Some(p.raw()), false, true);
            dst_io_owned = Some(v);
            Some(v)
        }
        Dst::Obj(_) => None,
    };

    let result = vm.with_temp_scope(|vm| {
        if let Some(v) = dst_io_owned {
            vm.temp_push(v);
        }

        // `copy_stream_body`: a descriptor destination is put in binary
        // mode before anything is written (`io_ascii8bit_binmode`). It
        // may allocate, so the endpoints opened above are rooted first.
        if let Some(v) = dst_val {
            ascii8bit_binmode(globals, v)?;
        }

        // Both ends are descriptors: CRuby's own copy loop on the fds.
        if let (Some(s), Some(d)) = (src_val, dst_val) {
            return copy_stream_fds(
                vm,
                globals,
                s,
                d,
                src_offset,
                copy_length,
                src_io_owned.is_some(),
            );
        }

        // Raised once both ends are open: a destination given by path has
        // been created by now.
        if src_val.is_none() && src_offset.is_some() {
            return Err(MonorubyErr::argumenterr(
                "cannot specify src_offset for non-IO",
            ));
        }

        // Write one chunk to the destination, looping over partial
        // writes. Object destinations dispatch #write and read back the
        // written byte count.
        let mut write_chunk = |vm: &mut Executor,
                               globals: &mut Globals,
                               chunk: &[u8]|
         -> Result<()> {
            match (&dst, &mut dst_val) {
                (Dst::Obj(obj), _) => {
                    let mut rest = chunk;
                    while !rest.is_empty() {
                        let s = Value::bytes(rest.to_vec());
                        let n = vm
                            .invoke_method_inner(
                                globals,
                                IdentId::get_id("write"),
                                *obj,
                                &[s],
                                None,
                                None,
                            )?
                            .num2long(vm, globals)?;
                        let n = (n.max(0) as usize).min(rest.len());
                        if n == 0 {
                            return Err(MonorubyErr::ioerr("write failed"));
                        }
                        rest = &rest[n..];
                    }
                    Ok(())
                }
                (_, Some(v)) => {
                    // Flush per chunk: copy_stream must not buffer (a
                    // pipe reader on the other side expects the data
                    // immediately — Rust's stdout is block-buffered).
                    let mut vv = *v;
                    let mut done = 0;
                    plain_io_region(vm, globals, vv, libc::POLLOUT, Limit::Call, |_store| {
                        vv.as_io_inner_mut().write(chunk, &mut done, _store)
                    })?;
                    flush_buffered(vm, globals, vv)
                }
                _ => unreachable!(),
            }
        };

        // CRuby's `copy_stream_fallback`: an EOFError ends the copy,
        // whichever end raises it.
        let mut copied: u64 = 0;
        let mut copy = || -> Result<()> {
            match (&src, &mut src_val) {
                // IO source with an explicit offset: pread(2)-style reads on
                // the raw fd, leaving the source's own position untouched.
                (_, Some(v)) if src_offset.is_some() => {
                    let fd = v.as_io_inner().fileno()?;
                    let mut offset = src_offset.unwrap() as libc::off_t;
                    loop {
                        let want = match copy_length {
                            Some(l) => ((l - copied) as usize).min(CHUNK),
                            None => CHUNK,
                        };
                        if want == 0 {
                            break;
                        }
                        let mut buf = vec![0u8; want];
                        // SAFETY: fd is a live descriptor; buf is a valid
                        // writable buffer of `want` bytes.
                        let n = unsafe {
                            libc::pread(fd, buf.as_mut_ptr() as *mut libc::c_void, want, offset)
                        };
                        if n < 0 {
                            let err = std::io::Error::last_os_error();
                            // A pipe/socket source cannot seek: ESPIPE.
                            return Err(MonorubyErr::errno_with_msg(
                                &globals.store,
                                &err,
                                "pread",
                            ));
                        }
                        if n == 0 {
                            break;
                        }
                        buf.truncate(n as usize);
                        write_chunk(vm, globals, &buf)?;
                        copied += n as u64;
                        offset += n as libc::off_t;
                    }
                }
                // IO source at its current position: readpartial-style
                // streaming so pipe data flows through without waiting for
                // EOF (and the source position advances).
                (_, Some(v)) => {
                    loop {
                        let want = match copy_length {
                            Some(l) => ((l - copied) as usize).min(CHUNK),
                            None => CHUNK,
                        };
                        if want == 0 {
                            break;
                        }
                        let mut vv = *v;
                        let chunk = plain_io_region(vm, globals, vv, libc::POLLIN, Limit::Call, |store| {
                            vv.as_io_inner_mut().readpartial(want, store)
                        })?;
                        if chunk.is_empty() {
                            break;
                        }
                        write_chunk(vm, globals, &chunk)?;
                        copied += chunk.len() as u64;
                    }
                }
                // Object source: dispatch #readpartial/#read(len, buf) until
                // nil (read) or EOFError (readpartial). What is copied is what
                // the method left in the buffer; its value only says whether
                // `read` is at the end.
                (Src::Obj(obj, meth), _) => {
                    let is_read = *meth == IdentId::get_id("read");
                    let buf = Value::bytes(vec![]);
                    vm.temp_push(buf);
                    // What is left to copy. A source that gives more than it
                    // was asked for takes it below 0, and the copy goes on to
                    // the end then, as in CRuby.
                    let mut rest = copy_length.map(|l| l as i64);
                    while rest != Some(0) {
                        let want = rest.map_or(CHUNK as i64, |rest| rest.min(CHUNK as i64));
                        let res = vm.invoke_method_inner(
                            globals,
                            *meth,
                            *obj,
                            &[Value::integer(want), buf],
                            None,
                            None,
                        )?;
                        if is_read && res.is_nil() {
                            break;
                        }
                        let bytes = buf.as_rstring_inner().as_bytes().to_vec();
                        write_chunk(vm, globals, &bytes)?;
                        copied += bytes.len() as u64;
                        rest = rest.map(|rest| rest - bytes.len() as i64);
                        if is_read && bytes.is_empty() {
                            break;
                        }
                    }
                }
                _ => unreachable!(),
            }
            Ok(())
        };
        match copy() {
            Err(err) if !err.is_eof_error(&globals.store) => Err(err),
            _ => Ok(copied),
        }
    });

    // Close only the endpoints this call opened (path forms); IO
    // arguments are left open, per CRuby.
    if let Some(mut v) = src_io_owned {
        let _ = v.as_io_inner_mut().close(&globals.store);
    }
    if let Some(mut v) = dst_io_owned {
        let _ = v.as_io_inner_mut().close(&globals.store);
    }
    Ok(Value::integer(result? as i64))
}

/// `IO.copy_stream` between two descriptors: CRuby's `copy_stream_body`
/// from the point both endpoints are known to have one, and the
/// `nogvl_copy_stream_func` it runs.
///
/// 1. Without a source offset, what the source has already buffered
///    (pushback and read-ahead) goes first, through the destination's
///    buffered write (`io_binwrite`, failing as `rb_sys_fail_on_write`).
/// 2. The destination's write buffer is flushed (`IOError` "flush
///    failed" when that fails).
/// 3. The rest is copied on the raw fds: `copy_file_range(2)`, then
///    `sendfile(2)` (both Linux, regular-file source only), then a
///    `read` / `pread` + `write` loop. A failure raises the `Errno::*`
///    named after the syscall that failed (`"Broken pipe - sendfile"`,
///    `"No space left on device - write"`), as CRuby's
///    `rb_syserr_fail(errno, stp->syserr)` does.
///
/// Each syscall runs inside [`blocking_io_region`], so `EAGAIN` parks on
/// the fd and `EINTR` runs the pending interrupts before it is retried,
/// with the progress kept outside the closure.
fn copy_stream_fds(
    vm: &mut Executor,
    globals: &mut Globals,
    mut src: Value,
    mut dst: Value,
    src_offset: Option<u64>,
    copy_length: Option<u64>,
    src_owned: bool,
) -> Result<u64> {
    let mut copied: u64 = 0;
    let mut remaining = copy_length;

    if src_offset.is_none() {
        let max = remaining.map_or(usize::MAX, |l| l.min(usize::MAX as u64) as usize);
        let buffered = src.as_io_inner_mut().take_read_buffered(max);
        if !buffered.is_empty() {
            let mut done = 0;
            plain_io_region(vm, globals, dst, libc::POLLOUT, Limit::Call, |store| {
                dst.as_io_inner_mut().write(&buffered, &mut done, store)
            })?;
            copied += buffered.len() as u64;
            if let Some(l) = remaining.as_mut() {
                *l -= buffered.len() as u64;
            }
        }
    }
    plain_io_region(vm, globals, dst, libc::POLLOUT, Limit::Flush, |store| {
        match dst.as_io_inner_mut().flush(store) {
            Err(e) if e.is_signal_interrupt() || e.is_would_block_interrupt() => Err(e),
            Err(_) => Err(MonorubyErr::ioerr("flush failed")),
            Ok(()) => Ok(()),
        }
    })?;
    if remaining == Some(0) {
        return Ok(copied);
    }

    let src_fd = src.as_io_inner().fileno()?;
    let dst_fd = dst.as_io_inner().wait_fd_for(libc::POLLOUT)?;
    let syserr = |globals: &Globals, err: &std::io::Error, name: &str| {
        MonorubyErr::errno_with_msg(&globals.store, err, name)
    };
    // One syscall, retried on `EINTR` (after the interrupts ran) and
    // parked on `EAGAIN`; any other failure comes back as `Ok(Err(_))`.
    fn attempt(
        vm: &mut Executor,
        globals: &mut Globals,
        io: Value,
        events: i16,
        mut call: impl FnMut() -> isize,
    ) -> Result<std::result::Result<usize, std::io::Error>> {
        plain_io_region(vm, globals, io, events, Limit::Never, |_| {
            let n = call();
            if n >= 0 {
                return Ok(Ok(n as usize));
            }
            let err = std::io::Error::last_os_error();
            match err.raw_os_error() {
                Some(libc::EINTR) => Err(MonorubyErr::signal_interrupt()),
                Some(e) if e == libc::EAGAIN || e == libc::EWOULDBLOCK => {
                    Err(MonorubyErr::would_block_interrupt())
                }
                _ => Ok(Err(err)),
            }
        })
    }

    let mut offset = src_offset.map(|o| o as libc::off_t);

    #[cfg(target_os = "linux")]
    {
        // SAFETY: `st` is a plain-data out-parameter for fstat(2) on a
        // live descriptor.
        let mut st: libc::stat = unsafe { std::mem::zeroed() };
        if unsafe { libc::fstat(src_fd, &mut st) } < 0 {
            let err = std::io::Error::last_os_error();
            return Err(syserr(globals, &err, "fstat"));
        }
        if st.st_mode & libc::S_IFMT == libc::S_IFREG {
            // The length to offload: what is left of the file from the
            // starting point when no length was given.
            let mut length = match remaining {
                Some(l) => l as i64,
                None => {
                    let start = match offset {
                        Some(o) => o,
                        None => {
                            // SAFETY: lseek(2) on a live descriptor.
                            let cur = unsafe { libc::lseek(src_fd, 0, libc::SEEK_CUR) };
                            if cur < 0 {
                                let err = std::io::Error::last_os_error();
                                return Err(syserr(globals, &err, "lseek"));
                            }
                            cur
                        }
                    };
                    st.st_size - start
                }
            };
            // copy_file_range(2), then sendfile(2): each either finishes
            // the copy, fails it, or declines (falls through to the next).
            for name in ["copy_file_range", "sendfile"] {
                loop {
                    let count = length.max(0) as usize;
                    let res = attempt(vm, globals, dst, libc::POLLOUT, || {
                        let off_ptr = match offset.as_mut() {
                            Some(o) => o as *mut libc::off_t,
                            None => std::ptr::null_mut(),
                        };
                        // SAFETY: both fds are live; `off_ptr` is null or
                        // points at `offset`, which outlives the call.
                        unsafe {
                            if name == "sendfile" {
                                libc::sendfile(dst_fd, src_fd, off_ptr, count)
                            } else {
                                libc::copy_file_range(
                                    src_fd,
                                    off_ptr,
                                    dst_fd,
                                    std::ptr::null_mut(),
                                    count,
                                    0,
                                )
                            }
                        }
                    })?;
                    match res {
                        Ok(n) => {
                            copied += n as u64;
                            length -= n as i64;
                            if let Some(l) = remaining.as_mut() {
                                *l -= n as u64;
                            }
                            if n > 0 && length > 0 {
                                continue;
                            }
                            return Ok(copied);
                        }
                        Err(err) => {
                            let e = err.raw_os_error().unwrap_or(0);
                            let declined = if name == "sendfile" {
                                e == libc::EINVAL || e == libc::ENOSYS || e == libc::EOPNOTSUPP
                            } else {
                                e == libc::EINVAL
                                    || e == libc::EPERM
                                    || e == libc::ENOSYS
                                    || e == libc::EXDEV
                                    // An `O_APPEND` destination.
                                    || (e == libc::EBADF && {
                                        // SAFETY: fcntl(F_GETFL) on a live fd.
                                        let fl = unsafe { libc::fcntl(dst_fd, libc::F_GETFL) };
                                        fl != -1 && fl & libc::O_APPEND != 0
                                    })
                            };
                            if declined {
                                break;
                            }
                            return Err(syserr(globals, &err, name));
                        }
                    }
                }
            }
        }
    }

    // The read / write loop. A source `copy_stream` opened itself is
    // positioned with `lseek` and read; one handed in is `pread` at the
    // offset, so its own position stays where it was.
    if src_owned && let Some(o) = offset.take() {
        // SAFETY: lseek(2) on a live descriptor.
        if unsafe { libc::lseek(src_fd, o, libc::SEEK_SET) } < 0 {
            let err = std::io::Error::last_os_error();
            return Err(syserr(globals, &err, "lseek"));
        }
    }
    const CHUNK: usize = 16 * 1024;
    let mut buf = vec![0u8; CHUNK];
    loop {
        let len = match remaining {
            Some(0) => break,
            Some(l) => (l as usize).min(CHUNK),
            None => CHUNK,
        };
        let res = attempt(vm, globals, src, libc::POLLIN, || {
            let p = buf.as_mut_ptr() as *mut libc::c_void;
            // SAFETY: `buf` holds at least `len` writable bytes; the fd
            // is live.
            unsafe {
                match offset {
                    Some(o) => libc::pread(src_fd, p, len, o),
                    None => libc::read(src_fd, p, len),
                }
            }
        })?;
        let n = match res {
            Ok(0) => break,
            Ok(n) => n,
            Err(err) => {
                let name = if offset.is_some() { "pread" } else { "read" };
                return Err(syserr(globals, &err, name));
            }
        };
        if let Some(o) = offset.as_mut() {
            *o += n as libc::off_t;
        }
        let mut off = 0;
        while off < n {
            let chunk = &buf[off..n];
            let res = attempt(vm, globals, dst, libc::POLLOUT, || {
                // SAFETY: `chunk` is a live slice; the fd is live.
                unsafe { libc::write(dst_fd, chunk.as_ptr() as *const libc::c_void, chunk.len()) }
            })?;
            match res {
                Ok(w) => {
                    off += w;
                    copied += w as u64;
                }
                Err(err) => return Err(syserr(globals, &err, "write")),
            }
        }
        if let Some(l) = remaining.as_mut() {
            *l -= n as u64;
        }
    }
    Ok(copied)
}

mod unlocked;

#[cfg(test)]
mod tests;
