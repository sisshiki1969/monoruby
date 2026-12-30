//! ARGF — the virtual concatenation of the files named in `ARGV`
//! (reading stdin when `ARGV` starts out empty).
//!
//! The process-wide `ARGF` object is created here at init time and bound
//! in `Globals::argf`; its file queue is the very array behind `ARGV` /
//! `$*` (`Globals::argv`). mspec's `argf` helper builds independent
//! instances via `ARGF.class.new(*names)`, each with a queue of its own.
//!
//! The walk state lives in [`ArgfInner`] (`ObjTy::ARGF`). Line reading
//! goes straight through the `IoInner` machinery (the same path as
//! `IO#gets`), so `Kernel#gets` — which lowers onto [`argf_getline_raw`]
//! — pays no method dispatch per line; the byte/char/positioning
//! operations delegate to the current `File` / `$stdin` object by
//! ordinary method invocation.

use super::*;
use crate::value::rvalue::{ArgfInner, ArgfState, IoKind};

//
// ── class construction ────────────────────────────────────────────────
//

pub(super) fn init(globals: &mut Globals) {
    // `ARGF.class` — named for display but bound to no constant
    // (CRuby's rb_cARGF).
    let object_class = globals.store.object_class();
    let klass = globals
        .store
        .define_dotted_class("ARGF.class", Some(object_class), ObjTy::ARGF);
    let argf_class = klass.id();

    globals.define_builtin(argf_class, builtin_sig("new", ARGF_NEW_SIG).class_method());

    globals.define_builtin(argf_class, builtin_sig("gets", GETS_SIG));
    globals.define_builtin(argf_class, builtin_sig("readline", READLINE_SIG));
    globals.define_builtin(
        argf_class,
        builtin_sig("readlines", READLINES_SIG).aliases(&["to_a"]),
    );
    globals.define_builtin(
        argf_class,
        builtin_sig("each_line", EACH_LINE_SIG).aliases(&["each"]),
    );
    globals.define_builtin(argf_class, builtin_sig("read", READ_SIG));
    globals.define_builtin(argf_class, builtin_sig("readpartial", READPARTIAL_SIG));
    globals.define_builtin(argf_class, builtin_sig("read_nonblock", READ_NONBLOCK_SIG));
    globals.define_builtin_func(argf_class, "getc", getc, 0);
    globals.define_builtin_func(argf_class, "readchar", readchar, 0);
    globals.define_builtin_func(argf_class, "getbyte", getbyte, 0);
    globals.define_builtin_func(argf_class, "readbyte", readbyte, 0);
    globals.define_builtin_func(argf_class, "each_byte", each_byte, 0);
    globals.define_builtin_func(argf_class, "each_char", each_char, 0);
    globals.define_builtin_func(argf_class, "each_codepoint", each_codepoint, 0);

    globals.define_builtin(argf_class, builtin("eof?", eof_p, 0).aliases(&["eof"]));
    globals.define_builtin(argf_class, builtin("pos", pos, 0).aliases(&["tell"]));
    globals.define_builtin(argf_class, builtin_sig("pos=", POS_ASSIGN_SIG));
    globals.define_builtin(argf_class, builtin_sig("seek", SEEK_SIG));
    globals.define_builtin_func(argf_class, "rewind", rewind, 0);
    globals.define_builtin_func(argf_class, "close", close, 0);
    globals.define_builtin_func(argf_class, "closed?", closed_p, 0);
    globals.define_builtin_func(argf_class, "skip", skip, 0);

    globals.define_builtin_func(argf_class, "argv", argv, 0);
    globals.define_builtin(
        argf_class,
        builtin("filename", filename, 0).aliases(&["path"]),
    );
    globals.define_builtin(argf_class, builtin("fileno", fileno, 0).aliases(&["to_i"]));
    globals.define_builtin(argf_class, builtin("file", file, 0).aliases(&["to_io"]));
    globals.define_builtin_func(argf_class, "lineno", lineno, 0);
    globals.define_builtin(argf_class, builtin_sig("lineno=", LINENO_ASSIGN_SIG));
    globals.define_builtin(argf_class, builtin("to_s", to_s, 0).aliases(&["inspect"]));

    globals.define_builtin_func(argf_class, "binmode", binmode, 0);
    globals.define_builtin_func(argf_class, "binmode?", binmode_p, 0);
    globals.define_builtin(argf_class, builtin_sig("set_encoding", SET_ENCODING_SIG));
    globals.define_builtin_func(argf_class, "external_encoding", external_encoding, 0);
    globals.define_builtin_func(argf_class, "internal_encoding", internal_encoding, 0);
    globals.define_builtin_func(argf_class, "inplace_mode", inplace_mode, 0);
    globals.define_builtin(
        argf_class,
        builtin_sig("inplace_mode=", INPLACE_MODE_ASSIGN_SIG),
    );

    globals.define_builtin_func(argf_class, "to_write_io", to_write_io, 0);
    globals.define_builtin(argf_class, builtin_sig("write", WRITE_SIG));
    globals.define_builtin(argf_class, builtin_sig("print", PRINT_SIG));
    globals.define_builtin(argf_class, builtin_sig("printf", PRINTF_SIG));
    globals.define_builtin(argf_class, builtin_sig("puts", PUTS_SIG));
    globals.define_builtin(argf_class, builtin_sig("putc", PUTC_SIG));

    // The one process-wide instance, sharing the `ARGV` array as its
    // queue. Bound in `Globals::argf` so `Kernel#gets` and the
    // `$<` / `$FILENAME` hooks reach it without a constant lookup.
    let argf = Value::new_argf(argf_class, ArgfInner::new(globals.argv()));
    globals.set_constant_by_str(OBJECT_CLASS, "ARGF", argf);
    globals.argf = Some(argf);
}

#[monoruby_builtin]
fn argf_new(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] args: Array,
) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    // The arguments are the new object's ARGV (CRuby's argf_initialize);
    // none means no files, so it reads `$stdin`. Only the global ARGF is
    // bound to the process's ARGV.
    let queue = Value::array_from_iter(args.iter().cloned());
    Ok(Value::new_argf(class_id, ArgfInner::new(queue)))
}

//
// ── inner-state plumbing ──────────────────────────────────────────────
//

/// The receiver's [`ArgfInner`], or a TypeError for a non-ARGF receiver
/// (e.g. a bare `ARGF.class.allocate`).
fn expect_inner(mut v: Value) -> Result<&'static mut ArgfInner> {
    // SAFETY: ArgfInner lives in the RValue heap cell; the reference is
    // valid for the duration of the builtin call (no GC compaction).
    match v.try_argf_inner_mut() {
        Some(inner) => Ok(unsafe { &mut *(inner as *mut ArgfInner) }),
        None => Err(MonorubyErr::typeerr("not an initialized ARGF object")),
    }
}

/// Whether `argf` is the process's ARGF (CRuby's `global_argf_p`).
fn is_global(globals: &Globals, argf: Value) -> bool {
    globals.argf.is_some_and(|g| g.id() == argf.id())
}

/// The global ARGF's current file, when that is `io`.
fn global_current_is(globals: &Globals, io: Value) -> Option<&'static mut ArgfInner> {
    let inner = expect_inner(globals.argf?).ok()?;
    inner
        .current
        .is_some_and(|c| c.id() == io.id())
        .then_some(inner)
}

/// What `$.` becomes after a line read straight off `io` that counted
/// as its `io_lineno`-th: that, unless `io` is the global ARGF's current
/// file, whose read counts in `ARGF.lineno` too (`rb_io_getline_1`).
pub(crate) fn lineno_after_io_line(globals: &Globals, io: Value, io_lineno: i64) -> i64 {
    match global_current_is(globals, io) {
        Some(inner) => {
            inner.lineno += 1;
            inner.lineno
        }
        None => io_lineno,
    }
}

/// `rb_io_rewind`'s ARGF half: rewinding the global ARGF's current file
/// takes its lines off `ARGF.lineno`.
pub(crate) fn io_rewound(globals: &Globals, io: Value, io_lineno: i64) {
    if let Some(inner) = global_current_is(globals, io) {
        inner.lineno -= io_lineno;
    }
}

/// Whether `v` is the stdin IO object (never closed by ARGF).
fn is_stdin(v: Value) -> bool {
    v.ty() == Some(ObjTy::IO) && matches!(v.as_io_inner().kind(), IoKind::Stdin)
}

fn stdin_value(globals: &mut Globals) -> Value {
    globals
        .get_gvar(IdentId::get_id("$stdin"))
        .unwrap_or_default()
}

/// Shift the next file name off the queue as a (String-ish) Value.
fn shift_queue(argf: Value) -> Result<Option<Value>> {
    let inner = expect_inner(argf)?;
    let Some(mut ary) = inner.argv.try_array_ty() else {
        return Ok(None);
    };
    if ary.is_empty() {
        return Ok(None);
    }
    let first = ary[0];
    ary.remove(0);
    Ok(Some(first))
}

/// Open `name` for reading via `File.open` (so Errno errors, encoding
/// defaults and fd bookkeeping match `File` exactly).
fn open_file(vm: &mut Executor, globals: &mut Globals, name: Value) -> Result<Value> {
    let file_class = globals.store.get_module(FILE_CLASS).get();
    vm.invoke_method_inner(
        globals,
        IdentId::get_id("open"),
        file_class,
        &[name],
        None,
        None,
    )
}

fn invoke0(vm: &mut Executor, globals: &mut Globals, recv: Value, name: &str) -> Result<Value> {
    vm.invoke_method_inner(globals, IdentId::get_id(name), recv, &[], None, None)
}

/// The stream to read from next, advancing through the queue as needed.
/// `None` once every input is exhausted. Does not skip past a stream at
/// EOF — callers do that with [`finish_stream`] when a read comes back
/// empty (so `ARGF.eof?` can still see the just-drained file).
fn force_stream(vm: &mut Executor, globals: &mut Globals, argf: Value) -> Result<Option<Value>> {
    let inner = expect_inner(argf)?;
    if inner.state == ArgfState::Stdin {
        if inner.argv.try_array_ty().is_none_or(|ary| ary.is_empty()) {
            let stdin = stdin_value(globals);
            if inner.current.is_none_or(|c| c.id() != stdin.id()) {
                inner.current = Some(stdin);
                inner.cur_encs = None;
            }
            return Ok(Some(stdin));
        }
        // `ARGV` has names now: on to them, `$stdin` left open.
        inner.last_current = inner.current.take();
        inner.state = ArgfState::Reading;
    }
    if let Some(cur) = inner.current {
        return Ok(Some(cur));
    }
    // A finished walk goes on once the queue is refilled (`ARGV.replace`
    // after the last file), as `argf_next_argv` does with `next_p == 1`.
    if inner.state == ArgfState::Done && inner.argv.try_array_ty().is_none_or(|ary| ary.is_empty())
    {
        return Ok(None);
    }
    loop {
        match shift_queue(argf)? {
            None => {
                let inner = expect_inner(argf)?;
                if inner.state == ArgfState::Init {
                    // ARGV was empty from the start: read `$stdin`.
                    inner.filename = Some(Value::string_from_str("-"));
                    let stdin = stdin_value(globals);
                    inner.state = ArgfState::Stdin;
                    inner.current = Some(stdin);
                    inner.cur_encs = None;
                    return Ok(Some(stdin));
                }
                // Named files were consumed earlier; no more input.
                // An in-place walk leaves its last output as `$stdout`,
                // open (#2174): `argf_next_argv` puts nothing back.
                inner.state = ArgfState::Done;
                return Ok(None);
            }
            Some(name) => {
                let is_dash = name.is_str().is_some_and(|s| s == "-");
                let stream = if is_dash {
                    stdin_value(globals)
                } else {
                    // The name `shift_queue` took off the queue lives only
                    // in `name` until it lands in `inner.filename` below,
                    // and the fresh File only in `f` until it lands in
                    // `inner.current`. Ruby runs in between: `File.open`
                    // (a Ruby one may drop its parameter and collect), and
                    // in `inplace_redirect` the previous output's `close`,
                    // before `name` is read again. Root both.
                    vm.with_temp_scope(|vm| {
                        vm.temp_push(name);
                        let f = open_file(vm, globals, name)?;
                        vm.temp_push(f);
                        inplace_redirect(vm, globals, argf, name)?;
                        Ok(f)
                    })?
                };
                let inner = expect_inner(argf)?;
                inner.state = ArgfState::Reading;
                inner.filename = Some(if is_dash {
                    Value::string_from_str("-")
                } else {
                    name
                });
                inner.cur_encs = None;
                inner.current = Some(stream);
                // Re-apply remembered `set_encoding` / `binmode` to the
                // fresh stream (CRuby keeps them across file switches).
                // The mode first, as `argf_next_argv` does: an encoding
                // that is not ASCII-compatible needs it.
                let enc_args = inner.enc_args.clone();
                let bin = inner.binmode;
                if bin {
                    invoke0(vm, globals, stream, "binmode")?;
                }
                if !enc_args.is_empty() {
                    vm.invoke_method_inner(
                        globals,
                        IdentId::get_id("set_encoding"),
                        stream,
                        &enc_args,
                        None,
                        None,
                    )?;
                }
                return Ok(Some(stream));
            }
        }
    }
}

/// The current stream hit EOF: whether the walk goes on to what comes
/// after it. Nothing does after a `$stdin` read for want of names, which
/// stays the input (it may have more by the next read, or be another
/// object).
fn next_after_eof(vm: &mut Executor, globals: &mut Globals, argf: Value) -> Result<bool> {
    if expect_inner(argf)?.state == ArgfState::Stdin {
        return Ok(false);
    }
    finish_stream(vm, globals, argf)?;
    Ok(true)
}

/// Run `f`, which reads everything there is (`each_line`, `readlines`,
/// …). It ends the walk at the end of a `$stdin` read for want of names as
/// well, and what it reads stays the object that is `$stdin` now; when it is
/// left early (`break`), `$stdin` is looked at again.
fn read_through<T>(
    vm: &mut Executor,
    globals: &mut Globals,
    argf: Value,
    f: impl FnOnce(&mut Executor, &mut Globals) -> Result<T>,
) -> Result<T> {
    force_stream(vm, globals, argf)?;
    let inner = expect_inner(argf)?;
    if inner.state != ArgfState::Stdin {
        return f(vm, globals);
    }
    inner.state = ArgfState::Reading;
    let res = f(vm, globals);
    let inner = expect_inner(argf)?;
    if res.is_err() && inner.state == ArgfState::Reading {
        inner.state = ArgfState::Stdin;
    }
    res
}

/// Retire the current stream (it hit EOF, or `skip`/`close` was called):
/// close it unless it is stdin, and remember it so `ARGF.file` keeps
/// answering after the walk moved on.
fn finish_stream(vm: &mut Executor, globals: &mut Globals, argf: Value) -> Result<()> {
    let inner = expect_inner(argf)?;
    let Some(cur) = inner.current.take() else {
        return Ok(());
    };
    inner.cur_encs = None;
    inner.last_current = Some(cur);
    if !is_stdin(cur) && cur.id() != stdin_value(globals).id() {
        // A double close is harmless; other errors propagate.
        let _ = invoke0(vm, globals, cur, "close");
    }
    // `argf_close`: the retired file loses its writer (which stays in
    // `inner`, marked, until `close` above and `flush` below have run —
    // `$stdout` may be another IO by now). CRuby flushes a read stream's
    // tied writer before each read, so the in-place output is on disk
    // once its input is drained, although it stays open as `$stdout`
    // after the last file (#2174).
    if let Some(out) = expect_inner(argf)?.inplace_out {
        let _ = invoke0(vm, globals, out, "flush");
        expect_inner(argf)?.inplace_out = None;
    }
    Ok(())
}

//
// ── in-place edit (-i / ARGF.inplace_mode=) ───────────────────────────
//

/// Entering file `name` with in-place mode on: move the original aside
/// (rename to `name + ext`, or unlink for a bare `-i`) and point
/// `$stdout` at a fresh `name` so `print`/`puts` rewrite the file. The
/// read stream was opened *before* this runs, so it keeps feeding the
/// original bytes.
fn inplace_redirect(
    vm: &mut Executor,
    globals: &mut Globals,
    argf: Value,
    name: Value,
) -> Result<()> {
    let inner = expect_inner(argf)?;
    let Some(ext) = inner.inplace.clone() else {
        return Ok(());
    };
    let stdout_id = IdentId::get_id("$stdout");
    let cur_stdout = globals.get_gvar(stdout_id).unwrap_or_default();
    // `argf_next_argv`: a `$stdout` that is an IO other than the
    // process's own standard output (the previous file's output, or one
    // the program opened) is closed before the next output replaces it.
    if cur_stdout.ty() == Some(ObjTy::IO)
        && !matches!(cur_stdout.as_io_inner().kind(), IoKind::Stdout)
    {
        let _ = invoke0(vm, globals, cur_stdout, "close");
    }
    let path = name.is_str().unwrap_or_default().to_string();
    if ext.is_empty() {
        let _ = std::fs::remove_file(&path);
    } else {
        std::fs::rename(&path, format!("{path}{ext}")).map_err(|e| {
            MonorubyErr::runtimeerr(format!("in-place edit: cannot rename {path}: {e}"))
        })?;
    }
    let file_class = globals.store.get_module(FILE_CLASS).get();
    let out = vm.invoke_method_inner(
        globals,
        IdentId::get_id("open"),
        file_class,
        &[name, Value::string_from_str("w")],
        None,
        None,
    )?;
    globals.set_gvar(stdout_id, out);
    expect_inner(argf)?.inplace_out = Some(out);
    Ok(())
}

//
// ── line reading ──────────────────────────────────────────────────────
//

/// One record from the ARGF walk: the engine behind `ARGF#gets`,
/// `#readline`, `#each_line` and `Kernel#gets`. Advances `ARGF.lineno`
/// and `$.`, sets `$_`, and rolls over to the next file when the
/// current one is drained.
pub(crate) fn argf_getline_raw(
    vm: &mut Executor,
    globals: &mut Globals,
    argf: Value,
    sep: Option<&[u8]>,
    sep_src: super::io::SepSrc,
    limit: Option<usize>,
    chomp: bool,
) -> Result<Option<Value>> {
    loop {
        let Some(stream) = force_stream(vm, globals, argf)? else {
            vm.set_last_read_line(Value::nil());
            return Ok(None);
        };
        if stream.ty() != Some(ObjTy::IO) {
            // `$stdin` reassigned to a non-IO: its public `gets`, until it
            // answers nil. The ARGF methods forward their own arguments
            // before reaching here; what arrives is `Kernel#gets`, which
            // takes none, and CRuby forwards its (empty) argument list.
            let line = forward_to_stdin(vm, globals, argf, stream, "gets", &[], None)?;
            if line.is_nil() {
                if next_after_eof(vm, globals, argf)? {
                    continue;
                }
                return Ok(None);
            }
            return Ok(Some(line));
        }
        let (ext, intl) = match expect_inner(argf)?.cur_encs {
            Some(pair) => pair,
            None => {
                let pair = super::io::io_encodings(globals, stream);
                expect_inner(argf)?.cur_encs = Some(pair);
                pair
            }
        };
        // Checked against, and put into, the encoding of each stream of
        // the walk in turn.
        let mut stream_sep = sep.map(<[u8]>::to_vec);
        let universal = stream.as_io_inner().universal_newline();
        let wide = super::io::line_split(globals, &mut stream_sep, sep_src, ext, intl, universal)?;
        let args = super::io::LineArgs {
            sep: stream_sep.as_deref(),
            limit,
            chomp,
            ext,
            intl,
            wide: wide.as_ref(),
        };
        match super::io::read_line(vm, globals, stream, &args)? {
            Some((s, counts)) => {
                // The file counts the line in its own `lineno` as
                // `IO#gets` does (`rb_io_getline` on the current file),
                // leaving out a line the limit cut short (#2262).
                let file_lineno = if counts {
                    let mut stream = stream;
                    Some(stream.as_io_inner_mut().bump_lineno())
                } else {
                    None
                };
                let inner = expect_inner(argf)?;
                // Every line counts in `ARGF.lineno`, one the limit cut
                // short too (`argf_getline`'s `++ARGF.last_lineno`).
                inner.lineno += 1;
                // `$.` is the global ARGF's `last_lineno`: its own count
                // after a read through it, and after a read through
                // another ARGF object the file's, as for any IO
                // (`rb_io_getline_1`).
                let n = if is_global(globals, argf) {
                    Some(inner.lineno)
                } else {
                    file_lineno
                };
                if let Some(n) = n {
                    globals.set_lineno(Value::integer(n));
                }
                vm.set_last_read_line(s);
                return Ok(Some(s));
            }
            None => {
                if !next_after_eof(vm, globals, argf)? {
                    vm.set_last_read_line(Value::nil());
                    return Ok(None);
                }
            }
        }
    }
}

fn getline_from_lfp(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    arg0: Option<Value>,
    arg1: Option<Value>,
    arg2: Option<Value>,
) -> Result<Option<Value>> {
    let (sep, limit, chomp, src) = super::io::getline_args(vm, globals, arg0, arg1, arg2)?;
    argf_getline_raw(vm, globals, self_val, sep.as_deref(), src, limit, chomp)
}

/// The current stream when it is `$stdin` reassigned to something that
/// is not an IO (a StringIO, a mock): ARGF then forwards the read to that
/// object's public `gets` / `readline` instead of reading an fd.
fn foreign_stdin(vm: &mut Executor, globals: &mut Globals, argf: Value) -> Result<Option<Value>> {
    Ok(force_stream(vm, globals, argf)?.filter(|s| s.ty() != Some(ObjTy::IO)))
}

/// `$stdin.<method>(*args, **kw)` through a public call (a private
/// `gets` is NoMethodError, as CRuby's rb_funcallv_public), then the
/// bookkeeping a read line gets: `$_`, and `ARGF.lineno` for a line
/// that was read.
fn forward_to_stdin(
    vm: &mut Executor,
    globals: &mut Globals,
    argf: Value,
    stdin: Value,
    method: &str,
    args: &[Value],
    kw: Option<(IdentId, Value)>,
) -> Result<Value> {
    let line = forward_call_to_stdin(vm, globals, stdin, method, args, kw, None)?;
    vm.set_last_read_line(line);
    if !line.is_nil() {
        // `ARGF.lineno` counts it; `$.` stays the object's own.
        expect_inner(argf)?.lineno += 1;
    }
    Ok(line)
}

/// `$stdin.<method>(*args, **kw, &block)` through a public call.
fn forward_call_to_stdin(
    vm: &mut Executor,
    globals: &mut Globals,
    stdin: Value,
    method: &str,
    args: &[Value],
    kw: Option<(IdentId, Value)>,
    bh: Option<BlockHandler>,
) -> Result<Value> {
    let kw = keyword_args(vm, globals, kw)?;
    vm.invoke_method_public(globals, IdentId::get_id(method), stdin, args, bh, kw)
}

/// The keywords of a forwarded call, from [`forwarded_args`].
pub(super) fn keyword_args(
    vm: &mut Executor,
    globals: &mut Globals,
    kw: Option<(IdentId, Value)>,
) -> Result<Option<Hashmap>> {
    let Some((k, v)) = kw else {
        return Ok(None);
    };
    let mut map = RubyMap::default();
    map.insert(Value::symbol(k), v, vm, globals)?;
    Ok(Some(Hashmap::new(Value::hash(map))))
}

/// The call's own arguments, as given, for forwarding: the positional
/// ones and `chomp:` when it was passed.
pub(super) fn forwarded_args(
    arg0: Option<Value>,
    arg1: Option<Value>,
    arg2: Option<Value>,
) -> (Vec<Value>, Option<(IdentId, Value)>) {
    let args: Vec<Value> = [arg0, arg1].into_iter().flatten().collect();
    let kw = arg2.map(|v| (IdentId::get_id("chomp"), v));
    (args, kw)
}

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
    gets_with(vm, globals, lfp.self_val(), arg0, arg1, chomp)
}

/// `ARGF.gets` with the arguments of the call.
pub(super) fn gets_with(
    vm: &mut Executor,
    globals: &mut Globals,
    argf: Value,
    arg0: Option<Value>,
    arg1: Option<Value>,
    chomp: Option<Value>,
) -> Result<Value> {
    if let Some(stdin) = foreign_stdin(vm, globals, argf)? {
        let (args, kw) = forwarded_args(arg0, arg1, chomp);
        return forward_to_stdin(vm, globals, argf, stdin, "gets", &args, kw);
    }
    Ok(getline_from_lfp(vm, globals, argf, arg0, arg1, chomp)?.unwrap_or_default())
}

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
    let argf = lfp.self_val();
    if let Some(stdin) = foreign_stdin(vm, globals, argf)? {
        // `readline`, not `gets`: an object with only a `gets` is
        // NoMethodError here (CRuby 4.0), and the object raises its own
        // EOFError.
        let (args, kw) = forwarded_args(arg0, arg1, chomp);
        return forward_to_stdin(vm, globals, argf, stdin, "readline", &args, kw);
    }
    getline_from_lfp(vm, globals, lfp.self_val(), arg0, arg1, chomp)?
        .ok_or_else(|| MonorubyErr::eoferr(&globals.store, "end of file reached"))
}

#[monoruby_builtin]
fn readlines(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
    arg1: Option<Value>,
    #[kw(chomp)] chomp_: Option<Value>,
    #[kw_rest] _kw_rest: Option<Value>,
) -> Result<Value> {
    let argf = lfp.self_val();
    if let Some(stdin) = foreign_stdin(vm, globals, argf)? {
        let (args, kw) = forwarded_args(arg0, arg1, chomp_);
        let lines = forward_call_to_stdin(vm, globals, stdin, "readlines", &args, kw, None)?;
        let inner = expect_inner(argf)?;
        inner.last_current = inner.current.take();
        inner.state = ArgfState::Init;
        return Ok(lines);
    }
    let (sep, limit, chomp, src) = super::io::getline_args(vm, globals, arg0, arg1, chomp_)?;
    // The lines go into an Array on the temp stack as they are read: the
    // walk runs Ruby (`close` on a drained file, `File.open` on the next)
    // and parks the thread, and a collection there would free the lines a
    // Rust `Vec` held.
    vm.with_temp_scope(|vm| {
        vm.temp_array_new(None);
        read_through(vm, globals, argf, |vm, globals| {
            while let Some(line) =
                argf_getline_raw(vm, globals, argf, sep.as_deref(), src, limit, chomp)?
            {
                vm.temp_array_push(line);
            }
            Ok(())
        })?;
        // Unlike the other reads that end the walk, this one lets the
        // next start over, from `$stdin` when `ARGV` is empty (CRuby's
        // `ARGF.init = 0`).
        expect_inner(argf)?.state = ArgfState::Init;
        Ok(vm.temp_pop())
    })
}

#[monoruby_builtin]
fn each_line(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    arg0: Option<Value>,
    arg1: Option<Value>,
    #[kw(chomp)] chomp_: Option<Value>,
    #[kw_rest] _kw_rest: Option<Value>,
) -> Result<Value> {
    let argf = lfp.self_val();
    let Some(bh) = lfp.block() else {
        // The Enumerator replays the call as made, `chomp:` included.
        let (args, kw) = forwarded_args(arg0, arg1, chomp_);
        let kw_args = match kw {
            Some((k, v)) => {
                let mut map = RubyMap::default();
                map.insert(Value::symbol(k), v, vm, globals)?;
                Some(Hashmap::new(Value::hash(map)))
            }
            None => None,
        };
        return vm.generate_enumerator_kw(IdentId::get_id("each_line"), argf, args, kw_args, pc);
    };
    if let Some(stdin) = foreign_stdin(vm, globals, argf)? {
        let (args, kw) = forwarded_args(arg0, arg1, chomp_);
        return read_through(vm, globals, argf, |vm, globals| {
            forward_call_to_stdin(vm, globals, stdin, "each_line", &args, kw, Some(bh))?;
            finish_stream(vm, globals, argf)?;
            Ok(argf)
        });
    }
    let (sep, limit, chomp, src) = super::io::getline_args(vm, globals, arg0, arg1, chomp_)?;
    let data = vm.get_block_data(globals, bh)?;
    read_through(vm, globals, argf, |vm, globals| {
        while let Some(line) =
            argf_getline_raw(vm, globals, argf, sep.as_deref(), src, limit, chomp)?
        {
            vm.invoke_block(globals, &data, &[line])?;
        }
        Ok(argf)
    })
}

//
// ── bulk / byte / char reading ────────────────────────────────────────
//

/// `ARGF.read` (verified against CRuby 4.0.2):
/// - `read`           → concatenation of every remaining stream; `""`
///                      for empty input; `nil` once exhausted.
/// - `read(len)`      → up to `len` bytes, continuing across file
///                      boundaries; `nil` at EOF; `""` for `len == 0`
///                      while there is a stream.
/// - `read(len, buf)` → fills and returns `buf`.
#[monoruby_builtin]
fn read(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
    arg1: Option<Value>,
) -> Result<Value> {
    let argf = lfp.self_val();
    let length = match arg0 {
        None => None,
        Some(v) if v.is_nil() => None,
        Some(v) => {
            let l = v.coerce_to_int_i64(vm, globals)?;
            if l < 0 {
                return Err(MonorubyErr::argumenterr(format!(
                    "negative length {l} given"
                )));
            }
            Some(l as usize)
        }
    };
    let outbuf = arg1.filter(|v| !v.is_nil());
    let mut collected: Vec<u8> = vec![];
    // What the text of the first stream comes in.
    let mut enc = None;
    let mut had_stream = false;
    let mut read_any = false;
    if length == Some(0) {
        had_stream = force_stream(vm, globals, argf)?.is_some();
    } else {
        loop {
            if let Some(l) = length
                && collected.len() >= l
            {
                break;
            }
            let Some(stream) = force_stream(vm, globals, argf)? else {
                break;
            };
            had_stream = true;
            if enc.is_none() && stream.ty() == Some(ObjTy::IO) {
                let (ext, intl) = super::io::io_encodings(globals, stream);
                enc = Some(intl.unwrap_or(ext));
            }
            let need = length.map(|l| l - collected.len());
            let chunk = match need {
                Some(n) => vm.invoke_method_inner(
                    globals,
                    IdentId::get_id("read"),
                    stream,
                    &[Value::integer(n as i64)],
                    None,
                    None,
                )?,
                None => invoke0(vm, globals, stream, "read")?,
            };
            let mut chunk_len = 0;
            if let Some(s) = chunk.is_rstring_inner() {
                // `$stdin` that is no IO answers in an encoding of its own.
                enc.get_or_insert(s.encoding());
                let bytes = s.as_bytes();
                chunk_len = bytes.len();
                if chunk_len > 0 {
                    read_any = true;
                    collected.extend_from_slice(bytes);
                }
            }
            // A short (or nil) chunk means this stream hit EOF; an
            // unbounded read always consumes the stream.
            let at_eof = need.is_none_or(|n| chunk.is_nil() || chunk_len < n);
            if at_eof && !next_after_eof(vm, globals, argf)? {
                break;
            }
        }
    }
    let result = if length.is_none() {
        had_stream.then_some(collected)
    } else if length == Some(0) {
        had_stream.then(Vec::new)
    } else {
        read_any.then_some(collected)
    };
    let strval = result.map(|bytes| {
        // An unbounded read is text, converted as it was read; a bounded
        // read is binary, like `IO#read(len)`.
        let mut s = Value::bytes(bytes);
        if length.is_none() {
            let enc = enc.unwrap_or_else(|| {
                let ext = super::io::enc_default_external_obj(globals);
                super::io::enc_obj_to_enum(globals, ext).unwrap_or(crate::value::Encoding::UTF8)
            });
            s.as_rstring_inner_mut().set_encoding(enc);
        }
        s
    });
    finish_read(vm, globals, strval, outbuf)
}

/// Apply the `outbuf` protocol shared by `read`/`readpartial`/
/// `read_nonblock`: the buffer is always cleared, filled on success,
/// and returned in place of the fresh string.
fn finish_read(
    vm: &mut Executor,
    globals: &mut Globals,
    result: Option<Value>,
    outbuf: Option<Value>,
) -> Result<Value> {
    let Some(v) = outbuf else {
        return Ok(result.unwrap_or_default());
    };
    // The String just read, and the buffer `to_str` makes, live only in
    // locals while `to_str` and the chilled-String warning (written to
    // `$stderr`) run Ruby: keep them on the temp stack.
    vm.with_temp_scope(|vm| {
        if let Some(r) = result {
            vm.temp_push(r);
        }
        let mut out = v.coerce_to_rstring(vm, globals)?.as_val();
        vm.temp_push(out);
        out.ensure_string_mutable(vm, globals)?;
        match result.and_then(|r| r.is_rstring_inner().map(|s| (*s).clone())) {
            Some(inner) => {
                out.replace_with_inner(inner);
                Ok(out)
            }
            None => {
                let enc = out.as_rstring_inner().encoding();
                *out.as_rstring_inner_mut() = RStringInner::from_encoding(b"", enc);
                Ok(Value::nil())
            }
        }
    })
}

/// Shared engine for `readpartial` / `read_nonblock`: read from the
/// current stream; at EOF return `""` when more files remain, raise
/// `EOFError` at the true end (CRuby-verified).
fn partial_read(
    vm: &mut Executor,
    globals: &mut Globals,
    argf: Value,
    maxlen: Value,
    arg1: Option<Value>,
    method: &str,
    kw: Option<(IdentId, Value)>,
) -> Result<Value> {
    let outbuf = arg1.filter(|v| !v.is_nil());
    let Some(stream) = force_stream(vm, globals, argf)? else {
        // Clear the buffer even when raising (spec-mandated).
        finish_read(vm, globals, None, outbuf)?;
        return Err(MonorubyErr::eoferr(&globals.store, "end of file reached"));
    };
    let kw_args = match kw {
        Some((k, v)) => {
            let mut map = RubyMap::default();
            map.insert(Value::symbol(k), v, vm, globals)
                .map_err(|e| e)?;
            Some(Hashmap::new(Value::hash(map)))
        }
        None => None,
    };
    let res = vm.invoke_method_inner(
        globals,
        IdentId::get_id(method),
        stream,
        &[maxlen],
        None,
        kw_args,
    );
    match res {
        // `exception: false` answers nil at the end.
        Ok(v) if v.is_nil() => Ok(match partial_eof(vm, globals, argf, outbuf)? {
            Some(v) => v,
            None => Value::nil(),
        }),
        Ok(v) => finish_read(vm, globals, Some(v), outbuf),
        // The Values `e` carries (the exception object a Ruby `readpartial`
        // raised) live only in it while the stream is closed and the buffer
        // converted, both of which can run Ruby, and it is raised again
        // after that: root them.
        Err(e) if e.is_eof_error(&globals.store) => vm.with_temp_scope(|vm| {
            e.for_each_value(|v| vm.temp_push(v));
            partial_eof(vm, globals, argf, outbuf)?.ok_or(e)
        }),
        Err(e) => Err(e),
    }
}

/// A partial read met the end of its stream: the empty String that stands
/// for the boundary between two files, or `None` at the end of the last.
fn partial_eof(
    vm: &mut Executor,
    globals: &mut Globals,
    argf: Value,
    outbuf: Option<Value>,
) -> Result<Option<Value>> {
    let ended = next_after_eof(vm, globals, argf)?;
    let inner = expect_inner(argf)?;
    if ended && inner.argv.try_array_ty().is_some_and(|a| !a.is_empty()) {
        return finish_read(vm, globals, Some(Value::bytes(vec![])), outbuf).map(Some);
    }
    if ended {
        inner.state = ArgfState::Done;
    }
    finish_read(vm, globals, None, outbuf)?;
    Ok(None)
}

#[monoruby_builtin]
fn readpartial(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    partial_read(vm, globals, lfp.self_val(), arg0, arg1, "readpartial", None)
}

#[monoruby_builtin]
fn read_nonblock(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
    #[kw] exception: Option<Value>,
) -> Result<Value> {
    let kw = exception.map(|v| (IdentId::get_id("exception"), v));
    partial_read(vm, globals, lfp.self_val(), arg0, arg1, "read_nonblock", kw)
}

/// One unit (a char or a byte, per `method`) from the walk, rolling
/// over to the next file on EOF. `None` at the true end.
fn next_unit(
    vm: &mut Executor,
    globals: &mut Globals,
    argf: Value,
    method: &str,
) -> Result<Option<Value>> {
    loop {
        let Some(stream) = force_stream(vm, globals, argf)? else {
            return Ok(None);
        };
        let v = invoke0(vm, globals, stream, method)?;
        if v.is_nil() {
            if next_after_eof(vm, globals, argf)? {
                continue;
            }
            return Ok(None);
        }
        return Ok(Some(v));
    }
}

#[monoruby_builtin]
fn getc(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(next_unit(vm, globals, lfp.self_val(), "getc")?.unwrap_or_default())
}

#[monoruby_builtin]
fn readchar(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    next_unit(vm, globals, lfp.self_val(), "getc")?
        .ok_or_else(|| MonorubyErr::eoferr(&globals.store, "end of file reached"))
}

#[monoruby_builtin]
fn getbyte(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(next_unit(vm, globals, lfp.self_val(), "getbyte")?.unwrap_or_default())
}

#[monoruby_builtin]
fn readbyte(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    next_unit(vm, globals, lfp.self_val(), "getbyte")?
        .ok_or_else(|| MonorubyErr::eoferr(&globals.store, "end of file reached"))
}

fn each_unit(
    vm: &mut Executor,
    globals: &mut Globals,
    argf: Value,
    block: Option<BlockHandler>,
    pc: BytecodePtr,
    method_name: &str,
    unit: &str,
    codepoint: bool,
) -> Result<Value> {
    let Some(bh) = block else {
        return vm.generate_enumerator(IdentId::get_id(method_name), argf, vec![], pc);
    };
    let data = vm.get_block_data(globals, bh)?;
    read_through(vm, globals, argf, |vm, globals| {
        while let Some(v) = next_unit(vm, globals, argf, unit)? {
            let v = if codepoint {
                invoke0(vm, globals, v, "ord")?
            } else {
                v
            };
            vm.invoke_block(globals, &data, &[v])?;
        }
        Ok(argf)
    })
}

#[monoruby_builtin]
fn each_byte(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    each_unit(
        vm,
        globals,
        lfp.self_val(),
        lfp.block(),
        pc,
        "each_byte",
        "getbyte",
        false,
    )
}

#[monoruby_builtin]
fn each_char(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    each_unit(
        vm,
        globals,
        lfp.self_val(),
        lfp.block(),
        pc,
        "each_char",
        "getc",
        false,
    )
}

#[monoruby_builtin]
fn each_codepoint(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
) -> Result<Value> {
    each_unit(
        vm,
        globals,
        lfp.self_val(),
        lfp.block(),
        pc,
        "each_codepoint",
        "getc",
        true,
    )
}

//
// ── stream state / positioning ────────────────────────────────────────
//

/// The current stream for a positioning operation, or the CRuby
/// `ArgumentError` naming `what` once the walk is over.
fn stream_or_argument_error(
    vm: &mut Executor,
    globals: &mut Globals,
    argf: Value,
    what: &str,
) -> Result<Value> {
    if let Some(stream) = force_stream(vm, globals, argf)? {
        Ok(stream)
    } else {
        Err(MonorubyErr::argumenterr(format!("no stream{what}")))
    }
}

/// The current stream, or the last one once the walk is over (`$stdin`
/// is still open then).
fn stream_or_last(vm: &mut Executor, globals: &mut Globals, argf: Value) -> Result<Option<Value>> {
    let stream = force_stream(vm, globals, argf)?;
    Ok(stream.or(expect_inner(argf)?.last_current))
}

#[monoruby_builtin]
fn eof_p(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let argf = lfp.self_val();
    let Some(stream) = stream_or_last(vm, globals, argf)? else {
        return Err(MonorubyErr::ioerr("closed stream"));
    };
    invoke0(vm, globals, stream, "eof?")
}

#[monoruby_builtin]
fn pos(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let stream = stream_or_argument_error(vm, globals, lfp.self_val(), " to tell")?;
    invoke0(vm, globals, stream, "pos")
}

#[monoruby_builtin]
fn pos_assign(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let stream = stream_or_argument_error(vm, globals, lfp.self_val(), " to set position")?;
    vm.invoke_method_inner(
        globals,
        IdentId::get_id("pos="),
        stream,
        &[arg0],
        None,
        None,
    )
}

#[monoruby_builtin]
fn seek(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    let stream = stream_or_argument_error(vm, globals, lfp.self_val(), " to seek")?;
    let mut args = vec![arg0];
    if let Some(w) = arg1 {
        args.push(w);
    }
    vm.invoke_method_inner(globals, IdentId::get_id("seek"), stream, &args, None, None)
}

#[monoruby_builtin]
fn rewind(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let argf = lfp.self_val();
    let stream = stream_or_argument_error(vm, globals, argf, " to rewind")?;
    let old_lineno = (stream.ty() == Some(ObjTy::IO)).then(|| stream.as_io_inner().lineno());
    // `IO#rewind` takes the file's lines off the global ARGF's count
    // itself (`rb_io_rewind`); another ARGF object takes them off its
    // own here (`argf_rewind`). `$.` is left as it is.
    let res = invoke0(vm, globals, stream, "rewind")?;
    if !is_global(globals, argf)
        && let Some(old) = old_lineno
    {
        expect_inner(argf)?.lineno -= old;
    }
    Ok(res)
}

#[monoruby_builtin]
fn close(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let argf = lfp.self_val();
    // The stream closed is the one a read would take now: before the first
    // read that skips the first file (`argf_close_m`). Never `$stdin`.
    force_stream(vm, globals, argf)?;
    if expect_inner(argf)?.state != ArgfState::Stdin {
        finish_stream(vm, globals, argf)?;
    }
    expect_inner(argf)?.lineno = 0;
    Ok(argf)
}

#[monoruby_builtin]
fn closed_p(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // Forces the walk like CRuby's next_argv: with pending input,
    // `closed?` answers for the stream about to be read (so
    // `ARGV = ['-']; ARGF.close; ARGF.closed?` is false — stdin stays
    // open); only a finished walk reads as closed.
    match stream_or_last(vm, globals, lfp.self_val())? {
        Some(cur) => invoke0(vm, globals, cur, "closed?"),
        None => Ok(Value::bool(true)),
    }
}

#[monoruby_builtin]
fn skip(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let argf = lfp.self_val();
    if expect_inner(argf)?.state != ArgfState::Stdin {
        finish_stream(vm, globals, argf)?;
    }
    Ok(argf)
}

//
// ── identity / bookkeeping ────────────────────────────────────────────
//

#[monoruby_builtin]
fn argv(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(expect_inner(lfp.self_val())?.argv)
}

/// The logic behind both `ARGF.filename` and `$FILENAME`: the current
/// (or, once finished, the last) file's name; the next queued name
/// before the walk opens it; `"-"` for stdin / no input.
pub(crate) fn filename_of(argf: Value) -> Value {
    let Ok(inner) = expect_inner(argf) else {
        return Value::string_from_str("-");
    };
    if let Some(name) = inner.filename {
        return name;
    }
    if let Some(ary) = inner.argv.try_array_ty()
        && !ary.is_empty()
    {
        return ary[0];
    }
    Value::string_from_str("-")
}

#[monoruby_builtin]
fn filename(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    force_stream(vm, globals, lfp.self_val())?;
    Ok(filename_of(lfp.self_val()))
}

#[monoruby_builtin]
fn fileno(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let stream = stream_or_argument_error(vm, globals, lfp.self_val(), "")?;
    invoke0(vm, globals, stream, "fileno")
}

#[monoruby_builtin]
fn file(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let argf = lfp.self_val();
    if let Some(stream) = force_stream(vm, globals, argf)? {
        return Ok(stream);
    }
    // After the walk: the last stream (CRuby keeps answering with it).
    let inner = expect_inner(argf)?;
    Ok(match inner.last_current {
        Some(v) => v,
        None => stdin_value(globals),
    })
}

#[monoruby_builtin]
fn lineno(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::integer(expect_inner(lfp.self_val())?.lineno))
}

#[monoruby_builtin]
fn lineno_assign(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let n = arg0.coerce_to_int_i64(vm, globals)?;
    let inner = expect_inner(lfp.self_val())?;
    inner.lineno = n;
    globals.set_lineno(Value::integer(n));
    Ok(arg0)
}

#[monoruby_builtin]
fn to_s(_vm: &mut Executor, _globals: &mut Globals, _lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::string_from_str("ARGF"))
}

//
// ── encodings / modes ─────────────────────────────────────────────────
//

#[monoruby_builtin]
fn binmode(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let argf = lfp.self_val();
    expect_inner(argf)?.binmode = true;
    // The stream the mode is for is opened now (`argf_binmode_m` calls
    // `next_argv`): a `set_encoding` that follows finds it in binmode.
    force_stream(vm, globals, argf)?;
    let inner = expect_inner(argf)?;
    inner.cur_encs = None;
    if let Some(cur) = inner.current {
        invoke0(vm, globals, cur, "binmode")?;
    }
    Ok(argf)
}

#[monoruby_builtin]
fn binmode_p(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::bool(expect_inner(lfp.self_val())?.binmode))
}

#[monoruby_builtin]
fn set_encoding(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    let argf = lfp.self_val();
    let args: Vec<Value> = rest.iter().cloned().collect();
    // The encodings are set on the stream being read, opened for it if
    // need be, and remembered for the ones after it only once that
    // stream took them (`argf_set_encoding`).
    let Some(cur) = force_stream(vm, globals, argf)? else {
        return Err(MonorubyErr::argumenterr("no stream to set encoding"));
    };
    vm.invoke_method_inner(
        globals,
        IdentId::get_id("set_encoding"),
        cur,
        &args,
        None,
        None,
    )?;
    let inner = expect_inner(argf)?;
    inner.enc_args = args;
    inner.cur_encs = None;
    Ok(argf)
}

#[monoruby_builtin]
fn external_encoding(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let inner = expect_inner(lfp.self_val())?;
    match inner.current {
        Some(cur) => invoke0(vm, globals, cur, "external_encoding"),
        None => Ok(super::io::enc_default_external_obj(globals)),
    }
}

#[monoruby_builtin]
fn internal_encoding(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let inner = expect_inner(lfp.self_val())?;
    match inner.current {
        Some(cur) => invoke0(vm, globals, cur, "internal_encoding"),
        // No stream open yet. CRuby answers with the *pending* internal
        // encoding: the one a prior `set_encoding(ext, int)` recorded,
        // or — a CRuby quirk — the default external object.
        None => {
            if let Some(int_arg) = inner.enc_args.get(1).copied() {
                let enc_class = globals
                    .store
                    .get_constant_noautoload(OBJECT_CLASS, IdentId::get_id("Encoding"))
                    .unwrap_or_default();
                return vm.invoke_method_inner(
                    globals,
                    IdentId::get_id("find"),
                    enc_class,
                    &[int_arg],
                    None,
                    None,
                );
            }
            Ok(super::io::enc_default_external_obj(globals))
        }
    }
}

/// `ARGF.inplace_mode`, which `$-i` reads too: the backup extension of
/// an in-place walk, nil when there is none.
pub(crate) fn inplace_get(argf: Value) -> Result<Value> {
    Ok(match &expect_inner(argf)?.inplace {
        Some(ext) => Value::string(ext.clone()),
        None => Value::nil(),
    })
}

/// `ARGF.inplace_mode = ext`, which `$-i = ext` is too
/// (`argf_inplace_mode_set`): nil or false ends in-place editing, a
/// String is the backup extension.
pub(crate) fn inplace_set(globals: &Globals, argf: Value, arg: Value) -> Result<()> {
    let inner = expect_inner(argf)?;
    if !arg.as_bool() {
        inner.inplace = None;
    } else if let Some(s) = arg.is_str() {
        inner.inplace = Some(s.to_string());
    } else {
        return Err(MonorubyErr::no_implicit_conversion(
            &globals.store,
            arg,
            STRING_CLASS,
        ));
    }
    Ok(())
}

#[monoruby_builtin]
fn inplace_mode(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    inplace_get(lfp.self_val())
}

#[monoruby_builtin]
fn inplace_mode_assign(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg: Value,
) -> Result<Value> {
    inplace_set(globals, lfp.self_val(), arg)?;
    Ok(arg)
}

//
// ── writing (in-place edit output) ────────────────────────────────────
//

/// `argf_write_io`: what `ARGF`'s write family writes to — the write
/// side of the current file. That is the file an in-place walk is
/// rewriting; outside one it is the file being read (or the one just
/// drained), whose `write` raises IOError, "not opened for writing" or
/// "closed stream" (#2175). `$stdout` plays no part.
fn write_io(self_val: Value) -> Result<Value> {
    let inner = expect_inner(self_val)?;
    inner
        .inplace_out
        .or(inner.current)
        .or(inner.last_current)
        .ok_or_else(|| MonorubyErr::ioerr("not opened for writing"))
}

///
/// ### ARGF.to_write_io
///
/// - to_write_io -> IO
///
/// The IO `ARGF.write` and its relatives write to: the file an in-place
/// walk is rewriting. IOError when ARGF has no current file.
#[monoruby_builtin]
fn to_write_io(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    write_io(lfp.self_val())
}

fn write_delegate(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    arg0: Value,
    method: &str,
) -> Result<Value> {
    let out = write_io(self_val)?;
    let args: Vec<Value> = arg0.as_array().iter().cloned().collect();
    vm.invoke_method_inner(globals, IdentId::get_id(method), out, &args, None, None)
}

#[monoruby_builtin]
fn write(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    write_delegate(vm, globals, lfp.self_val(), rest.as_val(), "write")
}

#[monoruby_builtin]
fn print(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    write_delegate(vm, globals, lfp.self_val(), rest.as_val(), "print")
}

#[monoruby_builtin]
fn printf(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    write_delegate(vm, globals, lfp.self_val(), rest.as_val(), "printf")
}

#[monoruby_builtin]
fn puts(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    write_delegate(vm, globals, lfp.self_val(), rest.as_val(), "puts")
}

#[monoruby_builtin]
fn putc(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let out = write_io(lfp.self_val())?;
    vm.invoke_method_inner(globals, IdentId::get_id("putc"), out, &[arg0], None, None)
}

#[cfg(test)]
mod tests;
