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

    globals.define_builtin(
        argf_class,
        builtin("new", argf_new, 0).rest().class_method(),
    );

    globals.define_builtin(
        argf_class,
        builtin("gets", gets, 0).max(2).kw(&["chomp"]).kw_rest(),
    );
    globals.define_builtin(
        argf_class,
        builtin("readline", readline, 0)
            .max(2)
            .kw(&["chomp"])
            .kw_rest(),
    );
    globals.define_builtin(
        argf_class,
        builtin("readlines", readlines, 0)
            .max(2)
            .aliases(&["to_a"])
            .kw(&["chomp"])
            .kw_rest(),
    );
    globals.define_builtin(
        argf_class,
        builtin("each_line", each_line, 0)
            .max(2)
            .aliases(&["each", "lines"])
            .kw(&["chomp"])
            .kw_rest(),
    );
    globals.define_builtin(argf_class, builtin("read", read, 0).max(2));
    globals.define_builtin(argf_class, builtin("readpartial", readpartial, 1).max(2));
    globals.define_builtin(
        argf_class,
        builtin("read_nonblock", read_nonblock, 1)
            .max(2)
            .kw(&["exception"]),
    );
    globals.define_builtin_func(argf_class, "getc", getc, 0);
    globals.define_builtin_func(argf_class, "readchar", readchar, 0);
    globals.define_builtin_func(argf_class, "getbyte", getbyte, 0);
    globals.define_builtin_func(argf_class, "readbyte", readbyte, 0);
    globals.define_builtin_func(argf_class, "each_byte", each_byte, 0);
    globals.define_builtin_func(argf_class, "each_char", each_char, 0);
    globals.define_builtin_func(argf_class, "each_codepoint", each_codepoint, 0);

    globals.define_builtin(argf_class, builtin("eof?", eof_p, 0).aliases(&["eof"]));
    globals.define_builtin(argf_class, builtin("pos", pos, 0).aliases(&["tell"]));
    globals.define_builtin_func(argf_class, "pos=", pos_assign, 1);
    globals.define_builtin(argf_class, builtin("seek", seek, 1).max(2));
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
    globals.define_builtin_func(argf_class, "lineno=", lineno_assign, 1);
    globals.define_builtin(argf_class, builtin("to_s", to_s, 0).aliases(&["inspect"]));

    globals.define_builtin_func(argf_class, "binmode", binmode, 0);
    globals.define_builtin_func(argf_class, "binmode?", binmode_p, 0);
    globals.define_builtin(argf_class, builtin("set_encoding", set_encoding, 0).rest());
    globals.define_builtin_func(argf_class, "external_encoding", external_encoding, 0);
    globals.define_builtin_func(argf_class, "internal_encoding", internal_encoding, 0);
    globals.define_builtin_func(argf_class, "inplace_mode", inplace_mode, 0);
    globals.define_builtin_func(argf_class, "inplace_mode=", inplace_mode_assign, 1);

    globals.define_builtin(argf_class, builtin("write", write, 0).rest());
    globals.define_builtin(argf_class, builtin("print", print, 0).rest());
    globals.define_builtin(argf_class, builtin("printf", printf, 0).rest());
    globals.define_builtin(argf_class, builtin("puts", puts, 0).rest());
    globals.define_builtin_func(argf_class, "putc", putc, 1);

    // The one process-wide instance, sharing the `ARGV` array as its
    // queue. Bound in `Globals::argf` so `Kernel#gets` and the
    // `$<` / `$FILENAME` hooks reach it without a constant lookup.
    let argf = Value::new_argf(argf_class, ArgfInner::new(globals.argv()));
    globals.set_constant_by_str(OBJECT_CLASS, "ARGF", argf);
    globals.argf = Some(argf);
}

#[monoruby_builtin]
fn argf_new(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    // The arguments are the new object's ARGV (CRuby's argf_initialize);
    // none means no files, so it reads `$stdin`. Only the global ARGF is
    // bound to the process's ARGV.
    let args = lfp.arg(0).as_array();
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
                    // ARGV was empty from the start: bind stdin.
                    inner.state = ArgfState::Reading;
                    inner.filename = Some(Value::string_from_str("-"));
                    let stdin = stdin_value(globals);
                    inner.current = Some(stdin);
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
    if !is_stdin(cur) {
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
                finish_stream(vm, globals, argf)?;
                continue;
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
        let complete_utf8 = matches!(ext, crate::value::Encoding::Utf8(_));
        // Checked against, and put into, the encoding of each stream of
        // the walk in turn.
        let mut stream_sep = sep.map(<[u8]>::to_vec);
        let wide = super::io::line_split(globals, &mut stream_sep, sep_src, ext, intl)?;
        let sep = stream_sep.as_deref();
        let conv = super::io::conv_pair(ext, intl);
        let line = super::io::blocking_io_region(vm, globals, stream, libc::POLLIN, |store| {
            super::io::getline_with(
                stream,
                sep,
                limit,
                complete_utf8,
                wide.as_ref(),
                conv,
                store,
            )
        })?;
        match line {
            Some(mut buf) => {
                let ended = limit.is_some() && super::io::ends_with_sep(&buf, sep, wide.as_ref());
                let tail = if chomp {
                    let converts = super::io::read_converts(ext, intl);
                    super::io::chomp_line_for(&mut buf, sep, limit, converts, wide.as_ref())
                } else {
                    vec![]
                };
                let s = super::io::read_conv(globals, stream, buf, &tail, ext, intl)?;
                // The file counts the line in its own `lineno` as
                // `IO#gets` does (`rb_io_getline` on the current file),
                // leaving out a line the limit cut short (#2262).
                let counts = super::io::line_counts(ended, s.as_rstring_inner().len(), limit);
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
                finish_stream(vm, globals, argf)?;
            }
        }
    }
}

fn getline_from_lfp(vm: &mut Executor, globals: &mut Globals, lfp: Lfp) -> Result<Option<Value>> {
    let (sep, limit, chomp, src) = super::io::getline_args(vm, globals, lfp, 2)?;
    argf_getline_raw(
        vm,
        globals,
        lfp.self_val(),
        sep.as_deref(),
        src,
        limit,
        chomp,
    )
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
    let kw_args = match kw {
        Some((k, v)) => {
            let mut map = RubyMap::default();
            map.insert(Value::symbol(k), v, vm, globals)?;
            Some(Hashmap::new(Value::hash(map)))
        }
        None => None,
    };
    vm.invoke_method_public(globals, IdentId::get_id(method), stdin, args, bh, kw_args)
}

/// The call's own arguments, as given, for forwarding: the positional
/// ones and `chomp:` when it was passed.
fn forwarded_args(lfp: Lfp) -> (Vec<Value>, Option<(IdentId, Value)>) {
    let args: Vec<Value> = [lfp.try_arg(0), lfp.try_arg(1)].into_iter().flatten().collect();
    let kw = lfp.try_arg(2).map(|v| (IdentId::get_id("chomp"), v));
    (args, kw)
}

#[monoruby_builtin]
fn gets(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let argf = lfp.self_val();
    if let Some(stdin) = foreign_stdin(vm, globals, argf)? {
        let (args, kw) = forwarded_args(lfp);
        return forward_to_stdin(vm, globals, argf, stdin, "gets", &args, kw);
    }
    Ok(getline_from_lfp(vm, globals, lfp)?.unwrap_or_default())
}

#[monoruby_builtin]
fn readline(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let argf = lfp.self_val();
    if let Some(stdin) = foreign_stdin(vm, globals, argf)? {
        // `readline`, not `gets`: an object with only a `gets` is
        // NoMethodError here (CRuby 4.0), and the object raises its own
        // EOFError.
        let (args, kw) = forwarded_args(lfp);
        return forward_to_stdin(vm, globals, argf, stdin, "readline", &args, kw);
    }
    getline_from_lfp(vm, globals, lfp)?
        .ok_or_else(|| MonorubyErr::eoferr(&globals.store, "end of file reached"))
}

#[monoruby_builtin]
fn readlines(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let argf = lfp.self_val();
    if let Some(stdin) = foreign_stdin(vm, globals, argf)? {
        let (args, kw) = forwarded_args(lfp);
        return forward_call_to_stdin(vm, globals, stdin, "readlines", &args, kw, None);
    }
    let (sep, limit, chomp, src) = super::io::getline_args(vm, globals, lfp, 2)?;
    // The lines go into an Array on the temp stack as they are read: the
    // walk runs Ruby (`close` on a drained file, `File.open` on the next)
    // and parks the thread, and a collection there would free the lines a
    // Rust `Vec` held.
    vm.with_temp_scope(|vm| {
        vm.temp_array_new(None);
        while let Some(line) =
            argf_getline_raw(vm, globals, argf, sep.as_deref(), src, limit, chomp)?
        {
            vm.temp_array_push(line);
        }
        Ok(vm.temp_pop())
    })
}

#[monoruby_builtin]
fn each_line(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    let argf = lfp.self_val();
    let Some(bh) = lfp.block() else {
        // The Enumerator replays the call as made, `chomp:` included.
        let (args, kw) = forwarded_args(lfp);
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
        let (args, kw) = forwarded_args(lfp);
        forward_call_to_stdin(vm, globals, stdin, "each_line", &args, kw, Some(bh))?;
        return Ok(argf);
    }
    let (sep, limit, chomp, src) = super::io::getline_args(vm, globals, lfp, 2)?;
    let data = vm.get_block_data(globals, bh)?;
    while let Some(line) = argf_getline_raw(vm, globals, argf, sep.as_deref(), src, limit, chomp)? {
        vm.invoke_block(globals, &data, &[line])?;
    }
    Ok(argf)
}

//
// ── bulk / byte / char reading ────────────────────────────────────────
//

/// `ARGF.read` (verified against CRuby 4.0.2):
/// - `read`           → concatenation of every remaining stream; `""`
///                      for empty input; `nil` once exhausted.
/// - `read(len)`      → up to `len` bytes, continuing across file
///                      boundaries; `nil` at EOF; `""` for `len == 0`.
/// - `read(len, buf)` → fills and returns `buf`.
#[monoruby_builtin]
fn read(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let argf = lfp.self_val();
    let length = match lfp.try_arg(0) {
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
    let outbuf = lfp.try_arg(1).filter(|v| !v.is_nil());
    let mut collected: Vec<u8> = vec![];
    let mut enc: Option<(crate::value::Encoding, Option<crate::value::Encoding>)> = None;
    let mut had_stream = false;
    let mut read_any = false;
    if length != Some(0) {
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
            if enc.is_none() {
                enc = Some(super::io::io_encodings(globals, stream));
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
                let bytes = s.as_bytes();
                chunk_len = bytes.len();
                if chunk_len > 0 {
                    read_any = true;
                    collected.extend_from_slice(bytes);
                }
            }
            // A short (or nil) chunk means this stream hit EOF; an
            // unbounded read always consumes the stream.
            match need {
                None => finish_stream(vm, globals, argf)?,
                Some(n) if chunk.is_nil() || chunk_len < n => {
                    finish_stream(vm, globals, argf)?
                }
                Some(_) => {}
            }
        }
    }
    let result = if length.is_none() {
        had_stream.then_some(collected)
    } else if length == Some(0) {
        Some(vec![])
    } else {
        read_any.then_some(collected)
    };
    let strval = result
        .map(|bytes| match (length, enc) {
            // An unbounded read is text in the stream's encoding; a
            // bounded read is binary, like `IO#read(len)`.
            (None, Some((ext, intl))) => super::io::read_conv_detached(globals, bytes, ext, intl),
            (None, None) => {
                let (ext, intl) = default_encodings(globals);
                super::io::read_conv_detached(globals, bytes, ext, intl)
            }
            _ => Ok(Value::bytes(bytes)),
        })
        .transpose()?;
    finish_read(vm, globals, strval, outbuf)
}

/// The (external, internal) encoding pair `Encoding.default_external` /
/// `default_internal` currently name.
fn default_encodings(
    globals: &mut Globals,
) -> (crate::value::Encoding, Option<crate::value::Encoding>) {
    use crate::value::Encoding as E;
    let ext_v = super::io::enc_default_external_obj(globals);
    let ext = super::io::enc_obj_to_enum(globals, ext_v).unwrap_or(E::UTF8);
    (ext, None)
}

/// Whether `e` is an `EOFError` (raised by the delegated stream read).
fn is_eof_error(globals: &Globals, e: &MonorubyErr) -> bool {
    let eof_cid = globals
        .store
        .get_constant_noautoload(OBJECT_CLASS, IdentId::get_id("EOFError"))
        .and_then(|v| v.is_class_or_module())
        .map(|m| m.id());
    matches!(&e.kind, MonorubyErrKind::Other(c) if Some(*c) == eof_cid)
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
                *out.as_rstring_inner_mut() = inner;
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
    lfp: Lfp,
    method: &str,
    kw: Option<(IdentId, Value)>,
) -> Result<Value> {
    let argf = lfp.self_val();
    let maxlen = lfp.arg(0);
    let outbuf = lfp.try_arg(1).filter(|v| !v.is_nil());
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
        Ok(v) => {
            // Zero bytes at EOF (some IO impls return "" rather than
            // raising): treat like EOFError below.
            finish_read(vm, globals, Some(v), outbuf)
        }
        // The Values `e` carries (the exception object a Ruby `readpartial`
        // raised) live only in it while the stream is closed and the buffer
        // converted, both of which can run Ruby, and it is raised again
        // after that: root them.
        Err(e) if is_eof_error(globals, &e) => vm.with_temp_scope(|vm| {
            e.for_each_value(|v| vm.temp_push(v));
            finish_stream(vm, globals, argf)?;
            let inner = expect_inner(argf)?;
            let more = inner
                .argv
                .try_array_ty()
                .is_some_and(|a| !a.is_empty())
                || inner.state == ArgfState::Init;
            if more {
                finish_read(vm, globals, Some(Value::string_from_str("")), outbuf)
            } else {
                expect_inner(argf)?.state = ArgfState::Done;
                finish_read(vm, globals, None, outbuf)?;
                Err(e)
            }
        }),
        Err(e) => Err(e),
    }
}

#[monoruby_builtin]
fn readpartial(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    partial_read(vm, globals, lfp, "readpartial", None)
}

#[monoruby_builtin]
fn read_nonblock(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let kw = lfp
        .try_arg(2)
        .map(|v| (IdentId::get_id("exception"), v));
    partial_read(vm, globals, lfp, "read_nonblock", kw)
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
            finish_stream(vm, globals, argf)?;
            continue;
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
    lfp: Lfp,
    pc: BytecodePtr,
    method_name: &str,
    unit: &str,
    codepoint: bool,
) -> Result<Value> {
    let argf = lfp.self_val();
    let Some(bh) = lfp.block() else {
        return vm.generate_enumerator(IdentId::get_id(method_name), argf, vec![], pc);
    };
    let data = vm.get_block_data(globals, bh)?;
    while let Some(v) = next_unit(vm, globals, argf, unit)? {
        let v = if codepoint {
            invoke0(vm, globals, v, "ord")?
        } else {
            v
        };
        vm.invoke_block(globals, &data, &[v])?;
    }
    Ok(argf)
}

#[monoruby_builtin]
fn each_byte(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    each_unit(vm, globals, lfp, pc, "each_byte", "getbyte", false)
}

#[monoruby_builtin]
fn each_char(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    each_unit(vm, globals, lfp, pc, "each_char", "getc", false)
}

#[monoruby_builtin]
fn each_codepoint(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
) -> Result<Value> {
    each_unit(vm, globals, lfp, pc, "each_codepoint", "getc", true)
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

#[monoruby_builtin]
fn eof_p(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let argf = lfp.self_val();
    let Some(stream) = force_stream(vm, globals, argf)? else {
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
fn pos_assign(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let stream = stream_or_argument_error(vm, globals, lfp.self_val(), " to set position")?;
    vm.invoke_method_inner(
        globals,
        IdentId::get_id("pos="),
        stream,
        &[lfp.arg(0)],
        None,
        None,
    )
}

#[monoruby_builtin]
fn seek(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let stream = stream_or_argument_error(vm, globals, lfp.self_val(), " to seek")?;
    let mut args = vec![lfp.arg(0)];
    if let Some(w) = lfp.try_arg(1) {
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
    let inner = expect_inner(argf)?;
    // Closing never touches stdin (CRuby-verified) and never raises on
    // an already-finished walk.
    if let Some(cur) = inner.current
        && !is_stdin(cur)
    {
        finish_stream(vm, globals, argf)?;
    }
    Ok(argf)
}

#[monoruby_builtin]
fn closed_p(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // Forces the walk like CRuby's next_argv: with pending input,
    // `closed?` answers for the stream about to be read (so
    // `ARGV = ['-']; ARGF.close; ARGF.closed?` is false — stdin stays
    // open); only a finished walk reads as closed.
    match force_stream(vm, globals, lfp.self_val())? {
        Some(cur) => invoke0(vm, globals, cur, "closed?"),
        None => Ok(Value::bool(true)),
    }
}

#[monoruby_builtin]
fn skip(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let argf = lfp.self_val();
    finish_stream(vm, globals, argf)?;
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
fn filename(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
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
) -> Result<Value> {
    let n = lfp.arg(0).coerce_to_int_i64(vm, globals)?;
    let inner = expect_inner(lfp.self_val())?;
    inner.lineno = n;
    globals.set_lineno(Value::integer(n));
    Ok(lfp.arg(0))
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
fn set_encoding(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let argf = lfp.self_val();
    let args: Vec<Value> = lfp.arg(0).as_array().iter().cloned().collect();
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

#[monoruby_builtin]
fn inplace_mode(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(match &expect_inner(lfp.self_val())?.inplace {
        Some(ext) => Value::string(ext.clone()),
        None => Value::nil(),
    })
}

#[monoruby_builtin]
fn inplace_mode_assign(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let arg = lfp.arg(0);
    let inner = expect_inner(lfp.self_val())?;
    if arg.is_nil() {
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
fn write_io(lfp: Lfp) -> Result<Value> {
    let inner = expect_inner(lfp.self_val())?;
    inner
        .inplace_out
        .or(inner.current)
        .or(inner.last_current)
        .ok_or_else(|| MonorubyErr::ioerr("not opened for writing"))
}

fn write_delegate(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    method: &str,
) -> Result<Value> {
    let out = write_io(lfp)?;
    let args: Vec<Value> = lfp.arg(0).as_array().iter().cloned().collect();
    vm.invoke_method_inner(globals, IdentId::get_id(method), out, &args, None, None)
}

#[monoruby_builtin]
fn write(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    write_delegate(vm, globals, lfp, "write")
}

#[monoruby_builtin]
fn print(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    write_delegate(vm, globals, lfp, "print")
}

#[monoruby_builtin]
fn printf(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    write_delegate(vm, globals, lfp, "printf")
}

#[monoruby_builtin]
fn puts(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    write_delegate(vm, globals, lfp, "puts")
}

#[monoruby_builtin]
fn putc(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let out = write_io(lfp)?;
    vm.invoke_method_inner(
        globals,
        IdentId::get_id("putc"),
        out,
        &[lfp.arg(0)],
        None,
        None,
    )
}

#[cfg(test)]
mod tests {
    use crate::tests::*;

    /// A fresh two-file walk for each expression: `f1` holds "A1\nA2\n",
    /// `f2` holds "B1\nB2\n", and `a` is `ARGF.class.new(f1, f2)`.
    fn with_two_files(body: &str) -> String {
        format!(
            r#"
            require 'tmpdir'
            f1 = File.join(Dir.tmpdir, "argf_t1_#{{Process.pid}}_#{{rand(100000)}}.txt")
            f2 = File.join(Dir.tmpdir, "argf_t2_#{{Process.pid}}_#{{rand(100000)}}.txt")
            File.write(f1, "A1\nA2\n"); File.write(f2, "B1\nB2\n")
            begin
              a = ARGF.class.new(f1, f2)
              {body}
            ensure
              File.unlink(f1, f2) rescue nil
            end
            "#
        )
    }

    #[test]
    fn argf_gets_family() {
        run_test_once(&with_two_files(
            r#"
            r = []
            r << a.gets
            r << a.gets("2\n")
            r << a.gets(nil)
            r << a.gets
            b = ARGF.class.new(f1, f2)
            r << b.gets(3)
            r << b.gets("1", 1)
            r << b.gets(chomp: true)
            r << ARGF.class.new(f1).read(2).encoding.to_s
            c = ARGF.class.new(f1)
            r << c.readline
            c.read
            r << (begin; c.readline; rescue EOFError => e; e.message; end)
            r
            "#,
        ));
    }

    #[test]
    fn argf_readlines_each_line() {
        run_test_once(&with_two_files(
            r#"
            r = []
            r << a.readlines
            b = ARGF.class.new(f1, f2)
            r << b.readlines("1\n", chomp: true)
            c = ARGF.class.new(f1, f2)
            acc = []
            ret = c.each_line { |l| acc << l }
            r << acc
            r << ret.equal?(c)
            d = ARGF.class.new(f1)
            e = d.each_line
            r << e.class.to_s
            r << e.to_a
            r << ARGF.class.new(f1).to_a
            r << ARGF.class.new(f1).each_line("1\n").to_a
            r
            "#,
        ));
    }

    #[test]
    fn argf_read_partial_nonblock() {
        run_test_once(&with_two_files(
            r#"
            r = []
            r << a.read(2)
            r << a.read
            b = ARGF.class.new(f1, f2)
            r << b.read(7)          # spans the file boundary
            r << b.read
            r << b.read             # exhausted -> nil
            r << ARGF.class.new(f1).read(0)
            buf = +"zz"
            r << [ARGF.class.new(f1).read(3, buf), buf]
            r << (begin; ARGF.class.new(f1).read(-1); rescue ArgumentError => e; e.message; end)
            c = ARGF.class.new(f1, f2)
            r << c.readpartial(100)
            r << c.readpartial(100) # EOF of f1, more files -> ""
            r << c.readpartial(100)
            r << (begin; c.readpartial(100); rescue EOFError => e; e.message; end)
            d = ARGF.class.new(f1)
            r << d.read_nonblock(2)
            rbuf = +"ww"
            r << [d.read_nonblock(100, rbuf), rbuf]
            r << (begin; d.read_nonblock(4); rescue EOFError => e; e.message; end)
            r
            "#,
        ));
    }

    #[test]
    fn argf_char_byte_readers() {
        run_test_once(&with_two_files(
            r#"
            r = []
            r << a.getc
            r << a.getbyte
            r << a.readchar
            r << a.readbyte
            b = ARGF.class.new(f1)
            b.read
            r << b.getc
            r << b.getbyte
            r << (begin; b.readchar; rescue EOFError => e; e.message; end)
            c = ARGF.class.new(f1, f2)
            bytes = []; c.each_byte { |x| bytes << x }
            r << bytes
            d = ARGF.class.new(f1)
            chars = []; d.each_char { |x| chars << x }
            r << chars
            e = ARGF.class.new(f1)
            cps = []; e.each_codepoint { |x| cps << x }
            r << cps
            r << ARGF.class.new(f1).each_byte.first(3)
            r << ARGF.class.new(f1).each_char.class.to_s
            r
            "#,
        ));
    }

    #[test]
    fn argf_positioning() {
        run_test_once(&with_two_files(
            r#"
            r = []
            r << a.pos
            r << a.read(2)
            r << a.tell
            a.pos = 0
            r << a.gets
            a.seek(3)
            r << a.gets
            a.seek(0, IO::SEEK_END)
            r << a.gets           # rolls to f2
            a.rewind
            r << a.gets
            b = ARGF.class.new(f1)
            b.read
            r << (begin; b.pos; rescue ArgumentError => e; e.message; end)
            r << (begin; b.seek(0); rescue ArgumentError => e; e.message; end)
            r << (begin; b.rewind; rescue ArgumentError => e; e.message; end)
            r << (begin; b.fileno; rescue ArgumentError => e; e.message; end)
            r << (begin; b.eof?; rescue IOError => e; e.message; end)
            r
            "#,
        ));
    }

    #[test]
    fn argf_lineno_rewind_and_state() {
        run_test_once(&with_two_files(
            r#"
            r = []
            a.gets
            r << a.lineno
            a.rewind
            r << a.lineno
            a.lineno = 7
            r << a.lineno
            a.gets
            r << a.lineno
            b = ARGF.class.new(f1, f2)
            r << b.eof?
            b.gets; b.gets
            r << b.eof?
            b.gets
            r << b.eof?
            c = ARGF.class.new(f1, f2)
            io = c.to_io
            r << io.class.to_s
            c.close
            r << io.closed?
            r << c.close.equal?(c)
            d = ARGF.class.new(f1, f2)
            r << d.getc
            d.skip
            r << d.getc
            r
            "#,
        ));
    }

    #[test]
    fn argf_identity_and_filename() {
        run_test_once(&with_two_files(
            r#"
            r = []
            r << (a.filename == f1)
            r << (a.path == f1)
            r << (a.gets; a.filename == f1)
            2.times { a.gets }
            r << (a.filename == f2)
            r << a.argv
            r << a.to_s
            r << a.inspect
            r << (a.fileno.is_a?(Integer))
            r << (a.file.is_a?(File))
            r << ARGF.class.new(f1).to_i.is_a?(Integer)
            r
            "#,
        ));
    }

    #[test]
    fn argf_encodings_and_modes() {
        run_test_once(&with_two_files(
            r#"
            r = []
            r << a.binmode?
            a.binmode
            r << a.binmode?
            r << a.gets.encoding.to_s
            b = ARGF.class.new(f1, f2)
            b.set_encoding("US-ASCII")
            r << b.gets.encoding.to_s
            b.gets; b.gets            # roll into f2
            r << b.gets.encoding.to_s # remembered across files
            c = ARGF.class.new(f1)
            r << (c.external_encoding == Encoding.default_external)
            r << (c.internal_encoding == Encoding.default_external)
            c.gets
            r << c.internal_encoding
            ie = ARGF.class.new(f1)
            ie.set_encoding("UTF-8", "UTF-16")
            r << ie.internal_encoding.to_s
            r << c.inplace_mode
            c.inplace_mode = ".bak"
            r << c.inplace_mode
            c.inplace_mode = nil
            r << c.inplace_mode
            r << (begin; c.inplace_mode = 1; rescue TypeError => e; e.message; end)
            r
            "#,
        ));
    }

    #[test]
    fn file_read_and_readlines_args() {
        run_test_once(
            r#"
            require 'tmpdir'
            f = File.join(Dir.tmpdir, "file_read_args_#{Process.pid}.txt")
            File.write(f, "para1a\npara1b\n\npara2\n")
            begin
              r = []
              r << File.read(f)
              r << File.read(f, 4)
              r << File.read(f, 4).encoding.to_s
              r << File.read(f, 4, 2)
              r << File.read(f, nil, 7)
              r << File.read(f, 1000)
              r << File.read(f, 4, 1000)
              r << File.read(f, encoding: "US-ASCII").encoding.to_s
              r << File.readlines(f)
              r << File.readlines(f, "a\n")
              r << File.readlines(f, nil)
              r << File.readlines(f, chomp: true)
              r << File.readlines(f, "")            # paragraph mode
              r << File.readlines(f, "1", 2)
              r
            ensure
              File.unlink(f) rescue nil
            end
            "#,
        );
    }
    /// `$stdin` reassigned to something that is not an IO: ARGF forwards
    /// the read to it, through its public `gets` / `readline` /
    /// `readlines` / `each_line` with the arguments as given (CRuby 4.0),
    /// and `ARGF.class.new` with no arguments reads `$stdin` rather than
    /// the process's ARGV.
    #[test]
    fn argf_forwards_to_a_non_io_stdin() {
        run_test_once(
            r#"
            require "stringio"
            class Stdin
              attr_reader :calls
              def initialize(s) = (@io = StringIO.new(s); @calls = [])
              def gets(*a, **kw) = (@calls << [:gets, a, kw]; @io.gets(*a, **kw))
              def readline(*a, **kw) = (@calls << [:readline, a, kw]; @io.readline(*a, **kw))
              def readlines(*a, **kw) = (@calls << [:readlines, a, kw]; @io.readlines(*a, **kw))
              def each_line(*a, **kw, &b) = (@calls << [:each_line, a, kw]; @io.each_line(*a, **kw, &b); self)
              private def secret = nil
            end
            saved = $stdin
            r = []
            begin
              $stdin = Stdin.new("a\nb\n")
              argf = ARGF.class.new
              r << argf.gets << argf.lineno << $. << argf.gets("\n", 1, chomp: true) << argf.gets << argf.gets << $stdin.calls
              $stdin = Stdin.new("a\nb\n")
              argf = ARGF.class.new
              r << argf.readline("\n", 1, chomp: true) << argf.readline << (begin; argf.readline; rescue EOFError => e; e.class; end) << $stdin.calls
              $stdin = Stdin.new("a\nb\n")
              r << ARGF.class.new.readlines("\n", 1, chomp: true) << $stdin.calls
              $stdin = Stdin.new("a\nb\n")
              lines = []
              ARGF.class.new.each_line("\n", 1, chomp: true) { |l| lines << l }
              r << lines << $stdin.calls
              $stdin = Stdin.new("a\nb\n")
              r << ARGF.class.new.each_line(chomp: true).to_a
              $stdin = Stdin.new("a\nb\n")
              r << ARGF.class.new.each_line("\n", 1, chomp: true).to_a << $stdin.calls
              $stdin = Stdin.new("k1\nk2\n")
              r << Kernel.gets << $_ << gets << gets << $stdin.calls
              only_gets = Object.new
              def only_gets.gets(*) = "line\n"
              $stdin = only_gets
              r << (begin; ARGF.class.new.readline; rescue NoMethodError => e; e.class; end)
              r << (begin; ARGF.class.new.readlines; rescue NoMethodError => e; e.class; end)
              $stdin = Object.new
              r << (begin; ARGF.class.new.gets; rescue NoMethodError => e; e.class; end)
            ensure
              $stdin = saved
            end
            r
            "#,
        );
    }

    /// `StringIO#gets` and friends take `chomp:`.
    #[test]
    fn stringio_chomp_keyword() {
        run_test_once(
            r#"
            require "stringio"
            s = StringIO.new("a\r\nbb\n\ncc")
            [s.gets(chomp: true), s.gets("", chomp: true), s.gets(chomp: true), s.gets(chomp: true),
             StringIO.new("a\nb\n").readlines(chomp: true), StringIO.new("abc\nde\n").readlines("\n", 2, chomp: true),
             StringIO.new("a\nb\n").each_line(chomp: true).to_a, StringIO.new("a\nb\n").readline(chomp: true),
             StringIO.new("a\nb").gets(nil, chomp: true)]
            "#,
        );
    }

    /// `ARGF.readlines` keeps the lines it has read rooted while a Ruby
    /// `File#close` collects at each switch to the next file.
    #[test]
    fn argf_readlines_lines_survive_gc_in_close() {
        run_test_once(
            r##"
            module CloseGC
              def close
                r = super
                GC.start
                $junk = Array.new(2_000) { [_1] }
                r
              end
            end
            File.prepend(CloseGC)
            paths = 3.times.map { |i| "/tmp/monoruby_test_argf_readlines_gc_#{Process.pid}_#{rand(100000)}_#{i}" }
            paths.each_with_index { |pa, i| File.write(pa, "file #{i} line one with some length\nfile #{i} line two with some length\n") }
            begin
              3.times.map { ARGF.class.new(*paths).readlines }.uniq
            ensure
              paths.each { File.unlink(_1) }
            end
            "##,
        );
    }

    /// `ARGF#read` / `#readpartial` / `#read_nonblock` keep the String they
    /// read rooted while the buffer's `to_str` collects.
    #[test]
    fn argf_read_outbuf_survives_gc_in_to_str() {
        run_test_once(
            r##"
            class GCBuf
              def to_str
                GC.start
                $junk = Array.new(2_000) { [_1] }
                String.new("buffer")
              end
            end
            path = "/tmp/monoruby_test_argf_outbuf_gc_#{Process.pid}_#{rand(100000)}"
            File.write(path, "hello world, this is the content of the file which is long enough\n" * 3)
            begin
              [
                3.times.map { ARGF.class.new(path).read(nil, GCBuf.new) }.map(&:size).uniq,
                3.times.map { ARGF.class.new(path).read(20, GCBuf.new) }.uniq,
                3.times.map { ARGF.class.new(path).readpartial(30, GCBuf.new) }.uniq,
                3.times.map { ARGF.class.new(path).read_nonblock(30, GCBuf.new) }.uniq,
              ]
            ensure
              File.unlink(path)
            end
            "##,
        );
    }

    /// In-place editing moves on to the next file after closing the
    /// previous output; the file name taken off the queue must survive a
    /// collection in that `close`.
    #[test]
    fn argf_inplace_name_survives_gc_in_close() {
        run_test_once(
            r##"
            module CloseGC
              def close
                r = super
                GC.start
                $junk = Array.new(2_000) { [_1] }
                r
              end
            end
            File.prepend(CloseGC)
            dir = "/tmp/monoruby_test_argf_inplace_gc_#{Process.pid}_#{rand(100000)}"
            Dir.mkdir(dir)
            begin
              3.times.map do |k|
                paths = 2.times.map { |i| "#{dir}/file_with_a_long_enough_name_#{k}_#{i}.txt" }
                paths.each { File.write(_1, "content of #{File.basename(_1)}\n") }
                a = ARGF.class.new(*paths.map { _1.dup })
                a.inplace_mode = ".bak"
                names = []
                begin
                  while (line = a.gets)
                    names << File.basename(a.filename)
                    print line.upcase
                  end
                ensure
                  $stdout = STDOUT
                end
                [names, paths.map { File.read(_1) == File.read(_1 + ".bak").upcase }]
              end
            ensure
              Dir.children(dir).each { File.unlink(File.join(dir, _1)) }
              Dir.rmdir(dir)
            end
            "##,
        );
    }

    /// The file name the walk takes off the queue is held only by ARGF's
    /// own code while `File.open` opens it, and becomes `ARGF.filename`
    /// after that; a Ruby `File.open` that drops its parameter and
    /// collects must not free it in between. CRuby opens the file without
    /// calling `File.open`, so the wrapper only runs here.
    #[test]
    fn argf_filename_survives_gc_in_file_open() {
        run_test_once(
            r##"
            class << File
              alias __argf_gc_orig_open open
              def open(name, *rest, **kw, &blk)
                name = String.new(name)
                GC.start
                $junk = Array.new(2_000) { [_1] }
                __argf_gc_orig_open(name, *rest, **kw, &blk)
              end
            end
            dir = "/tmp/monoruby_test_argf_name_gc_#{Process.pid}_#{rand(100000)}"
            Dir.mkdir(dir)
            paths = 3.times.map { |i| "#{dir}/file_with_a_long_enough_name_#{i}.txt" }
            paths.each_with_index { |pa, i| File.write(pa, "line #{i}\n") }
            begin
              3.times.map do
                a = ARGF.class.new(*paths.map { _1 + "" })
                names = []
                while (line = a.gets)
                  names << [File.basename(a.filename), line]
                end
                names << File.basename(a.filename)
              end.uniq
            ensure
              Dir.children(dir).each { File.unlink(File.join(dir, _1)) }
              Dir.rmdir(dir)
            end
            "##,
        );
    }

    /// Moving to the next file of an in-place walk closes the previous
    /// file's output, which is then referenced only by the walk; a
    /// collection in a Ruby `close` must not free what the walk still
    /// reads. At the end the last output stays `$stdout`, open (#2174).
    #[test]
    fn argf_inplace_output_close_survives_gc() {
        run_test_once(
            r##"
            module CloseGC
              def close
                r = super
                GC.start
                $junk = Array.new(2_000) { [_1] }
                r
              end
            end
            File.prepend(CloseGC)
            class Sink
              attr_reader :buf
              def initialize = @buf = +""
              def write(*a) = a.sum { |s| @buf << s.to_s; s.to_s.bytesize }
            end
            dir = "/tmp/monoruby_test_argf_inplace_stdout_gc_#{Process.pid}_#{rand(100000)}"
            Dir.mkdir(dir)
            begin
              paths = 3.times.map do |k|
                path = "#{dir}/file_with_a_long_enough_name_#{k}.txt"
                File.write(path, "line #{k}\n")
                path
              end
              sink = Sink.new
              $stdout = sink
              a = ARGF.class.new(*paths)
              a.inplace_mode = ".bak"
              while (line = a.gets)
                print line.upcase
              end
              last = $stdout
              print "after\n"
              $stdout = STDOUT
              r = [last.class, last.closed?, sink.buf]
              last.close
              r + paths.map { [File.read(_1), File.read(_1 + ".bak")] }
            ensure
              $stdout = STDOUT
              Dir.children(dir).each { File.unlink(File.join(dir, _1)) }
              Dir.rmdir(dir)
            end
            "##,
        );
    }

    /// `ARGF#readpartial` at the end of the last file closes the stream
    /// and then raises the stream's EOFError again; one a Ruby
    /// `readpartial` raised must survive a collection in that `close`.
    /// Not compared with CRuby, whose ARGF calls its own `io_getpartial`
    /// rather than a Ruby `readpartial`, and raises an EOFError of its own.
    #[test]
    fn argf_readpartial_eof_error_survives_gc_in_close() {
        let ok = run_test_no_result_check(
            r##"
            module RP
              def readpartial(*a)
                super
              rescue EOFError
                raise EOFError, "custom eof " + "!" * 30
              end
            end
            module CloseGC
              def close
                r = super
                GC.start
                $junk = Array.new(2_000) { [_1] }
                r
              end
            end
            File.prepend(RP)
            File.prepend(CloseGC)
            path = "/tmp/monoruby_test_argf_eof_gc_#{Process.pid}_#{rand(100000)}"
            File.write(path, "abc")
            begin
              res = 3.times.map do
                a = ARGF.class.new(path)
                x = a.readpartial(100)
                y = begin; a.readpartial(100); rescue EOFError => e; [e.class, e.message]; end
                [x, y]
              end.uniq
              res == [["abc", [EOFError, "custom eof " + "!" * 30]]]
            ensure
              File.unlink(path)
            end
            "##,
        );
        assert_eq!(
            ok,
            crate::Value::bool(true),
            "either the EOFError a Ruby `File#readpartial` raised did not survive \
             the collection in `close`, or ARGF no longer calls a Ruby \
             `readpartial` and this test needs another way to raise one"
        );
    }
}
