use super::*;
use crate::value::coerce::CInt;
use std::{
    fs::File,
    io::{Seek, SeekFrom},
    os::fd::{FromRawFd, OwnedFd},
};

//
// File class
//

pub(super) fn init(globals: &mut Globals) {
    let io_class = globals
        .store
        .get_constant_noautoload(OBJECT_CLASS, IdentId::get_id("IO"))
        .unwrap()
        .as_class();
    let file = globals
        .define_builtin_class("File", FILE_CLASS, io_class, OBJECT_CLASS, ObjTy::IO)
        .id();
    let file_test = globals.define_toplevel_module("FileTest").id();
    // The platform's `open(2)` flags, which `builtins/file.rb` names
    // (`File::Constants::RDONLY` and the rest).
    globals.define_builtin_class_func(file, "__open_flags", file_open_flags, 0);
    // CRuby: `File.write(name, string, offset=nil, **opts)` where
    // opts ⊃ {mode:, perm:, encoding:, …}. monoruby honours only
    // arity here — offset is currently ignored (always truncating
    // from 0) and the keywords are accepted for compatibility but
    // not enforced. Fixing that is left to follow-up PRs; the
    // arity opening alone closes a 25-strong cluster in
    // `core/kernel` (mspec's `before :each` writes a fixture file
    // with `perm: 0o700`).
    // File.write / File.binwrite are inherited from IO (implemented in
    // Ruby, builtins/io.rb) — CRuby defines them on IO too.
    // `File.read` is *not* defined here: CRuby inherits `IO.read`
    // through the singleton chain, and so does monoruby. The
    // File-specific copy that used to live here silently ignored
    // `mode:` / `external_encoding:` and never consumed a `BOM|` mark.
    globals.define_builtin(
        file,
        builtin_sig("binread", FILE_BINREAD_SIG).class_method(),
    );

    // IO class methods that share semantics with File.* class methods.
    // (IO.write / IO.binwrite live in builtins/io.rb.)
    globals.define_builtin(
        IO_CLASS,
        builtin_sig("binread", FILE_BINREAD_SIG).class_method(),
    );
    globals.define_builtin(
        IO_CLASS,
        builtin_sig("try_convert", IO_TRY_CONVERT_SIG).class_method(),
    );
    globals.define_builtin(file, builtin_sig("join", FILE_JOIN_SIG).class_method());
    globals.define_builtin(
        file,
        builtin_sig("expand_path", FILE_EXPAND_PATH_SIG).class_method(),
    );
    globals.define_builtin(
        file,
        builtin_sig("dirname", FILE_DIRNAME_SIG).class_method(),
    );
    globals.define_builtin(
        file,
        builtin_sig("basename", FILE_BASENAME_SIG).class_method(),
    );
    globals.define_builtin(
        file,
        builtin_sig("extname", FILE_EXTNAME_SIG).class_method(),
    );
    globals.define_builtin(file, builtin_sig("path", FILE_PATH_SIG).class_method());
    globals.define_builtin(file, builtin_sig("realpath", REALPATH_SIG).class_method());
    // `File.new` / `File.open` are `IO.new` / `IO.open` (builtins/io.rb),
    // as in CRuby: allocate + `initialize`. The options arrive as one
    // `**opts` Hash rather than as named keyword slots: those two reach
    // this through a `(...)` forward, which the JIT binds without a
    // generic re-parse only for a callee that declares no keyword names.
    globals.define_builtin(
        file,
        builtin_sig("initialize", FILE_INITIALIZE_SIG).private(),
    );

    globals.define_builtin(
        file,
        builtin_sig("directory?", DIRECTORY__SIG).class_method(),
    );
    globals.define_builtin(
        file_test,
        builtin_sig("directory?", DIRECTORY__SIG).module_function(),
    );

    globals.define_builtin(file, builtin_sig("symlink?", SYMLINK__SIG).class_method());
    globals.define_builtin(
        file_test,
        builtin_sig("symlink?", SYMLINK__SIG).module_function(),
    );

    globals.define_builtin(file, builtin_sig("exist?", EXIST_SIG).class_method());
    globals.define_builtin(
        file_test,
        builtin_sig("exist?", EXIST_SIG).module_function(),
    );

    globals.define_builtin(file, builtin_sig("file?", FILE__SIG).class_method());
    globals.define_builtin(file_test, builtin_sig("file?", FILE__SIG).module_function());

    globals.define_builtin(
        file,
        builtin_sig("executable?", EXECUTABLE__SIG).class_method(),
    );
    globals.define_builtin(
        file_test,
        builtin_sig("executable?", EXECUTABLE__SIG).module_function(),
    );

    globals.define_builtin(file, builtin_sig("readable?", READABLE__SIG).class_method());
    globals.define_builtin(
        file_test,
        builtin_sig("readable?", READABLE__SIG).module_function(),
    );

    globals.define_builtin(file, builtin_sig("writable?", WRITABLE__SIG).class_method());
    globals.define_builtin(
        file_test,
        builtin_sig("writable?", WRITABLE__SIG).module_function(),
    );

    // `*_real?` test with the real uid/gid. In monoruby's typical
    // single-user runtime real == effective, so they delegate to the
    // effective-uid predicates (matches CRuby's result here).
    globals.define_builtin(
        file,
        builtin_sig("executable_real?", EXECUTABLE__SIG).class_method(),
    );
    globals.define_builtin(
        file_test,
        builtin_sig("executable_real?", EXECUTABLE__SIG).module_function(),
    );
    globals.define_builtin(
        file,
        builtin_sig("readable_real?", READABLE__SIG).class_method(),
    );
    globals.define_builtin(
        file_test,
        builtin_sig("readable_real?", READABLE__SIG).module_function(),
    );
    globals.define_builtin(
        file,
        builtin_sig("writable_real?", WRITABLE__SIG).class_method(),
    );
    globals.define_builtin(
        file_test,
        builtin_sig("writable_real?", WRITABLE__SIG).module_function(),
    );

    globals.define_builtin(file, builtin_sig("write", WRITE_SIG));
    globals.define_builtin_func(file, "size", size, 0);
    globals.define_builtin(file, builtin_sig("truncate", FILE_TRUNCATE_INSTANCE_SIG));
    globals.define_builtin(file, builtin_sig("flock", FLOCK__SIG));

    globals.define_builtin(file, builtin_sig("umask", UMASK_SIG).class_method());
    globals.define_builtin(
        file,
        builtin_sig("fnmatch", FNMATCH_SIG)
            .aliases(&["fnmatch?"])
            .class_method(),
    );
    globals.define_builtin(
        file,
        builtin_sig("absolute_path", ABSOLUTE_PATH_SIG).class_method(),
    );
    globals.define_builtin(
        file,
        builtin_sig("absolute_path?", ABSOLUTE_PATH__SIG).class_method(),
    );
    globals.define_builtin(file, builtin_sig("split", FILE_SPLIT_SIG).class_method());
    globals.define_builtin(
        file,
        builtin_sig("delete", DELETE_SIG)
            .aliases(&["unlink"])
            .class_method(),
    );
    globals.define_builtin(file, builtin_sig("chmod", CHMOD_SIG).class_method());
    globals.define_builtin(file, builtin_sig("lchmod", LCHMOD_SIG).class_method());
    globals.define_builtin(
        file,
        builtin_sig("symlink", FILE_SYMLINK_SIG).class_method(),
    );
    // `File.readlines` is `IO.readlines` (builtins/io.rs), inherited.

    globals.define_builtin(file, builtin_sig("size", FILE_SIZE_SIG).class_method());
    globals.define_builtin(
        file_test,
        builtin_sig("size", FILE_SIZE_SIG).module_function(),
    );

    globals.define_builtin(file, builtin_sig("size?", FILE_SIZE__SIG).class_method());
    globals.define_builtin(
        file_test,
        builtin_sig("size?", FILE_SIZE__SIG).module_function(),
    );

    globals.define_builtin(file, builtin_sig("ftype", FTYPE_SIG).class_method());

    globals.define_builtin(file, builtin_sig("owned?", OWNED__SIG).class_method());
    // `Kernel#test`'s `O`, and its `M` / `A` / `C`, which name `test` as
    // the failing function.
    globals.define_builtin(file, builtin_sig("__rowned?", ROWNED__SIG).class_method());
    globals.define_builtin(
        file,
        builtin_sig("__test_time", TEST_TIME_SIG).class_method(),
    );
    globals.define_builtin(
        file_test,
        builtin_sig("owned?", OWNED__SIG).module_function(),
    );

    globals.define_builtin(file, builtin_sig("grpowned?", GRPOWNED__SIG).class_method());
    globals.define_builtin(
        file_test,
        builtin_sig("grpowned?", GRPOWNED__SIG).module_function(),
    );

    globals.define_builtin(
        file,
        builtin_sig("__group_member?", GROUP_MEMBER__SIG).class_method(),
    );

    globals.define_builtin(file, builtin_sig("setuid?", SETUID__SIG).class_method());
    globals.define_builtin(
        file_test,
        builtin_sig("setuid?", SETUID__SIG).module_function(),
    );

    globals.define_builtin(file, builtin_sig("setgid?", SETGID__SIG).class_method());
    globals.define_builtin(
        file_test,
        builtin_sig("setgid?", SETGID__SIG).module_function(),
    );

    globals.define_builtin(file, builtin_sig("sticky?", STICKY__SIG).class_method());
    globals.define_builtin(
        file_test,
        builtin_sig("sticky?", STICKY__SIG).module_function(),
    );

    globals.define_builtin(
        file,
        builtin_sig("world_readable?", WORLD_READABLE__SIG).class_method(),
    );
    globals.define_builtin(
        file_test,
        builtin_sig("world_readable?", WORLD_READABLE__SIG).module_function(),
    );

    globals.define_builtin(
        file,
        builtin_sig("world_writable?", WORLD_WRITABLE__SIG).class_method(),
    );
    globals.define_builtin(
        file_test,
        builtin_sig("world_writable?", WORLD_WRITABLE__SIG).module_function(),
    );

    globals.define_builtin(file, builtin_sig("socket?", SOCKET__SIG).class_method());
    globals.define_builtin(
        file_test,
        builtin_sig("socket?", SOCKET__SIG).module_function(),
    );

    globals.define_builtin(file, builtin_sig("chardev?", CHARDEV__SIG).class_method());
    globals.define_builtin(
        file_test,
        builtin_sig("chardev?", CHARDEV__SIG).module_function(),
    );

    globals.define_builtin(file, builtin_sig("blockdev?", BLOCKDEV__SIG).class_method());
    globals.define_builtin(
        file_test,
        builtin_sig("blockdev?", BLOCKDEV__SIG).module_function(),
    );

    globals.define_builtin(file, builtin_sig("pipe?", PIPE__SIG).class_method());
    globals.define_builtin(file_test, builtin_sig("pipe?", PIPE__SIG).module_function());

    globals.define_builtin(
        file,
        builtin_sig("readlink", FILE_READLINK_SIG).class_method(),
    );
    globals.define_builtin(file, builtin_sig("link", FILE_LINK_SIG).class_method());
    globals.define_builtin(file, builtin_sig("rename", FILE_RENAME_SIG).class_method());
    globals.define_builtin(
        file,
        builtin_sig("truncate", FILE_TRUNCATE_SIG).class_method(),
    );
    globals.define_builtin(
        file,
        builtin_sig("realdirpath", FILE_REALDIRPATH_SIG).class_method(),
    );

    globals.define_builtin(
        file,
        builtin_sig("identical?", IDENTICAL__SIG).class_method(),
    );
    globals.define_builtin(
        file_test,
        builtin_sig("identical?", IDENTICAL__SIG).module_function(),
    );

    globals.define_builtin(file, builtin_sig("utime", UTIME_SIG).class_method());
    globals.define_builtin(file, builtin_sig("lutime", LUTIME_SIG).class_method());
    globals.define_builtin(file, builtin_sig("chown", FILE_CHOWN_SIG).class_method());
    globals.define_builtin(file, builtin_sig("lchown", FILE_LCHOWN_SIG).class_method());
    globals.define_builtin(file, builtin_sig("mkfifo", FILE_MKFIFO_SIG).class_method());

    globals.define_builtin(file, builtin_sig("atime", FILE_ATIME_SIG).class_method());
    globals.define_builtin(file, builtin_sig("mtime", FILE_MTIME_SIG).class_method());
    globals.define_builtin(file, builtin_sig("ctime", FILE_CTIME_SIG).class_method());
    globals.define_builtin(
        file,
        builtin_sig("birthtime", FILE_BIRTHTIME_SIG).class_method(),
    );

    // File::Stat — the class body (accessors / predicates) lives in
    // `builtins/file_stat.rb`; here we own construction. `File.stat`,
    // `File.lstat`, and `File::Stat.new` all populate the fields from
    // a real stat(2) / lstat(2), raising the matching Errno on
    // failure. The instance ivars (@dev, @ino, …) are read by the
    // Ruby accessors.
    let object_class = globals.store.object_class();
    let stat = globals.define_class("Stat", object_class, file).id();
    globals.define_builtin(file, builtin_sig("stat", FILE_STAT_SIG).class_method());
    globals.define_builtin(file, builtin_sig("lstat", FILE_LSTAT_SIG).class_method());
    globals.define_builtin(stat, builtin_sig("initialize", STAT_INITIALIZE_SIG));
    let init_copy_fid = globals.define_builtin(
        stat,
        builtin_sig("initialize_copy", STAT_INITIALIZE_COPY_SIG).private(),
    );
    globals.store.add_replacing_initialize_copy(init_copy_fid);
    globals.define_builtin_func(IO_CLASS, "stat", file_instance_stat, 0);
    globals.define_builtin_func(file, "stat", file_instance_stat, 0);
    globals.define_builtin_func(file, "lstat", file_instance_lstat, 0);

    globals.define_builtin_singleton(
        globals.get_load_path(),
        builtin_sig("resolve_feature_path", RESOLVE_FEATURE_PATH_SIG),
    );
}


///
/// ### IO.binread
///
/// - binread(path, length = nil, offset = 0) -> String | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/s/binread.html]
#[monoruby_builtin]
fn file_binread(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1_: Option<Value>,
    arg2_: Option<Value>,
) -> Result<Value> {
    let filename = to_raw_path(vm, globals, arg0)?;
    let length = if let Some(arg1) = arg1_
        && !arg1.is_nil()
    {
        let n = arg1.num2long(vm, globals)?;
        if n < 0 {
            return Err(MonorubyErr::argumenterr(format!(
                "negative length {n} given"
            )));
        }
        Some(n)
    } else {
        None
    };
    let offset = if let Some(arg2) = arg2_
        && !arg2.is_nil()
    {
        let n = arg2.num2long(vm, globals)?;
        if n < 0 {
            // CRuby: the lseek(2) failure surfaces as Errno::EINVAL.
            let err = std::io::Error::from_raw_os_error(libc::EINVAL);
            return Err(MonorubyErr::errno_with_msg(&globals.store, &err, "seek"));
        }
        Some(n)
    } else {
        None
    };
    let mut file = open_path(vm, globals, &filename, libc::O_RDONLY)?;
    if let Some(offset) = offset {
        match file.seek(SeekFrom::Start(offset as _)) {
            Ok(_) => {}
            Err(err) => {
                return Err(MonorubyErr::errno_with_path(
                    &globals.store,
                    &err,
                    "rb_io_seek",
                    &filename,
                ));
            }
        };
    }
    let mut contents = vec![];
    let limit = length.map(|n| n as u64);
    read_onto(vm, globals, &mut file, &filename, limit, &mut contents)?;
    // A file that ends sooner gives what it has, and nil when that is
    // nothing (`IO#read(length)`).
    if contents.is_empty() && limit.is_some_and(|n| n > 0) {
        return Ok(Value::nil());
    }
    Ok(Value::bytes(contents))
}


///
/// ### IO.try_convert
/// - try_convert(obj) -> IO | nil
///
/// Returns `obj` if it is already an IO. Otherwise calls `obj.to_io` if
/// defined and returns the result, or `nil` if the conversion is not
/// supported.
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/s/try_convert.html]
#[monoruby_builtin]
fn io_try_convert(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    v: Value,
) -> Result<Value> {
    if let Some(rv) = v.try_rvalue()
        && rv.ty() == ObjTy::IO
    {
        return Ok(v);
    }
    let respond_to = IdentId::get_id("respond_to?");
    let to_io = IdentId::get_id("to_io");
    let responds = match vm.invoke_method_inner(
        globals,
        respond_to,
        v,
        &[Value::symbol(to_io)],
        None,
        None,
    ) {
        Ok(val) => val.as_bool(),
        Err(_) => return Ok(Value::nil()),
    };
    if !responds {
        return Ok(Value::nil());
    }
    let result = vm.invoke_method_inner(globals, to_io, v, &[], None, None)?;
    if let Some(rv) = result.try_rvalue()
        && rv.ty() == ObjTy::IO
    {
        return Ok(result);
    }
    if result.is_nil() {
        return Ok(Value::nil());
    }
    Err(MonorubyErr::typeerr(format!(
        "can't convert {} to IO ({}#to_io gives {})",
        globals.get_class_name(v.class()),
        globals.get_class_name(v.class()),
        globals.get_class_name(result.class()),
    ))
    .quoting_both(&globals.store, v, result))
}

/// ### File.__open_flags
///
/// - __open_flags -> [Integer]
///
/// The values of `open(2)`'s flags on this platform, for the constants
/// of File::Constants (`builtins/file.rb`), in the order RDONLY, WRONLY,
/// RDWR, APPEND, CREAT, EXCL, TRUNC, NOCTTY, NONBLOCK, SYNC, DSYNC,
/// NOFOLLOW, and on Linux RSYNC, DIRECT, NOATIME, TMPFILE after them
/// (Darwin's open(2) has none of the four, and CRuby defines those
/// constants only `#ifdef O_*`). Linux and Darwin disagree on almost
/// every value, and so do Linux's architectures on some (`O_DIRECT`,
/// `O_NOFOLLOW`), which is why they come from `libc` and not from a
/// table in Ruby.
#[monoruby_builtin]
fn file_open_flags(
    _vm: &mut Executor,
    _globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let flags = [
        libc::O_RDONLY,
        libc::O_WRONLY,
        libc::O_RDWR,
        libc::O_APPEND,
        libc::O_CREAT,
        libc::O_EXCL,
        libc::O_TRUNC,
        libc::O_NOCTTY,
        libc::O_NONBLOCK,
        libc::O_SYNC,
        libc::O_DSYNC,
        libc::O_NOFOLLOW,
        #[cfg(target_os = "linux")]
        libc::O_RSYNC,
        #[cfg(target_os = "linux")]
        libc::O_DIRECT,
        #[cfg(target_os = "linux")]
        libc::O_NOATIME,
        // `O_TMPFILE`: an unnamed file in the directory opened (#2396).
        #[cfg(target_os = "linux")]
        libc::O_TMPFILE,
    ];
    Ok(Value::array_from_iter(
        flags.into_iter().map(|f| Value::integer(f as i64)),
    ))
}

///
/// ### File.join
///
/// - join(*item) -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/join.html]
#[monoruby_builtin]
fn file_join(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    // Collect the leaf path components in order (flattening nested arrays).
    fn flatten(
        vm: &mut Executor,
        globals: &mut Globals,
        parts: &mut Vec<(Vec<u8>, crate::value::Encoding)>,
        val: Value,
        seen: &mut Vec<u64>,
    ) -> Result<()> {
        match val.try_array_ty() {
            Some(ainfo) => {
                // An empty array argument joins as a single empty component,
                // so `File.join([], [])` == "/" (core/file/join_spec.rb).
                // CRuby's `rb_file_join` builds that component with
                // `rb_str_new(0, 0)`, which is BINARY — which is why
                // `File.join([], [])` comes back ASCII-8BIT.
                if ainfo.len() == 0 {
                    parts.push((Vec::new(), crate::value::Encoding::Ascii8));
                    return Ok(());
                }
                let id = val.id();
                if seen.contains(&id) {
                    return Err(MonorubyErr::argumenterr("recursive array"));
                }
                seen.push(id);
                // Read by index, the length re-read at every step as CRuby's
                // `rb_file_join` does: a `to_path` / `to_str` below may shrink
                // the Array, and an iterator would go on to elements it no
                // longer holds, which a collection frees. The Array itself
                // stays on the temp stack, in case one drops it from its
                // parent.
                vm.with_temp_scope(|vm| {
                    vm.temp_push(val);
                    let mut i = 0;
                    while let Some(v) = ainfo.get(i).copied() {
                        flatten(vm, globals, parts, v, seen)?;
                        i += 1;
                    }
                    Ok(())
                })?;
                seen.pop();
            }
            None => {
                // A String component and one converted through `to_path` /
                // `to_str` take different paths in CRuby, and word their NUL
                // complaint differently: `StringValueCStr` says "string
                // contains null byte", `rb_get_path`'s conversion says "path
                // name contains null byte".
                let was_string = val.is_rstring().is_some();
                let s = val.coerce_to_path_rstring_allow_nul(vm, globals)?;
                // The ASCII-compatibility check comes first: a UTF-16
                // component raises `Encoding::CompatibilityError` rather than
                // tripping the NUL scan on its zero bytes.
                check_path_encoding(globals, &s)?;
                if s.as_bytes().contains(&0) {
                    return Err(MonorubyErr::argumenterr(if was_string {
                        "string contains null byte"
                    } else {
                        "path name contains null byte"
                    }));
                }
                parts.push((s.as_bytes().to_vec(), s.encoding()));
            }
        }
        Ok(())
    }
    // CRuby's `rb_file_join` walks the argument list twice: the first pass
    // sizes the buffer and runs `check_path_encoding` over every *top-level*
    // String, and only the second pass converts the rest and scans for NUL.
    // So an ASCII-incompatible argument outranks a NUL byte in an earlier
    // one, however deeply that one is nested.
    let mut strings_only = true;
    let mut capacity = 0;
    for v in rest.iter() {
        if let Some(rs) = v.is_rstring() {
            check_path_encoding(globals, &rs)?;
            capacity += rs.as_bytes().len() + 1;
        } else {
            strings_only = false;
        }
    }
    if strings_only {
        // No conversion can run Ruby or mutate a component. Borrow the
        // bytes directly, checking all NULs before encoding negotiation.
        let parts = rest.iter().map(|v| {
            let s = v.as_rstring_inner();
            (s.as_bytes(), s.encoding())
        });
        if parts.clone().any(|(bytes, _)| bytes.contains(&0)) {
            return Err(MonorubyErr::argumenterr("string contains null byte"));
        }
        return join_path_parts(globals, parts, capacity);
    }
    let mut parts = Vec::with_capacity(rest.len());
    let mut seen = vec![];
    for v in rest.iter().cloned() {
        flatten(vm, globals, &mut parts, v, &mut seen)?;
    }
    let capacity = parts.iter().map(|(p, _)| p.len() + 1).sum();
    join_path_parts(
        globals,
        parts.iter().map(|(p, enc)| (p.as_slice(), *enc)),
        capacity,
    )
}

fn join_path_parts<'a>(
    globals: &Globals,
    parts: impl Iterator<Item = (&'a [u8], crate::value::Encoding)>,
    capacity: usize,
) -> Result<Value> {
    // Join adjacent components with a single separator. When both sides of a
    // junction already carry a separator, CRuby keeps the right part's leading
    // separators and drops the left part's trailing ones ("usr//" + "/bin" ->
    // "usr/bin", "usr/" + "//bin" -> "usr//bin"); when exactly one side has one
    // it is reused; when neither does a "/" is inserted.
    let mut path = crate::value::rvalue::StringBuf::with_capacity(capacity);
    // CRuby's `rb_file_join` starts from a fresh buffer (BINARY — hence
    // `File.join()` and `File.join([])` are ASCII-8BIT), copies the first
    // component's encoding onto it, and `rb_str_buf_append`s the rest, so
    // the encodings negotiate pairwise and content-dependently instead of
    // by a "first non-UTF-8 component wins" rule.
    //
    // The negotiation is the ordinary append rule — a 7-bit side yields to
    // a side that carries non-ASCII bytes, two non-ASCII sides in different
    // encodings are incompatible — with one wrinkle a plain `String#<<`
    // does not have: a US-ASCII *accumulator* always yields to a component
    // in another encoding, even when that component is empty or 7-bit
    // (`File.join(us_ascii_home, "x")` is UTF-8, while
    // `us_ascii_home.dup << "x"` stays US-ASCII).
    let mut enc = crate::value::Encoding::Ascii8;
    let mut ascii_only = true;
    for (i, (part, part_enc)) in parts.enumerate() {
        let part_ascii_only = part.is_ascii();
        if i == 0 {
            enc = part_enc;
            ascii_only = part_ascii_only;
        } else if enc == part_enc {
            ascii_only &= part_ascii_only;
        } else if enc == crate::value::Encoding::UsAscii {
            enc = part_enc;
            ascii_only &= part_ascii_only;
        } else if ascii_only && part_ascii_only {
            // Both sides 7-bit: the accumulated encoding wins.
        } else if ascii_only {
            enc = part_enc;
            ascii_only = false;
        } else if !part_ascii_only {
            return Err(MonorubyErr::incompatible_encoding(
                &globals.store,
                enc,
                part_enc,
            ));
        }
        if i == 0 {
            path.extend_from_slice(part);
            continue;
        }
        let left_sep = path.last() == Some(&b'/');
        let right_sep = part.first() == Some(&b'/');
        if left_sep && right_sep {
            while path.last() == Some(&b'/') {
                path.pop();
            }
        } else if !left_sep && !right_sep {
            path.push(b'/');
        }
        path.extend_from_slice(part);
    }
    Ok(Value::string_from_inner(RStringInner::from_buf_cr(
        path,
        enc,
        CodeRange::Unknown,
    )))
}

///
/// ### File.expand_path
/// - expand_path(path, default_dir = '.') -> String
/// TODO: support ~USER
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/expand_path.html]
#[monoruby_builtin]
fn file_expand_path(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1_: Option<Value>,
) -> Result<Value> {
    // CRuby converts the result to the filesystem encoding; with an
    // ASCII-incompatible default_external this is impossible up front.
    let de = super::io::enc_default_external_obj(globals);
    if let Some(e) = super::io::enc_obj_to_enum(globals, de)
        && !e.is_ascii_compatible()
    {
        return Err(MonorubyErr::encoding_compatibility_error_with_store(
            &globals.store,
            format!("incompatible character encodings: UTF-8 and {}", e.name()),
        ));
    }
    let rs = to_path_rstring(vm, globals, arg0)?;
    let enc = rs.encoding();
    let dfl: Option<Vec<u8>> = if let Some(arg1) = arg1_
        && !arg1.is_nil()
    {
        Some(to_path_keeping(vm, globals, arg1, rs)?.as_bytes().to_vec())
    } else {
        None
    };
    let res = expand_path_bytes(globals, rs.as_bytes(), dfl.as_deref())?;
    // A `~` expansion makes the home directory — a filesystem-encoded
    // string — the head of the result, and CRuby appends the rest of
    // the argument to it. The result therefore carries the filesystem
    // encoding, and a remainder that is not all-ASCII in another
    // encoding is the ordinary String-append incompatibility.
    let enc = if rs.as_bytes().first() == Some(&b'~') {
        let fs = filesystem_encoding(globals);
        // Only the appended remainder decides compatibility: the home
        // directory itself is already in the filesystem encoding, so
        // non-ASCII bytes *there* are no conflict.
        if fs != enc && !rs.as_bytes().is_ascii() {
            return Err(MonorubyErr::incompatible_encoding(&globals.store, enc, fs));
        }
        fs
    } else {
        enc
    };
    Ok(path_value(&res, enc))
}

/// Expand `path` into an absolute byte path against `dfl` (both may
/// start with `~`/`~user`), mirroring CRuby's `rb_file_expand_path`:
/// `.`/`..` are collapsed lexically, interior slash runs are squeezed,
/// and the leading slash run of the absolute prefix is preserved
/// verbatim (`////some/path` stays as written).
fn expand_path_bytes(globals: &Globals, path: &[u8], dfl: Option<&[u8]>) -> Result<Vec<u8>> {
    if path.first() == Some(&b'~') {
        let (home, rest) = if path.len() == 1 || path[1] == b'/' {
            (expand_home_dir()?, &path[1..])
        } else {
            let end = path.iter().position(|&b| b == b'/').unwrap_or(path.len());
            (user_home_dir(&path[1..end])?, &path[end..])
        };
        if home.first() != Some(&b'/') {
            return Err(MonorubyErr::argumenterr("non-absolute home"));
        }
        let mut joined = home;
        joined.extend_from_slice(rest);
        Ok(normalize_abs_bytes(&joined))
    } else if let Some(d) = dfl
        && path.first() != Some(&b'/')
    {
        Ok(join_abs_bytes(expand_path_bytes(globals, d, None)?, path))
    } else {
        absolute_path_bytes(globals, path, None)
    }
}

/// `File.absolute_path`'s part of [`expand_path_bytes`]: a leading `~` is
/// a character like any other, in *dfl* too.
fn absolute_path_bytes(globals: &Globals, path: &[u8], dfl: Option<&[u8]>) -> Result<Vec<u8>> {
    if path.first() == Some(&b'/') {
        return Ok(normalize_abs_bytes(path));
    }
    let base = match dfl {
        Some(d) => absolute_path_bytes(globals, d, None)?,
        None => cwd_bytes(globals)?,
    };
    Ok(join_abs_bytes(base, path))
}

/// The relative *path* from the absolute path *base*, normalized.
fn join_abs_bytes(mut base: Vec<u8>, path: &[u8]) -> Vec<u8> {
    if base.last() != Some(&b'/') {
        base.push(b'/');
    }
    base.extend_from_slice(path);
    normalize_abs_bytes(&base)
}

/// Current working directory as raw bytes.
fn cwd_bytes(globals: &Globals) -> Result<Vec<u8>> {
    match std::env::current_dir() {
        Ok(dir) => Ok(pathbuf_bytes(&dir).to_vec()),
        Err(err) => Err(MonorubyErr::errno_with_msg(&globals.store, &err, "getcwd")),
    }
}

/// `$HOME` (must be set and non-empty; falls back to the passwd entry
/// when unset — CRuby raises "non-absolute home" for a set-but-empty or
/// relative HOME later, in the caller's absolute check).
fn expand_home_dir() -> Result<Vec<u8>> {
    use std::os::unix::ffi::OsStrExt;
    match std::env::var_os("HOME") {
        Some(h) if !h.is_empty() => Ok(h.as_bytes().to_vec()),
        Some(_) => Err(MonorubyErr::argumenterr("non-absolute home")),
        None => {
            // SAFETY: getpwuid returns a pointer to a static passwd entry
            // (or null); pw_dir is read immediately before any other libc
            // call could clobber the buffer.
            unsafe {
                let pw = libc::getpwuid(libc::getuid());
                if pw.is_null() {
                    return Err(MonorubyErr::argumenterr("couldn't find HOME environment -- expanding `~'"));
                }
                Ok(std::ffi::CStr::from_ptr((*pw).pw_dir).to_bytes().to_vec())
            }
        }
    }
}

/// Home directory of the named user (for `~user` expansion).
fn user_home_dir(user: &[u8]) -> Result<Vec<u8>> {
    let display = String::from_utf8_lossy(user).to_string();
    let c_user = std::ffi::CString::new(user)
        .map_err(|_| MonorubyErr::argumenterr("user name contains null byte"))?;
    // SAFETY: getpwnam reads the passwd DB for the NUL-terminated name and
    // returns a pointer into a static buffer (or null when unknown); pw_dir
    // is copied out immediately.
    unsafe {
        let pw = libc::getpwnam(c_user.as_ptr());
        if pw.is_null() {
            return Err(MonorubyErr::argumenterr(format!(
                "user {display} doesn't exist"
            )));
        }
        Ok(std::ffi::CStr::from_ptr((*pw).pw_dir).to_bytes().to_vec())
    }
}

/// Lexically normalize an absolute byte path: squeeze interior slash
/// runs, drop `.`, collapse `..` (never above root), and keep the
/// leading run of slashes exactly as written.
fn normalize_abs_bytes(bytes: &[u8]) -> Vec<u8> {
    let lead = bytes.iter().take_while(|&&b| b == b'/').count().max(1);
    let mut comps: Vec<&[u8]> = vec![];
    for c in bytes[lead.min(bytes.len())..].split(|&b| b == b'/') {
        match c {
            b"" | b"." => {}
            b".." => {
                comps.pop();
            }
            c => comps.push(c),
        }
    }
    let mut out = vec![b'/'; lead];
    for (i, c) in comps.iter().enumerate() {
        if i > 0 {
            out.push(b'/');
        }
        out.extend_from_slice(c);
    }
    out
}

///
/// ### File.dirname
/// - dirname(filename, level=1) -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/dirname.html]
#[monoruby_builtin]
fn file_dirname(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    level: Option<Value>,
) -> Result<Value> {
    let level = match level {
        Some(level) => level.num2int(vm, globals)?,
        None => 1,
    };
    let Ok(level) = usize::try_from(level) else {
        return Err(MonorubyErr::argumenterr(format!("negative level: {level}")));
    };
    let path = to_path_rstring(vm, globals, arg0)?;
    Ok(path_value(
        dirname_bytes(path.as_bytes(), level),
        path.encoding(),
    ))
}

/// *path* without its last *level* components, as CRuby's
/// `rb_file_dirname_n`: only text is dropped, so neither `.` and `..` nor
/// the slashes between the components left are touched. Of the slashes a
/// path starts with, one is left.
fn dirname_bytes(path: &[u8], level: usize) -> &[u8] {
    let slashes = path.iter().take_while(|&&b| b == b'/').count();
    let path = &path[slashes.saturating_sub(1)..];
    let root = slashes.min(1);
    let mut end = path.len();
    for _ in 0..level {
        // The last component, with the slashes after it and before it.
        let body = &path[root..end];
        let Some(last) = body.iter().rposition(|&b| b != b'/') else {
            end = root;
            break;
        };
        let Some(slash) = body[..last].iter().rposition(|&b| b == b'/') else {
            end = root;
            break;
        };
        end = root
            + body[..slash]
                .iter()
                .rposition(|&b| b != b'/')
                .map_or(0, |i| i + 1);
    }
    if end == 0 { b"." } else { &path[..end] }
}

/// The last component of *path*, `/` if there is nothing but slashes.
fn basename_bytes(path: &[u8]) -> &[u8] {
    if path.is_empty() {
        return b"";
    }
    path.split(|&b| b == b'/')
        .rev()
        .find(|s| !s.is_empty())
        .unwrap_or(b"/")
}

///
/// ### File.basename
/// - basename(filename, suffix = "") -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/basename.html]
#[monoruby_builtin]
fn file_basename(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1_: Option<Value>,
) -> Result<Value> {
    let filename = to_path_rstring(vm, globals, arg0)?;
    let enc = filename.encoding();
    let suffix: Option<Vec<u8>> = if let Some(arg1) = arg1_ {
        // `filename` may be a fresh String (`to_path`'s) that nothing else
        // holds, and the suffix's `to_str` runs Ruby: keep it on the temp
        // stack meanwhile.
        let s = vm.with_temp_scope(|vm| {
            vm.temp_push(filename.as_val());
            arg1.coerce_to_rstring(vm, globals)
        })?;
        if s.is_empty() {
            None
        } else {
            Some(s.as_bytes().to_vec())
        }
    } else {
        None
    };
    let basename = basename_bytes(filename.as_bytes());
    if let Some(suffix) = suffix {
        if suffix == b".*" {
            // CRuby treats the ".*" suffix specially: strip the last
            // extension (a '.' that is not the leading char, so
            // dotfiles like ".bashrc" are preserved).
            if let Some(pos) = basename.iter().rposition(|&b| b == b'.') {
                if pos > 0 {
                    return Ok(path_value(&basename[..pos], enc));
                }
            }
        } else if basename.ends_with(&suffix) {
            return Ok(path_value(&basename[..basename.len() - suffix.len()], enc));
        }
    }
    Ok(path_value(basename, enc))
}

///
/// ### File.directory?
/// - directory?(path) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/directory=3f.html]
#[monoruby_builtin]
fn directory_(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    // `rb_stat`: an IO's descriptor, else the path (#2129). A missing
    // entry is not a directory.
    let src = size_source(vm, globals, arg0)?;
    Ok(Value::bool(source_metadata(&src).is_ok_and(|m| m.is_dir())))
}

///
/// ### File.symlink?
/// - symlink?(path) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/symlink=3f.html]
#[monoruby_builtin]
fn symlink_(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let path = to_raw_path(vm, globals, arg0)?;
    Ok(Value::bool(path.is_symlink()))
}

///
/// ### File.extname
/// - extname(filename) -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/extname.html]
#[monoruby_builtin]
fn file_extname(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let filename = to_path_rstring(vm, globals, arg0)?;
    let enc = filename.encoding();
    // Work on the final path component; an extension is the part after the
    // last dot, but a basename that is nothing but dots ("...", "..") or
    // starts with its only dot (".profile") has no extension.
    let base: &[u8] = filename
        .as_bytes()
        .rsplit(|&b| b == b'/')
        .next()
        .unwrap_or(b"");
    let extname: &[u8] = match base.iter().rposition(|&b| b == b'.') {
        // No extension when nothing but dots precedes the last dot:
        // ".profile" / ".." / "...a" → "".
        Some(pos) if !base[..pos].is_empty() && !base[..pos].iter().all(|&b| b == b'.') => {
            if pos + 1 < base.len() {
                &base[pos..]
            } else {
                // Trailing dot: "foo." → "." on non-Windows CRuby.
                b"."
            }
        }
        _ => b"",
    };
    Ok(path_value(extname, enc))
}

///
/// ### File.exist?
/// - exist?(path) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/exist=3f.html]
#[monoruby_builtin]
fn exist(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    // Validate the argument type first (raises TypeError for non-string)
    let src = size_source(vm, globals, arg0)?;
    // One `stat` (following symlinks), as CRuby's `rb_stat`. This used to
    // be `canonicalize`, a `realpath` — a `readlink` per path component on
    // top of the `stat` — for an answer that never needed the resolved
    // path; on railsbench, Sprockets and Zeitwerk ask this a few hundred
    // times a request.
    let b = source_metadata(&src).is_ok();
    Ok(Value::bool(b))
}

/// The path a `stat`-answered predicate asks about: coerced like
/// `to_path`, but the bytes as given, not lexically normalized — the
/// kernel resolves `..` through symlinks and refuses a trailing slash on
/// a regular file (ENOTDIR), as CRuby's `rb_stat` lets it.
fn to_stat_path(vm: &mut Executor, globals: &mut Globals, file: Value) -> Result<FilePath> {
    to_raw_path(vm, globals, file)
}

///
/// ### File.file?
/// - file?(path) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/file=3f.html]
#[monoruby_builtin]
fn file_(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    // Validate the argument type first (raises TypeError for non-string)
    let src = size_source(vm, globals, arg0)?;
    // One `stat`, as `File.exist?` above; a symlink answers for its target.
    let b = match source_metadata(&src) {
        Ok(meta) => meta.is_file(),
        Err(_) => false,
    };
    Ok(Value::bool(b))
}

///
/// ### File.executable?
/// - executable?(path) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/executable=3f.html]
#[monoruby_builtin]
fn executable_(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    use std::os::unix::fs::PermissionsExt;
    let path = to_raw_path(vm, globals, arg0)?;
    let b = match std::fs::metadata(&path) {
        Ok(meta) => meta.permissions().mode() & 0o111 != 0,
        Err(_) => false,
    };
    Ok(Value::bool(b))
}

fn access_path(vm: &mut Executor, globals: &mut Globals, val: Value, mode: i32) -> Result<bool> {
    use std::os::unix::ffi::OsStrExt;
    let path = to_raw_path(vm, globals, val)?;
    let c = match std::ffi::CString::new(path.as_os_str().as_bytes()) {
        Ok(c) => c,
        Err(_) => return Ok(false),
    };
    Ok(unsafe { libc::access(c.as_ptr(), mode) } == 0)
}

///
/// ### File.readable?
/// - readable?(path) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/readable=3f.html]
#[monoruby_builtin]
fn readable_(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    Ok(Value::bool(access_path(vm, globals, arg0, libc::R_OK)?))
}

///
/// ### File.writable?
/// - writable?(path) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/writable=3f.html]
#[monoruby_builtin]
fn writable_(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    Ok(Value::bool(access_path(vm, globals, arg0, libc::W_OK)?))
}

///
/// ### File#flock
/// - flock(operation) -> 0 | false
///
/// Wraps `flock(2)`. Returns `0` on success. With `LOCK_NB` set, returns
/// `false` instead of blocking when the lock would not be granted.
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/i/flock.html]
#[monoruby_builtin]
fn flock_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let op = arg0.num2long(vm, globals)? as i32;
    let mut self_ = lfp.self_val();
    // `rb_io_flush_raw`: what was written under the lock is in the file
    // when the lock is let go, and nothing read before it is taken stays
    // behind as read-ahead.
    if self_.as_io_inner().is_writable() {
        self_.as_io_inner_mut().flush(&globals.store)?;
        self_.as_io_inner_mut().give_back_read_ahead();
    }
    let fd = self_.as_io_inner().fileno()?;
    let (r, errno) = if (op & libc::LOCK_NB) != 0 || (op & libc::LOCK_UN) != 0 {
        // Non-blocking request / unlock: never blocks, run inline.
        // SAFETY: plain flock(2) on the IO's fd.
        let r = unsafe { libc::flock(fd, op) };
        let errno = if r == 0 {
            0
        } else {
            std::io::Error::last_os_error().raw_os_error().unwrap_or(0)
        };
        (r as i64, errno)
    } else {
        // A blocking flock waits *in the kernel* with nothing to poll:
        // run it with the GVL released, so the other threads keep
        // running meanwhile.
        let comp = crate::native_pool::run_blocking(
            vm,
            globals,
            crate::native_pool::NativeOp::Flock { fd, op },
        )?;
        (comp.ret, comp.errno)
    };
    if r == 0 {
        return Ok(Value::integer(0));
    }
    // Non-blocking lock that would have blocked: return false (Ruby spec).
    if (op & libc::LOCK_NB) != 0 && (errno == libc::EWOULDBLOCK || errno == libc::EAGAIN) {
        return Ok(Value::bool(false));
    }
    Err(MonorubyErr::ioerr(format!(
        "flock failed: {}",
        std::io::Error::from_raw_os_error(errno)
    )))
}

///
/// ### File.path
/// - path(filename) -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/path.html]
#[monoruby_builtin]
fn file_path(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let rs = to_path_rstring(vm, globals, arg0)?;
    Ok(path_value(rs.as_bytes(), rs.encoding()))
}

///
/// ### File.realpath
/// - realpath(pathname, basedir = nil) -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/realpath.html]
#[monoruby_builtin]
fn realpath(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1_: Option<Value>,
) -> Result<Value> {
    let rs = to_path_rstring(vm, globals, arg0)?;
    let enc = rs.encoding();
    let base: Option<Vec<u8>> = if let Some(arg1) = arg1_
        && !arg1.is_nil()
    {
        Some(to_path_keeping(vm, globals, arg1, rs)?.as_bytes().to_vec())
    } else {
        None
    };
    let resolved = check_realpath(globals, &rs, base.as_deref(), true)?;
    Ok(resolved_path_value(globals, resolved, enc, true))
}

/// Tag a resolved (filesystem / UTF-8) path with the path argument's
/// encoding: converted when possible; when the conversion fails,
/// `File.realpath` *forces* the argument's encoding onto the raw bytes
/// while `File.realdirpath` keeps the resolved UTF-8 tag (CRuby's
/// realpath specs distinguish the two).
fn resolved_path_value(
    globals: &Globals,
    bytes: Vec<u8>,
    enc: crate::value::Encoding,
    force: bool,
) -> Value {
    use crate::value::Encoding as E;
    if enc == E::UTF8 {
        return path_value(&bytes, E::UTF8);
    }
    let topts = crate::value::transcode::TranscodeOpts::default();
    match crate::value::transcode_bytes_with_opts(&bytes, E::UTF8, enc, &topts, &globals.store) {
        Ok(b) => path_value(&b, enc),
        Err(_) if force => path_value(&bytes, enc),
        Err(_) => path_value(&bytes, E::UTF8),
    }
}

/// Resolve `path` (absolutized against `base` / the cwd) component-wise
/// the way CRuby's `rb_check_realpath` does: each component is
/// `lstat`ed, symlinks are followed (raising `ELOOP` after too many
/// hops), and `..` collapses the resolved prefix *lexically* — so
/// `dir/file/../` resolves to `dir` without an `ENOTDIR`. With
/// `strict_last` false (File.realdirpath) the final component may be
/// absent, unless a slash says that it is a directory; everything else
/// must exist.
///
/// Error spelling follows CRuby: strict-mode ENOENT/ELOOP report the
/// path *as given* (base-joined), in its encoding, under
/// `rb_check_realpath_internal` (CRuby's native realpath(3) path); every
/// other failure reports the bytes of the resolved-so-far prefix under
/// `realpath_rec` (the emulation).
fn check_realpath(
    globals: &Globals,
    given: &RStringInner,
    base: Option<&[u8]>,
    strict_last: bool,
) -> Result<Vec<u8>> {
    use std::collections::VecDeque;
    fn push_front_components(queue: &mut VecDeque<Vec<u8>>, bytes: &[u8]) {
        for c in bytes.split(|&b| b == b'/').rev() {
            if !c.is_empty() {
                queue.push_front(c.to_vec());
            }
        }
    }
    let path = given.as_bytes();
    let raise = |raw: i32, resolved: &[u8]| {
        let err = std::io::Error::from_raw_os_error(raw);
        if strict_last && matches!(raw, libc::ENOENT | libc::ELOOP) {
            // The argument as written, prefixed by the base when one was
            // given and the argument is relative.
            let mut shown = vec![];
            if let Some(base) = base
                && path.first() != Some(&b'/')
            {
                shown.extend_from_slice(base);
                shown.push(b'/');
            }
            shown.extend_from_slice(path);
            MonorubyErr::errno_with_path(
                &globals.store,
                &err,
                "rb_check_realpath_internal",
                (shown.as_slice(), given.encoding()),
            )
        } else {
            MonorubyErr::errno_with_path(
                &globals.store,
                &err,
                "realpath_rec",
                (resolved, crate::value::Encoding::Ascii8),
            )
        }
    };
    if path.is_empty() && strict_last {
        return Err(raise(libc::ENOENT, b""));
    }
    let mut queue: VecDeque<Vec<u8>> = VecDeque::new();
    push_front_components(&mut queue, path);
    if path.first() != Some(&b'/') {
        let abs_base: Vec<u8> = match base {
            Some(b) if b.first() == Some(&b'/') => b.to_vec(),
            Some(b) => {
                let mut cur = cwd_bytes(globals)?;
                cur.push(b'/');
                cur.extend_from_slice(b);
                cur
            }
            None => cwd_bytes(globals)?,
        };
        push_front_components(&mut queue, &abs_base);
    }

    let mut resolved: Vec<u8> = Vec::new();
    let mut links = 0usize;
    while let Some(comp) = queue.pop_front() {
        if comp == b"." {
            continue;
        }
        if comp == b".." {
            while let Some(b) = resolved.pop() {
                if b == b'/' {
                    break;
                }
            }
            continue;
        }
        let prev_len = resolved.len();
        resolved.push(b'/');
        resolved.extend_from_slice(&comp);
        match std::fs::symlink_metadata(bytes_to_pathbuf(&resolved)) {
            Ok(md) if md.file_type().is_symlink() => {
                links += 1;
                if links > 40 {
                    return Err(raise(libc::ELOOP, &resolved));
                }
                let target = std::fs::read_link(bytes_to_pathbuf(&resolved))
                    .map_err(|e| raise(e.raw_os_error().unwrap_or(libc::EIO), &resolved))?;
                let tb = pathbuf_bytes(&target).to_vec();
                resolved.truncate(prev_len);
                if tb.first() == Some(&b'/') {
                    resolved.clear();
                }
                push_front_components(&mut queue, &tb);
            }
            Ok(_) => {}
            Err(e) => {
                let missing_last_ok = !strict_last
                    && queue.is_empty()
                    && path.last() != Some(&b'/')
                    && e.kind() == std::io::ErrorKind::NotFound;
                if !missing_last_ok {
                    return Err(raise(e.raw_os_error().unwrap_or(libc::EIO), &resolved));
                }
            }
        }
    }
    if resolved.is_empty() {
        resolved.push(b'/');
    }
    Ok(resolved)
}

///
/// ### File.open
///
/// - open(path, mode = "r", [NOT SUPPORTED] perm = 0666) -> File
/// - open(path, mode = "r", [NOT SUPPORTED] perm = 0666) {|file| ... } -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/new.html]
/// Translate a CRuby-style flags integer (e.g. `File::WRONLY | File::CREAT`)
/// into the mode string monoruby's open path understands: access mode in
/// the low 2 bits (RDONLY=0/WRONLY=1/RDWR=2) plus the platform's
/// `O_CREAT`/`O_TRUNC`/`O_APPEND` bits — `File::*` mirrors the libc-backed
/// `IO::*` constants, and Linux and Darwin disagree on every one of these.
/// Other flags (EXCL, NONBLOCK, …) pass through silently — `open` handles
/// their effect via mode-string semantics.
pub(super) fn mode_string_from_flags(flags: i64) -> String {
    const O_CREAT: i64 = libc::O_CREAT as i64;
    const O_TRUNC: i64 = libc::O_TRUNC as i64;
    const O_APPEND: i64 = libc::O_APPEND as i64;
    let access = flags & 0b11;
    let create = flags & O_CREAT != 0;
    let trunc = flags & O_TRUNC != 0;
    let append = flags & O_APPEND != 0;
    match access {
        // RDONLY
        0 => "r".to_string(),
        // WRONLY. `WRONLY|CREAT` *without* `TRUNC` has no public mode
        // string; the internal spellings "w-" (write+create) / "-w"
        // (write only) keep it lossless — `IO.write` with an offset
        // depends on the file NOT being truncated.
        1 => {
            if append {
                "a".to_string()
            } else if trunc {
                "w".to_string()
            } else if create {
                "w-".to_string()
            } else {
                "-w".to_string()
            }
        }
        // RDWR
        _ => {
            if append {
                "a+".to_string()
            } else if trunc || create {
                "w+".to_string()
            } else {
                "r+".to_string()
            }
        }
    }
}

/// Keyword parameters accepted by `IO.read`: what it hands on to the
/// open. Their slots start right after the 3 positional parameters; the
/// kw_rest Hash (transcode options and other extras monoruby accepts but
/// does not implement) sits after them.
pub(super) const OPEN_KW: &[&str] = &[
    "flags",
    "mode",
    "perm",
    "encoding",
    "external_encoding",
    "internal_encoding",
    "textmode",
    "binmode",
    "autoclose",
    "path",
    "newline",
    "invalid",
    "undef",
    "replace",
    "fallback",
    "xml",
];

/// Collect the named keywords `kws` (one per [`OPEN_KW`] name) and the
/// kw_rest extras `rest` back into an options Hash so the shared IO
/// option readers (`io_open_opts`, `init_io_encodings`) see keyword and
/// positional-Hash call forms uniformly.
pub(super) fn open_kw_hash(
    vm: &mut Executor,
    globals: &mut Globals,
    kws: &[Option<Value>],
    rest: Option<Value>,
) -> Result<Option<Value>> {
    let mut map = RubyMap::default();
    let mut any = false;
    for (name, v) in OPEN_KW.iter().zip(kws) {
        if let Some(v) = *v {
            map.insert(Value::symbol(IdentId::get_id(name)), v, vm, globals)?;
            any = true;
        }
    }
    if let Some(rest) = rest
        && rest.try_hash_ty().is_some()
    {
        for (k, v) in rest.as_hash().iter() {
            map.insert(k, v, vm, globals)?;
            any = true;
        }
    }
    Ok(if any { Some(Value::hash(map)) } else { None })
}

/// Translate a mode string ("r", "wb+", "wx", …; a ":enc" suffix is
/// ignored here) into open(2) flags + the binmode marker. Unknown or
/// misplaced letters raise CRuby's "invalid access mode" ArgumentError
/// (the 'x' creation guard is only valid with 'w').
pub(super) fn oflags_from_mode_string(mode: &str) -> Result<(i64, bool)> {
    super::io::check_mode_null_byte(mode)?;
    let base = mode.split(':').next().unwrap_or("");
    let invalid = || MonorubyErr::argumenterr(format!("invalid access mode {mode}"));
    let mut it = base.chars();
    let first = it.next();
    let mut oflags: i64 = match first {
        Some('r') => libc::O_RDONLY as i64,
        Some('w') => (libc::O_WRONLY | libc::O_CREAT | libc::O_TRUNC) as i64,
        Some('a') => (libc::O_WRONLY | libc::O_CREAT | libc::O_APPEND) as i64,
        _ => return Err(invalid()),
    };
    let mut binmode = false;
    let mut textmode = false;
    for c in it {
        match c {
            'b' => binmode = true,
            't' => textmode = true,
            '+' => {
                oflags = (oflags & !(libc::O_ACCMODE as i64)) | libc::O_RDWR as i64;
            }
            'x' => {
                if first != Some('w') {
                    return Err(invalid());
                }
                oflags |= libc::O_EXCL as i64;
            }
            _ => return Err(invalid()),
        }
    }
    if binmode && textmode {
        return Err(invalid());
    }
    Ok((oflags, binmode))
}

/// CRuby's `rb_sysopen`: open(2) of `path` (which holds no NUL byte) with
/// `O_CLOEXEC` added to `oflags`; `perm` is for a file it creates.
pub(super) fn sysopen(
    vm: &mut Executor,
    globals: &mut Globals,
    path: (&[u8], crate::value::Encoding),
    oflags: i32,
    perm: u32,
) -> Result<OwnedFd> {
    try_sysopen(vm, globals, path.0, oflags, perm)?
        .map_err(|err| MonorubyErr::errno_with_path(&globals.store, &err, "rb_sysopen", path))
}

/// [`sysopen`], with the failure of open(2) itself apart from an exception
/// that another thread or a signal handler raised in this one meanwhile.
pub(super) fn try_sysopen(
    vm: &mut Executor,
    globals: &mut Globals,
    path: &[u8],
    oflags: i32,
    perm: u32,
) -> Result<std::io::Result<OwnedFd>> {
    let cpath = std::ffi::CString::new(path)
        .map_err(|_| MonorubyErr::argumenterr("path name contains null byte"))?;
    let flags = oflags | libc::O_CLOEXEC;
    // A FIFO's open(2) blocks in the kernel until the peer end appears;
    // opening it with the GVL held would stop every other thread. Detect
    // the FIFO up front and run the blocking open with the GVL released
    // (doc/threads.md §9). A TOCTOU miss here just falls back to
    // the inline open.
    let is_fifo = std::fs::metadata(bytes_to_pathbuf(path))
        .map(|m| std::os::unix::fs::FileTypeExt::is_fifo(&m.file_type()))
        .unwrap_or(false);
    let (fd, err) = if is_fifo {
        let comp = crate::native_pool::run_blocking(
            vm,
            globals,
            crate::native_pool::NativeOp::Open {
                path: cpath,
                flags,
                mode: perm,
            },
        )?;
        (
            comp.ret as i32,
            std::io::Error::from_raw_os_error(comp.errno),
        )
    } else {
        // SAFETY: open(2) with a NUL-terminated path.
        let fd = unsafe { libc::open(cpath.as_ptr(), flags, perm as libc::c_uint) };
        (fd, std::io::Error::last_os_error())
    };
    if fd < 0 {
        return Ok(Err(err));
    }
    // SAFETY: `fd` is a fresh descriptor from open(2), owned by nothing else.
    Ok(Ok(unsafe { OwnedFd::from_raw_fd(fd) }))
}

/// [`sysopen`] for a method that takes a path and reads or writes the file
/// itself.
pub(super) fn open_path(
    vm: &mut Executor,
    globals: &mut Globals,
    path: &FilePath,
    oflags: i32,
) -> Result<File> {
    let (bytes, enc) = path.raw();
    sysopen(vm, globals, (&bytes, enc), oflags, 0o666).map(File::from)
}

/// Read from `file`, opened from `path`, to its end or up to `limit` bytes,
/// onto `buf`.
///
/// What is not a regular file (a FIFO, a terminal) may have nothing to read
/// yet: it is waited for and read with the GVL released, and an interrupt
/// reaches the thread there.
pub(super) fn read_onto(
    vm: &mut Executor,
    globals: &mut Globals,
    file: &mut File,
    path: &FilePath,
    limit: Option<u64>,
    buf: &mut Vec<u8>,
) -> Result<()> {
    use std::io::Read;
    use std::os::fd::AsRawFd;
    let limit = limit.unwrap_or(u64::MAX);
    let fail = |globals: &Globals, err| {
        MonorubyErr::errno_with_path(&globals.store, &err, "io_fread", path)
    };
    let fd = file.as_raw_fd();
    let regular = file.metadata().ok().filter(|m| m.is_file());
    if let Some(regular) = regular {
        // The size is a guess: the file may grow, and one of `/proc` says 0.
        let rest = regular
            .len()
            .saturating_sub(file.stream_position().unwrap_or(0));
        let mut left = limit;
        if rest > 0 {
            // One more byte for the read that finds the end.
            buf.reserve_exact(rest.saturating_add(1).min(limit) as usize);
            while left > 0 && buf.len() < buf.capacity() {
                let spare = buf.spare_capacity_mut();
                let want = left.min(spare.len() as u64) as usize;
                // SAFETY: `want` bytes from the start of `spare` can be
                // written to.
                let n = unsafe { libc::read(fd, spare.as_mut_ptr().cast(), want) };
                match n {
                    0 => return Ok(()),
                    1.. => {
                        // SAFETY: read(2) has filled the next `n` bytes.
                        unsafe { buf.set_len(buf.len() + n as usize) };
                        left -= n as u64;
                    }
                    _ => {
                        let err = std::io::Error::last_os_error();
                        if err.kind() != std::io::ErrorKind::Interrupted {
                            return Err(fail(globals, err));
                        }
                    }
                }
            }
        }
        return match file.take(left).read_to_end(buf) {
            Ok(_) => Ok(()),
            Err(err) => Err(fail(globals, err)),
        };
    }
    let mut chunk = vec![0u8; limit.min(64 * 1024) as usize];
    let mut left = limit;
    while left > 0 {
        crate::scheduler::wait_fd(vm, globals, fd, libc::POLLIN, None)?;
        let want = left.min(chunk.len() as u64) as usize;
        // The wait also ends when a signal handler has run, so the read may
        // still block.
        match crate::scheduler::without_gvl(vm, || file.read(&mut chunk[..want])) {
            Ok(0) => break,
            Ok(n) => {
                buf.extend_from_slice(&chunk[..n]);
                left -= n as u64;
            }
            Err(err) if err.kind() == std::io::ErrorKind::Interrupted => {}
            Err(err) => return Err(fail(globals, err)),
        }
    }
    Ok(())
}

///
/// ### File#initialize
///
/// - initialize(path, mode = "r", perm = 0666, **opts) -> self
/// - initialize(fd, mode = nil, **opts) -> self
///
/// CRuby's `rb_file_initialize`: opens `path` on the receiver, which the
/// allocator left uninitialized. `File.new` and `File.open` are `IO.new`
/// and `IO.open` (builtins/io.rb): they allocate an instance of the class
/// they are called on and dispatch `initialize`, so a subclass's own
/// `initialize` runs and reaches this one through `super` (#2130).
#[monoruby_builtin]
fn file_initialize(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
    arg2: Option<Value>,
    #[kw_rest] kw_rest: Option<Value>,
) -> Result<Value> {
    let self_val = lfp.self_val();
    // `RFILE(io)->fptr` is set by the first `initialize` and stays set
    // after a close.
    if !self_val.as_io_inner().is_uninit() {
        return Err(MonorubyErr::runtimeerr("reinitializing File"));
    }
    vm.with_temp_scope(|vm| file_init(vm, globals, arg0, arg1, arg2, kw_rest, self_val))?;
    Ok(self_val)
}

/// [`file_initialize`]'s work on `obj`, its receiver.
fn file_init(
    vm: &mut Executor,
    globals: &mut Globals,
    arg0: Value,
    arg1: Option<Value>,
    arg2: Option<Value>,
    arg3: Option<Value>,
    mut obj: Value,
) -> Result<()> {
    // The `**opts` Hash stays in its frame slot, so it is rooted across
    // the conversions below (`to_int`, `to_path`, the mode's or `path:`'s
    // `to_str`, `flags:`'s `to_int`) and a FIFO's parked open.
    let kw_hash = arg3.filter(|v| v.try_hash_ty().is_some());
    let kw = kw_hash.map(|h| h.as_hash());
    // A descriptor in place of the path is `IO#initialize`'s business —
    // unless a third positional argument is there: `perm` is File's only,
    // so that form always names a path (`rb_file_initialize`).
    if arg2.is_none()
        && let Some(fd) = arg0.check_to_int(vm, globals)?
    {
        return super::io::io_init_from_fd(vm, globals, obj, fd, arg1, kw);
    }
    // `rb_scan_open_args`: the path is converted first, then the mode and
    // the options are read (`rb_io_extract_modeenc`), then `perm`.
    let path_rs = to_path_rstring(vm, globals, arg0)?;
    let path_bytes = path_rs.as_bytes().to_vec();
    // Read now: `path_rs` may be a fresh String (`to_path`'s); the
    // conversions below run Ruby and a FIFO's open parks the thread,
    // either of which lets a collection free it.
    let path_enc = path_rs.encoding();
    let path = String::from_utf8_lossy(&path_bytes).to_string();
    // `rb_io_extract_modeenc` reads the conversion options before
    // anything is opened, so a bad `invalid:` / `undef:` / `replace:` is
    // reported even for a path that does not exist.
    let ecopts = super::encoding::io_read_ecopts(vm, globals, 0, kw)?;

    // Resolve the open mode into open(2) flags: the positional mode (an
    // Integer of `File::Constants` flags, through `to_int`, or else a
    // String) or the `mode:` keyword — both is an error — and "r" without
    // either. A `flags:` keyword ORs extra bits on top of either form.
    // `mode` (the string form) also drives the encoding suffix parsing in
    // init_io_encodings, so keep a string spelling alongside the flag
    // bits.
    fn parse_mode(
        vm: &mut Executor,
        globals: &mut Globals,
        m: Value,
    ) -> Result<(i64, bool, String)> {
        if m.is_str().is_none()
            && let Some(n) = m.check_to_int(vm, globals)?
        {
            let n = n.num2cint(vm, globals, CInt::Int)?;
            Ok((n, false, mode_string_from_flags(n)))
        } else {
            let s = m.coerce_to_string(vm, globals)?;
            let (f, b) = oflags_from_mode_string(&s)?;
            Ok((f, b, s))
        }
    }
    let pos_mode = arg1.filter(|v| !v.is_nil());
    let mut parsed = match pos_mode {
        Some(m) => Some(parse_mode(vm, globals, m)?),
        None => None,
    };
    if let Some(m) = super::io::kw_opt(vm, globals, &kw, "mode")? {
        if pos_mode.is_some() {
            return Err(MonorubyErr::argumenterr("mode specified twice"));
        }
        parsed = Some(parse_mode(vm, globals, m)?);
    }
    let (mut oflags, mut binmode, mode) =
        parsed.unwrap_or_else(|| (libc::O_RDONLY as i64, false, "r".to_string()));
    if let Some(f) = super::io::kw_opt(vm, globals, &kw, "flags")? {
        oflags |= f.coerce_to_int_i64(vm, globals)?;
    }
    let text_str = mode.split(':').next().is_some_and(|m| m.contains('t'));
    (binmode, _) = super::io::extract_binmode(vm, globals, &kw, binmode, text_str)?;
    let access = (oflags as i32) & libc::O_ACCMODE;
    let readable = access == libc::O_RDONLY || access == libc::O_RDWR;
    let writable = access == libc::O_WRONLY || access == libc::O_RDWR;
    // Creation permissions: the positional argument after the mode or the
    // `perm:` keyword (both is an error), only applied when the open
    // creates the file.
    let pos_perm = arg2.filter(|v| !v.is_nil());
    let kw_perm = super::io::kw_opt(vm, globals, &kw, "perm")?;
    if pos_perm.is_some() && kw_perm.is_some() {
        return Err(MonorubyErr::argumenterr("perm specified twice"));
    }
    // The encodings the mode string and the options name, read before
    // anything is opened: an unknown `external_encoding:` raises without
    // creating or truncating the file, and an unknown name in the mode
    // string is warned about even when the open then fails.
    let (enc_names, _) = super::io::parse_open_encodings(vm, globals, &mode, kw)?;
    // `validate_enc_binmode`, the last thing `rb_io_extract_modeenc` does:
    // a text-mode read of an encoding that is not ASCII-compatible is
    // refused, and so are newline decorators on a binary-mode stream.
    let encs = super::io::resolve_open_encodings(
        globals, enc_names, binmode, readable, readable, writable,
    )?;
    if binmode && super::io::newline_decorator_given(vm, globals, kw)? {
        return Err(MonorubyErr::argumenterr(
            "newline decorator with binary mode",
        ));
    }
    let perm: i64 = match pos_perm.or(kw_perm) {
        Some(p) => p.num2cint(vm, globals, CInt::UInt)?,
        None => 0o666,
    };
    let oflags = oflags as i32;
    let file = File::from(sysopen(
        vm,
        globals,
        (&path_bytes, path_enc),
        oflags,
        perm as u32,
    )?);
    *obj.as_io_inner_mut() = IoInner::file(
        file,
        path,
        Some((path_bytes.clone(), path_enc)),
        readable,
        writable,
    );
    // `rb_io_oflags_fmode`: the open flags a C extension reads back from
    // `fptr->mode` (#2132).
    obj.as_io_inner_mut()
        .set_capi_fmode(fmode_of_oflags(oflags));
    // The options are the `**opts` Hash alone: a positional Hash was
    // rejected above as a mode or a `perm`.
    super::io::init_io_encodings(
        vm,
        globals,
        obj,
        &mode,
        readable,
        encs,
        enc_names.is_some_and(|n| n.bom),
        binmode,
        kw_hash,
        ecopts,
    )
}

/// The `FMODE_*` bits `rb_io_oflags_fmode` derives from open(2) flags
/// beyond the access mode, which the IO keeps for the C API.
fn fmode_of_oflags(oflags: i32) -> i32 {
    const FMODE_APPEND: i32 = 0x40;
    const FMODE_CREATE: i32 = 0x80;
    const FMODE_EXCL: i32 = 0x400;
    const FMODE_TRUNC: i32 = 0x800;
    let mut fmode = 0;
    for (flag, bit) in [
        (libc::O_APPEND, FMODE_APPEND),
        (libc::O_TRUNC, FMODE_TRUNC),
        (libc::O_CREAT, FMODE_CREATE),
        (libc::O_EXCL, FMODE_EXCL),
    ] {
        if oflags & flag != 0 {
            fmode |= bit;
        }
    }
    fmode
}

///
/// ### IO#write
/// - write(*str) -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/write.html]
#[monoruby_builtin]
fn write(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] data: Array,
) -> Result<Value> {
    let mut count = 0i64;
    for s in data.iter() {
        // External-encoding conversion (CRuby's do_writeconv) — shared
        // with IO#write.
        let bytes = super::io::bytes_for_write(vm, globals, lfp.self_val(), *s)?;
        count += bytes.len() as i64;
        let mut done = 0;
        super::io::blocking_io_region(vm, globals, lfp.self_val(), libc::POLLOUT, |_store| {
            lfp.self_val().as_io_inner_mut().write(&bytes, &mut done, _store)
        })?;
    }
    Ok(Value::integer(count))
}

///
/// ### $LOAD_PATH#resolve_feature_path
///
/// - file_name -> [ext: Symbol, path: String]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/length.html]
#[monoruby_builtin]
fn resolve_feature_path(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let file_name = to_raw_path(vm, globals, arg0)?;
    match globals.search_lib(vm, &file_name) {
        Some(path) => {
            let ext = match path.extension().and_then(|s| s.to_str()) {
                // CRuby answers `:so` for a native library whatever the
                // platform calls it (`.bundle` on macOS; monoruby's Rust
                // extensions are `.dylib` there).
                Some(_) if crate::ext::has_native_lib_ext(&path) => Value::symbol_from_str("so"),
                Some(ext) => Value::symbol_from_str(ext),
                _ => {
                    return Err(MonorubyErr::runtimeerr(
                        "resolve_feature_path: Failed to get file extension.",
                    ));
                }
            };
            let path_str = Value::string_from_str(&conv_pathbuf(&path));
            let arr = Value::array2(ext, path_str);
            Ok(arr)
        }
        None => Ok(Value::nil()),
    }
}

///
/// ### File.umask
/// - umask -> Integer
/// - umask(mask) -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/umask.html]
#[monoruby_builtin]
fn umask(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0_: Option<Value>,
) -> Result<Value> {
    if let Some(arg0) = arg0_ {
        let mask = arg0.num2cint(vm, globals, CInt::UInt)? as u32;
        // SAFETY: umask is a POSIX system call that is safe to call.
        let old = unsafe { libc::umask(mask as libc::mode_t) };
        Ok(Value::integer(old as i64))
    } else {
        // Get current umask by setting and restoring
        // SAFETY: umask is a POSIX system call that is safe to call.
        let current = unsafe { libc::umask(0) };
        unsafe { libc::umask(current) };
        Ok(Value::integer(current as i64))
    }
}

///
/// ### File.fnmatch
/// - fnmatch(pattern, path, flags = 0) -> bool
/// - fnmatch?(pattern, path, flags = 0) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/fnmatch.html]
#[monoruby_builtin]
fn fnmatch(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
    arg2_: Option<Value>,
) -> Result<Value> {
    let pattern = arg0.coerce_to_rstring(vm, globals)?;
    let path = to_path_rstring(vm, globals, arg1)?;
    let flags = if let Some(arg2) = arg2_ {
        arg2.num2long(vm, globals)? as u32
    } else {
        0
    };
    // Both read as characters of their compatible encoding
    // (`rb_enc_compatible`); two that have none never match.
    let Some(enc) = pattern.compatible_encoding(&path) else {
        return Ok(Value::bool(false));
    };
    let result = super::fnmatch::fnmatch(pattern.as_bytes(), path.as_bytes(), enc, flags);
    Ok(Value::bool(result))
}

///
/// ### File.absolute_path
/// - absolute_path(file_name, dir_string = nil) -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/absolute_path.html]
#[monoruby_builtin]
fn absolute_path(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1_: Option<Value>,
) -> Result<Value> {
    let rs = to_path_rstring(vm, globals, arg0)?;
    let base = match arg1_ {
        Some(arg1) if !arg1.is_nil() => Some(to_path_keeping(vm, globals, arg1, rs)?),
        _ => None,
    };
    let path = absolute_path_bytes(globals, rs.as_bytes(), base.as_ref().map(|b| b.as_bytes()))?;
    Ok(path_value(&path, rs.encoding()))
}

///
/// ### File.absolute_path?
/// - absolute_path?(file_name) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/absolute_path=3f.html]
#[monoruby_builtin]
fn absolute_path_(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let file_name = to_path_str(vm, globals, arg0)?;
    Ok(Value::bool(file_name.starts_with('/')))
}

///
/// ### File.split
/// - split(pathname) -> [dirname, basename]
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/split.html]
#[monoruby_builtin]
fn file_split(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let rs = to_path_rstring(vm, globals, arg0)?;
    let enc = rs.encoding();
    let dir = dirname_bytes(rs.as_bytes(), 1);
    let base = basename_bytes(rs.as_bytes());
    Ok(Value::array2(path_value(dir, enc), path_value(base, enc)))
}

// Utils

/// A path argument: the path for the system call, and the encoding of the
/// String it was, which an error message that names it takes.
pub(super) struct FilePath {
    path: std::path::PathBuf,
    enc: crate::value::Encoding,
}

impl FilePath {
    /// The path as it was given, for the system call to resolve.
    pub(super) fn new(given: &RStringInner) -> Self {
        FilePath {
            path: bytes_to_pathbuf(given.as_bytes()),
            enc: given.encoding(),
        }
    }

    /// The path without the slashes it ends in, which `Dir.mkdir` and
    /// `Dir.rmdir` take off before the system call (`check_dirname`).
    pub(super) fn without_trailing_slashes(self) -> Self {
        let bytes = pathbuf_bytes(&self.path);
        let len = bytes.iter().rposition(|&b| b != b'/').map_or(0, |i| i + 1);
        FilePath {
            path: bytes_to_pathbuf(&bytes[..len.max(bytes.len().min(1))]),
            enc: self.enc,
        }
    }

    /// The path and its encoding, which `IO#path` and the messages of the
    /// stream opened from it show.
    pub(super) fn raw(&self) -> (Vec<u8>, crate::value::Encoding) {
        (pathbuf_bytes(&self.path).to_vec(), self.enc)
    }

    /// The path as text of monoruby's own.
    pub(super) fn display(&self) -> String {
        self.path.to_string_lossy().into_owned()
    }
}

impl std::ops::Deref for FilePath {
    type Target = std::path::PathBuf;
    fn deref(&self) -> &std::path::PathBuf {
        &self.path
    }
}

impl AsRef<std::path::Path> for FilePath {
    fn as_ref(&self) -> &std::path::Path {
        &self.path
    }
}

impl crate::globals::ErrnoText for FilePath {
    fn push_to(&self, buf: &mut crate::globals::MessageBuf, store: &Store) {
        (pathbuf_bytes(&self.path), self.enc).push_to(buf, store)
    }
}

/// Coerce `val` to a path String, keeping the raw bytes and the encoding
/// tag. Mirrors CRuby's `rb_get_path`: NUL bytes raise ArgumentError and
/// an ASCII-incompatible encoding raises `Encoding::CompatibilityError`.
pub(super) fn to_path_rstring(
    vm: &mut Executor,
    globals: &mut Globals,
    val: Value,
) -> Result<RString> {
    // Check the encoding before the NUL-byte scan: a UTF-16/32 path is a
    // CompatibilityError even though its bytes contain NULs.
    let rs = val.coerce_to_path_rstring_allow_nul(vm, globals)?;
    check_path_encoding(globals, &rs)?;
    if rs.as_bytes().contains(&0) {
        return Err(MonorubyErr::argumenterr("path name contains null byte"));
    }
    Ok(rs)
}

/// [`to_path_rstring`] of a second path argument, with `keep` — the first
/// one's String, which may be a fresh one `to_path` made and nothing else
/// holds — on the temp stack while `val`'s conversion runs Ruby.
fn to_path_keeping(
    vm: &mut Executor,
    globals: &mut Globals,
    val: Value,
    keep: RString,
) -> Result<RString> {
    vm.with_temp_scope(|vm| {
        vm.temp_push(keep.as_val());
        to_path_rstring(vm, globals, val)
    })
}

pub(super) use crate::coerce::check_path_encoding;

/// Build a `PathBuf` from raw path bytes (no UTF-8 requirement on Unix).
pub(super) fn bytes_to_pathbuf(bytes: &[u8]) -> std::path::PathBuf {
    use std::os::unix::ffi::OsStrExt;
    std::path::PathBuf::from(std::ffi::OsStr::from_bytes(bytes))
}

/// The raw bytes of a `Path`.
pub(super) fn pathbuf_bytes(path: &std::path::Path) -> &[u8] {
    use std::os::unix::ffi::OsStrExt;
    path.as_os_str().as_bytes()
}

/// Build a path result String from raw bytes tagged with `enc` — the
/// encoding of the originating path argument, which CRuby's path
/// operations preserve in their results.
pub(super) fn path_value(bytes: &[u8], enc: crate::value::Encoding) -> Value {
    Value::string_from_inner(RStringInner::from_encoding(bytes, enc))
}

/// `Encoding.find("filesystem")` as a monoruby `Encoding`, for the path
/// results CRuby tags with `rb_filesystem_encoding()` rather than with
/// the encoding of the path argument.
pub(super) fn filesystem_encoding(globals: &mut Globals) -> crate::value::Encoding {
    let obj = super::io::enc_default_external_obj(globals);
    super::io::enc_obj_to_enum(globals, obj).unwrap_or(crate::value::Encoding::UTF8)
}

pub(super) fn to_path_str(vm: &mut Executor, globals: &mut Globals, val: Value) -> Result<String> {
    Ok(to_path_rstring(vm, globals, val)?.to_str()?.to_string())
}

/// A [`FilePath`] holding the *raw* bytes of a path argument, with no
/// lexical normalization: what a syscall taking the path exactly as
/// written needs. Unlike `to_path_str` — which renders a non-UTF-8
/// path byte-wise as `\xHH` for display — this hands the bytes to the
/// kernel untouched, the way CRuby's `rb_str_encode_ospath` does.
pub(super) fn to_raw_path(vm: &mut Executor, globals: &mut Globals, val: Value) -> Result<FilePath> {
    Ok(FilePath::new(&*to_path_rstring(vm, globals, val)?))
}

#[cfg(not(windows))]
fn conv_pathbuf(dir: &std::path::Path) -> String {
    dir.to_string_lossy().to_string()
}

#[cfg(windows)]
fn conv_pathbuf(dir: &std::path::PathBuf) -> String {
    dir.to_string_lossy()
        .replace("\\\\?\\", "")
        .replace('\\', "/")
}

///
/// ### File.delete / File.unlink
///
/// - delete(*filename) -> Integer
/// - unlink(*filename) -> Integer
///
/// Deletes the named files, returning the number of names passed as arguments.
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/delete.html]
#[monoruby_builtin]
fn delete(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    #[rest] args: Array,
) -> Result<Value> {
    let mut count = 0i64;
    for arg in args.iter() {
        let path = to_raw_path(vm, globals, *arg)?;
        // `File.delete` / `.chmod` / `.chown` / `.utime` and their `l`
        // forms all run through CRuby's `apply2files`, so that is the
        // tag every one of them reports.
        std::fs::remove_file(&path)
            .map_err(|e| MonorubyErr::errno_with_path(&globals.store, &e, "apply2files", &path))?;
        count += 1;
    }
    Ok(Value::integer(count))
}

///
/// ### File.chmod
///
/// - chmod(mode, *filename) -> Integer
///
/// Changes permission bits on the named files to the bit pattern represented by `mode`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/chmod.html]
#[monoruby_builtin]
fn chmod(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    #[rest] args: Array,
) -> Result<Value> {
    // The mode is required even when no file follows it:
    // `File.chmod(0o600)` is 0, `File.chmod` an ArgumentError.
    if args.is_empty() {
        return Err(MonorubyErr::argumenterr(
            "wrong number of arguments (given 0, expected 1+)",
        ));
    }
    let mode = args[0].coerce_to_int_i64(vm, globals)? as u32;
    let mut count = 0i64;
    for arg in args[1..].iter() {
        let path = to_raw_path(vm, globals, *arg)?;
        use std::os::unix::fs::PermissionsExt;
        std::fs::set_permissions(&path, std::fs::Permissions::from_mode(mode))
            .map_err(|e| MonorubyErr::errno_with_path(&globals.store, &e, "apply2files", &path))?;
        count += 1;
    }
    Ok(Value::integer(count))
}

///
/// ### File.lchmod
///
/// - lchmod(mode, *filename) -> Integer
///
/// `File.chmod` on the link itself rather than on what it points at.
/// glibc's `lchmod` is `fchmodat` with `AT_SYMLINK_NOFOLLOW`, which is
/// what CRuby ends up calling too, so the errno matches on either
/// platform: the Linux kernel refuses a symbolic link with `ENOTSUP`,
/// Darwin honours the flag.
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/lchmod.html]
#[monoruby_builtin]
fn lchmod(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    #[rest] args: Array,
) -> Result<Value> {
    use std::os::unix::ffi::OsStrExt;
    if args.is_empty() {
        return Err(MonorubyErr::argumenterr(
            "wrong number of arguments (given 0, expected 1+)",
        ));
    }
    let mode = args[0].coerce_to_int_i64(vm, globals)? as libc::mode_t;
    let mut count = 0i64;
    for arg in args[1..].iter() {
        let path = to_raw_path(vm, globals, *arg)?;
        let c = std::ffi::CString::new(path.as_os_str().as_bytes())
            .map_err(|_| MonorubyErr::argumenterr("path contains NUL byte"))?;
        // SAFETY: `c` is a valid NUL-terminated string for the call's
        // duration, and `fchmodat` is a POSIX system call.
        let rc =
            unsafe { libc::fchmodat(libc::AT_FDCWD, c.as_ptr(), mode, libc::AT_SYMLINK_NOFOLLOW) };
        if rc != 0 {
            let err = std::io::Error::last_os_error();
            return Err(MonorubyErr::errno_with_path(
                &globals.store,
                &err,
                "apply2files",
                &path,
            ));
        }
        count += 1;
    }
    Ok(Value::integer(count))
}

///
/// ### File.symlink
///
/// - symlink(old, new) -> 0
///
/// Creates a symbolic link called `new` for the existing file `old`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/symlink.html]
#[monoruby_builtin]
fn file_symlink(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
) -> Result<Value> {
    let old = to_raw_path(vm, globals, arg0)?;
    let new = to_raw_path(vm, globals, arg1)?;
    std::os::unix::fs::symlink(&old, &new).map_err(|e| {
        MonorubyErr::errno_with_paths(&globals.store, &e, "rb_file_s_symlink", &old, &new)
    })?;
    Ok(Value::integer(0))
}

///
/// ### File.size
/// - size(path) -> Integer
///
/// Returns the size of the file in bytes.
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/size.html]
#[monoruby_builtin]
fn file_size(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    match size_source(vm, globals, arg0)? {
        SizeSource::Path(path) => {
            let metadata = std::fs::metadata(&path).map_err(|e| {
                MonorubyErr::errno_with_path(&globals.store, &e, "rb_file_s_size", &path)
            })?;
            Ok(Value::integer(metadata.len() as i64))
        }
        SizeSource::Fd(fd) => Ok(Value::integer(fstat_size(fd)?)),
    }
}

enum SizeSource {
    Path(FilePath),
    Fd(i32),
}

/// What a `stat`-answered predicate asks about: CRuby's `rb_stat`
/// converts the argument with `#to_io` first and `fstat`s the IO's
/// descriptor (`GetOpenFile`, so a closed or uninitialized stream raises
/// IOError, #2129), and only otherwise takes it as a path (`#to_path` /
/// `#to_str`). A String goes straight to the path.
fn size_source(vm: &mut Executor, globals: &mut Globals, arg: Value) -> Result<SizeSource> {
    if arg.is_rstring().is_none() {
        let io = if arg.try_rvalue().map(|rv| rv.ty()) == Some(ObjTy::IO) {
            Some(arg)
        } else {
            let to_io = IdentId::get_id("to_io");
            if globals.check_method(arg, to_io).is_some() {
                let io = vm.invoke_method_inner(globals, to_io, arg, &[], None, None)?;
                if io.is_nil() {
                    // `rb_check_convert_type`: nil means "not an IO".
                    None
                } else if io.try_rvalue().map(|rv| rv.ty()) != Some(ObjTy::IO) {
                    return Err(MonorubyErr::typeerr(format!(
                        "can't convert {} to IO ({}#to_io gives {})",
                        arg.get_real_class_name(&globals.store),
                        arg.get_real_class_name(&globals.store),
                        io.get_real_class_name(&globals.store),
                    ))
                    .quoting_both(&globals.store, arg, io));
                } else {
                    Some(io)
                }
            } else {
                None
            }
        };
        if let Some(io) = io {
            return Ok(SizeSource::Fd(io.as_io_inner().fileno()?));
        }
    }
    Ok(SizeSource::Path(to_stat_path(vm, globals, arg)?))
}

/// `fstat(2)` of `fd`, or `stat(2)` of the path: [`size_source`]'s
/// answer as `std::fs::metadata` would give it.
fn source_metadata(src: &SizeSource) -> std::io::Result<std::fs::Metadata> {
    match src {
        SizeSource::Path(path) => std::fs::metadata(path),
        SizeSource::Fd(fd) => {
            use std::os::fd::FromRawFd;
            // SAFETY: the descriptor belongs to a live IO; the `File` is
            // never dropped, so it is not closed here.
            let file = std::mem::ManuallyDrop::new(unsafe { std::fs::File::from_raw_fd(*fd) });
            file.metadata()
        }
    }
}

/// Size of an open descriptor via fstat(2).
fn fstat_size(fd: i32) -> Result<i64> {
    let mut st = std::mem::MaybeUninit::<libc::stat>::uninit();
    // SAFETY: `st` is a properly sized out-buffer for fstat(2).
    let rc = unsafe { libc::fstat(fd, st.as_mut_ptr()) };
    if rc != 0 {
        return Err(MonorubyErr::ioerr("closed stream"));
    }
    // SAFETY: fstat succeeded, so `st` is initialized.
    Ok(unsafe { st.assume_init() }.st_size as i64)
}

///
/// ### File.size?
/// - size?(path) -> Integer | nil
///
/// Returns the size of the file if it exists and has non-zero size, nil otherwise.
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/size=3f.html]
#[monoruby_builtin]
fn file_size_(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let size = match size_source(vm, globals, arg0)? {
        SizeSource::Path(path) => match std::fs::metadata(&path) {
            Ok(metadata) => metadata.len() as i64,
            Err(_) => return Ok(Value::nil()),
        },
        SizeSource::Fd(fd) => match fstat_size(fd) {
            Ok(size) => size,
            Err(_) => return Ok(Value::nil()),
        },
    };
    if size == 0 {
        Ok(Value::nil())
    } else {
        Ok(Value::integer(size))
    }
}

///
/// ### File#size (instance method)
/// - size -> Integer
///
/// Returns the size of the file in bytes.
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/i/size.html]
#[monoruby_builtin]
fn size(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let mut self_ = lfp.self_val();
    let io = self_.as_io_inner_mut();
    // fstat(2) on the open descriptor: works after the path was unlinked
    // and raises IOError (via `fileno`) on a closed stream.
    let fd = io.fileno()?;
    // `rb_file_size`: what is written but still buffered counts (#2664).
    if io.is_writable() {
        io.flush(&globals.store)?;
    }
    Ok(Value::integer(fstat_size(fd)?))
}

///
/// ### File.ftype
/// - ftype(filename) -> String
///
/// Returns one of: `"file"`, `"directory"`, `"characterSpecial"`,
/// `"blockSpecial"`, `"fifo"`, `"link"`, `"socket"`, `"unknown"`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/ftype.html]
#[monoruby_builtin]
fn ftype(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    use std::os::unix::fs::FileTypeExt;
    let path = to_raw_path(vm, globals, arg0)?;
    let metadata = std::fs::symlink_metadata(&path).map_err(|e| {
        MonorubyErr::errno_with_path(&globals.store, &e, "rb_file_s_ftype", &path)
    })?;
    let ft = metadata.file_type();
    let s = if ft.is_file() {
        "file"
    } else if ft.is_dir() {
        "directory"
    } else if ft.is_symlink() {
        "link"
    } else if ft.is_char_device() {
        "characterSpecial"
    } else if ft.is_block_device() {
        "blockSpecial"
    } else if ft.is_fifo() {
        "fifo"
    } else if ft.is_socket() {
        "socket"
    } else {
        "unknown"
    };
    Ok(Value::string_from_str(s))
}

/// Stat the path and return metadata, or return `default` on error.
fn stat_or<T>(
    vm: &mut Executor,
    globals: &mut Globals,
    val: Value,
    default: T,
    f: impl FnOnce(&std::fs::Metadata) -> T,
) -> Result<T> {
    let path = to_raw_path(vm, globals, val)?;
    Ok(match std::fs::metadata(&path) {
        Ok(meta) => f(&meta),
        Err(_) => default,
    })
}

///
/// ### File.owned?
/// - owned?(path) -> bool
///
/// Returns `true` if the file's owner uid matches the effective uid of
/// the calling process.
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/owned=3f.html]
#[monoruby_builtin]
fn owned_(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    use std::os::unix::fs::MetadataExt;
    // SAFETY: geteuid is a POSIX system call that is safe to call.
    let euid = unsafe { libc::geteuid() };
    let b = stat_or(vm, globals, arg0, false, |m| m.uid() == euid)?;
    Ok(Value::bool(b))
}

/// `test(?O, file)`: the file's owner is the *real* uid of the process
/// (CRuby's `rb_file_rowned_p`, which no method of `File` reaches).
#[monoruby_builtin]
fn rowned_(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    use std::os::unix::fs::MetadataExt;
    // SAFETY: getuid cannot fail and touches no memory.
    let uid = unsafe { libc::getuid() };
    let b = stat_or(vm, globals, arg0, false, |m| m.uid() == uid)?;
    Ok(Value::bool(b))
}

/// `test(?M, file)`, `test(?A, file)` and `test(?C, file)`: the time
/// `File.mtime` / `atime` / `ctime` answer, but an error names
/// `rb_f_test`, as CRuby's does.
#[monoruby_builtin]
fn test_time(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    file: Value,
    which: i64,
) -> Result<Value> {
    use std::os::unix::fs::MetadataExt;
    let path = to_raw_path(vm, globals, file)?;
    let m = std::fs::metadata(&path)
        .map_err(|e| MonorubyErr::errno_with_path(&globals.store, &e, "rb_f_test", &path))?;
    let (secs, nsec) = match which as u8 {
        b'M' => (m.mtime(), m.mtime_nsec()),
        b'A' => (m.atime(), m.atime_nsec()),
        _ => (m.ctime(), m.ctime_nsec()),
    };
    let t =
        std::time::UNIX_EPOCH + std::time::Duration::new(secs.max(0) as u64, nsec.max(0) as u32);
    system_time_to_value(t)
}

///
/// ### File.grpowned?
/// - grpowned?(path) -> bool
///
/// Returns `true` if the file's group is one of the calling process's:
/// its real or effective group, or one of its supplementary groups.
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/grpowned=3f.html]
#[monoruby_builtin]
fn grpowned_(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    use std::os::unix::fs::MetadataExt;
    let b = stat_or(vm, globals, arg0, false, |m| group_member(m.gid()))?;
    Ok(Value::bool(b))
}

/// Whether the process is a member of the group `gid`: its real group,
/// its effective group, or one of the supplementary groups of
/// getgroups(2). CRuby's `rb_group_member`.
fn group_member(gid: libc::gid_t) -> bool {
    // SAFETY: getgid / getegid never fail and touch no memory.
    if unsafe { libc::getgid() == gid || libc::getegid() == gid } {
        return true;
    }
    super::process::supplementary_groups().is_ok_and(|groups| groups.contains(&gid))
}

/// `File.__group_member?(gid)`: [`group_member`] for `File::Stat`'s
/// predicates (`builtins/file_stat.rb`), which have a gid and no path.
#[monoruby_builtin]
fn group_member_(
    _: &mut Executor,
    _: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    gid: i64,
) -> Result<Value> {
    Ok(Value::bool(group_member(gid as libc::gid_t)))
}

const S_ISUID: u32 = 0o4000;
const S_ISGID: u32 = 0o2000;
const S_ISVTX: u32 = 0o1000;

///
/// ### File.setuid?
/// - setuid?(path) -> bool
///
/// Returns `true` if the file has the set-user-id bit set.
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/setuid=3f.html]
#[monoruby_builtin]
fn setuid_(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    use std::os::unix::fs::MetadataExt;
    let b = stat_or(vm, globals, arg0, false, |m| m.mode() & S_ISUID != 0)?;
    Ok(Value::bool(b))
}

///
/// ### File.setgid?
/// - setgid?(path) -> bool
///
/// Returns `true` if the file has the set-group-id bit set.
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/setgid=3f.html]
#[monoruby_builtin]
fn setgid_(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    use std::os::unix::fs::MetadataExt;
    let b = stat_or(vm, globals, arg0, false, |m| m.mode() & S_ISGID != 0)?;
    Ok(Value::bool(b))
}

///
/// ### File.sticky?
/// - sticky?(path) -> bool
///
/// Returns `true` if the file has the sticky bit set.
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/sticky=3f.html]
#[monoruby_builtin]
fn sticky_(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    use std::os::unix::fs::MetadataExt;
    let b = stat_or(vm, globals, arg0, false, |m| m.mode() & S_ISVTX != 0)?;
    Ok(Value::bool(b))
}

///
/// ### File.world_readable?
/// - world_readable?(path) -> Integer | nil
///
/// Returns the file's permission bits if the file is world-readable,
/// `nil` otherwise.
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/world_readable=3f.html]
#[monoruby_builtin]
fn world_readable_(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    use std::os::unix::fs::MetadataExt;
    let opt = stat_or(vm, globals, arg0, None, |m| {
        if m.mode() & 0o004 != 0 {
            Some((m.mode() & 0o777) as i64)
        } else {
            None
        }
    })?;
    Ok(opt.map(Value::integer).unwrap_or_else(Value::nil))
}

///
/// ### File.world_writable?
/// - world_writable?(path) -> Integer | nil
///
/// Returns the file's permission bits if the file is world-writable,
/// `nil` otherwise.
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/world_writable=3f.html]
#[monoruby_builtin]
fn world_writable_(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    use std::os::unix::fs::MetadataExt;
    let opt = stat_or(vm, globals, arg0, None, |m| {
        if m.mode() & 0o002 != 0 {
            Some((m.mode() & 0o777) as i64)
        } else {
            None
        }
    })?;
    Ok(opt.map(Value::integer).unwrap_or_else(Value::nil))
}

///
/// ### File.socket?
/// - socket?(path) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/socket=3f.html]
#[monoruby_builtin]
fn socket_(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    use std::os::unix::fs::FileTypeExt;
    let b = stat_or(vm, globals, arg0, false, |m| m.file_type().is_socket())?;
    Ok(Value::bool(b))
}

///
/// ### File.chardev?
/// - chardev?(path) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/chardev=3f.html]
#[monoruby_builtin]
fn chardev_(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    use std::os::unix::fs::FileTypeExt;
    let b = stat_or(vm, globals, arg0, false, |m| {
        m.file_type().is_char_device()
    })?;
    Ok(Value::bool(b))
}

///
/// ### File.blockdev?
/// - blockdev?(path) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/blockdev=3f.html]
#[monoruby_builtin]
fn blockdev_(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    use std::os::unix::fs::FileTypeExt;
    let b = stat_or(vm, globals, arg0, false, |m| {
        m.file_type().is_block_device()
    })?;
    Ok(Value::bool(b))
}

///
/// ### File.pipe?
/// - pipe?(path) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/pipe=3f.html]
#[monoruby_builtin]
fn pipe_(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    use std::os::unix::fs::FileTypeExt;
    let b = stat_or(vm, globals, arg0, false, |m| m.file_type().is_fifo())?;
    Ok(Value::bool(b))
}

///
/// ### File.readlink
/// - readlink(path) -> String
///
/// Returns the target of the symbolic link `path`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/readlink.html]
#[monoruby_builtin]
fn file_readlink(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let path = to_raw_path(vm, globals, arg0)?;
    let target = std::fs::read_link(&path).map_err(|e| {
        MonorubyErr::errno_with_path(&globals.store, &e, "rb_readlink", &path)
    })?;
    // CRuby's `rb_readlink` hands the raw link target to
    // `rb_enc_str_new(..., rb_filesystem_encoding())`: a plain
    // associate, so the result carries the filesystem encoding even
    // when the bytes are not valid in it (no ASCII-8BIT fallback).
    let enc = filesystem_encoding(globals);
    Ok(path_value(pathbuf_bytes(&target), enc))
}

///
/// ### File.link
/// - link(old, new) -> 0
///
/// Creates a hard link `new` pointing to the existing file `old`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/link.html]
#[monoruby_builtin]
fn file_link(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
) -> Result<Value> {
    let old = to_raw_path(vm, globals, arg0)?;
    let new = to_raw_path(vm, globals, arg1)?;
    std::fs::hard_link(&old, &new).map_err(|e| {
        MonorubyErr::errno_with_paths(&globals.store, &e, "rb_file_s_link", &old, &new)
    })?;
    Ok(Value::integer(0))
}

///
/// ### File.rename
/// - rename(from, to) -> 0
///
/// Renames the file `from` to `to`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/rename.html]
#[monoruby_builtin]
fn file_rename(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
) -> Result<Value> {
    let from = to_raw_path(vm, globals, arg0)?;
    let to = to_raw_path(vm, globals, arg1)?;
    std::fs::rename(&from, &to).map_err(|e| {
        MonorubyErr::errno_with_paths(&globals.store, &e, "rb_file_s_rename", &from, &to)
    })?;
    Ok(Value::integer(0))
}

///
/// ### File.truncate
/// - truncate(path, length) -> 0
///
/// Truncates the file `path` to be at most `length` bytes.
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/truncate.html]
#[monoruby_builtin]
fn file_truncate(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
) -> Result<Value> {
    let path = to_raw_path(vm, globals, arg0)?;
    let length = arg1.num2long(vm, globals)?;
    if length < 0 {
        // CRuby surfaces the truncate(2) failure: Errno::EINVAL.
        let err = std::io::Error::from_raw_os_error(libc::EINVAL);
        return Err(MonorubyErr::errno_with_path(
            &globals.store,
            &err,
            "rb_file_s_truncate",
            &path,
        ));
    }
    let file = std::fs::OpenOptions::new()
        .write(true)
        .open(&path)
        .map_err(|e| {
            // CRuby truncates by path, so the open that stands in for
            // it here reports the call's own tag, not the one a
            // `File.open` would.
            MonorubyErr::errno_with_path(&globals.store, &e, "rb_file_s_truncate", &path)
        })?;
    file.set_len(length as u64).map_err(|e| {
        MonorubyErr::errno_with_path(&globals.store, &e, "rb_file_s_truncate", &path)
    })?;
    Ok(Value::integer(0))
}

///
/// ### File#truncate (instance method)
/// - truncate(length) -> 0
///
/// Truncates the open file to at most `length` bytes via `ftruncate(2)` on the
/// underlying descriptor (so it works even after the path was unlinked, and
/// does not disturb the read/write offset).
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/i/truncate.html]
#[monoruby_builtin]
fn file_truncate_instance(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    length: i64,
) -> Result<Value> {
    lfp.self_val().as_io_inner().ensure_writable()?;
    if length < 0 {
        // CRuby surfaces the ftruncate(2) failure: Errno::EINVAL.
        let err = std::io::Error::from_raw_os_error(libc::EINVAL);
        return Err(MonorubyErr::errno_with_msg(&globals.store, &err, "ftruncate"));
    }
    // `rb_io_flush_raw`: what was written before belongs to what is cut,
    // and the next write goes to where the program has read to.
    let mut self_ = lfp.self_val();
    self_.as_io_inner_mut().flush(&globals.store)?;
    self_.as_io_inner_mut().give_back_read_ahead();
    let fd = lfp.self_val().as_io_inner().fileno()?;
    // SAFETY: `fd` is this File's open descriptor; `ftruncate` only resizes it.
    let rc = unsafe { libc::ftruncate(fd, length as libc::off_t) };
    if rc != 0 {
        let err = std::io::Error::last_os_error();
        return Err(MonorubyErr::errno_with_msg(&globals.store, &err, "ftruncate"));
    }
    Ok(Value::integer(0))
}

/// Convert `val` (a Time, Integer, or Float) to a `libc::timeval`.
fn value_to_timeval(
    vm: &mut Executor,
    globals: &mut Globals,
    val: Value,
) -> Result<libc::timeval> {
    // CRuby: a nil time means "now" (`File.utime(nil, nil, path)`).
    if val.is_nil() {
        let mut tv = libc::timeval {
            tv_sec: 0,
            tv_usec: 0,
        };
        // SAFETY: plain gettimeofday(2) into a valid out-buffer.
        unsafe { libc::gettimeofday(&mut tv, std::ptr::null_mut()) };
        return Ok(tv);
    }
    if let Some(rv) = val.try_rvalue()
        && rv.ty() == ObjTy::TIME
    {
        let to_f = IdentId::TO_F;
        let f = vm.invoke_method_inner(globals, to_f, val, &[], None, None)?;
        if let Some(f) = f.try_float() {
            let secs = f.floor() as i64;
            let usec = ((f - f.floor()) * 1_000_000.0) as i64;
            return Ok(libc::timeval {
                tv_sec: secs,
                // `timeval.tv_usec` is `i64` on glibc but `i32` on macOS;
                // cast through the platform's `suseconds_t` alias.
                tv_usec: usec as libc::suseconds_t,
            });
        }
    }
    if let Some(f) = val.try_float() {
        let secs = f.floor() as i64;
        let usec = ((f - f.floor()) * 1_000_000.0) as i64;
        return Ok(libc::timeval {
            tv_sec: secs,
            tv_usec: usec as libc::suseconds_t,
        });
    }
    let secs = val.coerce_to_int_i64(vm, globals)?;
    Ok(libc::timeval {
        tv_sec: secs,
        tv_usec: 0,
    })
}

fn utime_impl(
    vm: &mut Executor,
    globals: &mut Globals,
    arg0: Value,
    follow_symlinks: bool,
) -> Result<Value> {
    use std::os::unix::ffi::OsStrExt;
    let args = arg0.as_array();
    if args.len() < 2 {
        return Err(MonorubyErr::argumenterr(format!(
            "wrong number of arguments (given {}, expected 2+)",
            args.len()
        )));
    }
    let atime = value_to_timeval(vm, globals, args[0])?;
    let mtime = value_to_timeval(vm, globals, args[1])?;
    let times = [atime, mtime];
    let mut count = 0i64;
    for arg in args[2..].iter() {
        let path = to_raw_path(vm, globals, *arg)?;
            let c = std::ffi::CString::new(path.as_os_str().as_bytes())
            .map_err(|_| MonorubyErr::argumenterr("path contains NUL byte"))?;
        // SAFETY: `c` and `times` are valid pointers for the duration of
        // the call. `utimes`/`lutimes` are POSIX system calls.
        let rc = unsafe {
            if follow_symlinks {
                libc::utimes(c.as_ptr(), times.as_ptr())
            } else {
                libc::lutimes(c.as_ptr(), times.as_ptr())
            }
        };
        if rc != 0 {
            let err = std::io::Error::last_os_error();
            return Err(MonorubyErr::errno_with_path(
                &globals.store,
                &err,
                "apply2files",
                &path,
            ));
        }
        count += 1;
    }
    Ok(Value::integer(count))
}

///
/// ### File.utime
/// - utime(atime, mtime, *path) -> Integer
///
/// Sets the access and modification times of each `path`. `atime` and
/// `mtime` may be `Time`, `Integer`, or `Float`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/utime.html]
#[monoruby_builtin]
fn utime(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    utime_impl(vm, globals, rest.as_val(), true)
}

///
/// ### File.lutime
/// - lutime(atime, mtime, *path) -> Integer
///
/// Same as `File.utime` but does not follow symlinks (uses `lutimes(2)`).
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/lutime.html]
#[monoruby_builtin]
fn lutime(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    utime_impl(vm, globals, rest.as_val(), false)
}

fn chown_impl(
    vm: &mut Executor,
    globals: &mut Globals,
    arg0: Value,
    follow_symlinks: bool,
) -> Result<Value> {
    use std::os::unix::ffi::OsStrExt;
    let args = arg0.as_array();
    if args.len() < 2 {
        return Err(MonorubyErr::argumenterr(format!(
            "wrong number of arguments (given {}, expected 2+)",
            args.len()
        )));
    }
    let uid = if args[0].is_nil() {
        u32::MAX
    } else {
        args[0].coerce_to_int_i64(vm, globals)? as u32
    };
    let gid = if args[1].is_nil() {
        u32::MAX
    } else {
        args[1].coerce_to_int_i64(vm, globals)? as u32
    };
    let mut count = 0i64;
    for arg in args[2..].iter() {
        let path = to_raw_path(vm, globals, *arg)?;
            let c = std::ffi::CString::new(path.as_os_str().as_bytes())
            .map_err(|_| MonorubyErr::argumenterr("path contains NUL byte"))?;
        // SAFETY: `c` is a valid pointer. `chown`/`lchown` are POSIX system
        // calls. uid_t::MAX is the documented sentinel for "leave unchanged".
        let rc = unsafe {
            if follow_symlinks {
                libc::chown(c.as_ptr(), uid, gid)
            } else {
                libc::lchown(c.as_ptr(), uid, gid)
            }
        };
        if rc != 0 {
            let err = std::io::Error::last_os_error();
            return Err(MonorubyErr::errno_with_path(
                &globals.store,
                &err,
                "apply2files",
                &path,
            ));
        }
        count += 1;
    }
    Ok(Value::integer(count))
}

///
/// ### File.chown
/// - chown(uid, gid, *path) -> Integer
///
/// Changes the owner uid and group gid of each `path`. Pass `nil` to leave
/// either component unchanged. Returns the number of paths processed.
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/chown.html]
#[monoruby_builtin]
fn file_chown(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    chown_impl(vm, globals, rest.as_val(), true)
}

///
/// ### File.lchown
/// - lchown(uid, gid, *path) -> Integer
///
/// Same as `File.chown` but operates on symbolic links themselves rather
/// than their targets (uses `lchown(2)`).
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/lchown.html]
#[monoruby_builtin]
fn file_lchown(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    chown_impl(vm, globals, rest.as_val(), false)
}

///
/// ### File.mkfifo
/// - mkfifo(path, mode = 0o666) -> 0
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/mkfifo.html]
#[monoruby_builtin]
fn file_mkfifo(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1_: Option<Value>,
) -> Result<Value> {
    use std::os::unix::ffi::OsStrExt;
    let path = to_raw_path(vm, globals, arg0)?;
    let mode = if let Some(arg1) = arg1_ {
        arg1.coerce_to_int_i64(vm, globals)? as libc::mode_t
    } else {
        0o666
    };
    let c = std::ffi::CString::new(path.as_os_str().as_bytes())
        .map_err(|_| MonorubyErr::argumenterr("path contains NUL byte"))?;
    // SAFETY: `c` is a valid pointer. `mkfifo` is a POSIX system call.
    let rc = unsafe { libc::mkfifo(c.as_ptr(), mode) };
    if rc != 0 {
        let err = std::io::Error::last_os_error();
        return Err(MonorubyErr::errno_with_path(
            &globals.store,
            &err,
            "rb_file_s_mkfifo",
            &path,
        ));
    }
    Ok(Value::integer(0))
}

/// The local Ruby Time for a `SystemTime`. Errors propagate as Ruby
/// exceptions.
fn system_time_to_value(t: std::time::SystemTime) -> Result<Value> {
    let (secs, nsec) = system_time_parts(t);
    // To the nanosecond, as the stat(2) fields are (`File.mtime(path) ==
    // File.stat(path).mtime`).
    time_from_secs_nsec(secs, nsec)
}

/// *t* as seconds since the epoch and nanoseconds (`0..1_000_000_000`).
fn system_time_parts(t: std::time::SystemTime) -> (i64, i64) {
    match t.duration_since(std::time::UNIX_EPOCH) {
        Ok(d) => (d.as_secs() as i64, d.subsec_nanos() as i64),
        Err(e) => {
            let d = e.duration();
            let (secs, nsec) = (-(d.as_secs() as i64), d.subsec_nanos() as i64);
            if nsec == 0 {
                (secs, 0)
            } else {
                (secs - 1, 1_000_000_000 - nsec)
            }
        }
    }
}

fn file_time_attr(
    vm: &mut Executor,
    globals: &mut Globals,
    arg0: Value,
    func: &str,
    f: impl FnOnce(&std::fs::Metadata) -> std::io::Result<std::time::SystemTime>,
) -> Result<Value> {
    let path = to_raw_path(vm, globals, arg0)?;
    let metadata = std::fs::metadata(&path)
        .map_err(|e| MonorubyErr::errno_with_path(&globals.store, &e, func, &path))?;
    let t =
        f(&metadata).map_err(|e| MonorubyErr::errno_with_path(&globals.store, &e, func, &path))?;
    system_time_to_value(t)
}

///
/// ### File.atime
/// - atime(path) -> Time
///
/// Returns the last access time of `path`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/atime.html]
#[monoruby_builtin]
fn file_atime(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    file_time_attr(vm, globals, arg0, "rb_file_s_atime", |m| m.accessed())
}

///
/// ### File.mtime
/// - mtime(path) -> Time
///
/// Returns the last modification time of `path`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/mtime.html]
#[monoruby_builtin]
fn file_mtime(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    file_time_attr(vm, globals, arg0, "rb_file_s_mtime", |m| m.modified())
}

///
/// ### File.ctime
/// - ctime(path) -> Time
///
/// Returns the inode-change time (`st_ctime`) of `path`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/ctime.html]
#[monoruby_builtin]
fn file_ctime(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    use std::os::unix::fs::MetadataExt;
    let path = to_raw_path(vm, globals, arg0)?;
    let metadata = std::fs::metadata(&path).map_err(|e| {
        MonorubyErr::errno_with_path(&globals.store, &e, "rb_file_s_ctime", &path)
    })?;
    let secs = metadata.ctime();
    let nsec = metadata.ctime_nsec();
    let t = std::time::UNIX_EPOCH
        + std::time::Duration::new(secs.max(0) as u64, (nsec.max(0)) as u32);
    system_time_to_value(t)
}

///
/// ### File.birthtime
/// - birthtime(path) -> Time
///
/// Returns the inode birth time of `path`. Raises `NotImplementedError`
/// when the filesystem does not record it.
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/birthtime.html]
#[monoruby_builtin]
fn file_birthtime(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let path = to_raw_path(vm, globals, arg0)?;
    let metadata = std::fs::metadata(&path).map_err(|e| {
        MonorubyErr::errno_with_path(&globals.store, &e, "rb_file_s_birthtime", &path)
    })?;
    match metadata.created() {
        Ok(t) => system_time_to_value(t),
        // A filesystem that does not record the birth time (statx btime
        // unsupported) raises NotImplementedError, like CRuby.
        Err(e) if e.kind() == std::io::ErrorKind::Unsupported => {
            Err(MonorubyErr::not_implemented_err(
                &globals.store,
                "birthtime is unimplemented on this filesystem",
            ))
        }
        Err(e) => Err(MonorubyErr::errno_with_path(
            &globals.store,
            &e,
            "rb_file_s_birthtime",
            &path,
        )),
    }
}

/// The local `Time` for a (seconds, nanoseconds) pair: what
/// `Time.at(secs, nsec, :nanosecond)` answers, built without sending
/// `Time.at` (see `time::time_nano_new`), as CRuby's stat code builds it
/// with `rb_time_nano_new`.
fn time_from_secs_nsec(secs: i64, nsec: i64) -> Result<Value> {
    crate::builtins::time::time_nano_new(secs, nsec)
}

/// Populate a `File::Stat` instance's ivars from a `std::fs::Metadata`
/// (which wraps a `struct stat`). The Ruby accessors in
/// `builtins/file_stat.rb` read these fields.
///
/// This must not run Ruby: `build_stat` and `file_instance_stat` hold the
/// `File::Stat` they have just made only in a local until they return it,
/// so a collection here would free it. It used to send `Time.at` for each
/// timestamp, and with `Time.at` redefined in Ruby (ActiveSupport's
/// `at_with_coercion`) a collection inside it freed the object.
fn fill_stat_ivars(
    globals: &mut Globals,
    mut obj: Value,
    metadata: &std::fs::Metadata,
) -> Result<()> {
    use std::os::unix::fs::MetadataExt;
    let pairs: &[(&str, i64)] = &[
        ("/__dev", metadata.dev() as i64),
        ("/__ino", metadata.ino() as i64),
        ("/__mode", metadata.mode() as i64),
        ("/__nlink", metadata.nlink() as i64),
        ("/__uid", metadata.uid() as i64),
        ("/__gid", metadata.gid() as i64),
        ("/__rdev", metadata.rdev() as i64),
        ("/__size", metadata.size() as i64),
        ("/__blksize", metadata.blksize() as i64),
        ("/__blocks", metadata.blocks() as i64),
    ];
    for (name, val) in pairs {
        obj.set_instance_var(&mut globals.store, name, Value::integer(*val))?;
    }
    for (name, secs, nsec) in [
        ("/__atime", metadata.atime(), metadata.atime_nsec()),
        ("/__mtime", metadata.mtime(), metadata.mtime_nsec()),
        ("/__ctime", metadata.ctime(), metadata.ctime_nsec()),
    ] {
        let time = time_from_secs_nsec(secs, nsec)?;
        obj.set_instance_var(&mut globals.store, name, time)?;
    }
    // The birth time, when the file system records one (`statx(2)`'s
    // `stx_btime`, which `Metadata::created` reads): kept as seconds and
    // nanoseconds, and made a Time only if `#birthtime` asks. Left unset
    // otherwise, for `#birthtime` to raise NotImplementedError as CRuby's
    // `statx_birthtime` does.
    if let Ok(t) = metadata.created() {
        let (sec, nsec) = system_time_parts(t);
        obj.set_instance_var(&mut globals.store, "/__btime_sec", Value::integer(sec))?;
        obj.set_instance_var(&mut globals.store, "/__btime_nsec", Value::integer(nsec))?;
    }
    Ok(())
}

/// Build a fresh `File::Stat` object for `path`. When `follow` is
/// true, symlinks are dereferenced (stat(2)); otherwise the link
/// itself is described (lstat(2)).
fn build_stat(
    vm: &mut Executor,
    globals: &mut Globals,
    path_val: Value,
    follow: bool,
) -> Result<Value> {
    let path = to_raw_path(vm, globals, path_val)?;
    let metadata = if follow {
        std::fs::metadata(&path)
    } else {
        std::fs::symlink_metadata(&path)
    }
    .map_err(|e| {
        // `lstat` describes the link, and says so in the message.
        let tag = if follow {
            "rb_file_s_stat"
        } else {
            "rb_file_s_lstat"
        };
        MonorubyErr::errno_with_path(&globals.store, &e, tag, &path)
    })?;
    let stat_class = vm
        .get_qualified_constant(globals, OBJECT_CLASS, &["File", "Stat"])?
        .as_class();
    let obj = Value::object(stat_class.id());
    fill_stat_ivars(globals, obj, &metadata)?;
    Ok(obj)
}

///
/// ### File.stat
/// - stat(path) -> File::Stat
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/stat.html]
#[monoruby_builtin]
fn file_stat(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    build_stat(vm, globals, arg0, true)
}

///
/// ### File.lstat
/// - lstat(path) -> File::Stat
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/lstat.html]
#[monoruby_builtin]
fn file_lstat(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    build_stat(vm, globals, arg0, false)
}

///
/// ### IO#stat / File#stat
/// - stat -> File::Stat
///
/// Instance method: fstat(2) on the open descriptor — works for pipes
/// and after the path was unlinked, and raises IOError on a closed
/// stream (via `fileno`).
///
/// [https://docs.ruby-lang.org/ja/latest/method/IO/i/stat.html]
#[monoruby_builtin]
fn file_instance_stat(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let fd = lfp.self_val().as_io_inner().fileno()?;
    // Borrow the fd as a std File without taking ownership (ManuallyDrop:
    // no close on drop) just to read its metadata.
    use std::os::fd::FromRawFd;
    // SAFETY: `fd` is this IO's live descriptor; the ManuallyDrop wrapper
    // guarantees we never close it here.
    let borrowed = std::mem::ManuallyDrop::new(unsafe { std::fs::File::from_raw_fd(fd) });
    let metadata = borrowed
        .metadata()
        .map_err(|e| MonorubyErr::errno_with_msg(&globals.store, &e, "fstat"))?;
    let stat_class = vm
        .get_qualified_constant(globals, OBJECT_CLASS, &["File", "Stat"])?
        .as_class();
    let obj = Value::object(stat_class.id());
    fill_stat_ivars(globals, obj, &metadata)?;
    Ok(obj)
}

///
/// ### File#lstat
/// - lstat -> File::Stat
///
/// Instance method: like `#stat`, but does not follow the symlink the
/// File was opened through (lstat(2) on the original path).
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/i/lstat.html]
#[monoruby_builtin]
fn file_instance_lstat(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    // `rb_file_lstat` goes through `GetOpenFile`: a closed or
    // never-initialized File has no stream to ask.
    let io = lfp.self_val();
    if io.as_io_inner().is_closed() {
        return Err(io.as_io_inner().closed_error());
    }
    let path = match lfp.self_val().as_io_inner().path() {
        Some(p) => Value::string(p),
        None => {
            return Err(MonorubyErr::runtimeerr(
                "File#lstat: no path for this stream",
            ));
        }
    };
    build_stat(vm, globals, path, false)
}

///
/// ### File::Stat.new
/// - new(path) -> File::Stat
///
/// [https://docs.ruby-lang.org/ja/latest/method/File=3a=3aStat/s/new.html]
#[monoruby_builtin]
fn stat_initialize(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let path = to_raw_path(vm, globals, arg0)?;
    let metadata = std::fs::metadata(&path)
        .map_err(|e| MonorubyErr::errno_with_path(&globals.store, &e, "rb_stat_init", &path))?;
    fill_stat_ivars(globals, lfp.self_val(), &metadata)?;
    Ok(Value::nil())
}

/// The hidden instance variables a `File::Stat` keeps its `struct stat`
/// in ([`fill_stat_ivars`]).
const STAT_FIELDS: [&str; 15] = [
    "/__dev",
    "/__ino",
    "/__mode",
    "/__nlink",
    "/__uid",
    "/__gid",
    "/__rdev",
    "/__size",
    "/__blksize",
    "/__blocks",
    "/__atime",
    "/__mtime",
    "/__ctime",
    "/__btime_sec",
    "/__btime_nsec",
];

///
/// ### File::Stat#initialize_copy
///
/// - initialize_copy(orig) -> self
///
/// CRuby's `rb_stat_init_copy`: after `rb_obj_init_copy`'s checks (the
/// receiver itself, a frozen receiver, another class), the receiver's
/// `struct stat` becomes *orig*'s, an uninitialized one included. `dup`
/// and `clone` do not come here while the hooks are the builtin ones:
/// their shallow copy has the fields already
/// (`Store::add_replacing_initialize_copy`).
#[monoruby_builtin]
fn stat_initialize_copy(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    orig: Value,
) -> Result<Value> {
    let self_ = lfp.self_val();
    if self_.id() == orig.id() {
        return Ok(self_);
    }
    if self_.is_frozen() {
        // `rb_error_frozen_object` shows the receiver by its `inspect`,
        // which is Ruby here (`builtins/file_stat.rb`).
        let shown = super::encoding::rb_inspect(vm, globals, self_)?;
        return Err(MonorubyErr::cant_modify_frozen_shown(
            &globals.store,
            self_,
            &String::from_utf8_lossy(shown.as_rstring_inner().as_bytes()),
        ));
    }
    if self_.ty() != orig.ty() || self_.real_class(globals).id() != orig.real_class(globals).id() {
        return Err(MonorubyErr::typeerr(
            "initialize_copy should take same class object",
        ));
    }
    for name in STAT_FIELDS {
        let name = IdentId::get_id(name);
        // A field *orig* lacks (all of them when it is uninitialized, the
        // birth time on a file system that records none) reads as `nil`
        // in the Ruby half, set or not.
        let val = globals.store.get_ivar(orig, name).unwrap_or_default();
        if !val.is_nil() || globals.store.get_ivar(self_, name).is_some() {
            globals.store.set_ivar(self_, name, val)?;
        }
    }
    Ok(self_)
}

///
/// ### File.identical?
/// - identical?(file1, file2) -> bool
///
/// Returns `true` if both paths refer to the same file (matching device and
/// inode numbers).
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/identical=3f.html]
#[monoruby_builtin]
fn identical_(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
) -> Result<Value> {
    use std::os::unix::fs::MetadataExt;
    // `rb_stat` of each, in turn (#2129).
    let src1 = size_source(vm, globals, arg0)?;
    let m1 = match source_metadata(&src1) {
        Ok(m) => m,
        Err(_) => return Ok(Value::bool(false)),
    };
    let src2 = size_source(vm, globals, arg1)?;
    let m2 = match source_metadata(&src2) {
        Ok(m) => m,
        Err(_) => return Ok(Value::bool(false)),
    };
    Ok(Value::bool(m1.dev() == m2.dev() && m1.ino() == m2.ino()))
}

///
/// ### File.realdirpath
/// - realdirpath(pathname, basedir = nil) -> String
///
/// Like `File.realpath` but does not require the last component of `pathname`
/// to exist. The directory containing the last component must exist.
///
/// [https://docs.ruby-lang.org/ja/latest/method/File/s/realdirpath.html]
#[monoruby_builtin]
fn file_realdirpath(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1_: Option<Value>,
) -> Result<Value> {
    let rs = to_path_rstring(vm, globals, arg0)?;
    let enc = rs.encoding();
    let base: Option<Vec<u8>> = if let Some(arg1) = arg1_
        && !arg1.is_nil()
    {
        Some(to_path_keeping(vm, globals, arg1, rs)?.as_bytes().to_vec())
    } else {
        None
    };
    let resolved = check_realpath(globals, &rs, base.as_deref(), false)?;
    Ok(resolved_path_value(globals, resolved, enc, false))
}

#[cfg(test)]
mod tests;
