//! The CRuby-compatible `Process.spawn` / `Process.exec` engine.
//!
//! Argument parsing (env hash, command forms, exec options) happens
//! here in the parent with full Ruby coercion protocols; everything the
//! child needs after `fork` is prepared up front (CStrings, resolved
//! redirect ops), so the child performs only async-signal-safe syscalls
//! before `execve`. Exec failures are reported back through a
//! `O_CLOEXEC` pipe: the parent reaps the dead child (so `$?` shows the
//! CRuby-compatible exit status 127) and then raises the right
//! `Errno::*` with CRuby's "message - command" text.

use super::*;
use crate::value::coerce::CInt;
use std::ffi::CString;

/// One redirect operation, applied in the child in option order.
pub(crate) struct Redirect {
    /// The child fds being redirected (`[:out, :err] => ...` lists two).
    child_fds: Vec<i32>,
    target: RedirectTarget,
}

enum RedirectTarget {
    /// dup2 from an inherited parent fd. `Fd(n)` with `n == child_fd`
    /// clears the close-on-exec flag instead (CRuby's `fd => fd` form).
    Fd(i32),
    /// Open `path` in the child and dup2 it onto the child fds. The
    /// file is opened once even for multiple child fds.
    File {
        path: CString,
        enc: crate::value::Encoding,
        flags: i32,
        perm: u32,
    },
    Close,
    /// dup2 from the child's *current* view of another child fd
    /// (`err: [:child, :out]`).
    Child(i32),
}

/// NUL-terminated strings in one buffer, for the two lists a spawn
/// builds an entry at a time: the child's environment (`K=V`, from the
/// whole of `environ`) and the program's path under each `PATH`
/// directory. An entry is a few appends here rather than three
/// allocations.
#[derive(Default)]
struct CStrBlock {
    bytes: Vec<u8>,
    /// Where each entry starts in `bytes`.
    starts: Vec<usize>,
}

impl CStrBlock {
    /// Add the concatenation of `parts` as one entry. None holds a NUL.
    fn push(&mut self, parts: &[&[u8]]) {
        self.starts.push(self.bytes.len());
        for part in parts {
            self.bytes.extend_from_slice(part);
        }
        self.bytes.push(0);
    }

    fn ptrs(&self) -> impl Iterator<Item = *const libc::c_char> + '_ {
        self.starts
            .iter()
            .map(|&start| self.bytes[start..].as_ptr() as *const libc::c_char)
    }
}

pub(crate) struct ExecSpec {
    /// The child's environment when it is not the parent's as it stands
    /// (an env Hash, `unsetenv_others:`). CRuby builds its `envp_str`
    /// for those alone as well, and hands `environ` on otherwise.
    envp: Option<CStrBlock>,
    /// What messages name the command by (CRuby's `fail_str`): the whole
    /// command string when it goes to the shell, the program otherwise.
    program_display: (Vec<u8>, crate::value::Encoding),
    /// The same as the String CRuby's message quotes, with its
    /// encoding: the whole command item of a program given on its own
    /// (`[cmd, argv0]` or the list form), and what was read out of the
    /// C string of a lone command string — the shell script, or its
    /// first word — which a UTF-16 command cuts at its first NUL.
    program_name: (Vec<u8>, crate::value::Encoding),
    /// The file to `execve` (CRuby's `command_abspath`): the program as
    /// it was given when that holds a `/`, what [`find_in_path`] found
    /// otherwise. `None` when it found nothing.
    program: Option<CString>,
    /// argv (argv[0] included).
    argv: Vec<CString>,
    chdir: Option<(CString, crate::value::Encoding)>,
    umask: Option<libc::mode_t>,
    /// `Some(0)`: new group; `Some(n)`: join group n; `None`: inherit.
    pgroup: Option<i32>,
    redirects: Vec<Redirect>,
    close_others: bool,
    /// `__pty_session: slave_fd` (stdlib/pty.rb's `PTY.spawn`, not a
    /// CRuby option): the parent's fd of a pty's slave. Before anything
    /// else the child starts a new session, takes the slave as its
    /// controlling terminal and puts it on fds 0, 1 and 2, then runs the
    /// options as any spawn would — CRuby's ext/pty `chfunc`, so an
    /// `in:` / `out:` / `err:` the caller gave applies on top.
    pty_slave: Option<i32>,
}

impl ExecSpec {
    /// What messages name the command by: the command string as the user
    /// wrote it when the shell runs it (CRuby's `invoke.sh.shell_script`),
    /// the program alone otherwise (`invoke.cmd.command_name`).
    pub(crate) fn program_display(&self) -> (&[u8], crate::value::Encoding) {
        (&self.program_display.0, self.program_display.1)
    }

    /// The pty's slave of a `__pty_session` spawn.
    fn pty_slave(&self) -> Option<i32> {
        self.pty_slave
    }
}

/// Drop the parent's reference to a pty's slave as soon as the child is
/// forked, as CRuby's ext/pty closes its copy right after its fork.
///
/// The last close of a slave waits for the output to drain and then
/// flushes what the master has not read (macOS), so the slave must be
/// the child's to close last: a parent that still held it when a quick
/// child (`PTY.spawn("printf", ...)`) had exited would close it last
/// and lose the child's output. `stdlib/pty.rb` still owns the fd
/// number and closes it afterwards, so it is pointed at `/dev/null`
/// rather than closed here.
///
/// # Safety
///
/// `fd` must be an fd this process owns.
unsafe fn release_pty_slave(fd: i32) {
    // SAFETY: plain fd syscalls; `fd` is ours (caller's contract) and
    // `null` is a fresh descriptor closed again below. Should the open
    // fail, `dup2` / `close` of -1 are harmless EBADFs and the slave
    // stays as it was.
    unsafe {
        let null = libc::open(c"/dev/null".as_ptr(), libc::O_RDWR | libc::O_CLOEXEC);
        libc::dup2(null, fd);
        libc::close(null);
    }
}

/// Portable CLOEXEC pipe: `pipe2(O_CLOEXEC)` where available (Linux),
/// `pipe` + `fcntl(FD_CLOEXEC)` elsewhere (macOS has no pipe2).
pub(crate) fn pipe_cloexec() -> std::io::Result<(libc::c_int, libc::c_int)> {
    let mut fds: [libc::c_int; 2] = [0; 2];
    // SAFETY: fds is a valid pointer to a 2-element array of c_int.
    #[cfg(target_os = "linux")]
    let rc = unsafe { libc::pipe2(fds.as_mut_ptr(), libc::O_CLOEXEC) };
    #[cfg(not(target_os = "linux"))]
    let rc = unsafe {
        let rc = libc::pipe(fds.as_mut_ptr());
        if rc == 0 {
            libc::fcntl(fds[0], libc::F_SETFD, libc::FD_CLOEXEC);
            libc::fcntl(fds[1], libc::F_SETFD, libc::FD_CLOEXEC);
        }
        rc
    };
    if rc == -1 {
        Err(std::io::Error::last_os_error())
    } else {
        Ok((fds[0], fds[1]))
    }
}

/// CRuby's `rb_fd_set_nonblock`: what it does to both ends of every pipe
/// it makes (`rb_cloexec_pipe`, since 3.0), so that a read or a write
/// that would block comes back to the interpreter, which then waits for
/// the descriptor. Best effort, as there.
pub(crate) fn set_nonblock(fd: libc::c_int) {
    // SAFETY: flags of a descriptor the caller owns.
    unsafe {
        let flags = libc::fcntl(fd, libc::F_GETFL);
        if flags >= 0 && flags & libc::O_NONBLOCK == 0 {
            libc::fcntl(fd, libc::F_SETFL, flags | libc::O_NONBLOCK);
        }
    }
}

/// The words a lone command string names only as shell syntax, never as a
/// program: CRuby's `posix_sh_cmds` (process.c), POSIX's reserved words
/// and special built-ins. `IO.popen("exit 99")` is exit status 99, not
/// `ENOENT`.
const POSIX_SH_CMDS: &[&[u8]] = &[
    b"!",
    b".",
    b":",
    b"break",
    b"case",
    b"continue",
    b"do",
    b"done",
    b"elif",
    b"else",
    b"esac",
    b"eval",
    b"exec",
    b"exit",
    b"export",
    b"fi",
    b"for",
    b"if",
    b"in",
    b"readonly",
    b"return",
    b"set",
    b"shift",
    b"then",
    b"times",
    b"trap",
    b"unset",
    b"until",
    b"while",
];

/// Whether a lone command string is the shell's to run, by CRuby's rule
/// (`rb_exec_fillarg`): it holds a shell metacharacter, its first word
/// holds an `=` before any `/` (an assignment in front of the command
/// name), or its first word is one of [`POSIX_SH_CMDS`]. Words are told
/// apart by spaces and tabs alone, as there.
fn command_needs_shell(cmd: &[u8]) -> bool {
    // Where the first word starts, and its length once that is known
    // (a word holding a `/` is no shell word, whatever its length).
    let mut first: Option<usize> = None;
    let mut first_len = 0;
    for (i, &c) in cmd.iter().enumerate() {
        if c == b' ' || c == b'\t' {
            if let Some(start) = first
                && first_len == 0
            {
                first_len = i - start;
            }
        } else if first.is_none() {
            first = Some(i);
        }
        if b"*?{}[]<>()~&|\\$;'`\"\n#".contains(&c) {
            return true;
        }
        if first_len == 0 {
            if c == b'=' {
                return true;
            } else if c == b'/' {
                first_len = usize::MAX;
            }
        }
    }
    let Some(start) = first else {
        return false;
    };
    let word = match first_len {
        0 => &cmd[start..],
        usize::MAX => return false,
        len => &cmd[start..start + len],
    };
    POSIX_SH_CMDS.contains(&word)
}

/// CRuby's `StringValueCStr`: the bytes of a String that holds no null
/// character (`RStringInner::check_c_str`, #2231).
fn cstr_value(vm: &mut Executor, globals: &mut Globals, v: Value) -> Result<Vec<u8>> {
    Ok(cstr_value_enc(vm, globals, v)?.0)
}

/// [`cstr_value`] with the String's encoding.
fn cstr_value_enc(
    vm: &mut Executor,
    globals: &mut Globals,
    v: Value,
) -> Result<(Vec<u8>, crate::value::Encoding)> {
    let rs = v.coerce_to_rstring(vm, globals)?;
    rs.check_c_str()?;
    Ok((rs.as_bytes().to_vec(), rs.encoding()))
}

/// What C code reads out of the bytes [`cstr_value`] answers: those up
/// to the first NUL.
fn c_str(mut bytes: Vec<u8>) -> Vec<u8> {
    if let Some(nul) = bytes.iter().position(|b| *b == 0) {
        bytes.truncate(nul);
    }
    bytes
}

/// Where a program is looked for when there is no `PATH` at all (CRuby's
/// dln_find.c).
const DEFAULT_PATH: &[u8] = b"/usr/local/bin:/usr/ucb:/usr/bin:/bin:.";

/// CRuby's `dln_find_exe`: the first regular file called `program` in the
/// directories of `path` that may be executed. An empty directory is the
/// current one, and one that starts with `~` is under the parent's `$HOME`.
///
/// The search is over with it: that its `#!` interpreter is missing, say,
/// is an error of the `execve`, not a reason to look further.
fn find_in_path(path: &[u8], program: &[u8]) -> Option<Vec<u8>> {
    use std::os::unix::ffi::OsStrExt;
    path.split(|b| *b == b':').find_map(|dir| {
        let mut file = Vec::with_capacity(dir.len() + 1 + program.len());
        match dir {
            [b'~'] | [b'~', b'/', ..] => {
                match crate::environ::get(b"HOME", |home| home.to_vec()) {
                    Some(home) => {
                        file.extend_from_slice(&home);
                        file.extend_from_slice(&dir[1..]);
                    }
                    None => file.extend_from_slice(dir),
                }
            }
            _ => file.extend_from_slice(dir),
        }
        if file.last().is_some_and(|b| *b != b'/') {
            file.push(b'/');
        }
        file.extend_from_slice(program);
        std::fs::metadata(std::ffi::OsStr::from_bytes(&file))
            .is_ok_and(|m| m.is_file())
            .then_some(())?;
        let file = CString::new(file).ok()?;
        // SAFETY: faccessat(2) with a NUL-terminated path.
        let executable = unsafe {
            libc::faccessat(libc::AT_FDCWD, file.as_ptr(), libc::X_OK, libc::AT_EACCESS) == 0
        };
        executable.then(|| file.into_bytes())
    })
}

/// Parse `Process.spawn`/`exec` arguments into an `ExecSpec`.
pub(crate) fn parse_spawn_args(
    vm: &mut Executor,
    globals: &mut Globals,
    args: &[Value],
) -> Result<ExecSpec> {
    parse_exec_args(vm, globals, args, true)
}

/// [`parse_spawn_args`], with CRuby's `accept_shell`: `false` (the
/// Array form of `IO.popen`) runs a lone command word as a program even
/// when it holds shell metacharacters.
pub(crate) fn parse_exec_args(
    vm: &mut Executor,
    globals: &mut Globals,
    args: &[Value],
    accept_shell: bool,
) -> Result<ExecSpec> {
    let null_byte = || MonorubyErr::argumenterr("string contains null byte");
    let mut items: Vec<Value> = args.to_vec();

    // --- env hash (leading) ---
    // Names and values travel as bytes: neither is necessarily text in
    // any encoding, in the Hash given here or in the environment the
    // child inherits (#2135).
    let mut env_ops: Vec<(Vec<u8>, Option<Vec<u8>>)> = vec![];
    let mut have_env = false;
    if let Some(first) = items.first().copied() {
        let env_hash = if let Some(h) = first.try_hash_ty() {
            Some(h)
        } else if first.is_rstring().is_none() && first.try_array_ty().is_none() {
            first.check_hash_type(vm, globals).ok().flatten()
        } else {
            None
        };
        if let Some(h) = env_hash {
            // Walked, not copied out: a key's or a value's `#to_str` may
            // change the Hash, and a pair it deletes there is held by
            // nothing else (`Hashmap::walk` roots the pair it is on).
            // The Hash is rooted for the walk too: one that `#to_hash`
            // made is referenced by nothing but this local (#2154).
            vm.with_temp_scope(|vm| {
                vm.temp_push(h.into());
                h.walk(vm, globals, |vm, globals, _, k, v| {
                    let key = c_str(cstr_value(vm, globals, k)?);
                    if key.contains(&b'=') {
                        return Err(MonorubyErr::argumenterr(format!(
                            "environment name contains a equal : {}",
                            String::from_utf8_lossy(&key)
                        )));
                    }
                    if v.is_nil() {
                        env_ops.push((key, None));
                    } else {
                        let val = c_str(cstr_value(vm, globals, v)?);
                        env_ops.push((key, Some(val)));
                    }
                    Ok(false)
                })
            })?;
            have_env = true;
            items.remove(0);
        }
    }

    // --- options hash (trailing) ---
    let mut chdir: Option<(CString, crate::value::Encoding)> = None;
    let mut umask: Option<libc::mode_t> = None;
    let mut pgroup: Option<i32> = None;
    let mut unsetenv_others = false;
    let mut close_others = false;
    let mut pty_slave: Option<i32> = None;
    let mut redirects: Vec<Redirect> = vec![];
    if items.len() > 1 || (have_env && items.len() == 1) {
        if let Some(last) = items.last().copied()
            && let Some(opts) = last.try_hash_ty()
        {
            items.pop();
            // Walked, not iterated: `#to_path` / `#to_int` / `#to_io` of
            // an option's value may change the Hash (`Hashmap::walk`).
            opts.walk(vm, globals, |vm, globals, _, k, v| {
                if let Some(sym) = k.try_symbol() {
                    match sym.get_name().as_str() {
                        "chdir" => {
                            let rs = v.coerce_to_path_rstring(vm, globals)?;
                            let c = CString::new(rs.as_bytes().to_vec())
                                .map_err(|_| null_byte())?;
                            chdir = Some((c, rs.encoding()));
                        }
                        "umask" => {
                            umask = Some(v.num2cint(vm, globals, CInt::UInt)? as libc::mode_t);
                        }
                        "pgroup" => {
                            if v.is_nil() || v == Value::bool(false) {
                                pgroup = None;
                            } else if v == Value::bool(true) {
                                pgroup = Some(0);
                            } else if v.try_symbol().is_some() {
                                return Err(MonorubyErr::typeerr(format!(
                                    "wrong argument type {} (expected Integer)",
                                    v.builtin_class_name(&globals.store)
                                ))
                                .quoting(&globals.store, v));
                            } else {
                                let n = v.coerce_to_int_i64(vm, globals)?;
                                if n < 0 {
                                    return Err(MonorubyErr::argumenterr(format!(
                                        "negative process group ID : {n}"
                                    )));
                                }
                                pgroup = Some(n as i32);
                            }
                        }
                        "unsetenv_others" | "close_others" => {
                            let flag = if v.is_nil() || v == Value::bool(false) {
                                false
                            } else if v == Value::bool(true) {
                                true
                            } else {
                                return Err(MonorubyErr::argumenterr(format!(
                                    "expected true or false as {sym}: {}",
                                    v.inspect(&globals.store)
                                )));
                            };
                            if sym.get_name() == "unsetenv_others" {
                                unsetenv_others = flag;
                            } else {
                                close_others = flag;
                            }
                        }
                        "__pty_session" => {
                            pty_slave = (!v.is_nil())
                                .then(|| v.coerce_to_int_i64(vm, globals))
                                .transpose()?
                                .map(|fd| fd as i32);
                        }
                        "in" => redirects.push(parse_redirect(vm, globals, vec![0], v)?),
                        "out" => redirects.push(parse_redirect(vm, globals, vec![1], v)?),
                        "err" => redirects.push(parse_redirect(vm, globals, vec![2], v)?),
                        "exception" => {
                            // Accepted (and consumed) for `system`-style
                            // callers; spawn/exec ignore it.
                        }
                        other => {
                            return Err(MonorubyErr::argumenterr(format!(
                                "wrong exec option symbol: {other}"
                            )));
                        }
                    }
                } else if let Some(fd) = k.try_fixnum() {
                    redirects.push(parse_redirect(vm, globals, vec![fd as i32], v)?);
                } else if k.ty() == Some(ObjTy::IO) {
                    let fd = k.as_io_inner().fileno()?;
                    redirects.push(parse_redirect(vm, globals, vec![fd], v)?);
                } else if let Some(fds) = k.try_array_ty() {
                    let mut child_fds = vec![];
                    for f in fds.iter() {
                        child_fds.push(child_fd_of(globals, *f)?);
                    }
                    redirects.push(parse_redirect(vm, globals, child_fds, v)?);
                } else if k.is_rstring().is_some() {
                    return Err(MonorubyErr::argumenterr(format!(
                        "wrong exec option: {}",
                        k.to_s(&globals.store)
                    )));
                } else {
                    return Err(MonorubyErr::argumenterr(format!(
                        "wrong exec option: {}",
                        k.inspect(&globals.store)
                    )));
                }
                Ok(false)
            })?;
        }
    }

    if items.is_empty() {
        return Err(MonorubyErr::argumenterr(
            "wrong number of arguments (given 0, expected 1+)",
        ));
    }

    // --- command ---
    // The words go to the child as bytes: an argv entry may hold bytes
    // that are not UTF-8 (a `# encoding: big5` script passed via `-e`).
    //
    // Each is read as a C string would be (`cstr_value`), and CRuby then
    // packs the arguments into one buffer, a NUL after each, which the
    // child's argv is cut out of again at every NUL. A String in UTF-16
    // or UTF-32 holds zero bytes without holding a null *character*, so
    // one such argument reaches the child as several: `"ab"` in UTF-16LE
    // is `a`, `b` and an empty one (#2231). The program is what a C
    // string of the first one names: its bytes up to the first NUL.
    let push_args = |argv: &mut Vec<Vec<u8>>, arg: Vec<u8>| {
        argv.extend(arg.split(|b| *b == 0).map(<[u8]>::to_vec));
    };
    // The first command item may be a two-element Array `[command, argv0]`.
    let first = items[0];
    let first_ary = if let Some(a) = first.try_array_ty() {
        Some(a)
    } else if first.is_rstring().is_none() {
        first.check_array_type(vm, globals).ok().flatten()
    } else {
        None
    };
    let mut shell_script = None;
    let program_name;
    let (program, argv_strings, via_shell) = if let Some(ary) = first_ary {
        if ary.len() != 2 {
            return Err(MonorubyErr::argumenterr("wrong first argument"));
        }
        let (prog, enc) = cstr_value_enc(vm, globals, ary.get(0).copied().unwrap())?;
        program_name = (prog.clone(), enc);
        let prog = c_str(prog);
        let mut argv = vec![];
        push_args(
            &mut argv,
            cstr_value(vm, globals, ary.get(1).copied().unwrap())?,
        );
        for v in items.iter().skip(1) {
            push_args(&mut argv, cstr_value(vm, globals, *v)?);
        }
        (prog, argv, false)
    } else if items.len() == 1 && accept_shell {
        // A lone command string: the shell's when it looks like shell
        // syntax, and otherwise split into words here and exec'd as a
        // program, with no shell in between (CRuby's `rb_exec_fillarg`).
        // It goes on as the bytes it is.
        let (cmd, enc) = cstr_value_enc(vm, globals, first)?;
        let cmd = c_str(cmd);
        if command_needs_shell(&cmd) {
            let argv = vec![b"sh".to_vec(), b"-c".to_vec(), cmd.clone()];
            program_name = (cmd.clone(), enc);
            shell_script = Some(cmd);
            (b"sh".to_vec(), argv, true)
        } else {
            let argv: Vec<Vec<u8>> = cmd
                .split(|c| *c == b' ' || *c == b'\t')
                .filter(|word| !word.is_empty())
                .map(<[u8]>::to_vec)
                .collect();
            // No word at all (`""`, `" "`) is a program named "", which
            // no directory holds.
            let prog = argv.first().cloned().unwrap_or_default();
            program_name = (prog.clone(), enc);
            (prog, argv, false)
        }
    } else {
        let (first, enc) = cstr_value_enc(vm, globals, first)?;
        program_name = (first.clone(), enc);
        let prog = c_str(first.clone());
        let mut argv = vec![];
        push_args(&mut argv, first);
        for v in items.iter().skip(1) {
            push_args(&mut argv, cstr_value(vm, globals, *v)?);
        }
        (prog, argv, false)
    };

    // --- final environment: the parent's variables the env Hash does not
    //     name, then the Hash's own, each where it was last given ---
    let envp = (unsetenv_others || !env_ops.is_empty()).then(|| {
        // No NUL in any of these: `environ`'s cannot hold one, and the
        // env Hash's were checked as they were read.
        let mut envp = CStrBlock::default();
        if !unsetenv_others {
            crate::environ::walk(|name, value| {
                if !env_ops.iter().any(|(k, _)| k == name) {
                    envp.push(&[name, b"=", value]);
                }
                true
            });
        }
        for (i, (k, v)) in env_ops.iter().enumerate() {
            if let Some(v) = v
                && !env_ops[i + 1..].iter().any(|(later, _)| later == k)
            {
                envp.push(&[k, b"=", v]);
            }
        }
        envp
    });

    // --- the file to run, found before the child exists as in CRuby (so
    //     before `chdir:` too) ---
    let program_path = if via_shell {
        // The shell is exec'd by absolute path so a scrubbed
        // (`unsetenv_others: true`) child environment still works.
        Some(b"/bin/sh".to_vec())
    } else if program.contains(&b'/') {
        Some(program.clone())
    } else {
        // Along the env Hash's `PATH` when it gives one, and the parent's
        // otherwise: `unsetenv_others:` clears the child's environment,
        // not the search (CRuby's `path_env`).
        let path_env = env_ops
            .iter()
            .rev()
            .find(|(k, _)| k == b"PATH")
            .and_then(|(_, v)| v.clone())
            .or_else(|| crate::environ::get(b"PATH", |v| v.to_vec()));
        find_in_path(path_env.as_deref().unwrap_or(DEFAULT_PATH), &program)
    };
    let program_path = program_path
        .map(|path| CString::new(path).map_err(|_| null_byte()))
        .transpose()?;

    let argv: Vec<CString> = argv_strings
        .into_iter()
        .map(|s| CString::new(s).map_err(|_| null_byte()))
        .collect::<Result<Vec<_>>>()?;

    Ok(ExecSpec {
        envp,
        program_display: (
            shell_script.unwrap_or_else(|| program.clone()),
            program_name.1,
        ),
        program_name,
        program: program_path,
        argv,
        chdir,
        umask,
        pgroup,
        redirects,
        close_others,
        pty_slave,
    })
}

/// Whether `k` is a key CRuby's `rb_execarg_addopt` takes as an exec
/// option — what `IO.popen` hands the child out of its options Hash
/// (`rb_execarg_extract_options`), leaving the rest to the stream.
pub(crate) fn is_exec_option_key(k: Value) -> bool {
    if let Some(sym) = k.try_symbol() {
        let name = sym.get_name();
        return matches!(
            name.as_str(),
            "chdir"
                | "umask"
                | "pgroup"
                | "new_pgroup"
                | "unsetenv_others"
                | "close_others"
                | "in"
                | "out"
                | "err"
                | "uid"
                | "gid"
                | "exception"
        ) || name.starts_with("rlimit_");
    }
    k.try_fixnum().is_some() || k.ty() == Some(ObjTy::IO) || k.try_array_ty().is_some()
}

/// Resolve a redirect-key element (`:out`, Integer, IO) to a child fd.
fn child_fd_of(globals: &Globals, v: Value) -> Result<i32> {
    if let Some(sym) = v.try_symbol() {
        match sym.get_name().as_str() {
            "in" => return Ok(0),
            "out" => return Ok(1),
            "err" => return Ok(2),
            _ => {}
        }
    }
    if let Some(i) = v.try_fixnum() {
        return Ok(i as i32);
    }
    if v.ty() == Some(ObjTy::IO) {
        return v.as_io_inner().fileno();
    }
    Err(MonorubyErr::argumenterr(format!(
        "wrong exec redirect: {}",
        v.inspect(&globals.store)
    )))
}

/// Parse a redirect VALUE for the given child fds.
fn parse_redirect(
    vm: &mut Executor,
    globals: &mut Globals,
    child_fds: Vec<i32>,
    v: Value,
) -> Result<Redirect> {
    let null_byte = || MonorubyErr::argumenterr("string contains null byte");
    let default_flags = |child_fds: &[i32]| {
        if child_fds == [0] {
            libc::O_RDONLY
        } else {
            libc::O_WRONLY | libc::O_CREAT | libc::O_TRUNC
        }
    };
    let target = if let Some(sym) = v.try_symbol() {
        match sym.get_name().as_str() {
            "close" => RedirectTarget::Close,
            "in" => RedirectTarget::Fd(0),
            "out" => RedirectTarget::Fd(1),
            "err" => RedirectTarget::Fd(2),
            other => {
                return Err(MonorubyErr::argumenterr(format!(
                    "wrong exec redirect symbol: {other}"
                )));
            }
        }
    } else if let Some(i) = v.try_fixnum() {
        RedirectTarget::Fd(i as i32)
    } else if v.ty() == Some(ObjTy::IO) {
        RedirectTarget::Fd(v.as_io_inner().fileno()?)
    } else if v.is_rstring().is_some() {
        let s = v.coerce_to_path_rstring(vm, globals)?;
        let path = CString::new(s.as_bytes().to_vec()).map_err(|_| null_byte())?;
        RedirectTarget::File {
            path,
            enc: s.encoding(),
            flags: default_flags(&child_fds),
            perm: 0o644,
        }
    } else if let Some(ary) = v.try_array_ty() {
        // `[:child, fd]`, `[path]`, `[path, mode]`, `[path, mode, perm]`.
        if ary.get(0).and_then(|f| f.try_symbol()).is_some_and(|s| s.get_name() == "child")
        {
            let other = ary
                .get(1)
                .copied()
                .ok_or_else(|| MonorubyErr::argumenterr("wrong exec redirect"))?;
            RedirectTarget::Child(child_fd_of(globals, other)?)
        } else {
            let path_v = ary
                .get(0)
                .copied()
                .ok_or_else(|| MonorubyErr::argumenterr("wrong exec redirect"))?;
            let rs = path_v.coerce_to_path_rstring(vm, globals)?;
            let path = CString::new(rs.as_bytes().to_vec()).map_err(|_| null_byte())?;
            let enc = rs.encoding();
            let flags = match ary.get(1).copied() {
                // CRuby: the Array form WITHOUT a mode defaults to
                // read-only regardless of the target fd (unlike the bare
                // String form, whose default depends on the fd).
                None => libc::O_RDONLY,
                Some(m) => {
                    if let Some(i) = m.try_fixnum() {
                        i as i32
                    } else {
                        let mode = m.coerce_to_str(vm, globals)?;
                        crate::builtins::file::oflags_from_mode_string(&mode)?.0 as i32
                    }
                }
            };
            let perm = match ary.get(2).copied() {
                None => 0o644,
                Some(p) => p.coerce_to_int_i64(vm, globals)? as u32,
            };
            RedirectTarget::File {
                path,
                enc,
                flags,
                perm,
            }
        }
    } else if let Some(io) = crate::coerce::check_funcall(vm, globals, v, IdentId::get_id("to_io"))?
    {
        if io.ty() != Some(ObjTy::IO) {
            return Err(MonorubyErr::typeerr(format!(
                "can't convert {} to IO ({0}#to_io gives {})",
                v.get_real_class_name(&globals.store),
                io.get_real_class_name(&globals.store)
            ))
            .quoting_both(&globals.store, v, io));
        }
        RedirectTarget::Fd(io.as_io_inner().fileno()?)
    } else {
        return Err(MonorubyErr::argumenterr(format!(
            "wrong exec redirect: {}",
            v.inspect(&globals.store)
        )));
    };
    Ok(Redirect { child_fds, target })
}

/// One entry of CRuby's `fd_dup2` list (`run_exec_dup2`'s
/// `run_exec_dup2_fd_pair`): `dup2(oldfd, newfd)` in the child, ordered so
/// that no pair overwrites a descriptor another pair has yet to read.
#[derive(Clone, Copy)]
struct Dup2Pair {
    oldfd: i32,
    newfd: i32,
    /// The pair whose `newfd` is this pair's `oldfd` (it must wait for
    /// this one), or -1.
    older_index: isize,
    /// How many pairs still read this pair's `newfd`.
    num_newer: usize,
}

/// The child's fd plumbing, prepared in the parent as CRuby's
/// `rb_execarg_parent_start1` prepares it: the files a redirect names are
/// opened *here*, so a path that cannot be opened is reported by name
/// before anything forks ("No such file or directory - /x"), relative to
/// the parent's directory; the redirects are checked ("fd 1 specified
/// twice", "child fd 1 is not redirected"), and sorted into the three
/// lists `rb_execarg_run_options` performs in order — every `dup2`, then
/// every `:close`, then every `[:child, fd]`.
pub(crate) struct ChildFds {
    /// `fd_dup2`, sorted by `oldfd`, with `run_exec_dup2`'s bookkeeping
    /// (the child works on its own copy of it).
    dup2: Vec<Dup2Pair>,
    /// `fd_close`.
    close: Vec<i32>,
    /// `fd_dup2_child` as `(newfd, oldfd)`, `oldfd` resolved through
    /// chains of `[:child, fd]`.
    dup2_child: Vec<(i32, i32)>,
    /// Every child fd a redirect names (CRuby's `redirect_fds`), which
    /// `close_others:` leaves alone.
    redirected: Vec<i32>,
    /// The parent's descriptors for the opened files (close-on-exec).
    /// Closed when this is dropped, after the fork.
    opened: Vec<i32>,
}

impl Drop for ChildFds {
    fn drop(&mut self) {
        for &fd in &self.opened {
            // SAFETY: fds this struct opened and nothing else owns.
            unsafe { libc::close(fd) };
        }
    }
}

impl ChildFds {
    /// The highest descriptor any redirect reads, writes or closes.
    fn max_fd(&self) -> i32 {
        let pairs = self.dup2.iter().flat_map(|p| [p.oldfd, p.newfd]);
        let child = self.dup2_child.iter().flat_map(|&(n, o)| [n, o]);
        pairs
            .chain(child)
            .chain(self.close.iter().copied())
            .max()
            .unwrap_or(2)
    }
}

/// Open `spec`'s file redirects and check and order all of its
/// redirects (see [`ChildFds`]). `extra_dup2` are `(newfd, oldfd)` pairs
/// the caller adds itself — `IO.popen`'s pipe ends — which take part in
/// the checks as CRuby's `rb_execarg_addopt` entries do.
pub(crate) fn prepare_child_fds(
    vm: &mut Executor,
    globals: &mut Globals,
    spec: &ExecSpec,
    extra_dup2: &[(i32, i32)],
) -> Result<ChildFds> {
    let mut fds = ChildFds {
        dup2: vec![],
        close: vec![],
        dup2_child: vec![],
        redirected: vec![],
        opened: vec![],
    };
    // `(newfd, oldfd)` in CRuby's list order: the fd redirects as given,
    // the caller's, then the opened files.
    let mut dup2: Vec<(i32, i32)> = vec![];
    for r in &spec.redirects {
        match &r.target {
            RedirectTarget::Fd(src) => dup2.extend(r.child_fds.iter().map(|&c| (c, *src))),
            RedirectTarget::Close => fds.close.extend(&r.child_fds),
            RedirectTarget::Child(other) => fds
                .dup2_child
                .extend(r.child_fds.iter().map(|&c| (c, *other))),
            RedirectTarget::File { .. } => {}
        }
    }
    dup2.extend_from_slice(extra_dup2);
    for r in &spec.redirects {
        if let RedirectTarget::File {
            path,
            enc,
            flags,
            perm,
        } = &r.target
        {
            let fd = open_in_parent(vm, globals, path, *enc, *flags, *perm)?;
            fds.opened.push(fd);
            dup2.extend(r.child_fds.iter().map(|&c| (c, fd)));
        }
    }
    check_exec_fds(&mut fds, &dup2)?;
    let mut pairs: Vec<Dup2Pair> = dup2
        .iter()
        .map(|&(newfd, oldfd)| Dup2Pair {
            oldfd,
            newfd,
            older_index: -1,
            num_newer: 0,
        })
        .collect();
    pairs.sort_by_key(|p| p.oldfd);
    for i in 0..pairs.len() {
        let newfd = pairs[i].newfd;
        for k in 0..pairs.len() {
            if pairs[k].oldfd == newfd {
                pairs[i].num_newer += 1;
                pairs[k].older_index = i as isize;
            }
        }
    }
    fds.dup2 = pairs;
    Ok(fds)
}

/// Open a redirect's file for the child, close-on-exec, outside the GVL
/// (a FIFO's open blocks until the other end appears), as CRuby's
/// `open_func`. A failure names the path.
fn open_in_parent(
    vm: &mut Executor,
    globals: &mut Globals,
    path: &CString,
    enc: crate::value::Encoding,
    flags: i32,
    perm: u32,
) -> Result<i32> {
    loop {
        let ptr = path.as_ptr() as usize;
        let res = crate::scheduler::without_gvl(vm, move || {
            // SAFETY: `ptr` is the NUL-terminated path, alive for the call.
            let fd =
                unsafe { libc::open(ptr as *const libc::c_char, flags | libc::O_CLOEXEC, perm) };
            if fd < 0 { Err(errno()) } else { Ok(fd) }
        });
        match res {
            Ok(fd) => return Ok(fd),
            Err(libc::EINTR) => {
                crate::scheduler::after_eintr(vm, globals)?;
            }
            Err(e) => {
                let err = std::io::Error::from_raw_os_error(e);
                return Err(MonorubyErr::errno_with_msg(
                    &globals.store,
                    &err,
                    (path.as_bytes(), enc),
                ));
            }
        }
    }
}

/// CRuby's `check_exec_fds`: no child fd may be named twice, and a
/// `[:child, fd]` must end, through any chain of them, at an fd another
/// redirect `dup2`s — which it is rewritten to name.
fn check_exec_fds(fds: &mut ChildFds, dup2: &[(i32, i32)]) -> Result<()> {
    /// `Some(None)` is CRuby's `Qtrue` (a `dup2` target), `Some(Some(n))`
    /// a `[:child, n]` (or `-1`, a `:close`).
    fn lookup(h: &[(i32, Option<i32>)], fd: i32) -> Option<Option<i32>> {
        h.iter().find(|(k, _)| *k == fd).map(|(_, v)| *v)
    }
    fn set(h: &mut Vec<(i32, Option<i32>)>, fd: i32, v: Option<i32>) {
        match h.iter_mut().find(|(k, _)| *k == fd) {
            Some(e) => e.1 = v,
            None => h.push((fd, v)),
        }
    }
    let mut h: Vec<(i32, Option<i32>)> = vec![];
    let entries = dup2
        .iter()
        .map(|&(n, _)| (n, None))
        .chain(fds.close.iter().map(|&n| (n, Some(-1))))
        .chain(fds.dup2_child.iter().map(|&(n, o)| (n, Some(o))));
    for (fd, v) in entries {
        if lookup(&h, fd).is_some() {
            return Err(MonorubyErr::argumenterr(format!("fd {fd} specified twice")));
        }
        h.push((fd, v));
    }
    let len = fds.dup2_child.len();
    for i in 0..len {
        let (newfd, oldfd) = fds.dup2_child[i];
        let mut lastfd = oldfd;
        let mut val = lookup(&h, lastfd);
        let mut depth = 0;
        while let Some(Some(next)) = val
            && next >= 0
        {
            lastfd = next;
            val = lookup(&h, next);
            if len < depth {
                return Err(MonorubyErr::argumenterr(format!(
                    "cyclic child fd redirection from {oldfd}"
                )));
            }
            depth += 1;
        }
        if val != Some(None) {
            return Err(MonorubyErr::argumenterr(format!(
                "child fd {oldfd} is not redirected"
            )));
        }
        if oldfd != lastfd {
            fds.dup2_child[i].1 = lastfd;
            set(&mut h, newfd, Some(lastfd));
            let mut v = oldfd;
            while let Some(Some(v2)) = lookup(&h, v) {
                set(&mut h, v, Some(lastfd));
                v = v2;
            }
        }
    }
    fds.redirected = h.into_iter().map(|(k, _)| k).collect();
    Ok(())
}

/// The call that failed in the child, reported back with its errno. All
/// but `STAGE_EXEC` are named in the parent's error, as CRuby's `ERRMSG`.
const STAGE_EXEC: u8 = 0;
const STAGE_CHDIR: u8 = 1;
const STAGE_DUP2: u8 = 2;
const STAGE_DUP: u8 = 3;
const STAGE_CLOSE: u8 = 4;
const STAGE_SETPGID: u8 = 5;
const STAGE_GETFD: u8 = 6;
const STAGE_SETFD: u8 = 7;

fn stage_name(stage: u8) -> &'static str {
    match stage {
        STAGE_CHDIR => "chdir",
        STAGE_DUP2 => "dup2",
        STAGE_DUP => "dup",
        STAGE_CLOSE => "close",
        STAGE_SETPGID => "setpgid",
        STAGE_GETFD => "fcntl(F_GETFD)",
        STAGE_SETFD => "fcntl(F_SETFD)",
        _ => "",
    }
}

/// CRuby's `fd_clear_cloexec`.
///
/// # Safety
/// Plain fcntl calls; async-signal-safe.
unsafe fn clear_cloexec(fd: i32) -> std::result::Result<(), (u8, i32)> {
    // SAFETY: caller's contract.
    unsafe {
        let flags = libc::fcntl(fd, libc::F_GETFD);
        if flags == -1 {
            return Err((STAGE_GETFD, errno()));
        }
        if flags & libc::FD_CLOEXEC != 0
            && libc::fcntl(fd, libc::F_SETFD, flags & !libc::FD_CLOEXEC) == -1
        {
            return Err((STAGE_SETFD, errno()));
        }
    }
    Ok(())
}

/// CRuby's `run_exec_dup2`: perform every `dup2` pair, in an order that
/// never overwrites a descriptor a later pair still reads, breaking
/// cycles (`out: :err, err: :out`) through one spare descriptor. A pair
/// that names the same fd twice (`7 => 7`) clears its close-on-exec flag.
/// Async-signal-safe: works on `pairs` in place, no allocation.
///
/// # Safety
/// Must only be called in a freshly forked child (or a process about to
/// exec).
unsafe fn run_exec_dup2(pairs: &mut [Dup2Pair]) -> std::result::Result<(), (u8, i32)> {
    // SAFETY: fd syscalls in the child (caller's contract).
    unsafe {
        let n = pairs.len();
        // Non-cyclic redirections.
        for i in 0..n {
            let mut j = i as isize;
            while j != -1 && pairs[j as usize].oldfd != -1 && pairs[j as usize].num_newer == 0 {
                let p = pairs[j as usize];
                if libc::dup2(p.oldfd, p.newfd) == -1 {
                    return Err((STAGE_DUP2, errno()));
                }
                pairs[j as usize].oldfd = -1;
                j = p.older_index;
                if j != -1 {
                    pairs[j as usize].num_newer -= 1;
                }
            }
        }
        // Cyclic redirections.
        let mut extra_fd = -1;
        for i in 0..n {
            if pairs[i].oldfd == -1 {
                continue;
            }
            if pairs[i].oldfd == pairs[i].newfd {
                clear_cloexec(pairs[i].oldfd)?;
                pairs[i].oldfd = -1;
                continue;
            }
            if extra_fd == -1 {
                extra_fd = libc::dup(pairs[i].oldfd);
                if extra_fd == -1 {
                    return Err((STAGE_DUP, errno()));
                }
            } else if libc::dup2(pairs[i].oldfd, extra_fd) == -1 {
                return Err((STAGE_DUP2, errno()));
            }
            pairs[i].oldfd = extra_fd;
            let mut j = pairs[i].older_index;
            pairs[i].older_index = -1;
            while j != -1 {
                let p = pairs[j as usize];
                if libc::dup2(p.oldfd, p.newfd) == -1 {
                    return Err((STAGE_DUP2, errno()));
                }
                pairs[j as usize].oldfd = -1;
                j = p.older_index;
            }
        }
        if extra_fd != -1 && libc::close(extra_fd) == -1 {
            return Err((STAGE_CLOSE, errno()));
        }
    }
    Ok(())
}

/// Put the signals of a freshly forked child as the program it is about
/// to `execve` expects them (CRuby's `disable_child_handler_fork_child`):
/// no handler of ours, which a signal could enter before the `execve`
/// takes it away, and an empty mask. A signal that is ignored stays
/// ignored, as `execve` leaves it (`nohup`, `trap("INT", "IGNORE")`),
/// except `SIGPIPE`, which goes back to its default.
/// Async-signal-safe.
///
/// # Safety
/// Only in the child of a fork, single-threaded.
unsafe fn reset_child_signals() {
    // SAFETY: plain signal calls with libc's own dispositions.
    unsafe {
        for sig in 1..32 {
            if sig == libc::SIGKILL || sig == libc::SIGSTOP {
                continue;
            }
            let mut old: libc::sigaction = std::mem::zeroed();
            let ignored = libc::sigaction(sig, std::ptr::null(), &mut old) == 0
                && old.sa_sigaction == libc::SIG_IGN;
            if !ignored || sig == libc::SIGPIPE {
                libc::signal(sig, libc::SIG_DFL);
            }
        }
    }
    // A non-main kernel thread blocks the asynchronous signals
    // (`native::block_async_signals`, so the kernel delivers them to
    // main), and the child would inherit a mask in which `SIGTERM`
    // stays pending forever (ruby/spec's `Process.kill` fixture
    // traps it from a thread-spawned child).
    crate::scheduler::empty_sigmask();
}

/// The calling thread's signal mask emptied for an in-process `execve`
/// (a mask survives it, see [`reset_child_signals`]) and put back when
/// this is dropped, which is when the `execve` has failed.
struct EmptySigmask(libc::sigset_t);

impl EmptySigmask {
    fn new() -> Self {
        Self(crate::scheduler::empty_sigmask())
    }
}

impl Drop for EmptySigmask {
    fn drop(&mut self) {
        // SAFETY: the mask this thread had before.
        unsafe {
            libc::pthread_sigmask(libc::SIG_SETMASK, &self.0, std::ptr::null_mut());
        }
    }
}

/// Apply the child-side process attributes and fd plumbing in CRuby's
/// order (`rb_execarg_run_options`: pgroup, umask, the `dup2`s, the
/// closes, `close_others`, the `[:child, fd]`s, chdir), then `execve`
/// the program. Only returns on failure, with `(stage, errno)`.
/// Async-signal-safe: no allocation.
///
/// The signals are the caller's ([`reset_child_signals`] in a child,
/// [`EmptySigmask`] for `exec`).
///
/// # Safety
/// Must only be called in a freshly forked child (or, for `exec`, on a
/// process that is about to be replaced), single-threaded.
unsafe fn child_exec(spec: &ExecSpec, fds: &mut ChildFds, ptrs: &ExecPtrs) -> (u8, i32) {
    unsafe {
        // A pty's child (CRuby's ext/pty `chfunc`): a new session, the
        // slave as the controlling terminal (an error is ignored there
        // too) and as fds 0, 1 and 2 — all before the options, which
        // then apply as for any spawn.
        if let Some(slave) = spec.pty_slave {
            libc::setsid();
            libc::ioctl(slave, libc::TIOCSCTTY as _, 0);
            for fd in 0..3 {
                libc::dup2(slave, fd);
            }
            if slave > 2 {
                libc::close(slave);
            }
        }
        if let Some(pg) = spec.pgroup
            && libc::setpgid(0, pg) != 0
        {
            return (STAGE_SETPGID, errno());
        }
        if let Some(mask) = spec.umask {
            libc::umask(mask);
        }
        if let Err(e) = run_exec_dup2(&mut fds.dup2) {
            return e;
        }
        for &fd in &fds.close {
            if libc::close(fd) == -1 {
                return (STAGE_CLOSE, errno());
            }
        }
        if spec.close_others {
            // CRuby's `rb_close_before_exec`: everything above stderr that
            // no redirect names is marked close-on-exec.
            let max_fd = match libc::sysconf(libc::_SC_OPEN_MAX) {
                n if n > 0 => n as i32,
                _ => 1024,
            };
            for fd in 3..max_fd {
                if !fds.redirected.contains(&fd) {
                    let flags = libc::fcntl(fd, libc::F_GETFD);
                    if flags != -1 && flags & libc::FD_CLOEXEC == 0 {
                        libc::fcntl(fd, libc::F_SETFD, flags | libc::FD_CLOEXEC);
                    }
                }
            }
        }
        for &(newfd, oldfd) in &fds.dup2_child {
            if libc::dup2(oldfd, newfd) == -1 {
                return (STAGE_DUP2, errno());
            }
        }
        if let Some((dir, _)) = &spec.chdir
            && libc::chdir(dir.as_ptr()) != 0
        {
            return (STAGE_CHDIR, errno());
        }
        let Some(program) = &spec.program else {
            return (STAGE_EXEC, libc::ENOENT);
        };
        // CRuby's `stdfd_clear_nonblock`: "many programs cannot deal with
        // non-blocking stdin/stdout/stderr". A socket is non-blocking from
        // the start, a pipe after `nonblock = true`; handed over as it
        // is, a plain read(2) or write(2) of the new program fails with
        // `EAGAIN`. The flag belongs to the open file description, so the
        // parent's stream loses it too, as there.
        for fd in 0..3 {
            let flags = libc::fcntl(fd, libc::F_GETFL);
            if flags >= 0 && flags & libc::O_NONBLOCK != 0 {
                libc::fcntl(fd, libc::F_SETFL, flags & !libc::O_NONBLOCK);
            }
        }
        libc::execve(program.as_ptr(), ptrs.argv.as_ptr(), ptrs.envp());
        if errno() == libc::ENOEXEC {
            // A script without a shebang: sh <path> <args...>
            libc::execve(c"/bin/sh".as_ptr(), ptrs.sh_argv.as_ptr(), ptrs.envp());
        }
        (STAGE_EXEC, errno())
    }
}

fn errno() -> i32 {
    std::io::Error::last_os_error().raw_os_error().unwrap_or(0)
}

/// Store a fresh `Process::Status` for (raw, pid) into `$?`.
fn set_status(vm: &mut Executor, globals: &mut Globals, raw: i32, pid: i32) -> Result<()> {
    let status_class = vm.get_qualified_constant(globals, OBJECT_CLASS, &["Process", "Status"])?;
    let status_obj = vm.invoke_method_inner(
        globals,
        IdentId::get_id("__new"),
        status_class,
        &[Value::integer(raw as i64), Value::integer(pid as i64)],
        None,
        None,
    )?;
    crate::scheduler::set_last_status(vm, status_obj);
    Ok(())
}

/// The parent-side error for a reported (stage, errno). `spawn` / `exec`
/// (CRuby's `rb_exec_fail`) name a failed `chdir` by its directory;
/// `IO.popen` (`pipe_open`) names every failed call by the call. A pty's
/// child (ext/pty's `establishShell`) names the call too, and a failed
/// exec, for which its error buffer is left empty, `fork failed`.
fn stage_error(
    globals: &Globals,
    spec: &ExecSpec,
    stage: u8,
    errno: i32,
    popen: bool,
) -> MonorubyErr {
    let err = std::io::Error::from_raw_os_error(errno);
    let pty = spec.pty_slave.is_some();
    match stage {
        STAGE_EXEC if pty => MonorubyErr::errno_with_msg(&globals.store, &err, "fork failed"),
        STAGE_EXEC => MonorubyErr::errno_with_str(
            &globals.store,
            &err,
            &spec.program_name.0,
            spec.program_name.1,
        ),
        STAGE_CHDIR if !popen && !pty => {
            let (dir, enc) = match &spec.chdir {
                Some((dir, enc)) => (dir.as_bytes(), *enc),
                None => (&b""[..], crate::value::Encoding::UTF8),
            };
            MonorubyErr::errno_with_msg(&globals.store, &err, (dir, enc))
        }
        _ => MonorubyErr::errno_with_msg(&globals.store, &err, stage_name(stage)),
    }
}

/// The `execve` argument vectors, built in the parent: the child may not
/// allocate (under `clone(CLONE_VM)` it would be using the parent's
/// heap).
struct ExecPtrs {
    argv: Vec<*const libc::c_char>,
    /// The spec's own environment, when it has one.
    envp: Vec<*const libc::c_char>,
    /// The parent's otherwise: `environ` itself, held still until the
    /// child has exec'd. Dropped as soon as it has — nothing that could
    /// write the environment may run under it.
    inherited: Option<crate::environ::Inherited>,
    /// `/bin/sh <program> <args...>` for a script without a shebang.
    sh_argv: Vec<*const libc::c_char>,
}

impl ExecPtrs {
    fn new(spec: &ExecSpec) -> Self {
        let nul = std::iter::once(std::ptr::null());
        let argv: Vec<_> = spec
            .argv
            .iter()
            .map(|a| a.as_ptr())
            .chain(nul.clone())
            .collect();
        let (envp, inherited) = match &spec.envp {
            Some(env) => (env.ptrs().chain(nul.clone()).collect(), None),
            None => (vec![], Some(crate::environ::inherit())),
        };
        let program = spec
            .program
            .as_ref()
            .map_or(std::ptr::null(), |path| path.as_ptr());
        let sh_argv = [c"/bin/sh".as_ptr(), program]
            .into_iter()
            .chain(argv.iter().skip(1).copied())
            .collect();
        ExecPtrs {
            argv,
            envp,
            inherited,
            sh_argv,
        }
    }

    /// `execve`'s `envp`.
    fn envp(&self) -> *const *const libc::c_char {
        match &self.inherited {
            Some(env) => env.as_ptr(),
            None => self.envp.as_ptr(),
        }
    }
}

/// The child's side of [`fork_exec`]: run [`child_exec`] and, when it
/// returns (the exec failed), report `(stage, errno)` on `wfd` and leave.
///
/// # Safety
/// Only in the child, before anything else.
unsafe fn child_main(
    spec: &ExecSpec,
    fds: &mut ChildFds,
    ptrs: &ExecPtrs,
    rfd: i32,
    wfd: i32,
) -> ! {
    // SAFETY: the caller's contract; only async-signal-safe calls.
    unsafe {
        reset_child_signals();
        libc::close(rfd);
        let (stage, e) = child_exec(spec, fds, ptrs);
        let b = e.to_le_bytes();
        let buf = [stage, b[0], b[1], b[2], b[3]];
        let _ = libc::write(wfd, buf.as_ptr() as *const libc::c_void, buf.len());
        // `_exit` skips the profiling runtime's exit hook, which would
        // leave the child-side failure paths above invisible to
        // coverage (a no-op outside an instrumented build).
        crate::fork::flush_coverage_profile();
        libc::_exit(127)
    }
}

/// Start the child, answering its pid.
///
/// On Linux this is CRuby's `vfork`, as `clone(CLONE_VM | CLONE_VFORK)`
/// onto a stack of its own (the child never returns into the parent's
/// frames): the parent's page tables are not copied, which a `fork(2)` of
/// a large heap pays for on every spawn, and the calling thread waits
/// until the child has exec'd or exited. The child shares the parent's
/// memory and touches only `spec`, `fds` and `ptrs`; all signals stay
/// blocked across the clone so no handler of ours runs in it before
/// `reset_child_signals` has reset them. An instrumented (coverage) build forks
/// instead: a child sharing the counters would write the parent's into
/// its own profile.
#[cfg(all(target_os = "linux", not(coverage)))]
fn start_child(
    spec: &ExecSpec,
    fds: &mut ChildFds,
    ptrs: &ExecPtrs,
    rfd: i32,
    wfd: i32,
) -> std::io::Result<i32> {
    struct Args<'a> {
        spec: &'a ExecSpec,
        fds: &'a mut ChildFds,
        ptrs: &'a ExecPtrs,
        rfd: i32,
        wfd: i32,
    }
    extern "C" fn entry(arg: *mut libc::c_void) -> libc::c_int {
        // SAFETY: `arg` is the `Args` below, alive until the clone
        // returns, which is after this child has exec'd or exited.
        unsafe {
            let a = &mut *(arg as *mut Args);
            child_main(a.spec, a.fds, a.ptrs, a.rfd, a.wfd)
        }
    }
    const STACK_SIZE: usize = 256 * 1024;
    let mut args = Args {
        spec,
        fds,
        ptrs,
        rfd,
        wfd,
    };
    // SAFETY: a fresh private mapping for the child's stack, unmapped once
    // the clone has returned; the mask is restored right after the clone.
    unsafe {
        let stack = libc::mmap(
            std::ptr::null_mut(),
            STACK_SIZE,
            libc::PROT_READ | libc::PROT_WRITE,
            libc::MAP_PRIVATE | libc::MAP_ANONYMOUS | libc::MAP_STACK,
            -1,
            0,
        );
        if stack == libc::MAP_FAILED {
            return Err(std::io::Error::last_os_error());
        }
        let mut all: libc::sigset_t = std::mem::zeroed();
        let mut old: libc::sigset_t = std::mem::zeroed();
        libc::sigfillset(&mut all);
        libc::pthread_sigmask(libc::SIG_SETMASK, &all, &mut old);
        let pid = libc::clone(
            entry,
            (stack as *mut u8).add(STACK_SIZE) as *mut libc::c_void,
            libc::CLONE_VM | libc::CLONE_VFORK | libc::SIGCHLD,
            &mut args as *mut Args as *mut libc::c_void,
        );
        let err = std::io::Error::last_os_error();
        libc::pthread_sigmask(libc::SIG_SETMASK, &old, std::ptr::null_mut());
        libc::munmap(stack, STACK_SIZE);
        if pid < 0 { Err(err) } else { Ok(pid) }
    }
}

/// Start the child with `fork(2)`, answering its pid. Quiesces the
/// process across the fork, as `Process._fork` does (`crate::fork`). This
/// child only `execve`s or `_exit`s, so it never takes these locks itself
/// — holding them keeps the invariant uniform across every `fork(2)` in
/// the tree, so anything added between the fork and the exec cannot
/// reintroduce the hazard.
#[cfg(not(all(target_os = "linux", not(coverage))))]
fn start_child(
    spec: &ExecSpec,
    fds: &mut ChildFds,
    ptrs: &ExecPtrs,
    rfd: i32,
    wfd: i32,
) -> std::io::Result<i32> {
    let guards = crate::fork::prepare(crate::fork::ForkKind::Exec);
    // SAFETY: every lock the child could need is held (`guards`), and
    // everything it touches was prepared pre-fork.
    let pid = unsafe { libc::fork() };
    if pid == 0 {
        // SAFETY: freshly forked, single-threaded.
        unsafe { child_main(spec, fds, ptrs, rfd, wfd) }
    }
    let err = std::io::Error::last_os_error();
    drop(guards);
    if pid < 0 { Err(err) } else { Ok(pid) }
}

/// fork + [`child_exec`], with exec failure reported through a CLOEXEC
/// pipe. Answers the child's pid and, when it could not exec, the
/// `(stage, errno)` it reported — the child is reaped then, so `$?` is
/// CRuby's 127.
fn fork_exec(
    vm: &mut Executor,
    globals: &mut Globals,
    spec: &ExecSpec,
    fds: &mut ChildFds,
) -> Result<(i32, Option<(u8, i32)>)> {
    // Hand our buffered stdout/stderr to the kernel first: the child
    // inherits a copy of the buffer along with the fds, so anything left
    // in it would be written twice (or, once the child execs, land after
    // output the child produced first). CRuby flushes before its forks
    // for the same reason.
    crate::rvalue::io::flush_std_streams();
    // CLOEXEC so a successful execve closes the write end and the
    // parent sees EOF.
    let (rfd, mut wfd) =
        pipe_cloexec().map_err(|err| MonorubyErr::errno_with_msg(&globals.store, &err, "pipe2"))?;
    // Keep the report pipe clear of every fd the redirects touch, or a
    // `dup2` onto its number would send the report somewhere else.
    let max_fd = fds.max_fd();
    if wfd <= max_fd {
        // SAFETY: duplicating our own fd above `max_fd`, close-on-exec.
        let moved = unsafe { libc::fcntl(wfd, libc::F_DUPFD_CLOEXEC, max_fd + 1) };
        if moved >= 0 {
            // SAFETY: the original is ours and replaced by `moved`.
            unsafe { libc::close(wfd) };
            wfd = moved;
        }
    }
    let ptrs = ExecPtrs::new(spec);
    let started = start_child(spec, fds, &ptrs, rfd, wfd);
    // The child has what it execs with (or is a copy of this process):
    // let go of the environment before anything else runs here.
    drop(ptrs);
    let pid = match started {
        Ok(pid) => pid,
        Err(err) => {
            // SAFETY: our own descriptors.
            unsafe {
                libc::close(rfd);
                libc::close(wfd);
            }
            return Err(MonorubyErr::errno_with_msg(&globals.store, &err, "fork"));
        }
    };
    // SAFETY: plain fd syscalls on fds owned here.
    unsafe {
        libc::close(wfd);
        if let Some(slave) = spec.pty_slave() {
            release_pty_slave(slave);
        }
    }
    let mut buf = [0u8; 5];
    let n = loop {
        // SAFETY: reading into a local buffer.
        let n = unsafe { libc::read(rfd, buf.as_mut_ptr() as *mut libc::c_void, buf.len()) };
        if n >= 0 {
            break n;
        }
        let err = std::io::Error::last_os_error();
        if err.raw_os_error() != Some(libc::EINTR) {
            break 0;
        }
        if crate::executor::execute_gc(vm, globals).is_none() {
            unsafe { libc::close(rfd) };
            return Err(vm.take_error());
        }
    };
    // SAFETY: closing our own fd.
    unsafe {
        libc::close(rfd);
    }
    if n < 5 {
        return Ok((pid, None));
    }
    // Exec failed: reap the child so $? carries exit status 127.
    let stage = buf[0];
    let e = i32::from_le_bytes([buf[1], buf[2], buf[3], buf[4]]);
    let mut raw: i32 = 0;
    // SAFETY: waitpid on the child we just forked.
    let r = unsafe { libc::waitpid(pid, &mut raw, 0) };
    if r == pid {
        set_status(vm, globals, raw, pid)?;
    }
    Ok((pid, Some((stage, e))))
}

/// `Process.spawn`: fork + child_exec, reporting exec failure through a
/// CLOEXEC pipe. On failure the child is reaped (so `$?` is the CRuby
/// 127) and the `Errno::*` raised in the parent.
pub(crate) fn do_spawn(vm: &mut Executor, globals: &mut Globals, spec: &ExecSpec) -> Result<i64> {
    spawn_reporting_child(vm, globals, spec)?
}

/// [`do_spawn`], keeping apart the two ways it fails: the outer error
/// is the parent's own (a redirect file that cannot be opened, a bad
/// redirect, a failed fork), the inner one what the child reported back
/// — which `system` turns into `nil` rather than raising.
pub(crate) fn spawn_reporting_child(
    vm: &mut Executor,
    globals: &mut Globals,
    spec: &ExecSpec,
) -> Result<Result<i64>> {
    let mut fds = prepare_child_fds(vm, globals, spec, &[])?;
    Ok(match fork_exec(vm, globals, spec, &mut fds)? {
        (pid, None) => Ok(pid as i64),
        (_, Some((stage, e))) => Err(stage_error(globals, spec, stage, e, false)),
    })
}

/// `IO.popen`'s child: `spec` run with its stdin and/or stdout on fresh
/// pipes (CRuby's `pipe_open`). Answers the pid and this process's ends:
/// the one to read the child's stdout from, the one to write its stdin to.
pub(crate) fn do_popen(
    vm: &mut Executor,
    globals: &mut Globals,
    spec: &ExecSpec,
    readable: bool,
    writable: bool,
) -> Result<(
    i32,
    Option<std::os::fd::OwnedFd>,
    Option<std::os::fd::OwnedFd>,
)> {
    use std::os::fd::{FromRawFd, OwnedFd};
    let pipe = |globals: &Globals| {
        pipe_cloexec()
            .map(|(r, w)| {
                // SAFETY: fresh descriptors, owned from here on.
                unsafe { (OwnedFd::from_raw_fd(r), OwnedFd::from_raw_fd(w)) }
            })
            .map_err(|err| MonorubyErr::errno_with_msg(&globals.store, &err, spec.program_display()))
    };
    use std::os::fd::AsRawFd;
    let stdin_pipe = if writable { Some(pipe(globals)?) } else { None };
    let stdout_pipe = if readable { Some(pipe(globals)?) } else { None };
    let mut extra = vec![];
    if let Some((r, _)) = &stdin_pipe {
        extra.push((0, r.as_raw_fd()));
    }
    if let Some((_, w)) = &stdout_pipe {
        extra.push((1, w.as_raw_fd()));
    }
    let mut fds = prepare_child_fds(vm, globals, spec, &extra)?;
    match fork_exec(vm, globals, spec, &mut fds)? {
        (pid, None) => Ok((pid, stdout_pipe.map(|(r, _)| r), stdin_pipe.map(|(_, w)| w))),
        (_, Some((stage, e))) => Err(stage_error(globals, spec, stage, e, true)),
    }
}

/// `Process.exec`: apply the spec in-process and `execve`. Only returns
/// on failure (raising the `Errno::*`).
pub(crate) fn do_exec(vm: &mut Executor, globals: &mut Globals, spec: &ExecSpec) -> MonorubyErr {
    let mut fds = match prepare_child_fds(vm, globals, spec, &[]) {
        Ok(fds) => fds,
        Err(err) => return err,
    };
    let ptrs = ExecPtrs::new(spec);
    // The new program has no handler for the signal a re-kick is
    // (`scheduler::kicker`), whose default action is to terminate: none
    // from here on, unless the `execve` fails.
    let kicks = crate::scheduler::kicker::suspend();
    // The dispositions are left alone: the `execve` itself puts a signal
    // that is handled back to its default (`SIGPIPE` among them, see
    // `Codegen::install_sigpipe_noop`) and leaves an ignored one ignored,
    // and when it fails the program goes on with the handlers it had.
    let mask = EmptySigmask::new();
    // SAFETY: exec replaces this process; on failure only fd/process
    // state that CRuby also clobbers has changed.
    let (stage, e) = unsafe { child_exec(spec, &mut fds, &ptrs) };
    drop(mask);
    drop(kicks);
    drop(ptrs);
    stage_error(globals, spec, stage, e, false)
}

#[cfg(test)]
mod tests;
