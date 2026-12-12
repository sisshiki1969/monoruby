use num::ToPrimitive;

use super::*;
use crate::codegen::signal_table;

use self::clock_gettime::TimeSpec;

mod clock_gettime;
mod rusage;

//
// Process module
//

pub(super) fn init(globals: &mut Globals) {
    let klass = globals.define_toplevel_module("Process").id();
    globals.define_builtin_module_func(klass, "pid", pid, 0);
    // Share Kernel#fork's implementation: it resets the thread registry
    // in the child and maps an uncaught SystemExit /
    // SignalException in the block to the right process exit, which the
    // old Process-local copy did not.
    globals.define_builtin_module_func(klass, "fork", crate::builtins::kernel::fork, 0);
    // The overridable fork primitive (Ruby 3.1+): `fork` dispatches
    // through `Process._fork` so subclasses/mocks can intercept it.
    globals.define_builtin_module_func(klass, "_fork", process_fork, 0);
    globals.define_builtin(
        klass,
        builtin("daemon", process_daemon, 0)
            .max(2)
            .module_function(),
    );
    globals.define_builtin_module_func(klass, "times", times, 0);
    // The pseudo-terminal pair behind `PTY.open` / `PTY.spawn`
    // (stdlib/pty.rb).
    globals.define_builtin_module_func(klass, "__pty_open", pty_open, 0);
    globals.define_builtin(
        klass,
        builtin("clock_gettime", clock_gettime, 1)
            .max(2)
            .module_function(),
    );
    globals.define_builtin(
        klass,
        builtin("exit!", process_exit_bang, 0)
            .max(1)
            .module_function(),
    );
    globals.define_builtin_module_func(klass, "euid", euid, 0);
    globals.define_builtin_module_func(klass, "last_status", last_status, 0);
    // `waitpid`/`waitpid2` are true aliases (same FuncId), so
    // `Process.method(:waitpid) == Process.method(:wait)` holds.
    globals.define_builtin(
        klass,
        builtin("wait", process_wait, 0)
            .max(2)
            .aliases(&["waitpid"])
            .module_function(),
    );
    globals.define_builtin(
        klass,
        builtin("wait2", process_wait2, 0)
            .max(2)
            .aliases(&["waitpid2"])
            .module_function(),
    );
    globals.define_builtin_module_func(klass, "waitall", process_waitall, 0);
    globals.define_builtin(
        klass,
        builtin("kill", process_kill, 0).rest().module_function(),
    );
    globals.define_builtin_module_func(klass, "getrlimit", process_getrlimit, 1);
    globals.define_builtin(
        klass,
        builtin("setrlimit", process_setrlimit, 2)
            .max(3)
            .module_function(),
    );

    // Process::RLIMIT_* constants for getrlimit / setrlimit (POSIX
    // `<sys/resource.h>` values). MSGQUEUE / NICE / RTPRIO / RTTIME /
    // SIGPENDING and RLIM_SAVED_{CUR,MAX} are Linux extensions and the
    // libc crate only exposes them on Linux targets; they're cfg-gated
    // so the file builds on macOS / BSDs (intended Ruby behaviour stays
    // Linux-only, but the rest of the interpreter compiles for parser /
    // bytecodegen work on non-Linux hosts).
    macro_rules! set_rlim_const {
        ($name:literal, $val:expr) => {
            globals.set_constant_by_str(klass, $name, Value::integer($val as i64));
        };
    }
    set_rlim_const!("RLIMIT_AS", libc::RLIMIT_AS);
    set_rlim_const!("RLIMIT_CORE", libc::RLIMIT_CORE);
    set_rlim_const!("RLIMIT_CPU", libc::RLIMIT_CPU);
    set_rlim_const!("RLIMIT_DATA", libc::RLIMIT_DATA);
    set_rlim_const!("RLIMIT_FSIZE", libc::RLIMIT_FSIZE);
    set_rlim_const!("RLIMIT_MEMLOCK", libc::RLIMIT_MEMLOCK);
    #[cfg(target_os = "linux")]
    set_rlim_const!("RLIMIT_MSGQUEUE", libc::RLIMIT_MSGQUEUE);
    #[cfg(target_os = "linux")]
    set_rlim_const!("RLIMIT_NICE", libc::RLIMIT_NICE);
    set_rlim_const!("RLIMIT_NOFILE", libc::RLIMIT_NOFILE);
    set_rlim_const!("RLIMIT_NPROC", libc::RLIMIT_NPROC);
    set_rlim_const!("RLIMIT_RSS", libc::RLIMIT_RSS);
    #[cfg(target_os = "linux")]
    set_rlim_const!("RLIMIT_RTPRIO", libc::RLIMIT_RTPRIO);
    #[cfg(target_os = "linux")]
    set_rlim_const!("RLIMIT_RTTIME", libc::RLIMIT_RTTIME);
    #[cfg(target_os = "linux")]
    set_rlim_const!("RLIMIT_SIGPENDING", libc::RLIMIT_SIGPENDING);
    set_rlim_const!("RLIMIT_STACK", libc::RLIMIT_STACK);
    set_rlim_const!("RLIM_INFINITY", libc::RLIM_INFINITY);
    #[cfg(target_os = "linux")]
    set_rlim_const!("RLIM_SAVED_CUR", libc::RLIM_SAVED_CUR);
    #[cfg(target_os = "linux")]
    set_rlim_const!("RLIM_SAVED_MAX", libc::RLIM_SAVED_MAX);
    // POSIX identity / process-group / session wrappers. Thin libc
    // passthroughs; each one is a single syscall + Integer wrap.
    // None touches the fork / exec / scheduler machinery.
    globals.define_builtin_module_func(klass, "ppid", process_ppid, 0);
    globals.define_builtin_module_func(klass, "uid", process_uid, 0);
    globals.define_builtin_module_func(klass, "gid", process_gid, 0);
    globals.define_builtin_module_func(klass, "egid", process_egid, 0);
    globals.define_builtin_module_func(klass, "getpgrp", process_getpgrp, 0);
    globals.define_builtin_module_func(klass, "getpgid", process_getpgid, 1);
    globals.define_builtin(
        klass,
        builtin("setpgrp", process_setpgrp, 0).module_function(),
    );
    globals.define_builtin_module_func(klass, "setpgid", process_setpgid, 2);
    globals.define_builtin(
        klass,
        builtin("getsid", process_getsid, 0)
            .max(1)
            .module_function(),
    );
    globals.define_builtin_module_func(klass, "setsid", process_setsid, 0);
    // Scheduling priority (getpriority(2) / setpriority(2)) and the
    // PRIO_* "which" selectors. Pure libc passthroughs.
    globals.define_builtin_module_func(klass, "getpriority", process_getpriority, 2);
    globals.define_builtin_module_func(klass, "setpriority", process_setpriority, 3);
    globals.set_constant_by_str(
        klass,
        "PRIO_PROCESS",
        Value::integer(libc::PRIO_PROCESS as i64),
    );
    globals.set_constant_by_str(klass, "PRIO_PGRP", Value::integer(libc::PRIO_PGRP as i64));
    globals.set_constant_by_str(klass, "PRIO_USER", Value::integer(libc::PRIO_USER as i64));
    // Supplemental group access list (getgroups(2)). `maxgroups`
    // mirrors CRuby's historical fixed cap (65536).
    globals.define_builtin_module_func(klass, "groups", process_groups, 0);
    globals.define_builtin_module_func(klass, "groups=", process_groups_set, 1);
    globals.define_builtin_module_func(klass, "maxgroups", process_maxgroups, 0);
    globals.define_builtin_module_func(klass, "maxgroups=", process_maxgroups_set, 1);
    globals.define_builtin_module_func(klass, "initgroups", process_initgroups, 2);
    globals.define_builtin_module_func(klass, "argv0", process_argv0, 0);
    globals.define_builtin(
        klass,
        builtin("clock_getres", process_clock_getres, 1)
            .max(2)
            .module_function(),
    );
    globals.define_builtin_module_func(klass, "warmup", process_warmup, 0);
    globals.define_builtin_module_func(klass, "setproctitle", process_setproctitle, 1);
    globals.define_builtin_module_func(klass, "uid=", process_uid_set, 1);
    globals.define_builtin_module_func(klass, "gid=", process_gid_set, 1);
    globals.define_builtin_module_func(klass, "euid=", process_euid_set, 1);
    globals.define_builtin_module_func(klass, "egid=", process_egid_set, 1);
    // wait(2) flag constants.
    globals.set_constant_by_str(klass, "WNOHANG", Value::integer(libc::WNOHANG as i64));
    globals.set_constant_by_str(klass, "WUNTRACED", Value::integer(libc::WUNTRACED as i64));
    // clock_gettime(2)/clock_getres(2) clock ids, from libc so each
    // platform gets ITS values (e.g. CLOCK_MONOTONIC is 1 on Linux but
    // 6 on macOS — the old hardcoded Ruby constants were Linux's).
    macro_rules! set_clock_const {
        ($name:literal, $val:expr) => {
            globals.set_constant_by_str(klass, $name, Value::integer($val as i64));
        };
    }
    set_clock_const!("CLOCK_REALTIME", libc::CLOCK_REALTIME);
    set_clock_const!("CLOCK_MONOTONIC", libc::CLOCK_MONOTONIC);
    set_clock_const!("CLOCK_PROCESS_CPUTIME_ID", libc::CLOCK_PROCESS_CPUTIME_ID);
    set_clock_const!("CLOCK_THREAD_CPUTIME_ID", libc::CLOCK_THREAD_CPUTIME_ID);
    set_clock_const!("CLOCK_MONOTONIC_RAW", libc::CLOCK_MONOTONIC_RAW);
    #[cfg(target_os = "linux")]
    {
        set_clock_const!("CLOCK_REALTIME_COARSE", libc::CLOCK_REALTIME_COARSE);
        set_clock_const!("CLOCK_MONOTONIC_COARSE", libc::CLOCK_MONOTONIC_COARSE);
        set_clock_const!("CLOCK_BOOTTIME", libc::CLOCK_BOOTTIME);
        set_clock_const!("CLOCK_REALTIME_ALARM", libc::CLOCK_REALTIME_ALARM);
        set_clock_const!("CLOCK_BOOTTIME_ALARM", libc::CLOCK_BOOTTIME_ALARM);
        set_clock_const!("CLOCK_TAI", libc::CLOCK_TAI);
    }
    #[cfg(target_os = "macos")]
    set_clock_const!("CLOCK_UPTIME_RAW", libc::CLOCK_UPTIME_RAW);
    // `Process::UID` / `Process::GID` (real/effective id accessors) and
    // `Process::Sys` (thin syscall wrappers).
    let uid_mod = globals
        .store
        .define_module_with_identid(IdentId::get_id("UID"), klass)
        .id();
    globals.define_builtin_module_func(uid_mod, "rid", process_uid, 0);
    globals.define_builtin_module_func(uid_mod, "eid", euid, 0);
    let gid_mod = globals
        .store
        .define_module_with_identid(IdentId::get_id("GID"), klass)
        .id();
    globals.define_builtin_module_func(gid_mod, "rid", process_gid, 0);
    globals.define_builtin_module_func(gid_mod, "eid", process_egid, 0);
    let sys_mod = globals
        .store
        .define_module_with_identid(IdentId::get_id("Sys"), klass)
        .id();
    globals.define_builtin_module_func(sys_mod, "getuid", process_uid, 0);
    globals.define_builtin_module_func(sys_mod, "geteuid", euid, 0);
    globals.define_builtin_module_func(sys_mod, "getgid", process_gid, 0);
    globals.define_builtin_module_func(sys_mod, "getegid", process_egid, 0);
    // `Process.exit` / `Process.abort` / `Process.exec` share their
    // Kernel implementations; CRuby exposes both names.
    globals.define_builtin(
        klass,
        builtin("exit", crate::builtins::kernel::exit, 0)
            .max(1)
            .module_function(),
    );
    globals.define_builtin(
        klass,
        builtin("abort", crate::builtins::kernel::abort, 0)
            .max(1)
            .module_function(),
    );
    globals.define_builtin(
        klass,
        builtin("exec", crate::builtins::kernel::exec, 0)
            .rest()
            .module_function(),
    );
    globals.define_builtin(
        klass,
        builtin("spawn", crate::builtins::kernel::spawn, 0)
            .rest()
            .module_function(),
    );

    // Process::Status class — methods defined in Ruby (startup.rb)
    let object_class = globals.store.object_class();
    let status_class = globals.define_class("Status", object_class, klass).id();
    globals.define_builtin(
        status_class,
        builtin("wait", process_status_wait, 0)
            .max(2)
            .class_method(),
    );
    // pidfd_open(2) handle for Process.detach's reaper thread (nil when
    // unavailable), CLOEXEC by construction.
    globals.define_builtin_module_func(klass, "__pidfd_open", process_pidfd_open, 1);
    // The running executable's path (startup.rb points RbConfig's
    // `bindir` at it where there is no /proc/self/exe), nil if unknown.
    globals.define_builtin_module_func(klass, "__executable", process_executable, 0);

    // Signal module
    let signal = globals.define_toplevel_module("Signal").id();
    globals.define_builtin_module_func(signal, "list", signal_list, 0);
    globals.define_builtin_module_func(signal, "signame", signal_signame, 1);
    globals.define_builtin(
        signal,
        builtin("trap", signal_trap, 1).max(2).module_function(),
    );
}

///
/// ### Process.#times
///
/// - times -> Process::Tms
///
/// [https://docs.ruby-lang.org/ja/latest/method/Process/m/times.html]
#[monoruby_builtin]
fn times(vm: &mut Executor, globals: &mut Globals, _lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let tms_class = vm.get_qualified_constant(globals, OBJECT_CLASS, &["Process", "Tms"])?;
    let mut self_rusage = rusage::Rusage::default();
    rusage::getrusage(rusage::RusageWho::Self_, &mut self_rusage);
    let mut child_rusage = rusage::Rusage::default();
    rusage::getrusage(rusage::RusageWho::Children, &mut child_rusage);
    // `Process::Tms` is a Struct (builtins/process.rb), as in CRuby.
    let members = [
        self_rusage.ru_utime.get_f64(),
        self_rusage.ru_stime.get_f64(),
        child_rusage.ru_utime.get_f64(),
        child_rusage.ru_stime.get_f64(),
    ]
    .map(Value::float);
    vm.invoke_method_inner(globals, IdentId::NEW, tms_class, &members, None, None)
}

///
/// ### Process.#pid
///
/// - pid -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/Process/m/pid.html]
#[monoruby_builtin]
fn pid(_vm: &mut Executor, _globals: &mut Globals, _lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::integer(std::process::id() as i64))
}

///
/// ### Process.getrlimit
///
/// - getrlimit(resource) -> [cur_limit, max_limit]
///
/// Thin wrapper over POSIX `getrlimit(2)`. The resource argument is
/// one of the `Process::RLIMIT_*` integer constants; the returned
/// pair is `[soft_limit, hard_limit]` as Integers (`RLIM_INFINITY`
/// shows up as the libc sentinel — `u64::MAX` cast through i64, the
/// shape monoruby uses for the corresponding constant).
///
/// [https://docs.ruby-lang.org/ja/latest/method/Process/m/getrlimit.html]
/// CRuby accepts the resource argument as Integer, Symbol, or
/// String — the Symbol/String form is the bare suffix of the
/// `RLIMIT_*` name (e.g. `:CORE`, `"NOFILE"`). Map them to the
/// corresponding libc constant.
fn coerce_rlimit_resource(val: Value, vm: &mut Executor, globals: &mut Globals) -> Result<i64> {
    if let Some(sym) = val.try_symbol() {
        return rlim_resource_from_name(sym.get_name().as_str());
    }
    if let Some(s) = val.is_rstring()
        && let Ok(s) = std::str::from_utf8(&s)
    {
        return rlim_resource_from_name(s);
    }
    // Non-Symbol/String object: CRuby tries #to_str first (using the
    // result as a resource name when it returns a String) and only then
    // falls back to #to_int.
    if let Some(coerced) = crate::coerce::check_funcall(vm, globals, val, IdentId::TO_STR)?
        && let Some(s) = coerced.is_str()
    {
        return rlim_resource_from_name(s);
    }
    val.num2long(vm, globals)
}

fn rlim_resource_from_name(name: &str) -> Result<i64> {
    // RLIMIT_MSGQUEUE / NICE / RTPRIO / RTTIME / SIGPENDING are Linux
    // extensions; on macOS / BSDs the resource id doesn't exist, so the
    // arms are cfg-gated. The build target stays "Linux x86_64 only" but
    // this lets the file compile on macOS for parser/lexer work.
    let n = match name {
        "AS" => libc::RLIMIT_AS,
        "CORE" => libc::RLIMIT_CORE,
        "CPU" => libc::RLIMIT_CPU,
        "DATA" => libc::RLIMIT_DATA,
        "FSIZE" => libc::RLIMIT_FSIZE,
        "MEMLOCK" => libc::RLIMIT_MEMLOCK,
        #[cfg(target_os = "linux")]
        "MSGQUEUE" => libc::RLIMIT_MSGQUEUE,
        #[cfg(target_os = "linux")]
        "NICE" => libc::RLIMIT_NICE,
        "NOFILE" => libc::RLIMIT_NOFILE,
        "NPROC" => libc::RLIMIT_NPROC,
        "RSS" => libc::RLIMIT_RSS,
        #[cfg(target_os = "linux")]
        "RTPRIO" => libc::RLIMIT_RTPRIO,
        #[cfg(target_os = "linux")]
        "RTTIME" => libc::RLIMIT_RTTIME,
        #[cfg(target_os = "linux")]
        "SIGPENDING" => libc::RLIMIT_SIGPENDING,
        "STACK" => libc::RLIMIT_STACK,
        other => {
            return Err(MonorubyErr::argumenterr(format!(
                "invalid resource name: {}",
                other
            )));
        }
    };
    Ok(n as i64)
}

#[monoruby_builtin]
fn process_getrlimit(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let resource = coerce_rlimit_resource(lfp.arg(0), vm, globals)?;
    let mut rlim: libc::rlimit = unsafe { std::mem::zeroed() };
    // `getrlimit`'s resource argument type differs by libc target:
    // glibc uses `__rlimit_resource_t` (u32), macOS uses `c_int`. `as _`
    // defers to the function signature so both targets compile.
    let rc = unsafe { libc::getrlimit(resource as _, &mut rlim) };
    if rc != 0 {
        let err = std::io::Error::last_os_error();
        return Err(MonorubyErr::errno_with_msg(
            &globals.store,
            &err,
            "getrlimit",
        ));
    }
    Ok(Value::array_from_vec(vec![
        Value::integer(rlim.rlim_cur as i64),
        Value::integer(rlim.rlim_max as i64),
    ]))
}

///
/// ### Process.setrlimit
///
/// - setrlimit(resource, cur_limit, max_limit = cur_limit) -> nil
///
/// Thin wrapper over POSIX `setrlimit(2)`. When `max_limit` is
/// omitted, the soft limit is used for both arms (CRuby contract).
///
/// [https://docs.ruby-lang.org/ja/latest/method/Process/m/setrlimit.html]
#[monoruby_builtin]
fn process_setrlimit(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let resource = coerce_rlimit_resource(lfp.arg(0), vm, globals)?;
    let cur = lfp.arg(1).coerce_to_int_i64(vm, globals)? as libc::rlim_t;
    let max = if let Some(v) = lfp.try_arg(2).filter(|v| !v.is_nil()) {
        v.num2long(vm, globals)? as libc::rlim_t
    } else {
        cur
    };
    let rlim = libc::rlimit {
        rlim_cur: cur,
        rlim_max: max,
    };
    let rc = unsafe { libc::setrlimit(resource as _, &rlim) };
    if rc != 0 {
        let err = std::io::Error::last_os_error();
        return Err(MonorubyErr::errno_with_msg(
            &globals.store,
            &err,
            "setrlimit",
        ));
    }
    Ok(Value::nil())
}

///
/// ### Process.#exit!
///
/// - exit!(status = false) -> ()
///
/// Exits the process immediately without running at_exit handlers.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Process/m/exit=21.html]
#[monoruby_builtin]
fn process_exit_bang(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let status = if let Some(arg0) = lfp.try_arg(0) {
        if let Some(i) = arg0.try_fixnum() {
            i as i32
        } else {
            match arg0.as_bool() {
                true => 0,
                false => 1,
            }
        }
    } else {
        1
    };
    std::process::exit(status);
}

///
/// ### Process.#clock_gettime
///
/// - clock_gettime(clock_id, unit=:float_second) -> Float | Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/Process/m/clock_gettime.html]
#[monoruby_builtin]
fn clock_gettime(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    // `nil` (or an omitted unit) selects the default :float_second.
    let unit = match lfp.try_arg(1).filter(|v| !v.is_nil()) {
        Some(arg1) => match arg1.try_symbol() {
            Some(id) => id,
            None => {
                return Err(MonorubyErr::argumenterr(format!(
                    "unexpected unit: {}",
                    arg1.to_s(&globals.store)
                )));
            }
        },
        None => IdentId::FLOAT_SECOND,
    };
    let mut tp = TimeSpec::default();
    let clk_id = lfp.arg(0).num2long(vm, globals)? as i32;
    if let Err(errno) = clock_gettime::clock_gettime(clk_id, &mut tp) {
        return Err(MonorubyErr::runtimeerr(format!(
            "clock_gettime failed: errno {}",
            errno
        )));
    }
    Ok(match unit {
        IdentId::FLOAT_SECOND => Value::float(tp.nanosec().to_f64().unwrap() / 1_000_000_000.0),
        IdentId::FLOAT_MILLISECOND => Value::float(tp.nanosec().to_f64().unwrap() / 1_000_000.0),
        IdentId::FLOAT_MICROSECOND => Value::float(tp.nanosec().to_f64().unwrap() / 1000.0),
        IdentId::SECOND => Value::integer(tp.sec()),
        IdentId::MILLISECOND => Value::integer(tp.millisec()),
        IdentId::MICROSECOND => Value::integer(tp.microsec()),
        IdentId::NANOSECOND => Value::integer(tp.nanosec()),
        _ => {
            return Err(MonorubyErr::argumenterr(format!(
                "unexpected unit: {}",
                lfp.arg(1).to_s(&globals.store)
            )));
        }
    })
}

///
/// ### Process.euid
///
/// - euid -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/Process/m/euid.html]
#[monoruby_builtin]
fn euid(_vm: &mut Executor, _globals: &mut Globals, _lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // SAFETY: geteuid is a POSIX system call that is safe to call.
    let uid = unsafe { libc::geteuid() };
    Ok(Value::integer(uid as i64))
}

// --- POSIX identity / process-group / session wrappers ---------------
//
// Thin libc passthroughs. Each one is a single syscall + Integer wrap;
// none touches the fork / exec / scheduler machinery.

#[monoruby_builtin]
fn process_ppid(
    _vm: &mut Executor,
    _globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    // SAFETY: getppid never fails.
    Ok(Value::integer(unsafe { libc::getppid() } as i64))
}

#[monoruby_builtin]
fn process_uid(
    _vm: &mut Executor,
    _globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    // SAFETY: getuid never fails.
    Ok(Value::integer(unsafe { libc::getuid() } as i64))
}

#[monoruby_builtin]
fn process_gid(
    _vm: &mut Executor,
    _globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    // SAFETY: getgid never fails.
    Ok(Value::integer(unsafe { libc::getgid() } as i64))
}

#[monoruby_builtin]
fn process_egid(
    _vm: &mut Executor,
    _globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    // SAFETY: getegid never fails.
    Ok(Value::integer(unsafe { libc::getegid() } as i64))
}

#[monoruby_builtin]
fn process_getpgrp(
    _vm: &mut Executor,
    _globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    // SAFETY: getpgrp never fails on Linux.
    Ok(Value::integer(unsafe { libc::getpgrp() } as i64))
}

#[monoruby_builtin]
fn process_getpgid(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let pid = lfp.arg(0).num2long(vm, globals)?;
    // SAFETY: getpgid is a POSIX syscall; only failure mode is ESRCH.
    let pgid = unsafe { libc::getpgid(pid as libc::pid_t) };
    if pgid < 0 {
        let err = std::io::Error::last_os_error();
        return Err(sys_fail(&globals.store, &err));
    }
    Ok(Value::integer(pgid as i64))
}

#[monoruby_builtin]
fn process_setpgrp(
    _vm: &mut Executor,
    globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    // CRuby's `Process.setpgrp` is `setpgid(0, 0)`.
    let rc = unsafe { libc::setpgid(0, 0) };
    if rc != 0 {
        let err = std::io::Error::last_os_error();
        return Err(sys_fail(&globals.store, &err));
    }
    Ok(Value::integer(0))
}

#[monoruby_builtin]
fn process_setpgid(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let pid = lfp.arg(0).num2long(vm, globals)?;
    let pgid = lfp.arg(1).num2long(vm, globals)?;
    let rc = unsafe { libc::setpgid(pid as libc::pid_t, pgid as libc::pid_t) };
    if rc != 0 {
        let err = std::io::Error::last_os_error();
        return Err(sys_fail(&globals.store, &err));
    }
    Ok(Value::integer(0))
}

#[monoruby_builtin]
fn process_getsid(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let pid = if let Some(arg) = lfp.try_arg(0).filter(|v| !v.is_nil()) {
        arg.num2long(vm, globals)?
    } else {
        0
    };
    let sid = unsafe { libc::getsid(pid as libc::pid_t) };
    if sid < 0 {
        let err = std::io::Error::last_os_error();
        return Err(sys_fail(&globals.store, &err));
    }
    Ok(Value::integer(sid as i64))
}

#[monoruby_builtin]
fn process_setsid(
    _vm: &mut Executor,
    globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let sid = unsafe { libc::setsid() };
    if sid < 0 {
        let err = std::io::Error::last_os_error();
        return Err(sys_fail(&globals.store, &err));
    }
    Ok(Value::integer(sid as i64))
}

///
/// ### Process.getpriority
///
/// - getpriority(which, who) -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/Process/m/getpriority.html]
#[monoruby_builtin]
fn process_getpriority(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let which = lfp.arg(0).num2long(vm, globals)? as i32;
    let who = lfp.arg(1).num2long(vm, globals)? as u32;
    // getpriority may legitimately return -1, so we must clear errno
    // first and re-read it to distinguish that from an error. `as _` for
    // the `which` arg defers to the libc signature (`__priority_which_t`
    // on glibc, `c_int` on macOS). errno is cleared portably by writing
    // back through `set_errno` (libc::set_errno is unstable, so we go via
    // a direct write to the per-platform location).
    unsafe {
        clear_errno();
        let prio = libc::getpriority(which as _, who);
        let errno = std::io::Error::last_os_error().raw_os_error().unwrap_or(0);
        if prio == -1 && errno != 0 {
            let err = std::io::Error::from_raw_os_error(errno);
            return Err(sys_fail(&globals.store, &err));
        }
        Ok(Value::integer(prio as i64))
    }
}

/// Reset the calling thread's `errno` to 0. Needed before functions like
/// `getpriority(2)` that overload `-1` as both a legitimate return value
/// and an error indicator: callers must observe `errno` to disambiguate.
///
/// glibc exposes `__errno_location()`; macOS / BSDs use `__error()`. The
/// `libc` crate exposes both as `extern "C"` shims under those names, so
/// we cfg-gate the call.
#[inline]
unsafe fn clear_errno() {
    #[cfg(target_os = "linux")]
    {
        unsafe { *libc::__errno_location() = 0 };
    }
    #[cfg(not(target_os = "linux"))]
    {
        unsafe { *libc::__error() = 0 };
    }
}

///
/// ### Process.setpriority
///
/// - setpriority(which, who, prio) -> 0
///
/// [https://docs.ruby-lang.org/ja/latest/method/Process/m/setpriority.html]
#[monoruby_builtin]
fn process_setpriority(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let which = lfp.arg(0).num2long(vm, globals)? as i32;
    let who = lfp.arg(1).num2long(vm, globals)? as u32;
    let prio = lfp.arg(2).num2long(vm, globals)? as i32;
    let res = unsafe { libc::setpriority(which as _, who, prio) };
    if res < 0 {
        let err = std::io::Error::last_os_error();
        return Err(sys_fail(&globals.store, &err));
    }
    Ok(Value::integer(0))
}

///
/// ### Process.groups
///
/// - groups -> [Integer]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Process/m/groups.html]
#[monoruby_builtin]
fn process_groups(
    _vm: &mut Executor,
    globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    current_groups(globals)
}

/// The supplementary group list, getgroups(2).
fn current_groups(globals: &Globals) -> Result<Value> {
    // First call with size 0 returns the number of supplementary
    // groups; then read them into a sized buffer.
    let count = unsafe { libc::getgroups(0, std::ptr::null_mut()) };
    if count < 0 {
        let err = std::io::Error::last_os_error();
        return Err(sys_fail(&globals.store, &err));
    }
    let mut buf: Vec<libc::gid_t> = vec![0; count as usize];
    let n = unsafe { libc::getgroups(count, buf.as_mut_ptr()) };
    if n < 0 {
        let err = std::io::Error::last_os_error();
        return Err(sys_fail(&globals.store, &err));
    }
    let elems: Vec<Value> = buf[..n as usize]
        .iter()
        .map(|g| Value::integer(*g as i64))
        .collect();
    Ok(Value::array_from_vec(elems))
}

///
/// ### Process.initgroups
///
/// - initgroups(username, gid) -> [Integer]
///
/// initgroups(3): the supplementary group list from the group database
/// for `username`, plus `gid`; answers the new `Process.groups`. As in
/// CRuby the group is converted first (a name is looked up, anything else
/// is `NUM2GIDT`), then the user name (`StringValueCStr`), and a refusal
/// is the bare `Errno` (`rb_sys_fail(0)`).
///
/// [https://docs.ruby-lang.org/ja/latest/method/Process/m/initgroups.html]
#[monoruby_builtin]
fn process_initgroups(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let gid = obtain_gid(vm, globals, lfp.arg(1))?;
    let user = lfp.arg(0).coerce_to_rstring(vm, globals)?;
    user.check_c_str()?;
    let user = std::ffi::CString::new(user.as_bytes()).unwrap();
    // SAFETY: `user` is a NUL-terminated C string that outlives the call.
    let rc = unsafe { libc::initgroups(user.as_ptr(), gid as _) };
    if rc != 0 {
        let err = std::io::Error::last_os_error();
        return Err(sys_fail(&globals.store, &err));
    }
    current_groups(globals)
}

/// CRuby's `rb_sys_fail(0)`: the `Errno` of *err* with the bare
/// description as its message.
fn sys_fail(store: &Store, err: &std::io::Error) -> MonorubyErr {
    MonorubyErr::from_io_err(store, err, crate::globals::errno_description(err))
}

/// CRuby's `OBJ2GID`: a Fixnum, or anything that does not convert to a
/// String, is a number (`NUM2GIDT`); a String names a group.
fn obtain_gid(vm: &mut Executor, globals: &mut Globals, v: Value) -> Result<libc::gid_t> {
    let name = if v.try_fixnum().is_some() {
        None
    } else {
        v.check_string_type(vm, globals)?
    };
    let Some(name) = name else {
        return Ok(crate::builtins::spawn::num2uint(vm, globals, v)? as libc::gid_t);
    };
    let name = name.as_rstring_inner();
    name.check_c_str()?;
    let c = std::ffi::CString::new(name.as_bytes()).unwrap();
    // SAFETY: getgrnam returns a pointer to a static group entry or NULL,
    // and the entry is read before anything else can overwrite it.
    let gid = unsafe {
        let g = libc::getgrnam(c.as_ptr());
        (!g.is_null()).then(|| (*g).gr_gid)
    };
    gid.ok_or_else(|| {
        MonorubyErr::argumenterr(format!(
            "can't find group for {}",
            String::from_utf8_lossy(name.as_bytes())
        ))
    })
}

///
/// ### Process.maxgroups
///
/// - maxgroups -> Integer
///
/// CRuby reports a fixed historical cap (65536); the value is only
/// advisory and not enforced.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Process/m/maxgroups.html]
#[monoruby_builtin]
fn process_maxgroups(
    _vm: &mut Executor,
    _globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(Value::integer(
        MAXGROUPS.load(std::sync::atomic::Ordering::Relaxed),
    ))
}

/// The `Process.maxgroups` cap. CRuby keeps this as interpreter-local
/// state seeded with 65536; the setter just validates and stores.
static MAXGROUPS: std::sync::atomic::AtomicI64 = std::sync::atomic::AtomicI64::new(65536);

///
/// ### Process.maxgroups=
///
/// - maxgroups = Integer
///
#[monoruby_builtin]
fn process_maxgroups_set(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let n = lfp.arg(0).num2long(vm, globals)?;
    if n <= 0 {
        return Err(MonorubyErr::argumenterr(format!(
            "maxgroups {n} should be positive"
        )));
    }
    // CRuby clamps to its historical 65536 cap.
    let n = n.min(65536);
    MAXGROUPS.store(n, std::sync::atomic::Ordering::Relaxed);
    Ok(Value::integer(n))
}

///
/// ### Process.groups=
///
/// - groups = [Integer] -> [Integer]
///
/// setgroups(2): replace the supplementary group access list.
#[monoruby_builtin]
fn process_groups_set(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let arg = lfp.arg(0);
    let ary = arg.expect_array_ty(globals)?;
    let mut gids: Vec<libc::gid_t> = Vec::with_capacity(ary.len());
    for v in ary.iter() {
        let gid = if let Some(name) = v.is_str() {
            match gid_by_name(name) {
                Some(gid) => gid,
                None => {
                    return Err(MonorubyErr::argumenterr(format!(
                        "can't find group for {name}"
                    )));
                }
            }
        } else {
            v.coerce_to_int_i64(vm, globals)? as libc::gid_t
        };
        gids.push(gid);
    }
    // SAFETY: setgroups reads `gids.len()` gid_t values from the pointer.
    let rc = unsafe { libc::setgroups(gids.len() as _, gids.as_ptr()) };
    if rc != 0 {
        let err = std::io::Error::last_os_error();
        return Err(MonorubyErr::errno_with_msg(
            &globals.store,
            &err,
            "setgroups",
        ));
    }
    Ok(arg)
}

/// ### Process.wait / Process.waitpid
///
/// - wait(pid = -1, flags = 0) -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/Process/m/wait.html]
#[monoruby_builtin]
fn process_wait(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let Some((pid, status)) = do_waitpid(vm, globals, lfp)? else {
        // Nothing was reaped: `WNOHANG` with no child ready, or a fiber
        // scheduler's `#process_wait` answering nil. `$?` is forgotten,
        // as in CRuby's `proc_wait`.
        crate::scheduler::clear_last_status(vm);
        return Ok(Value::nil());
    };
    crate::scheduler::set_last_status(vm, status);
    Ok(Value::integer(pid as i64))
}

/// ### Process.wait2 / Process.waitpid2
///
/// - wait2(pid = -1, flags = 0) -> [Integer, Process::Status]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Process/m/wait2.html]
#[monoruby_builtin]
fn process_wait2(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let Some((pid, status)) = do_waitpid(vm, globals, lfp)? else {
        // Nothing was reaped; see `process_wait`.
        crate::scheduler::clear_last_status(vm);
        return Ok(Value::nil());
    };
    crate::scheduler::set_last_status(vm, status);
    Ok(Value::array_from_vec(vec![
        Value::integer(pid as i64),
        status,
    ]))
}

fn do_waitpid(vm: &mut Executor, globals: &mut Globals, lfp: Lfp) -> Result<Option<(i32, Value)>> {
    let pid = if let Some(arg) = lfp.try_arg(0) {
        arg.num2long(vm, globals)? as i32
    } else {
        -1
    };
    let flags = if let Some(arg) = lfp.try_arg(1).filter(|v| !v.is_nil()) {
        arg.num2long(vm, globals)? as i32
    } else {
        0
    };
    waitpid_status(vm, globals, pid, flags).map(|r| r.map(|(pid, _, status)| (pid, status)))
}

/// CRuby's `rb_process_status_wait` asking the fiber scheduler first: in
/// a non-blocking fiber with a scheduler that answers `#process_wait`,
/// waiting for a child is the scheduler's business
/// (`rb_fiber_scheduler_process_wait`), and `Some` holds whatever it
/// answered. Nothing is checked here, as in CRuby, because every caller
/// reads that answer its own way. `None` means nobody was asked: a
/// blocking fiber, no scheduler, no such hook (it is optional, through
/// `rb_check_funcall`), or `WNOHANG`, which does not block and so never
/// asks.
pub(crate) fn scheduler_process_wait(
    vm: &mut Executor,
    globals: &mut Globals,
    pid: i32,
    flags: i32,
) -> Result<Option<Value>> {
    if flags & libc::WNOHANG != 0 || vm.is_fiber_blocking() {
        return Ok(None);
    }
    let Some(scheduler) = crate::builtins::thread_fiber_scheduler(vm) else {
        return Ok(None);
    };
    crate::value::coerce::check_funcall_args(
        vm,
        globals,
        scheduler,
        IdentId::get_id("process_wait"),
        &[Value::integer(pid as i64), Value::integer(flags as i64)],
    )
}

/// The raw wait status and the pid of the `Process::Status` the hook
/// answered with, read as CRuby's `rb_check_typeddata` reads it
/// (`rb_f_system`, and `rb_waitpid` once it has taken `nil` out):
/// anything that is not a Status, `nil` included, is a TypeError. One
/// that was never initialized reads as zeroes, like CRuby's freshly
/// allocated one.
pub(crate) fn hooked_status_fields(
    vm: &mut Executor,
    globals: &mut Globals,
    answer: Value,
) -> Result<(i32, i32)> {
    let class = vm
        .get_qualified_constant(globals, OBJECT_CLASS, &["Process", "Status"])?
        .as_class()
        .id();
    if !answer.is_kind_of(&globals.store, class) {
        return Err(MonorubyErr::typeerr(format!(
            "wrong argument type {} (expected Process::Status)",
            answer.builtin_class_name(&globals.store)
        )));
    }
    Ok((
        status_field(globals, answer, "/__status"),
        status_field(globals, answer, "/__pid"),
    ))
}

/// A field of a `Process::Status` (a hidden instance variable; 0 where
/// it was never set).
fn status_field(globals: &Globals, status: Value, name: &str) -> i32 {
    globals
        .store
        .get_ivar(status, IdentId::get_id(name))
        .and_then(|v| v.try_fixnum())
        .unwrap_or(0) as i32
}

/// What the hook answered, read as `rb_waitpid` reads it (`Process.wait`
/// and its relatives).
enum Hooked {
    /// `nil`: no child was reaped, and `$?` is left alone.
    Nothing,
    /// A Status whose pid is -1 carries the errno of a `waitpid(2)` that
    /// failed rather than a child, as `Process::Status.wait` makes one:
    /// `ECHILD` when there is nothing to wait for, `EINVAL` for flags
    /// the kernel refuses.
    Failed(i32),
    /// The reaped pid, its raw wait status, and the Status itself, which
    /// is what `$?` becomes, as in `rb_waitpid`.
    Reaped(i32, i32, Value),
}

/// A `Process::Status` over a raw `wait(2)` status word and the pid it
/// came from, as every wait here makes one.
fn new_status(vm: &mut Executor, globals: &mut Globals, raw: i32, pid: i32) -> Result<Value> {
    let status_class = vm.get_qualified_constant(globals, OBJECT_CLASS, &["Process", "Status"])?;
    vm.invoke_method_inner(
        globals,
        IdentId::get_id("__new"),
        status_class,
        &[Value::integer(raw as i64), Value::integer(pid as i64)],
        None,
        None,
    )
}

fn hooked_waitpid(vm: &mut Executor, globals: &mut Globals, answer: Value) -> Result<Hooked> {
    if answer.is_nil() {
        return Ok(Hooked::Nothing);
    }
    let (raw, pid) = hooked_status_fields(vm, globals, answer)?;
    if pid == -1 {
        return Ok(Hooked::Failed(status_field(globals, answer, "/__errno")));
    }
    Ok(Hooked::Reaped(pid, raw, answer))
}

/// The `Errno` of a `waitpid(2)` that failed, as the native path raises
/// it (CRuby's `rb_sys_fail(0)`: the message is the errno's alone).
fn wait_error(globals: &Globals, errno: i32) -> MonorubyErr {
    let err = std::io::Error::from_raw_os_error(errno);
    let msg = crate::builtins::errno::strerror(errno);
    MonorubyErr::from_io_err(&globals.store, &err, msg)
}

/// `Kernel#system`'s wait for its child: the raw wait status and the
/// `Process::Status` to put in `$?`. CRuby's `rb_f_system` asks the
/// scheduler and reads the answer itself, so `nil` from the hook is a
/// TypeError here, where `Process.wait` takes it for "no child".
pub(super) fn system_wait(
    vm: &mut Executor,
    globals: &mut Globals,
    pid: i32,
) -> Result<Option<(i32, Value)>> {
    if let Some(answer) = scheduler_process_wait(vm, globals, pid, 0)? {
        let (raw, _) = hooked_status_fields(vm, globals, answer)?;
        return Ok(Some((raw, answer)));
    }
    Ok(waitpid_status(vm, globals, pid, 0)?.map(|(_, raw, status)| (raw, status)))
}

/// `IO#close`'s wait for a popen child, and so the backtick's (CRuby's
/// `rb_io_close`, through `rb_waitpid`): the raw wait status and the
/// `Process::Status` for `$?`, or `None` where there is none to set,
/// which is a hook answering `nil` (nothing was reaped) or a Status that
/// carries an errno rather than a child. The scheduler's `#process_wait`
/// takes the wait when there is one; otherwise `waitpid(2)` runs with the
/// GVL released, since it lasts as long as the child does.
pub(crate) fn wait_popen_child(
    vm: &mut Executor,
    globals: &mut Globals,
    pid: u32,
) -> Result<Option<(i32, Value)>> {
    if let Some(answer) = scheduler_process_wait(vm, globals, pid as i32, 0)? {
        return Ok(match hooked_waitpid(vm, globals, answer)? {
            Hooked::Nothing | Hooked::Failed(_) => None,
            Hooked::Reaped(_, raw, status) => Some((raw, status)),
        });
    }
    let raw = crate::scheduler::without_gvl(vm, move || crate::value::rvalue::io::reap_child(pid));
    Ok(Some((raw, new_status(vm, globals, raw, pid as i32)?)))
}

/// `waitpid(2)` with the GVL released, retried across `EINTR` after the
/// VM poll point ran: the reaped pid, the raw wait status and it as a
/// `Process::Status`, or `None` under `WNOHANG` with nothing to reap.
/// `Process.wait` and `Kernel#system` (its spawn path) share it.
pub(super) fn waitpid_status(
    vm: &mut Executor,
    globals: &mut Globals,
    pid: i32,
    flags: i32,
) -> Result<Option<(i32, i32, Value)>> {
    if let Some(answer) = scheduler_process_wait(vm, globals, pid, flags)? {
        return match hooked_waitpid(vm, globals, answer)? {
            Hooked::Nothing => Ok(None),
            Hooked::Failed(errno) => Err(wait_error(globals, errno)),
            Hooked::Reaped(pid, raw, status) => Ok(Some((pid, raw, status))),
        };
    }
    let mut status: i32 = 0;
    let ret = loop {
        // SAFETY: waitpid is a POSIX system call; `status` is a stack
        // slot, so the GVL-less region touches no interpreter state.
        let mut wait = || {
            let ret = unsafe { libc::waitpid(pid, &mut status, flags) };
            (ret, std::io::Error::last_os_error())
        };
        // `WNOHANG` never blocks, so it is not worth letting go of the GVL.
        let (ret, err) = if flags & libc::WNOHANG != 0 {
            wait()
        } else {
            crate::scheduler::without_gvl(vm, wait)
        };
        if ret != -1 {
            break ret;
        }
        // Signal handlers are installed without SA_RESTART, so a signal
        // delivered while blocked in waitpid EINTRs it. Run the VM poll
        // point (raise the converted SignalException, or run the trap
        // handler) and retry the wait, matching CRuby.
        if err.raw_os_error() == Some(libc::EINTR) {
            if crate::executor::execute_gc(vm, globals).is_none() {
                return Err(vm.take_error());
            }
            continue;
        }
        // Map the OS errno to the proper `Errno::E*` (a SystemCallError),
        // matching CRuby — e.g. `Errno::ECHILD` ("No child processes") when
        // there is no child to reap, rather than a bare RuntimeError.
        let msg = match err.raw_os_error() {
            Some(errno) => crate::builtins::errno::strerror(errno),
            None => err.to_string(),
        };
        return Err(MonorubyErr::from_io_err(&globals.store, &err, msg));
    };
    if ret == 0 {
        // WNOHANG with running (not-yet-exited) children.
        return Ok(None);
    }
    let status_class = vm.get_qualified_constant(globals, OBJECT_CLASS, &["Process", "Status"])?;
    let status_obj = vm.invoke_method_inner(
        globals,
        IdentId::get_id("__new"),
        status_class,
        &[Value::integer(status as i64), Value::integer(ret as i64)],
        None,
        None,
    )?;
    Ok(Some((ret, status, status_obj)))
}

///
/// ### Process::Status.wait
///
/// - Process::Status.wait(pid = -1, flags = 0) -> Process::Status | nil
///
/// Like `Process.wait2`, but does NOT touch `$?`, and never raises for a
/// `waitpid(2)` that failed: with no children, or with flags the kernel
/// refuses, it returns a Status whose pid is -1 and which carries the
/// errno. With WNOHANG and no ready child it returns nil.
#[monoruby_builtin]
fn process_status_wait(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let pid = match lfp.try_arg(0) {
        Some(v) => v.num2long(vm, globals)? as i32,
        None => -1,
    };
    let flags = match lfp.try_arg(1) {
        Some(v) => v.num2long(vm, globals)? as i32,
        None => 0,
    };
    // Whatever the scheduler's hook answers is this method's answer:
    // CRuby's `rb_process_status_waitv` hands it back unchecked, and so
    // a scheduler that answers something else than a Status is only
    // found out by the callers that do check (`Kernel#system`,
    // `Process.wait`).
    if let Some(answer) = scheduler_process_wait(vm, globals, pid, flags)? {
        return Ok(answer);
    }
    let mut raw: i32 = 0;
    // The reaped pid (0 under `WNOHANG` with no child ready), or the
    // errno of a `waitpid(2)` that failed.
    let ret = loop {
        // SAFETY: waitpid is a POSIX system call; `raw` is a stack slot,
        // so the GVL-less region touches no interpreter state.
        let mut wait = || {
            let ret = unsafe { libc::waitpid(pid, &mut raw, flags) };
            (ret, std::io::Error::last_os_error())
        };
        // `WNOHANG` never blocks, so it is not worth letting go of the GVL.
        let (ret, err) = if flags & libc::WNOHANG != 0 {
            wait()
        } else {
            crate::scheduler::without_gvl(vm, wait)
        };
        if ret != -1 {
            break Ok(ret);
        }
        match err.raw_os_error() {
            Some(libc::EINTR) => {
                if crate::executor::execute_gc(vm, globals).is_none() {
                    return Err(vm.take_error());
                }
            }
            // This method never raises for a `waitpid(2)` that failed
            // (CRuby's `rb_process_status_wait`): the errno travels in a
            // Status whose pid is -1 — `ECHILD` with no child to wait
            // for, `EINVAL` for flags the kernel refuses — and
            // `Process.wait` is who raises it.
            errno => break Err(errno.unwrap_or(0)),
        }
    };
    let (raw, pid, errno) = match ret {
        Ok(0) => return Ok(Value::nil()),
        Ok(pid) => (raw, pid, 0),
        Err(errno) => (0, -1, errno),
    };
    let status_class = vm.get_qualified_constant(globals, OBJECT_CLASS, &["Process", "Status"])?;
    vm.invoke_method_inner(
        globals,
        IdentId::get_id("__new"),
        status_class,
        &[
            Value::integer(raw as i64),
            Value::integer(pid as i64),
            Value::integer(errno as i64),
        ],
        None,
        None,
    )
}

///
/// ### Process.__pidfd_open(pid) -> Integer | nil
///
/// pidfd_open(2) (Linux 5.3+): a pollable fd that becomes readable when
/// the process exits. Backs `Process.detach`'s reaper thread. CLOEXEC
/// by construction. nil when the syscall is unavailable or fails.
#[monoruby_builtin]
fn process_pidfd_open(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let _pid = lfp.arg(0).num2long(vm, globals)?;
    #[cfg(target_os = "linux")]
    {
        // SAFETY: raw syscall with plain integer args.
        let fd = unsafe { libc::syscall(libc::SYS_pidfd_open, _pid, 0u32) };
        if fd >= 0 {
            return Ok(Value::integer(fd));
        }
    }
    Ok(Value::nil())
}

///
/// ### Process.last_status
///
/// - last_status -> Process::Status | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Process/m/last_status.html]
#[monoruby_builtin]
fn last_status(
    vm: &mut Executor,
    _globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(crate::scheduler::last_status(vm).unwrap_or_default())
}

/// Canonical signal name ↔ host signo table, built from the running
/// platform's `libc` constants so the numbers match the OS — and therefore
/// CRuby on the same OS. `Signal.list`, `Signal.signame`, `Signal.trap`, and
/// `Process.kill` all derive from this single source of truth, so a name like
/// "USR1" resolves to 10 on Linux and 30 on macOS, exactly what the kernel's
/// `sigaction`/`kill` (and the host-keyed `signal_table`) expect.
///
/// Aliases (IOT=ABRT, CLD=CHLD, POLL=IO) and platform-specific names
/// (Linux-only PWR; macOS/BSD-only EMT/INFO) are cfg-gated to mirror each
/// platform's CRuby `Signal.list`. Canonical names precede their aliases so
/// `signal_number_to_name` reports the name CRuby uses. SIGSTKFLT is
/// deliberately omitted (CRuby 4.0 does not expose it; see
/// `signal_list_no_stkflt`).
const SIGNAL_TABLE: &[(&str, i32)] = &[
    ("EXIT", 0),
    ("HUP", libc::SIGHUP),
    ("INT", libc::SIGINT),
    ("QUIT", libc::SIGQUIT),
    ("ILL", libc::SIGILL),
    ("TRAP", libc::SIGTRAP),
    ("ABRT", libc::SIGABRT),
    ("IOT", libc::SIGABRT),
    ("FPE", libc::SIGFPE),
    ("KILL", libc::SIGKILL),
    ("BUS", libc::SIGBUS),
    ("SEGV", libc::SIGSEGV),
    ("SYS", libc::SIGSYS),
    ("PIPE", libc::SIGPIPE),
    ("ALRM", libc::SIGALRM),
    ("TERM", libc::SIGTERM),
    ("URG", libc::SIGURG),
    ("STOP", libc::SIGSTOP),
    ("TSTP", libc::SIGTSTP),
    ("CONT", libc::SIGCONT),
    ("CHLD", libc::SIGCHLD),
    ("CLD", libc::SIGCHLD),
    ("TTIN", libc::SIGTTIN),
    ("TTOU", libc::SIGTTOU),
    ("XCPU", libc::SIGXCPU),
    ("XFSZ", libc::SIGXFSZ),
    ("VTALRM", libc::SIGVTALRM),
    ("PROF", libc::SIGPROF),
    ("WINCH", libc::SIGWINCH),
    ("USR1", libc::SIGUSR1),
    ("USR2", libc::SIGUSR2),
    ("IO", libc::SIGIO),
    #[cfg(target_os = "linux")]
    ("POLL", libc::SIGIO),
    #[cfg(target_os = "linux")]
    ("PWR", libc::SIGPWR),
    #[cfg(not(target_os = "linux"))]
    ("EMT", libc::SIGEMT),
    #[cfg(not(target_os = "linux"))]
    ("INFO", libc::SIGINFO),
];

/// Map a signal name (with optional "SIG" prefix) to its host signo.
pub(crate) fn signal_name_to_number(name: &str) -> Option<i32> {
    let n = name.strip_prefix("SIG").unwrap_or(name);
    SIGNAL_TABLE
        .iter()
        .find_map(|(sig, num)| (*sig == n).then_some(*num))
}

///
/// ### Process.#kill
///
/// - kill(signal, *pids) -> Integer
///
/// Send `signal` to each pid. `signal` may be an Integer, Symbol or String
/// (with or without a leading "SIG").
///
/// [https://docs.ruby-lang.org/ja/latest/method/Process/m/kill.html]
#[monoruby_builtin]
fn process_kill(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let args = lfp.arg(0).as_array();
    if args.len() < 2 {
        return Err(MonorubyErr::argumenterr(format!(
            "wrong number of arguments (given {}, expected 2+)",
            args.len()
        )));
    }
    let sig_arg = args[0];
    // A negative Integer signal, or a name with a leading '-'
    // ("-TERM" / "-SIGTERM"), sends the signal to the process GROUP of
    // each pid (kill(-pid, sig)), matching CRuby.
    let mut to_group = false;
    let signum = if let Some(i) = sig_arg.try_fixnum() {
        let mut i = i as i32;
        if i < 0 {
            to_group = true;
            i = -i;
        }
        i
    } else {
        let s = if let Some(sym) = sig_arg.try_symbol() {
            sym.get_name().to_string()
        } else if let Some(s) = sig_arg.is_str() {
            s.to_string()
        } else {
            // CRuby accepts only Integer / String / Symbol here — no
            // #to_int / #to_str coercion is attempted.
            return Err(MonorubyErr::argumenterr(format!(
                "bad signal type {}",
                sig_arg.get_real_class_name(&globals.store)
            )));
        };
        let name = match s.strip_prefix('-') {
            Some(rest) => {
                to_group = true;
                rest
            }
            None => s.as_str(),
        };
        match signal_name_to_number(name) {
            Some(n) => n,
            None => {
                return Err(MonorubyErr::argumenterr(format!(
                    "unsupported signal SIG{}",
                    name.trim_start_matches("SIG")
                )));
            }
        }
    };
    let mut count = 0i64;
    let mut signaled_self = false;
    let self_pid = std::process::id() as i32;
    for pid_val in args.iter().skip(1) {
        let mut pid = pid_val.num2long(vm, globals)? as i32;
        if to_group {
            pid = -pid;
        }
        // SAFETY: libc::kill is an OS syscall with no Rust aliasing concerns.
        let r = unsafe { libc::kill(pid, signum) };
        if r == -1 {
            let err = std::io::Error::last_os_error();
            return Err(MonorubyErr::errno_with_msg(&globals.store, &err, "kill"));
        }
        // pid 0 signals our whole process group, negative pids a group that
        // may include us; treat those as self-directed too.
        signaled_self |= pid == self_pid || pid <= 0;
        count += 1;
    }
    if signaled_self {
        // A signal sent to ourselves is delivered before kill(2) returns
        // (single-threaded process, handler installed), so its pending bit
        // is already set. Drain it *now* so `Process.kill(:TERM, Process.pid)`
        // raises the converted SignalException (or runs the trap handler)
        // inside the `kill` call, as CRuby does — not at some later poll
        // point after the caller's block has already returned. On a
        // non-main thread this poll is a deferring no-op (delivery
        // is gated to main; see `execute_gc`), which is exactly right.
        if crate::executor::execute_gc(vm, globals).is_none() {
            return Err(vm.take_error());
        }
    }
    Ok(Value::integer(count))
}

///
/// [https://docs.ruby-lang.org/ja/latest/method/Signal/m/list.html]
#[monoruby_builtin]
fn signal_list(
    vm: &mut Executor,
    globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let mut map = RubyMap::default();
    for (name, num) in SIGNAL_TABLE {
        map.insert(
            Value::string_from_str(name),
            Value::integer(*num as i64),
            vm,
            globals,
        )?;
    }
    Ok(Value::hash(map))
}

/// Return the canonical name (without "SIG" prefix) for a signal number,
/// or None if the number does not correspond to a known signal. When
/// multiple aliases share a number, the value returned is what CRuby uses
/// (e.g. 6 -> "ABRT", 17 -> "CHLD", 29 -> "IO").
pub(super) fn signal_number_to_name(num: i64) -> Option<&'static str> {
    if num < 0 || num > i32::MAX as i64 {
        return None;
    }
    let num = num as i32;
    SIGNAL_TABLE
        .iter()
        .find_map(|(sig, n)| (*n == num).then_some(*sig))
}

///
/// ### Signal.signame
///
/// - signame(signo) -> String | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Signal/m/signame.html]
#[monoruby_builtin]
fn signal_signame(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let num = lfp.arg(0).num2long(vm, globals)?;
    Ok(match signal_number_to_name(num) {
        Some(name) => Value::string_from_str(name),
        None => Value::nil(),
    })
}

/// Parse a `Signal.trap` signal argument into a signo. Mirrors CRuby:
/// an Integer must be a valid signal number; a String or `#to_str`-able
/// object names a signal (with/without "SIG"); a Symbol names a signal;
/// anything else is `ArgumentError: bad signal type <Class>`. `#to_int`
/// is deliberately never called.
fn trap_signo(vm: &mut Executor, globals: &mut Globals, arg: Value) -> Result<i32> {
    if let Some(i) = arg.try_fixnum() {
        let signo = i as i32;
        if signal_number_to_name(i).is_none() {
            return Err(MonorubyErr::argumenterr(format!(
                "invalid signal number ({i})"
            )));
        }
        return Ok(signo);
    }
    let name = if let Some(sym) = arg.try_symbol() {
        sym.get_name().to_string()
    } else if let Some(s) = arg.is_str() {
        s.to_string()
    } else if let Some(s) = arg.check_string_type(vm, globals)? {
        s.expect_string(&globals.store)?
    } else {
        return Err(MonorubyErr::argumenterr(format!(
            "bad signal type {}",
            arg.get_real_class_name(&globals.store)
        )));
    };
    // CRuby rejects a leading '-' with a dedicated message before the
    // signal-table lookup (core/signal/trap_spec.rb).
    if name.starts_with('-') {
        return Err(MonorubyErr::argumenterr(format!(
            "negative signal name: {name}"
        )));
    }
    signal_name_to_number(&name).ok_or_else(|| {
        MonorubyErr::argumenterr(format!(
            "unsupported signal 'SIG{}'",
            name.trim_start_matches("SIG")
        ))
    })
}

/// Map a `command` argument to a trap disposition. Mirrors CRuby's
/// `trap_handler`: `nil` and "IGNORE"/"SIG_IGN"/"" set `SIG_IGN`;
/// "DEFAULT"/"SIG_DFL" restore monoruby's default; "SYSTEM_DEFAULT"
/// forces the OS default; any other object is taken as a callable handler
/// (its `#call` is invoked at delivery — non-callables raise then).
fn command_disposition(cmd: Value) -> Result<signal_table::SignalDisposition> {
    use signal_table::SignalDisposition;
    if cmd.is_nil() {
        return Ok(SignalDisposition::Ignore { from_nil: true });
    }
    let name = if let Some(s) = cmd.is_str() {
        Some(s.to_string())
    } else {
        cmd.try_symbol().map(|sym| sym.get_name().to_string())
    };
    match name.as_deref() {
        Some("" | "SIG_IGN" | "IGNORE") => Ok(SignalDisposition::Ignore { from_nil: false }),
        Some("SIG_DFL" | "DEFAULT") => Ok(SignalDisposition::Default),
        Some("SYSTEM_DEFAULT") => Ok(SignalDisposition::SystemDefault),
        Some(other) => Err(MonorubyErr::argumenterr(format!(
            "unsupported command `{other}'"
        ))),
        // Not a String/Symbol command: treat as a callable handler.
        None => Ok(SignalDisposition::Handler(cmd)),
    }
}

/// The Ruby-visible value `Signal.trap` returns for the *previous*
/// disposition.
fn disposition_to_value(disp: signal_table::SignalDisposition) -> Value {
    use signal_table::SignalDisposition;
    match disp {
        SignalDisposition::Default => Value::string_from_str("DEFAULT"),
        SignalDisposition::SystemDefault => Value::string_from_str("SYSTEM_DEFAULT"),
        SignalDisposition::Ignore { from_nil: true } => Value::nil(),
        SignalDisposition::Ignore { from_nil: false } => Value::string_from_str("IGNORE"),
        SignalDisposition::Handler(v) => v,
    }
}

///
/// ### Signal.trap
///
/// - trap(signal, command) -> object
/// - trap(signal) { ... } -> object
///
/// Install a handler for `signal` (Integer, Symbol or String). `command`
/// may be any callable (`Proc`, `Method`, …), or one of "DEFAULT"/
/// "SIG_DFL", "IGNORE"/"SIG_IGN"/"" (or nil), or "SYSTEM_DEFAULT". A
/// block, if given, is the handler. Returns the previous handler.
///
/// The handler does not run in async-signal context: the asm stub only
/// records the pending signal, and `#call` is invoked at the next
/// interpreter poll point. See doc/signal.md A7.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Signal/m/trap.html]
#[monoruby_builtin]
pub(super) fn signal_trap(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
) -> Result<Value> {
    let signo = trap_signo(vm, globals, lfp.arg(0))?;
    if signo == 0 {
        // The EXIT pseudo-signal: not a signal at all but an exit hook,
        // run before the `at_exit` handlers (see run_at_exit_handlers).
        use signal_table::SignalDisposition;
        let new_disp = if let Some(cmd) = lfp.try_arg(1) {
            command_disposition(cmd)?
        } else if let Some(bh) = lfp.block() {
            SignalDisposition::Handler(vm.generate_proc(globals, bh, pc)?.into())
        } else {
            return Err(MonorubyErr::argumenterr(
                "tried to create Proc object without a block",
            ));
        };
        let prev = globals.exit_trap_handler.take();
        if let SignalDisposition::Handler(v) = new_disp {
            globals.exit_trap_handler = Some(v);
        }
        // A never-trapped EXIT reports nil (CRuby).
        return Ok(prev.unwrap_or_default());
    }
    if signal_table::is_uncatchable(signo) {
        // KILL / STOP: the kernel forbids catching these.
        return Err(MonorubyErr::argumenterr("Signal already used by VM or OS"));
    }
    if !signal_table::is_trappable(signo) {
        // Ruby-reserved (SEGV/BUS/ILL/FPE/VTALRM, …) and the EXIT
        // pseudo-signal land here.
        let name = signal_number_to_name(signo as i64).unwrap_or("");
        return Err(MonorubyErr::argumenterr(format!(
            "can't trap reserved signal: SIG{name}"
        )));
    }

    use signal_table::SignalDisposition;
    // An explicit command argument takes precedence over a block.
    let new_disp = if let Some(cmd) = lfp.try_arg(1) {
        command_disposition(cmd)?
    } else if let Some(bh) = lfp.block() {
        SignalDisposition::Handler(vm.generate_proc(globals, bh, pc)?.into())
    } else {
        return Err(MonorubyErr::argumenterr(
            "tried to create Proc object without a block",
        ));
    };

    // Apply the OS-level disposition before recording it; if the syscall
    // fails the table is left untouched. The stub for `signo` was
    // pre-generated at Codegen::new, so this is just a sigaction(2).
    let installed = crate::codegen::CODEGEN.with(|codegen| {
        let codegen = codegen.borrow();
        match new_disp {
            SignalDisposition::Handler(_) => codegen.install_signal_handler(signo),
            SignalDisposition::Ignore { .. } => codegen.install_signal_ignore(signo),
            SignalDisposition::Default => codegen.install_signal_default(signo),
            SignalDisposition::SystemDefault => codegen.install_signal_system_default(signo),
        }
    });
    if !installed {
        let err = std::io::Error::last_os_error();
        return Err(MonorubyErr::errno_with_msg(
            &globals.store,
            &err,
            "sigaction",
        ));
    }

    let prev = globals.set_signal_disposition(signo, new_disp);
    Ok(disposition_to_value(prev))
}

///
/// ### Process.argv0
///
/// - argv0 -> String
///
/// The original `$0` (the script name), frozen, captured at interpreter
/// start (`Executor::init` stores it in the hidden `/argv0` ivar on the
/// Process module) — later assignments to `$0` do not affect it, and
/// every call returns the same object.
///
/// ### Process._fork
///
/// - _fork -> Integer
///
/// The raw fork(2) primitive behind `fork`/`Process.fork` (Ruby 3.1+).
/// Returns the child pid in the parent and 0 in the child. Overridable:
/// `Process.fork` invokes it by name.
#[monoruby_builtin]
fn process_fork(
    vm: &mut Executor,
    globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    // The child inherits a copy of our buffers; flush first so the
    // pending bytes are written once, by us. (CRuby flushes before
    // forking too.)
    crate::rvalue::io::flush_std_streams();
    // Hold every process-global lock across the fork, so the child
    // cannot inherit one another OS thread was holding, and snapshot
    // what the child has to reset (`crate::fork`).
    let guards = crate::fork::prepare(crate::fork::ForkKind::Continue);
    // SAFETY: fork() with every process-wide lock held by this thread
    // (`fork::prepare`); the child keeps only this thread.
    let pid = unsafe { libc::fork() };
    if pid < 0 {
        let err = std::io::Error::last_os_error();
        drop(guards);
        return Err(MonorubyErr::errno_with_msg(&globals.store, &err, "fork"));
    }
    if pid == 0 {
        // Child: only the forking thread survives — the other Ruby
        // threads' kernel threads and the preempt timer do not.
        guards.reset_child();
        crate::scheduler::fork_child_reset_threads(vm);
    } else {
        drop(guards);
    }
    Ok(Value::integer(pid as i64))
}

///
/// ### Process.daemon
///
/// - daemon(nochdir = nil, noclose = nil) -> 0
///
/// Detach from the controlling terminal: fork (parent `_exit(0)`s
/// WITHOUT running at_exit handlers, per CRuby), setsid, chdir("/")
/// unless nochdir, and point the std streams at /dev/null unless
/// noclose.
#[monoruby_builtin]
fn process_daemon(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    // Both flags accept only true / false / nil — validated BEFORE the
    // fork, or a bad argument would daemonize (and kill) the caller.
    let bool_arg = |globals: &Globals, v: Option<Value>, name: &str| -> Result<bool> {
        let Some(v) = v else { return Ok(false) };
        if v.is_nil() || v == Value::bool(false) {
            Ok(false)
        } else if v == Value::bool(true) {
            Ok(true)
        } else {
            Err(MonorubyErr::argumenterr(format!(
                "expected true or false as {name}: {}",
                v.inspect(&globals.store)
            )))
        }
    };
    let nochdir = bool_arg(globals, lfp.try_arg(0), "nochdir")?;
    let noclose = bool_arg(globals, lfp.try_arg(1), "noclose")?;
    // As in `_fork`: nothing buffered may cross the fork — here the
    // daemon child's std fds are about to become `/dev/null`.
    crate::rvalue::io::flush_std_streams();
    // SAFETY: fork/setsid/chdir/open/dup2 on our own process, with every
    // process-wide lock held across the fork (`fork::prepare`); the child
    // is single-threaded.
    unsafe {
        let guards = crate::fork::prepare(crate::fork::ForkKind::Continue);
        let pid = libc::fork();
        if pid < 0 {
            let err = std::io::Error::last_os_error();
            drop(guards);
            return Err(MonorubyErr::errno_with_msg(&globals.store, &err, "fork"));
        }
        if pid > 0 {
            // The daemonizing parent must NOT run at_exit handlers.
            libc::_exit(0);
        }
        guards.reset_child();
        crate::scheduler::fork_child_reset_threads(vm);
        libc::setsid();
        if !nochdir {
            libc::chdir(c"/".as_ptr());
        }
        if !noclose {
            let fd = libc::open(c"/dev/null".as_ptr(), libc::O_RDWR);
            if fd >= 0 {
                libc::dup2(fd, 0);
                libc::dup2(fd, 1);
                libc::dup2(fd, 2);
                if fd > 2 {
                    libc::close(fd);
                }
            }
        }
    }
    Ok(Value::integer(0))
}

#[monoruby_builtin]
fn process_argv0(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(globals
        .store
        .get_ivar(lfp.self_val(), IdentId::get_id("/argv0"))
        .unwrap_or_default())
}

///
/// ### Process.warmup
///
/// - warmup -> true
///
/// The behavior is implementation-defined; monoruby runs a GC cycle to
/// approximate CRuby's "prepare for fork/checkpoint" contract.
#[monoruby_builtin]
fn process_warmup(
    _vm: &mut Executor,
    _globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(Value::bool(true))
}

///
/// ### Process.waitall
///
/// - waitall -> [[Integer, Process::Status]]
///
/// Reap every child (blocking) and return `[pid, status]` pairs; `[]`
/// when there are no children. `$?` is left at the last reaped child.
#[monoruby_builtin]
fn process_waitall(
    vm: &mut Executor,
    globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    // Accumulate into a rooted Array: each [pid, status] pair must
    // survive the next iteration's Process::Status construction (Ruby
    // re-entry) — a bare Rust Vec left them invisible to the GC.
    vm.with_temp_scope(|vm| {
        vm.temp_array_new(None);
        let pairs_idx = vm.temp_len() - 1;
        // CRuby's `proc_waitall` starts by forgetting `$?`, so a call
        // that reaps nothing leaves none behind.
        crate::scheduler::clear_last_status(vm);
        loop {
            // Every round asks the scheduler's hook, as CRuby's
            // `proc_waitall` does through `rb_waitpid`. A hook answering
            // nil reaps nothing and ends nothing, so the loop runs on,
            // as it does there.
            if let Some(answer) = scheduler_process_wait(vm, globals, -1, 0)? {
                match hooked_waitpid(vm, globals, answer)? {
                    // The walk ends where there is no child left;
                    // any other failure is raised (`proc_waitall`).
                    Hooked::Failed(libc::ECHILD) => break,
                    Hooked::Failed(errno) => return Err(wait_error(globals, errno)),
                    Hooked::Nothing => {
                        let pair = Value::array_from_vec(vec![
                            Value::integer(0),
                            crate::scheduler::last_status(vm).unwrap_or_default(),
                        ]);
                        vm.temp_at(pairs_idx).as_array().push(pair);
                        continue;
                    }
                    Hooked::Reaped(pid, _, status) => {
                        crate::scheduler::set_last_status(vm, status);
                        let pair = Value::array_from_vec(vec![Value::integer(pid as i64), status]);
                        vm.temp_at(pairs_idx).as_array().push(pair);
                        continue;
                    }
                }
            }
            let mut status: i32 = 0;
            // SAFETY: waitpid is a POSIX system call; `status` is a
            // stack slot, so the GVL-less region touches no interpreter
            // state.
            let (ret, err) = crate::scheduler::without_gvl(vm, || {
                let ret = unsafe { libc::waitpid(-1, &mut status, 0) };
                (ret, std::io::Error::last_os_error())
            });
            if ret == -1 {
                match err.raw_os_error() {
                    Some(libc::ECHILD) => break,
                    Some(libc::EINTR) => {
                        if crate::executor::execute_gc(vm, globals).is_none() {
                            return Err(vm.take_error());
                        }
                        continue;
                    }
                    _ => {
                        return Err(MonorubyErr::errno_with_msg(&globals.store, &err, "waitall"));
                    }
                }
            }
            let status_class =
                vm.get_qualified_constant(globals, OBJECT_CLASS, &["Process", "Status"])?;
            let status_obj = vm.invoke_method_inner(
                globals,
                IdentId::get_id("__new"),
                status_class,
                &[Value::integer(status as i64), Value::integer(ret as i64)],
                None,
                None,
            )?;
            crate::scheduler::set_last_status(vm, status_obj);
            let pair = Value::array_from_vec(vec![Value::integer(ret as i64), status_obj]);
            vm.temp_at(pairs_idx).as_array().push(pair);
        }
        Ok(vm.temp_at(pairs_idx))
    })
}

///
/// ### Process.clock_getres
///
/// - clock_getres(clock_id, unit = :float_second) -> Float | Integer
///
/// The documented symbolic clocks report their defined resolution;
/// Integer clock ids go to clock_getres(2).
#[monoruby_builtin]
fn process_clock_getres(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let unit = match lfp.try_arg(1).filter(|v| !v.is_nil()) {
        Some(arg1) => match arg1.try_symbol() {
            Some(id) => id,
            None => {
                return Err(MonorubyErr::argumenterr(format!(
                    "unexpected unit: {}",
                    arg1.to_s(&globals.store)
                )));
            }
        },
        None => IdentId::FLOAT_SECOND,
    };
    let clock = lfp.arg(0);
    let ns: i64 = if let Some(sym) = clock.try_symbol() {
        match sym.get_name().as_str() {
            // Documented emulation clocks (resolution fixed by their
            // API); the supported set matches CRuby's clock_getres.
            "GETTIMEOFDAY_BASED_CLOCK_REALTIME" | "GETRUSAGE_BASED_CLOCK_PROCESS_CPUTIME_ID" => {
                1_000
            }
            "TIME_BASED_CLOCK_REALTIME" => 1_000_000_000,
            "TIMES_BASED_CLOCK_MONOTONIC" | "TIMES_BASED_CLOCK_PROCESS_CPUTIME_ID" => {
                // times(2) ticks: 1/HZ seconds.
                let hz = unsafe { libc::sysconf(libc::_SC_CLK_TCK) };
                if hz > 0 {
                    1_000_000_000 / hz
                } else {
                    10_000_000
                }
            }
            "CLOCK_BASED_CLOCK_PROCESS_CPUTIME_ID" => 1_000,
            other => {
                // CRuby raises Errno::EINVAL (not ArgumentError) for an
                // unknown symbolic clock.
                let err = std::io::Error::from_raw_os_error(libc::EINVAL);
                return Err(MonorubyErr::errno_with_msg(
                    &globals.store,
                    &err,
                    &format!("clock_getres(:{other})"),
                ));
            }
        }
    } else {
        let clk_id = clock.num2long(vm, globals)?;
        let mut tp: libc::timespec = unsafe { std::mem::zeroed() };
        // SAFETY: clock_getres fills the timespec on success. `as _`:
        // clockid_t is i32 on Linux but u32 on macOS.
        let rc = unsafe { libc::clock_getres(clk_id as _, &mut tp) };
        if rc != 0 {
            let err = std::io::Error::last_os_error();
            return Err(MonorubyErr::errno_with_msg(
                &globals.store,
                &err,
                "clock_getres",
            ));
        }
        tp.tv_sec * 1_000_000_000 + tp.tv_nsec
    };
    Ok(match unit {
        IdentId::FLOAT_SECOND => Value::float(ns as f64 / 1_000_000_000.0),
        IdentId::FLOAT_MILLISECOND => Value::float(ns as f64 / 1_000_000.0),
        IdentId::FLOAT_MICROSECOND => Value::float(ns as f64 / 1000.0),
        IdentId::SECOND => Value::integer(ns / 1_000_000_000),
        IdentId::MILLISECOND => Value::integer(ns / 1_000_000),
        IdentId::MICROSECOND => Value::integer(ns / 1000),
        IdentId::NANOSECOND => Value::integer(ns),
        _ => {
            return Err(MonorubyErr::argumenterr(format!(
                "unexpected unit: {}",
                lfp.arg(1).to_s(&globals.store)
            )));
        }
    })
}

///
/// ### Process.setproctitle
///
/// - setproctitle(title) -> title
///
/// Overwrite the kernel-visible argv area (`/proc/self/stat`'s
/// arg_start..arg_end region on Linux) so `ps` shows the new title.
/// Does not touch `$0`. Best-effort: on failure (or non-Linux) the call
/// still returns the title, matching CRuby's "no error on unsupported
/// platforms" contract.
#[monoruby_builtin]
fn process_setproctitle(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let title = lfp.arg(0).coerce_to_rstring(vm, globals)?.as_val();
    #[cfg(target_os = "linux")]
    {
        let bytes = title.as_rstring_inner().as_bytes().to_vec();
        let _ = set_proc_title_linux(&bytes);
    }
    Ok(title)
}

/// Overwrite [arg_start, arg_end) from /proc/self/stat with `title`.
#[cfg(target_os = "linux")]
fn set_proc_title_linux(title: &[u8]) -> std::io::Result<()> {
    let stat = std::fs::read_to_string("/proc/self/stat")?;
    // Fields after the parenthesised comm (which may itself contain
    // spaces/parens): state is field 3, arg_start field 48, arg_end 49.
    let after = &stat[stat.rfind(')').map(|i| i + 2).unwrap_or(0)..];
    let fields: Vec<&str> = after.split_whitespace().collect();
    let parse = |i: usize| -> Option<u64> { fields.get(i - 3).and_then(|s| s.parse().ok()) };
    let (Some(arg_start), Some(arg_end)) = (parse(48), parse(49)) else {
        return Err(std::io::Error::new(
            std::io::ErrorKind::Other,
            "no arg region",
        ));
    };
    if arg_start == 0 || arg_end <= arg_start {
        return Err(std::io::Error::new(
            std::io::ErrorKind::Other,
            "no arg region",
        ));
    }
    let len = (arg_end - arg_start) as usize;
    let n = title.len().min(len - 1);
    // SAFETY: [arg_start, arg_end) is this process's own argv memory as
    // reported by the kernel; writing it only changes what /proc shows.
    unsafe {
        let p = arg_start as *mut u8;
        std::ptr::copy_nonoverlapping(title.as_ptr(), p, n);
        std::ptr::write_bytes(p.add(n), 0, len - n);
    }
    Ok(())
}

// ----- real/effective uid/gid setters -----

/// Resolve a `Process.uid= / gid= / ...` argument: Integer passes
/// through; a String is looked up in the passwd/group database;
/// anything else is a TypeError (CRuby does not coerce here).
fn resolve_id_arg(_vm: &mut Executor, globals: &mut Globals, v: Value, group: bool) -> Result<u32> {
    if let Some(i) = v.try_fixnum() {
        return Ok(i as u32);
    }
    if let Some(name) = v.is_str() {
        return if group {
            match gid_by_name(name) {
                Some(gid) => Ok(gid),
                None => Err(MonorubyErr::argumenterr(format!(
                    "can't find group for {name}"
                ))),
            }
        } else {
            match uid_by_name(name) {
                Some(uid) => Ok(uid),
                None => Err(MonorubyErr::argumenterr(format!(
                    "can't find user for {name}"
                ))),
            }
        };
    }
    Err(MonorubyErr::typeerr(format!(
        "no implicit conversion of {} into Integer",
        v.builtin_class_name(&globals.store)
    )))
}

macro_rules! id_setter {
    ($fname:ident, $group:expr, $call:expr, $label:literal) => {
        #[monoruby_builtin]
        fn $fname(
            vm: &mut Executor,
            globals: &mut Globals,
            lfp: Lfp,
            _: BytecodePtr,
        ) -> Result<Value> {
            let id = resolve_id_arg(vm, globals, lfp.arg(0), $group)?;
            // SAFETY: identity syscalls take a plain id.
            let rc = unsafe { ($call)(id) };
            if rc != 0 {
                let err = std::io::Error::last_os_error();
                return Err(MonorubyErr::errno_with_msg(&globals.store, &err, $label));
            }
            Ok(lfp.arg(0))
        }
    };
}

// uid=/gid= change only the REAL id (setreuid(uid, -1)-style), so they
// still work after euid was dropped; euid=/egid= change the effective id.
id_setter!(
    process_uid_set,
    false,
    |u| libc::setreuid(u, u32::MAX),
    "setreuid"
);
id_setter!(
    process_gid_set,
    true,
    |g| libc::setregid(g, u32::MAX),
    "setregid"
);
id_setter!(process_euid_set, false, |u| libc::seteuid(u), "seteuid");
id_setter!(process_egid_set, true, |g| libc::setegid(g), "setegid");

// ----- passwd/group database (the String id setters; `Etc` itself is
// CRuby's ext/etc, `monoruby_capi/ext/etc`) -----

/// The uid of the user named `name` (getpwnam(3)).
fn uid_by_name(name: &str) -> Option<u32> {
    let c = std::ffi::CString::new(name).ok()?;
    // SAFETY: getpwnam returns a pointer to a static passwd entry or NULL,
    // and the entry is read before anything else can overwrite it.
    unsafe {
        let p = libc::getpwnam(c.as_ptr());
        (!p.is_null()).then(|| (*p).pw_uid)
    }
}

/// The gid of the group named `name` (getgrnam(3)).
fn gid_by_name(name: &str) -> Option<u32> {
    let c = std::ffi::CString::new(name).ok()?;
    // SAFETY: getgrnam returns a pointer to a static group entry or NULL,
    // and the entry is read before anything else can overwrite it.
    unsafe {
        let g = libc::getgrnam(c.as_ptr());
        (!g.is_null()).then(|| (*g).gr_gid)
    }
}

#[monoruby_builtin]
fn process_executable(_: &mut Executor, _: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(match std::env::current_exe() {
        Ok(exe) => Value::string_from_str(&exe.to_string_lossy()),
        Err(_) => Value::nil(),
    })
}

#[cfg(test)]
mod tests {

    // #2211: in a non-blocking fiber with a fiber scheduler installed,
    // every wait for a child goes to the scheduler's `#process_wait`
    // (CRuby's `rb_fiber_scheduler_process_wait`, out of
    // `rb_process_status_wait`), and the `Process::Status` it answers
    // with is both the answer and the new `$?`. monoruby waited for the
    // child itself and never asked.
    #[test]
    fn process_wait_goes_through_the_fiber_scheduler() {
        run_test_once(
            r##"
            class Sched
              def initialize = @log = []
              attr_reader :log
              def block(*) = nil
              def unblock(*) = nil
              def kernel_sleep(*) = nil
              def io_wait(io, events, _timeout)
                Fiber.blocking { events & 1 != 0 ? IO.select([io]) : IO.select(nil, [io]) }
                events
              end
              def fiber(&b) = Fiber.new(blocking: false, &b).tap(&:resume)
              def process_wait(pid, flags)
                @log << [pid > 0 ? :pid : pid, flags]
                Fiber.blocking { Process::Status.wait(pid, flags) }
              end
            end
            st = ->(s) { s.is_a?(Process::Status) ? [:st, s.exitstatus, s.pid > 0] : s }
            sched = Sched.new
            res = []
            Fiber.set_scheduler(sched)
            Fiber.new(blocking: false) do
              res << [system("exit 3"), st.($?)]
              res << [system("exit 4", in: :in), st.($?)]
              res << [Process.wait(spawn("exit 5")) > 0, st.($?)]
              pid, status = Process.wait2(spawn("exit 6"))
              res << [pid > 0, st.(status), st.($?)]
              res << [Process.waitpid2(spawn("exit 7")).then { |p, s| [p > 0, st.(s)] }, st.($?)]
              res << [st.(Process::Status.wait(spawn("exit 8"))), st.($?)]
              res << [`exit 9`, st.($?)]
              res << [IO.popen("exit 10") { |io| io.read }, st.($?)]
              io = IO.popen("exit 11"); io.read; io.close
              res << [st.($?)]
            end.resume
            Fiber.set_scheduler(nil)
            Fiber.set_scheduler(Sched.new)
            Fiber.new(blocking: true) { res << [system("exit 12"), st.($?)] }.resume
            Fiber.set_scheduler(nil)
            res << [system("exit 13"), st.($?)]
            res << sched.log
            res
            "##,
        );
    }

    /// `Process.waitall` asks the hook as well. It reaps *any* child, and
    /// the tests of this binary share a process, so it runs in a child of
    /// it, where the only children are its own.
    #[test]
    fn waitall_goes_through_the_fiber_scheduler() {
        run_test_once(
            r##"
            read, write = IO.pipe
            if (pid = fork)
              write.close
              got = read.read
              read.close
              Process.wait(pid)
              [got, $?.exitstatus]
            else
              read.close
              class Sched
                def initialize = @log = []
                attr_reader :log
                def block(*) = nil
                def unblock(*) = nil
                def kernel_sleep(*) = nil
                def io_wait(*) = nil
                def fiber(&b) = Fiber.new(blocking: false, &b).tap(&:resume)
                def process_wait(pid, flags)
                  @log << [pid > 0 ? :pid : pid, flags]
                  Fiber.blocking { Process::Status.wait(pid, flags) }
                end
              end
              sched = Sched.new
              out = []
              Fiber.set_scheduler(sched)
              Fiber.new(blocking: false) do
                spawn("exit 7")
                out << Process.waitall.map { |p, s| [p > 0, s.exitstatus] }
                out << $?.exitstatus
                out << Process.waitall
                out << $?
                out << sched.log
              end.resume
              Fiber.set_scheduler(nil)
              write.write(out.inspect)
              write.close
              exit!(0)
            end
            "##,
        );
    }

    /// The corners of that reading, in a child of this process again
    /// (they wait for any child): a hook's Status for "there is no
    /// child" is `Errno::ECHILD`; a hook answering nil in
    /// `Process.waitall` is noted as a pid of 0 and the walk goes on;
    /// what the hook raises from `IO.popen { }`'s close replaces what
    /// the block raised (CRuby closes from an `rb_ensure`). And
    /// `system(..., exception: true)` names the signal that killed the
    /// child on its own path too.
    #[test]
    fn process_wait_hook_corner_answers() {
        run_test_once(
            r##"
            read, write = IO.pipe
            if (pid = fork)
              write.close
              got = read.read
              read.close
              Process.wait(pid)
              [got, $?.exitstatus]
            else
              read.close
              class Sched
                def initialize(answers) = @answers = answers
                def block(*) = nil
                def unblock(*) = nil
                def kernel_sleep(*) = nil
                def io_wait(io, events, _timeout)
                  Fiber.blocking { events & 1 != 0 ? IO.select([io]) : IO.select(nil, [io]) }
                  events
                end
                def fiber(&b) = Fiber.new(blocking: false, &b).tap(&:resume)
                def process_wait(pid, flags)
                  case @answers.shift
                  when :nil then nil
                  when :raise
                    Fiber.blocking { Process::Status.wait(pid, flags) }
                    raise ArgumentError, "from the hook"
                  else Fiber.blocking { Process::Status.wait(pid, flags) }
                  end
                end
              end
              t = ->(&b) { b.call rescue "#{$!.class}: #{$!.message}" }
              out = []
              # No child at all: the hook's Status carries ECHILD (its pid is -1).
              Fiber.set_scheduler(Sched.new([]))
              Fiber.new(blocking: false) do
                out << t.() { Process.wait }
                out << t.() { Process.wait2(-1) }
                out << $?
              end.resume
              Fiber.set_scheduler(nil)
              # A hook answering nil once: waitall notes a pid of 0 and goes on.
              Fiber.set_scheduler(Sched.new([:nil]))
              Fiber.new(blocking: false) do
                spawn("exit 7")
                out << Process.waitall.map { |p, s| [p > 0, s && s.exitstatus] }
              end.resume
              Fiber.set_scheduler(nil)
              # The block raises, and then so does the hook.
              Fiber.set_scheduler(Sched.new([:raise]))
              Fiber.new(blocking: false) do
                out << t.() { IO.popen("exit 9") { |io| io.read; raise "from the block" } }
              end.resume
              Fiber.set_scheduler(nil)
              # A child killed by a signal, on `system`'s own path.
              out << t.() { system("kill -9 $$", exception: true) }
              out << t.() { system("kill -TERM $$", exception: true) }
              write.write(out.inspect)
              write.close
              exit!(0)
            end
            "##,
        );
    }

    /// What the hook answers is read as CRuby reads it. `Kernel#system`
    /// wants a `Process::Status` and raises TypeError for anything else,
    /// `nil` included (`rb_check_typeddata`). The backtick, the wait
    /// behind `IO#close` and `Process.wait` read it as `rb_waitpid`
    /// does: `nil` is "no child was reaped", which leaves `$?`
    /// forgotten, and only another kind of object is a TypeError.
    /// `Process::Status.wait` hands the answer back unread. A scheduler
    /// without the hook changes nothing: it is optional
    /// (`rb_check_funcall`).
    #[test]
    fn process_wait_hook_answer_is_read_as_cruby_reads_it() {
        run_test_once(
            r##"
            class Sched
              def initialize(answer) = @answer = answer
              def block(*) = nil
              def unblock(*) = nil
              def kernel_sleep(*) = nil
              def io_wait(io, events, _t)
                Fiber.blocking { events & 1 != 0 ? IO.select([io]) : IO.select(nil, [io]) }
                events
              end
              def fiber(&b) = Fiber.new(blocking: false, &b).tap(&:resume)
              def process_wait(pid, flags)
                Fiber.blocking { Process::Status.wait(pid, flags) }
                raise ArgumentError, "from the hook" if @answer == :raise
                @answer
              end
            end
            t = ->(&b) { b.call rescue "#{$!.class}: #{$!.message}" }
            st = ->(s) { s.is_a?(Process::Status) ? [:st, s.exitstatus] : s }
            res = []
            [nil, 42, :raise].each do |answer|
              spawned = []
              sp = ->(cmd) { spawned << (pid = spawn(cmd)); pid }
              Fiber.set_scheduler(Sched.new(answer))
              Fiber.new(blocking: false) do
                res << [answer, t.() { system("exit 3") }, st.($?)]
                res << t.() { Process.wait(sp.("exit 4")) }
                res << st.($?)
                res << t.() { Process.wait2(sp.("exit 5")) }
                res << t.() { st.(Process::Status.wait(sp.("exit 6"))) }
                res << t.() { `exit 7` }
                res << st.($?)
                res << t.() { io = IO.popen("exit 8"); io.read; io.close }
                res << st.($?)
                res << t.() { IO.popen("exit 9") { |io| io.read } }
              end.resume
              Fiber.set_scheduler(nil)
              # Whatever the hook left unreaped is this process's to reap.
              spawned.each { |pid| Process.wait(pid) rescue nil }
            end
            class NoHook < Sched
              undef_method :process_wait
            end
            Fiber.set_scheduler(NoHook.new(nil))
            Fiber.new(blocking: false) do
              res << [system("exit 3"), st.($?), `exit 4`, st.($?)]
              res << [Process.wait(spawn("exit 5")) > 0, st.($?)]
            end.resume
            Fiber.set_scheduler(nil)
            res
            "##,
        );
    }

    /// Waiting for a child lasts as long as the child runs, so it happens
    /// with the GVL released and the other threads of this process keep
    /// running. `Kernel#system`'s own path and the backtick held it.
    #[test]
    fn a_child_is_waited_for_without_the_gvl() {
        run_test_once(
            r#"
            res = []
            ticks = 0
            th = Thread.new { loop { ticks += 1; sleep 0.02 } }
            Thread.pass until ticks > 0
            [->{ system("sleep 0.4") }, ->{ system("sleep", "0.4") }, ->{ `sleep 0.4` },
             ->{ system("sleep 0.4", in: :in) },
             ->{ Process.wait(spawn("sleep 0.4")) }].each do |run|
              before = ticks
              run.call
              res << (ticks - before >= 3)
            end
            th.kill
            res
            "#,
        );
    }
    use crate::tests::*;

    #[test]
    fn process_executable_is_the_running_binary() {
        // monoruby-only: RbConfig's bindir / Gem.ruby are built from it.
        run_test_no_result_check(
            r#"
            exe = Process.__executable
            raise exe.inspect unless exe.is_a?(String) && File.executable?(exe)
            "#,
        );
    }

    #[test]
    fn signal_trap_negative_name() {
        // A leading '-' is rejected with a dedicated message, before the
        // signal-table lookup.
        run_test_once(
            r##"[(begin; Signal.trap("-HUP") {}; rescue => e; [e.class, e.message]; end), (begin; Signal.trap(:"-INT") {}; rescue => e; e.message; end)]"##,
        );
    }

    #[test]
    fn process() {
        run_test_no_result_check("Process.clock_gettime Process::CLOCK_MONOTONIC, :nanosecond");
        run_test_no_result_check("Process.clock_gettime Process::CLOCK_MONOTONIC");
        run_test_no_result_check("Process.times");
    }

    #[test]
    fn clock_gettime_invalid() {
        run_test_error("Process.clock_gettime(-1)");
    }

    // The fork/spawn/Open3/kill tests below use `run_test_once` rather than
    // `run_test` because `run_test`'s `for __i in 0..24` JIT-warmup wrapper
    // would spawn 25× as many child processes per test. The body exercises
    // Rust-side `libc::fork` / `posix_spawn` / Open3 plumbing, not the JIT,
    // so the iteration adds no coverage but pushes the suite's wall time
    // past minutes when default 8-thread parallelism oversubscribes the
    // process table (`io_popen_*` in io.rs is converted for the same reason).
    // CRuby comparison still runs once.

    #[test]
    fn process_fork() {
        run_test_once(
            r#"
            pid = Process.fork { exit 0 }
            pid.is_a?(Integer)
            "#,
        );
    }

    /// A forked child inherits only the JIT code written so far (the rest
    /// of the code pages is left out of the fork, `fork::JitInheritance`)
    /// and maps a fresh tail at the same place: each child here compiles
    /// a hundred new methods and runs them, the parent compiles more
    /// between the forks, and a spawned child (which inherits no code
    /// pages at all) still runs.
    #[test]
    fn fork_child_compiles_past_the_code_it_inherited() {
        run_test_once(
            r#"
            res = 4.times.map do |r|
              rd, wr = IO.pipe
              pid = fork do
                rd.close
                100.times do |m|
                  Object.define_method(:"fork_child_#{r}_#{m}") { |x| s = 0; i = 0; while i < x; s += i * m; i += 1; end; s }
                end
                tot = 0
                100.times { |m| 30.times { tot += send(:"fork_child_#{r}_#{m}", 200) } }
                wr.write tot.to_s
                wr.close
                exit!(0)
              end
              wr.close
              v = rd.read
              rd.close
              Process.wait(pid)
              ok = $?.success?
              Object.define_method(:"fork_parent_#{r}") { |x| s = 0; i = 0; while i < x; s += i; i += 1; end; s }
              30.times { send(:"fork_parent_#{r}", 300) }
              [v.to_i, ok]
            end
            pid = spawn("true")
            Process.wait(pid)
            [res, $?.success?]
            "#,
        );
    }

    #[test]
    fn process_euid() {
        run_test_once("Process.euid");
    }

    #[test]
    fn process_spawn_detach() {
        // spawn returns a pid; detach(pid).value yields the Process::Status.
        run_test_once("Process.detach(spawn(\"true\")).value.success?");
        run_test_once("Process.detach(spawn(\"false\")).value.exitstatus");
        run_test_once(
            "st = Process.detach(spawn(\"sh\", \"-c\", \"exit 3\")).value; st.exitstatus",
        );
        // The detach waiter is a Thread whose #pid / :pid report the child.
        run_test_once(
            r#"
            pid = spawn("true")
            t = Process.detach(pid)
            [t.is_a?(Thread), t.pid == pid, t[:pid] == pid]
            "#,
        );
        // Unlike a general single-threaded Thread#join (which does not run the
        // body), the detach waiter reaps the specific child on #join too, so a
        // subsequent Process.waitpid raises Errno::ECHILD (mapped from the OS
        // errno, matching CRuby — not a bare RuntimeError).
        run_test_once(
            r#"
            pid = spawn("true")
            Process.detach(pid).join
            begin
              Process.waitpid(pid)
              :not_reaped
            rescue Errno::ECHILD
              :echild
            end
            "#,
        );
    }

    #[test]
    fn spawn_argument_errors() {
        // A redirect value that is neither an IO nor an fd Integer.
        run_test_error(r#"spawn("true", out: :nope)"#);
        // No command given at all.
        run_test_error("spawn()");
    }

    #[test]
    fn open3_capture_via_spawn() {
        // Open3 wires :in/:out/:err pipes through spawn; capture3/capture2
        // drain them — the path bundler uses to run git for git-source gems.
        run_test_once(
            r#"require "open3"; out, _, st = Open3.capture3("printf", "hello"); [out, st.success?]"#,
        );
        run_test_once(
            r#"require "open3"; out, err, st = Open3.capture3("sh", "-c", "echo O; echo E 1>&2; exit 2"); [out, err, st.exitstatus]"#,
        );
        run_test_once(r#"require "open3"; Open3.capture2("echo", "hi").first"#);
        run_test_once(r#"require "open3"; Open3.capture3("cat", stdin_data: "piped").first"#);
        // capture2e merges stdout+stderr onto one pipe.
        run_test_once(
            r#"require "open3"; oe, st = Open3.capture2e("sh", "-c", "echo a; echo b 1>&2"); [oe.split("\n").sort, st.success?]"#,
        );
    }

    #[test]
    fn open3_no_deadlock_on_large_output() {
        // The reason Open3 is reimplemented thread-free (IO.select) in
        // monoruby: a child writing more than a pipe buffer (~64KB) on BOTH
        // stdout and stderr would deadlock the cooperative-Thread approach.
        run_test_once(
            r#"require "open3"
            out, err, st = Open3.capture3("sh", "-c", "yes A | head -c 200000; yes B | head -c 200000 1>&2")
            [out.bytesize, err.bytesize, st.success?]"#,
        );
        // Large stdin streamed while large stdout is read back concurrently.
        run_test_once(
            r#"require "open3"
            data = "x" * 300000
            out, _, st = Open3.capture3("cat", stdin_data: data)
            [out.bytesize, out == data, st.success?]"#,
        );
    }

    #[test]
    fn signal_list() {
        run_test(
            r#"
            h = Signal.list
            [h.is_a?(Hash), h["INT"], h["KILL"], h["EXIT"]]
            "#,
        );
    }

    #[test]
    fn signal_trap_return_values() {
        // First trap returns the previous handler "DEFAULT"; re-trapping
        // returns the previously installed Proc; setting then reading a
        // string command round-trips ("IGNORE"). USR2 is reset to
        // DEFAULT first so each warm-up iteration starts identically.
        run_test(
            r#"
            Signal.trap("USR2", "DEFAULT")
            a = Signal.trap("USR2") { }
            b = Signal.trap("USR2", "IGNORE")
            c = Signal.trap("USR2", "DEFAULT")
            [a, b.is_a?(Proc), c]
            "#,
        );
    }

    #[test]
    fn signal_trap_return_values_commands() {
        // nil command reports the previous handler as nil; an explicit
        // callable is returned by identity; "SYSTEM_DEFAULT" round-trips
        // distinctly from "DEFAULT".
        run_test(
            r#"
            Signal.trap("USR2", "DEFAULT")
            h = ->{}
            a = Signal.trap("USR2", h)
            b = Signal.trap("USR2", nil)
            c = Signal.trap("USR2", "SYSTEM_DEFAULT")
            d = Signal.trap("USR2", "DEFAULT")
            [a, b.equal?(h), c, d]
            "#,
        );
    }

    // Signal *delivery* (self-kill → handler runs) is covered by the
    // subprocess-isolated integration tests in tests/signal_trap.rs:
    // sending a process-wide signal is unsafe under cargo's parallel
    // in-process test threads.

    #[test]
    fn signal_trap_unsupported_signal() {
        run_test_error(r#"Signal.trap("NO_SUCH_SIGNAL") { }"#);
    }

    #[test]
    fn signal_trap_exit_pseudo_signal() {
        // EXIT is an exit hook, not a signal: trapping it succeeds, a
        // never-trapped EXIT reports nil, re-trapping reports the
        // previous handler, and "DEFAULT" unsets it.
        run_test_once(
            r#"
            a = Signal.trap(:EXIT, proc { })
            b = Signal.trap('EXIT') { }
            c = Signal.trap(:EXIT, 'DEFAULT')
            d = Signal.trap(:EXIT, 'DEFAULT')
            [a, b.is_a?(Proc), c.is_a?(Proc), d]
            "#,
        );
    }

    #[test]
    fn signal_trap_exit_dispositions() {
        // nil / IGNORE clear the EXIT hook like DEFAULT; a handler set
        // and left in place survives a GC (the hook is a root).
        run_test_once(
            r#"
            a = Signal.trap(:EXIT, proc { })
            b = Signal.trap(:EXIT, nil)
            c = Signal.trap(:EXIT, 'IGNORE')
            Signal.trap(:EXIT, proc { })
            GC.start
            d = Signal.trap(:EXIT, 'DEFAULT').is_a?(Proc)
            [a, b.is_a?(Proc), c, d]
            "#,
        );
        run_test_error(r#"Signal.trap(:EXIT)"#);
    }

    #[test]
    fn signal_trap_reserved_signal() {
        // SIGKILL / SIGSTOP cannot be trapped.
        run_test_error("Signal.trap(:KILL) { }");
    }

    #[test]
    fn process_exit_bang() {
        run_test_once("Process.respond_to?(:exit!)");
    }

    #[test]
    fn process_wait() {
        run_test_once(
            r#"
            pid = fork { exit 0 }
            ret = Process.wait(pid)
            [ret == pid, $?.exitstatus]
            "#,
        );
        run_test_once(
            r#"
            pid = fork { exit 0 }
            ret, status = Process.wait2(pid)
            [ret == pid, status.class.to_s, status.exitstatus]
            "#,
        );
    }

    // NOTE: self-signal conversion / uncaught-SignalException re-raise tests
    // live in tests/signal_handling.rs as *subprocess* tests: sending signals
    // to Process.pid here would signal the shared cargo-test process (signals
    // and the pending bitmap are process-wide) and race with other tests.

    #[test]
    fn popen_and_backtick_preserve_signal_death() {
        // IO.popen(string) must not interpose a shell for plain commands:
        // a wrapping sh reports a signal-killed child as a normal exit
        // 128+signo, destroying signaled?/termsig. Shell builtins still
        // route through sh (posix_sh_cmds).
        run_test_once(
            r#"
            IO.popen("exit 99") { |io| io.read }
            Process.last_status.exitstatus
            "#,
        );
        // Backticks set $? (previously left nil).
        run_test_once(r#"`echo hi`; [$?.class.to_s, $?.exitstatus, $?.success?]"#);
    }

    #[test]
    fn process_kill_with_string() {
        run_test_once(
            r#"
            pid = fork { sleep 5 }
            count = Process.kill("TERM", pid)
            Process.wait(pid)
            [count, $?.signaled?, $?.termsig, $?.exited?]
            "#,
        );
    }

    #[test]
    fn process_kill_with_sig_prefix() {
        run_test_once(
            r#"
            pid = fork { sleep 5 }
            Process.kill("SIGKILL", pid)
            Process.wait(pid)
            [$?.signaled?, $?.termsig, $?.success?]
            "#,
        );
    }

    #[test]
    fn process_kill_with_integer() {
        run_test_once(
            r#"
            pid = fork { sleep 5 }
            Process.kill(9, pid)
            Process.wait(pid)
            [$?.signaled?, $?.termsig]
            "#,
        );
    }

    #[test]
    fn process_kill_with_symbol() {
        run_test_once(
            r#"
            pid = fork { sleep 5 }
            Process.kill(:KILL, pid)
            Process.wait(pid)
            [$?.signaled?, $?.termsig]
            "#,
        );
    }

    #[test]
    fn signal_signame_all_valid_numbers() {
        // Cover every signal number 0..=31. The result is compared against
        // CRuby, so each canonical name (ABRT not IOT for 6, CHLD not CLD
        // for 17, IO not POLL for 29) is verified implicitly. 16 is the
        // only gap in the range and returns nil.
        //
        // Numbers outside the known range — including the 16 gap, the
        // boundary value 32, and large negative/positive values — all
        // return nil rather than raising.
        run_tests(&[
            r#"(0..31).map { |n| Signal.signame(n) }"#,
            r#"
            [-1_000_000, -100, -1, 16, 32, 100, 1_000_000].map { |n|
              Signal.signame(n)
            }
            "#,
        ]);
    }

    #[test]
    fn signal_signame_to_int_coercion() {
        // Float and custom objects responding to #to_int are accepted via
        // implicit Integer coercion (matches CRuby's rb_to_int semantics).
        run_test(
            r#"
            class X
              def to_int; 6; end
            end
            [Signal.signame(1.5), Signal.signame(0.0), Signal.signame(X.new)]
            "#,
        );
    }

    #[test]
    fn signal_signame_typeerror_cases() {
        // Values that aren't Integer and don't respond to #to_int raise
        // TypeError. The exact message text differs between CRuby and
        // monoruby (e.g. "into" vs "to"), so this test only checks the
        // exception class. Each rescue is at the top level rather than
        // inside a block, since `.map { rescue }` interacts poorly with
        // JIT warmup for builtin methods that raise.
        run_test(
            r#"
            def t(x)
              begin
                Signal.signame(x)
                :ok
              rescue TypeError
                :typeerr
              end
            end
            [t("hello"), t(:HUP), t(nil), t(Object.new), t([1])]
            "#,
        );
    }

    #[test]
    fn signal_signame_to_int_returns_non_integer() {
        // When #to_int is defined but returns a non-Integer, CRuby raises
        // TypeError ("can't convert X to Integer (X#to_int gives Y)").
        run_test(
            r#"
            class Bad
              def to_int; "not an int"; end
            end
            def call_signame(x)
              begin
                Signal.signame(x)
                :ok
              rescue TypeError
                :typeerr
              end
            end
            call_signame(Bad.new)
            "#,
        );
    }

    #[test]
    fn signal_list_no_stkflt() {
        run_test(r#"Signal.list.key?("STKFLT")"#);
    }

    #[test]
    fn process_status_exit_cases() {
        // Bundle all non-fork-heavy exit-path checks into one fork so the
        // test process doesn't spawn 25*N children under parallel cargo test.
        run_test_once(
            r#"
            pid = fork { exit 5 }
            Process.wait(pid)
            s = $?
            [
              s.exited?,                       # true
              s.exitstatus,                    # 5
              s.signaled?,                     # false
              s.termsig,                       # nil
              s.stopped?,                      # false
              s.stopsig,                       # nil
              s.coredump?,                     # false
              s.success?,                      # false (non-zero)
              s.pid == pid,                    # true
              s.to_i,                          # 5 << 8 = 1280
              s == 1280,                       # true
              s == 0,                          # false
              s == "nope",                     # false
              s.to_s != s.inspect,             # true (to_s is shorter)
              s.inspect.include?("Process::Status"),
              s.inspect.include?("exit 5"),    # true
              s.to_s.include?("exit 5"),       # true
            ]
            "#,
        );
    }

    #[test]
    fn process_status_success_case() {
        run_test_once(
            r#"
            pid = fork { exit 0 }
            Process.wait(pid)
            s = $?
            [s.exited?, s.exitstatus, s.success?, s.termsig.nil?, s.stopsig.nil?, s.to_i]
            "#,
        );
    }

    #[test]
    fn process_status_signaled_case() {
        // One fork + kill covers the signaled branch end-to-end.
        run_test_once(
            r#"
            pid = fork { sleep 5 }
            Process.kill("TERM", pid)
            Process.wait(pid)
            s = $?
            [
              s.exited?,                 # false
              s.exitstatus,              # nil
              s.signaled?,               # true
              s.termsig,                 # 15 (SIGTERM)
              s.success?,                # nil (not exited)
              s.coredump?,               # false (usually)
            ]
            "#,
        );
    }

    #[test]
    fn process_status_after_popen_block() {
        // popen path is exercised here rather than under fork to avoid doubling
        // up with the fork-heavy tests above.
        run_test_once(
            r#"
            IO.popen(["true"]) { |io| io.read }
            a = [$?.exited?, $?.exitstatus, $?.signaled?]
            IO.popen(["false"]) { |io| io.read }
            a + [$?.exitstatus]
            "#,
        );
    }

    #[test]
    fn process_kill_signal_zero_checks_existence() {
        // Signal 0 does not deliver but returns success if pid exists.
        run_test_once(
            r#"
            pid = fork { sleep 5 }
            count = Process.kill(0, pid)
            Process.kill("KILL", pid)
            Process.wait(pid)
            count
            "#,
        );
    }

    #[test]
    fn process_kill_multiple_pids_returns_count() {
        run_test_once(
            r#"
            pids = [fork { sleep 5 }, fork { sleep 5 }, fork { sleep 5 }]
            count = Process.kill("KILL", *pids)
            pids.each { |p| Process.wait(p) }
            count
            "#,
        );
    }

    #[test]
    fn process_kill_unknown_signal() {
        run_test_error(r#"Process.kill("NOPE", 1)"#);
    }

    #[test]
    fn process_kill_missing_pid() {
        // No pid at all -> ArgumentError.
        run_test_error(r#"Process.kill("TERM")"#);
    }

    /// `Process.getrlimit` accepts Integer / Symbol / String resource
    /// names, returns `[soft, hard]`. Constants exist and match libc.
    /// `Process.setrlimit` round-trips the (soft, hard) pair.
    #[test]
    fn process_rlimit() {
        // Symbol shortcut.
        run_test_once(
            r#"Process.getrlimit(:NOFILE).is_a?(Array) && Process.getrlimit(:NOFILE).size == 2"#,
        );
        // String shortcut.
        run_test_once(
            r#"Process.getrlimit("CORE").is_a?(Array) && Process.getrlimit("CORE").size == 2"#,
        );
        // Integer form via the named constant.
        run_test_once(r#"Process.getrlimit(Process::RLIMIT_STACK).is_a?(Array)"#);
        // Round-trip setrlimit (lowering the soft limit is a no-fail
        // op on a process with the default ulimit).
        run_test_once(
            r#"
            soft, hard = Process.getrlimit(:NOFILE)
            Process.setrlimit(:NOFILE, soft, hard)
            Process.getrlimit(:NOFILE) == [soft, hard]
            "#,
        );
        // Invalid resource name.
        run_test_error(r#"Process.getrlimit(:NOPE)"#);
    }

    /// POSIX identity / process-group / session wrappers. Single
    /// syscall each; tests just sanity-check the return shape.
    #[test]
    fn process_posix_identity() {
        run_test_once(
            r#"[Process.ppid, Process.uid, Process.gid, Process.egid].all? { |v| v.is_a?(Integer) }"#,
        );
        run_test_once(
            r#"[Process.getpgrp, Process.getpgid(0), Process.getsid].all? { |v| v.is_a?(Integer) }"#,
        );
        // `Process.getpgid(0)` and `Process.getpgrp` return the same value.
        run_test_once(r#"Process.getpgid(0) == Process.getpgrp"#);
    }

    /// `Process.exec("contains\0nul")` must raise ArgumentError, not
    /// abort the process — the `CString::new(...).unwrap()` in the
    /// underlying execvp path used to swallow the NUL byte and panic
    /// across the extern "C" boundary.
    #[test]
    fn process_exec_null_byte() {
        // Single-string form (goes through the shell branch).
        run_test_error(r#"Process.exec("ls\0")"#);
        // Multi-arg form (goes through the execvp branch). NUL in
        // either the program *or* any argv element must surface as
        // an ArgumentError, not an abort.
        run_test_error(r#"Process.exec("ls\0", "-la")"#);
        run_test_error(r#"Process.exec("ls", "-l\0a")"#);
    }

    /// Boolean exec options must be validated *before* the exec — a bad
    /// value has to raise ArgumentError in-process instead of replacing
    /// the caller with the exec'd command. (The ruby/spec
    /// "Process.exec options validation" examples exec `true`
    /// in-process; without the early raise the whole test runner is
    /// silently replaced, which is exactly how the rubyspec-stats CI's
    /// core stats.yml ended up empty.)
    #[test]
    fn process_exec_option_validation() {
        run_tests(&[
            r#"begin; Process.exec("true", unsetenv_others: 1); rescue ArgumentError => e; e.message; end"#,
            r#"begin; Process.exec("true", unsetenv_others: "true"); rescue ArgumentError => e; e.message; end"#,
            r#"begin; Process.exec("true", close_others: 1); rescue ArgumentError => e; e.message; end"#,
            r#"begin; exec("true", close_others: "x"); rescue ArgumentError => e; e.message; end"#,
        ]);
    }

    /// `Process.exec`/`abort`/`exit` are also reachable as Module
    /// methods (CRuby exposes them under both `Kernel` and
    /// `Process` names). Use `respond_to?` so the test doesn't
    /// actually invoke them.
    #[test]
    fn process_dispatches_kernel_aliases() {
        run_test_once(
            r#"
            [Process.respond_to?(:exit),
             Process.respond_to?(:abort),
             Process.respond_to?(:exec)]
            "#,
        );
    }

    /// `Process.exit` raises `SystemExit` (it shares
    /// `Kernel#exit`'s implementation). The Ruby `begin/rescue`
    /// here verifies the exception class without actually exiting.
    #[test]
    fn process_exit_raises_systemexit() {
        run_test_once(
            r#"
            begin
              Process.exit
            rescue SystemExit => e
              [e.class.name, e.success?]
            end
            "#,
        );
        run_test_once(
            r#"
            begin
              Process.exit(0)
            rescue SystemExit => e
              [e.class.name, e.success?, e.status]
            end
            "#,
        );
    }

    /// `Process.getpgid(<missing>)` should surface ESRCH as the
    /// matching `Errno::ESRCH` (not abort, not generic
    /// RuntimeError). 2^31-1 is a portable "definitely-no-such-pid"
    /// placeholder.
    #[test]
    fn process_getpgid_missing_pid_raises_esrch() {
        run_test_error(r#"Process.getpgid(2_147_483_646)"#);
    }

    #[test]
    fn process_priority_and_groups() {
        // PRIO_* selectors are defined and getpriority returns an Integer.
        run_test_once(r#"Process.getpriority(Process::PRIO_PROCESS, 0).is_a?(Integer)"#);
        run_test_once(r#"Process.getpriority(Process::PRIO_PGRP, 0).is_a?(Integer)"#);
        run_test_once(r#"Process.getpriority(Process::PRIO_USER, 0).is_a?(Integer)"#);
        // setpriority back to the current value is a no-op that returns 0.
        run_test_once(
            r#"Process.setpriority(Process::PRIO_PROCESS, 0, Process.getpriority(Process::PRIO_PROCESS, 0))"#,
        );
        // groups is an Array of Integers; maxgroups is an Integer.
        run_test_once(r#"Process.groups.all? { |g| g.is_a?(Integer) }"#);
        run_test_once(r#"Process.maxgroups.is_a?(Integer)"#);
    }

    #[test]
    fn process_getpriority_invalid_which_raises() {
        // EINVAL: an out-of-range `which` selector.
        run_test_error(r#"Process.getpriority(99, 0)"#);
    }

    #[test]
    fn process_setpriority_invalid_which_raises() {
        // EINVAL: an out-of-range `which` selector hits the
        // setpriority failure arm.
        run_test_error(r#"Process.setpriority(99, 0, 0)"#);
    }
}

#[cfg(test)]
mod new_api_tests {
    use crate::tests::*;

    #[test]
    fn process_argv0_frozen_stable() {
        run_test_once(
            r#"
            [
              Process.argv0.is_a?(String),
              Process.argv0.frozen?,
              Process.argv0.equal?(Process.argv0),
            ]
            "#,
        );
        // Reassigning $0 must not affect argv0.
        run_test_no_result_check(
            r#"
            orig = Process.argv0.dup
            $0 = "renamed"
            raise "argv0 changed" unless Process.argv0 == orig
            "#,
        );
    }

    #[test]
    fn process_clock_getres_forms() {
        run_tests(&[
            r#"Process.clock_getres(:GETTIMEOFDAY_BASED_CLOCK_REALTIME, :nanosecond)"#,
            r#"Process.clock_getres(:TIME_BASED_CLOCK_REALTIME, :nanosecond)"#,
            r#"Process.clock_getres(:GETRUSAGE_BASED_CLOCK_PROCESS_CPUTIME_ID, :nanosecond)"#,
            r#"Process.clock_getres(Process::CLOCK_REALTIME, :nanosecond) <= 10_000_000"#,
            r#"Process.clock_getres(Process::CLOCK_MONOTONIC).is_a?(Float)"#,
        ]);
        run_test_error(r#"Process.clock_getres(:NO_SUCH_CLOCK)"#);
    }

    #[test]
    fn process_clock_gettime_nil_unit() {
        run_test_once(r#"Process.clock_gettime(Process::CLOCK_REALTIME, nil).is_a?(Float)"#);
    }

    #[test]
    fn process_warmup_and_waitall() {
        run_test_once(r#"Process.warmup"#);
        // `waitall` reaps EVERY child of the process, so it must run
        // inside a forked child: the cargo test harness runs many tests
        // in one process, and a bare waitall here would steal the `ruby`
        // comparison subprocesses of concurrently running tests.
        run_test_once(
            r#"
            r, w = IO.pipe
            pid = fork do
              r.close
              pids = [fork { exit 2 }, fork { exit 1 }]
              a = Process.waitall
              ok = a.size == 2 && pids.all? { |p| st = a.assoc(p); st && st[1].is_a?(Process::Status) }
              w.write([ok, a.map { |_, st| st.exitstatus }.sort, Process.waitall].inspect)
              w.close
              exit
            end
            w.close
            res = r.read
            Process.wait(pid)
            res
            "#,
        );
    }

    #[test]
    fn process_maxgroups_roundtrip() {
        run_test_once(
            r#"
            n = Process.maxgroups
            begin
              Process.maxgroups = n - 1
              r = Process.maxgroups
            ensure
              Process.maxgroups = n
            end
            [n.is_a?(Integer), r == n - 1]
            "#,
        );
        run_test_error(r#"Process.maxgroups = 0"#);
    }

    #[test]
    fn process_id_modules() {
        run_test_once(
            r#"
            [
              Process::UID.rid == Process.uid,
              Process::UID.eid == Process.euid,
              Process::GID.rid == Process.gid,
              Process::GID.eid == Process.egid,
              Process::Sys.getuid == Process.uid,
              Process::Sys.geteuid == Process.euid,
              Process::Sys.getgid == Process.gid,
              Process::Sys.getegid == Process.egid,
            ]
            "#,
        );
    }

    #[test]
    fn process_id_setter_type_errors() {
        // Only the argument-validation paths: actually changing ids is
        // environment-dependent (needs root).
        run_test_error(r#"Process.uid = Object.new"#);
        run_test_error(r#"Process.egid = Object.new"#);
        run_test_error(r#"Process.euid = "no-such-user-xyzzy""#);
    }

    #[test]
    fn process_wait_wnohang_nil() {
        // The sync byte gates the WNOHANG probe: the child has provably
        // reached its `sleep` before the parent asks whether it exited,
        // so "no child ready yet" is a fact about a live child rather
        // than a race with one still starting up.
        run_test_once(
            r#"
            r, w = IO.pipe
            pid = fork { r.close; Signal.trap("TERM") { exit! }; w << 1; w.close; sleep }
            w.close; r.read(1); r.close
            nh = Process.wait(pid, Process::WNOHANG)
            Process.kill("TERM", pid)
            reaped = Process.wait(pid)
            [nh, reaped == pid]
            "#,
        );
    }

    /// #2222: `Process::Status.wait` never raises for a `waitpid(2)`
    /// that failed. The errno travels in a Status whose pid is -1, and
    /// `Process.wait` is who raises it, also when the Status came out of
    /// a fiber scheduler's `#process_wait`. In a child of this process,
    /// since these wait for any child; the child also checks that a
    /// backtick's command writes to this process's own stderr.
    #[test]
    fn status_wait_carries_the_errno_of_a_failed_wait() {
        run_test_once(
            r##"
            read, write = IO.pipe
            if (pid = fork)
              write.close
              got = read.read
              read.close
              Process.wait(pid)
              [got, $?.exitstatus]
            else
              read.close
              t = ->(&b) { b.call rescue "#{$!.class}: #{$!.message}" }
              out = []
              # A `waitpid(2)` that fails is a Status with a pid of -1 from
              # `Process::Status.wait`, and that errno from `Process.wait`.
              st = Process::Status.wait(-1, 999999)
              out << [st.inspect, st.pid, st.to_i, st.frozen?]
              out << t.() { Process.wait(-1, 999999) }
              out << t.() { Process.wait2(-1, 999999) }
              st = Process::Status.wait
              out << [st.inspect, st.pid, st.dup.inspect]
              out << t.() { Process.wait }
              out << t.() { Process.waitall }
              out << $?
              # Through a fiber scheduler's `#process_wait` too.
              sched = Class.new do
                def block(*) = nil
                def unblock(*) = nil
                def kernel_sleep(*) = nil
                def io_wait(*) = nil
                def fiber(&b) = Fiber.new(blocking: false, &b).tap(&:resume)
                def process_wait(pid, flags) = Fiber.blocking { Process::Status.wait(pid, flags) }
              end
              Fiber.set_scheduler(sched.new)
              Fiber.new(blocking: false) do
                out << t.() { Process.wait(-1, 999998) }
                out << t.() { Process.wait }
                out << t.() { Process.waitall }
                out << Process::Status.wait(-1, 999998).inspect
              end.resume
              # `Process.waitall` ends on `ECHILD` alone: another errno is raised.
              sched.define_method(:process_wait) do |pid, _|
                Fiber.blocking { Process::Status.wait(pid, 999998) }
              end
              Fiber.new(blocking: false) { out << t.() { Process.waitall } }.resume
              Fiber.set_scheduler(nil)
              # The backtick's child writes to this process's stderr, in its turn.
              r, w = IO.pipe
              $stderr.reopen(w)
              $stderr.write("A")
              out << `echo out; echo B >&2`
              $stderr.write("C")
              $stderr.reopen(File::NULL)
              w.close
              out << r.read
              write.write(out.inspect)
              write.close
              exit!(0)
            end
            "##,
        );
    }

    #[test]
    fn process_status_wait_class_method() {
        // Status.wait's wildcard (-1) form reaps any child, so isolate it
        // in a forked child (see process_warmup_and_waitall).
        run_test_once(
            r#"
            r, w = IO.pipe
            pid = fork do
              r.close
              res = []
              res << Process::Status.wait.pid
              cpid = fork { exit 3 }
              st = Process::Status.wait
              res << (st.instance_of?(Process::Status) && st.pid == cpid && st.exitstatus == 3)
              # $? untouched by Status.wait
              res << $?.nil?
              w.write(res.inspect)
              w.close
              exit
            end
            w.close
            res = r.read
            Process.wait(pid)
            res
            "#,
        );
    }

    /// A `fork { }` child ends like a process, not like a block: its
    /// `at_exit` handlers run (after the block, and after an uncaught
    /// error's report), `exit` inside the block keeps its status, and a
    /// handler's own `exit` overrides the block's.
    #[test]
    fn fork_block_child_runs_the_exit_sequence() {
        run_test_once(
            r#"
            r, w = IO.pipe
            pid = fork do
              r.close
              at_exit { w.syswrite("at_exit ") }
              ObjectSpace.define_finalizer(Object.new, proc { w.syswrite("finalizer ") })
              w.syswrite("block ")
            end
            w.close
            s = r.read
            _, st = Process.wait2(pid)
            [s, st.exitstatus]
            "#,
        );
        run_test_once(
            r#"
            r, w = IO.pipe
            pid = fork do
              r.close
              at_exit { w.syswrite("at_exit ") }
              exit 3
            end
            w.close
            s = r.read
            _, st = Process.wait2(pid)
            [s, st.exitstatus]
            "#,
        );
        run_test_once(
            r#"
            pid = fork do
              at_exit { exit 5 }
              exit 3
            end
            _, st = Process.wait2(pid)
            st.exitstatus
            "#,
        );
        run_test_once(
            r#"
            r, w = IO.pipe
            pid = fork do
              r.close
              $stderr.reopen(w)
              at_exit { w.syswrite("at_exit(#{$!.message}) ") }
              raise "boom"
            end
            w.close
            s = r.read
            _, st = Process.wait2(pid)
              [s.include?("boom (RuntimeError)"), s.end_with?("at_exit(boom) "), st.exitstatus]
            "#,
        );
        // A signal exception leaving the block kills the child with that
        // signal, after its `at_exit` handlers; an `Interrupt` also reports
        // itself first, as the main script's does.
        run_test_once(
            r#"
            r, w = IO.pipe
            pid = fork do
              r.close
              $stderr.reopen(w)
              at_exit { w.syswrite("at_exit ") }
              raise Interrupt
            end
            w.close
            s = r.read
            _, st = Process.wait2(pid)
            pid2 = fork do
              r.close
              $stderr.reopen(File::NULL)
              raise SignalException, "TERM"
            end
            _, st2 = Process.wait2(pid2)
            [s.include?("Interrupt"), s.end_with?("at_exit "), st.signaled?, st.termsig, st2.signaled?, st2.termsig]
            "#,
        );
    }

    /// A fork from a thread other than main: the forking thread is the
    /// child's only thread and its main (its own GVL handle, not the
    /// `Vm`'s main one, is the survivor's).
    #[test]
    fn fork_from_a_non_main_thread() {
        run_test_once(
            r#"
            Thread.new do
              pid = fork do
                fine = Thread.current == Thread.main && Thread.list.size == 1
                fine &&= Thread.new { 3 }.value == 3
                exit!(fine ? 0 : 1)
              end
              Process.wait2(pid)[1].exitstatus
            end.value
            "#,
        );
    }

    /// A fork after other threads have finished: the child must not
    /// touch their kernel threads' handles, which name threads of the
    /// parent (#2423: with three of them the child died of SIGSEGV in
    /// `pthread_detach` before it ran any Ruby).
    #[test]
    fn fork_after_threads_have_finished() {
        run_test_once(
            r#"
            res = []
            [1, 3, 8].each do |n|
              n.times.map { Thread.new { 1 } }.each(&:join)
              pid = fork { exit!(Thread.list.size == 1 ? 7 : 1) }
              st = Process.wait2(pid)[1]
              res << [st.signaled?, st.exitstatus]
            end
            res
            "#,
        );
    }

    /// A fork while another thread keeps taking and releasing the GVL
    /// (`Thread.pass`): the child must neither inherit that thread nor
    /// a lock it held at the instant of the fork. The child is the
    /// forking thread alone, as main, and can still run a thread and
    /// park. A wedged child is killed after a deadline and counted as
    /// a failure rather than hanging the test.
    #[test]
    fn fork_while_another_thread_contends_for_the_gvl() {
        run_test_once(
            r#"
            t = Thread.new { loop { Thread.pass } }
            ok = 0
            20.times do
              pid = fork do
                fine = Thread.list.size == 1 && Thread.current == Thread.main
                fine &&= Thread.new { 2 }.value == 2
                sleep 0.001
                exit!(fine ? 0 : 1)
              end
              deadline = Process.clock_gettime(Process::CLOCK_MONOTONIC) + 5
              st = nil
              until (st = Process.wait2(pid, Process::WNOHANG))
                if Process.clock_gettime(Process::CLOCK_MONOTONIC) > deadline
                  Process.kill(:KILL, pid)
                  Process.wait(pid)
                  break
                end
                sleep 0.001
              end
              ok += 1 if st && st[1].exitstatus == 0
            end
            t.kill
            t.join
            ok
            "#,
        );
    }

    #[test]
    fn process_detach_type_errors() {
        run_test_error(r#"Process.detach(Object.new)"#);
        run_test_once(
            r#"
            pid = fork { exit 5 }
            w = Process.detach(pid)
            [w.pid == pid, w.value.exitstatus]
            "#,
        );
    }

    #[test]
    fn process_kill_from_thread_defers_handler_to_main() {
        // A trap handler for a self-signal sent from a NON-main thread
        // runs later on the main thread. The busy loop only terminates
        // if the deferred signal's poll-flag wakeup survives the killer
        // thread's own (gated) poll — regression test for the wakeup
        // being swallowed. Run in a forked child so a starvation bug
        // fails fast (parent times out and kills it) instead of wedging
        // the whole harness.
        run_test_once(
            r#"
            r, w = IO.pipe
            pid = fork do
              r.close
              f = nil
              Signal.trap(:TERM) { f = 1 }
              Thread.new { Process.kill(:TERM, Process.pid) }.join
              nil until f
              w.write("handler-on-main")
              w.close
              exit
            end
            w.close
            got = nil
            100.times do
              break if (got = r.read_nonblock(64, exception: false)) && got != :wait_readable
              sleep 0.1
            end
            if got.nil? || got == :wait_readable
              Process.kill(:KILL, pid) rescue nil
              got = "starved"
            end
            Process.wait(pid)
            [got, $?.exitstatus]
            "#,
        );
    }

    #[test]
    fn process_kill_from_thread_defers_gc_and_keeps_wakeup() {
        // Same deferred-delivery setup, but the killer thread KEEPS
        // RUNNING after the kill: its poll points fire with the signal
        // still pending, taking the gated branch in `execute_gc`, which
        // must (a) defer the collection — a GC at a gated poll with an
        // undrained signal has been observed to free live state and
        // wedge the process at exit — and (b) leave the poll flag armed
        // so main's allocation-free `nil until f` spin still polls and
        // runs the handler.
        run_test_once(
            r#"
            r, w = IO.pipe
            pid = fork do
              r.close
              f = nil
              Signal.trap(:TERM) { f = 1 }
              Thread.new do
                Process.kill(:TERM, Process.pid)
                50.times { Array.new(64) { +"x" } }
              end.join
              nil until f
              w.write("renudged-to-main")
              w.close
              exit
            end
            w.close
            got = nil
            100.times do
              break if (got = r.read_nonblock(64, exception: false)) && got != :wait_readable
              sleep 0.1
            end
            if got.nil? || got == :wait_readable
              Process.kill(:KILL, pid) rescue nil
              got = "starved"
            end
            Process.wait(pid)
            [got, $?.exitstatus]
            "#,
        );
    }

    #[test]
    fn signal_delivered_while_another_thread_is_parked() {
        // A trap handler on MAIN must still run while a second thread sits
        // parked inside `sleep`. Under the former M:1 scheduler a parked
        // thread pinned the scheduler-entry depth that gated signal
        // delivery, so no `Signal.trap` handler ever ran again: `nil
        // until f` spun forever, and the next blocking write surfaced the
        // internal `__monoruby_signal_interrupt__` marker as a
        // RuntimeError. Kept as a regression test for delivery to main.
        //
        // Forked, like the two tests above, so a starvation regression
        // fails by timeout instead of wedging the harness.
        run_test_once(
            r#"
            r, w = IO.pipe
            pid = fork do
              r.close
              f = nil
              Signal.trap(:TERM) { f = 1 }
              Thread.new { sleep }          # parked, never joined
              Process.kill(:TERM, Process.pid)
              nil until f
              w.write("handler-ran")        # must not raise
              w.close
              exit
            end
            w.close
            got = nil
            100.times do
              break if (got = r.read_nonblock(64, exception: false)) && got != :wait_readable
              sleep 0.1
            end
            if got.nil? || got == :wait_readable
              Process.kill(:KILL, pid) rescue nil
              got = "starved"
            end
            Process.wait(pid)
            [got, $?.exitstatus]
            "#,
        );
    }

    #[test]
    fn process_kill_group_signal_forms() {
        // Signal-name parsing for the group forms ("-TERM", negative
        // Integer) plus the non-Int/String rejection. The actual group
        // delivery is exercised by ruby/spec (needs a setsid'd child).
        run_test_error(r#"Process.kill(Object.new, $$)"#);
        run_test_error(r#"Process.kill("-NOPE", $$)"#);
    }

    #[test]
    fn process_getrlimit_to_str_coercion() {
        run_test_once(
            r#"
            o = Object.new
            def o.to_str = "CORE"
            Process.getrlimit(o) == Process.getrlimit(:CORE)
            "#,
        );
    }

    #[test]
    fn process_tms_new_positional() {
        run_test_once(
            r#"
            t = Process::Tms.new(1, 2, 3, 4)
            u = Process::Tms.new
            u.utime = 9
            [t.utime, t.stime, t.cutime, t.cstime, u.utime]
            "#,
        );
    }

    #[test]
    fn process_setproctitle_returns_title() {
        run_test_no_result_check(
            r#"
            old = $0
            r = Process.setproctitle("monoruby-test-title")
            raise "bad return" unless r == "monoruby-test-title"
            raise "$0 changed" unless $0 == old
            Process.setproctitle(old)
            "#,
        );
    }

    #[test]
    fn process_groups_assignment() {
        // Only meaningful as root; both sides behave identically either
        // way (EPERM raises on both), so compare the observable outcome.
        run_test_once(
            r#"
            # Linux-only: the macOS CI runner's CRuby dies on this
            # setgroups round-trip in a way no rescue can normalize.
            if RUBY_PLATFORM =~ /linux/
              begin
                g = Process.groups
                Process.groups = g
                (Process.groups.sort == g.sort)
              rescue SystemCallError
                # Unprivileged callers get EPERM; root succeeds.
                :syscall_error
              end
            else
              :skipped
            end
            "#,
        );
    }

    #[test]
    fn process_daemon_in_subprocess() {
        // daemon() detaches the calling process, so exercise it in a
        // forked child; the detached grandchild reports through a file.
        run_test_once(
            r#"
            require "tmpdir"
            Dir.mktmpdir do |d|
              out = File.join(d, "out")
              pid = fork do
                before = Process.pid
                Process.daemon(true, true)
                File.write(out, (before == Process.pid).to_s)
                exit
              end
              Process.wait(pid)
              50.times do
                break if File.exist?(out) && File.size(out) > 0
                sleep 0.1
              end
              File.read(out)
            end
            "#,
        );
    }

    #[test]
    fn etc_passwd_group_database() {
        // `Etc` is CRuby's ext/etc (monoruby_capi/ext/etc).
        run_test_once(
            r#"
            require "etc"
            pw = Etc.getpwnam("root")
            gr = Etc.getgrgid(0)
            me = Etc.getpwuid(Process.uid)
            [
              pw.uid, pw.gid, pw.dir.is_a?(String), pw.shell.is_a?(String),
              Etc.getpwuid(0).name, gr.name, gr.mem.is_a?(Array),
              Etc.getgrnam(gr.name).gid, me.name.is_a?(String),
              Etc.getgrgid(Process.gid).gid == Process.gid,
            ]
            "#,
        );
        run_test_error(r#"require "etc"; Etc.getpwnam("no-such-user-xyzzy")"#);
        run_test_error(r#"require "etc"; Etc.getgrnam("no-such-group-xyzzy")"#);
    }

    #[test]
    fn process_id_setters_to_current_ids() {
        // Setting each id to its CURRENT value succeeds even without
        // privileges, exercising every setter's happy path (and the
        // String-name resolution) portably.
        run_test_once(
            r#"
            require "etc"
            a = []
            a << (Process.uid = Process.uid)
            a << (Process.gid = Process.gid)
            a << (Process.euid = Process.euid)
            a << (Process.egid = Process.egid)
            Process.euid = Etc.getpwuid(Process.uid).name
            a << (Process.euid == Process.uid)
            a
            "#,
        );
    }

    #[test]
    fn process_clock_getres_units_and_clocks() {
        run_tests(&[
            r#"Process.clock_getres(:TIMES_BASED_CLOCK_MONOTONIC, :nanosecond).is_a?(Integer)"#,
            r#"Process.clock_getres(:TIMES_BASED_CLOCK_PROCESS_CPUTIME_ID, :nanosecond).is_a?(Integer)"#,
            r#"Process.clock_getres(:CLOCK_BASED_CLOCK_PROCESS_CPUTIME_ID, :nanosecond)"#,
            r#"Process.clock_getres(:TIME_BASED_CLOCK_REALTIME, :second)"#,
            r#"Process.clock_getres(:TIME_BASED_CLOCK_REALTIME, :millisecond)"#,
            r#"Process.clock_getres(:TIME_BASED_CLOCK_REALTIME, :microsecond)"#,
            r#"Process.clock_getres(:TIME_BASED_CLOCK_REALTIME, :float_millisecond)"#,
            r#"Process.clock_getres(:TIME_BASED_CLOCK_REALTIME, :float_microsecond)"#,
            r#"Process.clock_getres(:TIME_BASED_CLOCK_REALTIME).is_a?(Float)"#,
            r#"Process.clock_getres(:TIME_BASED_CLOCK_REALTIME, nil).is_a?(Float)"#,
        ]);
        run_test_error(r#"Process.clock_getres(:TIME_BASED_CLOCK_REALTIME, :bogus_unit)"#);
        // Unsupported emulation clock: Errno::EINVAL, like CRuby.
        run_test_error(
            r#"Process.clock_getres(:GETTIMEOFDAY_BASED_CLOCK_PROCESS_CPUTIME_ID, :nanosecond)"#,
        );
        run_test_error(r#"Process.clock_getres(:TIME_BASED_CLOCK_REALTIME, 1)"#);
    }

    #[test]
    fn process_status_wait_wnohang_and_flags() {
        // Isolated in a fork (wildcard reaping); exits via `exit` so the
        // child's coverage profile is flushed.
        run_test_once(
            r#"
            r, w = IO.pipe
            pid = fork do
              r.close
              res = []
              cr, cw = IO.pipe
              cpid = fork { cr.close; Signal.trap("TERM") { exit! }; cw << 1; cw.close; sleep }
              cw.close
              res << Process::Status.wait(cpid, Process::WNOHANG)
              cr.read(1); cr.close
              Process.kill("TERM", cpid)
              st = Process::Status.wait(cpid, 0)
              res << (st.pid == cpid)
              w.write(res.inspect)
              w.close
              exit
            end
            w.close
            res = r.read
            Process.wait(pid)
            res
            "#,
        );
    }

    #[test]
    fn process_daemon_arg_validation() {
        // Validated BEFORE the fork — must raise in-process.
        run_test_error(r#"Process.daemon(1)"#);
        run_test_error(r#"Process.daemon(true, "true")"#);
    }

    #[test]
    fn process_group_ids_by_name() {
        // A group given by name goes through getgrnam(3): the effective
        // gid set to its current value (allowed without privileges), and
        // the supplementary groups set to themselves (EPERM unless root,
        // after the names were resolved either way). A gid with no entry
        // in the database stays an Integer.
        run_test_once(
            r#"
            require "etc"
            name = ->(gid) { Etc.getgrgid(gid).name rescue gid }
            before = Process.egid
            Process.egid = name.(before)
            groups = if RUBY_PLATFORM =~ /linux/
              begin
                g = Process.groups
                Process.groups = g.map(&name)
                Process.groups.sort == g.sort
              rescue SystemCallError
                true
              end
            else
              true
            end
            [Process.egid == before, groups]
            "#,
        );
    }

    #[test]
    fn process_groups_set_by_name_error() {
        run_test_error(r#"Process.groups = ["no-such-group-xyzzy"]"#);
        run_test_error(r#"Process.maxgroups = -3"#);
    }

    #[test]
    fn process_daemon_default_args() {
        // Default daemon(): chdir("/") and /dev/null std streams apply in
        // the detached grandchild, which reports its state through a file
        // and exits normally (flushing its coverage profile).
        run_test_once(
            r#"
            require "tmpdir"
            Dir.mktmpdir do |d|
              out = File.join(d, "out")
              pid = fork do
                Process.daemon
                File.write(out, [Dir.pwd, STDOUT.fileno, STDERR.fileno].inspect)
                exit
              end
              Process.wait(pid)
              50.times do
                break if File.exist?(out) && File.size(out) > 0
                sleep 0.1
              end
              File.read(out)
            end
            "#,
        );
    }

    #[test]
    fn process_fork_dispatches_through_fork() {
        run_test_once(
            r#"
            [Process.respond_to?(:_fork), Process.respond_to?(:fork)]
            "#,
        );
        // An overridden _fork intercepts fork (returning a fake parent pid).
        run_test_once(
            r#"
            called = nil
            Process.singleton_class.send(:alias_method, :__orig_fork, :_fork)
            def Process._fork
              42
            end
            begin
              pid = Process.fork { raise "block must not run" }
              [pid, pid.equal?(42)]
            ensure
              Process.singleton_class.send(:alias_method, :_fork, :__orig_fork)
            end
            "#,
        );
    }
}

/// `Process.__pty_open` -> [master_fd, slave_fd, slave_name]
///
/// A new pseudo-terminal, as CRuby's ext/pty `getDevice` opens one:
/// `posix_openpt` + `grantpt` + `unlockpt`, then the slave by name. Both
/// descriptors are close-on-exec and neither becomes this process's
/// controlling terminal. stdlib/pty.rb wraps them in IO objects.
#[monoruby_builtin]
fn pty_open(_: &mut Executor, globals: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    // SAFETY: plain libc calls on descriptors `open_pty` owns.
    match unsafe { open_pty() } {
        Ok((master, slave, name)) => Ok(Value::array_from_vec(vec![
            Value::integer(master as i64),
            Value::integer(slave as i64),
            Value::string_from_str(&name.to_string_lossy()),
        ])),
        Err((what, err)) => Err(MonorubyErr::errno_with_msg(&globals.store, &err, what)),
    }
}

/// Master fd, slave fd and the slave's device name.
type PtyPair = (i32, i32, std::ffi::CString);

/// The pty pair behind `Process.__pty_open`, or the call that failed with
/// its errno (taken before the master is closed again).
///
/// # Safety
/// Only libc calls; the name `ptsname` returns is copied out at once (the
/// GVL is held, so no other Ruby thread calls it meanwhile).
unsafe fn open_pty() -> std::result::Result<PtyPair, (&'static str, std::io::Error)> {
    let check = |ok: bool, what| {
        ok.then_some(())
            .ok_or_else(|| (what, std::io::Error::last_os_error()))
    };
    unsafe {
        let master = libc::posix_openpt(libc::O_RDWR | libc::O_NOCTTY);
        check(master >= 0, "posix_openpt()")?;
        libc::fcntl(master, libc::F_SETFD, libc::FD_CLOEXEC);
        let slave = (|| {
            check(
                libc::grantpt(master) == 0 && libc::unlockpt(master) == 0,
                "grantpt()",
            )?;
            let name = libc::ptsname(master);
            check(!name.is_null(), "ptsname()")?;
            let name = std::ffi::CStr::from_ptr(name).to_owned();
            let slave = libc::open(
                name.as_ptr(),
                libc::O_RDWR | libc::O_NOCTTY | libc::O_CLOEXEC,
            );
            check(slave >= 0, "open()")?;
            Ok((master, slave, name))
        })();
        slave.inspect_err(|_| _ = libc::close(master))
    }
}
