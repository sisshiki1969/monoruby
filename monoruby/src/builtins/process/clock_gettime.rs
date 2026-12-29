#[derive(Debug, Clone, Default)]
pub(super) struct TimeSpec {
    pub tv_sec: i64,
    pub tv_nsec: i64,
}

impl TimeSpec {
    pub fn sec(&self) -> i64 {
        self.tv_sec + self.tv_nsec / 1_000_000_000
    }

    pub fn millisec(&self) -> i64 {
        self.tv_sec * 1_000 + self.tv_nsec / 1_000_000
    }

    pub fn microsec(&self) -> i64 {
        self.tv_sec * 1_000_000 + self.tv_nsec / 1_000
    }

    pub fn nanosec(&self) -> i64 {
        self.tv_sec * 1_000_000_000 + self.tv_nsec
    }
}

pub(super) fn clock_gettime(clk_id: i32, tp: &mut TimeSpec) -> Result<(), i32> {
    // `clockid_t` is `i32` on Linux and `u32` on macOS; `as _` defers to
    // the libc signature. errno is read via `std::io::Error::last_os_error`
    // rather than `__errno_location` (glibc) / `__error` (macOS) so we
    // don't have to fork on platform.
    //
    // monoruby's startup.rb hard-codes the Linux numeric values for
    // `Process::CLOCK_*`, so on macOS we have to translate them to the
    // host's clockid_t before the libc call. Without this, anything
    // calling `Process.clock_gettime(Process::CLOCK_MONOTONIC)` (which
    // benchmark-driver and bin/bench do) gets EINVAL because Linux
    // CLOCK_MONOTONIC=1 isn't a valid clockid on macOS (where MONOTONIC
    // is 6). Unknown ids pass through unchanged so they still surface
    // as EINVAL.
    let clk_id = translate_clk_id(clk_id);
    unsafe {
        let res = libc::clock_gettime(clk_id as _, tp as *mut _ as *mut libc::timespec);
        if res == 0 {
            Ok(())
        } else {
            Err(std::io::Error::last_os_error().raw_os_error().unwrap_or(0))
        }
    }
}

#[cfg(target_os = "macos")]
fn translate_clk_id(linux_id: i32) -> i32 {
    // Linux clockid_t → macOS clockid_t. The Linux numbers come from
    // `Process::CLOCK_*` defined in startup.rb. macOS lacks
    // `*_COARSE` / `BOOTTIME` / `*_ALARM` flavours, so we fall back to
    // the nearest semantic equivalent (the coarse approximations match
    // CRuby-on-macOS behaviour, which silently substitutes too).
    match linux_id {
        0 => libc::CLOCK_REALTIME as i32,
        1 => libc::CLOCK_MONOTONIC as i32,
        2 => libc::CLOCK_PROCESS_CPUTIME_ID as i32,
        3 => libc::CLOCK_THREAD_CPUTIME_ID as i32,
        4 => libc::CLOCK_MONOTONIC_RAW as i32,
        5 => libc::CLOCK_MONOTONIC_RAW_APPROX as i32,
        6 => libc::CLOCK_MONOTONIC as i32,
        7 | 8 | 9 => libc::CLOCK_UPTIME_RAW as i32,
        other => other,
    }
}

#[cfg(not(target_os = "macos"))]
#[inline]
fn translate_clk_id(linux_id: i32) -> i32 {
    linux_id
}

/// The clocks `Process.clock_gettime` emulates with other functions,
/// named by a Symbol (CRuby's `rb_clock_gettime`). `None`: not one of
/// them on this platform, `Errno::EINVAL` there.
pub(super) fn emulated(name: &str) -> Option<TimeSpec> {
    fn ticks(n: i64) -> TimeSpec {
        // SAFETY: sysconf touches no memory.
        let hz = match unsafe { libc::sysconf(libc::_SC_CLK_TCK) } {
            hz if hz > 0 => hz,
            _ => 100,
        };
        TimeSpec {
            tv_sec: n / hz,
            tv_nsec: (n % hz) * 1_000_000_000 / hz,
        }
    }
    fn since_epoch() -> std::time::Duration {
        std::time::SystemTime::now()
            .duration_since(std::time::UNIX_EPOCH)
            .unwrap_or_default()
    }
    Some(match name {
        // gettimeofday(2): microseconds.
        "GETTIMEOFDAY_BASED_CLOCK_REALTIME" => {
            let now = since_epoch();
            TimeSpec {
                tv_sec: now.as_secs() as i64,
                tv_nsec: now.subsec_micros() as i64 * 1_000,
            }
        }
        // time(2): seconds.
        "TIME_BASED_CLOCK_REALTIME" => TimeSpec {
            tv_sec: since_epoch().as_secs() as i64,
            tv_nsec: 0,
        },
        // times(2): what it returns, the ticks since a point in the past.
        "TIMES_BASED_CLOCK_MONOTONIC" => {
            // SAFETY: a zeroed `tms` is a valid one for times(2) to fill.
            let mut buf: libc::tms = unsafe { std::mem::zeroed() };
            // SAFETY: `buf` is valid for writes.
            ticks(unsafe { libc::times(&mut buf) } as i64)
        }
        // getrusage(2): user and system time of the process.
        "GETRUSAGE_BASED_CLOCK_PROCESS_CPUTIME_ID" => {
            let mut usage = super::rusage::Rusage::default();
            super::rusage::getrusage(super::rusage::RusageWho::Self_, &mut usage);
            let usec = usage.ru_utime.usec + usage.ru_stime.usec;
            TimeSpec {
                tv_sec: usage.ru_utime.sec + usage.ru_stime.sec + usec / 1_000_000,
                tv_nsec: usec % 1_000_000 * 1_000,
            }
        }
        // times(2): user and system time of the process, in ticks.
        "TIMES_BASED_CLOCK_PROCESS_CPUTIME_ID" => {
            // SAFETY: as above.
            let mut buf: libc::tms = unsafe { std::mem::zeroed() };
            // SAFETY: as above.
            unsafe { libc::times(&mut buf) };
            ticks(buf.tms_utime as i64 + buf.tms_stime as i64)
        }
        // clock(3): CLOCKS_PER_SEC is 1,000,000 wherever POSIX's XSI is.
        "CLOCK_BASED_CLOCK_PROCESS_CPUTIME_ID" => {
            unsafe extern "C" {
                fn clock() -> libc::clock_t;
            }
            // SAFETY: clock(3) takes no arguments and touches no memory.
            let usec = unsafe { clock() } as i64;
            TimeSpec {
                tv_sec: usec / 1_000_000,
                tv_nsec: usec % 1_000_000 * 1_000,
            }
        }
        // mach_absolute_time(): the clock behind CLOCK_UPTIME_RAW.
        #[cfg(target_os = "macos")]
        "MACH_ABSOLUTE_TIME_BASED_CLOCK_MONOTONIC" => {
            let mut tp = TimeSpec::default();
            // SAFETY: `TimeSpec` has the layout of `timespec`, as in
            // `clock_gettime` above.
            unsafe {
                libc::clock_gettime(
                    libc::CLOCK_UPTIME_RAW,
                    &mut tp as *mut _ as *mut libc::timespec,
                )
            };
            tp
        }
        _ => return None,
    })
}

/// `mach_timebase_info`: one tick of `mach_absolute_time()` is
/// `numer / denom` nanoseconds.
#[cfg(target_os = "macos")]
pub(super) fn mach_timebase() -> (f64, f64) {
    #[repr(C)]
    struct Info {
        numer: u32,
        denom: u32,
    }
    unsafe extern "C" {
        fn mach_timebase_info(info: *mut Info) -> libc::c_int;
    }
    let mut info = Info { numer: 1, denom: 1 };
    // SAFETY: `info` is valid for writes and has the layout of
    // `mach_timebase_info_data_t`.
    unsafe { mach_timebase_info(&mut info) };
    if info.denom == 0 {
        (1.0, 1.0)
    } else {
        (info.numer as f64, info.denom as f64)
    }
}
