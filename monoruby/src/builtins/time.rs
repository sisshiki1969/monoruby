use super::*;
use chrono::{
    DateTime, Datelike, Duration, FixedOffset, LocalResult, NaiveDate, NaiveDateTime, NaiveTime,
    TimeZone, Timelike, Utc,
};

//
// Time class
//

// --- the system local timezone, read through libc ------------------------
//
// chrono's own `Local` resolves the zone once and caches it for the life
// of the process. CRuby calls `tzset()`, which re-reads `TZ` every time,
// so `ENV['TZ'] = "Asia/Tokyo"` changes what `Time.now` reports from the
// next call on — and ruby/spec's `with_timezone` helper is built on
// exactly that. With the cached zone, every such spec saw the zone the
// process started in.
//
// `LocalTz` is a chrono `TimeZone` backed by `localtime_r` / `mktime`,
// so it also brings the zone *name* (`tm_zone`) and the DST flag
// (`tm_isdst`) that chrono does not expose at all.

unsafe extern "C" {
    /// Re-read `TZ` into libc's zone state. Not in the `libc` crate's
    /// public surface, but part of POSIX and present in every libc
    /// monoruby builds against.
    fn tzset();
}

/// Re-read `TZ` when the environment has changed since the last look.
/// `tzset()` itself is not cheap — glibc re-opens the zone file, and
/// finding `TZ` means a scan of `environ` — and these conversions sit on
/// `Time.now`'s path, so it runs only when monoruby wrote to the
/// environment since the previous conversion.
fn refresh_tz() {
    thread_local! {
        // Not a valid generation, so the first conversion always calls
        // `tzset` and picks up the `TZ` the process started with.
        static SEEN: std::cell::Cell<u64> = const { std::cell::Cell::new(u64::MAX) };
    }
    let generation = crate::builtins::hash::env_generation();
    if SEEN.with(|seen| seen.replace(generation)) != generation {
        // SAFETY: `tzset` only refreshes libc's own zone state.
        unsafe { tzset() };
    }
}

/// libc's broken-down local time for a UTC instant.
fn local_tm(utc_secs: i64) -> Option<libc::tm> {
    let t = utc_secs as libc::time_t;
    // SAFETY: `tzset` only refreshes libc's own zone state. `localtime_r`
    // writes into `tm`, which is zeroed (and so fully initialized) here,
    // and returns null for an instant it cannot represent.
    refresh_tz();
    unsafe {
        let mut tm: libc::tm = std::mem::zeroed();
        if libc::localtime_r(&t, &mut tm).is_null() {
            return None;
        }
        Some(tm)
    }
}

/// The local offset at a UTC instant. Falls back to UTC for an instant
/// libc rejects, which is what chrono's `Local` does with one too.
fn local_offset_at(utc_secs: i64) -> FixedOffset {
    let east = local_tm(utc_secs).map_or(0, |tm| tm.tm_gmtoff as i32);
    FixedOffset::east_opt(east).unwrap_or_else(|| FixedOffset::east_opt(0).unwrap())
}

/// The zone's abbreviation at a UTC instant (`"JST"`, `"EDT"`, …), or
/// `None` when libc has no name for it. This is `Time#zone`.
pub(crate) fn local_zone_name(utc_secs: i64) -> Option<String> {
    let tm = local_tm(utc_secs)?;
    if tm.tm_zone.is_null() {
        return None;
    }
    // SAFETY: `tm_zone` points at a NUL-terminated string owned by libc
    // (static storage, valid until the next `tzset`), which is read and
    // copied before returning.
    let name = unsafe { std::ffi::CStr::from_ptr(tm.tm_zone) };
    name.to_str()
        .ok()
        .filter(|s| !s.is_empty())
        .map(String::from)
}

/// Whether daylight saving time is in effect at a UTC instant.
pub(crate) fn local_is_dst(utc_secs: i64) -> bool {
    local_tm(utc_secs).is_some_and(|tm| tm.tm_isdst > 0)
}

/// The UTC instant a local wall clock names.
///
/// A wall clock in the hour a zone falls back names two instants, and
/// `isdst` says which: `Some(true)` the earlier one (the daylight side
/// of a fall-back), `Some(false)` and `None` the later one — CRuby's
/// own choice when `Time.local` is called without the argument.
///
/// A wall clock in the hour a zone *springs forward* names no instant
/// at all. CRuby extrapolates forward there whatever `isdst` says, from
/// the offset in force before the change.
///
/// libc is asked for offsets (`localtime_r`) and never for the instant
/// (`mktime`), which is how CRuby finds it too. `mktime` cannot be
/// relied on here: with `tm_isdst = -1` glibc picks the side of a
/// repeated hour by the *last* conversion it made, so the same call
/// answers differently depending on what ran before it; with
/// `tm_isdst = 1` in a zone that has no daylight time it goes looking
/// for one, over and over (against CRuby's 513 ns, `Time.local`
/// measured 35 us under `TZ=UTC` and 139 us under `TZ=Asia/Tokyo`);
/// every call is a `tzset`, which with `TZ` unset is a
/// `stat("/etc/localtime")` — a system call where `localtime_r` reads
/// the zone already loaded (1,240 ns against 455 with `TZ` set); and
/// macOS's refuses every year before 1900 outright. ruby-bench's sequel
/// pays for each `Time.local` on every DATETIME column of every row it
/// loads, since Sequel turns each back into a Time.
fn local_naive_to_utc_isdst(naive: NaiveDateTime, isdst: Option<bool>) -> Option<i64> {
    refresh_tz();
    // Away from a transition the wall clock names exactly one instant
    // and `isdst` has nothing to choose between.
    if let Some(t) = unique_instant_by_offset(naive) {
        return Some(t);
    }
    instant_near_offset_change(naive, isdst)
}

/// The local offset, in seconds east of UTC, at a UTC instant; `None`
/// for an instant libc cannot break down.
fn local_gmtoff_at(utc_secs: i64) -> Option<i64> {
    local_tm(utc_secs).map(|tm| tm.tm_gmtoff as i64)
}

/// The one UTC instant whose local wall clock is `naive`, or `None`
/// when that cannot be established in a handful of lookups: the wall
/// clock is within a day of an offset change (it may then name two
/// instants or none), or libc rejects an instant on the way.
///
/// Read the wall clock as if it were UTC, take the local offset there
/// as a first guess, and step back by it. If the offset at the instant
/// that gives is the guess, the instant's wall clock is the one asked
/// for; if the offset also holds a day either side, no other instant
/// shares it: a zone that falls back repeats an hour and one that
/// springs forward skips one, both within minutes of the change. A day
/// is far wider than either needs, and being wrong in this direction
/// only costs the search below — which is correct everywhere.
fn unique_instant_by_offset(naive: NaiveDateTime) -> Option<i64> {
    const DAY: i64 = 24 * 60 * 60;
    let as_utc = naive.and_utc().timestamp();
    let guess = local_gmtoff_at(as_utc)?;
    let t = as_utc.checked_sub(guess)?;
    // `t + offset(t) == as_utc` is "the wall clock at `t` is `naive`".
    let holds = local_gmtoff_at(t)? == guess
        && local_gmtoff_at(t.saturating_sub(DAY))? == guess
        && local_gmtoff_at(t.saturating_add(DAY))? == guess;
    holds.then_some(t)
}

/// The instant for a wall clock that may sit in a repeated or a skipped
/// stretch of local time.
///
/// An instant `t` shows the wall clock `naive` exactly when
/// `t + offset(t)` is `naive` read as UTC, so every answer is that
/// reading minus one of the offsets in force around it. No offset
/// reaches a day, which bounds where "around it" is: the offsets a day
/// either side and in the middle are the candidates, joined by whatever
/// offset a candidate instant turns out to have itself (two changes
/// inside the two days).
fn instant_near_offset_change(naive: NaiveDateTime, isdst: Option<bool>) -> Option<i64> {
    const DAY: i64 = 24 * 60 * 60;
    let as_utc = naive.and_utc().timestamp();
    let mut offsets: Vec<i64> = Vec::with_capacity(4);
    let add = |offsets: &mut Vec<i64>, o: Option<i64>| {
        if let Some(o) = o
            && !offsets.contains(&o)
        {
            offsets.push(o);
        }
    };
    for probe in [
        as_utc.saturating_sub(DAY),
        as_utc,
        as_utc.saturating_add(DAY),
    ] {
        add(&mut offsets, local_gmtoff_at(probe));
    }
    let mut named: Option<(i64, i64)> = None; // (earliest, latest)
    let mut i = 0;
    while let Some(&o) = offsets.get(i) {
        i += 1;
        let Some(t) = as_utc.checked_sub(o) else {
            continue;
        };
        let here = local_gmtoff_at(t);
        if here == Some(o) {
            named = Some(match named {
                Some((lo, hi)) => (lo.min(t), hi.max(t)),
                None => (t, t),
            });
        } else {
            add(&mut offsets, here);
        }
    }
    match named {
        // It happens once, or twice and only `isdst` can say which one
        // is meant: the daylight side of a fall-back is the earlier.
        Some((earliest, latest)) => Some(if isdst == Some(true) {
            earliest
        } else {
            latest
        }),
        // It does not happen at all: the clock jumped over it. CRuby
        // extrapolates from the last instant before the jump, whose
        // offset is the smallest of those around (a jump forward is an
        // offset going up) — the latest of the candidates.
        None => offsets.iter().filter_map(|o| as_utc.checked_sub(*o)).max(),
    }
}

pub(super) fn init(globals: &mut Globals) {
    globals.define_builtin_class_under_obj("Time", TIME_CLASS, ObjTy::TIME);
    // No class-level `new` here: `Time.new` resolves to the generic
    // `Class#new` (builtins/class.rb) — allocate via `time_alloc_func`,
    // then dispatch `#initialize`. Routing through the one true dispatch
    // path keeps subclass-overridden `initialize` (positional *and*
    // keyword arguments) working.
    globals.define_builtin(
        TIME_CLASS,
        builtin_sig("initialize", TIME_INITIALIZE_SIG).private(),
    );
    globals.define_builtin(
        TIME_CLASS,
        builtin_sig("local", TIME_LOCAL_SIG).class_method(),
    );
    globals.define_builtin(TIME_CLASS, builtin_sig("utc", TIME_GM_SIG).class_method());
    // `Time.mktime` / `.gm` are `rb_define_alias`es of `.local` / `.utc`.
    let time_meta = globals.store.get_metaclass(TIME_CLASS).id();
    globals.define_builtin_alias(time_meta, "mktime", "local");
    globals.define_builtin_alias(time_meta, "gm", "utc");
    globals.define_builtin(TIME_CLASS, builtin_sig("now", TIME_NOW_SIG).class_method());
    globals.define_builtin(TIME_CLASS, builtin_sig("at", TIME_AT_SIG).class_method());
    globals.store[TIME_CLASS].set_alloc_func(time_alloc_func);
    let init_copy_fid = globals.define_builtin(
        TIME_CLASS,
        builtin_sig("initialize_copy", TIME_INITIALIZE_COPY_SIG).private(),
    );
    globals.store.add_replacing_initialize_copy(init_copy_fid);

    globals.define_builtin(TIME_CLASS, builtin("gmtime", gmtime, 0).aliases(&["utc"]));
    globals.define_builtin(TIME_CLASS, builtin("gmt?", gmt_, 0).aliases(&["utc?"]));
    globals.define_builtin_func(TIME_CLASS, "inspect", inspect, 0);
    globals.define_builtin(TIME_CLASS, builtin_sig("localtime", LOCALTIME_SIG));
    globals.define_builtin(TIME_CLASS, builtin_sig("strftime", STRFTIME_SIG));
    globals.define_builtin_func(TIME_CLASS, "to_s", to_s, 0);
    globals.define_builtin_func(TIME_CLASS, "year", year, 0);
    globals.define_builtin(TIME_CLASS, builtin("month", month, 0).aliases(&["mon"]));
    globals.define_builtin(TIME_CLASS, builtin("day", day, 0).aliases(&["mday"]));
    globals.define_builtin_func(TIME_CLASS, "yday", yday, 0);
    globals.define_builtin_func(TIME_CLASS, "wday", wday, 0);
    globals.define_builtin_func(TIME_CLASS, "hour", hour, 0);
    globals.define_builtin_func(TIME_CLASS, "min", min_, 0);
    globals.define_builtin_func(TIME_CLASS, "sec", sec_, 0);
    globals.define_builtin(TIME_CLASS, builtin("usec", usec, 0).aliases(&["tv_usec"]));
    globals.define_builtin(TIME_CLASS, builtin("nsec", nsec, 0).aliases(&["tv_nsec"]));
    globals.define_builtin_func(TIME_CLASS, "subsec", subsec, 0);
    globals.define_builtin(TIME_CLASS, builtin("to_i", to_i, 0).aliases(&["tv_sec"]));
    globals.define_builtin_func(TIME_CLASS, "to_f", to_f, 0);
    globals.define_builtin_func(TIME_CLASS, "to_r", to_r, 0);
    globals.define_builtin(
        TIME_CLASS,
        builtin("utc_offset", utc_offset, 0).aliases(&["gmt_offset", "gmtoff"]),
    );
    globals.define_builtin(TIME_CLASS, builtin_sig("-", SUB_SIG));
    globals.define_builtin(TIME_CLASS, builtin_sig("+", ADD_SIG));
    globals.define_builtin(TIME_CLASS, builtin_sig("<=>", CMP_SIG));
    globals.define_builtin(TIME_CLASS, builtin_sig("<", LT_SIG));
    globals.define_builtin(TIME_CLASS, builtin_sig("<=", LE_SIG));
    globals.define_builtin(TIME_CLASS, builtin_sig(">", GT_SIG));
    globals.define_builtin(TIME_CLASS, builtin_sig(">=", GE_SIG));
    globals.define_builtin(TIME_CLASS, builtin_sig("==", EQ_SIG));
    globals.define_builtin(TIME_CLASS, builtin_sig("eql?", EQL_SIG));
    globals.define_builtin_func(TIME_CLASS, "hash", hash, 0);
    globals.define_builtin_func(TIME_CLASS, "sunday?", sunday_q, 0);
    globals.define_builtin_func(TIME_CLASS, "monday?", monday_q, 0);
    globals.define_builtin_func(TIME_CLASS, "tuesday?", tuesday_q, 0);
    globals.define_builtin_func(TIME_CLASS, "wednesday?", wednesday_q, 0);
    globals.define_builtin_func(TIME_CLASS, "thursday?", thursday_q, 0);
    globals.define_builtin_func(TIME_CLASS, "friday?", friday_q, 0);
    globals.define_builtin_func(TIME_CLASS, "saturday?", saturday_q, 0);
    globals.define_builtin(TIME_CLASS, builtin("dst?", dst_q, 0).aliases(&["isdst"]));
    globals.define_builtin_func(TIME_CLASS, "zone", zone, 0);
    globals.define_builtin(TIME_CLASS, builtin("getutc", getutc, 0).aliases(&["getgm"]));
    globals.define_builtin(TIME_CLASS, builtin_sig("getlocal", GETLOCAL_SIG));
    globals.define_builtin_func(TIME_CLASS, "to_a", to_a, 0);
    globals.define_builtin(TIME_CLASS, builtin_sig("xmlschema", ISO8601_SIG));
    globals.define_builtin_alias(TIME_CLASS, "iso8601", "xmlschema");
    globals.define_builtin_func(TIME_CLASS, "asctime", asctime, 0);
    globals.define_builtin_func(TIME_CLASS, "ctime", asctime, 0);
    globals.define_builtin(TIME_CLASS, builtin_sig("floor", FLOOR__SIG));
    globals.define_builtin(TIME_CLASS, builtin_sig("ceil", CEIL__SIG));
    globals.define_builtin(TIME_CLASS, builtin_sig("round", ROUND__SIG));
    globals.define_builtin(
        TIME_CLASS,
        builtin_sig("deconstruct_keys", DECONSTRUCT_KEYS__SIG),
    );
    // CRuby's `Time#_dump(limit=0)` accepts the marshal recursion limit;
    // Marshal.dump passes it, so allow the optional argument (ignored).
    globals.define_builtin(TIME_CLASS, builtin_sig("_dump", _DUMP_SIG).private());
    globals.define_builtin(TIME_CLASS, builtin_sig("_load", _LOAD_SIG).class_method());
    // Mark `_load` private at the metaclass level so
    // `Time.private_methods.include?(:_load)` is true and `Time._load(...)`
    // raises NoMethodError, matching CRuby's `private_class_method :_load`.
    let metaclass = globals.store.get_metaclass(TIME_CLASS).id();
    let _ = globals.store.change_method_visibility_for_class(
        metaclass,
        &[IdentId::get_id("_load")],
        Visibility::Private,
    );
}

///
/// ### Time#deconstruct_keys
///
/// - deconstruct_keys(keys) -> Hash
///
/// Returns a hash of component keys for pattern matching. With `nil`,
/// returns all keys (year, month, day, yday, wday, hour, min, sec,
/// subsec, dst, zone). With an Array, returns only matching Symbol keys.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Time/i/deconstruct_keys.html]
#[monoruby_builtin]
fn deconstruct_keys_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg: Value,
) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    let self_ = lfp.self_val();
    let t = self_.as_time();

    let (yday, wday) = match t {
        TimeInner::Local(t, ..) => (t.ordinal(), t.weekday().num_days_from_sunday()),
        TimeInner::Utc(t, ..) => (t.ordinal(), t.weekday().num_days_from_sunday()),
    };
    let (year, month, day, hour, min, sec, subsec_ns) = (
        t.year(),
        t.month(),
        t.day(),
        t.hour(),
        t.minute(),
        t.second(),
        t.nanosecond(),
    );
    let zone_val = match time_zone_abbr(t) {
        Some(name) => Value::string_from_str(&name),
        None => Value::nil(),
    };
    let subsec_val = if subsec_ns == 0 {
        Value::integer(0)
    } else {
        Value::float(subsec_ns as f64 / 1_000_000_000.0)
    };
    let pairs: [(&str, Value); 11] = [
        ("year", Value::integer(year as i64)),
        ("month", Value::integer(month as i64)),
        ("day", Value::integer(day as i64)),
        ("yday", Value::integer(yday as i64)),
        ("wday", Value::integer(wday as i64)),
        ("hour", Value::integer(hour as i64)),
        ("min", Value::integer(min as i64)),
        ("sec", Value::integer(sec as i64)),
        ("subsec", subsec_val),
        ("dst", Value::bool(time_is_dst(t))),
        ("zone", zone_val),
    ];
    let mut map = RubyMap::default();
    if arg.is_nil() {
        for (k, v) in &pairs {
            map.insert(Value::symbol_from_str(k), *v, vm, globals)?;
        }
    } else if arg.is_array_ty() {
        let arr = arg.as_array();
        for key in arr.iter() {
            // Silently skip non-Symbol keys (matching CRuby behaviour).
            let Some(sym) = key.try_symbol() else {
                continue;
            };
            let name = sym.get_name();
            if let Some((_, v)) = pairs.iter().find(|(k, _)| *k == name) {
                map.insert(*key, *v, vm, globals)?;
            }
        }
    } else {
        return Err(MonorubyErr::typeerr(format!(
            // CRuby names the class here (`rb_obj_class`), keyword or not.
            "wrong argument type {} (expected Array or nil)",
            arg.get_real_class_name(globals)
        ))
        .quoting(globals, arg));
    }
    Ok(Value::hash(map))
}

fn wday_val(self_val: Value) -> u32 {
    match self_val.as_time() {
        TimeInner::Local(t, ..) => t.weekday().num_days_from_sunday(),
        TimeInner::Utc(t, ..) => t.weekday().num_days_from_sunday(),
    }
}

///
/// ### Time#sunday?
///
/// - sunday? -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Time/i/sunday=3f.html]
#[monoruby_builtin]
fn sunday_q(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    Ok(Value::bool(wday_val(lfp.self_val()) == 0))
}

///
/// ### Time#monday?
///
/// - monday? -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Time/i/monday=3f.html]
#[monoruby_builtin]
fn monday_q(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    Ok(Value::bool(wday_val(lfp.self_val()) == 1))
}

///
/// ### Time#tuesday?
///
/// - tuesday? -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Time/i/tuesday=3f.html]
#[monoruby_builtin]
fn tuesday_q(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    Ok(Value::bool(wday_val(lfp.self_val()) == 2))
}

///
/// ### Time#wednesday?
///
/// - wednesday? -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Time/i/wednesday=3f.html]
#[monoruby_builtin]
fn wednesday_q(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    Ok(Value::bool(wday_val(lfp.self_val()) == 3))
}

///
/// ### Time#thursday?
///
/// - thursday? -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Time/i/thursday=3f.html]
#[monoruby_builtin]
fn thursday_q(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    Ok(Value::bool(wday_val(lfp.self_val()) == 4))
}

///
/// ### Time#friday?
///
/// - friday? -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Time/i/friday=3f.html]
#[monoruby_builtin]
fn friday_q(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    Ok(Value::bool(wday_val(lfp.self_val()) == 5))
}

///
/// ### Time#saturday?
///
/// - saturday? -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Time/i/saturday=3f.html]
#[monoruby_builtin]
fn saturday_q(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    Ok(Value::bool(wday_val(lfp.self_val()) == 6))
}

///
/// ### Time#dst?
///
/// - dst? -> bool
/// - isdst -> bool
///
/// True when the system zone has daylight saving in effect at this
/// instant. A time at a plain offset, and a UTC time, answer `false`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Time/i/dst=3f.html]
#[monoruby_builtin]
fn dst_q(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    Ok(Value::bool(time_is_dst(lfp.self_val().as_time())))
}

/// The abbreviation a `Time` reports for its zone, if it has one: the
/// system zone's name at that instant (`"JST"`, `"EDT"` — it follows
/// `TZ` and the time of year), or `"UTC"`. A plain offset has no zone
/// behind it and so no name. A timezone-object time answers through the
/// object instead, so callers look in `ZONE_IVAR` first.
pub(crate) fn time_zone_abbr(t: &TimeInner) -> Option<String> {
    match t {
        TimeInner::Utc(..) => Some("UTC".to_string()),
        TimeInner::Local(_, Zone::Fixed { .. }, ..) => None,
        TimeInner::Local(_, Zone::System { name, .. }, ..) => {
            name.map(|n| n.get_name().to_string())
        }
    }
}

/// Whether daylight saving time is in effect for a `Time`. Only a time
/// in the system zone can say: a plain offset — and UTC — is always
/// `false`, whatever the zone would report at that instant.
pub(crate) fn time_is_dst(t: &TimeInner) -> bool {
    matches!(t, TimeInner::Local(_, Zone::System { dst: true, .. }, ..))
}

///
/// ### Time#zone
///
/// - zone -> String | nil
///
/// `"UTC"` for a UTC time, the system zone's abbreviation for a time in
/// it, `nil` for one at a plain offset.
///
/// The string is US-ASCII: CRuby builds it with `rb_usascii_str_new`,
/// so it stays US-ASCII even under a `default_internal`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Time/i/zone.html]
#[monoruby_builtin]
fn zone(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    let self_ = lfp.self_val();
    // A time built from a timezone object reports that object as its
    // zone; a time a `Marshal.load` rebuilt reports the dumped name.
    // Only a local time can: a UTC one is always `"UTC"`, and a nil
    // slot is one that `#localtime` cleared.
    if !self_.as_time().is_utc()
        && let Some(z) = globals.store.get_ivar(self_, IdentId::get_id(ZONE_IVAR))
        && !z.is_nil()
    {
        return Ok(z);
    }
    Ok(match time_zone_abbr(self_.as_time()) {
        Some(name) => Value::string_from_inner(RStringInner::from_encoding(
            name.as_bytes(),
            Encoding::UsAscii,
        )),
        None => Value::nil(),
    })
}

///
/// ### Time#getutc
///
/// - getutc -> Time
/// - getgm -> Time
///
/// Returns a new Time representing the same instant in UTC.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Time/i/getgm.html]
#[monoruby_builtin]
fn getutc(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    let self_ = lfp.self_val();
    let (instant, cycles) = self_.as_time().instant();
    derived_time(globals, self_, TimeInner::Utc(instant, cycles))
}

///
/// ### Time#getlocal
///
/// - getlocal -> Time
/// - getlocal(utc_offset) -> Time
///
/// Returns a new Time representing the same instant in the local time
/// zone (or the given fixed offset in seconds).
///
/// [https://docs.ruby-lang.org/ja/latest/method/Time/i/getlocal.html]
#[monoruby_builtin]
fn getlocal(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0_: Option<Value>,
) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    let new = if let Some(arg0) = arg0_.filter(|v| !v.is_nil()) {
        // A timezone object (responding to `#utc_to_local`) re-zones the
        // time and becomes its `#zone`.
        let (utc_dt, cycles) = lfp.self_val().as_time().instant();
        if let Some(t) = time_at_with_timezone(vm, globals, utc_dt, cycles, arg0, TIME_CLASS)? {
            let (n, d) = exact_subsec_parts(globals, lfp.self_val());
            store_exact_subsec(globals, t, n, d)?;
            return Ok(t);
        }
        // Otherwise `getlocal(arg)` takes the same offset shapes as
        // `Time.new`'s `utc_offset` slot: Integer / Rational / Float
        // seconds, or `"+HH:MM"` / `"+HH:MM:SS"` String / `#to_int`.
        let (fixed, exact) = match parse_utc_offset(vm, globals, arg0) {
            Ok(parsed) => parsed,
            // A String that is not an offset is a *zone name*, which the
            // receiver's class resolves to a timezone object through its
            // `.find_timezone` hook, exactly as `Time.new` does. Only a
            // String: CRuby does not offer any other kind of argument to
            // `.find_timezone`.
            Err(e) => {
                if arg0.is_str().is_some() {
                    let cls = lfp.self_val().real_class(&globals.store).as_val();
                    if let Some(tz) = find_timezone(vm, globals, cls, arg0)?
                        && let Some(t) =
                            time_at_with_timezone(vm, globals, utc_dt, cycles, tz, TIME_CLASS)?
                    {
                        return Ok(t);
                    }
                }
                return Err(e);
            }
        };
        let utc = offset_arg_is_utc(arg0);
        time_in_offset(utc_dt, cycles, fixed, exact, utc)
    } else {
        // No argument means the *system* zone. A receiver already in it
        // keeps the zone it captured — CRuby does not re-localize one,
        // so a `TZ` change between the two calls does not show up here —
        // while a UTC or fixed-offset receiver is localized now.
        match lfp.self_val().as_time() {
            t @ TimeInner::Local(_, Zone::System { .. }, ..) => t.clone(),
            t => {
                let (instant, cycles) = t.instant();
                localize(instant, cycles)
            }
        }
    };
    let derived = derived_time(globals, lfp.self_val(), new)?;
    settle_exact_offset(globals, derived);
    Ok(derived)
}

///
/// ### Time#to_a
///
/// - to_a -> Array
///
/// Returns `[sec, min, hour, day, month, year, wday, yday, isdst, zone]`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Time/i/to_a.html]
#[monoruby_builtin]
fn to_a(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    let self_ = lfp.self_val();
    let t = self_.as_time();

    let (wday, yday) = match t {
        TimeInner::Local(t, ..) => (t.weekday().num_days_from_sunday(), t.ordinal()),
        TimeInner::Utc(t, ..) => (t.weekday().num_days_from_sunday(), t.ordinal()),
    };
    let (sec, min, hour, day, mon, year) = (
        t.second(),
        t.minute(),
        t.hour(),
        t.day(),
        t.month(),
        t.year(),
    );
    let zone = match time_zone_abbr(t) {
        Some(name) => Value::string_from_str(&name),
        None => Value::nil(),
    };
    let isdst = time_is_dst(t);
    Ok(Value::array_from_vec(vec![
        Value::integer(sec as _),
        Value::integer(min as _),
        Value::integer(hour as _),
        Value::integer(day as _),
        Value::integer(mon as _),
        Value::integer(year as _),
        Value::integer(wday as _),
        Value::integer(yday as _),
        Value::bool(isdst),
        zone,
    ]))
}

///
/// ### Time#_dump (private)
///
/// - _dump(*) -> String
///
/// Marshal-format hook. Returns the little-endian representation
/// CRuby uses for `Marshal.dump(time)`: eight bytes, and after them,
/// for a year the sixteen bits cannot say, how far it is past the end
/// of the field. Layout
/// (CRuby `time.c`, `time_mdump`):
///
/// ```text
/// high u32:
///   bit 31      : 1 (new format marker)
///   bit 30      : 1 if UTC, else 0
///   bits 14..29 : year - 1900 (0 before 1900, 0xFFFF after 67435)
///   bits 10..13 : month - 1
///   bits 5..9   : mday
///   bits 0..4   : hour
/// low u32:
///   bits 26..31 : min
///   bits 20..25 : sec
///   bits 0..19  : usec
/// then, for a year outside 1900..=67435 only:
///   the size n of what follows, as Marshal writes a small Integer
///   n bytes     : 1900 - year, or year - 67435, little end first
/// ```
///
/// The clock in the payload is always **UTC**, whatever zone the time
/// is in; the `:offset` ivar `Marshal` writes beside it is what puts it
/// back in that zone. monoruby wrote the *local* clock here, which round
/// -tripped within monoruby but not with CRuby: a dump of
/// `Time.local(2000, 1, 1, 12, 0, 0)` under `Asia/Tokyo` read back three
/// hours out, in either direction.
///
/// Sub-microsecond precision is not encoded; this matches CRuby's "old
/// marshal format" path that doesn't add the trailing extension blob.
#[monoruby_builtin]
fn _dump(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    _arg0: Option<Value>,
) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    let self_ = lfp.self_val();
    let t = self_.as_time();
    let is_utc = t.is_utc();
    let (utc, cycles) = t.instant();
    let utc = utc.naive_utc();
    let (year, month, day, hour, min, sec, usec) = (
        utc.year() as i64 + 400 * cycles as i64,
        utc.month(),
        utc.day(),
        utc.hour(),
        utc.minute(),
        utc.second(),
        utc.nanosecond() / 1000,
    );
    // The year has sixteen bits, for 1900..=67435. One outside is
    // written as the nearer end, and how far it is past it follows the
    // eight bytes (`year_extend`): its size as a marshalled Integer,
    // then that many bytes, little end first.
    const YEAR_MIN: i64 = 1900;
    const YEAR_MAX: i64 = 1900 + 0xFFFF;
    let (year_field, year_extend) = if year < YEAR_MIN {
        (0, (YEAR_MIN - year) as u64)
    } else if year > YEAR_MAX {
        (0xFFFF, (year - YEAR_MAX) as u64)
    } else {
        ((year - YEAR_MIN) as u32, 0)
    };
    let high: u32 = (1u32 << 31)
        | ((is_utc as u32) << 30)
        | (year_field << 14)
        | ((month - 1) << 10)
        | (day << 5)
        | hour;
    let low: u32 = (min << 26) | (sec << 20) | (usec & 0xFFFFF);
    let mut bytes = Vec::with_capacity(17);
    bytes.extend_from_slice(&high.to_le_bytes());
    bytes.extend_from_slice(&low.to_le_bytes());
    if year_extend != 0 {
        let size = 8 - year_extend.leading_zeros() as usize / 8;
        // A small positive Integer `n` is marshalled as the byte `n + 5`.
        bytes.push(size as u8 + 5);
        bytes.extend_from_slice(&year_extend.to_le_bytes()[..size]);
    }
    Ok(Value::bytes(bytes))
}

///
/// ### Time._load (private class method)
///
/// - _load(string) -> Time
///
/// Reverse of `Time#_dump`. Accepts both the "new" format (bit 31
/// of the high word is set) and the legacy UNIX-timestamp format
/// (bit 31 clear; high = epoch seconds, low = usec).
#[monoruby_builtin]
fn _load(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg: Value,
) -> Result<Value> {
    // The receiver is the class the dump named, so a `Time` subclass
    // loads back as itself (CRuby's `time_load` allocates `klass`) —
    // which is also what makes its `.find_timezone` reachable when the
    // dump carries a zone name.
    let cls = lfp
        .self_val()
        .is_class_or_module()
        .map_or(TIME_CLASS, |m| m.id());
    let bytes = arg.expect_bytes(&globals.store)?;
    if bytes.len() < 8 {
        return Err(MonorubyErr::typeerr(
            "marshaled time format differ".to_string(),
        ));
    }
    let high = u32::from_le_bytes([bytes[0], bytes[1], bytes[2], bytes[3]]);
    let low = u32::from_le_bytes([bytes[4], bytes[5], bytes[6], bytes[7]]);
    if (high >> 31) & 1 == 0 {
        // Legacy UNIX-timestamp format: high = secs, low = usec.
        let secs = high as i64;
        let nsec = low.saturating_mul(1000);
        let dt = DateTime::<Utc>::from_timestamp(secs, nsec)
            .ok_or_else(|| MonorubyErr::argumenterr("marshaled time data has out-of-range secs"))?;
        return Ok(Value::new_time_with_class(TimeInner::Utc(dt, 0), cls));
    }
    let is_utc = (high >> 30) & 1 == 1;
    let out_of_range = || MonorubyErr::argumenterr("marshaled time data out of range");
    let year_field = ((high >> 14) & 0xFFFF) as i64;
    // What follows the eight bytes is how far the year is past the end
    // of the field (`_dump`): the size, then that many bytes.
    let year_extend = match &bytes[8..] {
        [] => 0,
        [size, rest @ ..] if (6..=13).contains(size) && rest.len() >= (*size - 5) as usize => {
            let mut le = [0u8; 8];
            let size = (*size - 5) as usize;
            le[..size].copy_from_slice(&rest[..size]);
            i64::try_from(u64::from_le_bytes(le)).map_err(|_| out_of_range())?
        }
        _ => return Err(out_of_range()),
    };
    let year = match year_field {
        0 => 1900 - year_extend,
        0xFFFF => year_extend
            .checked_add(1900 + 0xFFFF)
            .ok_or_else(out_of_range)?,
        field => 1900 + field,
    };
    let (year, cycles) = split_year(year).ok_or_else(out_of_range)?;
    let month = (high >> 10) & 0xF;
    let day = (high >> 5) & 0x1F;
    let hour = high & 0x1F;
    let min = (low >> 26) & 0x3F;
    let sec = (low >> 20) & 0x3F;
    let usec = low & 0xFFFFF;
    let naive = NaiveDate::from_ymd_opt(year, month + 1, day)
        .and_then(|d| d.and_hms_micro_opt(hour, min, sec, usec))
        .ok_or_else(out_of_range)?;
    // The payload's clock is UTC either way; a non-UTC time is localized
    // here and then re-zoned by the `:offset` ivar, if the dump carries
    // one, without moving the instant.
    let instant = Utc.from_utc_datetime(&naive);
    if is_utc {
        Ok(Value::new_time_with_class(
            TimeInner::Utc(instant, cycles),
            cls,
        ))
    } else {
        Ok(Value::new_time_with_class(localize(instant, cycles), cls))
    }
}

/// Marshal support: whether this time is UTC.
pub(crate) fn time_is_utc(t: &TimeInner) -> bool {
    matches!(t, TimeInner::Utc(..))
}

/// Marshal support: the UTC offset a dump records as `:offset`, in
/// seconds: `#utc_offset`, so a Rational for a fractional one.
pub(crate) fn time_marshal_offset(t: &TimeInner) -> Value {
    match t {
        TimeInner::Local(_, Zone::Fixed { exact: Some(e) }, _) => Value::rational(e.num, e.den),
        TimeInner::Local(dt, ..) => Value::integer(dt.offset().local_minus_utc() as i64),
        TimeInner::Utc(..) => Value::integer(0),
    }
}

/// The sub-microsecond nanoseconds a dump records, as the exact
/// `(numerator, denominator)` CRuby writes in `:nano_num` / `:nano_den`
/// — `1000 / 3` for a time a third of a second past the epoch. The
/// 8-byte payload stops at microseconds, so this is everything below
/// it, and a time with no sub-nanosecond value gives a denominator of
/// one just as before.
pub(crate) fn time_marshal_subnano(globals: &Globals, time: Value) -> (num::BigInt, num::BigInt) {
    use num::Integer;
    let (num, den) = exact_subsec_parts(globals, time);
    // The whole fraction in nanoseconds, less the microseconds the
    // payload already carries.
    let ns_num = num * num::BigInt::from(1_000_000_000i64);
    let (whole_ns, rem) = ns_num.div_mod_floor(&den);
    let sub = whole_ns % 1000i64;
    let n = sub * &den + rem;
    let g = n.gcd(&den);
    (n / &g, den / &g)
}

/// Marshal support: add an exact number of nanoseconds to a loaded
/// time, restoring what the payload's microsecond resolution dropped.
pub(crate) fn time_marshal_add_subnano(
    globals: &mut Globals,
    time: Value,
    num: num::BigInt,
    den: num::BigInt,
) -> Result<()> {
    use num::Integer;
    let billion = num::BigInt::from(1_000_000_000i64);
    let (whole_ns, rem) = num.div_mod_floor(&den);
    if let Some(ns) = whole_ns.to_i64()
        && ns != 0
    {
        time_add_nanos(time, ns);
    }
    // Whatever is left is below a nanosecond and rides on the object.
    if rem != num::BigInt::from(0) {
        let cur = num::BigInt::from(time.as_time().nanosecond());
        store_exact_subsec(globals, time, &cur * &den + rem, billion * den)?;
    }
    Ok(())
}

/// Marshal support: add `ns` nanoseconds to a loaded time, restoring the
/// sub-microsecond precision recorded in the `:nano_num` ivar.
pub(crate) fn time_add_nanos(mut time: Value, ns: i64) {
    let dur = chrono::Duration::nanoseconds(ns);
    let inner = match time.as_time() {
        TimeInner::Local(dt, zone, cycles) => TimeInner::Local(*dt + dur, *zone, *cycles),
        TimeInner::Utc(dt, cycles) => TimeInner::Utc(*dt + dur, *cycles),
    };
    *time.as_time_mut() = inner;
}

/// Marshal support: show a just-loaded time at the offset its dump
/// recorded (seconds east of UTC: an Integer, or a Rational for a
/// fractional one). The payload fixes the *instant*, and this only
/// changes the zone it is read in — moving the wall clock, not the
/// moment. A Float is read as the Rational it is; anything else in
/// `:offset`, and an offset of a day or more, is ignored as CRuby
/// ignores it, which leaves the time in UTC.
///
/// The fraction of a second the dump carries is restored after this, so
/// the caller ends with [`time_marshal_settle`].
pub(crate) fn time_reinterpret_offset(mut time: Value, offset: Value) {
    let (secs, exact) = if let Some(secs) = offset.try_fixnum() {
        (secs as f64, None)
    } else if let Some(r) = offset.try_rational() {
        let parts = r.num().to_i64().zip(r.den().to_i64());
        (
            r.to_f().round(),
            parts.and_then(|(num, den)| ExactOffset::new(num, den)),
        )
    } else if let Some(f) = offset.try_float() {
        (f.round(), exact_from_f64(f))
    } else {
        return;
    };
    // A dump records the offset, not the zone it came from, so the
    // rebuilt time is at a plain offset — CRuby's loaded time answers
    // `#dst?` false however its `:zone` string reads.
    if secs.abs() < 86_400.0
        && let Some(fixed) = FixedOffset::east_opt(secs as i32)
    {
        let (instant, cycles) = time.as_time().instant();
        *time.as_time_mut() =
            TimeInner::Local(instant.with_timezone(&fixed), Zone::Fixed { exact }, cycles);
    }
}

/// Marshal support: the last step of loading a time, once its offset
/// and its fraction of a second are both restored.
pub(crate) fn time_marshal_settle(globals: &Globals, time: Value) {
    settle_exact_offset(globals, time);
}

///
/// ### Time#iso8601
///
/// - iso8601(fraction_digits = 0) -> String
/// - xmlschema(fraction_digits = 0) -> String
///
/// Returns an ISO 8601 / XML Schema representation. With a positive
/// `fraction_digits` argument, appends sub-second precision —
/// `t.iso8601(2)` → `"2000-01-02T03:04:05.52+09:00"`. The year is
/// emitted with at least four digits and may be longer (`12` → `0012`,
/// `40000` → `40000`), matching CRuby ≥ 3.4.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Time/i/iso8601.html]
#[monoruby_builtin]
fn iso8601(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    let digits = if let Some(a) = arg0 {
        let v = a.num2long(vm, globals)?;
        // CRuby has no ceiling here: it renders an exact rational, so
        // more digits simply show more of it — or more zeros.
        if v < 0 {
            return Err(MonorubyErr::argumenterr("fraction_digits out of range"));
        }
        u32::try_from(v).map_err(|_| MonorubyErr::argumenterr("fraction_digits out of range"))?
    } else {
        0
    };
    let self_ = lfp.self_val();
    let t = self_.as_time();
    // The offset's hours and minutes, cut off rather than rounded
    // (CRuby reads `utc_offset` as a C `long`, so `+09:18:59` is
    // `+09:18` and `Rational(-1, 2)` is `+00:00`; chrono's `%:z` rounds
    // to the minute).
    let exact = match t {
        TimeInner::Local(_, Zone::Fixed { exact }, _) => *exact,
        _ => None,
    };
    let suffix = match t {
        TimeInner::Local(dt, ..) => {
            let secs = match exact {
                Some(e) => (e.num / e.den) as i32,
                None => dt.offset().local_minus_utc(),
            };
            let (sign, abs) = (if secs < 0 { '-' } else { '+' }, secs.unsigned_abs());
            format!("{sign}{:02}:{:02}", abs / 3600, abs / 60 % 60)
        }
        TimeInner::Utc(..) => "Z".to_string(),
    };
    let (year, mon, mday, h, mi, s) = (
        t.year(),
        t.month(),
        t.day(),
        t.hour(),
        t.minute(),
        t.second(),
    );
    let year_str = if year < 0 {
        format!("-{:04}", -year)
    } else {
        format!("{:04}", year)
    };
    let mut out = format!(
        "{}-{:02}-{:02}T{:02}:{:02}:{:02}",
        year_str, mon, mday, h, mi, s
    );
    if digits > 0 {
        let (mut fnum, mut fden) = exact_subsec_parts(globals, self_);
        // At a fractional offset the fraction shown is the wall clock's:
        // the instant's plus the offset's, as CRuby's `xmlschema` reads
        // it (while `#subsec` and `%N` are the instant's).
        if let Some(e) = exact {
            let den = num::BigInt::from(e.den);
            fnum =
                (fnum * &den + num::BigInt::from(e.num.rem_euclid(e.den)) * &fden) % (&fden * &den);
            fden *= den;
        }
        out.push('.');
        out.push_str(&format_subsec_exact(&fnum, &fden, digits as usize));
    }
    out.push_str(&suffix);
    Ok(Value::string(out))
}

///
/// ### Time#asctime
///
/// - asctime -> String
/// - ctime -> String
///
/// Returns the canonical `strftime("%a %b %e %H:%M:%S %Y")` form.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Time/i/asctime.html]
#[monoruby_builtin]
fn asctime(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    let self_ = lfp.self_val();
    let t = self_.as_time();
    // The year is spelled here rather than by chrono, which writes a
    // five-digit one as `+10000`.
    let s = match t {
        TimeInner::Local(dt, ..) => dt.format("%a %b %e %H:%M:%S").to_string(),
        TimeInner::Utc(dt, ..) => dt.format("%a %b %e %H:%M:%S").to_string(),
    };
    Ok(Value::string(format!("{s} {}", year_digits(t.year()))))
}

/// A year as `%Y` spells it: at least four digits, and the sign on top
/// of them rather than inside them. chrono writes anything past four
/// digits as `+10000`, where Ruby writes `10000`.
fn year_digits(y: i64) -> String {
    if y < 0 {
        format!("-{:04}", -y)
    } else {
        format!("{y:04}")
    }
}

fn precision_arg(vm: &mut Executor, globals: &mut Globals, arg0: Option<Value>) -> Result<u32> {
    // `round(nil)` is `round`.
    if let Some(a) = arg0.filter(|a| !a.is_nil()) {
        let v = a.coerce_to_int_i64(vm, globals)?;
        // CRuby has no upper bound here: it rounds an exact rational,
        // so a precision past nine digits simply keeps more of it.
        if v < 0 {
            return Err(MonorubyErr::argumenterr("precision out of range"));
        }
        u32::try_from(v).map_err(|_| MonorubyErr::argumenterr("precision out of range"))
    } else {
        Ok(0)
    }
}

/// Round a `Time`'s sub-second value to `precision` decimal digits.
///
/// The rounding is done on the exact fraction, not on the nanoseconds:
/// `Time.at(0, Rational(1, 3), :nanosecond).ceil(3)` is a thousandth of
/// a second, where a nanosecond-resolution view of the same time sees
/// nothing to round up. `mode` is -1 floor, 0 half-up, 1 ceiling.
///
/// Returns the new instant and its own exact fraction.
fn apply_subsec(
    globals: &Globals,
    self_: Value,
    mode: i8,
    precision: u32,
) -> Result<(TimeInner, num::BigInt, num::BigInt)> {
    use num::Integer;
    ensure_initialized(globals, self_)?;
    let inner = self_.as_time();
    let (num, den) = exact_subsec_parts(globals, self_);
    let scale = num::BigInt::from(10i64).pow(precision);
    let (q, r) = (&num * &scale).div_mod_floor(&den);
    let q = match mode {
        -1 => q,
        1 if r != num::BigInt::from(0) => q + 1,
        1 => q,
        _ if &r * 2 >= den => q + 1,
        _ => q,
    };
    // Rounding up out of the second carries into it.
    let (carry, frac_num) = if q >= scale {
        (true, num::BigInt::from(0))
    } else {
        (false, q)
    };
    let billion = num::BigInt::from(1_000_000_000i64);
    let new_ns = ((&frac_num * &billion) / &scale).to_u32().unwrap_or(0);
    let inner = match inner {
        TimeInner::Local(t, zone, cycles) => {
            let zone = *zone;
            let mut result = t.with_nanosecond(0).unwrap();
            if carry {
                result += Duration::seconds(1);
            } else {
                result = result.with_nanosecond(new_ns).unwrap();
            }
            TimeInner::Local(result, zone, *cycles)
        }
        TimeInner::Utc(t, cycles) => {
            let mut result = t.with_nanosecond(0).unwrap();
            if carry {
                result += Duration::seconds(1);
            } else {
                result = result.with_nanosecond(new_ns).unwrap();
            }
            TimeInner::Utc(result, *cycles)
        }
    };
    Ok((inner, frac_num, scale))
}

///
/// ### Time#floor
///
/// - floor(precision = 0) -> Time
///
/// Rounds sub-seconds toward minus infinity at the given decimal precision
/// (0..9). With `precision = 0`, truncates sub-seconds entirely.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Time/i/floor.html]
#[monoruby_builtin]
fn floor_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let p = precision_arg(vm, globals, arg0)?;
    let (inner, fnum, fden) = apply_subsec(globals, lfp.self_val(), -1, p)?;
    let derived = derived_time(globals, lfp.self_val(), inner)?;
    globals
        .store
        .set_ivar(derived, IdentId::get_id(SUBSEC_IVAR), Value::nil())?;
    store_exact_subsec(globals, derived, fnum, fden)?;
    settle_exact_offset(globals, derived);
    Ok(derived)
}

///
/// ### Time#ceil
///
/// - ceil(precision = 0) -> Time
///
/// Rounds sub-seconds toward plus infinity at the given decimal precision.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Time/i/ceil.html]
#[monoruby_builtin]
fn ceil_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let p = precision_arg(vm, globals, arg0)?;
    let (inner, fnum, fden) = apply_subsec(globals, lfp.self_val(), 1, p)?;
    let derived = derived_time(globals, lfp.self_val(), inner)?;
    globals
        .store
        .set_ivar(derived, IdentId::get_id(SUBSEC_IVAR), Value::nil())?;
    store_exact_subsec(globals, derived, fnum, fden)?;
    settle_exact_offset(globals, derived);
    Ok(derived)
}

///
/// ### Time#round
///
/// - round(precision = 0) -> Time
///
/// Rounds sub-seconds half-up at the given decimal precision.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Time/i/round.html]
#[monoruby_builtin]
fn round_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let p = precision_arg(vm, globals, arg0)?;
    let (inner, fnum, fden) = apply_subsec(globals, lfp.self_val(), 0, p)?;
    let derived = derived_time(globals, lfp.self_val(), inner)?;
    globals
        .store
        .set_ivar(derived, IdentId::get_id(SUBSEC_IVAR), Value::nil())?;
    store_exact_subsec(globals, derived, fnum, fden)?;
    settle_exact_offset(globals, derived);
    Ok(derived)
}

///
/// ### Time.new / Time.now
/// - new -> Time                         (current time, local zone)
/// - new(year, ...) -> Time              (1..7 args; last is `utc_offset`)
/// - now -> Time                         (alias for the no-arg form)
///
/// `Time.new` differs from `Time.gm` / `Time.local` in two ways:
/// - the 7th positional argument is `utc_offset` (Integer seconds /
///   Rational / `"+HH:MM"` / `"+HH:MM:SS"` String), **not** `usec`;
/// - omitting `utc_offset` (`Time.new(2024, 1, 1)`) builds a local
///   time, matching CRuby.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Time/s/new.html]
#[monoruby_builtin]
fn time_now(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
    arg1: Option<Value>,
    arg2: Option<Value>,
    arg3: Option<Value>,
    arg4: Option<Value>,
    arg5: Option<Value>,
    arg6: Option<Value>,
    #[kw] r#in: Option<Value>,
) -> Result<Value> {
    // `Time.now` called on a subclass must return an instance of that
    // subclass. (`Time.new` routes through `Class#new` → `#initialize`.)
    let cls = lfp.self_val().as_class().id();
    let args = [arg0, arg1, arg2, arg3, arg4, arg5, arg6];
    time_build(vm, globals, args, r#in, None, lfp.self_val(), cls)
}

///
/// ### Time#initialize
///
/// - initialize(year = nil, ..., in: nil, precision: ...) -> self
///
/// Private hook called by `Class#new`; same argument handling as the old
/// `Time.new` builtin (shared `time_build`), writing the computed time
/// into the allocated receiver. A Time is initialized once; the
/// arguments are read before that is checked, as in CRuby.
///
#[monoruby_builtin]
fn time_initialize(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
    arg1: Option<Value>,
    arg2: Option<Value>,
    arg3: Option<Value>,
    arg4: Option<Value>,
    arg5: Option<Value>,
    arg6: Option<Value>,
    #[kw] r#in: Option<Value>,
    #[kw] precision: Option<Value>,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let cls = self_.real_class(&globals.store).id();
    // `.find_timezone` (used to resolve String zones) is a class-level
    // hook: look it up on the receiver's class.
    let class_val = globals.store[cls].get_module().as_val();
    let args = [arg0, arg1, arg2, arg3, arg4, arg5, arg6];
    let built = time_build(vm, globals, args, r#in, precision, class_val, cls)?;
    self_.ensure_not_frozen(&globals.store)?;
    fill_uninitialized(globals, self_, built)?;
    Ok(self_)
}

/// Check that the instant of *time* has been set: `Time.allocate`, and a
/// copy whose `initialize_copy` never reached Time's, have none (CRuby's
/// `GetTimeval`).
#[inline]
fn ensure_initialized(globals: &Globals, time: Value) -> Result<()> {
    if time.as_time().is_initialized() {
        Ok(())
    } else {
        Err(uninitialized_time(globals, time))
    }
}

#[cold]
#[inline(never)]
fn uninitialized_time(globals: &Globals, time: Value) -> MonorubyErr {
    MonorubyErr::typeerr(format!(
        "uninitialized {}",
        time.get_real_class_name(&globals.store)
    ))
}

/// Make *time*, which has no instant yet, the time *from* is. The caller
/// has checked that it is not frozen.
fn fill_uninitialized(globals: &mut Globals, mut time: Value, from: Value) -> Result<()> {
    if time.as_time().is_initialized() {
        return Err(MonorubyErr::typeerr(format!(
            "already initialized {}",
            time.get_real_class_name(&globals.store)
        )));
    }
    *time.as_time_mut() = from.as_time().clone();
    // The timezone object of `Time.new(..., tz)`, where tz responds to
    // `local_to_utc`, and a sub-nanosecond value: what the `TimeInner`
    // cannot hold.
    for name in [ZONE_IVAR, SUBSEC_IVAR] {
        let name = IdentId::get_id(name);
        if let Some(v) = globals.store.get_ivar(from, name) {
            globals.store.set_ivar(time, name, v)?;
        }
    }
    Ok(())
}

///
/// ### Time#initialize_copy
///
/// - initialize_copy(orig) -> self
///
/// What fills a copy: `dup` / `clone` hand the copy hooks an
/// uninitialized Time (`kernel::blank_before_copy_hooks`). As
/// `initialize`, it fills a Time once.
#[monoruby_builtin]
fn time_initialize_copy(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    orig: Value,
) -> Result<Value> {
    let self_ = lfp.self_val();
    if self_.id() == orig.id() {
        return Ok(self_);
    }
    self_.ensure_not_frozen(&globals.store)?;
    if orig.ty() != Some(ObjTy::TIME)
        || self_.real_class(globals).id() != orig.real_class(globals).id()
    {
        return Err(MonorubyErr::typeerr(
            "initialize_copy should take same class object",
        ));
    }
    ensure_initialized(globals, orig)?;
    fill_uninitialized(globals, self_, orig)?;
    Ok(self_)
}

/// Shared argument handling of `Time.now` and `Time#initialize` (the old
/// `Time.new`): builds a classed Time value from the positionals `args`
/// (year, …, utc_offset) plus the `in:` / `precision:` keywords.
/// `tz_lookup` is the object whose `.find_timezone` resolves String
/// timezones (the Time class or subclass).
fn time_build(
    vm: &mut Executor,
    globals: &mut Globals,
    args: [Option<Value>; 7],
    in_kw: Option<Value>,
    precision_kw: Option<Value>,
    tz_lookup: Value,
    cls: ClassId,
) -> Result<Value> {
    // The `in:` keyword gives the UTC offset for both `Time.now(in:)` and
    // `Time.new(y, …, in:)`.
    let in_arg = in_kw.filter(|v| !v.is_nil());
    // No positional args → "now" (optionally in a given offset).
    if args.iter().all(|v| v.is_none()) {
        let now = Utc::now();
        let time_info = if let Some(off) = in_arg {
            // A timezone object (`#utc_to_local`) first — `Time.now(in: tz)`
            // went straight to the offset parser, which has no idea what
            // to make of one ("can't convert … into an exact number").
            if let Some(t) = time_at_with_timezone(vm, globals, now, 0, off, cls)? {
                return Ok(t);
            }
            let (fixed, exact) = parse_utc_offset(vm, globals, off)?;
            time_in_offset(now, 0, fixed, exact, offset_arg_is_utc(off))
        } else {
            localize(now, 0)
        };
        let now = Value::new_time_with_class(time_info, cls);
        settle_exact_offset(globals, now);
        return Ok(now);
    }
    // `Time.new("2020-12-25 00:56:17 +09:00")` — a single String
    // argument is parsed as a date-time (bare `"2021"` is a year), with a
    // trailing offset winning over the `in:` keyword, else local. Every
    // single-String form routes through `parse_time_string` so malformed
    // inputs raise the proper parse error rather than being mis-read as a
    // numeric year.
    if let Some(s) = args[0]
        && s.is_str().is_some()
        && args[1..6].iter().all(|v| v.is_none())
    {
        // The `precision:` keyword truncates the sub-second part.
        let precision = precision_keyword(vm, globals, precision_kw)?;
        let mut subnano = None;
        let time_info = parse_time_string(vm, globals, s, in_arg, precision, &mut subnano)?;
        let time = Value::new_time_with_class(time_info, cls);
        // Digits past the nanosecond that `precision:` keeps ride on the
        // object as the exact fraction.
        if let Some(digits) = subnano {
            let den = num::BigInt::from(10).pow(digits.len() as u32);
            let num: num::BigInt = digits.parse().unwrap();
            store_exact_subsec(globals, time, num, den)?;
        }
        exact_offset_from_wall(globals, time)?;
        return Ok(time);
    }
    // Build via the shared `from_args` path. `Time.new`'s 7th arg is
    // `utc_offset`, so we pre-extract it before calling `from_args`
    // (which expects `usec` in slot 6). Giving the offset both
    // positionally and via `in:` is an error.
    let positional_off = args[6].filter(|v| !v.is_nil());
    if in_arg.is_some() && positional_off.is_some() {
        return Err(MonorubyErr::argumenterr(
            "timezone argument given as positional and keyword arguments",
        ));
    }
    let utc_offset_arg = in_arg.or(args[6]);
    let (naive, cycles, fnum, fden) = from_args_skip_last(
        vm, globals, args[0], args[1], args[2], args[3], args[4], args[5],
    )?
    .ok_or_else(|| MonorubyErr::argumenterr("argument out of range"))?;
    let time_info = if let Some(off_arg) = utc_offset_arg {
        if off_arg.is_nil() {
            // Same shape as `Time.local(year, …)` — local-zone time.
            local_from_naive(naive, cycles, None)?
        } else if let Some(t) = time_new_with_timezone(vm, globals, naive, cycles, off_arg, cls)? {
            // A timezone object (`#local_to_utc`) rather than a utc_offset.
            store_exact_subsec(globals, t, fnum, fden)?;
            return Ok(t);
        } else {
            match parse_utc_offset(vm, globals, off_arg) {
                Ok((offset, exact)) => {
                    let dt = offset
                        .from_local_datetime(&naive)
                        .single()
                        .ok_or_else(|| MonorubyErr::argumenterr("argument out of range."))?;
                    time_in_offset(
                        dt.with_timezone(&Utc),
                        cycles,
                        offset,
                        exact,
                        offset_arg_is_utc(off_arg),
                    )
                }
                // A String that isn't a valid offset is resolved through the
                // class's `.find_timezone`, if defined, to a timezone object.
                Err(e) => {
                    if off_arg.is_str().is_some()
                        && let Some(tz) = find_timezone(vm, globals, tz_lookup, off_arg)?
                        && let Some(t) =
                            time_new_with_timezone(vm, globals, naive, cycles, tz, cls)?
                    {
                        store_exact_subsec(globals, t, fnum, fden)?;
                        return Ok(t);
                    }
                    return Err(e);
                }
            }
        }
    } else {
        local_from_naive(naive, cycles, None)?
    };
    let built = Value::new_time_with_class(time_info, cls);
    store_exact_subsec(globals, built, fnum, fden)?;
    exact_offset_from_wall(globals, built)?;
    Ok(built)
}

/// Variant of `from_args` used by `Time.new`: the 7th positional arg
/// is consumed by the caller as `utc_offset`, not as `usec`. Re-uses
/// every other slot's coercion (String → numeric, nil-default,
/// month-name lookup, fractional sec → nsec, day/sec carry-over).
fn from_args_skip_last(
    vm: &mut Executor,
    globals: &mut Globals,
    arg0: Option<Value>,
    arg1: Option<Value>,
    arg2: Option<Value>,
    arg3: Option<Value>,
    arg4: Option<Value>,
    arg5: Option<Value>,
) -> Result<ArgsResult> {
    // The fields of `from_args`, without the final `usec` slot.
    let fields = [arg0, arg1, arg2, arg3, arg4, arg5];
    from_fields(vm, globals, fields, None)
}

/// Whether a `utc_offset` argument designates *UTC* rather than a mere
/// zero offset. CRuby's `utc_offset_arg` marks a Time as UTC for the
/// strings `"UTC"` and `"Z"` and for a **negative** zero offset
/// (`"-00"`, `"-0000"`, `"-00:00"`, `"-00:00:00"`); `"+00:00"` and the
/// Integer `0` are ordinary zero offsets, and `#utc?` is false for them.
fn offset_arg_is_utc(v: Value) -> bool {
    let Some(s) = v.is_str() else { return false };
    offset_str_is_utc(&s)
}

/// [`offset_arg_is_utc`] for an offset that came out of a parsed
/// date-time string (`Time.new("… Z")`).
fn offset_str_is_utc(s: &str) -> bool {
    if s == "UTC" || s == "Z" {
        return true;
    }
    match s.strip_prefix('-') {
        Some(rest) => {
            let digits: String = rest.chars().filter(|&c| c != ':').collect();
            matches!(digits.len(), 2 | 4 | 6) && digits.bytes().all(|b| b == b'0')
        }
        None => false,
    }
}

/// A `TimeInner` for the instant `dt` shown in `fixed`, or as UTC when
/// the offset argument designated UTC (see [`offset_arg_is_utc`]), with
/// the exact offset when it had a fractional part.
///
/// Only remembered here: `fixed` is the offset rounded to the second,
/// and the caller follows up with one of the two functions below once
/// the time's exact fraction of a second is stored, since the clock a
/// fractional offset shows depends on it. A time made from an instant
/// (`#getlocal`, `Time.at(.., in:)`, arithmetic) takes
/// [`settle_exact_offset`]; one made from a wall clock (`Time.new`)
/// takes [`exact_offset_from_wall`].
fn time_in_offset(
    dt: DateTime<Utc>,
    cycles: Cycles,
    fixed: FixedOffset,
    exact: Option<ExactOffset>,
    utc: bool,
) -> TimeInner {
    if utc {
        TimeInner::Utc(dt, cycles)
    } else {
        TimeInner::Local(dt.with_timezone(&fixed), Zone::Fixed { exact }, cycles)
    }
}

/// Show a time at a fractional offset on the clock CRuby reads it on.
/// To be called on a time whose instant and exact fraction of a second
/// (`/subsec`) are in place; any other time is left as it is.
///
/// CRuby's wall clock is the instant plus the *exact* offset, cut to the
/// second, while `#subsec`, `#nsec` and `%N` stay those of the instant:
/// noon at `Rational(7201, 2)` is `13:00:00`, and seven tenths past noon
/// is `13:00:01.7`. chrono reads the clock off one whole-second offset,
/// so the `DateTime` is held at the offset that gives this clock
/// ([`ExactOffset::wall_offset`]): the instant and everything read from
/// it stay as they are, and so does every reader of a field.
#[inline]
fn settle_exact_offset(globals: &Globals, time: Value) {
    if let TimeInner::Local(_, Zone::Fixed { exact: Some(e) }, _) = time.as_time() {
        hold_at_wall_offset(globals, time, *e);
    }
}

#[cold]
fn hold_at_wall_offset(globals: &Globals, mut time: Value, e: ExactOffset) {
    // Within a day by `ExactOffset::new`.
    if let Some(wall) = FixedOffset::east_opt(e.wall_offset(globals, time))
        && let TimeInner::Local(dt, ..) = time.as_time_mut()
        && *dt.offset() != wall
    {
        *dt = dt.with_timezone(&wall);
    }
}

/// The other direction, for `Time.new`: the time was built so that its
/// clock is the one asked for, at the offset rounded to the second, and
/// the fraction of the wall-clock second is in `/subsec`. The instant is
/// that wall clock less the exact offset: `Time.new(2000, 1, 1, 0, 0, 0,
/// 0.75)` is a quarter of a second past 23:59:59 UTC, and its `#subsec`
/// is that quarter. Any other time is left as it is.
#[inline]
fn exact_offset_from_wall(globals: &mut Globals, time: Value) -> Result<()> {
    match time.as_time() {
        TimeInner::Local(dt, Zone::Fixed { exact: Some(e) }, _) => {
            let wall = dt.naive_local().with_nanosecond(0).unwrap();
            instant_from_wall(globals, time, wall, *e)
        }
        _ => Ok(()),
    }
}

#[cold]
fn instant_from_wall(
    globals: &mut Globals,
    mut time: Value,
    wall: NaiveDateTime,
    e: ExactOffset,
) -> Result<()> {
    use num::Integer;
    // The fraction of the second less the offset, split at the second:
    // `whole` seconds from the wall clock to the instant's own second,
    // and the instant's fraction of it, which is stored. In machine
    // integers when they hold it, as [`ExactOffset::wall_offset`].
    let small = exact_subsec_small(globals, time).and_then(|(fnum, fden)| {
        let (off_num, off_den) = (e.num as i128, e.den as i128);
        let den = fden.checked_mul(off_den)?;
        let num = fnum
            .checked_mul(off_den)?
            .checked_sub(off_num.checked_mul(fden)?)?;
        let sub_num = num.rem_euclid(den);
        let nsec = sub_num.checked_mul(NANOS_I128)? / den;
        Some((num.div_euclid(den), nsec as u32, sub_num, den))
    });
    let (whole, nsec) = match small {
        Some((whole, nsec, sub_num, den)) => {
            store_exact_subsec_small(globals, time, sub_num, den)?;
            (i32::try_from(whole).ok(), nsec)
        }
        None => {
            let (fnum, fden) = exact_subsec_parts(globals, time);
            let den = &fden * num::BigInt::from(e.den);
            let num = fnum * num::BigInt::from(e.den) - num::BigInt::from(e.num) * &fden;
            let (whole, sub_num) = num.div_mod_floor(&den);
            let nsec = (&sub_num * num::BigInt::from(1_000_000_000i64) / &den)
                .to_u32()
                .unwrap_or(0);
            store_exact_subsec(globals, time, sub_num, den)?;
            (whole.to_i32(), nsec)
        }
    };
    // The clock still reads `wall`: held at an offset of `-whole`, which
    // is `wall_offset` of the fraction just worked out (so within a day,
    // by `ExactOffset::new`).
    if let Some(fixed) = whole.and_then(|whole| FixedOffset::east_opt(-whole))
        && let Some(local) = wall.with_nanosecond(nsec)
        && let Some(held) = fixed.from_local_datetime(&local).single()
        && let TimeInner::Local(dt, ..) = time.as_time_mut()
    {
        *dt = held;
    }
    Ok(())
}

/// Parse a `utc_offset` argument, keeping the exact fraction when the
/// offset is not a whole number of seconds. Accepts:
/// - Integer / Rational / Float / `to_int`-respondent → seconds east of UTC;
/// - `"+HH:MM"` / `"-HH:MM"` / `"+HH:MM:SS"` / `"-HH:MM:SS"` strings
///   (also `to_str`-respondent).
/// Validates ASCII-only and per-field ranges so monoruby surfaces the
/// same `ArgumentError` shape as CRuby for the `localtime("xxx")`
/// edge cases.
///
/// The `FixedOffset` is rounded half-up, because chrono holds whole
/// seconds and because that is what CRuby *renders*: `%z` and `%::z` of
/// a `Rational(1,2)` offset are `+0000` and `+00:00:01`. What CRuby does
/// not do is round the offset itself — `#utc_offset` answers `(1/2)`,
/// and the clock and the instant are half a second apart — so the exact
/// form rides along in `Zone::Fixed`, and the time is then held at the
/// offset its clock needs (see [`time_in_offset`]).
fn parse_utc_offset(
    vm: &mut Executor,
    globals: &mut Globals,
    v: Value,
) -> Result<(FixedOffset, Option<ExactOffset>)> {
    if let Some(s) = v.is_str() {
        return Ok((parse_utc_offset_string(s)?, None));
    }
    // Integer / Rational / Float / to_int
    if let Some(f) = v.try_float() {
        // Not a number of seconds at all (CRuby's `rb_flt_rationalize`).
        if !f.is_finite() {
            let shown = if f.is_nan() {
                "NaN"
            } else if f > 0.0 {
                "Infinity"
            } else {
                "-Infinity"
            };
            return Err(super::numeric::float_domain_error(globals, shown));
        }
        // `Time.new(.., Rational(36645, 10))` is 3664.5, which renders
        // as 3665; the half second it lost is kept below.
        let secs = f.round() as i32;
        let fixed = FixedOffset::east_opt(secs)
            .ok_or_else(|| MonorubyErr::argumenterr("utc_offset out of range"))?;
        return Ok((fixed, exact_from_f64(f)));
    }
    if let Some(r) = v.try_rational() {
        let secs = r.to_f().round() as i32;
        let fixed = FixedOffset::east_opt(secs)
            .ok_or_else(|| MonorubyErr::argumenterr("utc_offset out of range"))?;
        let exact = r
            .den()
            .to_i64()
            .zip(r.num().to_i64())
            .and_then(|(den, num)| ExactOffset::new(num, den));
        return Ok((fixed, exact));
    }
    // An object that responds to `#to_str` (but is not itself numeric)
    // is coerced to a String offset like `"+05:00"`.
    if !v.is_integer()
        && let Some(s) = crate::coerce::check_funcall(vm, globals, v, IdentId::TO_STR)?
    {
        if let Some(s) = s.is_str() {
            return Ok((parse_utc_offset_string(s)?, None));
        }
    }
    // Integer / `#to_int` / `#to_r` → an exact number, rounded to whole
    // seconds (chrono offsets are whole-second). A value that is not an
    // exact number raises `can't convert X into an exact number`, matching
    // CRuby's `utc_offset` coercion.
    let (num, den) = num_exact_rational(vm, globals, v)?;
    let secs = num
        .to_f64()
        .zip(den.to_f64())
        .map(|(n, d)| (n / d).round())
        .filter(|r| r.is_finite() && *r >= i32::MIN as f64 && *r <= i32::MAX as f64)
        .map(|r| r as i32)
        .ok_or_else(|| MonorubyErr::argumenterr("utc_offset out of range"))?;
    let fixed = FixedOffset::east_opt(secs)
        .ok_or_else(|| MonorubyErr::argumenterr("utc_offset out of range"))?;
    let exact = den
        .to_i64()
        .zip(num.to_i64())
        .and_then(|(den, num)| ExactOffset::new(num, den));
    Ok((fixed, exact))
}

/// The exact value of a `Float` offset as a fraction, the way
/// `Rational(0.1)` gives `3602879701896397/36028797018963968` — CRuby
/// records a Float offset by its exact binary value, not by a decimal
/// reading of it. `None` for a whole number of seconds, and for anything
/// whose exact form does not fit a pair of `i64`.
fn exact_from_f64(f: f64) -> Option<ExactOffset> {
    if f.fract() == 0.0 {
        return None;
    }
    let r = num::BigRational::from_float(f)?;
    ExactOffset::new(r.numer().to_i64()?, r.denom().to_i64()?)
}

/// Reserved instance-variable slot holding a Time's timezone object (the
/// argument that responds to `#local_to_utc` / `#utc_to_local`). Hidden
/// from `#instance_variables` and Marshal by the `/`-prefix convention.
pub(crate) const ZONE_IVAR: &str = "/zone";

/// The hidden ivar holding a `Time`'s exact sub-second value.
///
/// `TimeInner` keeps the instant in a `chrono::DateTime`, whose
/// sub-second part is a `u32` of nanoseconds, while CRuby keeps an exact
/// rational and answers `#subsec` from it — so `Time.at(0) +
/// Rational(1, 3)` is `(1/3)` there and was `(333333333/1000000000)`
/// here. The exact value cannot live in `TimeInner`: it is `Copy` and a
/// `Time` is collected without running `Drop`, so it can hold no
/// bignum. It lives here instead, on the `Time` object, as the zone
/// object already does.
///
/// It holds the *whole* fractional second as a Ruby `Rational` in
/// `[0, 1)`, and it is present only when that is finer than the
/// nanoseconds beside it — which is to say almost never. The invariant
/// is that the `DateTime`'s nanoseconds are this value truncated to
/// nanoseconds, so every reader that stops there (`#nsec`, `#usec`,
/// `#to_s`, `%N` up to nine digits) needs to know nothing about it.
pub(crate) const SUBSEC_IVAR: &str = "/subsec";

/// `num / den` as the nearest `f64`.
///
/// `BigRational`'s own conversion divides the two `to_f64`s, which is
/// `inf / inf` — and so `NaN` — once either side outgrows a double, and
/// a sub-nanosecond `Time` reaches denominators like `2^55 * 10^9` in
/// two additions. Even short of that, dividing two *rounded* halves is
/// not the correctly rounded quotient: `Time.at(0, Rational(10**15 - 1,
/// 10**6)) - Time.at(0)` builds `10^24 / 10^21`, whose halves both lose
/// bits, and the answer came out an ulp high.
fn bigint_ratio_to_f64(num: &num::BigInt, den: &num::BigInt) -> f64 {
    use num::{Integer, ToPrimitive, Zero};
    let g = num.gcd(den);
    let (num, den) = if g > num::BigInt::from(1) {
        (num / &g, den / &g)
    } else {
        (num.clone(), den.clone())
    };
    // `den` is a `Rational`'s denominator or a billion, so it is never
    // zero, and `BigInt::to_f64` answers `Some` for every value —
    // saturating to an infinity rather than failing — so neither guard
    // below can fire.
    let to_f = |b: &num::BigInt| b.to_f64().unwrap_or(f64::NAN);
    // Reduced, the overwhelming majority of times fit a double exactly
    // on both sides, and one IEEE division is the correctly rounded
    // answer.
    if num.bits() <= 53 && den.bits() <= 53 {
        return to_f(&num) / to_f(&den);
    }
    // Otherwise do the division in integers, scaling the numerator up
    // first so the quotient keeps about 64 significant bits wherever
    // the ratio sits: a denominator far wider than the numerator — a
    // sub-nanosecond value of `1/10**34`, say — would otherwise floor
    // the quotient to zero. Past 2^-1984 the answer is zero for a
    // double whatever the scaling, so the shift needs no more room
    // than that.
    let widen = den.bits().saturating_sub(num.bits()).min(1984) as u32;
    let shift = 64 + widen;
    let (q, r) = (&num << shift).div_rem(&den);
    // Round to odd: the part the division dropped shows in the
    // quotient's last bit, so rounding those 64 bits down to a double's
    // 53 cannot land on a tie the value has not earned.
    let q = if !r.is_zero() && q.is_even() {
        if q.sign() == num::bigint::Sign::Minus {
            q - 1
        } else {
            q + 1
        }
    } else {
        q
    };
    // Scaling back by a power of two is exact, but `2f64.powi` of the
    // whole shift can be zero on its own and take a representable
    // answer with it, so walk it down in steps.
    let mut f = to_f(&q);
    let mut exp = -(shift as i32);
    while exp < -1000 {
        f *= (2f64).powi(-1000);
        exp += 1000;
    }
    f * (2f64).powi(exp)
}

/// An exact number of seconds `num / den` (`den > 0`) as the Float
/// `Time#to_f` and `Time#-` answer, the way CRuby's
/// `rb_time_unmagnify_to_float` makes it (#1657).
///
/// CRuby keeps a time as nanoseconds. When that is a whole number it
/// converts the nanoseconds to a double and divides by `1e9` — two
/// roundings, which can land an ulp away from the correctly rounded
/// quotient (`Time.at(1_600_000_000, 987_654_321, :nsec).to_f` is
/// `1600000000.9876544`, not `...9876542`). Only a sub-nanosecond value
/// is a Rational there, and that one goes through `Rational#to_f`, whose
/// `rb_int_fdiv_double` likewise divides the reduced numerator and
/// denominator as two doubles while the denominator is below `2^53`.
/// Past that it switches to a truncating long division
/// (`big_fdiv_int`), for which the correctly rounded
/// [`bigint_ratio_to_f64`] stands in.
fn time_ratio_to_f64_small(num: i128, den: i128) -> Option<f64> {
    let ns = num.checked_mul(NANOS_I128)?;
    if ns % den == 0 {
        return Some((ns / den) as f64 / 1e9);
    }
    let g = gcd_u128(num.unsigned_abs(), den as u128) as i128;
    let (num, den) = (num / g, den / g);
    if den < 1 << 53 {
        return Some(num as f64 / den as f64);
    }
    small_ratio_to_f64(num, den)
}

/// [`time_ratio_to_f64_small`] for BigInt parts.
fn time_ratio_to_f64_big(num: &num::BigInt, den: &num::BigInt) -> f64 {
    use num::{Integer, Zero};
    let to_f = |b: &num::BigInt| b.to_f64().unwrap_or(f64::NAN);
    let (q, r) = (num * num::BigInt::from(NANOS_I128)).div_rem(den);
    if r.is_zero() {
        return to_f(&q) / 1e9;
    }
    let g = num.gcd(den);
    let (num, den) = (num / &g, den / &g);
    if den.bits() <= 53 && den != num::BigInt::from(1i64 << 53) {
        let n = to_f(&num);
        if n.is_finite() {
            return n / to_f(&den);
        }
    }
    bigint_ratio_to_f64(&num, &den)
}

/// A `Time`'s exact instant in seconds since the epoch, as
/// `(numerator, denominator)` with `denominator > 0`.
fn exact_instant_parts(globals: &Globals, time: Value) -> (num::BigInt, num::BigInt) {
    let secs = time.as_time().timestamp();
    let (fnum, fden) = exact_subsec_parts(globals, time);
    (num::BigInt::from(secs) * &fden + fnum, fden)
}

/// A `Time`'s exact fractional second, as `(numerator, denominator)`
/// with `denominator > 0` and the value in `[0, 1)`. Falls back to the
/// nanoseconds, which is exact for every time that carries no ivar.
fn exact_subsec_parts(globals: &Globals, time: Value) -> (num::BigInt, num::BigInt) {
    if let Some(v) = globals.store.get_ivar(time, IdentId::get_id(SUBSEC_IVAR))
        && let Some(r) = v.try_rational()
    {
        return (r.num().to_bigint(), r.den().to_bigint());
    }
    (
        num::BigInt::from(time.as_time().nanosecond()),
        num::BigInt::from(1_000_000_000i64),
    )
}

const NANOS_I128: i128 = 1_000_000_000;

// The `i128` fast paths below cover the times and offsets programs actually
// use — an Integer or a small Rational number of seconds, a time whose
// fractional second is whole nanoseconds or a Rational with `i64` parts —
// with checked arithmetic, and hand anything larger or any overflow to the
// BigInt code, which stays the reference.

/// *v* as an exact `(numerator, denominator)`, when it is an Integer or a
/// Rational with `i64` parts: the forms [`num_exact_rational`] answers
/// without calling back into Ruby.
fn small_exact_rational(v: Value) -> Option<(i128, i128)> {
    match v.unpack() {
        RV::Fixnum(n) => Some((n as i128, 1)),
        RV::Rational(r) => Some((r.num().to_i64()? as i128, r.den().to_i64()? as i128)),
        _ => None,
    }
}

/// [`exact_subsec_parts`] as `i128`s, when the `/subsec` Rational (if any)
/// has `i64` parts.
fn exact_subsec_small(globals: &Globals, time: Value) -> Option<(i128, i128)> {
    if let Some(v) = globals.store.get_ivar(time, IdentId::get_id(SUBSEC_IVAR))
        && let Some(r) = v.try_rational()
    {
        return Some((r.num().to_i64()? as i128, r.den().to_i64()? as i128));
    }
    Some((time.as_time().nanosecond() as i128, NANOS_I128))
}

/// [`exact_instant_parts`] as `i128`s.
fn exact_instant_small(globals: &Globals, time: Value) -> Option<(i128, i128)> {
    let secs = time.as_time().timestamp() as i128;
    let (fnum, fden) = exact_subsec_small(globals, time)?;
    Some((secs.checked_mul(fden)?.checked_add(fnum)?, fden))
}

/// [`bigint_ratio_to_f64`] for `num / den` with `den > 0`, in `u128`s:
/// the same correctly rounded answer, for a denominator up to `2^64` once
/// reduced. `None` sends the caller to the BigInt version.
fn small_ratio_to_f64(num: i128, den: i128) -> Option<f64> {
    let negative = num < 0;
    let (n, d) = (num.unsigned_abs(), den as u128);
    if n == 0 {
        return Some(0.0);
    }
    let g = gcd_u128(n, d);
    let (n, d) = (n / g, d / g);
    const EXACT: u128 = 1 << 53;
    let f = if n <= EXACT && d <= EXACT {
        // Both exact: one IEEE division is the correctly rounded answer.
        n as f64 / d as f64
    } else {
        if d > 1 << 64 {
            return None;
        }
        // Scale the numerator so the quotient has at least 56 significant
        // bits, then round to odd: the dropped remainder shows in the last
        // bit, so the conversion's round-to-nearest cannot land on a tie the
        // value has not earned. `n << shift` has at most `56 + bits(d)` ≤ 121
        // bits, and the power-of-two scaling back is exact (the quotient is
        // at least 2^55, so the result is far from subnormal).
        let bits = |x: u128| 128 - x.leading_zeros();
        let shift = (56 + bits(d)).saturating_sub(bits(n));
        let scaled = n << shift;
        let (q, r) = (scaled / d, scaled % d);
        let q = if r != 0 { q | 1 } else { q };
        q as f64 * 2f64.powi(-(shift as i32))
    };
    Some(if negative { -f } else { f })
}

/// The `i128` form of [`shift_by_exact`]'s arithmetic: an Integer or
/// small-Rational offset of `sign * delta` seconds on a base whose
/// fractional second has `i64` parts. Answers `(whole, rem, den)`: the
/// offset plus the base's sub-nanosecond excess is `whole + rem / den`
/// nanoseconds, with `0 <= rem < den`.
fn shift_small(
    globals: &Globals,
    base: Value,
    delta: Value,
    sign: i8,
) -> Option<(i128, i128, i128)> {
    let (dn, dd) = small_exact_rational(delta)?;
    let (bn, bd) = exact_subsec_small(globals, base)?;
    let base_ns = base.as_time().nanosecond() as i128;
    // excess = base_subsec * 1e9 - base_nsec, in [0, 1) nanoseconds. Zero —
    // every time without a `/subsec` — needs no denominator at all.
    let ex_num = bn
        .checked_mul(NANOS_I128)?
        .checked_sub(base_ns.checked_mul(bd)?)?;
    let ex_den = if ex_num == 0 { 1 } else { bd };
    // total = sign * delta * 1e9 + excess
    let total_num = (sign as i128 * dn)
        .checked_mul(NANOS_I128)?
        .checked_mul(ex_den)?
        .checked_add(ex_num.checked_mul(dd)?)?;
    let total_den = dd.checked_mul(ex_den)?;
    Some((
        total_num.div_euclid(total_den),
        total_num.rem_euclid(total_den),
        total_den,
    ))
}

/// Record `num / den` as `time`'s exact fractional second.
///
/// The caller has already put its nanosecond truncation in the
/// `DateTime`; this stores the rest, and stores nothing at all when
/// there is no rest — the ordinary case, and the one that keeps this
/// free for every `Time` that never sees a sub-nanosecond value.
fn store_exact_subsec(
    globals: &mut Globals,
    time: Value,
    num: num::BigInt,
    den: num::BigInt,
) -> Result<()> {
    if let (Some(n), Some(d)) = (num.to_i128(), den.to_i128())
        && d > 0
    {
        return store_exact_subsec_small(globals, time, n, d);
    }
    store_exact_subsec_big(globals, time, num, den)
}

/// [`store_exact_subsec`] for `num / den` with `den > 0`, in `i128`s.
fn store_exact_subsec_small(
    globals: &mut Globals,
    time: Value,
    num: i128,
    den: i128,
) -> Result<()> {
    // Whole nanoseconds exactly when `num * 1e9 / den` is an integer —
    // the same test as the reduced denominator dividing a billion.
    let Some(scaled) = num.checked_mul(NANOS_I128) else {
        return store_exact_subsec_big(globals, time, num.into(), den.into());
    };
    if scaled % den == 0 {
        return clear_stale_subsec(globals, time);
    }
    let g = gcd_u128(num.unsigned_abs(), den as u128) as i128;
    globals.store.set_ivar(
        time,
        IdentId::get_id(SUBSEC_IVAR),
        Value::rational(num / g, den / g),
    )
}

fn store_exact_subsec_big(
    globals: &mut Globals,
    time: Value,
    num: num::BigInt,
    den: num::BigInt,
) -> Result<()> {
    use num::Integer;
    let g = num.gcd(&den);
    let (num, den) = (num / &g, den / &g);
    // A denominator that divides a billion is a whole number of
    // nanoseconds, which the `DateTime` alongside already states.
    if num::BigInt::from(1_000_000_000i64) % &den == num::BigInt::from(0) {
        return clear_stale_subsec(globals, time);
    }
    globals.store.set_ivar(
        time,
        IdentId::get_id(SUBSEC_IVAR),
        Value::rational(num, den),
    )
}

/// A fractional second that is a whole number of nanoseconds leaves no
/// `/subsec`: the `DateTime` states it. One may be there all the same,
/// copied from the base by [`derived_time`] (which keeps it when the
/// nanoseconds match), and it would outlive a sub-nanosecond part that has
/// since cancelled out — `Time.at(0, Rational(1, 3), :nanosecond) +
/// Rational(-1, 3_000_000_000)` kept a `subsec` of `(1/3000000000)`.
fn clear_stale_subsec(globals: &mut Globals, time: Value) -> Result<()> {
    let id = IdentId::get_id(SUBSEC_IVAR);
    if globals
        .store
        .get_ivar(time, id)
        .is_some_and(|v| !v.is_nil())
    {
        globals.store.set_ivar(time, id, Value::nil())?;
    }
    Ok(())
}

/// Read the epoch seconds of a Time-like value (a `Time`, a `Time`
/// subclass, or any object with `#to_i`) returned by a timezone object's
/// conversion method.
fn value_epoch_i64(vm: &mut Executor, globals: &mut Globals, v: Value) -> Result<i64> {
    let r = vm.invoke_method_inner(globals, IdentId::get_id("to_i"), v, &[], None, None)?;
    r.coerce_to_int_i64(vm, globals)
}

/// One broken-down field of a `#utc_to_local` / `#local_to_utc` result,
/// under whichever of its names the object answers to.
fn zone_field(
    vm: &mut Executor,
    globals: &mut Globals,
    v: Value,
    names: &[&str],
) -> Result<Option<i64>> {
    for name in names {
        let id = IdentId::get_id(name);
        if globals.check_method(v, id).is_some() {
            let r = vm.invoke_method_inner(globals, id, v, &[], None, None)?;
            return Ok(Some(r.coerce_to_int_i64(vm, globals)?));
        }
    }
    Ok(None)
}

/// The wall clock a timezone object's result names, as the epoch that
/// clock would be *if it were UTC*.
///
/// CRuby reads the broken-down fields — `#year`, `#mon`, `#mday`,
/// `#hour`, `#min`, `#sec` — and ignores the object's own `#zone` and
/// `#utc_offset` entirely, so a Struct claiming `-5*3600` and a `Time`
/// built at `+09:00` each describe only the clock they read. An object
/// with no fields at all (an Integer) *is* its own epoch.
fn zone_wall_clock_epoch(vm: &mut Executor, globals: &mut Globals, v: Value) -> Result<i64> {
    vm.with_temp_scope(|vm| {
        // `v` is the fresh object `#utc_to_local` answered. Each field
        // call has it as its receiver, but nothing holds it between them,
        // while a field's `#to_int` runs and can collect.
        vm.temp_push(v);
        let Some(year) = zone_field(vm, globals, v, &["year"])? else {
            return value_epoch_i64(vm, globals, v);
        };
        let month = zone_field(vm, globals, v, &["mon", "month"])?.unwrap_or(1);
        let day = zone_field(vm, globals, v, &["mday", "day"])?.unwrap_or(1);
        let hour = zone_field(vm, globals, v, &["hour"])?.unwrap_or(0);
        let min = zone_field(vm, globals, v, &["min"])?.unwrap_or(0);
        let sec = zone_field(vm, globals, v, &["sec"])?.unwrap_or(0);
        let bad = || MonorubyErr::argumenterr("argument out of range");
        let (year, cycles) = split_year(year).ok_or_else(bad)?;
        let naive = NaiveDate::from_ymd_opt(year, month as u32, day as u32)
            .ok_or_else(bad)?
            .and_hms_opt(hour as u32, min as u32, sec as u32)
            .ok_or_else(bad)?;
        Ok(epoch_secs(naive.and_utc().timestamp(), cycles))
    })
}

/// A zoned time's derived offset must be within ±24h.
fn zone_offset_fixed(offset: i64) -> Result<FixedOffset> {
    if offset <= -86400 || offset >= 86400 {
        return Err(MonorubyErr::argumenterr("utc_offset out of range"));
    }
    FixedOffset::east_opt(offset as i32)
        .ok_or_else(|| MonorubyErr::argumenterr("utc_offset out of range"))
}

/// `Time.new(y, …, tz)` with a timezone object. `tz` must respond to
/// `#local_to_utc`; the UTC offset is the difference between the requested
/// wall clock and `tz.local_to_utc(wall)`, and `tz` becomes the time's
/// `#zone`. Returns `None` if `tz` is not a timezone object (so the caller
/// falls back to treating it as a numeric/String utc_offset).
fn time_new_with_timezone(
    vm: &mut Executor,
    globals: &mut Globals,
    naive: NaiveDateTime,
    cycles: Cycles,
    tz: Value,
    cls: ClassId,
) -> Result<Option<Value>> {
    if globals
        .check_method(tz, IdentId::get_id("local_to_utc"))
        .is_none()
    {
        return Ok(None);
    }
    vm.with_temp_scope(|vm| {
        // `tz` can be the fresh object a `.find_timezone` answered, which
        // nothing else holds while `#to_i` runs on the result (it can
        // collect) before `tz` is stored as the zone.
        vm.temp_push(tz);
        // The Time-like argument is a UTC time with the requested wall clock.
        let wall = Value::new_time(TimeInner::Utc(naive.and_utc(), cycles));
        let wall_i = epoch_secs(naive.and_utc().timestamp(), cycles);
        let result = vm.invoke_method_inner(
            globals,
            IdentId::get_id("local_to_utc"),
            tz,
            &[wall],
            None,
            None,
        )?;
        let offset = wall_i - value_epoch_i64(vm, globals, result)?;
        let fixed = zone_offset_fixed(offset)?;
        let dt = fixed
            .from_local_datetime(&naive)
            .single()
            .ok_or_else(|| MonorubyErr::argumenterr("argument out of range"))?;
        let t = Value::new_time_with_class(
            TimeInner::Local(dt, Zone::Fixed { exact: None }, cycles),
            cls,
        );
        globals.store.set_ivar(t, IdentId::get_id(ZONE_IVAR), tz)?;
        Ok(Some(t))
    })
}

/// `Time.at(t, in: tz)` with a timezone object. `tz` must respond to
/// `#utc_to_local`; the offset comes from `tz.utc_to_local(utc)`.
fn time_at_with_timezone(
    vm: &mut Executor,
    globals: &mut Globals,
    dt: DateTime<Utc>,
    cycles: Cycles,
    tz: Value,
    cls: ClassId,
) -> Result<Option<Value>> {
    vm.with_temp_scope(|vm| {
        // `tz` can be the fresh object a `.find_timezone` answered, which
        // nothing else holds while the fields of `#utc_to_local`'s result
        // are read (Ruby that can collect) before it is stored as the zone.
        vm.temp_push(tz);
        let Some(fixed) = utc_to_local_fixed(vm, globals, dt, cycles, tz)? else {
            return Ok(None);
        };
        let t = Value::new_time_with_class(
            TimeInner::Local(
                dt.with_timezone(&fixed),
                Zone::Fixed { exact: None },
                cycles,
            ),
            cls,
        );
        globals.store.set_ivar(t, IdentId::get_id(ZONE_IVAR), tz)?;
        Ok(Some(t))
    })
}

/// Resolve a String zone name to a timezone object via the receiver
/// class's `.find_timezone` singleton method, if it defines one. Returns
/// `None` when the class has no `.find_timezone`, so the caller re-raises
/// the original offset-parse error.
fn find_timezone(
    vm: &mut Executor,
    globals: &mut Globals,
    class: Value,
    name: Value,
) -> Result<Option<Value>> {
    let id = IdentId::get_id("find_timezone");
    if globals.check_method(class, id).is_none() {
        return Ok(None);
    }
    Ok(Some(vm.invoke_method_inner(
        globals,
        id,
        class,
        &[name],
        None,
        None,
    )?))
}

/// The `:zone` a `Marshal.dump` writes for a Time.
///
/// A time built with a timezone *object* is dumped by that object's
/// `#name` — CRuby asks for it and lets the `NoMethodError` through when
/// the object has none, which is how a zone that cannot name itself
/// makes its times undumpable. Otherwise it is the zone name a previous
/// load attached, or the time's own abbreviation.
pub(crate) fn time_marshal_zone(
    vm: &mut Executor,
    globals: &mut Globals,
    time: Value,
) -> Result<Option<Value>> {
    if !time.as_time().is_utc()
        && let Some(zone) = globals.store.get_ivar(time, IdentId::get_id(ZONE_IVAR))
        && !zone.is_nil()
    {
        if zone.is_str().is_some() {
            return Ok(Some(zone));
        }
        let name =
            vm.invoke_method_inner(globals, IdentId::get_id("name"), zone, &[], None, None)?;
        return Ok(Some(name));
    }
    Ok(time_zone_abbr(time.as_time()).map(|name| {
        Value::string_from_inner(RStringInner::from_encoding(
            name.as_bytes(),
            Encoding::UsAscii,
        ))
    }))
}

/// The `#zone` a `Marshal.load` gives a Time: the dumped name resolved
/// through the loaded class's `.find_timezone` hook when it has one
/// (which is how a `Time` subclass gets its timezone objects back), the
/// name itself otherwise.
pub(crate) fn time_resolve_marshal_zone(
    vm: &mut Executor,
    globals: &mut Globals,
    time: Value,
    name: Value,
) -> Result<Value> {
    let cls = time.real_class(&globals.store).as_val();
    match find_timezone(vm, globals, cls, name)? {
        Some(tz) if !tz.is_nil() => Ok(tz),
        _ => Ok(name),
    }
}

/// A `Time` derived from `base` — arithmetic, rounding — keeps the
/// timezone object `base` was built with as its own `#zone`, as CRuby
/// carries the zone through every such derivation. (The offset rides
/// along in the `TimeInner` already; only the object needed carrying.)
fn derived_time(globals: &mut Globals, base: Value, inner: TimeInner) -> Result<Value> {
    let derived = Value::new_time(inner);
    if let Some(zone) = globals.store.get_ivar(base, IdentId::get_id(ZONE_IVAR))
        && !zone.is_nil()
    {
        globals
            .store
            .set_ivar(derived, IdentId::get_id(ZONE_IVAR), zone)?;
    }
    // A sub-nanosecond value rides along the same way — the caller
    // overwrites it when the derivation changes it, as the rounding
    // family does.
    if let Some(sub) = globals.store.get_ivar(base, IdentId::get_id(SUBSEC_IVAR))
        && sub.try_rational().is_some()
        && derived.as_time().nanosecond() == base.as_time().nanosecond()
    {
        globals
            .store
            .set_ivar(derived, IdentId::get_id(SUBSEC_IVAR), sub)?;
    }
    Ok(derived)
}

/// Derive the fixed offset for `tz.utc_to_local(utc)` — used by
/// `Time.at(t, in: tz)`, `Time#getlocal(tz)`, and `Time#localtime(tz)`.
/// Returns `None` when `tz` is not a timezone object (no `#utc_to_local`).
///
/// The offset is the returned local time's wall clock read as UTC seconds
/// (`#to_i` + `#utc_offset`) minus the UTC instant. Reading the wall clock
/// — rather than the raw `#to_i` — is what distinguishes a re-zoned time
/// (same instant, shifted display) from one whose instant moved.
fn utc_to_local_fixed(
    vm: &mut Executor,
    globals: &mut Globals,
    dt: DateTime<Utc>,
    cycles: Cycles,
    tz: Value,
) -> Result<Option<FixedOffset>> {
    if globals
        .check_method(tz, IdentId::get_id("utc_to_local"))
        .is_none()
    {
        return Ok(None);
    }
    let utc = Value::new_time(TimeInner::Utc(dt, cycles));
    let result = vm.invoke_method_inner(
        globals,
        IdentId::get_id("utc_to_local"),
        tz,
        &[utc],
        None,
        None,
    )?;
    let wall = zone_wall_clock_epoch(vm, globals, result)?;
    Ok(Some(zone_offset_fixed(
        wall - epoch_secs(dt.timestamp(), cycles),
    )?))
}

fn parse_utc_offset_string(s: &str) -> Result<FixedOffset> {
    // CRuby uses one uniform message for every malformed utc_offset
    // String, with the offending value appended.
    let err = || {
        MonorubyErr::argumenterr(format!(
            r#""+HH:MM", "-HH:MM", "UTC" or "A".."I","K".."Z" expected for utc_offset: {s}"#
        ))
    };
    if !s.is_ascii() {
        return Err(err());
    }
    if s == "UTC" {
        return Ok(FixedOffset::east_opt(0).unwrap());
    }
    // Single-letter military zone: A..I = +1..+9, K..M = +10..+12,
    // N..Y = -1..-12, Z = 0. `J` ("local") is invalid.
    if s.len() == 1 {
        let c = s.as_bytes()[0];
        let hours: i32 = match c {
            b'A'..=b'I' => (c - b'A' + 1) as i32,
            b'K'..=b'M' => (c - b'K' + 10) as i32,
            b'N'..=b'Y' => -((c - b'N' + 1) as i32),
            b'Z' => 0,
            _ => return Err(err()),
        };
        return FixedOffset::east_opt(hours * 3600).ok_or_else(err);
    }
    let (sign, rest) = match s.strip_prefix('+') {
        Some(r) => (1, r),
        None => match s.strip_prefix('-') {
            Some(r) => (-1, r),
            None => return Err(err()),
        },
    };
    // Accept colon and no-colon numeric forms: HH, HH:MM, HHMM,
    // HH:MM:SS, HHMMSS.
    let digits: String = rest.chars().filter(|&c| c != ':').collect();
    if digits.is_empty() || !digits.bytes().all(|b| b.is_ascii_digit()) {
        return Err(err());
    }
    let val = |a: usize, b: usize| -> i32 { digits[a..b].parse::<i32>().unwrap_or(0) };
    let (h, m, sec) = match digits.len() {
        2 => (val(0, 2), 0, 0),
        4 => (val(0, 2), val(2, 4), 0),
        6 => (val(0, 2), val(2, 4), val(4, 6)),
        _ => return Err(err()),
    };
    if h > 23 {
        // CRuby reports a well-formed but too-large hour distinctly
        // from a malformed string.
        return Err(MonorubyErr::argumenterr("utc_offset out of range"));
    }
    if m > 59 || sec > 59 {
        return Err(err());
    }
    let total = sign * (h * 3600 + m * 60 + sec);
    FixedOffset::east_opt(total).ok_or_else(|| MonorubyErr::argumenterr("utc_offset out of range"))
}

/// Coerce the `precision:` keyword of `Time.new(string, …)`. An absent
/// keyword means nine digits, `nil` means "no truncation"; an Integer / Float / Rational /
/// `#to_int` object gives the number of sub-second digits to keep; a String
/// (or anything else) raises `TypeError: no implicit conversion of X into
/// Integer`.
fn precision_keyword(
    vm: &mut Executor,
    globals: &mut Globals,
    v: Option<Value>,
) -> Result<Option<i64>> {
    // CRuby's default is nine digits; an explicit nil keeps them all.
    let Some(v) = v else { return Ok(Some(9)) };
    if v.is_nil() {
        return Ok(None);
    }
    let p = match v.unpack() {
        RV::Fixnum(i) => i,
        RV::BigInt(b) => b.to_i64().unwrap_or(i64::MAX),
        RV::Float(f) => f as i64,
        RV::Rational(r) => r.to_i().to_i64().unwrap_or(0),
        _ => {
            let to_int = IdentId::get_id("to_int");
            if globals.check_method(v, to_int).is_some() {
                let i = vm.invoke_method_inner(globals, to_int, v, &[], None, None)?;
                i.coerce_to_int_i64(vm, globals)?
            } else {
                return Err(MonorubyErr::no_implicit_conversion(
                    &globals.store,
                    v,
                    INTEGER_CLASS,
                ));
            }
        }
    };
    Ok(Some(p))
}

/// Truncate `nsec` to `precision` sub-second digits. `None` (or a
/// precision ≥ 9 / < 0) keeps full nanosecond resolution.
fn truncate_subsec(nsec: u32, precision: Option<i64>) -> u32 {
    match precision {
        Some(p) if (0..9).contains(&p) => {
            let div = 10u32.pow(9 - p as u32);
            (nsec / div) * div
        }
        _ => nsec,
    }
}

/// Parse `Time.new`'s single-String form:
/// `YYYY-MM-DD[ T]HH:MM:SS[.frac][offset]`, or a bare `"2021"` year. A
/// trailing offset (`+HH:MM`, `+HHMM`, `Z`, military letter, …) wins;
/// otherwise the `in:` keyword, otherwise local time. Malformed input
/// raises `no time information` (date-only) / `year must be 4 or more
/// digits` / `can't parse: "<s>"`, matching CRuby.
fn parse_time_string(
    vm: &mut Executor,
    globals: &mut Globals,
    arg: Value,
    in_arg: Option<Value>,
    precision: Option<i64>,
    subnano: &mut Option<String>,
) -> Result<TimeInner> {
    // The time string must be in an ASCII-compatible encoding.
    if let Some(inner) = arg.is_rstring_inner()
        && !inner.encoding().is_ascii_compatible()
    {
        return Err(MonorubyErr::argumenterr(
            "time string should have ASCII compatible encoding",
        ));
    }
    let s = arg.is_str().unwrap();
    let b = s.as_bytes();
    let cant = || MonorubyErr::argumenterr(format!("can't parse: {s:?}"));
    let digits = |p: &mut usize| -> &str {
        let start = *p;
        while *p < b.len() && b[*p].is_ascii_digit() {
            *p += 1;
        }
        &s[start..*p]
    };

    // Year: a leading run of digits.
    let mut p = 0;
    let year_str = digits(&mut p);
    if year_str.is_empty() {
        return Err(cant());
    }
    // A bare integer string is a year → Jan 1 00:00:00.
    if p == b.len() {
        let year: i64 = year_str.parse().map_err(|_| cant())?;
        return build_time_string(vm, globals, year, 1, 1, 0, 0, 0, "", in_arg);
    }
    if year_str.len() < 4 {
        return Err(MonorubyErr::argumenterr(format!(
            "year must be 4 or more digits: {year_str}"
        )));
    }
    let year: i64 = year_str.parse().map_err(|_| cant())?;
    // `-MM`
    if b[p] != b'-' {
        return Err(cant());
    }
    p += 1;
    let mon_str = digits(&mut p);
    // Month / day / time fields are exactly two digits in CRuby.
    if mon_str.len() != 2 {
        return Err(cant());
    }
    let mon: u32 = mon_str.parse().map_err(|_| cant())?;
    if p == b.len() {
        return Err(MonorubyErr::argumenterr("no time information"));
    }
    // `-DD`
    if b[p] != b'-' {
        return Err(cant());
    }
    p += 1;
    let day_str = digits(&mut p);
    if day_str.len() != 2 {
        return Err(cant());
    }
    let day: u32 = day_str.parse().map_err(|_| cant())?;
    // Date only → no time information.
    if p == b.len() {
        return Err(MonorubyErr::argumenterr("no time information"));
    }
    // Separator + `HH:MM:SS`.
    if b[p] != b' ' && b[p] != b'T' {
        return Err(cant());
    }
    p += 1;
    while p < b.len() && b[p] == b' ' {
        p += 1;
    }
    let hh_str = digits(&mut p);
    if hh_str.len() != 2 || p >= b.len() || b[p] != b':' {
        return Err(cant());
    }
    let hh: u32 = hh_str.parse().map_err(|_| cant())?;
    p += 1;
    let mi_str = digits(&mut p);
    if mi_str.len() != 2 || p >= b.len() || b[p] != b':' {
        // Missing (or malformed) second part.
        return Err(cant());
    }
    let mi: u32 = mi_str.parse().map_err(|_| cant())?;
    p += 1;
    let ss_str = digits(&mut p);
    if ss_str.len() != 2 {
        return Err(cant());
    }
    let ss: u32 = ss_str.parse().map_err(|_| cant())?;
    // Optional `.frac`.
    let mut nsec: u32 = 0;
    if p < b.len() && b[p] == b'.' {
        p += 1;
        let frac = digits(&mut p);
        if frac.is_empty() {
            // A dot must be followed by sub-second digits.
            return Err(cant());
        }
        // More than nine digits are kept (as an exact fraction) when the
        // precision allows them: nil / negative keeps all, `p` keeps `p`.
        let keep = match precision {
            None => frac.len(),
            Some(p) if p < 0 => frac.len(),
            Some(p) => frac.len().min(p as usize),
        };
        if keep > 9 && frac[9..keep].bytes().any(|c| c != b'0') {
            *subnano = Some(frac[..keep].to_string());
        }
        let mut f = frac.to_string();
        f.truncate(9);
        while f.len() < 9 {
            f.push('0');
        }
        nsec = f.parse().unwrap_or(0);
    }
    nsec = truncate_subsec(nsec, precision);
    // Optional trailing offset. Trailing whitespace with no offset, or
    // extra text after the offset, is a parse error.
    let rest = &s[p..];
    let off_str = rest.trim();
    if (off_str.is_empty() && !rest.is_empty()) || off_str.split_whitespace().count() > 1 {
        return Err(cant());
    }
    build_time_string(vm, globals, year, mon, day, hh, mi, ss, off_str, in_arg)
        .map(|t| set_nsec(t, nsec))
}

/// Replace the sub-second part of a parsed local time.
fn set_nsec(t: TimeInner, nsec: u32) -> TimeInner {
    match t {
        TimeInner::Local(dt, zone, cycles) => {
            TimeInner::Local(dt.with_nanosecond(nsec).unwrap_or(dt), zone, cycles)
        }
        TimeInner::Utc(dt, cycles) => {
            TimeInner::Utc(dt.with_nanosecond(nsec).unwrap_or(dt), cycles)
        }
    }
}

/// Build a `TimeInner` for `parse_time_string` from parsed components and a
/// trailing offset string (empty ⇒ use the `in:` keyword, else local).
#[allow(clippy::too_many_arguments)]
fn build_time_string(
    vm: &mut Executor,
    globals: &mut Globals,
    year: i64,
    mon: u32,
    day: u32,
    hh: u32,
    mi: u32,
    ss: u32,
    off_str: &str,
    in_arg: Option<Value>,
) -> Result<TimeInner> {
    let bad = || MonorubyErr::argumenterr("argument out of range");
    let (year, cycles) = split_year(year).ok_or_else(bad)?;
    let naive = validated_naive_datetime(year, mon, day, hh, mi, ss, 0)?;
    // The exact form of a fractional `in:`; the caller moves the instant
    // by it ([`exact_offset_from_wall`]) once the fraction of the second
    // is in place.
    let mut exact = None;
    let (fixed, utc) = if !off_str.is_empty() {
        (
            Some(parse_utc_offset_string(off_str)?),
            offset_str_is_utc(off_str),
        )
    } else if let Some(off) = in_arg {
        let (fixed, e) = parse_utc_offset(vm, globals, off)?;
        exact = e;
        (Some(fixed), offset_arg_is_utc(off))
    } else {
        (None, false)
    };
    match fixed {
        Some(fixed) => {
            let dt = fixed.from_local_datetime(&naive).single().ok_or_else(bad)?;
            let instant = dt.with_timezone(&Utc);
            Ok(time_in_offset(instant, cycles, fixed, exact, utc))
        }
        None => local_from_naive(naive, cycles, None),
    }
}

///
/// ### Time.at
/// - at(time) -> Time
/// - at(time, usec) -> Time
///
/// [https://docs.ruby-lang.org/ja/latest/method/Time/s/at.html]
#[monoruby_builtin]
fn time_at(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    secs_val: Value,
    arg1_: Option<Value>,
    arg2: Option<Value>,
    #[kw] r#in: Option<Value>,
) -> Result<Value> {
    let cls = lfp.self_val().as_class().id();
    // `Time.at(time)` copies the instant of an existing Time, keeping
    // its UTC/offset-ness; a subclass receiver yields a subclass instance.
    if matches!(secs_val.unpack(), RV::Object(rv) if rv.ty() == ObjTy::TIME) {
        // A second positional (usec) argument together with a Time is
        // an error in CRuby (bug #8173).
        if arg1_.is_some_and(|v| !v.is_nil()) {
            return Err(MonorubyErr::typeerr(
                "can't convert Time into an exact number",
            ));
        }
        ensure_initialized(globals, secs_val)?;
        let inner = secs_val.as_time().clone();
        // `Time.at(time, in: zone)` re-zones the copy, exactly as the
        // numeric form does; the early return used to drop `in:`.
        if let Some(off) = r#in
            && !off.is_nil()
        {
            let (dt, cycles) = inner.instant();
            if let Some(t) = time_at_with_timezone(vm, globals, dt, cycles, off, cls)? {
                return Ok(t);
            }
            let (fixed, exact) = parse_utc_offset(vm, globals, off)?;
            let info = time_in_offset(dt, cycles, fixed, exact, offset_arg_is_utc(off));
            let copy = Value::new_time_with_class(info, cls);
            let (n, d) = exact_subsec_parts(globals, secs_val);
            store_exact_subsec(globals, copy, n, d)?;
            settle_exact_offset(globals, copy);
            return Ok(copy);
        }
        let copy = Value::new_time_with_class(inner, cls);
        let (n, d) = exact_subsec_parts(globals, secs_val);
        store_exact_subsec(globals, copy, n, d)?;
        return Ok(copy);
    }
    // The seconds argument is coerced as an exact number (CRuby
    // `num_exact`): Integer / Rational / Float / `#to_r`-or-`#to_int`
    // objects keep their full fractional precision; String / nil raise
    // TypeError.
    let (secs_num, secs_den) = num_exact_rational(vm, globals, secs_val)?;
    // `Time.at(secs, sub_secs, unit = :microsecond)`. The unit
    // (positional arg 2) selects the multiplier applied to sub_secs:
    //   :nanosecond / :nsec    ⇒ × 1
    //   :microsecond / :usec   ⇒ × 1_000  (CRuby default when omitted)
    //   :millisecond           ⇒ × 1_000_000   (no `:msec` alias in CRuby)
    // CRuby rejects non-Symbol units (including String — it does NOT
    // call `to_sym`) and unknown Symbols with ArgumentError.
    let unit_multiplier: u64 = if let Some(unit_arg) = arg2 {
        let Some(sym) = unit_arg.try_symbol() else {
            // `get_scale` names whatever it was given (`%PRIsVALUE`).
            let shown = vm.obj_as_string(globals, unit_arg)?;
            return Err(MonorubyErr::argumenterr(format!(
                "unexpected unit: {}",
                String::from_utf8_lossy(shown.as_rstring_inner().as_bytes())
            )));
        };
        match sym.get_name().as_str() {
            "nanosecond" | "nsec" => 1,
            "microsecond" | "usec" => 1_000,
            "millisecond" => 1_000_000,
            other => {
                return Err(MonorubyErr::argumenterr(format!(
                    "unexpected unit: {}",
                    other
                )));
            }
        }
    } else {
        1_000
    };
    // The sub-second argument is likewise coerced as an exact number and
    // scaled by the unit (nanoseconds per unit), so `Time.at(0, 500.500)`
    // and `Time.at(0, Rational(5, 2))` retain sub-microsecond precision.
    let (sub_num, sub_den) = match arg1_ {
        Some(arg1) => num_exact_rational(vm, globals, arg1)?,
        None => (num::BigInt::from(0), num::BigInt::from(1)),
    };
    // The whole instant, exactly: `secs + sub_secs * unit / 1e9`
    // seconds. CRuby keeps this as a rational and answers `#subsec`
    // from it, so it is split rather than rounded — the nanoseconds go
    // into the `DateTime` and the rest, if any, onto the object.
    use num::Integer;
    let billion = num::BigInt::from(1_000_000_000i64);
    let total_den = &secs_den * &sub_den * &billion;
    let total_num =
        &secs_num * &sub_den * &billion + &sub_num * num::BigInt::from(unit_multiplier) * &secs_den;
    let (whole, frac_num) = total_num.div_mod_floor(&total_den);
    let norm_secs = whole
        .to_i64()
        .ok_or_else(|| MonorubyErr::argumenterr("out of Time range"))?;
    let norm_nsec = ((&frac_num * &billion) / &total_den)
        .to_u32()
        .unwrap_or(0)
        .min(999_999_999);
    let (dt, cycles) = utc_at(norm_secs, norm_nsec)
        .ok_or_else(|| MonorubyErr::argumenterr("out of Time range"))?;
    // `Time.at(t, ..., in: offset)` — keyword UTC offset.  The
    // `in:` keyword now sits at positional index 3 (after secs,
    // sub_secs, unit). Was index 2 when arity was 1..2.
    let built = if let Some(off) = r#in
        && !off.is_nil()
    {
        if let Some(t) = time_at_with_timezone(vm, globals, dt, cycles, off, cls)? {
            // A timezone object (`#utc_to_local`) rather than a utc_offset.
            t
        } else {
            let (fixed, exact) = parse_utc_offset(vm, globals, off)?;
            let info = time_in_offset(dt, cycles, fixed, exact, offset_arg_is_utc(off));
            Value::new_time_with_class(info, cls)
        }
    } else {
        Value::new_time_with_class(localize(dt, cycles), cls)
    };
    store_exact_subsec(globals, built, frac_num, total_den)?;
    settle_exact_offset(globals, built);
    Ok(built)
}

/// The local `Time` `secs` seconds and `nsec` nanoseconds after the epoch:
/// what `Time.at(secs, nsec, :nanosecond)` answers, made here as CRuby's
/// `rb_time_nano_new` makes it. A builtin that needs a Time (`File::Stat`,
/// `File.mtime`, …) must not send `at` for it: that would run a Ruby-level
/// redefinition of `Time.at` (ActiveSupport's `at_with_coercion` is one),
/// which CRuby never calls, and any collection it triggers in the middle
/// of the builtin's work.
pub(crate) fn time_nano_new(secs: i64, nsec: i64) -> Result<Value> {
    const NANOS: i64 = 1_000_000_000;
    let out_of_range = || MonorubyErr::argumenterr("out of Time range");
    let secs = secs
        .checked_add(nsec.div_euclid(NANOS))
        .ok_or_else(out_of_range)?;
    let nsec = nsec.rem_euclid(NANOS) as u32;
    let (dt, cycles) = utc_at(secs, nsec).ok_or_else(out_of_range)?;
    Ok(Value::new_time(localize(dt, cycles)))
}

/// Allocator for `Time` and its subclasses. The result is uninitialized:
/// `initialize` or `initialize_copy` gives it its instant, and until then
/// every method that reads one raises.
pub(crate) extern "C" fn time_alloc_func(class_id: ClassId, _: &mut Globals) -> Value {
    Value::new_time_with_class(TimeInner::uninitialized(), class_id)
}

///
/// ### Time.local
/// - local(year, mon = 1, day = 1, hour = 0, min = 0, sec = 0, usec = 0) -> Time
/// - mktime(year, mon = 1, day = 1, hour = 0, min = 0, sec = 0, usec = 0) -> Time
///
/// [https://docs.ruby-lang.org/ja/latest/method/Time/s/local.html]
#[monoruby_builtin]
fn time_local(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
    arg2: Option<Value>,
    arg3: Option<Value>,
    arg4: Option<Value>,
    arg5: Option<Value>,
    arg6: Option<Value>,
    arg7: Option<Value>,
    arg8: Option<Value>,
    arg9: Option<Value>,
) -> Result<Value> {
    let cls = lfp.self_val().as_class().id();
    let args = [
        Some(arg0),
        arg1,
        arg2,
        arg3,
        arg4,
        arg5,
        arg6,
        arg7,
        arg8,
        arg9,
    ];
    let (naive, cycles, fnum, fden) = from_args(vm, globals, &args)?
        .ok_or_else(|| MonorubyErr::argumenterr("argument out of range"))?;
    // The C-style form's `isdst` picks the side of a fall-back, where
    // the wall clock alone is ambiguous.
    let time_info = local_from_naive(naive, cycles, isdst_arg(&args))?;
    let built = Value::new_time_with_class(time_info, cls);
    store_exact_subsec(globals, built, fnum, fden)?;
    Ok(built)
}

/// A local-zone `Time` from the wall clock it is written as.
///
/// The instant cannot be recovered from an offset: in the hour a zone
/// springs forward the answer's offset is not the one the requested
/// wall clock would have had, so going through `LocalTz` — which
/// derives the instant by subtracting the offset — walks back into the
/// gap. `local_naive_to_utc_isdst` already has the instant; this keeps
/// it.
fn local_from_naive(
    naive: NaiveDateTime,
    cycles: Cycles,
    isdst: Option<bool>,
) -> Result<TimeInner> {
    let bad = || MonorubyErr::argumenterr("argument out of range");
    let secs = local_naive_to_utc_isdst(naive, isdst).ok_or_else(bad)?;
    Ok(localize(
        DateTime::from_timestamp(secs, naive.nanosecond()).ok_or_else(bad)?,
        cycles,
    ))
}

/// `Time.local`'s `isdst` argument — the 9th of the 10-argument C-style
/// form, and absent from every other. CRuby reads it for its truthiness
/// alone, so `0` and `"x"` both mean daylight time.
fn isdst_arg(args: &[Option<Value>; 10]) -> Option<bool> {
    if args.iter().all(|v| v.is_some()) {
        args[8].map(|v| v.as_bool())
    } else {
        None
    }
}

///
/// ### Time.gm
/// - gm(year, mon = 1, day = 1, hour = 0, min = 0, sec = 0, usec = 0) -> Time
/// - utc(year, mon = 1, day = 1, hour = 0, min = 0, sec = 0, usec = 0) -> Time
///
/// [utc(year, mon = 1, day = 1, hour = 0, min = 0, sec = 0, usec = 0) -> Time]
#[monoruby_builtin]
fn time_gm(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
    arg2: Option<Value>,
    arg3: Option<Value>,
    arg4: Option<Value>,
    arg5: Option<Value>,
    arg6: Option<Value>,
    arg7: Option<Value>,
    arg8: Option<Value>,
    arg9: Option<Value>,
) -> Result<Value> {
    let cls = lfp.self_val().as_class().id();
    let args = [
        Some(arg0),
        arg1,
        arg2,
        arg3,
        arg4,
        arg5,
        arg6,
        arg7,
        arg8,
        arg9,
    ];
    let (t, cycles, fnum, fden) = generate_time(vm, globals, Utc, &args)?;
    let built = Value::new_time_with_class(TimeInner::Utc(t, cycles), cls);
    store_exact_subsec(globals, built, fnum, fden)?;
    Ok(built)
}

/// The wall clock the arguments name, the cycles it is held by
/// ([`TimeInner`]), and the exact fractional second.
type ArgsResult = Option<(NaiveDateTime, Cycles, num::BigInt, num::BigInt)>;

fn from_args(
    vm: &mut Executor,
    globals: &mut Globals,
    args: &[Option<Value>; 10],
) -> Result<ArgsResult> {
    // Reorder args when the 10-arg C-style form is used:
    // `Time.gm(sec, min, hour, mday, mon, year, wday, yday, isdst, tz)`.
    // The trailing four args (wday, yday, isdst, tz) are intentionally
    // ignored — CRuby treats them as advisory.
    let arg_count = args.iter().filter(|v| v.is_some()).count();
    let (year_arg, mon_arg, day_arg, hour_arg, min_arg, sec_arg, usec_arg) = if arg_count == 10 {
        (args[5], args[4], args[3], args[2], args[1], args[0], None)
    } else if arg_count >= 8 {
        return Err(MonorubyErr::argumenterr(format!(
            "wrong number of arguments (given {}, expected 1..7)",
            arg_count
        )));
    } else {
        (
            args[0], args[1], args[2], args[3], args[4], args[5], args[6],
        )
    };
    from_fields(
        vm,
        globals,
        [year_arg, mon_arg, day_arg, hour_arg, min_arg, sec_arg],
        usec_arg,
    )
}

/// The `(year, mon, day, hour, min, sec)` fields and the optional `usec`
/// of `Time.utc` / `Time.local` / `Time.new`, converted and validated.
fn from_fields(
    vm: &mut Executor,
    globals: &mut Globals,
    [year_arg, mon_arg, day_arg, hour_arg, min_arg, sec_arg]: [Option<Value>; 6],
    usec_arg: Option<Value>,
) -> Result<ArgsResult> {
    let (year, cycles) = match year_arg {
        Some(v) => match split_year(time_arg_to_i64(vm, globals, v)?) {
            Some(split) => split,
            None => return Ok(None),
        },
        None => {
            return Err(MonorubyErr::typeerr(
                "no implicit conversion of nil into Integer",
            ));
        }
    };
    let mon = match mon_arg {
        Some(v) if !v.is_nil() => match u32::try_from(time_month_to_i64(vm, globals, v)?) {
            Ok(i) => i,
            Err(_) => return Ok(None),
        },
        _ => 1,
    };
    let day = match day_arg {
        Some(v) if !v.is_nil() => match u32::try_from(time_arg_to_i64(vm, globals, v)?) {
            Ok(i) => i,
            Err(_) => return Ok(None),
        },
        _ => 1,
    };
    let hour = match hour_arg {
        Some(v) if !v.is_nil() => match u32::try_from(time_arg_to_i64(vm, globals, v)?) {
            Ok(i) => i,
            Err(_) => return Ok(None),
        },
        _ => 0,
    };
    let min = match min_arg {
        Some(v) if !v.is_nil() => match u32::try_from(time_arg_to_i64(vm, globals, v)?) {
            Ok(i) => i,
            Err(_) => return Ok(None),
        },
        _ => 0,
    };
    // `sec` accepts Float / Rational and cascades the fractional part
    // down into nanoseconds (CRuby semantics).
    // `Time.gm(2000,1,1,20,15,1.75)` yields `sec=1, usec=750_000`,
    // and `Time.gm(.., "25.0123456789".to_r)` preserves all 9 fractional
    // digits — used by `Time#ceil(N)` / `Time#round(N)` specs.
    // An explicit `usec`/sub-sec argument overrides the cascade
    // *including its own fractional remainder added to nsec*.
    let (sec, sec_fractional_nsec) = match sec_arg {
        Some(v) if !v.is_nil() => time_sec_to_i64_nsec(vm, globals, v)?,
        _ => (0, 0),
    };
    let nsec: u32 = match usec_arg {
        // A `usec` outside a second is reported after the fields before
        // it (`subsecx out of range`, by `build_naive_datetime`).
        Some(v) if !v.is_nil() => time_usec_to_nsec(vm, globals, v)?.unwrap_or(u32::MAX),
        _ => sec_fractional_nsec,
    };
    let sec_u32 = match u32::try_from(sec) {
        Ok(i) => i,
        Err(_) => return Ok(None),
    };
    // The exact fractional second, for the rare argument that carries
    // one below the nanosecond: an explicit `usec` overrides the `sec`
    // argument's own fraction, exactly as `nsec` above does. `usec` is
    // in microseconds, so its fraction of a second is over a million.
    let million = num::BigInt::from(1_000_000i64);
    let billion = num::BigInt::from(1_000_000_000i64);
    let (frac_num, frac_den) = match usec_arg {
        Some(v) if !v.is_nil() => match arg_exact_fraction(v) {
            Some((n, d)) => (n, d * &million),
            None => (num::BigInt::from(nsec), billion.clone()),
        },
        _ => match sec_arg.filter(|v| !v.is_nil()).and_then(arg_exact_fraction) {
            Some(pair) => pair,
            None => (num::BigInt::from(nsec), billion.clone()),
        },
    };
    Ok(Some((
        build_naive_datetime(year, mon, day, hour, min, sec_u32, nsec)?,
        cycles,
        frac_num,
        frac_den,
    )))
}

/// Build a `NaiveDateTime` from the fields of `Time.utc` / `Time.local`
/// / `Time.new`, as CRuby's `time_arg` does: a field that does not fit
/// the bit width `obj2ubits` gives it is refused before any range is
/// named, then the fields are validated in order (`validate_vtm`).
fn build_naive_datetime(
    year: i32,
    mon: u32,
    day: u32,
    hour: u32,
    min: u32,
    sec: u32,
    nsec: u32,
) -> Result<NaiveDateTime> {
    if mon > 15 || day > 31 || hour > 31 || min > 63 || sec > 63 {
        return Err(MonorubyErr::argumenterr("argument out of range"));
    }
    validated_naive_datetime(year, mon, day, hour, min, sec, nsec)
}

/// CRuby's `validate_vtm` and the carries that follow it:
/// - each field out of its range is an ArgumentError naming the field;
/// - `24:00:00` (minute and second zero, any sub-second) is midnight of
///   the following day;
/// - `sec == 60` carries to `+1` minute (leap-second tolerance);
/// - a `mday` that exceeds the month's actual length carries into the
///   next month (`Feb 30` is `Mar 1` or `Mar 2`).
fn validated_naive_datetime(
    year: i32,
    mon: u32,
    day: u32,
    hour: u32,
    min: u32,
    sec: u32,
    nsec: u32,
) -> Result<NaiveDateTime> {
    let range = |field: &str| MonorubyErr::argumenterr(format!("{field} out of range"));
    if !(1..=12).contains(&mon) {
        return Err(range("mon"));
    }
    if !(1..=31).contains(&day) {
        return Err(range("mday"));
    }
    if hour > 24 {
        return Err(range("hour"));
    }
    let midnight = hour == 24;
    if min > if midnight { 0 } else { 59 } {
        return Err(range("min"));
    }
    if sec > if midnight { 0 } else { 60 } {
        return Err(range("sec"));
    }
    if nsec >= 1_000_000_000 {
        return Err(range("subsecx"));
    }
    let hour = if midnight { 0 } else { hour };
    // `sec == 60` builds with sec=0 and then adds one minute, matching
    // CRuby's leap-second normalisation. Carrying past midnight cascades
    // through `chrono::Duration` so day/month/year roll over correctly.
    let (sec_real, leap_carry) = if sec == 60 { (0, true) } else { (sec, false) };
    let date = match NaiveDate::from_ymd_opt(year, mon, day) {
        Some(d) => d,
        None => {
            // Day exceeds days-in-month; carry the excess into the next
            // month.
            let dim = days_in_month(year, mon);
            if day <= dim {
                // shouldn't happen — `from_ymd_opt` only fails for invalid combos.
                return Err(MonorubyErr::argumenterr("argument out of range"));
            }
            let excess = day - dim;
            let (next_year, next_mon) = if mon == 12 {
                (year + 1, 1)
            } else {
                (year, mon + 1)
            };
            NaiveDate::from_ymd_opt(next_year, next_mon, excess)
                .ok_or_else(|| MonorubyErr::argumenterr("argument out of range"))?
        }
    };
    let time = NaiveTime::from_hms_nano_opt(hour, min, sec_real, nsec)
        .ok_or_else(|| MonorubyErr::argumenterr("argument out of range"))?;
    let mut dt = NaiveDateTime::new(date, time);
    if leap_carry {
        dt = dt
            .checked_add_signed(Duration::minutes(1))
            .ok_or_else(|| MonorubyErr::argumenterr("argument out of range"))?;
    }
    if midnight {
        dt = dt
            .checked_add_signed(Duration::days(1))
            .ok_or_else(|| MonorubyErr::argumenterr("argument out of range"))?;
    }
    Ok(dt)
}

fn days_in_month(year: i32, month: u32) -> u32 {
    match month {
        1 | 3 | 5 | 7 | 8 | 10 | 12 => 31,
        4 | 6 | 9 | 11 => 30,
        2 => {
            let leap = (year % 4 == 0 && year % 100 != 0) || year % 400 == 0;
            if leap { 29 } else { 28 }
        }
        _ => 0,
    }
}

/// Coerce a `Time.gm` / `Time.local` numeric argument to `i64`.
/// Accepts Integer / Float / `to_int`-respondent objects (delegated
/// to `coerce_to_int_i64`) as well as numeric Strings — CRuby parses
/// `"2000"` / `"08"` as base-10 integers here. Surrounding whitespace
/// is stripped (matching `String#to_i`).
fn time_arg_to_i64(vm: &mut Executor, globals: &mut Globals, v: Value) -> Result<i64> {
    if let Some(s) = v.is_str() {
        let trimmed = s.trim();
        return trimmed.parse::<i64>().map_err(|_| {
            MonorubyErr::argumenterr(format!("argument out of range: {:?}", trimmed))
        });
    }
    v.coerce_to_int_i64(vm, globals)
}

/// Coerce the `mon` argument to an `i64` month number. Same rules as
/// `time_arg_to_i64` plus a short-name lookup: `"jan"`/`"Jan"` → 1,
/// `"dec"` → 12, etc. Names that don't match still fall through to the
/// numeric parse so `"12"` works.
fn time_month_to_i64(vm: &mut Executor, globals: &mut Globals, v: Value) -> Result<i64> {
    let parse_str = |s: &str| -> Result<i64> {
        let trimmed = s.trim();
        if let Some(n) = month_name_to_num(trimmed) {
            return Ok(n);
        }
        trimmed
            .parse::<i64>()
            .map_err(|_| MonorubyErr::argumenterr(format!("invalid value for Integer(): {:?}", s)))
    };
    if let Some(s) = v.is_str() {
        return parse_str(s);
    }
    // A non-numeric object that responds to `#to_str` is coerced to a
    // String first (CRuby allows a month name via `#to_str`).
    if !v.is_integer()
        && let Some(r) = crate::coerce::check_funcall(vm, globals, v, IdentId::TO_STR)?
    {
        if let Some(s) = r.is_str() {
            return parse_str(s);
        }
    }
    v.coerce_to_int_i64(vm, globals)
}

/// The exact fractional part of a numeric argument, as
/// `(numerator, denominator)` in `[0, 1)`.
///
/// Only a `Float` or a `Rational` can carry one the nanoseconds beside
/// it cannot state; everything else (an Integer, a String, an object
/// coerced through `#to_int`) is answered exactly by them already, and
/// gets `None` so no ivar is stored.
fn arg_exact_fraction(v: Value) -> Option<(num::BigInt, num::BigInt)> {
    use num::Integer;
    let (num, den) = if let Some(r) = v.try_rational() {
        (r.num().to_bigint(), r.den().to_bigint())
    } else if let Some(f) = v.try_float() {
        let q = num::BigRational::from_float(f)?;
        (q.numer().clone(), q.denom().clone())
    } else {
        return None;
    };
    Some(num.mod_floor(&den)).map(|frac| (frac, den))
}

/// Coerce the `sec` argument to `(integer_seconds, fractional_nsec)`.
/// `Float` / `Rational` cascade their fractional part into nanoseconds
/// that propagate to the caller, matching CRuby's
/// `Time.gm(2000, 1, 1, 0, 0, 1.75)` → `sec=1, usec=750_000` (and
/// the analogous nsec case for high-precision Rationals like
/// `"25.0123456789".to_r`).
fn time_sec_to_i64_nsec(vm: &mut Executor, globals: &mut Globals, v: Value) -> Result<(i64, u32)> {
    if let Some(f) = v.try_float() {
        let secs = f.trunc() as i64;
        let frac = f - f.trunc();
        let nsec = (frac * 1_000_000_000.0).round() as i64;
        return Ok((secs, nsec.clamp(0, 999_999_999) as u32));
    }
    if let Some(r) = v.try_rational() {
        return Ok(rational_split_sec_nsec(r));
    }
    if let Some(s) = v.is_str() {
        let trimmed = s.trim();
        return Ok((
            trimmed.parse::<i64>().map_err(|_| {
                MonorubyErr::argumenterr(format!("argument out of range: {:?}", trimmed))
            })?,
            0,
        ));
    }
    Ok((v.coerce_to_int_i64(vm, globals)?, 0))
}

/// Split a `Rational` into `(integer_part, fractional_nanoseconds)`
/// using BigInt arithmetic so values like `"25.0123456789".to_r`
/// survive full nine-digit precision (Float intermediate would
/// truncate at ~16 significant digits).
fn rational_split_sec_nsec(r: &RationalInner) -> (i64, u32) {
    use num::Integer;
    let num = r.num().to_bigint();
    let den = r.den().to_bigint();
    let (sec_big, rem) = num.div_mod_floor(&den);
    let secs = sec_big.to_i64().unwrap_or(0);
    let nsec_big = (&rem * num::BigInt::from(1_000_000_000i64)) / &den;
    let nsec = nsec_big.to_i64().unwrap_or(0).clamp(0, 999_999_999) as u32;
    (secs, nsec)
}

/// TypeError raised by [`num_exact_rational`] when a value cannot be
/// converted to an exact number, matching CRuby's message.
fn exact_number_err(globals: &Globals, v: Value) -> MonorubyErr {
    // Use the real class (skipping any singleton class a mock/`should_receive`
    // object carries), matching CRuby's `rb_obj_classname`.
    MonorubyErr::typeerr(format!(
        "can't convert {} into an exact number",
        v.get_real_class_name(&globals.store)
    ))
    .quoting(&globals.store, v)
}

/// CRuby `num_exact`: coerce `v` to an exact number and return its
/// `(numerator, denominator)` as BigInts (denominator > 0). Integer and
/// Rational pass through directly; String and nil raise TypeError.
/// Anything else must respond to `#to_r` — and, per CRuby, also to
/// `#to_int` — in which case `#to_r`'s (Integer/Rational) result is used;
/// otherwise `#to_int` alone is accepted. A value satisfying none of these
/// raises `TypeError: can't convert X into an exact number`. This is the
/// shared coercion behind `Time.at` and `Time#+` / `Time#-`, so an object
/// that only knows how to become a `Rational` (e.g. `Float`) still keeps
/// full sub-microsecond precision.
fn num_exact_rational(
    vm: &mut Executor,
    globals: &mut Globals,
    v: Value,
) -> Result<(num::BigInt, num::BigInt)> {
    use num::BigInt;
    fn int_ratio(v: Value) -> Option<(BigInt, BigInt)> {
        match v.unpack() {
            RV::Fixnum(n) => Some((BigInt::from(n), BigInt::from(1))),
            RV::BigInt(n) => Some((n.clone(), BigInt::from(1))),
            _ => None,
        }
    }
    match v.unpack() {
        RV::Fixnum(n) => return Ok((BigInt::from(n), BigInt::from(1))),
        RV::BigInt(n) => return Ok((n.clone(), BigInt::from(1))),
        RV::Rational(r) => return Ok((r.num().to_bigint(), r.den().to_bigint())),
        _ => {}
    }
    // String / nil are never coerced (even a numeric-looking string).
    if v.is_str().is_some() || v.is_nil() {
        return Err(exact_number_err(globals, v));
    }
    let to_r = IdentId::get_id("to_r");
    let to_int = IdentId::get_id("to_int");
    // `to_r` through `rb_check_funcall`, then `rb_check_to_int`.
    if let Some(r) = crate::coerce::check_funcall(vm, globals, v, to_r)? {
        // `#to_r` alone is not enough — CRuby also requires `#to_int`.
        if globals.check_method(v, to_int).is_none() {
            return Err(exact_number_err(globals, v));
        }
        if let RV::Rational(rr) = r.unpack() {
            return Ok((rr.num().to_bigint(), rr.den().to_bigint()));
        }
        if let Some(x) = int_ratio(r) {
            return Ok(x);
        }
        return Err(exact_number_err(globals, v));
    }
    if let Some(x) = v.check_to_int(vm, globals)?.and_then(int_ratio) {
        return Ok(x);
    }
    Err(exact_number_err(globals, v))
}

/// Coerce a `usec` argument (microseconds) to nanoseconds for the
/// internal `NaiveTime` representation. Float / Rational fractions
/// extend below the microsecond boundary — `Time.gm(.., 1.75)` for
/// the usec slot stores `1_750` ns.
fn time_usec_to_nsec(vm: &mut Executor, globals: &mut Globals, v: Value) -> Result<Option<u32>> {
    if let Some(f) = v.try_float() {
        let nsec = (f * 1_000.0).round() as i64;
        return Ok(u32::try_from(nsec).ok());
    }
    if let Some(r) = v.try_rational() {
        use num::Integer;
        let num = r.num().to_bigint() * num::BigInt::from(1_000i64);
        let den = r.den().to_bigint();
        let val = num.div_floor(&den).to_i64().unwrap_or(-1);
        return Ok(u32::try_from(val).ok());
    }
    let i = time_arg_to_i64(vm, globals, v)?;
    Ok(u32::try_from(i.saturating_mul(1_000)).ok())
}

fn month_name_to_num(s: &str) -> Option<i64> {
    const NAMES: [&str; 12] = [
        "jan", "feb", "mar", "apr", "may", "jun", "jul", "aug", "sep", "oct", "nov", "dec",
    ];
    if s.len() != 3 {
        return None;
    }
    let lower = s.to_ascii_lowercase();
    NAMES
        .iter()
        .position(|n| *n == lower.as_str())
        .map(|i| (i + 1) as i64)
}

fn generate_time<Tz: TimeZone>(
    vm: &mut Executor,
    globals: &mut Globals,
    tz: Tz,
    args: &[Option<Value>; 10],
) -> Result<(DateTime<Tz>, Cycles, num::BigInt, num::BigInt)> {
    let (naive, cycles, fnum, fden) = from_args(vm, globals, args)?
        .ok_or_else(|| MonorubyErr::argumenterr("argument out of range"))?;
    let dt = match naive.and_local_timezone(tz) {
        LocalResult::Single(t) => t,
        _ => return Err(MonorubyErr::argumenterr("argument out of range")),
    };
    Ok((dt, cycles, fnum, fden))
}

///
/// ### Time#gmt?
/// - gmt? -> bool
/// - utc? -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Time/i/gmt=3f.html]
#[monoruby_builtin]
fn gmt_(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    let b = lfp.self_val().as_time().is_utc();
    Ok(Value::bool(b))
}

///
/// ### Time#gmtime
/// - gmt -> self
/// - utc -> self
///
/// A frozen time that's already UTC is a no-op (CRuby short-circuits
/// before the frozen check); a frozen time in a non-UTC zone raises
/// `FrozenError`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Time/i/gmtime.html]
#[monoruby_builtin]
fn gmtime(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    let mut self_val = lfp.self_val();
    if self_val.as_time().is_utc() {
        return Ok(self_val);
    }
    self_val.ensure_not_frozen(&globals.store)?;
    self_val.as_time_mut().utc();
    Ok(self_val)
}

///
/// ### Time#localtime
/// - localtime -> self
/// - localtime(utc_offset) -> self
///
/// Without an argument, converts a UTC time to the system's local
/// zone (no-op for already-local). With an argument, shifts to a
/// fixed offset — accepts the same shapes as `Time.new`'s
/// `utc_offset` slot (Integer / Float / Rational seconds, or
/// `"+HH:MM"` / `"+HH:MM:SS"` String).
///
/// `Time#localtime` on a frozen time that's already in the requested
/// zone is a no-op; otherwise it raises `FrozenError`, matching CRuby.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Time/i/localtime.html]
#[monoruby_builtin]
fn localtime(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0_: Option<Value>,
) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    let mut self_val = lfp.self_val();
    if let Some(arg0) = arg0_.filter(|v| !v.is_nil()) {
        // A timezone object (`#utc_to_local`) re-zones the receiver in
        // place and becomes its `#zone`.
        let (utc_dt, cycles) = self_val.as_time().instant();
        if let Some(fixed) = utc_to_local_fixed(vm, globals, utc_dt, cycles, arg0)? {
            self_val.ensure_not_frozen(&globals.store)?;
            *self_val.as_time_mut() = TimeInner::Local(
                utc_dt.with_timezone(&fixed),
                Zone::Fixed { exact: None },
                cycles,
            );
            globals
                .store
                .set_ivar(self_val, IdentId::get_id(ZONE_IVAR), arg0)?;
            return Ok(self_val);
        }
        let (target, exact) = parse_utc_offset(vm, globals, arg0)?;
        if offset_arg_is_utc(arg0) {
            if self_val.as_time().is_utc() {
                return Ok(self_val);
            }
            self_val.ensure_not_frozen(&globals.store)?;
            *self_val.as_time_mut() = TimeInner::Utc(utc_dt, cycles);
            return Ok(self_val);
        }
        // No short-circuit for an offset the receiver already has: CRuby
        // always re-zones to a fixed offset (`time_set_utc_offset`, which
        // checks frozenness first), so a system-zone time whose offset
        // happens to match loses its zone name (`#zone` becomes nil).
        self_val.ensure_not_frozen(&globals.store)?;
        self_val.as_time_mut().shift_to_offset(target, exact);
        settle_exact_offset(globals, self_val);
        return Ok(self_val);
    }
    // No argument: the *system* zone. Already there → no-op; a UTC or
    // fixed-offset receiver is re-zoned, and loses any zone object or
    // dumped zone name it was carrying.
    if matches!(
        self_val.as_time(),
        TimeInner::Local(_, Zone::System { .. }, ..)
    ) {
        return Ok(self_val);
    }
    self_val.ensure_not_frozen(&globals.store)?;
    self_val.as_time_mut().local();
    if globals
        .store
        .get_ivar(self_val, IdentId::get_id(ZONE_IVAR))
        .is_some()
    {
        globals
            .store
            .set_ivar(self_val, IdentId::get_id(ZONE_IVAR), Value::nil())?;
    }
    Ok(self_val)
}

/// The text of `Time#inspect`, which is also how a message that shows a
/// Time spells it (`can't modify frozen Time: …`).
pub(crate) fn time_inspect(store: &Store, time: &RValue) -> String {
    let t = time.as_time();
    if !t.is_initialized() {
        // `Time#inspect` raises; this is for what shows an object of any
        // class.
        return format!(
            "#<{}:0x{:016x} uninitialized>",
            store.get_class_name(time.real_class(store).id()),
            time.id()
        );
    }
    // Unlike `to_s`, `inspect` shows the sub-second part: as digits
    // with trailing zeros trimmed (`.123456`, `.1`, `.123456789`) when
    // it is a whole number of nanoseconds, and otherwise — CRuby does
    // this too — as the exact fraction, set off by spaces rather than a
    // decimal point: `00:00:00 1/3 +0000`.
    let nsec = t.nanosecond();
    let exact = time
        .get_ivar(store, IdentId::get_id(SUBSEC_IVAR))
        .filter(|v| v.try_rational().is_some());
    let frac = match exact {
        Some(v) => format!(" {}", v.to_s(store)),
        None if nsec == 0 => String::new(),
        None => format!(".{}", format!("{:09}", nsec).trim_end_matches('0')),
    };
    match t {
        TimeInner::Local(dt, ..) => {
            format!(
                "{}{} {}",
                format_args!("{}-{}", year_digits(t.year()), dt.format("%m-%d %H:%M:%S")),
                frac,
                offset_hhmm(t.shown_offset(), true)
            )
        }
        TimeInner::Utc(dt, ..) => format!(
            "{}-{}{} UTC",
            year_digits(t.year()),
            dt.format("%m-%d %H:%M:%S"),
            frac
        ),
    }
}

///
/// ### Time#inspect
/// - inspect -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/Time/i/inspect.html]
#[monoruby_builtin]
fn inspect(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    let body = time_inspect(&globals.store, lfp.self_val().rvalue());
    let mut v = Value::string(body);
    // CRuby returns `Time#inspect` as a US-ASCII string.
    v.as_rstring_inner_mut()
        .set_encoding(crate::value::Encoding::UsAscii);
    Ok(v)
}

///
/// ### Time#strftime
/// - strftime(format) -> String
///
/// Preprocesses the format string in-house for Ruby-specific
/// directives that chrono can't or won't reproduce
/// (`%::z`, `%-z`, `%v`, `%^b`, `%12N`, fixed-offset `%Z`, etc.),
/// then hands the residual format to chrono.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Time/i/strftime.html]
#[monoruby_builtin]
fn strftime(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    let fmt_str = arg0.coerce_to_str(vm, globals)?;
    let self_val = lfp.self_val();
    let inner = self_val.as_time().clone();
    // `%Z` on a timezone-object time uses the zone's `#abbr(self)`.
    let zone_abbr = if let Some(zone) = globals.store.get_ivar(self_val, IdentId::get_id(ZONE_IVAR))
        && globals
            .check_method(zone, IdentId::get_id("abbr"))
            .is_some()
    {
        vm.invoke_method_inner(
            globals,
            IdentId::get_id("abbr"),
            zone,
            &[self_val],
            None,
            None,
        )?
        .is_str()
        .map(|s| s.to_string())
    } else {
        // Otherwise the time's own zone, which a plain offset does not
        // have — `%Z` is empty there, as CRuby leaves it.
        time_zone_abbr(&inner)
    };
    let subsec = exact_subsec_parts(globals, self_val);
    let pre = preprocess_strftime(&inner, &fmt_str, zone_abbr.as_deref(), &subsec)?;
    use std::fmt::Write;
    let s = match &inner {
        TimeInner::Local(t, ..) => {
            let mut result = String::new();
            let _ = write!(result, "{}", t.format(&pre));
            result
        }
        TimeInner::Utc(t, ..) => {
            let mut result = String::new();
            let _ = write!(result, "{}", t.format(&pre));
            result
        }
    };
    // CRuby gives the result the format string's encoding.
    Ok(if arg0.is_str().is_some() {
        Value::string_from_str_with_encoding_of(&s, arg0)
    } else {
        Value::string(s)
    })
}

/// Walks the format string and renders every directive CRuby knows,
/// leaving only literal text (with each `%` doubled) for chrono to
/// copy out.
///
/// The grammar is CRuby's: `%`, then any number of the flags `-` `_`
/// `0` `^` `#`, then an optional width, then any number of `:` (only
/// `%z` reads them, and the count wraps at four), then an optional
/// `E` / `O` locale modifier, then the conversion. `%z`, `%L` and
/// `%N` read the width themselves; everything else goes through
/// [`directive_core`] and [`pad_core`]. A directive nobody owns is
/// printed as written, and a `%` with nothing but flags after it is
/// an `ArgumentError`, both as CRuby does.
fn preprocess_strftime(
    inner: &TimeInner,
    fmt: &str,
    zone_abbr: Option<&str>,
    subsec: &(num::BigInt, num::BigInt),
) -> Result<String> {
    let mut out = String::new();
    let bytes = fmt.as_bytes();
    let mut i = 0;
    while i < bytes.len() {
        if bytes[i] != b'%' {
            // Copy the literal run up to the next '%' verbatim. Pushing
            // raw bytes as `char` would re-encode each byte of a multibyte
            // UTF-8 sequence, double-encoding non-ASCII literals; `%` is
            // ASCII so the slice stays on char boundaries.
            let start = i;
            while i < bytes.len() && bytes[i] != b'%' {
                i += 1;
            }
            out.push_str(&fmt[start..i]);
            continue;
        }
        // Parse the directive: optional flag chars `-`, `_`, `0`, `^`, `#`,
        // optional width digits, optional repeating `:` (for %z), and the
        // conversion letter.
        let mut j = i + 1;
        let mut flag_minus = false;
        let mut flag_caret = false;
        let mut flag_hash = false;
        // `_` and `0` both name a pad character, and CRuby lets the
        // later one win: `%_010h` pads with zeros, `%0_10h` with
        // spaces. Two booleans cannot say that, so keep the last.
        let mut pad_flag: Option<char> = None;
        let mut z_pad: Option<char> = None;
        while j < bytes.len() {
            match bytes[j] {
                b'-' => {
                    flag_minus = true;
                    // For `%z`, `-` both selects the unknown-offset
                    // form *and* joins the pad chain as a zero — so
                    // `%_-z` is `+0300` where `%-_z` is `" +300"`.
                    z_pad = Some('0');
                }
                b'_' => {
                    pad_flag = Some(' ');
                    z_pad = Some(' ');
                }
                b'0' => {
                    pad_flag = Some('0');
                    z_pad = Some('0');
                }
                b'^' => flag_caret = true,
                b'#' => flag_hash = true,
                _ => break,
            }
            j += 1;
        }
        let width_start = j;
        while j < bytes.len() && bytes[j].is_ascii_digit() {
            j += 1;
        }
        let width: Option<usize> = if j > width_start {
            std::str::from_utf8(&bytes[width_start..j])
                .ok()
                .and_then(|s| s.parse().ok())
        } else {
            None
        };
        let mut raw_colons = 0usize;
        while j < bytes.len() && bytes[j] == b':' {
            raw_colons += 1;
            j += 1;
        }
        // CRuby keeps the colon count in a two-bit field, so it wraps:
        // `%::::b` is `%b` and `%:::::z` is `%:z`. The one thing the
        // wrap does not restore is `%z` itself — a `%z` that wrapped
        // back to zero prints as written instead of as an offset.
        let colons = raw_colons % 4;
        let colons_wrapped = raw_colons > 0 && colons == 0;
        // POSIX's locale modifiers. CRuby accepts them for the
        // conversions the C library does and prints the rest as
        // written; either way it has no alternative calendars, so an
        // accepted modifier is simply dropped.
        let modifier = match bytes.get(j) {
            Some(&m @ (b'E' | b'O')) => {
                j += 1;
                Some(m)
            }
            _ => None,
        };
        if j >= bytes.len() {
            // A directive that runs off the end of the string. CRuby
            // takes `%:` and friends as literal text, but a `%` with
            // nothing but flags and a width after it is an error —
            // `"%"`, `"%-"` and `"%12"` all raise, naming the whole
            // format string.
            if raw_colons == 0 && modifier.is_none() {
                return Err(MonorubyErr::argumenterr(format!("invalid format: {fmt}")));
            }
            out.push('%');
            out.push_str(&fmt[i..]);
            break;
        }
        // The conversion is a *character*, and a multibyte one is
        // never a directive monoruby knows — CRuby prints `"%\u{65e5}"`
        // as written. Reading it as a char keeps the slicing below on
        // UTF-8 boundaries; `\0` stands in for "no directive matches".
        let conv_start = j;
        let conv_char = fmt[conv_start..].chars().next().unwrap();
        let conv = if conv_char.is_ascii() {
            conv_char as u8
        } else {
            b'\0'
        };
        let directive_end = conv_start + conv_char.len_utf8();

        // The conversions a modifier may carry, per POSIX and per what
        // CRuby's own strftime accepts.
        let modifier_ok = match modifier {
            None => true,
            Some(b'E') => matches!(conv, b'Y' | b'y' | b'C' | b'c' | b'x' | b'X'),
            _ => matches!(
                conv,
                b'm' | b'd'
                    | b'H'
                    | b'M'
                    | b'S'
                    | b'y'
                    | b'e'
                    | b'k'
                    | b'l'
                    | b'I'
                    | b'V'
                    | b'U'
                    | b'W'
                    | b'u'
                    | b'w'
            ),
        };

        // Everything monoruby can render itself is rendered here, with
        // CRuby's padding and casing. Only `%z`, `%L` and `%N` — whose
        // width means something else — keep their own arms below, and
        // a conversion nobody owns is printed as written.
        if colons == 0
            && modifier_ok
            && conv != b'z'
            && conv != b'L'
            && conv != b'N'
            && let Some((core, kind)) = directive_core(inner, conv, zone_abbr)
        {
            // What this builds is still a *format* string — chrono
            // renders it afterwards — so a `%` in the text has to be
            // doubled or chrono reads it as a directive of its own.
            // `%%` with a width is the case that needs it.
            let text = pad_core(
                &core, kind, width, flag_minus, pad_flag, flag_caret, flag_hash,
            );
            out.push_str(&text.replace('%', "%%"));
            i = directive_end;
            continue;
        }

        // The three whose width is not a padding width.
        match (conv, colons) {
            (b'z', _) if !colons_wrapped && modifier_ok => {
                let txt = format_offset(inner, colons, flag_minus, z_pad == Some(' '), width);
                out.push_str(&txt);
                i = directive_end;
                continue;
            }
            (b'N', 0) if modifier_ok => {
                let w = width.unwrap_or(9);
                out.push_str(&format_subsec_exact(&subsec.0, &subsec.1, w));
                i = directive_end;
                continue;
            }
            (b'L', 0) if modifier_ok => {
                // `%L` is `%N` with a default width of 3: fractional
                // *digits*, truncated or right-extended to the width
                // rather than right-aligned in it. `%9L` is the whole
                // nanoseconds and `%02L` the first two.
                out.push_str(&format_subsec_exact(
                    &subsec.0,
                    &subsec.1,
                    width.unwrap_or(3),
                ));
                i = directive_end;
                continue;
            }
            _ => {}
        }
        // Nothing owns this directive. CRuby prints everything up to
        // the conversion character as literal text and then *resumes
        // parsing at that character*: `"%:%d"` is `"%:"` followed by
        // the day, not the four characters written. Re-doubling the `%`
        // keeps chrono from expanding what we just made literal.
        out.push('%');
        out.push_str(&fmt[i..conv_start]);
        i = conv_start;
    }
    Ok(out)
}

// CRuby's `strftime` pads and cases every directive by the same rules,
// and monoruby only ever applied them to `%z`: everything else was
// handed to chrono with the flags still attached, and chrono does not
// know that syntax — `%04m` and `%10h` came back *empty*, and `%^_5h`
// came back unpadded. These are those rules.

/// How a directive's text is padded when a flag or a width asks for it.
#[derive(Clone, Copy)]
enum PadKind {
    /// Digits, right-aligned in `width` with `pad`. `%m` and friends are
    /// `(2, '0')`; `%e` / `%k` / `%l` are `(2, ' ')`; `%s` is `(0, '0')`,
    /// which is to say never padded unless asked.
    Num { width: usize, pad: char },
    /// A literal that no flag re-cases: `%n`, `%t`, `%%`, and the
    /// compound expansions. Never padded unless asked, with a space.
    Text,
    /// A name, which `^` and `#` may re-case. `#` upcases one that has
    /// any lowercase in it and downcases one that has none, so `%#A` is
    /// `SATURDAY` while `%#p` is `am`.
    Name,
    /// One of the compound expansions (`%c`, `%D`, `%F`, …). Padded
    /// like text, but `-` does not turn the padding off the way it does
    /// for a name: `%-13X` is still `"     04:05:06"`.
    Compound,
}

/// The unpadded text of `conv` for this time, and how it pads — `None`
/// for a conversion that is not one of CRuby's, which the caller then
/// prints as written.
fn directive_core(
    inner: &TimeInner,
    conv: u8,
    zone_abbr: Option<&str>,
) -> Option<(String, PadKind)> {
    use PadKind::{Compound, Name, Num, Text};
    // The civil fields, from whichever half of the enum holds them.
    macro_rules! f {
        ($m:ident) => {
            match inner {
                TimeInner::Local(t, ..) => t.$m(),
                TimeInner::Utc(t, ..) => t.$m(),
            }
        };
    }
    // A name chrono already knows how to spell.
    let name = |spec: &str| -> String {
        match inner {
            TimeInner::Local(t, ..) => t.format(spec).to_string(),
            TimeInner::Utc(t, ..) => t.format(spec).to_string(),
        }
    };
    let num = |v: i64, width: usize, pad: char| Some((v.to_string(), Num { width, pad }));
    // `%Y` as the compounds that embed it spell it: four digits, and
    // the sign on top of them rather than inside them. chrono writes a
    // five-digit year as `+10000`, where CRuby — and `%Y` itself —
    // write `10000`, so the compounds cannot go through chrono for it.
    let year4 = || {
        let y = inner.year();
        if y < 0 {
            format!("-{:04}", -y)
        } else {
            format!("{y:04}")
        }
    };
    // `%Y`'s own default width, which is the same thing said as a field
    // width: four for a year that needs no sign, five for one that does.
    let year_width = |y: i64| if y < 0 { 5 } else { 4 };
    let hour = f!(hour) as i64;
    Some(match conv {
        b'Y' => {
            let y = inner.year();
            return num(y, year_width(y), '0');
        }
        // The century and the year within it are floor-divided, so a
        // year of -1 is century -1, year 99 — not century 0, year -1.
        b'C' => return num(inner.year().div_euclid(100), 2, '0'),
        b'y' => return num(inner.year().rem_euclid(100), 2, '0'),
        b'm' => return num(f!(month) as i64, 2, '0'),
        b'd' => return num(f!(day) as i64, 2, '0'),
        b'e' => return num(f!(day) as i64, 2, ' '),
        b'j' => return num(f!(ordinal) as i64, 3, '0'),
        b'H' => return num(hour, 2, '0'),
        b'k' => return num(hour, 2, ' '),
        b'I' => return num(if hour % 12 == 0 { 12 } else { hour % 12 }, 2, '0'),
        b'l' => return num(if hour % 12 == 0 { 12 } else { hour % 12 }, 2, ' '),
        b'M' => return num(f!(minute) as i64, 2, '0'),
        b'S' => return num(f!(second) as i64, 2, '0'),
        b's' => return num(inner.timestamp(), 0, '0'),
        b'A' | b'a' | b'B' | b'b' | b'h' | b'p' | b'P' => {
            // `%h` is CRuby's synonym for `%b`, which chrono does not take.
            let spec = if conv == b'h' {
                "%b"
            } else {
                &format!("%{}", conv as char)
            };
            (name(spec), Name)
        }
        b'Z' => (
            match zone_abbr {
                Some(a) => a.to_string(),
                None => match inner {
                    TimeInner::Utc(..) => "UTC".to_string(),
                    TimeInner::Local(_, ..) => String::new(),
                },
            },
            Name,
        ),
        b'u' => return num(f!(weekday).number_from_monday() as i64, 1, '0'),
        b'w' => return num(f!(weekday).num_days_from_sunday() as i64, 1, '0'),
        b'V' => return num(f!(iso_week).week() as i64, 2, '0'),
        b'G' => {
            let y = inner.iso_year();
            return num(y, year_width(y), '0');
        }
        b'g' => return num(inner.iso_year().rem_euclid(100), 2, '0'),
        // Weeks counted from the year's first Sunday (`%U`) or first
        // Monday (`%W`); the days before it are week 0.
        b'U' | b'W' => {
            let yday0 = f!(ordinal) as i64 - 1;
            let from_sunday = f!(weekday).num_days_from_sunday() as i64;
            let wday = if conv == b'U' {
                from_sunday
            } else {
                (from_sunday + 6) % 7
            };
            return num((yday0 + 7 - wday) / 7, 2, '0');
        }
        // The compound conversions. CRuby pads the whole expansion, so
        // as far as the padding is concerned they are text.
        b'D' | b'x' => (name("%m/%d/%y"), Compound),
        b'F' => (format!("{}-{}", year4(), name("%m-%d")), Compound),
        b'T' | b'X' => (name("%H:%M:%S"), Compound),
        b'R' => (name("%H:%M"), Compound),
        b'r' => (name("%I:%M:%S %p"), Compound),
        b'c' => (
            format!("{} {}", name("%a %b %e %H:%M:%S"), year4()),
            Compound,
        ),
        // VMS date: ` D-MMM-YYYY` with the month abbreviation upcased.
        // Its year is four wide counting the sign, unlike `%F`'s and
        // `%c`'s: CRuby writes year -62 as `-062` here and `-0062`
        // there.
        b'v' => (
            format!(
                "{:>2}-{}-{:04}",
                f!(day),
                MONTH_UPPER_ABBR[(f!(month) as usize - 1).min(11)],
                inner.year()
            ),
            Compound,
        ),
        b'n' => ("\n".to_string(), Text),
        b't' => ("\t".to_string(), Text),
        b'%' => ("%".to_string(), Text),
        _ => return None,
    })
}

/// Apply CRuby's flags and width to a directive's text.
///
/// `-` drops the padding outright (except on a compound), `_` pads with
/// spaces and `0` with zeros — each overriding the conversion's own
/// default — `^` upcases, and `#` flips a name's case. The width given
/// in the directive replaces the conversion's default width; without
/// one, a name or literal is not padded at all while a number still
/// reaches its own.
fn pad_core(
    core: &str,
    kind: PadKind,
    width: Option<usize>,
    flag_minus: bool,
    pad_flag: Option<char>,
    flag_caret: bool,
    flag_hash: bool,
) -> String {
    let nameish = matches!(kind, PadKind::Name);
    // On a name `#` wins over `^` whichever order they came in:
    // `%^#p` and `%#^p` are both `pm`. On a compound it is `^` that
    // applies and `#` that is ignored.
    let mut text = if flag_hash && nameish {
        if core.chars().any(|c| c.is_lowercase()) {
            core.to_uppercase()
        } else {
            core.to_lowercase()
        }
    } else if flag_caret {
        core.to_uppercase()
    } else {
        core.to_string()
    };
    // An empty field — `%Z` on a plain offset — stays empty rather than
    // becoming a run of padding.
    if text.is_empty() || (flag_minus && !matches!(kind, PadKind::Compound)) {
        return text;
    }
    let (default_width, default_pad) = match kind {
        PadKind::Num { width, pad } => (width, pad),
        _ => (0, ' '),
    };
    let pad = pad_flag.unwrap_or(default_pad);
    let target = width.unwrap_or(default_width);
    // A negative number keeps its sign in front of the padding when the
    // padding is zeros, the way C's `%0*d` does.
    let (sign, digits) = match text.strip_prefix('-') {
        Some(rest) if matches!(kind, PadKind::Num { .. }) && pad == '0' => ("-", rest.to_string()),
        _ => ("", std::mem::take(&mut text)),
    };
    let have = sign.chars().count() + digits.chars().count();
    if have >= target {
        return format!("{sign}{digits}");
    }
    let fill: String = std::iter::repeat(pad).take(target - have).collect();
    format!("{sign}{fill}{digits}")
}

/// The `+hhmm` offset `Time#to_s` prints, truncated toward zero as
/// CRuby's `%z` is (chrono's `%z` rounds a local-mean-time offset
/// such as Tokyo's `+09:18:59` up to `+0919`). With `secs`, a
/// non-zero seconds part is appended — `Time#inspect`'s `+091859`.
fn offset_hhmm(total_secs: i32, secs: bool) -> String {
    let sign = if total_secs < 0 { '-' } else { '+' };
    let abs = total_secs.unsigned_abs();
    let (h, m, s) = (abs / 3600, (abs / 60) % 60, abs % 60);
    if secs && s != 0 {
        format!("{sign}{h:02}{m:02}{s:02}")
    } else {
        format!("{sign}{h:02}{m:02}")
    }
}

/// Format a `%z` family directive. `colons` is the number of `:` in
/// the directive (0 to 3; `3` is "as many as the offset needs"). A
/// UTC-mode time with the `-` flag emits CRuby's RFC 3339 `-0000` /
/// `-00:00` / `-00:00:00` "unknown offset" form.
fn format_offset(
    inner: &TimeInner,
    colons: usize,
    flag_minus: bool,
    space_pad: bool,
    width: Option<usize>,
) -> String {
    // Total offset in seconds (signed).
    let total_secs = inner.shown_offset() as i64;
    // CRuby's `%-z` rule: a UTC-mode time emits the "unknown offset"
    // form `-0000` / `-00:00` / `-00:00:00`. That is `Time.utc(...)`,
    // `Time.new(.., "Z")`, `Time.new(.., "-00:00")` (CRuby makes that
    // one UTC mode too) and `Time.new(.., "+03:00").utc`. A *fixed*
    // `+00:00` offset keeps `+0000`, and every non-zero offset ignores
    // the `-` flag entirely.
    let negative_zero = flag_minus && matches!(inner, TimeInner::Utc(..));
    let (sign, abs) = if negative_zero {
        ('-', 0i64)
    } else if total_secs < 0 {
        ('-', -total_secs)
    } else {
        ('+', total_secs)
    };
    let h = abs / 3600;
    let m = (abs / 60) % 60;
    let s = abs % 60;
    // With `_` the hour loses its leading zero and the space it frees
    // moves out in front of the sign — `%_z` at +03:00 is `" +300"`,
    // not `"+ 300"`. That is C's `%+*d` against `%+0*d`, so the pad
    // char decides both the hour's own width and where the sign sits.
    let pad = if space_pad { ' ' } else { '0' };
    let hh = if pad == '0' {
        format!("{h:02}")
    } else {
        h.to_string()
    };
    // `%:::z` is "as many colons as the offset needs": the seconds go
    // only when they are non-zero, the minutes only when they or the
    // seconds are, and neither when the offset is a whole hour. The
    // second element is the natural width the directive gets when it
    // names none — `+hhmm`, `+hh:mm`, `+hh:mm:ss`, `+hh`.
    let (core, natural) = if colons == 3 && m == 0 && s == 0 {
        (format!("{sign}{hh}"), 3)
    } else {
        let colons = match colons {
            3 if s != 0 => 2,
            3 => 1,
            c => c,
        };
        match colons {
            0 => (format!("{sign}{hh}{m:02}"), 5),
            1 => (format!("{sign}{hh}:{m:02}"), 6),
            _ => (format!("{sign}{hh}:{m:02}:{s:02}"), 9),
        }
    };
    // A width narrower than the offset's own never shortens it: CRuby
    // pads `%_1z` out to `" +300"` just as `%_z` does.
    let target = width.unwrap_or(natural).max(natural);
    let have = core.chars().count();
    if have >= target {
        return core;
    }
    let fill: String = std::iter::repeat(pad).take(target - have).collect();
    if pad == '0' {
        // Zeros go between the sign and the digits.
        format!("{sign}{fill}{}", &core[1..])
    } else {
        format!("{fill}{core}")
    }
}

/// `width` digits of the fractional second `num / den`.
///
/// Past nine digits this is the only thing that can answer: the
/// nanoseconds have run out, and `%12N` of a time built from a Float
/// asks for the picoseconds the exact value still holds.
fn format_subsec_exact(num: &num::BigInt, den: &num::BigInt, width: usize) -> String {
    let scaled = (num * num::BigInt::from(10i64).pow(width as u32)) / den;
    format!("{:0w$}", scaled, w = width)
}

const MONTH_UPPER_ABBR: [&str; 12] = [
    "JAN", "FEB", "MAR", "APR", "MAY", "JUN", "JUL", "AUG", "SEP", "OCT", "NOV", "DEC",
];

///
/// ### Time#to_s
/// - to_s -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/Time/i/to_s.html]
#[monoruby_builtin]
fn to_s(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    let self_ = lfp.self_val();
    let t = self_.as_time();
    // The year is spelled here rather than by chrono, which writes a
    // five-digit one as `+10000`.
    let rest = match t {
        TimeInner::Local(dt, ..) => format!(
            "{} {}",
            dt.format("%m-%d %H:%M:%S"),
            offset_hhmm(t.shown_offset(), false)
        ),
        TimeInner::Utc(dt, ..) => dt.format("%m-%d %H:%M:%S UTC").to_string(),
    };
    let s = format!("{}-{rest}", year_digits(t.year()));
    let mut v = Value::string(s);
    // CRuby returns `Time#to_s` as a US-ASCII string (like `#inspect`).
    v.as_rstring_inner_mut()
        .set_encoding(crate::value::Encoding::UsAscii);
    Ok(v)
}

///
/// ### Time#year
/// - year -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/Time/i/year.html]
#[monoruby_builtin]
fn year(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    Ok(Value::integer(lfp.self_val().as_time().year() as _))
}

///
/// ### Time#month
/// - mon -> Integer
/// - month -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/Time/i/mon.html]
#[monoruby_builtin]
fn month(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    Ok(Value::integer(lfp.self_val().as_time().month() as _))
}

///
/// ### Time#day
/// - mday -> Integer
/// - day -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/Time/i/day.html]
#[monoruby_builtin]
fn day(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    Ok(Value::integer(lfp.self_val().as_time().day() as _))
}

///
/// ### Time#yday
/// - yday -> Integer
///
/// Returns the day of the year (1..366).
#[monoruby_builtin]
fn yday(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    let d = match lfp.self_val().as_time() {
        TimeInner::Local(t, ..) => t.ordinal(),
        TimeInner::Utc(t, ..) => t.ordinal(),
    };
    Ok(Value::integer(d as _))
}

///
/// ### Time#wday
/// - wday -> Integer
///
/// Returns the day of the week (0=Sunday .. 6=Saturday).
#[monoruby_builtin]
fn wday(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    let w = match lfp.self_val().as_time() {
        TimeInner::Local(t, ..) => t.weekday().num_days_from_sunday(),
        TimeInner::Utc(t, ..) => t.weekday().num_days_from_sunday(),
    };
    Ok(Value::integer(w as _))
}

///
/// ### Time#hour
#[monoruby_builtin]
fn hour(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    Ok(Value::integer(lfp.self_val().as_time().hour() as _))
}

///
/// ### Time#min
#[monoruby_builtin]
fn min_(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    Ok(Value::integer(lfp.self_val().as_time().minute() as _))
}

///
/// ### Time#sec
#[monoruby_builtin]
fn sec_(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    Ok(Value::integer(lfp.self_val().as_time().second() as _))
}

///
/// ### Time#usec
#[monoruby_builtin]
fn usec(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    Ok(Value::integer(
        (lfp.self_val().as_time().nanosecond() / 1_000) as _,
    ))
}

///
/// ### Time#nsec
#[monoruby_builtin]
fn nsec(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    Ok(Value::integer(lfp.self_val().as_time().nanosecond() as _))
}

///
/// ### Time#subsec
#[monoruby_builtin]
fn subsec(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    // A time carrying a sub-nanosecond value answers it exactly, as
    // CRuby does; otherwise this is the nanoseconds over a second,
    // reduced — `Time.at(0, 3).subsec` is `(3/1000000)`, not a Float.
    let self_ = lfp.self_val();
    if let Some(v) = globals.store.get_ivar(self_, IdentId::get_id(SUBSEC_IVAR))
        && v.try_rational().is_some()
    {
        return Ok(v);
    }
    let ns = self_.as_time().nanosecond();
    // A whole second's worth reduces to the Integer 0.
    if ns == 0 {
        Ok(Value::integer(0))
    } else {
        Ok(Value::rational(ns as i64, 1_000_000_000i64))
    }
}

///
/// ### Time#to_i
#[monoruby_builtin]
fn to_i(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    Ok(Value::integer(lfp.self_val().as_time().timestamp()))
}

///
/// ### Time#to_f
#[monoruby_builtin]
fn to_f(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    if let Some((num, den)) = exact_instant_small(globals, lfp.self_val())
        && let Some(f) = time_ratio_to_f64_small(num, den)
    {
        return Ok(Value::float(f));
    }
    let (num, den) = exact_instant_parts(globals, lfp.self_val());
    Ok(Value::float(time_ratio_to_f64_big(&num, &den)))
}

///
/// ### Time#to_r
///
/// - to_r -> Rational
///
/// Returns the value as a `Rational` number of seconds since the epoch,
/// including sub-second precision (nanosecond resolution).
///
/// [https://docs.ruby-lang.org/ja/latest/method/Time/i/to_r.html]
#[monoruby_builtin]
fn to_r(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    let self_ = lfp.self_val();
    let (num, den) = exact_instant_parts(globals, self_);
    Ok(Value::rational(num, den))
}

///
/// ### Time#utc_offset
#[monoruby_builtin]
fn utc_offset(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    match lfp.self_val().as_time() {
        // A fractional offset is answered as the exact Rational it was
        // given, as CRuby does; the `FixedOffset` beside it is the
        // rounded copy `%z` renders from.
        TimeInner::Local(_, Zone::Fixed { exact: Some(e) }, ..) => {
            Ok(Value::rational(e.num, e.den))
        }
        TimeInner::Local(t, ..) => Ok(Value::integer(t.offset().local_minus_utc() as _)),
        TimeInner::Utc(..) => Ok(Value::integer(0)),
    }
}

/// `t` moved by `whole` nanoseconds, or "out of Time range" when the
/// result is past the bound of `Time` ([`MAX_CYCLES`]).
fn shift_whole_nanos(t: &TimeInner, whole: i128) -> Result<TimeInner> {
    if let Some(moved) = shift_near(t, whole) {
        return Ok(moved);
    }
    let out_of_range = || MonorubyErr::argumenterr("out of Time range");
    // From the seconds since the epoch, which the cycles are part of.
    let total = (t.timestamp() as i128 * NANOS_I128 + t.nanosecond() as i128)
        .checked_add(whole)
        .ok_or_else(out_of_range)?;
    let secs = i64::try_from(total.div_euclid(NANOS_I128)).map_err(|_| out_of_range())?;
    let nsec = total.rem_euclid(NANOS_I128) as u32;
    let (moved, cycles) = utc_at(secs, nsec).ok_or_else(out_of_range)?;
    Ok(match t {
        TimeInner::Local(_, Zone::System { .. }, _) => localize(moved, cycles),
        TimeInner::Local(t, zone, _) => {
            TimeInner::Local(moved.with_timezone(t.offset()), *zone, cycles)
        }
        TimeInner::Utc(..) => TimeInner::Utc(moved, cycles),
    })
}

/// [`shift_whole_nanos`] for the times programs have: one held as it is
/// that stays so, moved by chrono's own arithmetic. `None` sends the
/// caller to the general form.
///
/// The offset is split into seconds and a nanosecond remainder rather
/// than handed to `Duration::nanoseconds`, whose `i64` runs out at about
/// 292 years — far short of where the calendar itself ends (#1656).
fn shift_near(t: &TimeInner, whole: i128) -> Option<TimeInner> {
    let secs = i64::try_from(whole.div_euclid(NANOS_I128)).ok()?;
    let nanos = whole.rem_euclid(NANOS_I128) as i64;
    let dur = Duration::try_seconds(secs)?.checked_add(&Duration::nanoseconds(nanos))?;
    let near = |secs: i64| (NEAR_SECS_START..NEAR_SECS_END).contains(&secs);
    match t {
        // A system-zone time is localized again at the new instant, so a
        // span that crosses a DST boundary lands on the right side of it
        // (CRuby's `time_add` does the same); a plain offset simply shifts.
        TimeInner::Local(t, Zone::System { .. }, 0) => {
            let moved = t.checked_add_signed(dur)?.with_timezone(&Utc);
            near(moved.timestamp()).then(|| localize(moved, 0))
        }
        TimeInner::Local(t, zone, 0) => {
            let moved = t.checked_add_signed(dur)?;
            near(moved.timestamp()).then_some(TimeInner::Local(moved, *zone, 0))
        }
        TimeInner::Utc(t, 0) => {
            let moved = t.checked_add_signed(dur)?;
            near(moved.timestamp()).then_some(TimeInner::Utc(moved, 0))
        }
        _ => None,
    }
}

/// Advance `base` by an exact number of seconds, keeping whatever
/// falls below the nanosecond the `DateTime` can hold.
///
/// The whole nanoseconds still go through `TimeInner`'s own arithmetic,
/// which is what re-localizes a system-zone time across a DST boundary;
/// only the remainder is handled here. `sign` is `1` for `#+` and `-1`
/// for `#-`.
fn shift_by_exact(
    vm: &mut Executor,
    globals: &mut Globals,
    base: Value,
    delta: Value,
    sign: i8,
) -> Result<Value> {
    if let Some((whole, rem, total_den)) = shift_small(globals, base, delta, sign) {
        let inner = shift_whole_nanos(base.as_time(), whole)?;
        let derived = derived_time(globals, base, inner)?;
        if rem == 0 {
            clear_stale_subsec(globals, derived)?;
        } else {
            // The result's own sub-second value: its nanoseconds, plus the
            // remainder that did not reach one.
            let res_ns = derived.as_time().nanosecond() as i128;
            match res_ns
                .checked_mul(total_den)
                .and_then(|n| n.checked_add(rem))
                .zip(NANOS_I128.checked_mul(total_den))
            {
                Some((num, den)) => store_exact_subsec_small(globals, derived, num, den)?,
                None => store_exact_subsec_big(
                    globals,
                    derived,
                    num::BigInt::from(res_ns) * num::BigInt::from(total_den)
                        + num::BigInt::from(rem),
                    num::BigInt::from(NANOS_I128) * num::BigInt::from(total_den),
                )?,
            }
        }
        settle_exact_offset(globals, derived);
        return Ok(derived);
    }
    use num::Integer;
    let (dn, dd) = num_exact_rational(vm, globals, delta)?;
    // The offset in nanoseconds, exactly: `delta * 1e9`, plus whatever
    // of the base's own sub-second value the nanoseconds do not state.
    let (bn, bd) = exact_subsec_parts(globals, base);
    let base_ns = num::BigInt::from(base.as_time().nanosecond());
    // excess = base_subsec * 1e9 - base_nsec, in [0, 1) nanoseconds.
    let billion = num::BigInt::from(1_000_000_000i64);
    let ex_num = &bn * &billion - &base_ns * &bd;
    let ex_den = bd;
    // total = sign * delta * 1e9 + excess
    let sign = num::BigInt::from(sign as i64);
    let total_num = &sign * &dn * &billion * &ex_den + &ex_num * &dd;
    let total_den = &dd * &ex_den;
    let (whole, rem) = total_num.div_mod_floor(&total_den);
    let whole = whole
        .to_i128()
        .ok_or_else(|| MonorubyErr::argumenterr("out of Time range"))?;
    let inner = shift_whole_nanos(base.as_time(), whole)?;
    let derived = derived_time(globals, base, inner)?;
    // The result's own sub-second value: its nanoseconds, plus the
    // remainder that did not reach one.
    let res_ns = num::BigInt::from(derived.as_time().nanosecond());
    store_exact_subsec(
        globals,
        derived,
        &res_ns * &total_den + rem,
        &billion * &total_den,
    )?;
    settle_exact_offset(globals, derived);
    Ok(derived)
}

/// ### Time#-
/// - self - time -> Float
///
/// [https://docs.ruby-lang.org/ja/latest/method/Time/i/=2d.html]
#[monoruby_builtin]
fn sub(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    rhs_rv: Value,
) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    let self_ = lfp.self_val();
    if let Some(rv) = rhs_rv.try_rvalue()
        && rv.ty() == ObjTy::TIME
    {
        ensure_initialized(globals, rhs_rv)?;
        // The difference is computed exactly and only then made a
        // Float, so a sub-nanosecond part on either side counts.
        if let (Some((ln, ld)), Some((rn, rd))) = (
            exact_instant_small(globals, self_),
            exact_instant_small(globals, rhs_rv),
        ) && let Some(num) = ln
            .checked_mul(rd)
            .zip(rn.checked_mul(ld))
            .and_then(|(a, b)| a.checked_sub(b))
            && let Some(den) = ld.checked_mul(rd)
            && let Some(f) = time_ratio_to_f64_small(num, den)
        {
            return Ok(Value::float(f));
        }
        let (ln, ld) = exact_instant_parts(globals, self_);
        let (rn, rd) = exact_instant_parts(globals, rhs_rv);
        let num = &ln * &rd - &rn * &ld;
        let den = &ld * &rd;
        Ok(Value::float(time_ratio_to_f64_big(&num, &den)))
    } else {
        // Time - numeric (seconds). The offset is coerced as an exact
        // number so Rational / Float / `#to_r` arguments keep
        // sub-microsecond precision; String / nil raise TypeError.
        return shift_by_exact(vm, globals, self_, rhs_rv, -1);
    }
}

///
/// ### Time#+
/// - self + other -> Time
///
/// `other` is a numeric number of seconds (integer or float). Returns a
/// new Time advanced by that many seconds. (Unlike Time#-, Time + Time is
/// not a valid Ruby operation.)
#[monoruby_builtin]
fn add(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    rhs_rv: Value,
) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    let self_ = lfp.self_val();
    // The offset is coerced as an exact number so Rational / Float /
    // `#to_r` arguments keep sub-microsecond precision; a Time (which has
    // `#to_r` but no `#to_int`), String, and nil all raise TypeError.
    shift_by_exact(vm, globals, self_, rhs_rv, 1)
}

///
/// A `Time`'s instant and the zone it is read in.
///
/// The calendar is chrono's, which stops at the years ±262143, and
/// CRuby's `Time` has no such bound. A time further out is held as the
/// moment a whole number of 400-year Gregorian cycles nearer the epoch
/// — the last field, [`Cycles`] — which chrono can hold: a cycle is
/// 146,097 days, a whole number of weeks, so the month, the day, the
/// weekday, the day of the year, the ISO week and the clock are the same
/// 400 years apart, and so are a zone's rules. Only the year
/// ([`TimeInner::year`]) and the seconds since the epoch
/// ([`TimeInner::timestamp`]) differ, by `400 * cycles` years and
/// `cycles * CYCLE_SECS` seconds. Every time between the years -200000
/// and 200000 has no cycles and is exactly what it was.
///
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum TimeInner {
    Local(DateTime<FixedOffset>, Zone, Cycles),
    Utc(DateTime<Utc>, Cycles),
}

/// How many 400-year cycles the moment a [`TimeInner`] holds is nearer
/// the epoch than the time it stands for: zero for every time between
/// the years -200000 and 200000.
pub type Cycles = i32;

// The cycles ride in the padding of the object's cell: a `Time` is no
// larger for them.
const _: () = assert!(std::mem::size_of::<TimeInner>() <= 48);

/// The cycles of a `Time` that has no instant yet
/// ([`TimeInner::uninitialized`]): no time is that far away
/// ([`MAX_CYCLES`]).
const UNINITIALIZED: Cycles = Cycles::MIN;

/// The seconds of a 400-year Gregorian cycle.
const CYCLE_SECS: i64 = 146_097 * 86_400;
/// The seconds from 0000-01-01 00:00:00 UTC, where a cycle starts, to
/// the epoch.
const EPOCH_IN_CYCLE: i64 = 719_528 * 86_400;
/// The years held as they are, `-NEAR_YEARS..NEAR_YEARS`: a whole number
/// of cycles either side of year zero, and well inside chrono's range,
/// so that an offset or a rounding carry on top never leaves it.
const NEAR_YEARS: i64 = 200_000;
/// [`NEAR_YEARS`] as seconds since the epoch: the first instant of the
/// year 200000 and of the year -200000.
const NEAR_SECS_END: i64 = NEAR_YEARS / 400 * CYCLE_SECS - EPOCH_IN_CYCLE;
const NEAR_SECS_START: i64 = -NEAR_YEARS / 400 * CYCLE_SECS - EPOCH_IN_CYCLE;
/// The most cycles a time may be away: the seconds since the epoch stay
/// an `i64`, with room for the held moment on top. That is the bound of
/// `Time` here, some 292 billion years either way.
const MAX_CYCLES: i64 = 730_000_000;

/// The cycles to hold a time by, from the index of the 400-year cycle
/// its year is in (`year.div_euclid(400)`): the held year is then one
/// of 4000..4400, or of -4400..-4000 for a time before year zero. Both
/// windows are far from chrono's limits, and past the last (before the
/// first) transition a zone file lists, where the system zone follows
/// the rule it has for all years after (before) it, as it does for the
/// year itself. `None` past [`MAX_CYCLES`].
fn far_cycles(cycle_index: i64) -> Option<Cycles> {
    let cycles = if cycle_index >= 0 {
        cycle_index - 10
    } else {
        cycle_index + 11
    };
    (cycles.abs() <= MAX_CYCLES).then_some(cycles as Cycles)
}

/// A civil year as the year to hold and the cycles it is held by.
fn split_year(year: i64) -> Option<(i32, Cycles)> {
    if (-NEAR_YEARS..NEAR_YEARS).contains(&year) {
        return Some((year as i32, 0));
    }
    let cycles = far_cycles(year.div_euclid(400))?;
    Some(((year - 400 * cycles as i64) as i32, cycles))
}

/// The UTC moment *secs* seconds and *nsec* nanoseconds after the
/// epoch, as the moment to hold and the cycles it is held by. `None`
/// past the bound of [`MAX_CYCLES`].
fn utc_at(secs: i64, nsec: u32) -> Option<(DateTime<Utc>, Cycles)> {
    if (NEAR_SECS_START..NEAR_SECS_END).contains(&secs) {
        return Some((DateTime::from_timestamp(secs, nsec)?, 0));
    }
    let cycles = far_cycles(secs.checked_add(EPOCH_IN_CYCLE)?.div_euclid(CYCLE_SECS))?;
    let held = secs - cycles as i64 * CYCLE_SECS;
    Some((DateTime::from_timestamp(held, nsec)?, cycles))
}

/// The seconds since the epoch of a held moment's own *held_secs*.
fn epoch_secs(held_secs: i64, cycles: Cycles) -> i64 {
    held_secs + cycles as i64 * CYCLE_SECS
}

///
/// Which zone a non-UTC `Time` is in.
///
/// CRuby keeps the distinction and answers by it: a time in the system
/// zone has an abbreviation and a meaningful DST flag, both of which
/// follow `TZ` and the instant, while a time at a plain offset has
/// neither — `Time.now.zone` is `"EDT"` where
/// `Time.now.getlocal("+09:00").zone` is `nil`, and `#dst?` is `false`
/// for the latter whatever the zone would say at that moment.
///
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Zone {
    /// The system's zone: `Time.now`, `Time.local`, `Time.at`,
    /// `#localtime` / `#getlocal` with no argument.
    ///
    /// The abbreviation and the DST flag are captured when the time is
    /// localized, as CRuby captures them — a later `ENV['TZ'] = …` does
    /// not rewrite a `Time` that already exists, so a time built under
    /// `America/New_York` still answers `"EDT"` afterwards.
    System {
        /// Interned rather than owned: `TimeInner` is `Copy` and a
        /// `Time` is collected without running `Drop`. There are only
        /// ever a handful of distinct abbreviations.
        name: Option<IdentId>,
        dst: bool,
    },
    /// A fixed offset from UTC, with no zone behind it: `#getlocal("+09:00")`,
    /// `Time.new(…, "+09:00")`, `Time.at(…, in: …)`.
    ///
    /// `exact` is the offset as it was given, when that is not a whole
    /// number of seconds. chrono's `FixedOffset` holds whole seconds
    /// only, so `#utc_offset` answers from here instead — CRuby keeps
    /// the offset as an exact Rational and returns it (`Time.new(..,
    /// Rational(1,4))` answers `(1/4)`, not `0`) — and `%z` shows its
    /// rounding ([`TimeInner::shown_offset`]). The offset of the
    /// `DateTime` alongside is then neither: it is the whole-second
    /// offset at which chrono reads the clock CRuby reads
    /// ([`settle_exact_offset`]), the floor of the exact one or a second
    /// more, depending on the instant. `None` is the ordinary case.
    Fixed { exact: Option<ExactOffset> },
}

///
/// An offset that is not a whole number of seconds, as the exact
/// fraction it was given as.
///
/// Kept as a pair of machine integers rather than a `BigRational` so
/// `Zone` stays `Copy` — a `Time` is collected without running `Drop`.
/// Every offset CRuby accepts here arrives as a Float or a Rational of
/// machine-sized parts (`0.1` is `3602879701896397/36028797018963968`),
/// so the pair is wide enough; anything wider simply does not record an
/// exact form and answers the rounded seconds, as before.
///
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct ExactOffset {
    /// Numerator, signed.
    num: i64,
    /// Denominator, always > 1 (a whole second records no exact form).
    den: i64,
}

impl ExactOffset {
    /// `num / den` as an exact offset: `None` for a whole number of
    /// seconds, which needs none, and for one that is not within 86399
    /// seconds of UTC. CRuby takes an offset up to (not including) a
    /// day, but the whole-second offset the wall clock is read at
    /// ([`Self::wall_offset`]) is at times one second past the exact
    /// one, and chrono's `FixedOffset` ends before a day. The last
    /// second before it is left to the rounded offset, as every
    /// fractional offset was before.
    ///
    /// The fraction is a Rational's or a `BigRational`'s own parts: in
    /// lowest terms, with a positive denominator.
    fn new(num: i64, den: i64) -> Option<Self> {
        let fractional = den > 1 && num % den != 0;
        (fractional && (num as i128).abs() < 86_399 * den as i128).then_some(Self { num, den })
    }

    /// The offset `%z` and `#inspect` show: the nearest whole second,
    /// a half going away from zero (`Rational(1, 2)` is `+00:00:01`,
    /// `Rational(-1, 2)` is `-00:00:01`, `Rational(-1, 3)` is `+00:00:00`).
    fn shown(self) -> i32 {
        let (n, d) = (self.num as i128, self.den as i128);
        let half_up = (2 * n.abs() + d).div_euclid(2 * d);
        (n.signum() * half_up) as i32
    }

    /// The whole-second offset to hold a time at, so that the `DateTime`
    /// shows the wall clock CRuby reads: the second of the instant plus
    /// the exact offset.
    ///
    /// That is the offset's floor, and one more when the two fractions
    /// add up to a second: half past the second at an offset of half a
    /// second is the next second on the clock.
    fn wall_offset(self, globals: &Globals, time: Value) -> i32 {
        let floor = self.num.div_euclid(self.den) as i32;
        let (frac, den) = (self.num.rem_euclid(self.den) as i128, self.den as i128);
        // In machine integers for a fraction of a second that has `i64`
        // parts (nanoseconds are one), which cannot overflow them.
        let small = exact_subsec_small(globals, time).and_then(|(sub_num, sub_den)| {
            let sum = sub_num
                .checked_mul(den)?
                .checked_add(frac.checked_mul(sub_den)?)?;
            Some(sum >= sub_den.checked_mul(den)?)
        });
        let carry = small.unwrap_or_else(|| {
            let (sub_num, sub_den) = exact_subsec_parts(globals, time);
            let den = num::BigInt::from(den);
            sub_num * &den + num::BigInt::from(frac) * &sub_den >= sub_den * den
        });
        floor + carry as i32
    }
}

/// Localize a UTC instant in the system zone, capturing the offset, the
/// abbreviation and the DST flag `TZ` gives for it.
/// `rb_time_nano_new`: the local Time *sec* seconds and *nsec*
/// nanoseconds after the epoch, as `Time.at(sec, nsec, :nsec)`. `None`
/// past the bound of `Time` ([`MAX_CYCLES`]).
pub(crate) fn local_time_at(sec: i64, nsec: i64) -> Option<Value> {
    let sec = sec.checked_add(nsec.div_euclid(1_000_000_000))?;
    let nsec = nsec.rem_euclid(1_000_000_000) as u32;
    let (instant, cycles) = utc_at(sec, nsec)?;
    Some(Value::new_time(localize(instant, cycles)))
}

fn localize(instant: DateTime<Utc>, cycles: Cycles) -> TimeInner {
    // The zone is asked at the held moment: its rules are the same a
    // whole number of 400-year cycles away.
    let secs = instant.timestamp();
    TimeInner::Local(
        instant.with_timezone(&local_offset_at(secs)),
        system_zone_at(secs),
        cycles,
    )
}

/// What the system zone is at a UTC instant, for a time whose local
/// clock has already been worked out.
fn system_zone_at(utc_secs: i64) -> Zone {
    Zone::System {
        name: local_zone_name(utc_secs).map(|n| IdentId::get_id(&n)),
        dst: local_is_dst(utc_secs),
    }
}

impl PartialOrd for TimeInner {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for TimeInner {
    fn cmp(&self, other: &Self) -> std::cmp::Ordering {
        // By the instant, whatever zone each side is read in and however
        // many cycles each is held by. CRuby compares Time by absolute
        // instant.
        (self.timestamp(), self.nanosecond()).cmp(&(other.timestamp(), other.nanosecond()))
    }
}

/// Compare `self` against `other` for Time#<=>, Time#<, etc.
/// Returns `None` when `other` isn't a Time (CRuby: `<=>` ⇒ nil,
/// the relational operators ⇒ ArgumentError).
/// The Comparable route for a non-Time operand: ask `<=>` through
/// method dispatch — so a redefinition is honoured (ActiveSupport's
/// `compare_with_coercion` makes `time <= 1.hour` answerable) — and
/// fail as `Comparable` does when it says nil. CRuby's Time defines
/// only `<=>`; `<` and friends are Comparable's.
fn time_cmp_via_spaceship(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    other: Value,
) -> Result<std::cmp::Ordering> {
    let res = vm.invoke_method_inner(globals, IdentId::_CMP, self_val, &[other], None, None)?;
    if let Some(i) = res.try_fixnum() {
        return Ok(i.cmp(&0));
    }
    if let Some(f) = res.try_float() {
        return Ok(f.partial_cmp(&0.0).unwrap_or(std::cmp::Ordering::Equal));
    }
    Err(crate::executor::op::cmperr(&globals.store, self_val, other))
}

/// How the instants of two times compare; `None` when *other* is not a
/// Time.
fn time_cmp_opt(
    globals: &Globals,
    self_: Value,
    other: Value,
) -> Result<Option<std::cmp::Ordering>> {
    ensure_initialized(globals, self_)?;
    if other.ty() != Some(ObjTy::TIME) {
        return Ok(None);
    }
    ensure_initialized(globals, other)?;
    // The exact instants, so two times that differ only below the
    // nanosecond do not compare equal.
    if let (Some((ln, ld)), Some((rn, rd))) = (
        exact_instant_small(globals, self_),
        exact_instant_small(globals, other),
    ) && let (Some(a), Some(b)) = (ln.checked_mul(rd), rn.checked_mul(ld))
    {
        return Ok(Some(a.cmp(&b)));
    }
    let (ln, ld) = exact_instant_parts(globals, self_);
    let (rn, rd) = exact_instant_parts(globals, other);
    Ok(Some((ln * rd).cmp(&(rn * ld))))
}

/// `Time#<=>` — returns -1/0/1 against another Time. For a non-Time
/// argument, CRuby falls back to the *inverse* comparison: it asks the
/// argument `other <=> self` and negates the outcome, so a value that
/// knows how to compare itself against a Time still orders correctly.
/// `nil` (no comparison) stays `nil`, and a reciprocal loop
/// (`other <=> self` re-entering `self <=> other`) is broken by the
/// recursion guard, also yielding `nil`.
#[monoruby_builtin]
fn cmp(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    other: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    if let Some(ord) = time_cmp_opt(globals, self_val, other)? {
        return Ok(Value::integer(match ord {
            std::cmp::Ordering::Less => -1,
            std::cmp::Ordering::Equal => 0,
            std::cmp::Ordering::Greater => 1,
        }));
    }
    crate::value::exec_recursive_paired(
        self_val.id(),
        other.id(),
        || {
            // cmp = other <=> self; nil ⇒ nil, else -1 if cmp > 0,
            // 1 if cmp < 0, else 0.
            let cmp =
                vm.invoke_method_inner(globals, IdentId::_CMP, other, &[self_val], None, None)?;
            if cmp.is_nil() {
                return Ok(Value::nil());
            }
            let zero = Value::integer(0);
            if vm
                .invoke_method_inner(globals, IdentId::_GT, cmp, &[zero], None, None)?
                .as_bool()
            {
                Ok(Value::integer(-1))
            } else if vm
                .invoke_method_inner(globals, IdentId::_LT, cmp, &[zero], None, None)?
                .as_bool()
            {
                Ok(Value::integer(1))
            } else {
                Ok(Value::integer(0))
            }
        },
        Value::nil(),
    )
}

#[monoruby_builtin]
fn lt(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let ord = match time_cmp_opt(globals, lfp.self_val(), arg0)? {
        Some(ord) => ord,
        None => time_cmp_via_spaceship(vm, globals, lfp.self_val(), arg0)?,
    };
    Ok(Value::bool(ord == std::cmp::Ordering::Less))
}

#[monoruby_builtin]
fn le(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let ord = match time_cmp_opt(globals, lfp.self_val(), arg0)? {
        Some(ord) => ord,
        None => time_cmp_via_spaceship(vm, globals, lfp.self_val(), arg0)?,
    };
    Ok(Value::bool(ord != std::cmp::Ordering::Greater))
}

#[monoruby_builtin]
fn gt(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let ord = match time_cmp_opt(globals, lfp.self_val(), arg0)? {
        Some(ord) => ord,
        None => time_cmp_via_spaceship(vm, globals, lfp.self_val(), arg0)?,
    };
    Ok(Value::bool(ord == std::cmp::Ordering::Greater))
}

#[monoruby_builtin]
fn ge(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let ord = match time_cmp_opt(globals, lfp.self_val(), arg0)? {
        Some(ord) => ord,
        None => time_cmp_via_spaceship(vm, globals, lfp.self_val(), arg0)?,
    };
    Ok(Value::bool(ord != std::cmp::Ordering::Less))
}

#[monoruby_builtin]
fn eq(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    // `Comparable#==` answers for an object and itself without `<=>`.
    if lfp.self_val().id() == arg0.id() {
        return Ok(Value::bool(true));
    }
    Ok(Value::bool(
        time_cmp_opt(globals, lfp.self_val(), arg0)? == Some(std::cmp::Ordering::Equal),
    ))
}

#[monoruby_builtin]
fn eql(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    // CRuby `Time#eql?` is equality of absolute instant (matching
    // `==` for two Times), returning false for any non-Time. The
    // display offset is not part of identity, so a `Time.utc` and
    // its `getlocal("+09:00")` are `eql?`.
    Ok(Value::bool(
        time_cmp_opt(globals, lfp.self_val(), arg0)? == Some(std::cmp::Ordering::Equal),
    ))
}

/// `Time#hash` — must agree with `eql?`, so hash the absolute
/// instant (UTC seconds + nanoseconds), not the tagged enum.
#[monoruby_builtin]
fn hash(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    ensure_initialized(globals, lfp.self_val())?;
    use num::Integer;
    use std::hash::{Hash, Hasher};
    // The exact instant, reduced, so it is canonical: two times that
    // are `eql?` hash alike however each was built, and two that differ
    // below the nanosecond are free to differ here too.
    let (num, den) = exact_instant_parts(globals, lfp.self_val());
    let g = num.gcd(&den);
    let mut hasher = crate::value::seeded_hasher();
    (num / &g).hash(&mut hasher);
    (den / &g).hash(&mut hasher);
    Ok(Value::from_hash_digest(hasher.finish()))
}

impl TimeInner {
    /// What `Time.allocate` holds: no instant. Every method checks for it
    /// (`ensure_initialized`) before it reads one.
    pub(crate) fn uninitialized() -> Self {
        TimeInner::Utc(DateTime::<Utc>::default(), UNINITIALIZED)
    }

    #[inline]
    pub(crate) fn is_initialized(&self) -> bool {
        self.cycles() != UNINITIALIZED
    }

    fn utc(&mut self) {
        *self = match self {
            TimeInner::Local(t, _, cycles) => TimeInner::Utc((*t).into(), *cycles),
            TimeInner::Utc(..) => return,
        }
    }

    fn local(&mut self) {
        // Already in the system zone: nothing to do. A fixed-offset time
        // is *not* — CRuby's `#localtime` re-zones it.
        if matches!(self, TimeInner::Local(_, Zone::System { .. }, ..)) {
            return;
        }
        let (instant, cycles) = self.instant();
        *self = localize(instant, cycles);
    }

    /// Move to a fixed-offset zone, recomputing the local clock fields.
    /// Used by `Time#localtime(offset)`.
    fn shift_to_offset(&mut self, offset: FixedOffset, exact: Option<ExactOffset>) {
        *self = match self {
            TimeInner::Local(t, _, cycles) => {
                TimeInner::Local(t.with_timezone(&offset), Zone::Fixed { exact }, *cycles)
            }
            TimeInner::Utc(t, cycles) => {
                TimeInner::Local(t.with_timezone(&offset), Zone::Fixed { exact }, *cycles)
            }
        }
    }

    /// The offset from UTC as `%z`, `#to_s` and `#inspect` show it, in
    /// whole seconds. For a fractional offset that is its rounding, not
    /// the offset the `DateTime` is held at ([`ExactOffset::wall_offset`]).
    fn shown_offset(&self) -> i32 {
        match self {
            TimeInner::Local(_, Zone::Fixed { exact: Some(e) }, _) => e.shown(),
            TimeInner::Local(t, ..) => t.offset().local_minus_utc(),
            TimeInner::Utc(..) => 0,
        }
    }

    fn is_utc(&self) -> bool {
        match self {
            TimeInner::Local(_, ..) => false,
            TimeInner::Utc(..) => true,
        }
    }

    /// The cycles the held moment is away from the time itself.
    #[inline]
    pub(crate) fn cycles(&self) -> Cycles {
        match self {
            TimeInner::Local(_, _, cycles) | TimeInner::Utc(_, cycles) => *cycles,
        }
    }

    /// The seconds since the epoch.
    #[inline]
    pub(crate) fn timestamp(&self) -> i64 {
        match self {
            TimeInner::Local(t, _, cycles) => epoch_secs(t.timestamp(), *cycles),
            TimeInner::Utc(t, cycles) => epoch_secs(t.timestamp(), *cycles),
        }
    }

    /// The UTC moment held, and the cycles it is held by.
    fn instant(&self) -> (DateTime<Utc>, Cycles) {
        match self {
            TimeInner::Local(t, _, cycles) => (t.with_timezone(&Utc), *cycles),
            TimeInner::Utc(t, cycles) => (*t, *cycles),
        }
    }

    #[inline]
    pub fn year(&self) -> i64 {
        match self {
            TimeInner::Local(t, _, cycles) => t.year() as i64 + 400 * *cycles as i64,
            TimeInner::Utc(t, cycles) => t.year() as i64 + 400 * *cycles as i64,
        }
    }

    /// The year of the ISO 8601 week the time is in (`%G`).
    fn iso_year(&self) -> i64 {
        let held = match self {
            TimeInner::Local(t, ..) => t.iso_week().year(),
            TimeInner::Utc(t, ..) => t.iso_week().year(),
        };
        held as i64 + 400 * self.cycles() as i64
    }

    pub fn month(&self) -> u32 {
        match self {
            TimeInner::Local(t, ..) => t.month(),
            TimeInner::Utc(t, ..) => t.month(),
        }
    }

    pub fn day(&self) -> u32 {
        match self {
            TimeInner::Local(t, ..) => t.day(),
            TimeInner::Utc(t, ..) => t.day(),
        }
    }

    pub fn hour(&self) -> u32 {
        match self {
            TimeInner::Local(t, ..) => t.hour(),
            TimeInner::Utc(t, ..) => t.hour(),
        }
    }

    pub fn minute(&self) -> u32 {
        match self {
            TimeInner::Local(t, ..) => t.minute(),
            TimeInner::Utc(t, ..) => t.minute(),
        }
    }

    pub fn second(&self) -> u32 {
        match self {
            TimeInner::Local(t, ..) => t.second(),
            TimeInner::Utc(t, ..) => t.second(),
        }
    }

    pub fn nanosecond(&self) -> u32 {
        match self {
            TimeInner::Local(t, ..) => t.nanosecond(),
            TimeInner::Utc(t, ..) => t.nanosecond(),
        }
    }
}

#[cfg(test)]
mod tests;
