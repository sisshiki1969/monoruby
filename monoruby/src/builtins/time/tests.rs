use crate::tests::*;

#[test]
fn test_time() {
    run_test(
        "
            before = Time.now
            (Time.now - before).class.to_s",
    );
    run_test_error("Time.local(40000000000000000000000,1,1,20,15,1,1000)");
    run_test_error("Time.local(2000,17,1,20,15,1,1000)");
    run_test_error("Time.local(2000,1,-1,20,15,1,1000)");
    run_test_error("Time.local(2000,1,1,-20,15,1,1000)");
    run_test_error("Time.local(2000,1,1,20,61,1,1000)");
    run_test_error("Time.local(2000,1,1,20,15,62,1000)");
    run_test_error("Time.local(2000,1,1,20,15,1,1000000)");
}

#[test]
fn test_time2() {
    run_tests(&[
        r#"
            res = []
            t = Time.local(2000,1,1,20,15,1,1000)     # => 2000-01-01 20:15:01.001 +0900
            res << t.gmt?                             # => false
            res << t.gmtime.to_s                      # => 2000-01-01 11:15:01 UTC
            res << t.gmt?                             # => true
            t = Time.gm(2000,1,1,20,15,1,1000)        # => 2000-01-01 20:15:01 +0900
            res << t.gmt?                             # => true
            res << t.localtime.to_s                   # => 2000-01-02 05:15:01 +0900
            res << t.gmt?                             # => false
       "#,
        r#"
            res = []
            t = Time.local(2000,1,1,20,15,1,1000)     # => 2000-01-01 20:15:01.001 +0900
            res << t.year                             # => 2000
            res << t.month                            # => 1
            res << t.day                              # => 1
            res
       "#,
        r#"
            res = []
            t = Time.utc(2000,1,1,20,15,1,1000)       # => 2000-01-01 20:15:01.001 +0900
            res << t.year                             # => 2000
            res << t.month                            # => 1
            res << t.day                              # => 1
            res
       "#,
        // test_time_at
        r#"
            t = Time.at(0)
            t.utc.year
            "#,
        r#"
            t = Time.at(946684800)
            t.utc.year
            "#,
        r#"
            t = Time.at(1000000000, 500000)
            t.utc.to_s
            "#,
        // time_sub
        // Time - Time => Float (seconds)
        r#"
            t1 = Time.at(1000)
            t2 = Time.at(900)
            (t1 - t2).class
            "#,
        // Time - numeric => Time
        r#"
            t = Time.at(1000)
            (t - 100).is_a?(Time)
            "#,
        // time_accessors
        // Test yday, wday, hour, min, sec
        r#"
            t = Time.local(2000,3,1,14,30,45)
            [t.yday, t.wday, t.hour, t.min, t.sec]
            "#,
        r#"
            t = Time.utc(2000,1,1,0,0,0)
            [t.yday, t.wday, t.hour, t.min, t.sec]
            "#,
        // time_usec_nsec
        r#"
            t = Time.utc(2000,1,1,20,15,1,123456)
            [t.usec, t.nsec, t.tv_nsec]
            "#,
    ]);
}

#[test]
fn time_subsec() {
    run_test("Time.utc(2000,1,1,0,0,0).subsec");
    // CRuby returns Rational for non-zero subsec; monoruby approximates
    // with Float. Just test that the value is numeric and non-zero.
    run_test_once("Time.utc(2000,1,1,0,0,0,500000).subsec > 0");
}

#[test]
fn time_to_i_to_f() {
    run_tests(&[
        r#"
            t = Time.at(946684800)
            [t.to_i, t.tv_sec]
            "#,
        r#"
            t = Time.at(946684800, 500000)
            t.to_f.class
            "#,
    ]);
}

#[test]
fn time_utc_offset() {
    run_test("Time.utc(2000).utc_offset");
    run_test_once("Time.local(2000).utc_offset.is_a?(Integer)");
}

/// An offset that is not a whole number of seconds comes back as the
/// exact Rational it was given, not rounded to an Integer — chrono's
/// `FixedOffset` holds whole seconds, so the rounded copy is what
/// `%z` / `%::z` render from and the exact form rides alongside.
#[test]
fn time_fractional_utc_offset() {
    run_tests(&[
        // The exact value, and its type.
        r#"Time.new(2020, 3, 1, 0, 0, 0, Rational(1, 4)).utc_offset"#,
        r#"Time.new(2020, 3, 1, 0, 0, 0, Rational(1, 2)).utc_offset"#,
        r#"Time.new(2020, 3, 1, 0, 0, 0, Rational(3, 2)).utc_offset"#,
        r#"Time.new(2020, 3, 1, 0, 0, 0, Rational(36645, 10)).utc_offset"#,
        r#"Time.new(2020, 3, 1, 0, 0, 0, Rational(1, 4)).utc_offset.class"#,
        // A Float offset is recorded by its exact binary value, as
        // `Rational(0.1)` is — not by a decimal reading of it.
        r#"Time.new(2020, 3, 1, 0, 0, 0, 0.5).utc_offset"#,
        r#"Time.new(2020, 3, 1, 0, 0, 0, 1.5).utc_offset"#,
        r#"Time.new(2020, 3, 1, 0, 0, 0, 0.1).utc_offset"#,
        // A whole number of seconds still answers an Integer, by
        // whichever spelling it arrived in.
        r#"Time.new(2020, 3, 1, 0, 0, 0, 3601).utc_offset"#,
        r#"Time.new(2020, 3, 1, 0, 0, 0, Rational(3601, 1)).utc_offset"#,
        r#"Time.new(2020, 3, 1, 0, 0, 0, 3601.0).utc_offset"#,
        r#"Time.new(2020, 3, 1, 0, 0, 0, "+00:15").utc_offset"#,
        r#"Time.new(2020, 3, 1, 0, 0, 0, 3601).utc_offset.class"#,
        // Rendering still rounds half-up, which is what CRuby shows.
        r#"Time.new(2020, 3, 1, 0, 0, 0, Rational(1, 2)).strftime("%z %::z")"#,
        r#"Time.new(2020, 3, 1, 0, 0, 0, Rational(3, 2)).strftime("%z %::z")"#,
        r#"Time.new(2020, 3, 1, 0, 0, 0, Rational(36645, 10)).strftime("%z %::z")"#,
        // The wall clock is the one that was asked for.
        r#"Time.new(2020, 3, 1, 0, 0, 0, Rational(1, 4)).to_s"#,
        r#"Time.new(2020, 3, 1, 0, 0, 0, Rational(1, 2)).hour"#,
    ]);
}

#[test]
fn time_add() {
    run_tests(&[
        r#"
            t = Time.at(1000)
            (t + 100).is_a?(Time)
            "#,
        r#"
            t = Time.at(1000)
            (t + 100).to_i - t.to_i
            "#,
        r#"
            t = Time.at(1000)
            (t + 0.5).to_f - t.to_f > 0
            "#,
        // time_weekday_predicates
        r#"
            t = Time.utc(2000,1,3) # Monday
            [t.sunday?, t.monday?, t.tuesday?, t.wednesday?,
             t.thursday?, t.friday?, t.saturday?]
            "#,
        // time_gmt_offset_aliases
        "Time.utc(2000).gmt_offset",
        "Time.utc(2000).gmtoff",
        // time_dst
        "Time.utc(2000).dst?",
        "Time.utc(2000).isdst",
        // time_zone
        "Time.utc(2000).zone",
        // time_gm_string_args
        // String args parse as base-10 numerals, mirroring CRuby.
        r#"Time.gm("2000", "12", "1", "5", "8", "8").inspect"#,
        // Short month-name lookup ("jan" → 1, "Dec" → 12, …).
        r#"Time.gm(2000, "jan").inspect"#,
        r#"Time.gm(2000, "dec").inspect"#,
        // time_gm_c_style_10_args
        // 10-arg form: (sec, min, hour, mday, mon, year, wday, yday, isdst, tz).
        // Trailing wday/yday/isdst/tz are ignored.
        r#"Time.gm(1, 15, 20, 1, 1, 2000, :ignored, :ignored, :ignored, :ignored).inspect"#,
        // Float-form 10-arg (numeric to_int truncation).
        r#"Time.gm(1.0, 15.0, 20.0, 1.0, 1.0, 2000.0, nil, nil, false, nil).inspect"#,
        // time_gm_nil_defaults
        // Trailing nil month/day/etc default to 1/0.
        "Time.gm(2000, nil, nil, nil, nil, nil).inspect",
        // time_getutc_getgm
        "Time.local(2000,1,1,9,0,0).getutc.to_s",
        "Time.local(2000,1,1,9,0,0).getgm.utc?",
        "Time.utc(2000,1,1).getutc.utc?",
    ]);
}

#[test]
fn time_getlocal() {
    run_test_once("Time.utc(2000,1,1).getlocal.is_a?(Time)");
    run_tests(&[
        "Time.utc(2000,1,1,12,0,0).getlocal(3600).to_s",
        "Time.utc(2000,1,1,12,0,0).getlocal(-18000).to_s",
    ]);
}

#[test]
fn time_to_a() {
    run_tests(&[
        "Time.utc(2000,1,2,3,4,5).to_a",
        // time_iso8601
        r#"Time.utc(2000,1,2,3,4,5).iso8601"#,
        r#"Time.utc(2000,1,2,3,4,5).xmlschema"#,
        // time_asctime_ctime
        r#"Time.utc(2000,1,2,3,4,5).asctime"#,
        r#"Time.utc(2000,1,2,3,4,5).ctime"#,
        // time_floor_ceil_round
        r#"Time.utc(2000,1,1,0,0,0,500000).floor.usec"#,
        r#"Time.utc(2000,1,1,0,0,0,500000).ceil.usec"#,
        r#"Time.utc(2000,1,1,0,0,0,500000).ceil.sec"#,
        r#"Time.utc(2000,1,1,0,0,0,499999).round.usec"#,
        r#"Time.utc(2000,1,1,0,0,0,500000).round.usec"#,
        r#"Time.utc(2000,1,1,0,0,0,123456).floor(3).usec"#,
        r#"Time.utc(2000,1,1,0,0,0,123456).ceil(3).usec"#,
    ]);
}

#[test]
fn time_deconstruct_keys() {
    run_tests(&[
        r#"
            t = Time.utc(2022, 10, 5, 13, 30)
            h = t.deconstruct_keys(nil)
            [h[:year], h[:month], h[:day], h[:hour], h[:min], h[:sec], h[:zone], h[:dst]]
            "#,
        r#"Time.utc(2022,10,5,13,30).deconstruct_keys([:year, :month])"#,
        r#"Time.utc(2022,10,5,13,30).deconstruct_keys([])"#,
        // non-symbol entries are silently dropped
        r#"Time.utc(2022,10,5,13,30).deconstruct_keys(['year', []])"#,
    ]);
    // TypeError for wrong arg types
    run_test_error(r#"Time.utc(2022,10,5,13,30).deconstruct_keys(1)"#);
    run_test_error(r#"Time.utc(2022,10,5,13,30).deconstruct_keys("asd")"#);
    run_test_error(r#"Time.utc(2022,10,5,13,30).deconstruct_keys({})"#);
}

/// CRuby's `strftime` flag / width / modifier grammar, which
/// monoruby used to hand to chrono with the flags still attached.
#[test]
fn time_strftime_flags() {
    let mut v: Vec<String> = vec![];
    let times = [
        r#"Time.utc(2001,2,3,4,5,6)"#,
        r#"Time.utc(1999,12,31,23,59,59)"#,
        r#"Time.new(2022,7,15,13,45,30,"+03:00")"#,
        r#"Time.new(2022,1,1,0,0,0,"-05:45")"#,
        r#"Time.new(2022,1,1,0,0,0,"+00:00")"#,
    ];
    // Every conversion against a representative flag/width set.
    for t in times {
        for d in "YmdHMSjyCeklIpPAaBbhZzsntDFTRrcxXVUWuwGgLNv%".chars() {
            for f in [
                "", "-", "_", "0", "^", "#", "5", "05", "_5", "^#5", "-_^#12",
            ] {
                v.push(format!(r#"{t}.strftime("%{f}{d}")"#));
            }
        }
    }
    // `%z` and its colons, including the `:::` "as needed" form and
    // the count wrapping at four.
    for t in times {
        for f in [
            "%z", "%-z", "%_z", "%0z", "%#z", "%^z", "%-_z", "%_-z", "%-#z", "%12z", "%_12z",
            "%-_12z", "%1z", "%_1z", "%:z", "%::z", "%:::z", "%::::z", "%:::::z", "%-:::z",
            "%_:::z", "%12:::z", "%_7:::z", "%-_12::z", "%_-12::z",
        ] {
            v.push(format!(r#"{t}.strftime({f:?})"#));
        }
    }
    // Colons on a conversion that is not `%z`: printed as written,
    // and parsing resumes at the conversion character — except at a
    // multiple of four, where the count has wrapped back to none.
    for f in [
        "%:A",
        "%::b",
        "%:::d",
        "%::::b",
        "%09::::b",
        "%:::::d",
        "%::::::z",
        "%:A%d",
        "%:%%",
        "abc%:%def",
        "%:",
        "%_5:",
        "%::::%",
    ] {
        v.push(format!(r#"Time.utc(2001,12,25,13,5,6).strftime({f:?})"#));
    }
    // The POSIX locale modifiers, accepted for the conversions
    // CRuby accepts them for and printed as written elsewhere.
    for f in [
        "%EY", "%Ec", "%Ex", "%EX", "%Ey", "%EC", "%Em", "%EA", "%OY", "%Od", "%OH", "%Oy", "%Ou",
        "%Oj", "%Oc",
    ] {
        v.push(format!(r#"Time.utc(2001,2,3,4,5,6).strftime({f:?})"#));
    }
    // A conversion nobody owns — including chrono's own, which used
    // to leak through — is printed as written.
    for f in ["%q", "%-q", "%_5q", "%+", "%f", "%i", "%J", "%8q", "%::::q"] {
        v.push(format!(r#"Time.utc(2001,2,3,4,5,6).strftime({f:?})"#));
    }
    // `%N` / `%L` widths, and `%%` with one.
    for f in [
        "%N", "%L", "%3N", "%6N", "%12N", "%1L", "%9L", "%14L", "%-N", "%_L", "%5%", "%-%", "%%",
    ] {
        v.push(format!(
            r#"Time.utc(2001,2,3,4,5,6,987654).strftime({f:?})"#
        ));
    }
    // Five-digit years: chrono writes `+10000` where CRuby writes
    // `10000`, so the compounds cannot go through it.
    for f in ["%Y", "%F", "%c", "%D", "%x", "%G", "%C", "%v"] {
        v.push(format!(r#"Time.at(253402400799).utc.strftime({f:?})"#));
        v.push(format!(r#"Time.at(-62135596800).utc.strftime({f:?})"#));
    }
    // Years before 1, where the year fields part company: `%Y` and
    // `%G` widen to five to keep four digits under the sign, `%v`
    // stays at four counting it, and `%C` / `%y` floor-divide — so
    // year -1 is century -1, year 99.
    for y in [-1i64, -2, -99, -100, -109, -164, -1234] {
        let secs = -62135596800i64 + (y - 1) * 31_556_952;
        for f in [
            "%Y", "%G", "%C", "%y", "%g", "%F", "%c", "%v", "%D", "%x", "%04Y", "%06Y", "%_Y",
            "%-Y", "%04C", "%_4C", "%04y", "%s", "%015s", "%_12s",
        ] {
            v.push(format!(r#"Time.at({secs}).utc.strftime({f:?})"#));
        }
    }
    // A conversion character that is not ASCII is not a directive,
    // and reading it as a byte used to slice mid-codepoint.
    for f in ["%\u{3042}", "%-5\u{3042}", "%:\u{3042}", "%^#12\u{3042}"] {
        v.push(format!(r#"Time.utc(2001,2,3,4,5,6).strftime({f:?})"#));
    }
    // An offset carrying seconds — the only thing that makes
    // `%:::z` print all three parts.
    for f in [
        "%z", "%:z", "%::z", "%:::z", "%_:::z", "%12:::z", "%-:::z", "%0:::z",
    ] {
        v.push(format!(
            r#"Time.new(2022, 1, 1, 0, 0, 0, "+03:30:15").strftime({f:?})"#
        ));
        v.push(format!(
            r#"Time.new(2022, 1, 1, 0, 0, 0, "-00:00:07").strftime({f:?})"#
        ));
    }
    let refs: Vec<&str> = v.iter().map(|s| s.as_str()).collect();
    run_tests(&refs);
    // A `%` with nothing but flags after it is an error, naming the
    // whole format string.
    for f in [
        "%", "%-", "%12", "%_", "abc%", "%:%", "%::%", "%12:%", "%E%", "%O%",
    ] {
        run_test_error(&format!(r#"Time.utc(2001,1,1).strftime({f:?})"#));
    }
}

/// A year past four digits, in the renderers that do not go
/// through `%Y`.
///
/// `#to_s`, `#inspect` and `#asctime` handed the year to chrono,
/// which spells anything past four digits `+10000` where Ruby
/// spells it `10000` — reachable with `Time.at(253402300800)`,
/// well inside the range monoruby supports.
#[test]
fn time_five_digit_year_rendering() {
    let mut v: Vec<String> = vec![];
    for secs in [
        253402300800i64, // year 10000, the first five-digit one
        253402300799,    // …and the last four-digit one
        8210266876799,   // year 262142, the last monoruby can build
        -62135596800,    // year 1
        -62135596801,    // year 0
        // …and the years before it, where the sign goes on top of
        // the four digits rather than inside them.
        -62167219201,   // year -1, its last second
        -62198755200,   // …and its first
        -95617584000,   // year -1060
        -8300000000000, // year -261047, the earliest monoruby builds
        0,
    ] {
        for r in [
            "to_s",
            "inspect",
            "asctime",
            "ctime",
            r#"strftime("%c")"#,
            r#"strftime("%Y")"#,
            r#"strftime("%F")"#,
            "to_a[5]",
            "year",
        ] {
            v.push(format!("Time.at({secs}).utc.{r}"));
            // …and at an offset, which can carry the wall clock
            // over the boundary on its own.
            v.push(format!(r#"Time.at({secs}).getlocal("+09:00").{r}"#));
        }
    }
    let refs: Vec<&str> = v.iter().map(|s| s.as_str()).collect();
    run_tests(&refs);
}

/// A `Time`'s sub-second value below the nanosecond (#1416).
///
/// The instant lives in a `chrono::DateTime`, whose sub-second part
/// is a `u32` of nanoseconds, where CRuby keeps an exact rational —
/// so anything finer was rounded away on the way in and `#subsec`
/// answered the rounding. The exact value now rides on the object.
#[test]
fn time_exact_subsec() {
    let mut v: Vec<String> = vec![];
    // Every way a sub-nanosecond value can arrive.
    let builds = [
        "Time.at(0) + Rational(1, 3)",
        "Time.at(5) - Rational(1, 3)",
        "Time.at(0) + 0.123456789012345",
        "Time.at(0.123456789012345)",
        "Time.at(0, Rational(1, 3), :nanosecond)",
        "Time.at(0, 999999.999999)",
        "Time.at(0, Rational(999999999999999, 1000000))",
        "Time.utc(2020, 1, 1, 0, 0, Rational(1, 3))",
        "Time.new(2020, 1, 1, 0, 0, Rational(1, 3))",
        "Time.at(-3) - Rational(1, 7)",
        "Time.at(0) + Rational(1, 3) + Rational(1, 7)",
        // …and the ordinary times, which must not change.
        "Time.at(0)",
        "Time.utc(2020, 6, 5, 4, 3, 2, 123456)",
        "Time.at(0, 500000)",
        "Time.at(0, 1, :nanosecond)",
    ];
    // …and everything that reads or derives one.
    let reads = [
        "subsec",
        "nsec",
        "usec",
        "to_r",
        "to_f",
        "to_i",
        "inspect",
        "to_s",
        r#"strftime("%N")"#,
        r#"strftime("%12N")"#,
        r#"strftime("%18N")"#,
        r#"strftime("%6L")"#,
        "getutc.subsec",
        r#"getlocal("+09:00").subsec"#,
        "round.subsec",
        "round(3).subsec",
        "round(12).subsec",
        "floor(12).subsec",
        "ceil(12).subsec",
        "floor(3).subsec",
        "ceil(3).subsec",
        // …as a String: the harness cannot rebuild a Rational whose
        // halves are both bignums, which is what 20 digits gives.
        "ceil(20).subsec.to_s",
        "(self + 0).subsec",
        "(self - 0).subsec",
        "(self - Time.at(0))",
        "(self <=> Time.at(0))",
        "eql?(Time.at(0))",
        "utc.iso8601(12)",
        "utc.iso8601(18)",
    ];
    for b in builds {
        for r in reads {
            // `self` is not a receiver here; spell the call out.
            let code = if let Some(rest) = r.strip_prefix("(self ") {
                format!("t = {b}; (t {rest}")
            } else {
                format!("t = {b}; t.{r}")
            };
            v.push(code);
        }
        // The marshal round trip carries it, and the dump is
        // CRuby's byte for byte.
        v.push(format!("Marshal.load(Marshal.dump({b})).subsec"));
        v.push(format!("Marshal.load(Marshal.dump({b})).inspect"));
        v.push(format!("Marshal.dump({b}).bytes"));
    }
    // Two times that differ only below the nanosecond are not equal,
    // and the one that is greater says so.
    v.push(
        r#"a = Time.at(0, Rational(1, 3), :nanosecond); b = Time.at(0)
               [a == b, a.eql?(b), a <=> b, b <=> a, a.hash == b.hash]"#
            .to_string(),
    );
    let refs: Vec<&str> = v.iter().map(|s| s.as_str()).collect();
    run_tests(&refs);
}

/// A sub-nanosecond remainder too wide for a Fixnum.
///
/// It rides the same path as any other, but the `:nano_num` /
/// `:nano_den` pair a `Marshal.dump` writes for it is a bignum, and
/// so is the `#subsec` that comes back. The reads are spelled as
/// Strings because the harness cannot rebuild a Rational whose two
/// halves are both bignums.
///
/// `#to_f` and `#-` are *not* compared here. CRuby converts these
/// through `rb_Float` on its own wide-int form, which is neither
/// the correctly rounded quotient nor `Rational#to_f`: `(Time.at(0)
/// + Rational(1, 10**34)).to_f` is `1.0000000000000001e-34` there
/// against the exact `9.9999999999999993e-35`, and a denominator
/// past `10**320` makes it `NaN` outright. `bigint_ratio_to_f64`
/// answers the correctly rounded double, which agrees with CRuby
/// for every ratio a `Time` could hold before #1416 and differs
/// only in this new band — where #1416 says of exactly this
/// difference that CRuby is the less accurate of the two and it is
/// "not worth matching".
#[test]
fn time_exact_subsec_bignum() {
    let mut v: Vec<String> = vec![];
    for b in [
        "Time.at(0, Rational(1, 10**25), :nanosecond)",
        "Time.at(0) + Rational(1, 2**70)",
        "Time.at(3) - Rational(1, 10**30)",
        "Time.at(0) + Rational(1, 3) + Rational(1, 2**64)",
    ] {
        for r in [
            "subsec.to_s",
            "to_r.to_s",
            "nsec",
            "inspect",
            "usec",
            "utc?",
        ] {
            v.push(format!("({b}).{r}"));
        }
        v.push(format!("Marshal.dump({b}).bytes"));
        v.push(format!("Marshal.load(Marshal.dump({b})).subsec.to_s"));
        v.push(format!("Marshal.load(Marshal.dump({b})) == ({b})"));
    }
    let refs: Vec<&str> = v.iter().map(|s| s.as_str()).collect();
    run_tests(&refs);
}

#[test]
fn time_strftime() {
    run_tests(&[
        r#"Time.utc(2000,1,1,20,15,1,123456).strftime("%3N")"#,
        r#"Time.utc(2000,1,1,20,15,1,123456).strftime("%6N")"#,
        r#"Time.utc(2000,1,1,20,15,1,123456).strftime("%9N")"#,
        r#"Time.utc(2000,1,1,20,15,1,123456).strftime("%N")"#,
        r#"Time.utc(2000,1,1,20,15,1,123456).strftime("%L")"#,
        r#"Time.utc(2000,1,1,20,15,1,123456).strftime("%Y-%m-%d %H:%M:%S.%3N")"#,
        // `%z` — `+HHMM`.
        r#"Time.new(2024, 1, 1, 0, 0, 0, "+05:30").strftime("%z")"#,
        // `%:z` — `+HH:MM`.
        r#"Time.new(2024, 1, 1, 0, 0, 0, "+05:30").strftime("%:z")"#,
        // `%::z` — `+HH:MM:SS` with non-zero seconds.
        r#"Time.new(2024, 1, 1, 0, 0, 0, 3665).strftime("%::z")"#,
        // UTC time → `+0000` family.
        r#"Time.utc(2024).strftime("%z")"#,
        r#"Time.utc(2024).strftime("%:z")"#,
        r#"Time.utc(2024).strftime("%::z")"#,
        // CRuby's RFC 3339 "unknown offset" form: `%-z` on offset==0
        // emits `-0000` / `-00:00` / `-00:00:00`.
        r#"Time.utc(2022).strftime("%-z")"#,
        r#"Time.gm(2022).strftime("%-z")"#,
        r#"Time.new(2022, 1, 1, 0, 0, 0, "Z").strftime("%-z")"#,
        r#"Time.new(2022, 1, 1, 0, 0, 0, "-00:00").strftime("%-z")"#,
        r#"Time.new(2022, 1, 1, 0, 0, 0, "+03:00").utc.strftime("%-z")"#,
        r#"Time.utc(2022).strftime("%-:z")"#,
        r#"Time.utc(2022).strftime("%-::z")"#,
        // Non-zero offset: `-` flag is a no-op (matches CRuby).
        r#"Time.new(2022, 1, 1, 0, 0, 0, "+03:00").strftime("%-z")"#,
        r#"Time.new(2022, 1, 1, 0, 0, 0, "-08:00").strftime("%-z")"#,
        // `%Z` returns "" for fixed-offset zones, "UTC" for utc Time.
        r#"Time.new(2000, 1, 1, 0, 0, 0, 42).strftime("%Z")"#,
        r#"Time.utc(2000).strftime("%Z")"#,
        // `%v` → ` D-MMM-YYYY` (uppercase abbreviated month).
        r#"Time.gm(2001, 2, 3, 4, 5, 6).strftime("%v")"#,
        r#"Time.gm(2024, 12, 25).strftime("%v")"#,
        r#"Time.gm(2001, 2, 3).strftime("%^b")"#,
        r#"Time.gm(2001, 7, 4).strftime("%^B")"#,
        // `%^h` is a CRuby synonym for `%^b`.
        r#"Time.gm(2001, 2, 3).strftime("%^h")"#,
        // `Time.new(.., Rational(36645, 10))` is 3664.5 seconds —
        // CRuby rounds to 3665 (so `%::z` is `+01:01:05`, not
        // `+01:01:04`).
        r#"Time.new(2012, 1, 1, 0, 0, 0, Rational(36645, 10)).strftime("%::z")"#,
        // The published bytestring for Time.at(946812800).gmtime is fixed
        // by ruby/spec; we match it exactly.
        r#"
            t = Time.at(946812800).gmtime
            t.send(:_dump).bytes
            "#,
        // Round-trip a UTC Time through _dump / _load.
        r#"
            t = Time.utc(2000, 1, 15, 20, 1, 1, 203)
            r = Time.send(:_load, t.send(:_dump))
            [r.year, r.month, r.day, r.hour, r.min, r.sec, r.usec, r.utc?]
            "#,
    ]);
}

#[test]
fn time_load_is_private() {
    // `Time._load(...)` from outside the class raises NoMethodError;
    // calling via `send` bypasses the private check.
    run_test_error(r#"Time._load("\x00" * 8)"#);
}

#[test]
fn time_gm_carry_over() {
    run_tests(&[
        // sec=60 carries to next minute (leap-second tolerance).
        r#"
            t = Time.gm(1972, 6, 30, 23, 59, 60)
            [t.year, t.mon, t.mday, t.hour, t.min, t.sec]
            "#,
        // mday=31 in Feb carries forward (Feb has 28 days in 1999).
        r#"Time.gm(1999, 2, 31).inspect"#,
    ]);
    // mday=32 still rejected (hard ceiling).
    run_test_error(r#"Time.gm(2008, 1, 32)"#);
}

#[test]
fn time_value_misc() {
    run_tests(&[
        // Float fractional sec → usec.
        r#"
            t = Time.gm(2000, 1, 1, 20, 15, 1.75)
            [t.sec, t.usec]
            "#,
        // Rational preserves nanosecond precision.
        r#"
            t = Time.utc(2010, 3, 30, 5, 43, "25.0123456789".to_r)
            [t.sec, t.nsec]
            "#,
        r#"
            t = Time.utc(2010, 3, 30, 5, 43, "25.0123456789".to_r)
            t.ceil(4).iso8601(4)
            "#,
        // Year < 4 digits is zero-padded to 4 digits.
        r#"Time.utc(12, 4, 12).iso8601"#,
        // Year > 4 digits emits all of them.
        r#"Time.utc(40000, 4, 12).iso8601"#,
        r#"Time.utc(1985, 4, 12, 23, 20, 50, 521245).iso8601(2)"#,
        r#"Time.utc(1985, 4, 12, 23, 20, 50, 521245).iso8601(9)"#,
        // Already-UTC frozen time: gmtime is a no-op.
        r#"Time.utc(2000).freeze.gmtime.utc?"#,
    ]);
}

#[test]
fn time_gmtime_frozen_raises() {
    // Frozen non-UTC time raises FrozenError.
    run_test_error(
        r#"
            t = Time.local(2000, 1, 1)
            t.freeze
            t.gmtime
            "#,
    );
}

#[test]
fn frozen_time_reinitialize_raises() {
    // Documented divergence from CRuby (which raises TypeError for any
    // re-initialize): monoruby permits re-initializing a Time, but a
    // *frozen* receiver still fails with FrozenError. Pinned as a
    // monoruby-only expectation.
    let v = run_test_no_result_check(
        r#"
            t = Time.new(2020, 1, 1, 0, 0, 0, "+00:00")
            t.freeze
            begin
              t.send(:initialize)
              "no_error"
            rescue FrozenError
              "frozen_error"
            end
            "#,
    );
    assert_eq!("frozen_error", v.as_str());
}

#[test]
fn time_new_with() {
    run_tests(&[
        // `Time.new` previously ignored its arguments and returned the
        // current time. Now it honours the `Time.gm`-style coordinates
        // and uses the system local zone.
        r#"Time.new(2024, 6, 15, 12, 30, 45).inspect"#,
        r#"Time.new(2024).inspect"#,
        r#"Time.new(2024, "jun", 15).inspect"#,
        // String args parse as base-10 numerals.
        r#"Time.new("2024", "6", "15", "12", "30", "45").inspect"#,
        // `+HH:MM` / `+HH:MM:SS` strings give a fixed-offset zone.
        r#"
            t = Time.new(2013, 3, 17, nil, nil, nil, "+03:00")
            [t.utc_offset, t.year, t.mon, t.mday]
            "#,
        r#"
            t = Time.new(2013, 3, 17, 12, 0, 0, "-05:30")
            [t.utc_offset, t.hour, t.min]
            "#,
        r#"
            t = Time.new(2013, 3, 17, 12, 0, 0, "+09:00:00")
            t.utc_offset
            "#,
    ]);
}

#[test]
fn time_new_string_form() {
    run_test(
        r#"
            [Time.new("2020-12-25 00:56:17").iso8601,
             Time.new("2020-12-25T00:56:17.123456789 +09:00").iso8601(9),
             Time.new("2020-12-25 00:56:17 +0300").utc_offset,
             Time.new("2020-12-25 00:56:17Z").utc_offset,
             Time.new("2020-12-25 00:56:17", in: "+05:00").utc_offset,
             Time.new("2020-12-25 00:56:17.5").nsec,
             Time.new("2020-12-25T00:56:17 Z").utc_offset,
             Time.new("2020").iso8601,
             Time.new("2020", 3, 4).iso8601]
            "#,
    );
    run_test_error(r#"Time.new("2020-12-25")"#);
    run_test_error(r#"Time.new("2020-12-25 00:56:17 +00:60")"#);
    run_test_error(r#"Time.new("2020-13-25 00:00:00")"#);
    run_test_error(r#"Time.new("20x0-12-25 00:00:00")"#);
    run_test_error(r#"Time.new("2020-12-25 ab:00:00")"#);
    run_test_error(r#"Time.new("2020-12-25 1:2")"#);
    run_test_error(r#"Time.new("2020-12-25x00:00:00")"#);
    run_test_error(r#"Time.new("2020-12-25 00:00:00 bogusoffset")"#);
}

#[test]
fn time_new_string_parse_errors_and_precision() {
    // Malformed date strings raise ArgumentError (proper parse errors,
    // not a mis-read numeric year).
    run_test_error(r#"Time.new("2020-12")"#);
    run_test_error("Time.new(\"a\\nb\")");
    run_test_error(r#"Time.new("2020-012-25 00:56:17 +0900")"#); // 3-digit month
    run_test_error(r#"Time.new("021-12-25 00:00:00 +09:00")"#); // short year
    run_test_error(r#"Time.new("2020-12-25 00:56:17. +0900")"#); // dot, no frac
    run_test_error(r#"Time.new("2020-12-25 00:00:00 ")"#); // trailing space
    run_test_error(r#"Time.new("2020-12-25 00:00:00 bogus")"#); // bad offset
    // Out-of-range date / time / offset components.
    run_test_error(r#"Time.new("2020-13-25 00:00:00")"#); // month 13
    run_test_error(r#"Time.new("2020-12-32 00:00:00")"#); // day 32
    run_test_error(r#"Time.new("2020-12-25 25:00:00")"#); // hour 25
    run_test_error(r#"Time.new("2020-12-25 00:00:00 +99:00")"#); // offset out of range
    // `precision:` truncates the sub-second part; a non-Integer-ish
    // value raises TypeError.
    run_test_error(r#"Time.new("2021-12-25 00:00:00.1 +09:00", precision: "")"#);
    run_tests(&[
        // Fixed-offset forms keep the parsed value regardless of host TZ.
        r#"Time.new("2021-12-25 00:00:00.123456789 +09:00", precision: 3).nsec"#,
        // `precision:` coerced from Rational / Bignum / #to_int.
        r#"Time.new("2021-12-25 00:00:00.123456789 +09:00", precision: 3r).nsec"#,
        r#"Time.new("2021-12-25 00:00:00.123456789 +09:00", precision: 2**40).nsec"#,
        r#"o = Object.new; def o.to_int; 6; end; Time.new("2021-12-25 00:00:00.123456789 +09:00", precision: o).nsec"#,
        r#"Time.new("2020-12-25T00:56:17.123456+09:00").nsec"#,
        r#"Time.new("2021", in: "+17:00").to_s"#,
        r#"Time.new("2020-12-25 00:57:47 +09:01:30").utc_offset"#,
    ]);
}

#[test]
fn time_timezone_abbr_and_find_timezone() {
    // `%Z` uses the timezone object's `#abbr`; a Time subclass with
    // `.find_timezone` resolves a String zone name to a zone object.
    run_tests(&[
        r#"
            Z = Struct.new(:offset, :abbr)
            Zone = Struct.new(:std, :dst, :dst_range)
            ZONES = { "Asia/Colombo" => Zone[Z[5*3600+30*60, "MMT"], nil, nil] }
            class TZN
              attr_reader :name
              def initialize(name); @name = name; @std, @dst, @dst_range = *ZONES[name]; end
              def dst?(t); @dst_range&.cover?(t.mon); end
              def zone(t); dst?(t) ? @dst : @std; end
              def utc_offset(t); zone(t)&.offset || 0; end
              def abbr(t); zone(t)&.abbr; end
              def local_to_utc(t); t - utc_offset(t); end
              def utc_to_local(t); t + utc_offset(t); end
            end
            Time.new(2000, 1, 1, 12, 0, 0, TZN.new("Asia/Colombo")).strftime("%Z")
            "#,
        r#"
            class TZFind < Time
              def self.find_timezone(name); TZN.new(name.to_s); end
            end
            t = TZFind.new(2000, 1, 1, 12, 0, 0, "Asia/Colombo")
            [t.zone.is_a?(TZN), t.zone.name, t.utc_offset]
            "#,
        // An unresolved String name still yields the zone object.
        r#"TZFind.new(2000, 1, 1, 12, 0, 0, "some invalid zone name").utc_offset"#,
    ]);
    // A non-String, non-timezone argument never calls `.find_timezone`.
    run_test_error(r#"TZFind.new(2000, 1, 1, 12, 0, 0, Object.new)"#);
}

#[test]
fn time_getlocal_localtime_timezone_object() {
    run_tests(&[
        // getlocal(zone) re-zones the instant and adopts the zone.
        r#"
            class GZ
              def initialize(o); @o = o; end
              def local_to_utc(t); t - @o; end
              def utc_to_local(t); t + @o; end
            end
            z = GZ.new(5*3600+30*60)
            t = Time.utc(2000, 1, 1, 12, 0, 0).getlocal(z)
            [t.zone.equal?(z), t.utc_offset]
            "#,
        // localtime(zone) mutates the receiver; a #utc_to_local result
        // whose wall clock (not instant) carries the offset is honoured.
        r#"
            o = Object.new
            def o.utc_to_local(tm); Time.new(2007, 1, 9, 13, 0, 0, 3600); end
            t = Time.gm(2007, 1, 9, 12, 0, 0)
            t.localtime(o)
            [t.utc_offset, t.hour]
            "#,
    ]);
    // getlocal needs #utc_to_local; an object with only #local_to_utc
    // is not a timezone → treated as a utc_offset it can't become.
    run_test_error(
        r#"
            z = Object.new
            def z.local_to_utc(x); x; end
            Time.utc(2000, 1, 1).getlocal(z)
            "#,
    );
}

#[test]
fn time_new_timezone_object() {
    // A timezone object (responding to #local_to_utc / #utc_to_local)
    // becomes the time's #zone; #utc_offset is derived from the
    // conversion, and the internal zone slot stays out of
    // #instance_variables.
    run_tests(&[
        r#"
            class TZ1
              def initialize(o); @o = o; end
              def local_to_utc(t); t - @o; end
              def utc_to_local(t); t + @o; end
            end
            z = TZ1.new(5*3600+30*60)
            t = Time.new(2000, 1, 1, 12, 0, 0, z)
            [t.zone.equal?(z), t.utc_offset, t.wday, t.yday, t.instance_variables]
            "#,
        // The #local_to_utc result only needs #to_i.
        r#"
            z = Object.new
            def z.local_to_utc(t); o = Object.new; i = t.to_i - 3600; o.define_singleton_method(:to_i){i}; o; end
            Time.new(2000, 1, 1, 12, 0, 0, z).utc_offset
            "#,
        // Time.at with a timezone object uses #utc_to_local.
        r#"
            class TZ2
              def initialize(o); @o = o; end
              def local_to_utc(t); t - @o; end
              def utc_to_local(t); t + @o; end
            end
            z = TZ2.new(-8*3600)
            t = Time.at(1_000_000, in: z)
            [t.zone.equal?(z), t.utc_offset]
            "#,
    ]);
    // An object with only #utc_to_local is not a timezone for Time.new
    // → treated as a utc_offset, which a plain Object can't become.
    run_test_error(
        r#"
            z = Object.new
            def z.utc_to_local(t); t; end
            Time.new(2000, 1, 1, 12, 0, 0, z)
            "#,
    );
    // A derived offset beyond ±24h is rejected.
    run_test_error(
        r#"
            z = Object.new
            def z.local_to_utc(t); Time.utc(t.year, t.mon, t.day + 1, t.hour, t.min, t.sec); end
            Time.new(2000, 1, 1, 12, 0, 0, z)
            "#,
    );
    // Offset given both positionally and via `in:` is an error.
    run_test_error(r#"Time.new(2000, 1, 1, 12, 0, 0, "+05:00", in: "+05:00")"#);
}

#[test]
fn time_new_offset_coercion_messages() {
    run_tests(&[
        // A non-numeric utc_offset raises CRuby's exact-number message.
        "(Time.new(2000, 1, 1, 0, 0, 0, Object.new) rescue $!.message)",
        // Out-of-range second: message matches `/(sec|argument) out of range/`.
        "(Time.new(2000, 1, 1, 0, 0, 61) rescue $!.message) =~ /(sec|argument) out of range/ ? true : false",
        // `#to_int` and `#to_r`+`#to_int` offset objects coerce.
        "o = Object.new; def o.to_int; 123; end; Time.new(2000, 1, 1, 0, 0, 0, o).utc_offset",
        "o = Object.new; def o.to_int; 3600; end; def o.to_r; 3600r; end; Time.new(2000, 1, 1, 0, 0, 0, o).utc_offset",
    ]);
    // Offsets out of the whole-second ±24h range are ArgumentError:
    // one overflowing i32 (the coercion filter) and ones that fit i32
    // but exceed FixedOffset's ±86400 range (the `east_opt` guard).
    run_test_error("Time.new(2000, 1, 1, 0, 0, 0, 10**12)");
    run_test_error("Time.new(2000, 1, 1, 0, 0, 0, 100000)");
    run_test_error("Time.new(2000, 1, 1, 0, 0, 0, -90000)");
}

#[test]
fn time_new_now_in_keyword_and_military_zone() {
    run_tests(&[
        r#"
            a = Time.new(2000, 1, 1, 12, 0, 0, in: "+05:00")
            b = Time.new(2000, 1, 1, 12, 0, 0, in: 5*3600)
            c = Time.new(2000, 1, 1, 0, 0, 0, in: "W")
            d = Time.new(2000, 1, 1, 12, 0, 0, "+03:00")
            [a.utc_offset, a.hour, b.utc_offset, c.utc_offset, d.utc_offset,
             Time.now(in: "+09:00").utc_offset, Time.now.is_a?(Time),
             Time.new.is_a?(Time)]
            "#,
        // Single-letter military timezone (A..I,K..M=+, N..Y=-, Z=0).
        r#"
            %w[A B I K M N W Y Z].map { |z| Time.new(2000,1,1,0,0,0,z).utc_offset }
            "#,
    ]);
    // `J` and malformed strings → unified message; well-formed but
    // hour > 23 → "utc_offset out of range".
    run_test_error(r#"Time.new(2000,1,1,0,0,0,"J")"#);
    run_test_error(r#"Time.new(2000,1,1,0,0,0,"junk")"#);
    run_test_error(r#"Time.new(2000,1,1,0,0,0,"+24:00")"#);
    run_test_error(r#"Time.new(2000,1,1,0,0,0,"+23:60")"#);
    run_test_error(r#"Time.new(2000,1,1,0,0,0,"+01:00:99")"#);
    run_test_error("Time.new(2000,1,1,0,0,0,\"+0\u{00C4}:00\")");
    run_test_error(r#"Time.at(0, in: "+24:00")"#);
}

#[test]
fn time_at_in_keyword() {
    run_test(
        r#"
            t = 1_700_000_000
            a = Time.at(t, in: "+05:00")
            b = Time.at(t, in: "-09:00:01")
            c = Time.at(t, in: 5*3600)
            d = Time.at(t, in: "UTC")
            [a.utc_offset, a.to_i, b.utc_offset, c.utc_offset, d.utc_offset,
             Time.at(t).to_i, Time.at(t, 500).usec]
            "#,
    );
}

/// `Time.at(secs, sub_secs, unit)` — the 3rd positional arg
/// selects the unit of `sub_secs`. CRuby accepts only Symbols
/// (does not call `to_sym` on strings) and only the documented
/// set; everything else raises ArgumentError.
#[test]
fn time_at_unit_arg() {
    // One Array-returning expression so the harness sees a single
    // statement when parsing CRuby's response.
    run_test_once(
        r#"[Time.at(0, 123456789, :nanosecond).nsec, Time.at(0, 123456789, :nsec).nsec, Time.at(0, 123456, :microsecond).nsec, Time.at(0, 123456, :usec).nsec, Time.at(0, 123, :millisecond).nsec, Time.at(0, 500).nsec]"#,
    );
    // Non-Symbol unit ⇒ ArgumentError (no `to_sym`).
    run_test_error(r#"Time.at(0, 123, "usec")"#);
    // Unknown Symbol ⇒ ArgumentError.
    run_test_error(r#"Time.at(0, 123, :bogus)"#);
    // Integer ⇒ ArgumentError.
    run_test_error(r#"Time.at(0, 123, 2)"#);
    // `:msec` is intentionally NOT accepted (CRuby treats it as
    // unknown — only `:millisecond` works).
    run_test_error(r#"Time.at(0, 123, :msec)"#);
}

#[test]
fn time_arg_to_str_coercion() {
    run_test(
        r#"
            m = Object.new; def m.to_str; "feb"; end
            s = Object.new; def s.to_str; "+05:00"; end
            i = Object.new; def i.to_int; 3; end
            [Time.utc(2000, m, 1).month,
             Time.new(2000, 1, 1, 0, 0, 0, s).utc_offset,
             Time.utc(2000, i, 1).month]
            "#,
    );
    // #to_str returning a non-String falls through (TypeError);
    // an offset via #to_int is accepted.
    run_test_error(r#"o = Object.new; def o.to_str; 99; end; Time.utc(2000, o, 1)"#);
    run_test_error(r#"o = Object.new; def o.to_str; :sym; end; Time.new(2000,1,1,0,0,0, o)"#);
    run_test(
        r#"o = Object.new; def o.to_int; 7*3600; end
               Time.new(2000,1,1,0,0,0, o).utc_offset"#,
    );
}

#[test]
fn time_new_with_utc_offset_integer() {
    run_tests(&[
        r#"
            t = Time.new(2013, 3, 17, 12, 0, 0, 7245)
            t.utc_offset
            "#,
        // utc_offset = nil → local zone (same as no-arg).
        r#"
            a = Time.new(2024, 1, 1, 0, 0, 0)
            b = Time.new(2024, 1, 1, 0, 0, 0, nil)
            a.utc_offset == b.utc_offset
            "#,
    ]);
}

#[test]
fn time_new_invalid_utc_offset_raises() {
    // Malformed `utc_offset` string — `:any_string` etc.
    run_test_error(r#"Time.new(2024, 1, 1, 0, 0, 0, "not-an-offset")"#);
    // Out-of-range hour (24+).
    run_test_error(r#"Time.new(2024, 1, 1, 0, 0, 0, "+25:00")"#);
}

#[test]
fn time_utc_offset_string_format_errors() {
    // `parse_utc_offset_string` rejects every malformed shape with
    // ArgumentError. Each case matches a distinct early-return in
    // the parser.
    for bad in [
        // No leading sign.
        r#""05:00""#,
        // Single-digit hour.
        r#""+5:00""#,
        // Wrong separator.
        r#""+05-00""#,
        // Length 7 (between `+HH:MM` and `+HH:MM:SS`).
        r#""+05:00:1""#,
        // Double sign.
        r#""++05:00""#,
        r#""--00:00""#,
        // Just a sign.
        r#""+""#,
        r#""-""#,
        // Hour digits non-numeric.
        r#""+0a:00""#,
        // Minute digits non-numeric.
        r#""+05:M0""#,
        // Second digits non-numeric (in `+HH:MM:SS` form).
        r#""+05:00:0X""#,
        // Wrong second-separator.
        r#""+05:00-30""#,
        // Empty string.
        r#""""#,
    ] {
        let code = format!("Time.new(2024, 1, 1, 0, 0, 0, {})", bad);
        run_test_error(&code);
    }
}

#[test]
fn time_utc_offset_range_errors() {
    // Hour, minute, second each enforce per-field ranges.
    run_test_error(r#"Time.new(2024, 1, 1, 0, 0, 0, "+24:00")"#);
    run_test_error(r#"Time.new(2024, 1, 1, 0, 0, 0, "-25:00")"#);
    run_test_error(r#"Time.new(2024, 1, 1, 0, 0, 0, "+05:60")"#);
    run_test_error(r#"Time.new(2024, 1, 1, 0, 0, 0, "+05:00:60")"#);
}

#[test]
fn time_utc_offset_non_ascii_raises() {
    // Non-ASCII bytes in the offset string are rejected before parse.
    run_test_error(r#"Time.new(2024, 1, 1, 0, 0, 0, "\xff05:00")"#);
}

#[test]
fn time_gm_field_range_errors() {
    // mon / mday lower-bound is 1.
    run_test_error(r#"Time.gm(2008, 0, 1)"#);
    run_test_error(r#"Time.gm(2008, 1, 0)"#);
    // mon upper-bound is 12.
    run_test_error(r#"Time.gm(2008, 13, 1)"#);
    // min / sec upper bounds.
    run_test_error(r#"Time.gm(2008, 1, 1, 0, 60)"#);
    run_test_error(r#"Time.gm(2008, 1, 1, 0, 0, 61)"#);
    // Negative sec.
    run_test_error(r#"Time.gm(2008, 1, 1, 0, 0, -1)"#);
}

#[test]
fn time_gm_invalid_string_year_raises() {
    // Non-numeric String → ArgumentError, not silent truncation.
    run_test_error(r#"Time.gm("twenty-twenty-four")"#);
}

#[test]
fn time_gm_unknown_month_name_raises() {
    // `time_month_to_i64` falls through to numeric parse; an
    // unknown 3-letter name doesn't match either branch.
    run_test_error(r#"Time.gm(2024, "xyz", 1)"#);
}

#[test]
fn time_gm_arity_8_raises() {
    // Slot 7 is the C-style trigger only; counts 8/9 fall through
    // to the standard "wrong number of arguments" path.
    run_test_error(r#"Time.gm(2024, 1, 1, 0, 0, 0, 0, 0)"#);
}

#[test]
fn time_inspect_and_strftime_encoding() {
    // `Time#inspect` shows sub-second precision (trailing zeros
    // trimmed) and returns a US-ASCII string; `to_s` stays plain.
    run_tests(&[
        "Time.utc(2007, 11, 1, 15, 25, 0, 123456).inspect",
        "Time.utc(2007, 11, 1, 15, 25, 0, 100000).inspect",
        "Time.utc(2007, 11, 1, 15, 25, 0, 123456.789r).inspect",
        "Time.utc(2000, 1, 1, 20, 15, 1).inspect",
        "Time.new(2000, 1, 1, 20, 15, 1, 3600).inspect",
        "Time.utc(2000, 1, 1).localtime(9 * 3600).inspect",
        "Time.now.inspect.encoding.to_s",
        "Time.utc(2007, 11, 1, 15, 25, 0).to_s",
        // `strftime` copies a multibyte literal verbatim (no
        // double-encoding) and keeps the format's encoding.
        r#"Time.utc(2010, 3, 8).strftime("%d. März %Y").bytes"#,
        r#"Time.utc(2010, 3, 8).strftime("%d. März %Y").encoding.to_s"#,
        r#"Time.utc(2010, 3, 8).strftime("äbc").bytes"#,
    ]);
}

#[test]
fn time_localtime_invalid_offset_raises() {
    // String-form errors propagate from `parse_utc_offset_string`.
    run_test_error(
        r#"
            t = Time.utc(2024, 6, 15, 12, 0, 0)
            t.localtime("not-an-offset")
            "#,
    );
    // Out-of-range integer offset.
    run_test_error(
        r#"
            t = Time.utc(2024, 6, 15, 12, 0, 0)
            t.localtime(99999999)
            "#,
    );
}

#[test]
fn time_localtime_frozen_with_different_offset_raises() {
    // Frozen Time + offset that differs from current zone →
    // FrozenError (matches CRuby's check ordering: zone-equality
    // short-circuit first, then frozen guard).
    run_test_error(
        r#"
            t = Time.utc(2024, 6, 15, 12, 0, 0)
            t.freeze
            t.localtime("+05:00")
            "#,
    );
}

#[test]
fn time_getlocal_invalid_offset_raises() {
    run_test_error(
        r#"
            Time.utc(2024).getlocal("garbage")
            "#,
    );
    run_test_error(
        r#"
            Time.utc(2024).getlocal("+99:00")
            "#,
    );
}

#[test]
fn time_comparison() {
    // `<=>` of two Times → -1 / 0 / 1; non-Time other → nil.
    // Local vs UTC at the same absolute instant compares equal
    // (both sides normalised to UTC).
    run_tests(&[
        "Time.utc(1970) <=> Time.utc(1971)",
        "Time.utc(1971) <=> Time.utc(1970)",
        "Time.utc(1970) <=> Time.utc(1970)",
        r#"u = Time.utc(2000, 1, 1, 12, 0, 0); l = u.getlocal("+09:00"); u <=> l"#,
        r#"Time.utc(1970) <=> "foo""#,
        "Time.utc(1970) <=> 0",
        "Time.utc(1970) <=> nil",
        "Time.utc(1970) < Time.utc(1971)",
        "Time.utc(1971) < Time.utc(1970)",
        "Time.utc(1970) <= Time.utc(1970)",
        "Time.utc(1970) <= Time.utc(1971)",
        "Time.utc(1971) > Time.utc(1970)",
        "Time.utc(1970) > Time.utc(1971)",
        "Time.utc(1970) >= Time.utc(1970)",
        "Time.utc(1971) >= Time.utc(1970)",
    ]);
}

#[test]
fn time_numeric_coercion() {
    // `Time.at` / `Time#to_r` keep exact sub-microsecond precision for
    // Integer / Float / Rational and objects that coerce via
    // `#to_r` / `#to_int`.
    run_tests(&[
        "Time.at(Rational(11, 10)).to_r == Rational(11, 10)",
        "Time.at(2).to_r == Rational(2)",
        "Time.at(Rational(1_486_570_508_539_759, 1_000_000)).usec",
        "Time.at(Rational(1_486_570_508_539_759, 1_000_000)).nsec",
        "Time.at(Rational(1_486_570_508_539_759_123, 1_000_000_000)).nsec",
        "Time.at(10.5).usec",
        // Second (sub-second) argument: Float / Rational / unit.
        "Time.at(10, 500.500).nsec",
        "Time.at(0, Rational(5, 2)).nsec",
        "Time.at(0, 123456, :millisecond).nsec",
        // `#to_int`-only and `#to_r`+`#to_int` objects both coerce.
        "o = Object.new; def o.to_int; 7; end; Time.at(o).to_i",
        "o = Object.new; def o.to_r; Rational(5, 2); end; def o.to_int; 2; end; Time.at(o).to_r == Rational(5, 2)",
        // `tv_usec` is an alias of `usec`.
        "Time.at(0, 500000).tv_usec",
        // `Time#+` / `Time#-` keep Rational precision.
        "(Time.at(Rational(11, 10)) + Rational(9, 10)) == Time.at(2)",
        "t = Time.at(Rational(777_777, 1_000_000)); t -= Rational(654_321, 1_000_000); t.usec",
        "(Time.at(100) + Rational(123_456, 1_000_000)).usec",
        // `#to_r` may return an Integer (not only a Rational).
        "o = Object.new; def o.to_r; 10; end; def o.to_int; 10; end; Time.at(o).to_i",
        // A Bignum sub-second argument flows through the exact path.
        "Time.at(0, 10**19, :nanosecond).to_i",
    ]);
    // A `#to_r` that returns a non-numeric, and a `#to_int` that returns
    // a non-Integer, are both rejected as not an exact number.
    run_test_error("o = Object.new; def o.to_r; \"x\"; end; def o.to_int; 1; end; Time.at(o)");
    run_test_error("o = Object.new; def o.to_int; \"x\"; end; Time.at(o)");
    // `#to_r` without `#to_int`, String, nil, and Time all raise
    // TypeError (not an exact number / can't add a Time).
    run_test_error("o = Object.new; def o.to_r; Rational(5, 2); end; Time.at(o)");
    run_test_error(r#"Time.at("0")"#);
    run_test_error("Time.at(nil)");
    run_test_error("Time.now + Time.now");
    run_test_error(r#"Time.now + "1""#);
    run_test_error("Time.now - nil");
}

#[test]
fn utc_designating_offsets_make_a_utc_time() {
    // `utc_offset_arg` marks a Time as UTC for "UTC", "Z" and a
    // *negative* zero offset; "+00:00" and the Integer 0 are
    // ordinary zero offsets.
    run_tests(&[
        r#"[Time.new(2022,1,1,0,0,0,"UTC"), Time.new(2022,1,1,0,0,0,"Z"),
                Time.new(2022,1,1,0,0,0,"-00:00"), Time.new(2022,1,1,0,0,0,"-0000"),
                Time.new(2022,1,1,0,0,0,"-00")].map { |t| [t.utc?, t.utc_offset, t.zone] }"#,
        r#"[Time.new(2022,1,1,0,0,0,"+00:00"), Time.new(2022,1,1,0,0,0,0)].map { |t| [t.utc?, t.utc_offset, t.zone] }"#,
        r#"[Time.new(2022,1,1,0,0,0,in: "UTC"), Time.new("2022-01-01 00:00:00 Z"),
                Time.new("2022-01-01 00:00:00 UTC"), Time.new("2022-01-01 00:00:00 -00:00")].map { |t| [t.utc?, t.zone] }"#,
        r#"Time.new("2022-01-01 00:00:00 +00:00").utc?"#,
        r#"[Time.at(0, in: "UTC"), Time.at(0, in: "Z"), Time.at(0, in: "-00:00")].map { |t| [t.utc?, t.to_i] }"#,
        r#"[Time.at(0).getlocal("UTC"), Time.at(0).getlocal("Z")].map { |t| [t.utc?, t.to_i] }"#,
        r#"t = Time.at(0); t.localtime("UTC"); [t.utc?, t.to_i, t.zone]"#,
        // `Time.at(time, in: zone)` re-zones the copy; the early
        // return for a Time argument used to drop `in:` entirely.
        r#"[Time.at(Time.at(0), in: "UTC").utc?, Time.at(Time.at(0), in: "+09:00").utc_offset]"#,
        r#"t = Time.at(Time.at(3600), in: "+09:00"); [t.to_i, t.utc_offset, t.utc?]"#,
    ]);
}

#[test]
fn subsec_is_an_exact_rational() {
    // `time_subsec` hands back nanoseconds over a second, reduced —
    // not a Float. A whole second's worth is the Integer 0.
    run_tests(&[
        r#"[Time.at(Rational(3,2)).subsec, Time.at(1.5).subsec]"#,
        r#"[Time.at(0, Rational(3,2)).subsec, Time.at(0, 1.5).subsec, Time.at(0, 3).subsec]"#,
        r#"[Time.at(0, 1).subsec.class.to_s, Time.at(1).subsec, Time.at(1).subsec.class.to_s]"#,
        r#"[Time.at(0, 500000).subsec, Time.at(0, 500000).subsec.class.to_s]"#,
        r#"Time.at(0, 123456789, :nanosecond).subsec"#,
    ]);
}

#[test]
fn time_comparison_non_time() {
    // A non-Time argument falls back to the inverse comparison:
    // `time <=> other` asks `other <=> time` and negates the sign
    // (positive ⇒ -1, negative ⇒ 1, zero ⇒ 0, nil ⇒ nil).
    run_tests(&[
        "o = Object.new; def o.<=>(x); 1; end; Time.now <=> o",
        "o = Object.new; def o.<=>(x); -1; end; Time.now <=> o",
        "o = Object.new; def o.<=>(x); 0; end; Time.now <=> o",
        "o = Object.new; def o.<=>(x); nil; end; Time.now <=> o",
        // A reciprocal `<=>` (other delegates back to `self <=> other`)
        // is broken by the recursion guard and yields nil.
        "o = Object.new; def o.<=>(x); x <=> self; end; Time.now <=> o",
    ]);
}

#[test]
fn time_relational_non_time_raises() {
    // Unlike `<=>`, the relational operators raise ArgumentError
    // when other isn't a Time (CRuby behaviour).
    run_test_error(r#"Time.utc(1970) < "foo""#);
    run_test_error("Time.utc(1970) <= 1");
    run_test_error("Time.utc(1970) > nil");
    run_test_error("Time.utc(1970) >= 0.5");
}

#[test]
fn time_equality_and_misc() {
    // `==` is equality of absolute instant (Local vs UTC at the
    // same moment compare equal); returns false (not nil) for
    // non-Time arguments. `eql?` shares the same absolute-instant
    // semantics but stays false for non-Time (never raises).
    run_tests(&[
        "Time.utc(1970) == Time.utc(1970)",
        "Time.utc(1970) == Time.utc(1971)",
        "Time.utc(1970) == 0",
        r#"Time.utc(1970) == "foo""#,
        "Time.utc(1970) == nil",
        r#"u = Time.utc(2000, 1, 1, 12, 0, 0); l = u.getlocal("+09:00"); u == l"#,
        "Time.utc(1970).eql?(Time.utc(1970))",
        "Time.utc(1970).eql?(Time.utc(1971))",
        "Time.utc(1970).eql?(0)",
        r#"Time.utc(1970).eql?("foo")"#,
        "Time.utc(1970).eql?(nil)",
        // Cross-zone same-instant `eql?` — CRuby returns true.
        r#"u = Time.utc(2000, 1, 1, 12, 0, 0); l = u.getlocal("+09:00"); u.eql?(l)"#,
        // `hash` must agree with `eql?` on the absolute instant:
        // same instant ⇒ same hash, regardless of display offset.
        "Time.utc(1970).hash == Time.utc(1970).hash",
        r#"u = Time.utc(2000, 1, 1, 12, 0, 0); l = u.getlocal("+09:00"); u.hash == l.hash"#,
        "Time.utc(1970).hash.is_a?(Integer)",
        // `Range#each` probes `start <=> end`; without `<=>` on Time
        // the range used to come back empty. Use a singleton `succ`
        // so iteration terminates.
        "t = Time.utc(1970, 1, 1, 0, 0, 0); def t.succ; self + 1; end; (t..t.succ).to_a.size",
        "t = Time.utc(1970, 1, 1, 0, 0, 0); def t.succ; self + 1; end; (t..t.succ).include?(t)",
        // `Time.{new,at,utc,local}` on a subclass yield that subclass.
        "k = Class.new(Time); k.new(2020,1,1).instance_of?(k)",
        "k = Class.new(Time); k.at(0).instance_of?(k)",
        "k = Class.new(Time); k.utc(2020,1,1).instance_of?(k)",
        "k = Class.new(Time); k.local(2020,1,1).instance_of?(k)",
        "k = Class.new(Time); k.at(Time.utc(1999,12,31)).instance_of?(k)",
        // `Time.at(time)` copies the instant, preserving UTC-ness.
        "o = Time.utc(2000,1,1,2,3,4); a = Time.at(o); [a == o, a.utc?, a.equal?(o), a.year]",
        "o = Time.at(123456789); b = Time.at(o); [b == o, b.to_i]",
        // `Time.at(Time, usec)` is a TypeError (bug #8173).
        "begin; Time.at(Time.now, 500000); :no; rescue TypeError; :te; end",
    ]);
}

/// `small_ratio_to_f64` must give exactly `bigint_ratio_to_f64`'s answer
/// wherever it answers at all: both claim the correctly rounded quotient.
#[test]
fn small_ratio_to_f64_matches_bigint() {
    use super::{bigint_ratio_to_f64, small_ratio_to_f64};
    let mut seed: u64 = 0x9e37_79b9_7f4a_7c15;
    let mut next = move || {
        seed ^= seed << 13;
        seed ^= seed >> 7;
        seed ^= seed << 17;
        seed
    };
    let mut checked = 0;
    let fixed: &[(i128, i128)] = &[
        (0, 1),
        (1, 3),
        (-1, 3),
        (1_700_000_000_123_456_789, 1_000_000_000),
        (-1_700_000_000_123_456_789, 1_000_000_000),
        (1 << 53, 1),
        ((1 << 53) + 1, 1),
        ((1 << 54) + 1, 2),
        (i64::MAX as i128 * 1_000_000_000, 1_000_000_000_000_000_000),
        (1, 1 << 64),
        (i128::MAX / 3, 1 << 64),
        (-(i128::MAX / 5), (1 << 64) - 1),
        (3, (1 << 64) - 59),
    ];
    let mut cases: Vec<(i128, i128)> = fixed.to_vec();
    for _ in 0..200_000 {
        let nbits = next() % 127;
        let dbits = next() % 66;
        let n = ((next() as u128) << 64 | next() as u128) >> (127 - nbits);
        let d = (((next() as u128) << 64 | next() as u128) >> (128 - dbits.max(1))).max(1);
        let n = if next() & 1 == 0 {
            n as i128
        } else {
            -(n as i128)
        };
        cases.push((n, d as i128));
    }
    for (n, d) in cases {
        if let Some(f) = small_ratio_to_f64(n, d) {
            let expected = bigint_ratio_to_f64(&num::BigInt::from(n), &num::BigInt::from(d));
            assert_eq!(
                f.to_bits(),
                expected.to_bits(),
                "{n} / {d}: {f} vs {expected}"
            );
            checked += 1;
        }
    }
    assert!(checked > 150_000, "only {checked} cases took the fast path");
}

/// The i128 paths of `Time#+` / `#-`, `Time - Time`, `#to_f` and `#<=>`,
/// and a sub-nanosecond part that cancels out: the copy of the base's
/// `/subsec` must not survive it.
#[test]
fn time_exact_subsec_fast_paths() {
    run_tests(&[
        "(t = Time.at(0, Rational(1, 3), :nanosecond); u = t + Rational(-1, 3_000_000_000); [u.subsec, u.nsec, u == Time.at(0), u.to_r]).inspect",
        "(w = Time.at(5, Rational(2, 3), :nanosecond) - Rational(2, 3_000_000_000); [w.subsec, w.to_r, w == Time.at(5)]).inspect",
        "(t = Time.at(0, Rational(1, 3), :nanosecond); [(t + 1).subsec, (t + 1).to_r, (t + Rational(1, 7)).to_r, (t - Rational(2, 7)).subsec]).inspect",
        "(t = Time.at(1_700_000_000, 123_456_789, :nsec); [(t + 1).nsec, (t - 1).to_r, (t + Rational(1, 3)).subsec, (t + Rational(-5, 4)).to_r, (t + 86400 * 365).year]).inspect",
        "(t = Time.at(1_700_000_000, 123_456_789, :nsec); [(t + 0.25).nsec, (t + 0.1).subsec, (t - 1e-10).to_r]).inspect",
        "(t = Time.at(1_700_000_000, 123_456_789, :nsec); [(t + Rational(2**32, 3)).to_r, (t + 2**32).year, (t + Rational(1, 2**62)).subsec, (t + Rational(1, 2**62) - Rational(1, 2**62)).subsec]).inspect",
        "(a = Time.at(1_700_000_000, 123_456_789, :nsec); b = Time.at(1_600_000_000, 987_654_321, :nsec); [a - b, b - a, a - a, a.to_f, a <=> b, b <=> a, a <=> a]).inspect",
        "(a = Time.at(0, Rational(1, 3), :nanosecond); b = Time.at(0, Rational(2, 7), :nanosecond); [a - b, a <=> b, b <=> a, a.to_f, a == Time.at(0)]).inspect",
        "(a = Time.at(-1_000_000_000, 5, :nsec); b = Time.at(2**35, 7, :nsec); [a - b, b - a, a.to_f, b.to_f, a <=> b]).inspect",
        "(a = Time.at(1_700_000_000.5); [a.to_f, a - Time.at(1_700_000_000), (a + Rational(1, 2)).to_i]).inspect",
        // A result whose sub-nanosecond denominator outgrows i128 once scaled.
        "(t = Time.at(Rational(1, 2**62)); u = t + Rational(1, 2**61 - 1); [u.subsec, u.to_r, u.nsec, (u - Rational(1, 2**61 - 1)) == t]).inspect",
    ]);
}

/// #1656: an offset past `i64` nanoseconds (~292 years) is still well
/// inside the calendar, on both the i128 and the BigInt path.
#[test]
fn time_shift_beyond_i64_nanos() {
    run_tests(&[
        "(t = Time.at(1_700_000_000); [(t + 2**35).year, (t - 2**35).year, (t + Rational(2**35, 3)).year, (t + Rational(2**35, 3)).subsec, (t - 2**35).to_i]).inspect",
        "(t = Time.at(1_700_000_000, 123_456_789, :nsec); [(t + 2**40).year, (t + 2**40).nsec, (t - 10**11).inspect, (t + 10**11 + Rational(1, 7)).to_r]).inspect",
        "(t = Time.at(0, Rational(1, 3), :nanosecond); [(t + 2**36).subsec, (t - 2**36).to_r, (t + Rational(2**36, 2**62 - 1)).to_r]).inspect",
        "[(Time.utc(2000) + 10**11).inspect, (Time.new(2000, 1, 1, 0, 0, 0, \"+09:00\") - 10**11).inspect, (Time.new(2000, 1, 1, 0, 0, 0, \"-05:00\") + 2**35).utc_offset]",
        "(Time.at(0) + 2**35 + Rational(1, 2**70)).to_r.inspect",
    ]);
}

/// #1657: whole-nanosecond times convert the way CRuby's
/// `rb_time_unmagnify_to_float` does (nanoseconds as a double, then
/// `/ 1e9`), and sub-nanosecond ones as `Rational#to_f` does while the
/// denominator is below `2^53`.
#[test]
fn time_to_f_matches_cruby_rounding() {
    run_tests(&[
        "(t = Time.at(1_600_000_000, 987_654_321, :nsec); [t.to_f, t - Time.at(0), t - Time.at(1, 5, :nsec), Time.at(0) - t]).inspect",
        "[Time.at(-12_084_920_372, 592_322_000, :nsec).to_f, Time.at(2**37, 987_654_321, :nsec).to_f, Time.at(-2**34, 1, :nsec).to_f]",
        "(srand(3); 200.times.map { Time.at(rand(-2**34..2**34), rand(10**9), :nsec).to_f }).sum",
        "(srand(4); 200.times.map { Time.at(rand(-2**34..2**34), rand(10**9), :nsec) - Time.at(rand(2**31), rand(10**9), :nsec) }).sum",
        "(srand(5); 200.times.map { Time.at(rand(2**31), Rational(rand(10**15), 10**6), :nsec).to_f }).sum",
        "(srand(6); 200.times.map { Time.at(rand(2**31), Rational(rand(10**9), 7), :nsec) - Time.at(rand(2**31), Rational(rand(10**9), 13), :nsec) }).sum",
        "(srand(7); 200.times.map { Time.at(rand(2**34..2**37), Rational(rand(10**9), 3), :nsec).to_f }).sum",
    ]);
}

/// `shift_whole_nanos` on each zone kind: an offset past `i64`
/// nanoseconds lands, one past chrono's calendar lands too (the result
/// is held by cycles, and comes back by the same offset), and one past
/// `i64` seconds is "out of Time range" rather than a chrono panic.
#[test]
fn shift_whole_nanos_range() {
    use super::{TimeInner, Zone, shift_whole_nanos};
    use chrono::{DateTime, FixedOffset, Utc};
    let utc = DateTime::<Utc>::from_timestamp(1_700_000_000, 5).unwrap();
    let fixed = utc.with_timezone(&FixedOffset::east_opt(9 * 3600).unwrap());
    let times = [
        TimeInner::Utc(utc, 0),
        TimeInner::Local(fixed, Zone::Fixed { exact: None }, 0),
        TimeInner::Local(
            fixed,
            Zone::System {
                name: None,
                dst: false,
            },
            0,
        ),
    ];
    let ns = 1_000_000_000i128;
    for t in &times {
        let later = shift_whole_nanos(t, (1i128 << 35) * ns).unwrap();
        assert_eq!(later.year(), 3112);
        let earlier = shift_whole_nanos(t, -(1i128 << 35) * ns - 7).unwrap();
        assert_eq!(earlier.year(), 935);
        assert_eq!(earlier.nanosecond(), 999_999_998);
        // Past chrono's calendar and past `Duration`.
        let far = shift_whole_nanos(t, 10i128.pow(13) * ns).unwrap();
        assert_eq!(far.timestamp(), 1_700_000_000 + 10i64.pow(13));
        assert_eq!(far.year(), 318_911);
        assert_ne!(far.cycles(), 0);
        let back = shift_whole_nanos(&far, -(10i128.pow(13) * ns)).unwrap();
        assert_eq!(
            (back.timestamp(), back.nanosecond(), back.cycles()),
            (1_700_000_000, 5, 0)
        );
        let before = shift_whole_nanos(t, -(10i128.pow(13) * ns)).unwrap();
        assert_eq!(before.timestamp(), 1_700_000_000 - 10i64.pow(13));
        assert_eq!(before.year(), -314_864);
        // Past `i64` seconds.
        for whole in [1i128 << 100, -(1i128 << 120)] {
            assert!(shift_whole_nanos(t, whole).is_err(), "{whole}");
        }
    }
}

/// The BigInt conversion answers what the i128 one does on every
/// branch: whole nanoseconds, a reduced denominator below `2^53`, and
/// the correctly rounded fallback past it.
#[test]
fn time_ratio_to_f64_big_matches_small() {
    use super::{time_ratio_to_f64_big, time_ratio_to_f64_small};
    let mut state = 0x2545_f491_4f6c_dd1du64;
    let mut next = || {
        state ^= state << 13;
        state ^= state >> 7;
        state ^= state << 17;
        state
    };
    let mut cases: Vec<(i128, i128)> = vec![
        (1_600_000_000_987_654_321, 1_000_000_000),
        (-1, 3),
        (1, 1 << 53),
        (1, (1 << 53) + 1),
        (1_700_000_000 * 3_i128.pow(35) + 1, 3_i128.pow(35)),
    ];
    for _ in 0..20_000 {
        let secs = (next() % (1 << 36)) as i128 - (1 << 35);
        let den = match next() % 4 {
            0 => 1_000_000_000,
            1 => (next() % 1_000_000 + 1) as i128 * 1_000_000_000,
            2 => (next() % (1 << 40) + 1) as i128,
            _ => (next() % (1 << 60) + 1) as i128,
        };
        let frac = (next() as i128).rem_euclid(den);
        cases.push((secs * den + frac, den));
    }
    let mut checked = 0;
    for (n, d) in cases {
        let Some(f) = time_ratio_to_f64_small(n, d) else {
            continue;
        };
        let g = time_ratio_to_f64_big(&num::BigInt::from(n), &num::BigInt::from(d));
        assert_eq!(f.to_bits(), g.to_bits(), "{n} / {d}: {f} vs {g}");
        checked += 1;
    }
    assert!(checked > 19_000, "only {checked} cases compared");
}

#[test]
fn time_new_string_precision_beyond_nanoseconds() {
    run_test_once(
        r##"
            s = "2021-12-25 00:00:00.123456789876 +09:00"
            [Time.new(s).subsec, Time.new(s, precision: nil).subsec,
             Time.new(s, precision: -1).subsec, Time.new(s, precision: 10).subsec,
             Time.new(s, precision: 3).subsec]
            "##,
    );
}

#[test]
fn time_cmp_integer_probes_coerce() {
    run_test_once(
        r##"
            t = Time.at(1)
            probes = []
            t.define_singleton_method(:respond_to?) { |*a| probes << a; false }
            [t <=> 2, 2 <=> t, probes]
            "##,
    );
}

/// The zone object a `.find_timezone` hook answers is fresh, and so is
/// what its `#local_to_utc` / `#utc_to_local` returns. Both used to
/// wait in Rust locals while the result's `#to_i` and fields (and a
/// field's `#to_int`) ran, so a collection there freed the zone the
/// new Time then kept, or the object the next field was read from.
#[test]
fn timezone_objects_survive_collections() {
    run_test_once(
        r##"
            def gc_churn
              GC.start
              $junk = Array.new(2000) { [_1] }
            end
            class GcZoneYear
              def initialize(v) = @v = v
              def to_int
                gc_churn
                @v
              end
            end
            class GcZoneWall
              def initialize(t) = @t = t
              def year = GcZoneYear.new(@t.year)
              def mon = @t.mon
              def mday = @t.mday
              def hour = @t.hour
              def min = @t.min
              def sec = @t.sec
              def isdst = false
              def subsec = 0
              def utc_offset = 0
              def to_i
                gc_churn
                @t.to_i
              end
            end
            class GcZone
              def initialize(name) = @name = name + "-" + "x" * 30
              def local_to_utc(t) = GcZoneWall.new(t - 3600)
              def utc_to_local(t) = GcZoneWall.new(t + 3600)
              def name = @name
            end
            class GcZoneTime < Time
              def self.find_timezone(name) = GcZone.new(name)
            end
            3.times.map do
              a = GcZoneTime.new(2000, 1, 2, 3, 4, 5, "Foo/Bar")
              b = GcZoneTime.at(0).utc.getlocal("Foo/Bar")
              c = Time.at(0, in: GcZone.new("Baz"))
              [a.utc_offset, a.zone.name, a.hour, b.utc_offset, b.zone.name, b.hour,
               c.utc_offset, c.zone.name, c.year]
            end.uniq
            "##,
    );
}
