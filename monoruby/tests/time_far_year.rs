extern crate monoruby;
use monoruby::tests::*;

// A Time past the years chrono's calendar holds (±262143) is held as the
// moment a whole number of 400-year cycles nearer the epoch
// (`builtins/time.rs`, `TimeInner`), so the year and the seconds since
// the epoch are the two things that must add the cycles back (#1421).
// The results here do not depend on the system zone.

#[test]
fn at_seconds_past_the_calendar() {
    run_test(
        r#"
        [1 << 44, 1 << 50, 1 << 62, -(1 << 44), -(1 << 62), 8210298412800, 6249223180800, 6249223180799].map do |s|
          t = Time.at(s).utc
          [t.inspect, t.year, t.to_i == s, t.to_a, t.to_f, t.to_r, t.usec]
        end
        "#,
    );
}

#[test]
fn civil_years_past_the_calendar() {
    run_test(
        r#"
        years = [199_999, 200_000, 262_143, 262_144, 300_000, 1_000_000, 123_456_789,
                 -200_000, -200_001, -262_145, -300_001, -123_456_789]
        years.map do |y|
          t = Time.utc(y, 2, 28, 23, 59, 59)
          n = Time.new(y, 3, 4, 5, 6, 7.5, "-03:30")
          [t.inspect, t.to_i, t.wday, t.yday, (t + 1).inspect, (t + 2 * 86400).month,
           n.inspect, n.to_r, n.utc.inspect, Time.at(t.to_i).utc == t]
        end
        "#,
    );
    run_test(
        r#"
        [
          Time.new("300000-01-02 03:04:05Z").inspect,
          Time.new("300000-01-02 03:04:05.123456789012 +09:00").inspect,
          Time.new("300000", in: "Z").inspect,
          Time.gm(1, 2, 3, 4, 5, 300_000, nil, nil, nil, nil).inspect,
          Time.utc(300_000, 12, 31, 24, 0, 0).inspect,
          Time.utc(300_000, 2, 30).inspect,
          Time.utc(300_001, 2, 29).inspect,
          Time.utc(300_000, 12, 31, 23, 59, 60).inspect,
          Time.utc(300_000, "feb", 3).inspect,
          Time.utc(10**11).year,
          Time.utc(-10**11).to_i,
        ]
        "#,
    );
}

#[test]
fn strftime_of_a_far_year() {
    run_test(
        r#"
        fmt = "%Y %C %y %G %g %V %U %W %j %a %b %u %w %s %F %D %c %x %X %v %e %10Y %-Y %_Y %010Y %Z %z"
        [300_000, 262_144, 1_000_000, 123_456_789, -200_001, -300_001].map do |y|
          [Time.utc(y, 12, 31, 12, 0, 0).strftime(fmt), Time.utc(y, 1, 1).strftime("%G-W%V-%u %A")]
        end
        "#,
    );
    run_test(
        r#"
        a = Time.at(1 << 44).utc
        [a.to_s, a.asctime, a.ctime, a.iso8601, a.xmlschema(2), a.getlocal("-02:00").iso8601,
         a.getlocal("+05:30").to_s, Time.utc(-300_000).iso8601, a.deconstruct_keys([:year, :month, :wday]),
         a.monday?, a.friday?, a.zone, a.utc?]
        "#,
    );
}

#[test]
fn arithmetic_across_the_calendar() {
    run_test(
        r#"
        a = Time.at(1 << 44).utc
        b = Time.at((1 << 44) + 1).utc
        n = Time.utc(2000)
        [
          (0..3).map { |i| (Time.utc(262_143, 12, 31, 23, 59, 58) + i).inspect },
          (0..3).map { |i| (Time.utc(199_999, 12, 31, 23, 59, 58) + i).inspect },
          (0..3).map { |i| (Time.utc(-200_000, 1, 1, 0, 0, 1) - i).inspect },
          b - a, a - n, n - a, (a - (1 << 44)).inspect, (a - (1 << 43)).inspect,
          (n + (1 << 44)).year, (n - (1 << 45)).inspect, (a + 0.25).inspect,
          (a + Rational(1, 3)).subsec, (a - Rational(1, 3)).inspect,
          (n + 10**17).year, (n - 10**17).year, (n + 2**62).year, ((n + 2**62) - 2**62) == n,
        ]
        "#,
    );
    run_test(
        r#"
        x = Time.at((1 << 44) + Rational(9_999_999_999, 10_000_000_000)).utc
        y = Time.utc(199_999, 12, 31, 23, 59, 59.9r)
        [x.round.inspect, x.floor.inspect, x.ceil.inspect, x.round(3).inspect, x.nsec,
         y.round.inspect, y.round.year, (y + 1).inspect, y.ceil.to_i]
        "#,
    );
}

#[test]
fn comparison_and_hash() {
    run_test(
        r#"
        a = Time.at(1 << 44).utc
        b = Time.at((1 << 44) + 1).utc
        n = Time.utc(2000)
        [a <=> b, b <=> a, a <=> n, n <=> a, a == a.dup, a.eql?(Time.at(1 << 44)),
         [n, b, a].sort.map(&:year), [a, b, n].max.to_i, a.between?(n, b),
         a.hash == a.getlocal("+09:00").hash, a.hash == b.hash, { a => 1 }[Time.at(1 << 44)]]
        "#,
    );
}

#[test]
fn zones_keep_the_instant() {
    run_test(
        r#"
        x = Time.at(1 << 44, in: "+09:00")
        y = x.dup
        a = Time.at(1 << 44).utc
        [x.inspect, x.to_i, x.dup.gmtime.inspect, y.localtime("-01:00").inspect, y.to_i,
         y.utc.inspect, x.getutc.inspect, x.getgm.year,
         Time.at(a).inspect, Time.at(a, in: "+09:00").inspect, Time.at(a, in: "Z").inspect,
         Time.at(1 << 44, 500, :millisecond, in: "+01:00").inspect,
         Time.at(1 << 44, 123456789, :nsec).utc.inspect]
        "#,
    );
    // The system zone, in what no zone changes.
    run_test(
        r#"
        t = Time.at(1 << 44)
        l = Time.local(300_000, 7, 1, 12)
        [t.to_i, t.year, t.utc.inspect, (t + 86400).to_i - t.to_i, t.getlocal.to_i,
         l.year, l.month, l.day, l.hour, (l + 3600).hour, l.to_i - l.utc_offset,
         Time.at(1 << 44).utc.localtime.year, Time.mktime(-300_000, 7, 1).year]
        "#,
    );
}

#[test]
fn a_timezone_object_at_a_far_year() {
    run_test(
        r#"
        class FarTZ
          def utc_to_local(t) = t + 3600
          def local_to_utc(t) = t - 3600
          def name = "X"
          def abbr(t) = "XST"
        end
        x = Time.at(1 << 44, in: FarTZ.new)
        y = Time.new(300_000, 1, 2, 3, 4, 5, FarTZ.new)
        z = Time.at(1 << 44).utc
        z.localtime(FarTZ.new)
        [x.inspect, x.zone.class, x.utc_offset, x.strftime("%Z %z %Y"), x.to_i,
         y.inspect, y.utc_offset, y.to_i, y.utc.inspect, (y + 86400).inspect,
         y.getlocal(FarTZ.new).inspect, z.inspect, z.to_i]
        "#,
    );
}

// The payload `Time#_dump` writes has sixteen bits for the year, 1900
// to 67435. CRuby appends how far a year is past that; monoruby wrapped
// it around, so a time before 1900 did not come back either.
#[test]
fn marshal_of_a_year_outside_the_field() {
    run_test(
        r#"
        [1800, 1899, 1900, -5, 67_435, 67_436, 100_000, 1900 + 0xffff + 255, 1900 + 0xffff + 256,
         1900 - 255, 1900 - 256, 1900 - 65_536, 300_000, -300_000, 10**9, -10**9, 10**11].map do |y|
          t = Time.utc(y, 5, 6, 7, 8, 9)
          d = Marshal.dump(t)
          l = Marshal.load(d)
          [d, l == t, l.year, l.inspect]
        end
        "#,
    );
    run_test(
        r#"
        x = Time.at(1 << 44, 123_456_789, :nsec, in: "+09:00")
        x.instance_variable_set(:@foo, 1)
        y = Marshal.load(Marshal.dump(x))
        n = Time.new(70_000, 1, 1, 0, 0, 0, "+09:00")
        [y.inspect, y.instance_variable_get(:@foo), y.nsec, y.utc_offset, y == x,
         Marshal.dump(n), Marshal.load(Marshal.dump(n)).inspect]
        "#,
    );
}

// ruby/spec core/file/utime: "allows Time instances in the far future to
// set mtime and atime". What the file system keeps of it differs, so
// only the call is checked.
#[test]
fn utime_takes_a_far_future_time() {
    run_test_once(
        r#"
        require "tempfile"
        t = Time.at(1 << 44)
        Tempfile.create("far") { |f| [File.utime(t, t, f.path), File.lutime(t, t, f.path)] }
        "#,
    );
}
