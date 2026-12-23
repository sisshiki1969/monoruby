extern crate monoruby;
use monoruby::tests::*;

// A UTC offset that is not a whole number of seconds (#2955). CRuby keeps
// it exactly: the wall clock is the instant plus the exact offset, cut to
// the second, `#subsec` / `#nsec` / `%N` stay those of the instant, `%z`
// shows the offset rounded, and `#utc_offset` answers the Rational. Here
// the `DateTime` is held at the whole-second offset that gives that clock
// (`builtins/time.rs`, `settle_exact_offset`), which moves by a second
// with the instant's own fraction, so every way of making or deriving
// such a time is a separate thing to get right.

const DESC: &str = r#"
    def desc(t)
      [t.inspect, t.to_s, t.utc_offset, t.to_a, t.subsec, t.nsec, t.to_r,
       t.strftime("%z %:z %::z %N %L %s %H:%M:%S"), t.zone, t.utc?].inspect
    end
"#;

#[test]
fn getlocal_keeps_the_exact_offset() {
    run_test_with_prelude(
        r#"
        g = Time.gm(2007, 1, 9, 12, 0, 0)
        h = Time.gm(2007, 1, 9, 12, 0, 0, 700_000)
        [
          [Rational(7201, 2), Rational(-7201, 2), Rational(1, 3), Rational(-1, 3), 0.25,
           3600.75, -0.75, 3600.0, Rational(7200, 2), 0.1].map { |o| desc(g.getlocal(o)) },
          [Rational(1, 2), Rational(1, 4), Rational(-1, 2), Rational(-4, 5), Rational(3, 10),
           Rational(172797, 2), Rational(-172797, 2)].map { |o| desc(h.getlocal(o)) },
          desc(g.getlocal(Rational(7201, 2)).getlocal(Rational(1, 2))),
          desc(g.getlocal(Rational(7201, 2)).getlocal(3600)),
          desc(g.getlocal(Rational(7201, 2)).getutc),
          desc(Time.utc(2020, 12, 31, 23, 59, 59, 999_999).getlocal(Rational(1, 1000))),
        ]
        "#,
        DESC,
    );
}

#[test]
fn localtime_keeps_the_exact_offset() {
    run_test_with_prelude(
        r#"
        v = Time.gm(2007, 1, 9, 12, 0, 0)
        a = desc(v.localtime(Rational(7201, 2)))
        b = desc(v.localtime(3))
        w = Time.at(Rational(6, 10)).utc
        c = desc(w.localtime(Rational(1, 2)))
        d = desc(w.localtime(Rational(1, 2)))
        e = desc(w.localtime("+09:00"))
        w.localtime(0.5)
        f = desc(w.gmtime)
        [a, b, c, d, e, f]
        "#,
        DESC,
    );
}

#[test]
fn at_and_now_in_a_fractional_offset() {
    run_test_with_prelude(
        r#"
        g = Time.gm(2007, 1, 9, 12, 0, 0)
        now = Time.now(in: 0.5)
        [
          desc(Time.at(0, in: 0.25)),
          desc(Time.at(0, in: Rational(1, 2))),
          desc(Time.at(Rational(3, 5), in: Rational(1, 2))),
          desc(Time.at(1, Rational(1, 3), :nsec, in: Rational(1, 2))),
          desc(Time.at(Rational(1, 3), in: Rational(2, 3))),
          desc(Time.at(Rational(1, 3), in: Rational(2, 3) - Rational(1, 10**12))),
          desc(Time.at(g, in: Rational(1, 2))),
          desc(Time.at(Time.at(Rational(6, 10), in: Rational(1, 2)))),
          [now.utc_offset, now.zone, now.utc?],
        ]
        "#,
        DESC,
    );
}

#[test]
fn new_takes_the_instant_from_the_exact_offset() {
    run_test_with_prelude(
        r#"
        [
          desc(Time.new(2007, 1, 9, 13, 0, Rational(1, 2), Rational(7201, 2))),
          desc(Time.new(2007, 1, 9, 13, 0, 0, Rational(7201, 2))),
          desc(Time.new(2000, 1, 1, 0, 0, 0, 0.75)),
          desc(Time.new(2000, 1, 1, 0, 0, 0, -0.75)),
          desc(Time.new(2000, 1, 1, 0, 0, 0, Rational(1, 3))),
          desc(Time.new(2000, 1, 1, 0, 0, 0, in: Rational(1, 2))),
          desc(Time.new(2000, 1, 1, 0, 0, 0, in: 1.5)),
          desc(Time.new(2000, 1, 1, 0, 0, Rational(1, 4), Rational(1, 2))),
          desc(Time.new(2000, 1, 1, 0, 0, Rational(599, 10), Rational(1, 5))),
          desc(Time.new(2000, 1, 1, 0, 0, 1.5, 0.25)),
          desc(Time.new("2000-01-01 00:00:00.3", in: Rational(1, 2))),
          desc(Time.new("2000-01-01 00:00:00", in: 0.75)),
          desc(Time.new("2000-01-01 00:00:00.9", in: Rational(-1, 4))),
          desc(Time.new("2000-01-01 00:00:00.123456789012", in: Rational(1, 3))),
          desc(Time.new("2000-01-01 00:00:00 +09:00", in: Rational(1, 3))),
        ]
        "#,
        DESC,
    );
    run_test(
        r#"
        a = Time.new(2000, 1, 1, 0, 0, 0, Rational(1, 2))
        b = Time.utc(1999, 12, 31, 23, 59, Rational(119, 2))
        c = Time.at(0, in: Rational(1, 2))
        d = Time.at(0, in: 0.5)
        [a == b, a <=> b, a - b, a.eql?(b), a.hash == b.hash,
         c == d, c.eql?(d), c.hash == d.hash, c.utc_offset == d.utc_offset]
        "#,
    );
}

#[test]
fn arithmetic_and_rounding_keep_the_clock() {
    run_test_with_prelude(
        r#"
        g = Time.gm(2007, 1, 9, 12, 0, 0)
        l = g.getlocal(Rational(7201, 2))
        t = Time.at(Rational(4, 10), in: Rational(1, 2))
        [
          desc(l + 1), desc(l + 0.5), desc(l + Rational(1, 2)), desc(l - Rational(1, 2)),
          desc(l + 86400), desc(l - 1), l - g, [l == g, l.eql?(g), l.hash == g.hash, l <=> g],
          desc((l + Rational(1, 3)).round), desc((l + Rational(2, 3)).floor),
          desc((l + Rational(2, 3)).ceil), desc((l + Rational(123456, 1000000)).round(3)),
          desc(Time.at(0, in: Rational(2, 3)) + Rational(1, 3)),
          desc(Time.at(Rational(1, 3), in: Rational(2, 3)) - Rational(1, 10**15)),
          [t.sec, t.round.sec, t.ceil.sec, t.floor.sec, (t + Rational(1, 10)).sec, (t + 0.1).sec],
          desc(l.dup), desc(l.clone), [l.gmtoff, l.gmt_offset, l.to_f, l.to_i, l.usec],
          l.deconstruct_keys([:sec, :subsec, :zone]).inspect,
        ]
        "#,
        DESC,
    );
}

#[test]
fn marshal_writes_the_offset_as_a_rational() {
    run_test_with_prelude(
        r#"
        l = Time.gm(2007, 1, 9, 12, 0, 0).getlocal(Rational(7201, 2))
        t = Time.at(Rational(1, 3), in: Rational(2, 3))
        u = Time.at(Rational(6, 10), in: Rational(-7201, 2))
        w = Time.at(Rational(6, 10), in: 3601)
        cruby = "\x04\bIu:\tTime\r,\xC1\x1A\x80\x00\x00\x00\x00\a:\voffsetU:\rRational[\ai\x02!\x1Ci\a:\tzone0".b
        [l, t, u, w].map { |x|
          m = Marshal.load(Marshal.dump(x))
          [Marshal.dump(x).bytes, desc(m), m == x, m.utc_offset == x.utc_offset]
        } + [desc(Marshal.load(cruby)), Marshal.dump(l) == cruby]
        "#,
        DESC,
    );
    // What else a dump may hold as `:offset`: a Float is the Rational it
    // is, a Rational may be a whole number, and nil, a String and a day
    // or more are ignored (the time is then in UTC).
    run_test_with_prelude(
        r#"
        head = "\x04\bIu:\tTime\r,\xC1\x1A\x80\x00\x00\x00\x00\a:\voffset".b
        tail = ":\tzone0".b
        ["0", "\"\x06+", "f\b1.5", "f\x061", Marshal.dump(-90000)[2..], Marshal.dump(86400)[2..],
         Marshal.dump(86399)[2..], "U:\rRational[\ai\ai\x06", Marshal.dump(Rational(-7, 2))[2..],
         Marshal.dump(Rational(86400, 1))[2..]].map { |off| desc(Marshal.load(head + off.b + tail)) }
        "#,
        DESC,
    );
}

#[test]
fn a_fraction_wider_than_machine_integers() {
    // The second of the clock and the instant are worked out in machine
    // integers when the fractions fit them, and in big ones here.
    run_test_with_prelude(
        r#"
        big = Rational(1, 10**30)
        [
          desc(Time.at(big, in: Rational(1, 2))),
          desc(Time.at(1 - big, in: Rational(1, 2))),
          desc(Time.at(Rational(1, 2) - big, in: Rational(1, 2))),
          desc(Time.at(0, in: Rational(1, 2)) + (Rational(1, 2) - big)),
          desc(Time.at(0, in: Rational(1, 2)) + Rational(1, 2) - big + big),
          desc(Time.new(2000, 1, 1, 0, 0, big, Rational(1, 2))),
          desc(Time.new(2000, 1, 1, 0, 0, Rational(3, 4) + big, Rational(-1, 2))),
          Time.at(big, in: Rational(1, 3)).xmlschema(32),
          Time.at(1 - big, in: Rational(1, 3)).xmlschema(32),
        ]
        "#,
        DESC,
    );
}

#[test]
fn xmlschema_reads_the_wall_clock() {
    // The fraction is the wall clock's, and the offset is cut to the
    // minute rather than rounded, also for a whole number of seconds.
    run_test(
        r#"
        [
          [Rational(6, 10), Rational(1, 2), 3], [Rational(1, 3), Rational(1, 3), 12],
          [Rational(1, 3), Rational(-1, 2), 6], [0, Rational(-1, 4), 6],
          [Rational(2, 3), Rational(1, 3), 4], [0, Rational(7201, 2), 3],
          [0, Rational(119, 2), 2], [0, Rational(-119, 2), 2],
          [0, 33539, 2], [0, -33539, 2], [0, 59, 0], [0, -59, 0], [Rational(1, 4), 3600, 3],
        ].map do |s, o, d|
          t = Time.at(s, in: o)
          [t.xmlschema(d), t.iso8601, t.inspect, t.to_s, t.strftime("%-z %_z %10z %:::z")]
        end
        "#,
    );
}

#[test]
fn offsets_that_are_not_numbers_of_seconds() {
    // Not `Time.new`: CRuby checks the range of a numeric offset there
    // only for a String (`Time.new(2000, 1, 1, 0, 0, 0, 1e10)` is a time
    // at `+27777774640`).
    run_test(
        r#"
        g = Time.gm(2007, 1, 9, 12, 0, 0)
        o = Object.new
        def o.to_r = Rational(7201, 2)
        [Float::NAN, Float::INFINITY, -Float::INFINITY, 1e10, 86400.0, -86400.0, Rational(86400, 1),
         Rational(864001, 10), 10**30, o, nil.to_a, :sym].map do |off|
          [
            (g.getlocal(off).inspect rescue [$!.class, $!.message]),
            (Time.at(0, in: off).inspect rescue [$!.class, $!.message]),
            (g.dup.localtime(off).inspect rescue [$!.class, $!.message]),
          ]
        end + [Float::NAN, Float::INFINITY, o, :sym].map { |off|
          (Time.new(2000, 1, 1, 0, 0, 0, off).inspect rescue [$!.class, $!.message])
        }
        "#,
    );
}

#[test]
fn a_frozen_time_is_shown_as_inspect_shows_it() {
    run_test(
        r#"
        [
          Time.at(0, in: Rational(1, 2)), Time.at(0, in: 1), Time.at(Rational(1, 2), in: 3600),
          Time.at(Rational(1, 3), in: 3600),
        ].map do |t|
          t.freeze
          [(t.localtime(2) rescue [$!.class, $!.message]), (t.utc rescue [$!.class, $!.message])]
        end
        "#,
    );
}
