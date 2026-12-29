//! How `Time.new` / `Time.utc` / `Time.local` read their fields (#3223), and
//! how `Regexp.new` / `Regexp.linear_time?` read their options and what they
//! warn about them (#3222).

extern crate monoruby;
use monoruby::tests::*;

/// `t { .. }` is the block's value, or the class and the message of what it
/// raised.
const PRELUDE: &str = r#"
require "stringio"
def t; yield; rescue Exception => e; [e.class, e.message]; end
class ToStr; def initialize(s) = @s = s; def to_str = @s; end
class ToInt; def initialize(i) = @i = i; def to_int = @i; end
class Both; def to_int = 5; def to_str = "7"; end
class Shown; def inspect = "<shown>"; end
# What the block prints on `$stderr` under *verbose*, and its value.
def warned(verbose)
  saved, $stderr, saved_verbose, $VERBOSE = $stderr, StringIO.new, $VERBOSE, verbose
  value = t { yield }
  [value, $stderr.string.lines(chomp: true).map { |l| l.sub(/\A.*?:(\d+): /, "LINE: ") }]
ensure
  $stderr, $VERBOSE = saved, saved_verbose
end
"#;

/// Each value in each field of each constructor.
fn fields(values: &str) {
    run_test_with_prelude(
        &format!(
            r##"
            [{values}].map do |v|
              [:new, :utc, :local].flat_map do |m|
                (m == :new ? 6 : 7).times.map do |i|
                  args = [2000, 1, 1, 1, 1, 1, 1][0, [i + 1, 2].max]
                  args[i] = v
                  t {{ x = Time.send(m, *args); [x.year, x.mon, x.day, x.hour, x.min, x.sec, x.subsec] }}
                end
              end
            end.inspect
            "##
        ),
        PRELUDE,
    );
}

#[test]
fn time_field_from_a_string() {
    fields(
        r##""abc", "1_0", "0_8", "1__0", "_10", "10_", "5x", "", " ", " 5 ", "\t5\n", "5 6", "+5",
            "-5", "0x5", "010", "5.5", "5\0""##,
    );
}

#[test]
fn time_field_from_a_string_in_an_encoding() {
    fields(
        r##""５", "\xff", "é".encode("ISO-8859-1"), "é".b, "5".b, "abc".b,
            "5".encode("UTF-16LE"), "a\"b""##,
    );
}

#[test]
fn time_field_out_of_range() {
    fields(r##""2147483648", "-1", "0", "13", "16", "32", "60", "64", 2**31, 2**32 + 5, -1, 64"##);
    // Any Integer is a year to CRuby, so the other fields only.
    run_test_with_prelude(
        r##"
        ["9" * 20, 2**64 + 5].map do |v|
          (1..6).map do |i|
            args = [2000, 1, 1, 1, 1, 1, 1][0, i + 1]
            args[i] = v
            t { Time.utc(*args) }
          end
        end.inspect
        "##,
        PRELUDE,
    );
}

/// `sec` and `usec` are exact numbers, the others Integers.
#[test]
fn time_field_from_another_object() {
    fields(
        r##"5.7, 1.1, 5r, 11/2r, -0.5, Float::INFINITY, Float::NAN, nil, :a, [], true,
            ToStr.new("5"), ToStr.new("jan"), ToStr.new(""), ToInt.new(5), ToInt.new("5"),
            Both.new"##,
    );
}

#[test]
fn time_month_names() {
    fields(r##""jan", "DEC", " jan", "jan ", "january", "jax""##);
}

/// A field is refused before the next one is read.
#[test]
fn time_fields_in_order() {
    run_test_with_prelude(
        r##"
        [
          t { Time.new("abc", "def") },
          t { Time.utc(2000, "def", "abc") },
          t { Time.utc(2000, 13, "abc") },
          t { Time.utc(2000, 1, 40, "abc") },
          t { Time.utc(2000, 1, 1, 1, 1, "x", "y") },
          t { Time.utc(2000, 1, 1, 1, 1, nil, 5) },
          t { Time.utc("x", 1, 1, 1, 1, 2000, nil, nil, nil, nil) },
          t { Time.utc(1.5, 1, 1, 1, 1, "2_000", nil, nil, nil, nil).inspect },
          t { Time.utc(1, 1, 1, 1, 1, nil, nil, nil, nil, nil) },
          t { Time.new("1_000", 1, in: "+09:00").inspect },
        ].inspect
        "##,
        PRELUDE,
    );
}

/// `rb_warn` for the ignored flags, `rb_warning` for the odd option.
#[test]
fn regexp_option_warnings() {
    run_test_with_prelude(
        r##"
        [nil, false, true].map do |verbose|
          [/a/, /a/i, "a"].flat_map do |src|
            [nil, 1, true, false, "i", 1.5, :i, Shown.new, 2**70].flat_map do |opt|
              [
                warned(verbose) { Regexp.new(src, opt) },
                warned(verbose) { Regexp.compile(src, opt) },
                warned(verbose) { Regexp.linear_time?(src, opt) },
              ]
            end
          end
        end.inspect
        "##,
        PRELUDE,
    );
}

/// What a replaced `Warning.warn` raises comes out, and it is not asked
/// when there is nothing to say.
#[test]
fn regexp_option_warning_through_warning_warn() {
    run_test_with_prelude(
        r##"
        saved = Warning.method(:warn).unbind
        Warning.define_singleton_method(:warn) { |*, **| raise "boom" }
        begin
          [
            t { Regexp.new(/a/, 1) },
            t { Regexp.linear_time?(/a/, 1) },
            t { Regexp.new(/a/, nil) },
            t { Regexp.new("a", 1.5) },
          ].inspect
        ensure
          Warning.define_singleton_method(:warn, saved)
        end
        "##,
        PRELUDE,
    );
}

#[test]
fn regexp_option_values() {
    run_test_with_prelude(
        r##"
        [
          *["q", "\u3042", 2**33, -2**33, ToStr.new("im"), ToStr.new("q")].flat_map { |opt|
            [t { Regexp.new("a", opt).options }, t { Regexp.linear_time?("a", opt) }]
          },
          # Other bits of an Integer are not looked at.
          *[8, 16, 32, 64, 128, 256, 512, 0x8000, -2**31].map { |opt|
            t { r = Regexp.new("a", opt); [r, r.options, r.encoding.to_s, r.fixed_encoding?] }
          },
          # The option is read before the source.
          t { Regexp.linear_time?(:a, "q") },
          t { Regexp.linear_time?(nil, 1) },
          t { Regexp.linear_time?("a", timeout: 1.0) },
          t { Regexp.linear_time?(/a/, timeout: nil) },
          t { Regexp.linear_time?(/a/, foo: nil) },
          warned(false) { Regexp.linear_time?(Regexp.allocate, 1) },
          warned(false) { Regexp.new(Regexp.allocate, 1) },
          t { Regexp.allocate.send(:initialize, "a", 1) },
        ].inspect
        "##,
        PRELUDE,
    );
}
