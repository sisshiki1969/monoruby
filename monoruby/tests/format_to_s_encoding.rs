//! `format` checks every String it appends against the result as it
//! stands then, as CRuby's `rb_str_format` does with
//! `rb_enc_check(result, str)`: the `to_s` of an argument that is no
//! String takes part in the result's encoding (#2699), a `to_s` that
//! answers no String gives the argument's default rendering (#2718),
//! and a `%c` byte US-ASCII cannot hold makes the result binary
//! (#2693).

use monoruby::tests::*;

/// What every test reports of a result: its encoding and its bytes, or
/// the error.
const PRELUDE: &str = r##"
    def t
      r = yield
      [r.encoding.to_s, r.unpack1("H*")]
    rescue Exception => e
      [e.class.to_s, e.message]
    end
    ja = "\u65e5\u672c"
    eu = ja.encode("EUC-JP")
    sj = ja.encode("Shift_JIS")
    o = Object.new
    def o.to_s = "\u65e5\u672c".encode("EUC-JP")
    u = Object.new
    def u.to_s = "\u65e5\u672c"
    a = Object.new
    def a.to_s = "abc".force_encoding("EUC-JP")
    b = Object.new
    def b.to_s = "\xff"
    bb = Object.new
    def bb.to_s = "\xff\xfe".b
"##;

#[test]
fn format_to_s_result_takes_part_in_the_encoding() {
    run_test_with_prelude(
        r##"
        [
          t { "%s|" % o },
          t { "%s".force_encoding("US-ASCII") % :"\u65e5" },
          t { "%s".b % :"\u65e5" },
          t { "%{a}".encode("ISO-8859-1") % {a: :"\u65e5"} },
          t { "\u65e5%s".encode("EUC-JP") % :"\u65e5" },
          t { "x%s" % o },
          t { "\u65e5%s" % o },
          t { "%s%s" % [u, o] },
          t { "%s%s" % [o, u] },
          t { "%s%s" % [a, u] },
          t { "%s|%s" % [a, o] },
          t { "%s" % a },
          t { "%s".b % a },
          t { "%5s|%-5s|%.1s|" % [o, o, o] },
          t { "%s %s" % [eu, o] },
          t { "%s %s" % [o, sj] },
          t { format("%<a>s|%{a}", a: o) },
          t { "%s".encode("Shift_JIS") % :abc },
          t { "%s".encode("EUC-JP") % nil },
          t { "%s".b % 1 },
        ]
        "##,
        PRELUDE,
    );
}

/// The check is against the text written so far: an empty result gives
/// way to whatever comes, and what follows in the format is copied in
/// as it is.
#[test]
fn format_encoding_follows_the_result_so_far() {
    run_test_with_prelude(
        r##"
        [
          t { "%s\u65e5".encode("EUC-JP") % :"\u65e5" },
          t { "%s\u65e5" % o },
          t { "%s\u65e5".encode("EUC-JP") % ja },
          t { "%s\u65e5" % eu },
          t { "%{a}" % {a: eu} },
          t { "\u65e5%{a}" % {a: eu} },
          t { "%{a}%{b}" % {a: eu, b: ja} },
          t { "%{\u65e5}|\u672c" % {"\u65e5": o} },
          t { "%s" % [ja, eu] },
          t { "%2$s" % [eu, ja] },
          t { format("x %s".b, ja) },
          t { format("\xff %s".b, ja) },
          t { format("x%s", ja.b) },
          t { format("\u65e5%s", ja.b) },
          t { "%s %s" % ["a".b, ja] },
          t { "%s %s" % [ja, "\xff".b] },
          t { "%c" % eu },
          t { "\u65e5%c" % eu },
          t { "%c%c" % [eu, ja] },
          t { "%3c|" % eu },
          t { "%<a>c" % {a: eu} },
        ]
        "##,
        PRELUDE,
    );
}

/// Bytes that are not well-formed in their encoding go into the result
/// as they are, wherever in the format they turn up.
#[test]
fn format_keeps_broken_bytes_met_on_the_way() {
    run_test_with_prelude(
        r##"
        [
          t { "%s" % b },
          t { "\u65e5%s" % b },
          t { "%s\u65e5" % b },
          t { "%s" % bb },
          t { "\u65e5%s" % bb },
          t { "x%s\u65e5" % bb },
          t { "\u65e5%s\u672c%s" % ["a", b] },
          t { "%s\u65e5%s\u672c" % [ja, "\xff"] },
          t { "%s\u3042%d\u3044%s" % ["\xff", 12, "\u3046"] },
          t { "%s\u3042%p" % ["\xff", :a] },
          t { "%s\u3042%c" % ["\xff", 0x3044] },
          t { "%s\u3042%-4c|" % ["\xff", "\u3044\u3046"] },
          t { "%s\u3042%5s|" % ["\xff", :"\u3044\u3046"] },
          t { "%{a}\u3042%{b}|%<b>5s|" % {a: "\xff", b: "\u3044"} },
          t { "%{\u65e5}" % {"\u65e5": "\xff"} },
          t { "%s\u00e9%s" % ["\xff", :"\u00e9"] },
          t { "%s%%\u3042" % "\xff" },
          t { "%c" % "\xff" },
          t { "%s".force_encoding("US-ASCII") % "\xff" },
        ]
        "##,
        PRELUDE,
    );
}

/// UTF-16 text has no ASCII bytes of its own: an empty result takes
/// it, anything else refuses it, and its characters are two bytes.
#[test]
fn format_utf16_argument() {
    run_test_with_prelude(
        r##"
        w = "\u3042\u3044".encode("UTF-16LE")
        e = Object.new
        def e.to_s = "ab".encode("UTF-16LE")
        [
          t { "%s" % w },
          t { "a%s" % w },
          t { "%s%s" % ["", w] },
          t { "%s%s" % [w, "a"] },
          t { "%3s|" % w },
          t { "%.1s|" % w },
          t { "%-5.1s|" % w },
          t { "%s" % e },
          t { "x%s" % e },
          t { "%s\u65e5" % e },
          t { "%d" % "1".encode("UTF-16LE") },
          t { "%f" % "1".encode("UTF-16LE") },
        ]
        "##,
        PRELUDE,
    );
}

#[test]
fn format_to_s_that_answers_no_string() {
    run_test_with_prelude(
        r##"
        [
          h.("%s" % n),
          h.("%s" % z),
          h.(format("%{a}", a: n)),
          h.(format("%<a>s", a: n)),
          h.("%-30s|" % n).last.size,
          h.("%.5s|" % n),
          h.("%s|%p" % [FormatToSSym.new, FormatToSSym.new]),
          h.("%s".b % n),
          h.("%s" % FormatToSStr.new("x")),
          h.("%s" % FormatToSÉ.new),
          h.("%s".b % FormatToSÉ.new),
        ]
        "##,
        r##"
        h = ->(s) { [s.encoding.to_s, s.sub(/0x\h+/, "0xXX")] }
        n = Object.new
        def n.to_s = 1
        z = Object.new
        def z.to_s = nil
        class FormatToSSym; def to_s = :sym; def inspect = "insp"; end
        class FormatToSStr < String; def to_s = 1; end
        class FormatToSÉ; def to_s = 1; end
        "##,
    );
}

/// `to_s` and `inspect` are called as `rb_funcall` calls them: a
/// private one is reachable, and so is one that only `method_missing`
/// answers — for `to_s`, in an interpolation too.
#[test]
fn format_to_s_is_a_function_call() {
    run_test_with_prelude(
        r##"
        [
          "%s" % priv,
          "%s|%5s|" % [mm, mm],
          format("%{a}", a: mm),
          "#{mm}",
          (("%s" % BasicObject.new) rescue [$!.class, $!.message]),
          (("#{BasicObject.new}") rescue [$!.class, $!.message]),
          "%p|%p|%5.2p|" % [priv, mm, mm],
          "%p|%p|%3p|" % [five, five, none],
          (("%p" % BasicObject.new) rescue [$!.class, $!.message]),
          (("%p" % bare) rescue [$!.class, $!.message]),
        ]
        "##,
        r##"
        priv = Object.new
        class << priv; private def to_s = "priv"; private def inspect = "privi"; end
        mm = BasicObject.new
        def mm.method_missing(name, *)
          name == :to_s ? "mm" : name == :inspect ? "mmi" : super
        end
        # `rb_inspect` is `rb_obj_as_string` of what `inspect` answers.
        five = Object.new
        def five.inspect = 5
        none = Object.new
        def none.inspect = nil
        bare = Object.new
        def bare.inspect = BasicObject.new
        "##,
    );
}

/// `%c` with a byte US-ASCII cannot hold: CRuby's
/// `rb_ascii8bit_appendable_encoding_index` (#2693).
#[test]
fn format_char_high_byte_in_us_ascii() {
    run_test_with_prelude(
        r##"
        us = ->(s) { s.dup.force_encoding("US-ASCII") }
        [
          t { us.("%c") % 0xe9 },
          t { us.("x%cy") % 0x80 },
          t { us.("%c") % 0x41 },
          t { us.("%c") % 0x100 },
          t { us.("%c") % -1 },
          t { us.("%c%s") % [0xe9, ja] },
          t { us.("%s%c") % [ja, 0xe9] },
          t { us.("%c%c") % [0x41, 0xe9] },
          t { us.("%s%c") % ["a", 0xe9] },
          t { us.("%c%s") % [0xe9, "\xff".b] },
          t { us.("%c%s") % [0xe9, us.("\xff")] },
          t { "%c".b % 0xff },
          t { "%c".encode("ISO-8859-1") % 0xe9 },
          t { "%c".encode("EUC-JP") % 0xa4a2 },
        ]
        "##,
        PRELUDE,
    );
}

/// The String `inspect` answers is appended like a `%s` argument. (The
/// inspected text is ASCII here: how `inspect` shows other text depends
/// on the locale.)
#[test]
fn format_inspect_result_takes_part_in_the_encoding() {
    run_test_with_prelude(
        r##"
        i = Object.new
        def i.inspect = "insp".force_encoding("EUC-JP")
        k = Object.new
        def k.inspect = 5
        [
          t { "%p" % i },
          t { "%p".b % i },
          t { "\u65e5%p|%5p|%-6.2p|" % [i, i, i] },
          t { "\xff%p" % :a },
          t { "%p|%s".b % [k, :b] },
          t { "\u65e5%p".encode("EUC-JP") % [[1, :a]] },
        ]
        "##,
        PRELUDE,
    );
}

/// `printf` writes the same bytes.
#[test]
fn printf_to_s_result_bytes() {
    run_test_with_prelude(
        r##"
        r, w = IO.pipe
        w.printf("%s|%5s|%c", o, :abc, eu)
        w.close
        r.binmode.read.unpack1("H*")
        "##,
        PRELUDE,
    );
}
