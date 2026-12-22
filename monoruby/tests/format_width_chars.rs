//! `format` pads and cuts text by characters (#2670): the width and
//! the precision of `%s`, `%p`, `%c` and `%{name}` count the characters
//! of the result's encoding, as CRuby's `rb_enc_strlen` / `rb_enc_nth`
//! do, not the bytes.

use monoruby::tests::*;

#[test]
fn format_width_counts_characters() {
    run_test(
        r##"
        s = "\u65e5\u672c\u8a9e"
        o = Object.new
        def o.to_s = "\u65e5\u672c"
        [
          format("%-10s|", s),
          format("%10s|", s),
          format("%3s|", s),
          format("%2s|", s),
          format("%010s|", s),
          format("%5.2s|", s),
          format("%-5.2s|", s),
          format("%*s|", 6, s),
          format("%*s|", -6, s),
          "%-6s|" % "\u00e9",
          format("%-10s|", :"\u65e5"),
          format("%5s|", o),
          format("%-5s|%5s|%-3c|", "\u3042", "\u3044\u3046", "\u3048"),
          format("%-5s|", "e\u0301"),
          format("%-5s|", "\u{1F600}"),
          format("%-5s|%5s|%.1s|", "ab", "cd", "ef"),
          format("%-10{a}|", a: s),
          format("%6.2{a}|", a: s),
          format("%<a>-10s|", a: s),
          format("%<a>6.1s|", a: s),
        ]
        "##,
    );
}

#[test]
fn format_char_width_counts_one_character() {
    run_test(
        r##"
        [
          format("%-4c|", "\u65e5"),
          format("%4c|", "\u65e5"),
          format("%4c|", "\u65e5\u672c"),
          format("%4c|", 0x65e5),
          format("%-4c|", 0x65e5),
          format("%3c|", ""),
          format("%-3c|", ""),
          format("%3c|", "a"),
          format("%1c|", "\u65e5"),
        ]
        "##,
    );
}

/// The inspected text is ASCII here: how `inspect` shows a non-ASCII
/// character depends on the locale.
#[test]
fn format_inspect_width_and_precision() {
    run_test(
        r##"
        [
          format("%-8p|", :ab),
          format("%8p|", "ab"),
          format("%8.3p|", "abcdef"),
          format("%-8.3p|", [1, 2, 3]),
        ]
        "##,
    );
}

/// A run whose result is not UTF-8 formats in byte space; a character
/// is then what the result's encoding says it is.
#[test]
fn format_width_in_other_encodings() {
    run_test(
        r##"
        s = "\u65e5\u672c\u8a9e"
        e = s.encode("EUC-JP")
        sj = s.encode("Shift_JIS")
        kr = "\uD55C\uAE00".encode("EUC-KR")
        [
          "%-10s|".encode("EUC-JP") % e,
          "%-10s|" % e,
          "%6.2s|".encode("EUC-JP") % e,
          "%-4c|".encode("EUC-JP") % e,
          "%-4c|".encode("EUC-JP") % 0xa4a2,
          "%-6s|".encode("EUC-JP") % "\xa4\xa2\xa4".force_encoding("EUC-JP"),
          "%10s|".encode("Shift_JIS") % sj,
          "%4.1s|" % sj,
          "%-6s|" % kr,
          "%4.1s|" % kr,
          "%-6s|" % "\u4e2d\u6587".encode("Big5"),
          "%-6s|" % "\u4e2d\u6587".encode("GBK"),
          "%-6s|" % "\u65e5\u672c".encode("Windows-31J"),
          "%-6s|" % "caf\u00e9".encode("ISO-8859-1"),
          "%-6s|".force_encoding("US-ASCII") % s,
        ].map { |r| [r.encoding.name, r.unpack1("H*")] }
        "##,
    );
}

/// Bytes are characters in a binary result, and a byte that is not
/// well-formed UTF-8 is one character in a UTF-8 result.
#[test]
fn format_width_of_binary_and_broken_strings() {
    run_test(
        r##"
        b = "\u65e5\u672c\u8a9e".b
        br = "\u65e5\xff\u672c"
        [
          "%-10s|".b % b,
          "%-12s|" % b,
          "%12s|" % b,
          "%6.4s|" % b,
          "%-6s|" % br,
          "%5.2s|" % br,
          "%5.3s|" % br,
          "%3c|" % "\xff\u65e5",
          "%-3c|" % "\u65e5\xff",
        ].map { |r| [r.encoding.name, r.unpack1("H*")] }
        "##,
    );
}

/// An argument that is not a String is counted in the encoding of its
/// `to_s`, whatever the format's encoding. Only the bytes are compared:
/// the result's encoding is another matter (#2699).
#[test]
fn format_width_of_non_string_arguments() {
    run_test(
        r##"
        o = Object.new
        def o.to_s = "\u65e5\u672c".encode("EUC-JP")
        [
          "%-4s|".force_encoding("US-ASCII") % :"\u65e5",
          "%4.1s|".force_encoding("US-ASCII") % :"\u65e5\u672c",
          "%-4s|".b % :"\u65e5",
          "%-4{a}|".force_encoding("US-ASCII") % {a: :"\u65e5"},
          "%4.1{a}|".b % {a: :"\u65e5\u672c"},
          "%-4s|".force_encoding("US-ASCII") % o,
          "%4.1s|".b % o,
        ].map { |r| r.unpack1("H*") }
        "##,
    );
}

/// A String that reaches the run without having been part of the
/// encoding negotiation (the `to_s` of an argument, a value of an
/// object converted with `to_hash`) and is not valid UTF-8 is rendered
/// lossily for now (#2699), so only the number of characters is
/// compared: a byte that is not well-formed UTF-8 is one character on
/// both.
#[test]
fn format_width_of_unnegotiated_broken_strings() {
    run_test(
        r##"
        h = Object.new
        def h.to_hash = {a: "\xff\u65e5"}
        o = Object.new
        def o.to_s = "\u65e5\xff"
        [
          format("%-4{a}|", h),
          format("%4.1{a}|", h),
          format("%<a>-4s|", h),
          format("%<a>4.1s|", h),
          "%-4s|" % o,
          "%4.1s|" % o,
        ].map(&:size)
        "##,
    );
}
