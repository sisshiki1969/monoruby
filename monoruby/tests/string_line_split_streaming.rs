extern crate monoruby;
use monoruby::tests::*;

// `String#each_line` cuts each line from a frozen snapshot of the
// receiver just before it yields it, as `rb_str_enumerate_lines` does,
// instead of building every line first (#2579). A block that changes the
// receiver still sees the lines of the String as it was.

#[test]
fn each_line_block_changes_a_long_receiver() {
    run_test(
        r##"
        s = ("x" * 40 + "\n") * 3 + "tail"
        seen = []
        s.each_line { |l| seen << l; s << "y\n"; s[0, 3] = "" }
        t = ("a" * 50 + "\r\n") * 2 + "b" * 50
        t.each_line(chomp: true) { |l| seen << l; t.replace("gone\n") }
        u = ("p" * 40 + "\n\n\n") * 2
        u.each_line("") { |l| seen << l; u.clear }
        v = ("q" * 40 + "--") * 3
        v.each_line("--") { |l| seen << l; v.upcase! }
        w = ("frozen line " * 4 + "\n") * 3
        w.freeze.each_line { |l| seen << l }
        [seen, s.size, t, u, v]
        "##,
    );
}

// The default and paragraph separators of an ASCII-compatible receiver
// with 8-bit content are found in its raw bytes (no text view).
#[test]
fn each_line_byte_oriented_receivers() {
    run_test(
        r##"
        b = ("ab\xff\xfecd\r\n" * 5 + "\xe9\xe9").b
        l = ("caf\xe9\n" * 4 + "\n\nfin").force_encoding("ISO-8859-1")
        s = ("\x82\xa0\x82\xa2\n" * 4 + "\x82\xa4").force_encoding("Shift_JIS")
        e = ("\xa4\xa2\r\n" * 4).force_encoding("EUC-JP")
        r = []
        [b, l, s, e].each do |x|
          r << x.lines.map(&:bytes) << x.lines(chomp: true).map(&:bytes)
          r << x.lines("").map(&:bytes) << x.lines("", chomp: true).map(&:bytes)
          r << x.lines.map { |y| y.encoding.name }.uniq << x.lines.map(&:valid_encoding?).uniq
          acc = []
          x.each_line(chomp: true) { |y| acc << y.bytes }
          r << acc
        end
        r
        "##,
    );
}

// `split` with an ASCII String separator on an ASCII-compatible receiver
// that is not walked cuts the raw bytes and hands out views of the
// receiver.
#[test]
fn split_ascii_separator_raw_bytes() {
    run_test(
        r##"
        r = []
        b = ("x\xff\n\n" * 3 + "\xfe\n\n\n").b
        u = "αβ,,γ,δ,,,"
        l = ("\xe9;\xe8;;" * 3).force_encoding("ISO-8859-1")
        [b, u, l].each do |x|
          sep = x.include?(",") ? "," : x.include?(";") ? ";" : "\n"
          r << x.split(sep) << x.split(sep, -1) << x.split(sep, 2) << x.split(sep, 3)
          r << x.split(sep, 1) << x.split(sep * 2) << x.split(sep * 2, -1)
          r << x.split(sep).map { |y| y.encoding.name }.uniq << x.split(sep).map(&:valid_encoding?).uniq
          acc = []
          x.split(sep) { |f| acc << f }
          r << acc
        end
        r << "".b.split("\n") << "\n\n".b.split("\n") << "\n\n".b.split("\n", -1)
        long = ("field" * 10 + "\n") * 3
        parts = long.split("\n")
        long << "more"
        r << parts << long.split("\n").size
        r
        "##,
    );
}

#[test]
fn split_block_changes_the_receiver() {
    run_test_once(
        r##"
        s = ("field" * 10 + ",") * 3
        r = []
        begin
          s.split(",") { |f| r << f; s << "x" }
        rescue => e
          r << e.class << e.message
        end
        r
        "##,
    );
}

// `byteindex` with an offset checks the offset's character boundary
// without walking the receiver from its start (#2580).
#[test]
fn byteindex_offset_boundary() {
    run_test(
        r##"
        def t; yield; rescue => e; [e.class, e.message]; end
        u = "aé\xe3\x81b\nc"
        b = "a\xc3\xa9\n".b
        w = "あい\nう".encode("UTF-16LE")
        [
          t { u.byteindex("\n", 2) }, t { u.byteindex("b", 4) }, t { u.byteindex("b", 5) },
          t { u.byteindex("\n", 3) }, t { u.byteindex("c", 7) },
          t { b.byteindex("\n", 2) }, t { b.byteindex("\n", 3) },
          t { w.byteindex("\n".encode("UTF-16LE"), 4) }, t { w.byteindex("\n".encode("UTF-16LE"), 3) },
          t { u.byterindex("a", 2) }, t { u.byterindex("a", 3) },
        ]
        "##,
    );
}
