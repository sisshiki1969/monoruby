extern crate monoruby;
use monoruby::tests::*;

// Character offsets into valid, non-ASCII UTF-8 strings are turned into
// byte offsets by counting the bytes that start a character, a word or
// a 64-byte chunk at a time (`utf8_nth_char_offset` / `utf8_char_count`,
// #2523). These strings are long enough to cross several chunks, mix
// 1- to 4-byte characters so that characters straddle word and chunk
// edges, and are compared against CRuby at every offset.

#[test]
fn string_aref_utf8_char_offsets() {
    run_test(
        r##"
        s = ("abécあd\u{1F600}e" * 12) + "xyz"
        n = s.size
        [
          (-n - 2..n + 2).map { |i| s[i] }.join("|"),
          (-n - 2..n + 2).map { |i| s[i, 3] }.join("|"),
          (-n - 2..n + 2).map { |i| s[i, 0].inspect }.join,
          (-n - 2..n + 2).map { |i| s[i, -1].inspect }.join,
          s[n], s[n, 5], s[n + 1, 5], s[3, 1000].size, s[-3..], s[5...70], s[0, n].size,
          s.slice(17, 9), s.byteslice(0, 40).valid_encoding?,
        ]
        "##,
    );
}

#[test]
fn string_index_rindex_utf8_char_offsets() {
    run_test(
        r##"
        s = ("int x; // é\n" * 40) + "/** doc */\n" + ("あ\u{1F600}" * 30) + "/** end */"
        n = s.size
        [
          (0..n + 1).step(7).map { |i| s.index("/**", i) },
          (0..n + 1).step(7).map { |i| s.rindex("/**", i) },
          (-n..-1).step(11).map { |i| s.index("\u{1F600}", i) },
          (-n..-1).step(11).map { |i| s.rindex("あ", i) },
          s.index("x", n), s.index("x", n + 1), s.rindex("x", n + 5), s.rindex("", n), s.index("", n),
          s.rindex("/**", s.index("/** doc") + 3), s.index("end", 300),
        ]
        "##,
    );
}

#[test]
fn string_utf8_char_offsets_broken_and_short() {
    run_test(
        r##"
        b = ("é" * 40 + "\xff" + "あ" * 40).force_encoding("UTF-8")
        [
          b.valid_encoding?, b.size, b[39, 3].bytes, b[40], b[41, 2], b[-3, 2],
          b.index("あ", 30), b.rindex("é", 60),
          "é"[0], "é"[1], "é"[2], "é"[1, 1], ""[0, 1],
          "\u{1F600}\u{1F600}".rindex("\u{1F600}", 1),
        ]
        "##,
    );
}

// In a single-byte encoding (BINARY from `File.binread`, ISO-8859-*,
// US-ASCII) a character is a byte whatever its value, so a String
// needle's anchor and hit need no walk over the characters (#2523).
#[test]
fn string_index_rindex_single_byte_encodings() {
    run_test(
        r##"
        src = ("int x; // é\n" * 30) + "/** doc */\n" + ("\xff\xfe" * 20) + "*/"
        r = []
        [src.b, src.dup.force_encoding("ISO-8859-1"), ("\xe9" * 50 + "abc\xe9abc").force_encoding("US-ASCII")].each do |s|
          n = s.size
          r << s.encoding.name << s.ascii_only? << n
          r << (0..n + 1).step(9).map { |i| s.index("/**", i) }
          r << (0..n + 1).step(9).map { |i| s.rindex("/**", i) }
          r << (-n..-1).step(13).map { |i| s.index("*/", i) }
          r << (-n..-1).step(13).map { |i| s.rindex("abc", i) }
          r << s.index("\xe9".dup.force_encoding(s.encoding), 9) << s.rindex("\xfe".dup.force_encoding(s.encoding), 420)
          r << s.rindex("x", n) << s.index("x", n) << s.index("x", n + 1) << s.rindex("", n + 3)
        end
        e = "あいxあx".encode("EUC-JP")
        r << e.index("x".encode("EUC-JP"), 3) << e.rindex("あ".encode("EUC-JP"), 2) << e.index("い".encode("EUC-JP"), 1)
        r
        "##,
    );
}
